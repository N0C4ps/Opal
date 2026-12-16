(* The nominal types of a program: [struct]s and [type] aliases. The semantic phase keeps them as
   [Named]; the typed AST is built with [expand], so the IR and the backend only see tuples. *)
open Opal_ast

type field = {
  field_name : string;
  field_type : value_type;
  field_default : expression option;
  field_private : bool;
  field_span : Opal_span.t;
}

(* A variant of an enum: no data, [Name(T, U)] (fields named "0", "1", ...) or [Name { a: T }]. *)
type variant = {
  variant_name : string;
  variant_fields : field list;
  variant_positional : bool;
  variant_discriminant : int option;
  variant_span : Opal_span.t;
}

type declaration =
  | Alias of { name : string; target : value_type; span : Opal_span.t }
  | Struct of { name : string; fields : field list; repr_c : bool; span : Opal_span.t }
  | Enum of {
      name : string;
      underlying : value_type option;
      variants : variant list;
      span : Opal_span.t;
    }
  | Private_method of string (* the qualified name, [Type.method], of a [priv fn] *)

let table : (string, declaration) Hashtbl.t = Hashtbl.create 16
let private_methods : (string, unit) Hashtbl.t = Hashtbl.create 16

let install declarations =
  Hashtbl.reset table;
  Hashtbl.reset private_methods;
  List.iter
    (function
      | Private_method name -> Hashtbl.replace private_methods name ()
      | (Alias { name; _ } | Struct { name; _ } | Enum { name; _ }) as declaration ->
          if not (Hashtbl.mem table name) then Hashtbl.add table name declaration)
    declarations

let is_private_method name = Hashtbl.mem private_methods name
let find name = Hashtbl.find_opt table name

let find_enum name =
  match find name with
  | Some (Enum { underlying; variants; _ }) -> Some (underlying, variants)
  | _ -> None

let find_struct name = match find name with Some (Struct s) -> Some s.fields | _ -> None

(* Aliases are transparent: follow them (a cycle stops at the first repeated name). *)
let rec unalias ?(seen = []) typ =
  match typ with
  | Named name when not (List.mem name seen) -> (
      match find name with
      | Some (Alias { target; _ }) -> unalias ~seen:(name :: seen) target
      | _ -> typ)
  | _ -> typ

(* How an enum is laid out. A simple enum (no variant carries data) is just its tag. Any other
   enum is a tuple: the tag, then slots for the data. A variant reuses a slot of the same type that
   an earlier variant already has, so [Ok(i32)] and [Err(i32)] share one; the slots a variant does
   not use are zero. *)
let enum_is_simple variants = List.for_all (fun v -> v.variant_fields = []) variants

let enum_discriminants variants =
  let next = ref 0 in
  List.map
    (fun v ->
      let value = Option.value ~default:!next v.variant_discriminant in
      next := value + 1;
      value)
    variants

let enum_tag_type underlying variants =
  match underlying with
  | Some t -> t
  | None ->
      if enum_is_simple variants then
        if List.exists (fun d -> d > 255 || d < 0) (enum_discriminants variants) then Unsigned 32
        else Unsigned 8
      else if List.length variants > 256 then Unsigned 16
      else Unsigned 8

(* The element of an enum value that holds the first field of variant [index]: element 0 is the
   tag, then come the fields of every variant, in order. *)
let variant_first_element variants index =
  let before = List.filteri (fun i _ -> i < index) variants in
  1 + List.fold_left (fun total v -> total + List.length v.variant_fields) 0 before

(* The alignment the automatic field order sorts by: the natural alignment of a type, with a
   pointer taken as 8 bytes so that the order does not depend on the target. *)
let rec field_alignment ?(seen = []) typ =
  let again = field_alignment ~seen in
  match typ with
  | Signed n | Unsigned n -> min 16 (max 1 (n / 8))
  | Isize | Usize | Region | Str | View _ | Slice _ | Mmio _ | Raw_pointer _ -> 8
  | F32 | Char -> 4
  | F64 -> 8
  | Bool | Void -> 1
  | Tuple elements -> List.fold_left (fun a e -> max a (again e)) 1 elements
  | Overlay (tag, variants) ->
      List.fold_left (fun a e -> max a (again e)) 1 (overlay_elements tag variants)
  | Array (_, element) | Array_pending (_, element) -> again element
  | Named name when List.mem name seen -> 1
  | Named name -> (
      let seen = name :: seen in
      match find name with
      | Some (Alias { target; _ }) -> field_alignment ~seen target
      | Some (Struct { fields; _ }) ->
          List.fold_left (fun a f -> max a (field_alignment ~seen f.field_type)) 1 fields
      | Some (Enum { underlying; variants; _ }) ->
          List.fold_left
            (fun a v ->
              List.fold_left
                (fun a f -> max a (field_alignment ~seen f.field_type))
                a v.variant_fields)
            (field_alignment ~seen (enum_tag_type underlying variants))
            variants
      | Some (Private_method _) | None -> 1)

(* The declared index of each field, listed in the order the fields are stored: widest alignment
   first, so that the padding between them is smallest; ties keep the declared order. A
   [@repr_c] struct is stored in the declared order. *)
let physical_order name =
  match find name with
  | Some (Struct { fields; repr_c; _ }) ->
      let indexed = List.mapi (fun i f -> (i, field_alignment f.field_type)) fields in
      if repr_c then List.map fst indexed
      else List.map fst (List.stable_sort (fun (_, a) (_, b) -> compare b a) indexed)
  | _ -> []

(* Where the field declared at [index] is stored. *)
let physical_index name index =
  let rec go position = function
    | [] -> index
    | declared :: rest -> if declared = index then position else go (position + 1) rest
  in
  go 0 (physical_order name)

(* Whether the type [name] holds a view that leads back to itself (a list node that holds a view
   of the next node). Its views are not expanded, so that the type stays finite. *)
let recursive_through_view name =
  let visited = ref [] in
  let rec go in_view typ =
    match typ with
    | Named n ->
        if n = name && in_view then true
        else if List.mem n !visited then false
        else begin
          visited := n :: !visited;
          match find n with
          | Some (Alias { target; _ }) -> go in_view target
          | Some (Struct { fields; _ }) -> List.exists (fun f -> go in_view f.field_type) fields
          | Some (Enum { variants; _ }) ->
              List.exists
                (fun v -> List.exists (fun f -> go in_view f.field_type) v.variant_fields)
                variants
          | Some (Private_method _) | None -> false
        end
    | Tuple elements -> List.exists (go in_view) elements
    | Array (_, element) | Slice (_, element) -> go in_view element
    | View (_, target) -> go true target
    | _ -> false
  in
  go false (Named name)

(* The structural type: aliases followed, every struct replaced by the tuple of its fields. *)
let rec expand ?(seen = []) typ =
  match typ with
  | Named name when List.mem name seen -> typ
  | Named name -> (
      match find name with
      | Some (Alias { target; _ }) -> expand ~seen:(name :: seen) target
      | Some (Struct { fields; _ }) ->
          Tuple
            (List.map
               (fun declared -> expand ~seen:(name :: seen) (List.nth fields declared).field_type)
               (physical_order name))
      | Some (Enum { underlying; variants; _ }) ->
          let tag = enum_tag_type underlying variants in
          if enum_is_simple variants then tag
          else
            let discriminants = enum_discriminants variants in
            Overlay
              ( tag,
                List.map2
                  (fun d v ->
                    ( d,
                      List.map (fun f -> expand ~seen:(name :: seen) f.field_type) v.variant_fields
                    ))
                  discriminants variants )
      | Some (Private_method _) | None -> typ)
  | Tuple elements -> Tuple (List.map (expand ~seen) elements)
  | Array (n, element) -> Array (n, expand ~seen element)
  | Slice (m, element) -> Slice (m, expand ~seen element)
  | View (m, (Named target_name as target)) ->
      let target_name = match unalias (Named target_name) with Named n -> n | _ -> target_name in
      if recursive_through_view target_name then View (m, Named target_name)
      else View (m, expand ~seen target)
  | View (m, target) -> View (m, expand ~seen target)
  | Mmio (m, target) -> Mmio (m, expand ~seen target)
  | Raw_pointer (m, target) -> Raw_pointer (m, expand ~seen target)
  | Array_pending (length, element) -> Array_pending (length, expand ~seen element)
  | other -> other

(* A linear type holds a resource that has to be consumed: today, a [Region]. *)
let is_linear typ =
  let rec go = function
    | Region -> true
    | Tuple elements -> List.exists go elements
    | Overlay (tag, variants) -> List.exists go (overlay_elements tag variants)
    | Array (_, element) -> go element
    | _ -> false
  in
  go (expand typ)

(* The index and type of a field of a struct. *)
let field_index fields name =
  let rec go i = function
    | [] -> None
    | f :: rest -> if f.field_name = name then Some (i, f.field_type) else go (i + 1) rest
  in
  go 0 fields
