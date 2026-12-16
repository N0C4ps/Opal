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
  | Struct of { name : string; fields : field list; span : Opal_span.t }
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

(* The slot types and, per variant, the slot of each of its fields. *)
let enum_slots variants =
  let slots = ref [] in
  let assignment =
    List.map
      (fun v ->
        let used = ref [] in
        List.map
          (fun f ->
            let rec find i = function
              | [] -> None
              | t :: rest ->
                  if t = f.field_type && not (List.mem i !used) then Some i else find (i + 1) rest
            in
            let index =
              match find 0 !slots with
              | Some i -> i
              | None ->
                  slots := !slots @ [ f.field_type ];
                  List.length !slots - 1
            in
            used := index :: !used;
            index)
          v.variant_fields)
      variants
  in
  (!slots, assignment)

(* The structural type: aliases followed, every struct replaced by the tuple of its fields. *)
let rec expand ?(seen = []) typ =
  match typ with
  | Named name when List.mem name seen -> typ
  | Named name -> (
      match find name with
      | Some (Alias { target; _ }) -> expand ~seen:(name :: seen) target
      | Some (Struct { fields; _ }) ->
          Tuple (List.map (fun f -> expand ~seen:(name :: seen) f.field_type) fields)
      | Some (Enum { underlying; variants; _ }) ->
          let tag = enum_tag_type underlying variants in
          if enum_is_simple variants then tag
          else
            let slots, _ = enum_slots variants in
            Tuple (tag :: List.map (expand ~seen:(name :: seen)) slots)
      | Some (Private_method _) | None -> typ)
  | Tuple elements -> Tuple (List.map (expand ~seen) elements)
  | Array (n, element) -> Array (n, expand ~seen element)
  | Slice (m, element) -> Slice (m, expand ~seen element)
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
