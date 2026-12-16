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

type declaration =
  | Alias of { name : string; target : value_type; span : Opal_span.t }
  | Struct of { name : string; fields : field list; span : Opal_span.t }
  | Private_method of string (* the qualified name, [Type.method], of a [priv fn] *)

let table : (string, declaration) Hashtbl.t = Hashtbl.create 16
let private_methods : (string, unit) Hashtbl.t = Hashtbl.create 16

let install declarations =
  Hashtbl.reset table;
  Hashtbl.reset private_methods;
  List.iter
    (function
      | Private_method name -> Hashtbl.replace private_methods name ()
      | (Alias { name; _ } | Struct { name; _ }) as declaration ->
          if not (Hashtbl.mem table name) then Hashtbl.add table name declaration)
    declarations

let is_private_method name = Hashtbl.mem private_methods name
let find name = Hashtbl.find_opt table name
let find_struct name = match find name with Some (Struct s) -> Some s.fields | _ -> None

(* Aliases are transparent: follow them (a cycle stops at the first repeated name). *)
let rec unalias ?(seen = []) typ =
  match typ with
  | Named name when not (List.mem name seen) -> (
      match find name with
      | Some (Alias { target; _ }) -> unalias ~seen:(name :: seen) target
      | _ -> typ)
  | _ -> typ

(* The structural type: aliases followed, every struct replaced by the tuple of its fields. *)
let rec expand ?(seen = []) typ =
  match typ with
  | Named name when List.mem name seen -> typ
  | Named name -> (
      match find name with
      | Some (Alias { target; _ }) -> expand ~seen:(name :: seen) target
      | Some (Struct { fields; _ }) ->
          Tuple (List.map (fun f -> expand ~seen:(name :: seen) f.field_type) fields)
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
