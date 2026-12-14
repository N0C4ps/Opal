type variable = {
  id : int;
  mutable parent : variable option;
  mutable rank : int;
  mutable binding : term option;
}

(* A type that may still contain unresolved variables, such as the literals of [(0, 0)]. *)
and term = Variable of variable | Primitive of Opal_ast.value_type | Tuple_term of term list

type solver = { mutable next_id : int }

let create () = { next_id = 0 }

let fresh solver =
  let id = solver.next_id in
  solver.next_id <- id + 1;
  Variable { id; parent = None; rank = 0; binding = None }

let rec root variable =
  match variable.parent with
  | None -> variable
  | Some parent ->
      let r = root parent in
      variable.parent <- Some r;
      r

let root_id variable = (root variable).id

(* A known tuple type is the same thing as a tuple of known element types. *)
let rec normalize = function
  | Primitive (Opal_ast.Tuple elements) ->
      Tuple_term (List.map (fun t -> normalize (Primitive t)) elements)
  | term -> term

let rec resolve term =
  match term with
  | Primitive t -> Some t
  | Tuple_term elements ->
      let resolved = List.map resolve elements in
      if List.for_all Option.is_some resolved then
        Some (Opal_ast.Tuple (List.map Option.get resolved))
      else None
  | Variable v -> Option.bind (root v).binding resolve

(* The best known type for diagnostics: unresolved leaves are shown as the default [i32]. *)
let rec approximate term =
  match term with
  | Primitive t -> t
  | Tuple_term elements -> Opal_ast.Tuple (List.map approximate elements)
  | Variable v -> (
      match (root v).binding with Some bound -> approximate bound | None -> Opal_ast.Signed 32)

(* The element types of a term that is a tuple, looking through bound variables. *)
let rec tuple_elements term =
  match normalize term with
  | Tuple_term elements -> Some elements
  | Variable v -> Option.bind (root v).binding tuple_elements
  | _ -> None

let rec unify left right =
  match (normalize left, normalize right) with
  | Primitive a, Primitive b -> if a = b then None else Some (a, b)
  | Tuple_term a, Tuple_term b ->
      if List.length a <> List.length b then Some (approximate left, approximate right)
      else
        List.fold_left2
          (fun conflict x y -> match conflict with Some _ -> conflict | None -> unify x y)
          None a b
  | Variable v, other | other, Variable v -> (
      let r = root v in
      match (other, r.binding) with
      | Variable w, _ when root w == r -> None
      | Variable w, _ -> (
          let rw = root w in
          let winner, loser = if r.rank < rw.rank then (rw, r) else (r, rw) in
          let loser_binding = loser.binding in
          loser.parent <- Some winner;
          if winner.rank = loser.rank then winner.rank <- winner.rank + 1;
          match (winner.binding, loser_binding) with
          | None, binding ->
              winner.binding <- binding;
              None
          | Some _, None -> None
          | Some a, Some b -> unify a b)
      | _, None ->
          r.binding <- Some other;
          None
      | _, Some bound -> unify bound other)
  | a, b -> Some (approximate a, approximate b)
