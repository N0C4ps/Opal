type variable = {
  id : int;
  mutable parent : variable option;
  mutable rank : int;
  mutable binding : Opal_ast.primitive_type option;
}

type term = Variable of variable | Primitive of Opal_ast.primitive_type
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

let resolve = function Primitive t -> Some t | Variable v -> (root v).binding
let root_id variable = (root variable).id

let unify left right =
  match (left, right) with
  | Primitive a, Primitive b -> if a = b then None else Some (a, b)
  | Variable v, Primitive t | Primitive t, Variable v -> (
      let r = root v in
      match r.binding with
      | None ->
          r.binding <- Some t;
          None
      | Some old when old = t -> None
      | Some old -> Some (old, t))
  | Variable a, Variable b ->
      let ra = root a and rb = root b in
      if ra == rb then None
      else
        let winner, loser = if ra.rank < rb.rank then (rb, ra) else (ra, rb) in
        let conflict =
          match (winner.binding, loser.binding) with
          | Some x, Some y when x <> y -> Some (x, y)
          | _ -> None
        in
        if winner.binding = None then winner.binding <- loser.binding;
        loser.parent <- Some winner;
        if winner.rank = loser.rank then winner.rank <- winner.rank + 1;
        conflict
