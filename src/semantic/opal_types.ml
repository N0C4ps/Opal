type variable = {
  id : int;
  mutable parent : variable option;
  mutable rank : int;
  mutable binding : term option;
}

(* A type that may still contain unresolved variables, such as the literals of [(0, 0)]. *)
and term =
  | Variable of variable
  | Primitive of Opal_ast.value_type
  | Tuple_term of term list
  | Array_term of int * term
  | Slice_term of bool * term
  | View_term of bool * term
  | Mmio_term of bool * term
  | Raw_term of bool * term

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
  | Primitive (Opal_ast.Array (length, element)) ->
      Array_term (length, normalize (Primitive element))
  | Primitive (Opal_ast.Slice (m, element)) -> Slice_term (m, normalize (Primitive element))
  | Primitive (Opal_ast.View (m, target)) -> View_term (m, normalize (Primitive target))
  | Primitive (Opal_ast.Mmio (m, target)) -> Mmio_term (m, normalize (Primitive target))
  | Primitive (Opal_ast.Raw_pointer (m, target)) -> Raw_term (m, normalize (Primitive target))
  | Primitive (Opal_ast.Named _ as named) -> (
      (* An alias is the type it stands for; a struct stays nominal. *)
      match Opal_nominal.unalias named with
      | Opal_ast.Named _ as same -> Primitive same
      | other -> normalize (Primitive other))
  | term -> term

let rec resolve term =
  match term with
  | Primitive t -> Some t
  | Tuple_term elements ->
      let resolved = List.map resolve elements in
      if List.for_all Option.is_some resolved then
        Some (Opal_ast.Tuple (List.map Option.get resolved))
      else None
  | Array_term (length, element) ->
      Option.map (fun element -> Opal_ast.Array (length, element)) (resolve element)
  | Slice_term (m, element) -> Option.map (fun e -> Opal_ast.Slice (m, e)) (resolve element)
  | View_term (m, target) -> Option.map (fun e -> Opal_ast.View (m, e)) (resolve target)
  | Mmio_term (m, target) -> Option.map (fun e -> Opal_ast.Mmio (m, e)) (resolve target)
  | Raw_term (m, target) -> Option.map (fun e -> Opal_ast.Raw_pointer (m, e)) (resolve target)
  | Variable v -> Option.bind (root v).binding resolve

(* The best known type for diagnostics: unresolved leaves are shown as the default [i32]. *)
let rec approximate term =
  match term with
  | Primitive t -> t
  | Tuple_term elements -> Opal_ast.Tuple (List.map approximate elements)
  | Array_term (length, element) -> Opal_ast.Array (length, approximate element)
  | Slice_term (m, element) -> Opal_ast.Slice (m, approximate element)
  | View_term (m, target) -> Opal_ast.View (m, approximate target)
  | Mmio_term (m, target) -> Opal_ast.Mmio (m, approximate target)
  | Raw_term (m, target) -> Opal_ast.Raw_pointer (m, approximate target)
  | Variable v -> (
      match (root v).binding with Some bound -> approximate bound | None -> Opal_ast.Signed 32)

(* The element types of a term that is a tuple, looking through bound variables. *)
let rec tuple_elements term =
  match normalize term with
  | Tuple_term elements -> Some elements
  | Variable v -> Option.bind (root v).binding tuple_elements
  | _ -> None

(* The length and element type of a term that is an array, looking through bound variables. *)
let rec array_parts term =
  match normalize term with
  | Array_term (length, element) -> Some (length, element)
  | Variable v -> Option.bind (root v).binding array_parts
  | _ -> None

(* The mutability and element type of a term that is a slice. *)
let rec slice_parts term =
  match normalize term with
  | Slice_term (m, element) -> Some (m, element)
  | Variable v -> Option.bind (root v).binding slice_parts
  | _ -> None

(* The mutability and target type of a term that is a view. *)
let rec view_parts term =
  match normalize term with
  | View_term (m, target) -> Some (m, target)
  | Variable v -> Option.bind (root v).binding view_parts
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
  | Array_term (a, x), Array_term (b, y) ->
      if a <> b then Some (approximate left, approximate right) else unify x y
  | Slice_term (a, x), Slice_term (b, y) ->
      (* [mut []T] converts to [[]T] (left is the actual, right the expected); never back. *)
      if a = b || a then unify x y else Some (approximate left, approximate right)
  | View_term (a, x), View_term (b, y) ->
      if a = b || a then unify x y else Some (approximate left, approximate right)
  | Mmio_term (a, x), Mmio_term (b, y) ->
      (* [mut mmio T] reads like [mmio T]; never back. *)
      if a = b || a then unify x y else Some (approximate left, approximate right)
  | Raw_term (_, x), Raw_term (_, y) ->
      (* Mutability only documents the C API: the pointer cannot be used from Opal. *)
      unify x y
  | Variable v, other -> unify_variable v other ~flipped:false
  | other, Variable v -> unify_variable v other ~flipped:true
  | a, b -> Some (approximate a, approximate b)

(* A variable against another term; [flipped] keeps the actual/expected order for the slice
   coercion when the variable is the expected side. *)
and unify_variable v other ~flipped =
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
  | _, Some bound ->
      if flipped then Option.map (fun (a, b) -> (b, a)) (unify other bound) else unify bound other

(* What a write through [path] starting at a root of type [root] needs. [indirect] means the
   write lands in storage other than the root variable (behind a view or a slice); [writable]
   whether that storage may be written, and [via] the last indirection taken. *)
type place_access = { writable : bool; indirect : bool; via : [ `Direct | `Slice | `View ] }

let place_access ~root_mutable root path =
  let rec walk term path access =
    match path with
    | [] -> access
    | step :: rest -> (
        match step with
        | Opal_ast.Step_deref -> (
            match view_parts term with
            | Some (m, target) -> walk target rest { writable = m; indirect = true; via = `View }
            | None -> access)
        | Opal_ast.Step_field index -> (
            match tuple_elements term with
            | Some elements when index < List.length elements ->
                walk (List.nth elements index) rest access
            | _ -> access)
        | Opal_ast.Step_name field -> (
            match (view_parts term, resolve term) with
            | Some (m, target), _ ->
                (* A view reaches its fields without '.*'. *)
                walk target path { writable = m; indirect = true; via = `View }
            | None, Some (Opal_ast.Named name) -> (
                match Opal_nominal.find_struct name with
                | Some fields -> (
                    match Opal_nominal.field_index fields field with
                    | Some (_, typ) -> walk (normalize (Primitive typ)) rest access
                    | None -> access)
                | None -> access)
            | _ -> access)
        | Opal_ast.Step_index _ -> (
            match (slice_parts term, array_parts term) with
            | Some (m, element), _ ->
                walk element rest { writable = m; indirect = true; via = `Slice }
            | None, Some (_, element) -> walk element rest access
            | None, None -> access))
  in
  walk root path { writable = root_mutable; indirect = false; via = `Direct }

(* The first [priv] field a place path goes through, as (struct, field). *)
let private_step root path =
  let rec walk term path =
    match path with
    | [] -> None
    | step :: rest -> (
        match step with
        | Opal_ast.Step_deref -> (
            match view_parts term with Some (_, target) -> walk target rest | None -> None)
        | Opal_ast.Step_field index -> (
            match tuple_elements term with
            | Some elements when index < List.length elements -> walk (List.nth elements index) rest
            | _ -> None)
        | Opal_ast.Step_name field -> (
            match (view_parts term, resolve term) with
            | Some (_, target), _ -> walk target path
            | None, Some (Opal_ast.Named name) -> (
                match Opal_nominal.find_struct name with
                | Some fields -> (
                    match Opal_nominal.field_index fields field with
                    | Some (_, typ) ->
                        if
                          List.exists
                            (fun (f : Opal_nominal.field) ->
                              f.field_name = field && f.field_private)
                            fields
                        then Some (name, field)
                        else walk (normalize (Primitive typ)) rest
                    | None -> None)
                | None -> None)
            | _ -> None)
        | Opal_ast.Step_index _ -> (
            match (slice_parts term, array_parts term) with
            | Some (_, element), _ -> walk element rest
            | None, Some (_, element) -> walk element rest
            | None, None -> None))
  in
  walk root path
