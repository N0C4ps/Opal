(* Backend-independent, typed Opal IR. LLVM types and instructions do not belong here. *)
type integer_type = Signed of int | Unsigned of int
type effect_permission = Pure | General_effects
type value_type = Integer of integer_type

type expression =
  | Integer_constant of { negative : bool; digits : string; typ : integer_type; span : Opal_span.t }
  | Parameter of { name : string; typ : integer_type; span : Opal_span.t }
  | Call of { callee : string; arguments : expression list; typ : integer_type; span : Opal_span.t }
type statement = Return of expression * Opal_span.t | Block of statement list * Opal_span.t
type parameter = { name : string; typ : integer_type; span : Opal_span.t }
type function_ = {
  name : string; permission : effect_permission; parameters : parameter list;
  result : integer_type; body : statement list; span : Opal_span.t;
}
type module_ = function_ list

let verify (module_ : module_) =
  let errors = ref [] in
  let error message = errors := message :: !errors in
  let functions = Hashtbl.create (List.length module_) in
  List.iter (fun fn ->
    if Hashtbl.mem functions fn.name then error ("duplicate IR function '" ^ fn.name ^ "'")
    else Hashtbl.add functions fn.name fn) module_;
  (match Hashtbl.find_opt functions "main" with
   | None -> error "IR module has no main function"
   | Some fn ->
       if fn.permission <> General_effects then error "IR main must permit general effects";
       if fn.parameters <> [] then error "IR main must not have parameters";
       if fn.result <> Unsigned 8 then error "IR main must return u8");
  let rec verify_expr fn parameters = function
    | Integer_constant _ -> ()
    | Parameter {name;typ;_} ->
        (match Hashtbl.find_opt parameters name with
         | None -> error ("IR function '" ^ fn.name ^ "' references unknown parameter '" ^ name ^ "'")
         | Some declared when declared <> typ -> error ("IR parameter type mismatch for '" ^ name ^ "'")
         | Some _ -> ())
    | Call {callee;arguments;typ;_} ->
        List.iter (verify_expr fn parameters) arguments;
        (match Hashtbl.find_opt functions callee with
         | None -> error ("IR call references unknown function '" ^ callee ^ "'")
         | Some target ->
             if List.length arguments <> List.length target.parameters then error ("IR call to '" ^ callee ^ "' has incorrect arity");
             List.iteri (fun i arg -> if i < List.length target.parameters then
               let param = List.nth target.parameters i in
               let actual = match arg with
                 | Integer_constant {typ;_} | Parameter {typ;_} | Call {typ;_} -> typ in
               if actual <> param.typ then error ("IR call to '" ^ callee ^ "' has an argument type mismatch")) arguments;
             if typ <> target.result then error ("IR call result type mismatch for '" ^ callee ^ "'");
             if fn.permission = Pure && target.permission = General_effects then error "pure IR function calls an effectful function")
  in
  let rec verify_statements fn parameters statements = List.iter (function
    | Return (value, _) ->
        verify_expr fn parameters value;
        let typ = match value with
          | Integer_constant {typ;_} | Parameter {typ;_} | Call {typ;_} -> typ in
        if typ <> fn.result then error ("return type mismatch in IR function '" ^ fn.name ^ "'")
    | Block (body, _) -> verify_statements fn parameters body) statements
  in
  List.iter (fun fn ->
    let parameters = Hashtbl.create (List.length fn.parameters) in
    List.iter (fun (parameter : parameter) ->
      if Hashtbl.mem parameters parameter.name then error ("duplicate IR parameter '" ^ parameter.name ^ "'");
      Hashtbl.replace parameters parameter.name parameter.typ) fn.parameters;
    verify_statements fn parameters fn.body) module_;
  match List.rev !errors with [] -> Ok () | errors -> Error errors

let string_of_integer_type = function
  | Signed n -> "i" ^ string_of_int n
  | Unsigned n -> "u" ^ string_of_int n
