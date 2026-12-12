(* Backend-independent, typed Opal IR. LLVM types and instructions do not belong here. *)
type integer_type = Signed of int | Unsigned of int | Isize | Usize | F32 | F64 | Bool | Char | Void
type effect_permission = Pure | General_effects
type value_type = integer_type

type expression =
  | Integer_constant of { negative : bool; digits : string; typ : integer_type; span : Opal_span.t }
  | Float_constant of { spelling : string; typ : integer_type; span : Opal_span.t }
  | Boolean_constant of { value : bool; span : Opal_span.t }
  | Character_constant of { scalar : int; span : Opal_span.t }
  | Unary_negate of { operand : expression; typ : integer_type; span : Opal_span.t }
  | Parameter of { name : string; typ : integer_type; span : Opal_span.t }
  | Call of { callee : string; arguments : expression list; typ : integer_type; span : Opal_span.t }
type statement = Return of expression option * Opal_span.t | Expression of expression * Opal_span.t | Block of statement list * Opal_span.t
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
    | Integer_constant {typ;_} -> if not (match typ with Signed _|Unsigned _|Isize|Usize->true|_->false) then error "integer constant has a non-integer type"
    | Float_constant {typ;_} -> if typ<>F32 && typ<>F64 then error "float constant has a non-float type"
    | Boolean_constant _ -> ()
    | Character_constant {scalar;_} -> if scalar<0 || scalar>0x10ffff || (scalar>=0xd800 && scalar<=0xdfff) then error "character constant is not a Unicode scalar value"
    | Unary_negate {operand;typ;_} ->
        verify_expr fn parameters operand;
        if typ<>Signed 8 && typ<>Signed 16 && typ<>Signed 32 && typ<>Signed 64 && typ<>Signed 128 && typ<>Isize then error "unary negation has a non-signed-integer type"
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
                 | Integer_constant {typ;_} | Float_constant {typ;_} | Parameter {typ;_} | Call {typ;_} | Unary_negate {typ;_} -> typ
                 | Boolean_constant _ -> Bool | Character_constant _ -> Char in
               if actual <> param.typ then error ("IR call to '" ^ callee ^ "' has an argument type mismatch")) arguments;
             if typ <> target.result then error ("IR call result type mismatch for '" ^ callee ^ "'");
             if fn.permission = Pure && target.permission = General_effects then error "pure IR function calls an effectful function")
  in
  let rec verify_statements fn parameters unreachable statements =
    let terminated = ref false in
    List.iter (function
      | Return (value, _) ->
          if unreachable || !terminated then error ("unreachable statement in IR function '" ^ fn.name ^ "'");
          (match value,fn.result with
           | None,Void -> ()
           | None,_ -> error ("missing return value in IR function '" ^ fn.name ^ "'")
           | Some _,Void -> error ("void IR function returns a value")
           | Some value,_ -> verify_expr fn parameters value;
               let typ = match value with
                 | Integer_constant {typ;_} | Float_constant {typ;_} | Parameter {typ;_} | Call {typ;_} | Unary_negate {typ;_} -> typ
                 | Boolean_constant _ -> Bool | Character_constant _ -> Char in
               if typ <> fn.result then error ("return type mismatch in IR function '" ^ fn.name ^ "'"));
          terminated := true
      | Expression (Call {typ=Void;_} as value,_) -> verify_expr fn parameters value
      | Expression (_,_) -> error ("non-void expression used as a statement in IR function '" ^ fn.name ^ "'")
      | Block (body, _) ->
          if unreachable || !terminated then error ("unreachable statement in IR function '" ^ fn.name ^ "'");
          if verify_statements fn parameters (unreachable || !terminated) body then terminated := true
    ) statements;
    !terminated
  in
  List.iter (fun fn ->
    let parameters = Hashtbl.create (List.length fn.parameters) in
    List.iter (fun (parameter : parameter) ->
      if Hashtbl.mem parameters parameter.name then error ("duplicate IR parameter '" ^ parameter.name ^ "'");
      Hashtbl.replace parameters parameter.name parameter.typ) fn.parameters;
    ignore (verify_statements fn parameters false fn.body)) module_;
  match List.rev !errors with [] -> Ok () | errors -> Error errors

let string_of_integer_type = function
  | Signed n -> "i" ^ string_of_int n
  | Unsigned n -> "u" ^ string_of_int n
  | Isize -> "isize" | Usize -> "usize" | F32 -> "f32" | F64 -> "f64"
  | Bool -> "bool" | Char -> "char" | Void -> "void"
