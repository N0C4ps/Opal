open Opal_ast

type result = { diagnostics : Opal_diagnostic.t list; typed_program : Opal_ast.typed_program }
type function_info = { declaration : function_decl; parameter_types : Opal_types.variable array; return_type : Opal_types.variable }
module Expression_table=Hashtbl.Make(struct
  type t=Opal_ast.expression
  let equal a b=a==b
  let hash=Hashtbl.hash
end)

let analyze (program : Opal_ast.program) =
  let diagnostics=ref [] in
  let report ?(code="S0001") ?span message = diagnostics:=Opal_diagnostic.error ~code ?span message::!diagnostics in
  let warn ?(code="GEM0001") ?span ?notes message = diagnostics:=Opal_diagnostic.warning ~code ?span ?notes message::!diagnostics in
  let solver=Opal_types.create() in
  let fresh ()=match Opal_types.fresh solver with Opal_types.Variable v->v|_->assert false in
  let signatures=Hashtbl.create(List.length program) in
  let infos=List.map(fun declaration->{declaration;parameter_types=Array.of_list(List.map(fun _->fresh())declaration.parameters);return_type=fresh()})program in
  let info_list=ref [] in
  List.iter(fun info->
    let f=info.declaration in
    if Hashtbl.mem signatures f.name then
      report ~code:"S0002" ~span:f.name_span (Printf.sprintf "duplicate function name '%s'; function overloading is not supported" f.name)
    else Hashtbl.add signatures f.name info;
    info_list:=info::!info_list;
    let lower c=c>='a'&&c<='z' in
    let digit c=c>='0'&&c<='9' in
    let rec has_double_underscore i=i+1<String.length f.name && ((f.name.[i]='_'&&f.name.[i+1]='_')||has_double_underscore(i+1)) in
    let style_ok=String.length f.name>0 && f.name.[0]<>'_' && f.name.[String.length f.name-1]<>'_' && not(has_double_underscore 0)
      && String.for_all(fun c->lower c||digit c||c='_')f.name in
    if not style_ok then warn ~span:f.name_span ~notes:["function names use lowercase ASCII words separated by single underscores"]
      (Printf.sprintf "function name '%s' does not follow the GEMlang snake_case standard" f.name)
  )infos;
  let infos=List.rev !info_list in
  let constrain ?(code="S0003") span context left right = match Opal_types.unify left right with
    | None->()
    | Some(a,b)->report ~code ~span (Printf.sprintf "%s: incompatible integer types %s and %s" context (Opal_integer.type_to_string a) (Opal_integer.type_to_string b)) in
  List.iter(fun info->
    let f=info.declaration in
    List.iteri(fun i parameter->match parameter.typ with
      |None->()
      |Some typ->constrain parameter.span ("parameter '"^parameter.name^"'") (Opal_types.Variable info.parameter_types.(i)) (Opal_types.Integer_type typ))f.parameters;
    (match f.return_type with None->()|Some typ->constrain f.name_span ("return type of '"^f.name^"'") (Opal_types.Variable info.return_type) (Opal_types.Integer_type typ))
  )infos;
  let mains=List.filter(fun info->info.declaration.name="main")infos in
  (match mains with
   |[]->report "program must define fn! main()"
   |info::_->let f=info.declaration in
       if f.permission<>General_effects then report ~span:f.name_span "main must be declared with fn! because it is the effectful program entry point";
       if f.parameters<>[] then report ~span:f.name_span "main must not take parameters in the first version";
       (match f.return_type with
        |Some typ when typ<>Unsigned 8->report ~span:f.name_span "main must return u8"
        |Some _->()
        |None->constrain f.name_span "inferred return type of main" (Opal_types.Variable info.return_type) (Opal_types.Integer_type(Unsigned 8))));
  let literals=ref [] in
  let expression_types=Expression_table.create 128 in
  let rec expression caller environment expr =
    let inferred=match expr with
    |Integer literal->let variable=fresh() in literals:=(variable,literal)::!literals;Opal_types.Variable variable
    |Name(name,span)->(match Hashtbl.find_opt environment name with
        |Some variable->Opal_types.Variable variable
        |None->report ~code:"S0010" ~span (Printf.sprintf "unknown parameter or value '%s'" name);Opal_types.Integer_type(Signed 32))
    |Call(name,args,span)->
        let argument_types=List.map(expression caller environment)args in
        (match Hashtbl.find_opt signatures name with
         |None->report ~code:"S0011" ~span (Printf.sprintf "call to unknown function '%s'" name);Opal_types.Integer_type(Signed 32)
         |Some callee->
             if List.length args<>Array.length callee.parameter_types then
               report ~code:"S0012" ~span (Printf.sprintf "function '%s' expects %d argument%s but received %d" name (Array.length callee.parameter_types) (if Array.length callee.parameter_types=1 then "" else "s") (List.length args));
             List.iteri(fun i actual->if i<Array.length callee.parameter_types then
               let arg_span=match List.nth args i with Integer x->x.span|Name(_,s)|Call(_,_,s)->s in
               constrain ~code:"S0013" arg_span (Printf.sprintf "argument %d to '%s'" (i+1) name) actual (Opal_types.Variable callee.parameter_types.(i)))argument_types;
             if caller.declaration.permission=Pure && callee.declaration.permission=General_effects then
               report ~code:"E0001" ~span (Printf.sprintf "pure function '%s' cannot call effectful function '%s'" caller.declaration.name name);
             Opal_types.Variable callee.return_type)
    in Expression_table.replace expression_types expr inferred;inferred
  in
  let rec statements info environment list = List.iter(fun statement->match statement with
    |Return(value,span)->let actual=expression info environment value in
        constrain ~code:"S0020" span ("return from '"^info.declaration.name^"'") actual (Opal_types.Variable info.return_type)
    |Block(body,_)->statements info (Hashtbl.copy environment) body)list
  in
  List.iter(fun info->
    let f=info.declaration and environment=Hashtbl.create 16 in
    List.iteri(fun i (parameter:Opal_ast.parameter)->
      if Hashtbl.mem environment parameter.name then report ~code:"S0021" ~span:parameter.span (Printf.sprintf "duplicate parameter '%s'" parameter.name)
      else Hashtbl.add environment parameter.name info.parameter_types.(i)
    )f.parameters;
    statements info environment f.body;
    let rec contains_return body=List.exists(function Return _->true|Block(xs,_)->contains_return xs)body in
    if not(contains_return f.body) then report ~code:"S0022" ~span:f.span (Printf.sprintf "function '%s' has no return value" f.name)
  )infos;
  let literal_groups=Hashtbl.create 16 in
  List.iter(fun(variable,literal)->let root=Opal_types.root variable in let id=Opal_types.root_id root in
    let previous=Option.value ~default:(root,[]) (Hashtbl.find_opt literal_groups id) in
    Hashtbl.replace literal_groups id (fst previous,literal::snd previous))!literals;
  Hashtbl.iter(fun _ (variable,group)->if (Opal_types.root variable).binding=None then
    let inferred=match Opal_integer.default_type group with Some typ->typ|None->if List.exists(fun x->x.negative)group then Signed 128 else Unsigned 128 in
    ignore(Opal_types.unify (Opal_types.Variable variable) (Opal_types.Integer_type inferred)))literal_groups;
  List.iter(fun(variable,literal)->match Opal_types.resolve(Opal_types.Variable variable)with
    |Some typ when not(Opal_integer.literal_fits typ literal)->
        report ~code:"I0001" ~span:literal.span (Printf.sprintf "integer literal %s does not fit %s (valid range: %s)" (Opal_integer.to_string literal) (Opal_integer.type_to_string typ) (Opal_integer.range_string typ))
    |_->())!literals;
  let unresolved=Hashtbl.create 16 in
  List.iter(fun info->
    List.iteri(fun i (parameter:Opal_ast.parameter)->let variable=info.parameter_types.(i) in if (Opal_types.root variable).binding=None then
      let root=Opal_types.root variable in Hashtbl.replace unresolved (Opal_types.root_id root) (parameter.span,Printf.sprintf "cannot infer integer type of parameter '%s' in function '%s'" parameter.name info.declaration.name))info.declaration.parameters;
    let variable=info.return_type in if (Opal_types.root variable).binding=None then
      let root=Opal_types.root variable in Hashtbl.replace unresolved (Opal_types.root_id root) (info.declaration.name_span,Printf.sprintf "cannot infer return type of function '%s'; add a return type annotation or constrain it through calls" info.declaration.name)
  )infos;
  Hashtbl.iter(fun _ (span,message)->report ~code:"T0001" ~span message)unresolved;
  let compare_diagnostic a b=match a.Opal_diagnostic.span,b.Opal_diagnostic.span with
    |Some x,Some y->let by_file=String.compare x.file y.file in if by_file<>0 then by_file else let by_line=Int.compare x.start_pos.line y.start_pos.line in if by_line<>0 then by_line else Int.compare x.start_pos.column y.start_pos.column
    |None,None->0|None,Some _-> -1|Some _,None->1 in
  let diagnostics=List.stable_sort compare_diagnostic (List.rev !diagnostics) in
  let typed_program=if Opal_diagnostic.has_errors diagnostics then [] else
    let resolve variable=Option.value ~default:(Signed 32) (Opal_types.resolve(Opal_types.Variable variable)) in
    let rec typed_expression expr=
      let typ=match Expression_table.find_opt expression_types expr with Some term->Option.value ~default:(Signed 32)(Opal_types.resolve term)|None->Signed 32 in
      match expr with
      |Integer literal->Typed_integer(literal,typ)
      |Name(name,span)->Typed_parameter(name,typ,span)
      |Call(name,args,span)->Typed_call(name,List.map typed_expression args,typ,span)
    in
    let rec typed_statements statements=List.map(function
      |Return(value,span)->Typed_return(typed_expression value,span)
      |Block(body,span)->Typed_block(typed_statements body,span))statements
    in
    List.map(fun info->{typed_name=info.declaration.name;typed_name_span=info.declaration.name_span;
      typed_permission=info.declaration.permission;
      typed_parameters=List.mapi(fun i (parameter:Opal_ast.parameter)->{typed_name=parameter.name;typed_type=resolve info.parameter_types.(i);typed_span=parameter.span})info.declaration.parameters;
      typed_return_type=resolve info.return_type;typed_body=typed_statements info.declaration.body;
      typed_documentation=info.declaration.documentation;typed_span=info.declaration.span})infos
  in
  {diagnostics;typed_program}
