open Opal_ast

type result = { diagnostics : Opal_diagnostic.t list; typed_program : Opal_ast.typed_program }
type function_info = { declaration : function_decl; parameter_types : Opal_types.variable array; return_type : Opal_types.variable }
module Expression_table=Hashtbl.Make(struct
  type t=Opal_ast.expression
  let equal a b=a==b
  let hash=Hashtbl.hash
end)

let analyze ?(pointer_bits=Sys.word_size) (program : Opal_ast.program) =
  let diagnostics=ref [] in
  let report ?(code="S0001") ?span ?notes message = diagnostics:=Opal_diagnostic.error ~code ?span ?notes message::!diagnostics in
  let warn ?(code="GEM0001") ?span ?notes message = diagnostics:=Opal_diagnostic.warning ~code ?span ?notes message::!diagnostics in
  let solver=Opal_types.create() in
  let fresh ()=match Opal_types.fresh solver with Opal_types.Variable v->v|_->assert false in
  let signatures=Hashtbl.create(List.length program) in
  let infos=List.map(fun declaration->{declaration;parameter_types=Array.of_list(List.map(fun _->fresh())declaration.parameters);return_type=fresh()})program in
  List.iter(fun info->
    let f=info.declaration in
    if Hashtbl.mem signatures f.name then report ~code:"S0002" ~span:f.name_span (Printf.sprintf "duplicate function name '%s'; function overloading is not supported" f.name)
    else Hashtbl.add signatures f.name info;
    let lower c=c>='a'&&c<='z' and digit c=c>='0'&&c<='9' in
    let rec has_double_underscore i=i+1<String.length f.name && ((f.name.[i]='_'&&f.name.[i+1]='_')||has_double_underscore(i+1)) in
    let style_ok=String.length f.name>0 && f.name.[0]<>'_' && f.name.[String.length f.name-1]<>'_' && not(has_double_underscore 0)
      && String.for_all(fun c->lower c||digit c||c='_')f.name in
    if not style_ok then warn ~span:f.name_span ~notes:["function names use lowercase ASCII words separated by single underscores"]
      (Printf.sprintf "function name '%s' does not follow the GEMlang snake_case standard" f.name)
  )infos;
  let constrain ?(code="S0003") span context left right = match Opal_types.unify left right with
    |None->()
    |Some(a,b)->report ~code ~span (Printf.sprintf "%s: incompatible types %s and %s" context (Opal_integer.type_to_string a) (Opal_integer.type_to_string b)) in
  List.iter(fun info->
    let f=info.declaration in
    List.iteri(fun i parameter->match parameter.typ with
      |None->()
      |Some typ->constrain parameter.span ("parameter '"^parameter.name^"'") (Opal_types.Variable info.parameter_types.(i)) (Opal_types.Integer_type typ))f.parameters;
    match f.return_type with
    |None->()
    |Some typ->constrain f.name_span ("return type of '"^f.name^"'") (Opal_types.Variable info.return_type) (Opal_types.Integer_type typ)
  )infos;
  (match List.filter(fun i->i.declaration.name="main")infos with
   |[]->report "program must define fn! main()"
   |info::_->let f=info.declaration in
       if f.permission<>General_effects then
         report ~span:f.name_span ~notes:["the program entry point may perform I/O and other effects, so it must declare general effect permission with 'fn!'"]
           "the program entry point must be declared with 'fn!'";
       if f.parameters<>[] then report ~span:f.name_span "main must not take parameters in the first version";
       (match f.return_type with
        |Some typ when typ<>Unsigned 8->report ~span:f.name_span "main must return u8"
        |Some _->()
        |None->constrain f.name_span "inferred return type of main" (Opal_types.Variable info.return_type) (Opal_types.Integer_type(Unsigned 8))));
  let literals=ref [] and float_variables=ref [] and unary_constraints=ref [] and void_returns=ref [] in
  let operator_constraints=ref [] and unary_operator_constraints=ref [] in
  let expression_types=Expression_table.create 128 in
  let expression_span = function
    |Integer literal->literal.span|Float literal->literal.span|Boolean(_,span)|Character(_,span)|Unary_negate(_,span)
    |Unary(_,_,span)|Grouped(_,span)|Name(_,span)|Call(_,_,span)|Float_constant(_,_,span)->span
    |Binary node->node.span
  in
  let rec expression caller environment expr =
    let inferred=match expr with
    |Integer literal->let variable=fresh() in literals:=(variable,literal)::!literals;Opal_types.Variable variable
    |Float literal->let variable=fresh() in float_variables:=(variable,literal)::!float_variables;Opal_types.Variable variable
    |Boolean _->Opal_types.Integer_type Bool
    |Character _->Opal_types.Integer_type Char
    |Float_constant(typ,_,_)->Opal_types.Integer_type typ
    |Unary_negate(Integer literal,span) ->
        let variable=fresh() in
        let negated={literal with negative=not literal.negative} in
        literals:=(variable,negated)::!literals;
        Expression_table.replace expression_types (Integer literal) (Opal_types.Variable variable);
        unary_constraints:=(Opal_types.Variable variable,span)::!unary_constraints;
        Opal_types.Variable variable
    |Unary_negate(Float literal,span) ->
        let variable=fresh() in
        float_variables:=(variable,literal)::!float_variables;
        Expression_table.replace expression_types (Float literal) (Opal_types.Variable variable);
        unary_constraints:=(Opal_types.Variable variable,span)::!unary_constraints;
        Opal_types.Variable variable
    |Unary_negate(operand,span)->
        let actual=expression caller environment operand in
        unary_constraints:=(actual,span)::!unary_constraints;
        actual
    |Grouped(operand,_)->expression caller environment operand
    |Unary(operator,operand,span)->
        let actual=expression caller environment operand in
        let result=match operator with
          |Logical_not->constrain ~code:"T0010" span "operator 'not'" actual (Opal_types.Integer_type Bool); Opal_types.Integer_type Bool
          |Bitwise_not->unary_operator_constraints:=(operator,actual,span)::!unary_operator_constraints;actual
        in result
    |Binary node->
        let left=expression caller environment node.left and right=expression caller environment node.right in
        operator_constraints:=(node.operator,left,right,node.left,node.right,node.operator_span)::!operator_constraints;
        (match node.operator with
         |Logical_and|Logical_or->
             constrain ~code:"T0010" node.operator_span "logical operator left operand" left (Opal_types.Integer_type Bool);
             constrain ~code:"T0010" node.operator_span "logical operator right operand" right (Opal_types.Integer_type Bool);
             Opal_types.Integer_type Bool
         |Equal|Not_equal|Less_than|Less_equal|Greater_than|Greater_equal->
             constrain ~code:"T0011" node.operator_span "comparison operands" left right;
             Opal_types.Integer_type Bool
         |Shift_left|Shift_right->left
         |_->constrain ~code:"T0011" node.operator_span "operator operands" left right;left)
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
               let arg_span=expression_span(List.nth args i) in
               constrain ~code:"S0013" arg_span (Printf.sprintf "argument %d to '%s'" (i+1) name) actual (Opal_types.Variable callee.parameter_types.(i)))argument_types;
             if caller.declaration.permission=Pure && callee.declaration.permission=General_effects then
               report ~code:"E0001" ~span (Printf.sprintf "pure function '%s' cannot call effectful function '%s'" caller.declaration.name name);
             Opal_types.Variable callee.return_type)
    in Expression_table.replace expression_types expr inferred;inferred
  in
  let statement_span = function Return(_,s)|Block(_,s)|Expression(_,s)->s in
  let rec statements info environment unreachable list =
    let terminated=ref false in
    List.iter(fun statement->
      if unreachable|| !terminated then report ~code:"S0023" ~span:(statement_span statement) "unreachable statement after an unconditional return";
      match statement with
      |Return(value,span)->
          (match value with
           |None->constrain ~code:"S0024" span "empty return" (Opal_types.Integer_type Void) (Opal_types.Variable info.return_type)
           |Some value->let actual=expression info environment value in
               constrain ~code:"S0020" span ("return from '"^info.declaration.name^"'") actual (Opal_types.Variable info.return_type);
               void_returns:=(actual,span)::!void_returns);
          terminated:=true
      |Expression(value,span)->
          let actual=expression info environment value in
          constrain ~code:"S0025" span "standalone call must return void" actual (Opal_types.Integer_type Void)
      |Block(body,_)->if statements info (Hashtbl.copy environment) (unreachable|| !terminated) body then terminated:=true
    )list;
    !terminated
  in
  List.iter(fun info->
    let f=info.declaration and environment=Hashtbl.create 16 in
    List.iteri(fun i (parameter:Opal_ast.parameter)->
      if Hashtbl.mem environment parameter.name then report ~code:"S0021" ~span:parameter.span (Printf.sprintf "duplicate parameter '%s'" parameter.name)
      else Hashtbl.add environment parameter.name info.parameter_types.(i))f.parameters;
    let returns=statements info environment false f.body in
    if not returns then report ~code:"S0022" ~span:f.span (Printf.sprintf "function '%s' has no return value" f.name)
  )infos;
  let literal_groups=Hashtbl.create 16 in
  List.iter(fun(variable,literal)->let root=Opal_types.root variable in let id=Opal_types.root_id root in
    let previous=Option.value ~default:(root,[]) (Hashtbl.find_opt literal_groups id) in
    Hashtbl.replace literal_groups id (fst previous,literal::snd previous))!literals;
  Hashtbl.iter(fun _ (variable,group)->if (Opal_types.root variable).binding=None then
    let inferred=match Opal_integer.default_type group with Some typ->typ|None->if List.exists(fun x->x.negative)group then Signed 128 else Unsigned 128 in
    ignore(Opal_types.unify (Opal_types.Variable variable) (Opal_types.Integer_type inferred)))literal_groups;
  List.iter(fun(variable,_)->if (Opal_types.root variable).binding=None then
    ignore(Opal_types.unify (Opal_types.Variable variable) (Opal_types.Integer_type F64)))!float_variables;
  List.iter(fun(variable,literal)->match Opal_types.resolve(Opal_types.Variable variable)with
    |Some(F32|F64 as typ)->
        let invalid=try match typ with
          |F32->not(Opal_float.f32_finite(Opal_float.f32_bits literal.spelling))
          |F64->not(Opal_float.f64_finite(Opal_float.f64_bits literal.spelling))
          |_->true
        with Failure _->true in
        if invalid then report ~code:"F0001" ~span:literal.span ("floating-point literal is outside the finite range of "^Opal_integer.type_to_string typ)
    |Some typ->report ~code:"T0003" ~span:literal.span ("floating-point literal cannot have type "^Opal_integer.type_to_string typ)
    |None->())!float_variables;
  List.iter(fun(term,span)->match Opal_types.resolve term with
    |Some(Signed _|Isize|F32|F64)->()
    |Some typ->report ~code:"T0002" ~span ("unary '-' requires a signed integer or float, found "^Opal_integer.type_to_string typ)
    |None->())!unary_constraints;
  let is_integer = function Signed _|Unsigned _|Isize|Usize->true|_->false in
  let is_float = function F32|F64->true|_->false in
  let resolved_type term=Opal_types.resolve term in
  let effective_integer_type = function
    |Isize->Some(Signed pointer_bits)|Usize->Some(Unsigned pointer_bits)
    |((Signed _|Unsigned _) as t)->Some t|_->None in
  List.iter(fun(operator,left,right,_left_expr,right_expr,span)->match resolved_type left,resolved_type right with
    |Some l,Some r when l=r ->
        let valid=match operator with
        |Add|Subtract|Multiply|Divide->is_integer l||is_float l
        |Remainder->is_integer l
        |Shift_left|Shift_right->is_integer l && ((match r with Unsigned _|Usize->true|_->false) || (match right_expr with Integer literal->not literal.negative|_->false))
        |Bitwise_and|Bitwise_xor|Bitwise_or->is_integer l
        |Equal|Not_equal->is_integer l||is_float l||l=Bool||l=Char
        |Less_than|Less_equal|Greater_than|Greater_equal->is_integer l||is_float l||l=Char
        |Logical_and|Logical_or->l=Bool
        in if not valid then report ~code:"T0012" ~span (Printf.sprintf "operator is not defined for %s operands" (Opal_integer.type_to_string l))
    |Some l,Some r when (match operator with Shift_left|Shift_right->true|_->false) ->
        if not(is_integer l && ((match r with Unsigned _|Usize->true|_->false) || (match right_expr with Integer literal->not literal.negative|_->false))) then
          report ~code:"T0012" ~span "shift requires an integer left operand and an unsigned integer shift count"
    |Some _,Some _->()
    |_->())!operator_constraints;
  List.iter(fun(operator,operand,span)->match resolved_type operand with
    |Some typ when operator=Bitwise_not && not(is_integer typ)->report ~code:"T0012" ~span "bitwise '~' requires an integer operand"
    |_->())!unary_operator_constraints;
  let rec integer_constant = function
    |Integer literal->Some(literal.negative,Opal_integer.literal_value literal)
    |Grouped(inner,_)->integer_constant inner
    |Unary_negate(inner,_)->Option.map(fun(negative,value)->(not negative && value<>"0",value))(integer_constant inner)
    |Binary node->(match integer_constant node.left,integer_constant node.right with
      |Some a,Some b->(try Some(match node.operator with
        |Add->Opal_integer.signed_add a b|Subtract->Opal_integer.signed_sub a b|Multiply->Opal_integer.signed_multiply a b
        |Divide->fst(Opal_integer.signed_divide a b)|Remainder->snd(Opal_integer.signed_divide a b)
        |_->raise Exit)with _->None)
      |_->None)
    |_->None in
  let rec float_constant = function
    |Float literal->(try Some(float_of_string(String.concat ""(String.split_on_char '_' literal.spelling)))with _->None)
    |Grouped(inner,_)->float_constant inner
    |Unary_negate(inner,_)->Option.map (~-.) (float_constant inner)
    |Binary node->(match float_constant node.left,float_constant node.right with
      |Some a,Some b->(match node.operator with Add->Some(a+.b)|Subtract->Some(a-.b)|Multiply->Some(a*.b)|Divide->Some(a/.b)|_->None)
      |_->None)
    |Float_constant(_typ,name,_)->Some(if name="INFINITY" then infinity else nan)
    |_->None in
  let decimal_is_exact spelling =
    let s=String.concat ""(String.split_on_char '_' spelling) in
    if String.length s>=2 && String.sub s 0 2="0x" then true else
    let mantissa,exponent=match String.index_opt s 'e' with Some i->String.sub s 0 i,(try int_of_string(String.sub s (i+1)(String.length s-i-1))with _->0)|None->(match String.index_opt s 'E' with Some i->String.sub s 0 i,(try int_of_string(String.sub s (i+1)(String.length s-i-1))with _->0)|None->s,0) in
    let digits,scale=match String.index_opt mantissa '.' with Some i->String.sub mantissa 0 i ^ String.sub mantissa (i+1)(String.length mantissa-i-1),String.length mantissa-i-1-exponent|None->mantissa, -exponent in
    if String.for_all(fun c->c='0')digits || scale<=0 then true else
    let rec divide_fives value remaining =
      if remaining=0 then true else
      let n=ref 0 and result=Bytes.make(String.length value)'0' in
      for i=0 to String.length value-1 do let v= !n*10+Char.code value.[i]-48 in Bytes.set result i(Char.chr(48+v/5));n:=v mod 5 done;
      if !n<>0 then false else divide_fives (Opal_integer.normalize(Bytes.to_string result)) (remaining-1)
    in divide_fives digits scale in
  let rec inspect_constants expression =
    (match expression with
     |Binary node ->
         inspect_constants node.left;inspect_constants node.right;
         (match node.operator,Opal_types.resolve(Option.value ~default:(Opal_types.Integer_type(Signed 32))(Expression_table.find_opt expression_types node.left)),Opal_types.resolve(Option.value ~default:(Opal_types.Integer_type(Signed 32))(Expression_table.find_opt expression_types node.right)) with
          |(Divide|Remainder),_,_ when (match integer_constant node.right with Some(_,d)->d="0"|_->false) ->
              report ~code:"C0001" ~span:node.operator_span "division or remainder by a compile-time zero is not allowed"
          |Divide,Some(F32|F64),Some(F32|F64) when (match float_constant node.right with Some f->f=0.|None->false) ->
              report ~code:"C0001" ~span:node.operator_span "floating-point division by a compile-time zero is not allowed"
          |_->());
         (match node.operator,integer_constant node.left,integer_constant node.right,Expression_table.find_opt expression_types node.left with
          |(Divide|Remainder),Some(true,left),Some(true,right),Some left_type when right="1" ->
              (match Opal_types.resolve left_type with
               |Some typ->(match effective_integer_type typ with
                 |Some(Signed width) when left=Opal_integer.power_of_two(width-1)->report ~code:"C0003" ~span:node.operator_span "signed minimum divided or reduced by -1 overflows its result type"
                 |_->())|None->())
          |_->());
         (match integer_constant expression,Expression_table.find_opt expression_types expression with
          |Some(negative,digits),Some term->(match Opal_types.resolve term with
             |Some typ->(match effective_integer_type typ with
               |Some effective when not(Opal_integer.literal_fits effective {negative;digits;span=node.span})->report ~code:"I0002" ~span:node.span (Printf.sprintf "constant expression result %s does not fit %s" (if negative then "-"^digits else digits) (Opal_integer.type_to_string typ))
               |_->())|None->())|_->());
         (match node.operator,integer_constant node.right,Expression_table.find_opt expression_types node.left with
          |(Shift_left|Shift_right),Some(false,count),Some left_type->
              (match Opal_types.resolve left_type with
               |Some typ->let width=match effective_integer_type typ with Some(Signed n|Unsigned n)->n|_->0 in
                   if width>0 && Opal_integer.compare count(string_of_int width)>=0 then report ~code:"C0002" ~span:node.operator_span (Printf.sprintf "constant shift amount %s must be smaller than the operand width (%d bits)" count width)
               |None->())
          |_->());
         (match node.operator with Equal|Not_equal ->
            let risky expr=match expr with
              |Float literal -> (try float_of_string(String.concat ""(String.split_on_char '_' literal.spelling))<>0. && not(decimal_is_exact literal.spelling) with _->false)
              |Binary{operator=(Add|Subtract|Multiply|Divide);_}->true|_->false in
            if risky node.left||risky node.right then warn ~code:"F0002" ~span:node.operator_span "exact equality comparison may be affected by floating-point rounding"
          |_->())
     |Grouped(inner,_)->inspect_constants inner|Unary(_,inner,_)|Unary_negate(inner,_)->inspect_constants inner
     |Call(_,args,_)->List.iter inspect_constants args|_->()) in
  List.iter(fun info->List.iter(function Return(Some expr,_)|Expression(expr,_)->inspect_constants expr|Block(body,_)->ignore body|_->())info.declaration.body)infos;
  List.iter(fun(term,span)->if Opal_types.resolve term=Some Void then
    report ~code:"S0026" ~span "a void function must use 'return' without an expression")!void_returns;
  List.iter(fun(variable,literal)->match Opal_types.resolve(Opal_types.Variable variable)with
    |Some typ->(match effective_integer_type typ with
       |Some effective when not(Opal_integer.literal_fits effective literal)->
          report ~code:"I0001" ~span:literal.span (Printf.sprintf "integer literal %s does not fit %s (valid range: %s)" (Opal_integer.to_string literal) (Opal_integer.type_to_string typ) (Opal_integer.range_string effective))
       |None->report ~code:"T0003" ~span:literal.span ("integer literal cannot have type "^Opal_integer.type_to_string typ)
       |_->())
    |None->())!literals;
  let unresolved=Hashtbl.create 16 in
  List.iter(fun info->
    List.iteri(fun i (parameter:Opal_ast.parameter)->let variable=info.parameter_types.(i) in if (Opal_types.root variable).binding=None then
      let root=Opal_types.root variable in Hashtbl.replace unresolved (Opal_types.root_id root) (parameter.span,Printf.sprintf "cannot infer type of parameter '%s' in function '%s'" parameter.name info.declaration.name))info.declaration.parameters;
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
      |Float literal->Typed_float(literal,typ)
      |Boolean(value,span)->Typed_boolean(value,span)
      |Character(scalar,span)->Typed_character(scalar,span)
      |Unary_negate(operand,span)->Typed_unary_negate(typed_expression operand,typ,span)
      |Unary(operator,operand,span)->Typed_unary(operator,typed_expression operand,typ,span)
      |Binary node->Typed_binary(typed_expression node.left,node.operator,typed_expression node.right,typ,node.span)
      |Grouped(operand,_)->typed_expression operand
      |Name(name,span)->Typed_parameter(name,typ,span)
      |Call(name,args,span)->Typed_call(name,List.map typed_expression args,typ,span)
      |Float_constant(typ,name,span)->Typed_float_constant(typ,name,span)
    in
    let rec typed_statements statements=List.map(function
      |Return(value,span)->Typed_return(Option.map typed_expression value,span)
      |Expression(value,span)->Typed_expression(typed_expression value,span)
      |Block(body,span)->Typed_block(typed_statements body,span))statements
    in
    List.map(fun info->{typed_name=info.declaration.name;typed_name_span=info.declaration.name_span;
      typed_permission=info.declaration.permission;
      typed_parameters=List.mapi(fun i (parameter:Opal_ast.parameter)->{typed_name=parameter.name;typed_type=resolve info.parameter_types.(i);typed_span=parameter.span})info.declaration.parameters;
      typed_return_type=resolve info.return_type;typed_body=typed_statements info.declaration.body;
      typed_documentation=info.declaration.documentation;typed_span=info.declaration.span})infos
  in
  {diagnostics;typed_program}
