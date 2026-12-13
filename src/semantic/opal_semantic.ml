open Opal_ast

type result = { diagnostics : Opal_diagnostic.t list; typed_program : Opal_ast.typed_program }
type function_info = { declaration : function_decl; parameter_types : Opal_types.variable array; return_type : Opal_types.variable }
type local_info = { local_id : int; local_name : string; local_kind : binding_kind; local_type : Opal_types.term;
  mutable initialized : bool; mutable assigned : bool; mutable used : bool; local_span : Opal_span.t; is_parameter : bool;
  constant_value : Opal_ast.expression option; mutable constant_state : int }
type flow_event = Flow_event of Opal_flow.event | Flow_terminate
module Expression_table=Hashtbl.Make(struct
  type t=Opal_ast.expression
  let equal a b=a==b
  let hash=Hashtbl.hash
end)

let analyze ?(pointer_bits=Sys.word_size) ?(target=Opal_target.Hosted) ?(constants=[]) (program : Opal_ast.program) =
  let diagnostics=ref [] in
  let report ?(code="S0001") ?span ?notes message = diagnostics:=Opal_diagnostic.error ~code ?span ?notes message::!diagnostics in
  let warn ?(code="GEM0001") ?span ?notes message = diagnostics:=Opal_diagnostic.warning ~code ?span ?notes message::!diagnostics in
  let solver=Opal_types.create() in
  let fresh ()=match Opal_types.fresh solver with Opal_types.Variable v->v|_->assert false in
  let signatures=Hashtbl.create(List.length program) in
  let infos=List.map(fun declaration->{declaration;parameter_types=Array.of_list(List.map(fun _->fresh())declaration.parameters);return_type=fresh()})program in
  List.iter(fun info->
    let f=info.declaration in
    if f.name="debug_print" then report ~code:"S0004" ~span:f.name_span "'debug_print' is a compiler intrinsic and cannot be declared as a function";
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
  let compound_zero_checks=ref [] in
  let expression_types=Expression_table.create 128 in
  let local_references=Expression_table.create 128 in
  let constant_references=Expression_table.create 32 in
  let debug_print_calls=Expression_table.create 16 in
  let all_locals=ref [] in
  let assignment_targets=Hashtbl.create 32 in
  let current_flow_events=ref [] in
  let emit_flow event=current_flow_events:=Flow_event event::!current_flow_events in
  let next_local_id=ref 0 in
  let fresh_local_id ()=let id= !next_local_id in incr next_local_id;id in
  let global_constants=Hashtbl.create(List.length constants) in
  let constant_depth=ref 0 in
  let with_constant f=incr constant_depth;Fun.protect ~finally:(fun()->decr constant_depth) f in
  let expression_span = function
    |Integer literal->literal.span|Float literal->literal.span|Boolean(_,span)|Character(_,span)|Unary_negate(_,span)
    |Format_string(_,span)
    |Unary(_,_,span)|Grouped(_,span)|Name(_,span)|Call(_,_,span)|Float_constant(_,_,span)->span
    |Binary node->node.span
  in
  let rec fold_integer_constant expr =
    let mk value span = Integer {negative=(String.length value>0 && value.[0]='-');digits=(if String.length value>0 && value.[0]='-' then String.sub value 1 (String.length value-1) else value);span} in
    match expr with
    |Grouped(inner,span)->(match fold_integer_constant inner with Integer _ as value->value|_->Grouped(inner,span))
    |Unary_negate(Integer literal,_span)->Integer{literal with negative=not literal.negative}
    |Binary node ->
        (match fold_integer_constant node.left,fold_integer_constant node.right with
         |Integer left,Integer right when node.operator=Add || node.operator=Subtract || node.operator=Multiply || node.operator=Divide || node.operator=Remainder ->
             (try let a=left.negative,Opal_integer.literal_value left and b=right.negative,Opal_integer.literal_value right in
               let negative,digits=match node.operator with
                 |Add->Opal_integer.signed_add a b|Subtract->Opal_integer.signed_sub a b|Multiply->Opal_integer.signed_multiply a b
                 |Divide->Opal_integer.signed_divide a b |> fst|Remainder->Opal_integer.signed_divide a b |> snd|_->raise Exit in
               mk ((if negative && digits<>"0" then "-" else "")^digits) node.span
             with _->Binary{node with left=fold_integer_constant node.left;right=fold_integer_constant node.right})
         |left,right->Binary{node with left;right})
    |_->expr
  in
  let rec compile_time_argument environment = function
    |Integer _|Float _|Boolean _|Character _|Float_constant _->true
    |Format_string _->false
    |Name(name,_)->(match Hashtbl.find_opt environment name with Some binding->binding.local_kind=Constant|None->Hashtbl.mem global_constants name)
    |Grouped(inner,_)|Unary_negate(inner,_)|Unary(_,inner,_)->compile_time_argument environment inner
    |Binary node->compile_time_argument environment node.left && compile_time_argument environment node.right
    |Call(name,args,_)->(match Hashtbl.find_opt signatures name with Some target->target.declaration.permission=Pure && List.for_all(compile_time_argument environment)args|None->false)
  in
  let expand_known_constants environment expr =
    let rec aux seen = function
      |Name(name,_) as expr ->
          let binding=match Hashtbl.find_opt environment name with Some local when local.local_kind=Constant->Some local
            |_->Hashtbl.find_opt global_constants name in
          (match binding with Some ({constant_value=Some value;_} as local) when not(List.memq local seen)->aux(local::seen)value|_->expr)
      |Grouped(value,span)->Grouped(aux seen value,span)
      |Unary_negate(value,span)->Unary_negate(aux seen value,span)
      |Unary(op,value,span)->Unary(op,aux seen value,span)
      |Binary node->Binary{node with left=aux seen node.left;right=aux seen node.right}
      |Call(name,args,span)->Call(name,List.map(aux seen)args,span)
      |expr->expr
    in aux [] expr
  in
  List.iter(fun declaration ->
    if Hashtbl.mem global_constants declaration.binding_name || List.exists(fun fn->fn.name=declaration.binding_name)program then
      report ~code:"V0012" ~span:declaration.binding_name_span (Printf.sprintf "duplicate name '%s' in module scope" declaration.binding_name)
    else let name=declaration.binding_name in
      let rec doubled i=i+1<String.length name && ((name.[i]='_'&&name.[i+1]='_')||doubled(i+1)) in
      if String.exists(fun c->c>='a'&&c<='z')name || (String.length name>0 && (name.[0]='_' || name.[String.length name-1]='_')) || doubled 0 then
        warn ~span:declaration.binding_name_span (Printf.sprintf "constant name '%s' does not follow the GEMlang SCREAMING_SNAKE_CASE standard" name);
      let typ=match declaration.binding_type with Some typ->Opal_types.Integer_type typ|None->Opal_types.Variable(fresh()) in
      let binding={local_id=fresh_local_id();local_name=declaration.binding_name;local_kind=Constant;local_type=typ;
        initialized=true;assigned=false;used=false;local_span=declaration.binding_name_span;is_parameter=false;
        constant_value=Option.map fold_integer_constant declaration.binding_initializer;constant_state=0} in
      all_locals:=binding::!all_locals;Hashtbl.add global_constants declaration.binding_name binding
  ) constants;
  let rec expression caller environment expr =
    let inferred=match expr with
    |Integer literal->let variable=fresh() in literals:=(variable,literal)::!literals;Opal_types.Variable variable
    |Float literal->let variable=fresh() in float_variables:=(variable,literal)::!float_variables;Opal_types.Variable variable
    |Boolean _->Opal_types.Integer_type Bool
    |Character _->Opal_types.Integer_type Char
    |Float_constant(typ,_,_)->Opal_types.Integer_type typ
    |Format_string(_,span)->report ~code:"S0030" ~span "a quoted format string is only valid as the first argument to debug_print";Opal_types.Integer_type Void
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
        |Some binding->binding.used<-true;
            if binding.local_kind<>Constant then emit_flow(Opal_flow.Read{id=binding.local_id;name;span});
            if !constant_depth>0 && binding.local_kind<>Constant then report ~code:"V0010" ~span (Printf.sprintf "compile-time constant cannot depend on runtime value '%s'" name);
            if binding.local_kind=Constant then (match binding.constant_value with
              |Some value->
                  if binding.constant_state=1 then report ~code:"V0011" ~span (Printf.sprintf "cyclic constant definition involving '%s'" name)
                  else if binding.constant_state=0 then begin
                    binding.constant_state<-1;
                    let actual=with_constant(fun()->expression caller environment value) in
                    constrain ~code:"V0004" binding.local_span ("constant '"^name^"'") actual binding.local_type;
                    binding.constant_state<-2
                  end;
                  Expression_table.replace constant_references expr value
              |None->());
            Expression_table.replace local_references expr binding;
            binding.local_type
        |None->(match Hashtbl.find_opt global_constants name with
          |Some binding->binding.used<-true;
              (match binding.constant_value with
               |Some value->
                   if binding.constant_state=1 then report ~code:"V0011" ~span (Printf.sprintf "cyclic constant definition involving '%s'" name)
                   else if binding.constant_state=0 then begin
                     binding.constant_state<-1;
                     let actual=with_constant(fun()->expression caller environment value) in
                     constrain ~code:"V0004" binding.local_span ("constant '"^name^"'") actual binding.local_type;
                     binding.constant_state<-2
                   end;
                   Expression_table.replace constant_references expr value
               |None->());
              binding.local_type
          |None->report ~code:"S0010" ~span (Printf.sprintf "unknown parameter or value '%s'" name);Opal_types.Integer_type(Signed 32)))
    |Call("debug_print",args,span) as call->
        if caller.declaration.permission=Pure then report ~code:"E0001" ~span "pure functions cannot call effectful debug_print; declare the caller with 'fn!'";
        if !constant_depth>0 then report ~code:"V0013" ~span "debug_print cannot run during compile-time constant evaluation";
        (match target with Opal_target.Hosted->()|_->report ~code:"E0002" ~span "debug_print is available only for hosted targets");
        (match args with
         |Format_string(raw,format_span)::values->
             let decoded=match Opal_debug_format.decode raw with
               |Ok text->text|Error message->report ~code:"S0031" ~span:format_span message;"" in
             if String.contains decoded '\000' then report ~code:"S0036" ~span:format_span "debug_print format strings cannot contain a null byte";
             let pieces,holes=match Opal_debug_format.parse decoded with
               |Ok parsed->parsed|Error message->report ~code:"S0032" ~span:format_span message;[],0 in
             if holes<>List.length values then report ~code:"S0033" ~span:format_span
               (Printf.sprintf "debug_print format has %d value placeholder%s but %d value argument%s were supplied"
                 holes (if holes=1 then "" else "s") (List.length values) (if List.length values=1 then "" else "s"));
             ignore(List.map(expression caller environment)values);
             Expression_table.replace debug_print_calls call (decoded,values,pieces);
             Opal_types.Integer_type Void
         |_->report ~code:"S0035" ~span "debug_print expects a quoted format string as its first argument";
             List.iter(fun arg->ignore(expression caller environment arg))args;Opal_types.Integer_type Void)
    |Call(name,args,span)->
        let argument_types=List.map(expression caller environment)args in
        (match Hashtbl.find_opt signatures name with
         |None->report ~code:"S0011" ~span (Printf.sprintf "call to unknown function '%s'" name);Opal_types.Integer_type(Signed 32)
         |Some callee->
             if !constant_depth>0 && callee.declaration.permission=General_effects then
               report ~code:"V0013" ~span (Printf.sprintf "compile-time constant cannot call effectful function '%s'" name);
             if List.length args<>Array.length callee.parameter_types then
               report ~code:"S0012" ~span (Printf.sprintf "function '%s' expects %d argument%s but received %d" name (Array.length callee.parameter_types) (if Array.length callee.parameter_types=1 then "" else "s") (List.length args));
             List.iteri(fun i actual->if i<Array.length callee.parameter_types then
               let arg_span=expression_span(List.nth args i) in
               constrain ~code:"S0013" arg_span (Printf.sprintf "argument %d to '%s'" (i+1) name) actual (Opal_types.Variable callee.parameter_types.(i)))argument_types;
             if caller.declaration.permission=Pure && callee.declaration.permission=General_effects then
               report ~code:"E0001" ~span (Printf.sprintf "pure function '%s' cannot call effectful function '%s'" caller.declaration.name name);
             if !constant_depth>0 && callee.declaration.permission=Pure then begin
               if not(List.for_all(compile_time_argument environment)args) then
                 report ~code:"V0014" ~span (Printf.sprintf "arguments to pure function '%s' are not compile-time constants" name);
               if List.length args<>List.length callee.declaration.parameters then Opal_types.Variable callee.return_type else
               let values=Hashtbl.create(List.length args) in
               List.iter2(fun (parameter:Opal_ast.parameter) argument->Hashtbl.replace values parameter.name (ref(Some(expand_known_constants environment argument))))callee.declaration.parameters args;
               let rec substitute = function
                 |Name(name,_) as original->(match Hashtbl.find_opt values name with Some value->Option.value ~default:original !value|None->original)
                 |Grouped(value,sp)->Grouped(substitute value,sp)|Unary_negate(value,sp)->Unary_negate(substitute value,sp)
                 |Unary(op,value,sp)->Unary(op,substitute value,sp)
                 |Binary node->Binary{node with left=substitute node.left;right=substitute node.right}
                 |Call(fn,args,sp)->Call(fn,List.map substitute args,sp)|other->other
               in
               let rec evaluate_statements local_values = function
                 |[]->None
                 |Return(Some value,_)::_->Some(fold_integer_constant(substitute value))
                 |Return(None,_)::_->None
                 |Define declaration::rest->
                     let initial=Option.map (fun value->fold_integer_constant(substitute value)) declaration.binding_initializer in
                     Hashtbl.replace local_values declaration.binding_name (ref initial);
                     evaluate_statements local_values rest
                 |Assign assignment::rest->
                     (match Hashtbl.find_opt local_values assignment.assignment_name with
                      |None->()
                      |Some target->
                          let rhs=substitute assignment.assignment_value in
                          let next=match assignment.assignment_operator,!target with
                            |Set,_->Some(fold_integer_constant rhs)
                            |_,Some left->let operator=match assignment.assignment_operator with
                              |Add_assign->Add|Subtract_assign->Subtract|Multiply_assign->Multiply|Divide_assign->Divide|Remainder_assign->Remainder
                              |Bitwise_and_assign->Bitwise_and|Bitwise_or_assign->Bitwise_or|Bitwise_xor_assign->Bitwise_xor
                              |Shift_left_assign->Shift_left|Shift_right_assign->Shift_right|Set->assert false in
                              Some(fold_integer_constant(Binary{left;operator;right=rhs;operator_span=assignment.assignment_name_span;span=assignment.assignment_span}))
                            |_,None->None in target:=next);
                     evaluate_statements local_values rest
                 |Expression(value,_)::rest->ignore(with_constant(fun()->expression caller environment (substitute value)));evaluate_statements local_values rest
                 |Block(body,_)::rest->
                     (match evaluate_statements (Hashtbl.copy local_values) body with Some value->Some value|None->evaluate_statements local_values rest)
               in
               (match evaluate_statements values callee.declaration.body with
                |Some expanded->
                    let actual=with_constant(fun()->expression caller environment expanded) in
                    constrain ~code:"V0015" span (Printf.sprintf "compile-time result of '%s'" name) actual (Opal_types.Variable callee.return_type);
                    Expression_table.replace constant_references expr expanded;
                    actual
                |None->report ~code:"V0016" ~span (Printf.sprintf "pure function '%s' did not produce a compile-time value" name);
                    Opal_types.Variable callee.return_type)
             end else Opal_types.Variable callee.return_type)
    in Expression_table.replace expression_types expr inferred;inferred
  in
  let statement_span = function Return(_,s)|Block(_,s)|Expression(_,s)->s|Define d->d.binding_span|Assign a->a.assignment_span in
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
          current_flow_events:=Flow_terminate::!current_flow_events;
          terminated:=true
      |Expression(value,span)->
          let actual=expression info environment value in
          constrain ~code:"S0025" span "standalone call must return void" actual (Opal_types.Integer_type Void)
      |Block(body,_)->if statements info (Hashtbl.copy environment) (unreachable|| !terminated) body then terminated:=true
      |Define declaration ->
          let old=Hashtbl.find_opt environment declaration.binding_name in
          if declaration.binding_kind=Constant && (old<>None || Hashtbl.mem global_constants declaration.binding_name) then report ~code:"V0003" ~span:declaration.binding_name_span "const declarations cannot shadow an existing constant name";
          let initial_value=Option.map (if declaration.binding_kind=Constant then fold_integer_constant else Fun.id) declaration.binding_initializer in
          let init_term=Option.map (fun init->if declaration.binding_kind=Constant then with_constant(fun()->expression info environment init) else expression info environment init) initial_value in
          let typ=match declaration.binding_type,init_term with
            |Some typ,_->Opal_types.Integer_type typ
            |None,Some term->term
            |None,None->Opal_types.Integer_type(Signed 32) in
          (match declaration.binding_type,init_term with Some expected,Some actual->constrain ~code:"V0004" declaration.binding_span ("initializer for '"^declaration.binding_name^"'") actual (Opal_types.Integer_type expected)|_->());
          let initialized=init_term<>None in
          let binding={local_id=fresh_local_id();local_name=declaration.binding_name;local_kind=declaration.binding_kind;local_type=typ;
            initialized;assigned=false;used=false;local_span=declaration.binding_name_span;is_parameter=false;
            constant_value=(if declaration.binding_kind=Constant then initial_value else None);constant_state=(if declaration.binding_kind=Constant then 2 else 0)} in
          all_locals:=binding::!all_locals;
          if binding.local_kind<>Constant then emit_flow(Opal_flow.Declare{id=binding.local_id;
            kind=(if binding.local_kind=Mutable then Opal_flow.Var else Opal_flow.Val);initialized;span=declaration.binding_span});
          Hashtbl.replace environment declaration.binding_name binding;
          let name=declaration.binding_name in
          let rec doubled i=i+1<String.length name && ((name.[i]='_'&&name.[i+1]='_')||doubled(i+1)) in
          let valid_name style = String.length name>0 && name.[String.length name-1]<>'_' && not(doubled 0)
            && (name.[0]>='A'&&name.[0]<='Z'||name.[0]>='a'&&name.[0]<='z'||name.[0]='_')
            && String.for_all(fun c->style c || (c>='0'&&c<='9') || c='_')name in
          let style_ok=if declaration.binding_kind=Constant then valid_name(fun c->c>='A'&&c<='Z')
            else valid_name(fun c->c>='a'&&c<='z') in
          if not style_ok && not(String.length name>0 && name.[0]='_') then
            warn ~span:declaration.binding_name_span
              (if declaration.binding_kind=Constant then Printf.sprintf "constant name '%s' does not follow the GEMlang SCREAMING_SNAKE_CASE standard" name
               else Printf.sprintf "value name '%s' does not follow the GEMlang snake_case standard" name)
      |Assign assignment ->
          let target_before=Hashtbl.find_opt environment assignment.assignment_name in
          (match assignment.assignment_operator,target_before with
           |(Add_assign|Subtract_assign|Multiply_assign|Divide_assign|Remainder_assign|Bitwise_and_assign|Bitwise_or_assign|Bitwise_xor_assign|Shift_left_assign|Shift_right_assign),Some binding when binding.local_kind=Mutable ->
               emit_flow(Opal_flow.Read{id=binding.local_id;name=binding.local_name;span=assignment.assignment_name_span})
           |_->());
          let rhs=expression info environment assignment.assignment_value in
          (match Hashtbl.find_opt environment assignment.assignment_name with
           |None->report ~code:"V0005" ~span:assignment.assignment_name_span (Printf.sprintf "cannot assign to unknown name '%s'" assignment.assignment_name)
           |Some binding->
             Hashtbl.replace assignment_targets assignment.assignment_span.start_pos.offset binding;
             (match assignment.assignment_operator with Divide_assign|Remainder_assign->compound_zero_checks:=(assignment.assignment_operator,assignment.assignment_value,assignment.assignment_span,binding.local_type)::!compound_zero_checks|_->());
             if assignment.assignment_operator=Set then begin
               if binding.local_kind=Constant then report ~code:"V0006" ~span:assignment.assignment_span "const cannot be assigned after its definition"
               else begin
                 constrain ~code:"V0008" assignment.assignment_span ("assignment to '"^binding.local_name^"'") rhs binding.local_type;
                 if binding.local_kind=Mutable && binding.initialized then binding.assigned<-true;
                 binding.initialized<-true;
                 emit_flow(Opal_flow.Write{id=binding.local_id;name=binding.local_name;span=assignment.assignment_span})
               end
             end else begin
               if binding.local_kind<>Mutable then report ~code:"V0009" ~span:assignment.assignment_span "compound assignment requires a var"
               else begin
                 let operator=match assignment.assignment_operator with
                   |Add_assign->Add|Subtract_assign->Subtract|Multiply_assign->Multiply|Divide_assign->Divide|Remainder_assign->Remainder
                   |Bitwise_and_assign->Bitwise_and|Bitwise_or_assign->Bitwise_or|Bitwise_xor_assign->Bitwise_xor
                   |Shift_left_assign->Shift_left|Shift_right_assign->Shift_right|Set->assert false in
                 let left=binding.local_type in
                 operator_constraints:=(operator,left,rhs,Name(binding.local_name,assignment.assignment_name_span),assignment.assignment_value,assignment.assignment_span)::!operator_constraints;
                 (match assignment.assignment_operator with
                  |Shift_left_assign|Shift_right_assign->()
                  |_ ->constrain ~code:"V0008" assignment.assignment_span ("compound assignment to '"^binding.local_name^"'") rhs binding.local_type);
                 binding.assigned<-true
                 ;emit_flow(Opal_flow.Write{id=binding.local_id;name=binding.local_name;span=assignment.assignment_span})
               end
             end)
    )list;
    !terminated
  in
  List.iter(fun info->
    let f=info.declaration and environment=Hashtbl.create 16 in
    current_flow_events:=[];
    List.iteri(fun i (parameter:Opal_ast.parameter)->
      if Hashtbl.mem environment parameter.name then report ~code:"S0021" ~span:parameter.span (Printf.sprintf "duplicate parameter '%s'" parameter.name)
      else let binding={local_id=fresh_local_id();local_name=parameter.name;local_kind=Immutable;
        local_type=Opal_types.Variable info.parameter_types.(i);initialized=true;assigned=false;used=false;
        local_span=parameter.span;is_parameter=true;constant_value=None;constant_state=0} in
        all_locals:=binding::!all_locals;Hashtbl.add environment parameter.name binding;
        emit_flow(Opal_flow.Declare{id=binding.local_id;kind=Opal_flow.Val;initialized=true;span=parameter.span}))f.parameters;
    let returns=statements info environment false f.body in
    if not returns then report ~code:"S0022" ~span:f.span (Printf.sprintf "function '%s' has no return value" f.name);
    let blocks=ref [] and events=ref [] and block_id=ref 0 in
    let flush ()=
      let block={Opal_flow.id= !block_id;events=List.rev !events;successors=[]} in
      blocks:=block::!blocks;incr block_id;events:=[] in
    List.iter(function
      |Flow_event event->events:=event::!events
      |Flow_terminate->flush())(List.rev !current_flow_events);
    if !events<>[] || !blocks=[] then flush();
    let graph={Opal_flow.entry=0;blocks=List.rev !blocks} in
    List.iter(fun issue->
      let code=match issue.Opal_flow.code with "FL0010"->"V0001"|"FL0011"->"V0007"|code->code in
      report ~code ~span:issue.span issue.message)(Opal_flow.analyze graph)
  )infos;
  (match infos with
   |caller::_ -> List.iter(fun binding->match binding.constant_value with
       |None->()
       |Some value when binding.constant_state=0 -> binding.constant_state<-1;
           let actual=with_constant(fun()->expression caller (Hashtbl.create 0) value) in
           constrain ~code:"V0004" binding.local_span ("constant '"^binding.local_name^"'") actual binding.local_type;
           binding.constant_state<-2
       |Some _->()) (List.rev !all_locals)
   |[]->());
  List.iter(fun local->
    if not local.used && not(String.length local.local_name>0 && local.local_name.[0]='_') then
      warn ~code:"W0001" ~span:local.local_span (Printf.sprintf "'%s' is never used" local.local_name);
    if local.local_kind=Mutable && not local.assigned && not local.is_parameter then
      warn ~code:"W0002" ~span:local.local_span (Printf.sprintf "var '%s' is never reassigned; consider val" local.local_name)
  )!all_locals;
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
    |(Name _|Call _) as expression->Option.bind(Expression_table.find_opt constant_references expression)integer_constant
    |_->None in
  let rec float_constant = function
    |(Float _|Binary _|Grouped _|Unary_negate _|Name _|Call _) as expression ->
        (match Expression_table.find_opt expression_types expression with
         |Some term when Opal_types.resolve term=Some Bool->None
         |_ ->
           let typ=match Expression_table.find_opt expression_types expression with
             |Some term->(match Opal_types.resolve term with Some(F32|F64 as typ)->typ|_->F64)
             |None->F64 in
           let from_spelling spelling=try Some(if typ=F32 then Int32.float_of_bits(Opal_float.f32_bits spelling) else Int64.float_of_bits(Opal_float.f64_bits spelling))with _->None in
           let precise_binary operator left right=
             let code=match operator with Add->"+"|Subtract->"-"|Multiply->"*"|Divide->"/"|_->"?" in
             if code="?" then None else if typ=F32 then
               Some(Int32.float_of_bits(Opal_float.f32_binary code (Int32.bits_of_float left)(Int32.bits_of_float right)))
             else Some(Int64.float_of_bits(Opal_float.f64_binary code (Int64.bits_of_float left)(Int64.bits_of_float right))) in
           (match expression with
            |Float literal->from_spelling literal.spelling
            |Grouped(inner,_)->float_constant inner
            |Unary_negate(inner,_)->Option.map (~-.) (float_constant inner)
            |Binary node->(match float_constant node.left,float_constant node.right with
                |Some left,Some right->precise_binary node.operator left right
                |_->None)
            |(Name _|Call _) as expr->Option.bind(Expression_table.find_opt constant_references expr)float_constant
            |_->None))
    |Float_constant(_,name,_)->if name="INFINITY" then Some infinity else if name="NAN" then Some nan else if name="NEG_INFINITY" then Some neg_infinity else None
    |_->None in
  List.iter(fun(operator,value,span,target_type)->
    let is_zero=match Opal_types.resolve target_type with
      |Some(F32|F64)->(match float_constant value with Some f->f=0.|None->false)
      |_->(match integer_constant value with Some(_,digits)->digits="0"|None->false) in
    if is_zero then report ~code:"C0001" ~span
      (if operator=Divide_assign then "division by a compile-time zero is not allowed" else "remainder by a compile-time zero is not allowed")
  )!compound_zero_checks;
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
  let rec inspect_statement = function
    |Return(Some expr,_)|Expression(expr,_)->inspect_constants expr
    |Block(body,_)->List.iter inspect_statement body
    |Define declaration->Option.iter inspect_constants declaration.binding_initializer
    |Assign assignment->inspect_constants assignment.assignment_value
    |Return(None,_)->() in
  List.iter(fun info->List.iter inspect_statement info.declaration.body)infos;
  List.iter(fun constant->Option.iter inspect_constants constant.binding_initializer)constants;
  List.iter(fun(term,span)->if Opal_types.resolve term=Some Void then
    report ~code:"S0026" ~span "a void function must use 'return' without an expression")!void_returns;
  List.iter(fun(variable,literal)->match Opal_types.resolve(Opal_types.Variable variable)with
    |Some typ->(match effective_integer_type typ with
       |Some effective when not(Opal_integer.literal_fits effective literal)->
          report ~code:"I0001" ~span:literal.span (Printf.sprintf "integer literal %s does not fit %s (valid range: %s)" (Opal_integer.to_string literal) (Opal_integer.type_to_string typ) (Opal_integer.range_string effective))
       |None->report ~code:"T0003" ~span:literal.span ("integer literal cannot have type "^Opal_integer.type_to_string typ)
       |_->())
    |None->())!literals;
  Expression_table.iter(fun _ (_format,args,_pieces)->List.iter(fun arg->
    match Expression_table.find_opt expression_types arg with
    |Some term->(match Opal_types.resolve term with
      |Some(Signed n|Unsigned n) when n<=64->()
      |Some(Isize|Usize|F32|F64|Bool|Char)->()
      |Some typ->report ~code:"S0034" ~span:(expression_span arg) ("debug_print does not support values of type "^Opal_integer.type_to_string typ)
      |None->())
    |None->())args)debug_print_calls;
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
  let typed_program=if Opal_diagnostic.has_errors diagnostics then {typed_constants=[];typed_functions=[]} else
    let resolve variable=Option.value ~default:(Signed 32) (Opal_types.resolve(Opal_types.Variable variable)) in
    let effective_type = function Isize->Signed pointer_bits|Usize->Unsigned pointer_bits|typ->typ in
    let int_value = function Typed_integer(literal,_)->Some(literal.negative,Opal_integer.literal_value literal)|_->None in
    let float_value typ = function
      |Typed_float(literal,_) -> (try Some(if typ=F32 then Int32.float_of_bits(Opal_float.f32_bits literal.spelling) else Int64.float_of_bits(Opal_float.f64_bits literal.spelling))with _->None)
      |Typed_float_constant(_,name,_) when name="NAN"->Some nan
      |Typed_float_constant(_,name,_) when name="INFINITY"->Some infinity
      |_->None in
    let make_float typ value span =
      let value=if typ=F32 then Int32.float_of_bits(Int32.bits_of_float value) else value in
      let spelling=Printf.sprintf (if typ=F32 then "%.9g" else "%.17g") value in
      Typed_float({spelling;hexadecimal=false;span},typ) in
    let float_binary typ op left right =
      if typ=F32 then
        let a=Int32.bits_of_float left and b=Int32.bits_of_float right in
        Int32.float_of_bits(Opal_float.f32_binary op a b)
      else
        let a=Int64.bits_of_float left and b=Int64.bits_of_float right in
        Int64.float_of_bits(Opal_float.f64_binary op a b) in
    let compare_int (negative_a,a) (negative_b,b) =
      if negative_a<>negative_b then if negative_a then -1 else 1
      else let c=Opal_integer.compare a b in if negative_a then -c else c in
    let rec fold_constant expression =
      let compare_operator op comparison=match op with
        |Equal->comparison=0|Not_equal->comparison<>0|Less_than->comparison<0|Less_equal->comparison<=0
        |Greater_than->comparison>0|Greater_equal->comparison>=0|_->false in
      match expression with
      |Typed_unary_negate(operand,typ,span)->
          let operand=fold_constant operand in
          (match operand with
           |Typed_integer(literal,_) -> Typed_integer({literal with negative=not literal.negative && literal.digits<>"0"},typ)
           |Typed_float _ ->make_float typ (-.(Option.value ~default:nan (float_value typ operand))) span
           |Typed_float_constant _ ->make_float typ (-.(Option.value ~default:nan (float_value typ operand))) span
           |_->Typed_unary_negate(operand,typ,span))
      |Typed_unary(operator,operand,typ,span)->
          let operand=fold_constant operand in
          (match operator,operand with
           |Logical_not,Typed_boolean(value,_)->Typed_boolean(not value,span)
           |Bitwise_not,Typed_integer(literal,_) ->
               let eff=effective_type typ in
               (match eff with Signed _|Unsigned _ ->let result=Opal_integer.fixed_not eff (literal.negative,Opal_integer.literal_value literal) in
                  Typed_integer({result with span},typ)|_->Typed_unary(operator,operand,typ,span))
           |_->Typed_unary(operator,operand,typ,span))
      |Typed_binary(left,operator,right,typ,span)->
          let left=fold_constant left in
          (match operator,left with
           |Logical_and,Typed_boolean(false,_)->Typed_boolean(false,span)
           |Logical_or,Typed_boolean(true,_)->Typed_boolean(true,span)
           |_->let right=fold_constant right in
               let rebuilt=Typed_binary(left,operator,right,typ,span) in
               (match int_value left,int_value right with
                |Some a,Some b ->
                    let integer_result (negative,digits)=Typed_integer({negative;digits;span},typ) in
                    let numeric_type=effective_type (match left with Typed_integer(_,t)->t|_->typ) in
                    let result=match operator,numeric_type with
                      |Add,(Signed _|Unsigned _)->let n,d=Opal_integer.signed_add a b in Some(integer_result(n,d))
                      |Subtract,(Signed _|Unsigned _)->let n,d=Opal_integer.signed_sub a b in Some(integer_result(n,d))
                      |Multiply,(Signed _|Unsigned _)->let n,d=Opal_integer.signed_multiply a b in Some(integer_result(n,d))
                      |Divide,(Signed _|Unsigned _)->let (n,d),_=Opal_integer.signed_divide a b in Some(integer_result(n,d))
                      |Remainder,(Signed _|Unsigned _)->let _,(n,d)=Opal_integer.signed_divide a b in Some(integer_result(n,d))
                      |Bitwise_and,(Signed _|Unsigned _)->let value=Opal_integer.fixed_bitwise numeric_type `And a b in Some(Typed_integer({value with span},typ))
                      |Bitwise_or,(Signed _|Unsigned _)->let value=Opal_integer.fixed_bitwise numeric_type `Or a b in Some(Typed_integer({value with span},typ))
                      |Bitwise_xor,(Signed _|Unsigned _)->let value=Opal_integer.fixed_bitwise numeric_type `Xor a b in Some(Typed_integer({value with span},typ))
                      |Shift_left,(Signed _|Unsigned _)->let value=Opal_integer.fixed_shift numeric_type `Left a (snd b) in Some(Typed_integer({value with span},typ))
                      |Shift_right,(Signed _|Unsigned _)->let value=Opal_integer.fixed_shift numeric_type `Right a (snd b) in Some(Typed_integer({value with span},typ))
                      |(Equal|Not_equal|Less_than|Less_equal|Greater_than|Greater_equal),((Signed _|Unsigned _) as t)->
                          let c=if (match t with Signed _->true|_->false) then compare_int a b else Opal_integer.compare(snd a)(snd b) in
                          Some(Typed_boolean(compare_operator operator c,span))
                      |_->None in
                    Option.value ~default:rebuilt result
                |_->(match left,right with
                  |Typed_float _,_|Typed_float_constant _,_|_,Typed_float _|_,Typed_float_constant _ ->
                      let operand_typ=match left with Typed_float(_,t)|Typed_float_constant(t,_,_)->t|_->(match right with Typed_float(_,t)|Typed_float_constant(t,_,_)->t|_->typ) in
                      (match float_value operand_typ left,float_value operand_typ right with
                       |Some a,Some b->(match operator with
                         |Add->make_float operand_typ (float_binary operand_typ "+" a b) span|Subtract->make_float operand_typ (float_binary operand_typ "-" a b) span
                         |Multiply->make_float operand_typ (float_binary operand_typ "*" a b) span|Divide->make_float operand_typ (float_binary operand_typ "/" a b) span
                         |Equal|Not_equal|Less_than|Less_equal|Greater_than|Greater_equal->
                             let answer=if classify_float a=FP_nan || classify_float b=FP_nan then operator=Not_equal
                               else compare_operator operator (if a=b then 0 else if a<b then -1 else if a>b then 1 else 99) in
                             Typed_boolean(answer,span)
                         |_->rebuilt)
                       |_->rebuilt)
                  |Typed_boolean(a,_),Typed_boolean(b,_)->(match operator with
                       |Logical_and->Typed_boolean(a&&b,span)|Logical_or->Typed_boolean(a||b,span)
                       |Equal->Typed_boolean(a=b,span)|Not_equal->Typed_boolean(a<>b,span)|_->rebuilt)
                  |Typed_character(a,_),Typed_character(b,_)->(match operator with
                       |Equal|Not_equal|Less_than|Less_equal|Greater_than|Greater_equal->Typed_boolean(compare_operator operator(Int.compare a b),span)
                       |_->rebuilt)
                  |_->rebuilt)))
      |other->other
    in
    let rec typed_expression expr=
      let typ=match Expression_table.find_opt expression_types expr with Some term->Option.value ~default:(Signed 32)(Opal_types.resolve term)|None->Signed 32 in
      match expr with
      |Integer literal->Typed_integer(literal,typ)
      |Float literal->Typed_float(literal,typ)
      |Boolean(value,span)->Typed_boolean(value,span)
      |Character(scalar,span)->Typed_character(scalar,span)
      |Format_string(_,span)->Typed_integer({negative=false;digits="0";span},Void)
      |Unary_negate(operand,span)->Typed_unary_negate(typed_expression operand,typ,span)
      |Unary(operator,operand,span)->Typed_unary(operator,typed_expression operand,typ,span)
      |Binary node->Typed_binary(typed_expression node.left,node.operator,typed_expression node.right,typ,node.span)
      |Grouped(operand,_)->typed_expression operand
      |Name(name,span)->(match Expression_table.find_opt constant_references expr with
          |Some value->fold_constant(typed_expression value)
          |None->(match Expression_table.find_opt local_references expr with
          |Some local when local.is_parameter->Typed_parameter(name,typ,span)
          |Some local->Typed_local(local.local_id,name,typ,span)
          |None->Typed_parameter(name,typ,span)))
      |Call("debug_print",_args,span)->(match Expression_table.find_opt debug_print_calls expr with
          |Some(template,args,_pieces)->Typed_debug_print(template,List.map typed_expression args,span)
          |None->Typed_debug_print("",[],span))
      |Call(name,args,span)->(match Expression_table.find_opt constant_references expr with
          |Some value->fold_constant(typed_expression value)
          |None->Typed_call(name,List.map typed_expression args,typ,span))
      |Float_constant(typ,name,span)->Typed_float_constant(typ,name,span)
    in
    let rec typed_statements statements=List.concat_map(function
      |Return(value,span)->[Typed_return(Option.map typed_expression value,span)]
      |Expression(value,span)->[Typed_expression(typed_expression value,span)]
      |Block(body,span)->[Typed_block(typed_statements body,span)]
      |Define d -> let binding=List.find(fun local->local.local_name=d.binding_name && local.local_span=d.binding_name_span && not local.is_parameter)!all_locals in
          if binding.local_kind=Constant then [] else [Typed_define{local_id=binding.local_id;local_name=binding.local_name;local_kind=binding.local_kind;
            local_type=Option.value ~default:(Signed 32)(Opal_types.resolve binding.local_type);
            local_initializer=Option.map typed_expression d.binding_initializer;local_span=d.binding_span}]
      |Assign a -> let binding=Option.value ~default:{local_id=(-1);local_name=a.assignment_name;local_kind=Mutable;local_type=Opal_types.Integer_type(Signed 32);initialized=true;assigned=false;used=true;local_span=a.assignment_name_span;is_parameter=false;constant_value=None;constant_state=0}(Hashtbl.find_opt assignment_targets a.assignment_span.start_pos.offset) in
          let op=match a.assignment_operator with Set->Opal_ast.Set|Add_assign->Add_assign|Subtract_assign->Subtract_assign|Multiply_assign->Multiply_assign|Divide_assign->Divide_assign|Remainder_assign->Remainder_assign|Bitwise_and_assign->Bitwise_and_assign|Bitwise_or_assign->Bitwise_or_assign|Bitwise_xor_assign->Bitwise_xor_assign|Shift_left_assign->Shift_left_assign|Shift_right_assign->Shift_right_assign in
          [Typed_assign{target_id=binding.local_id;target_name=binding.local_name;target_operator=op;target_value=typed_expression a.assignment_value;
            target_type=Option.value ~default:(Signed 32)(Opal_types.resolve binding.local_type);target_span=a.assignment_span}])statements
    in
    let typed_functions=List.map(fun info->{typed_name=info.declaration.name;typed_name_span=info.declaration.name_span;
      typed_permission=info.declaration.permission;
      typed_parameters=List.mapi(fun i (parameter:Opal_ast.parameter)->{typed_name=parameter.name;typed_type=resolve info.parameter_types.(i);typed_span=parameter.span})info.declaration.parameters;
      typed_return_type=resolve info.return_type;typed_body=typed_statements info.declaration.body;
      typed_documentation=info.declaration.documentation;typed_span=info.declaration.span})infos in
    {typed_constants=[];typed_functions}
  in
  {diagnostics;typed_program}
