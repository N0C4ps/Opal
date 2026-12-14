open Opal_ast

type result = { diagnostics : Opal_diagnostic.t list; typed_program : Opal_ast.typed_program }
type function_info = { declaration : function_decl; parameter_types : Opal_types.variable array; return_type : Opal_types.variable;
  captured_constants : binding_decl list; forbidden_captures : (string * Opal_span.t) list }
type local_info = { local_id : int; local_name : string; local_kind : binding_kind; local_type : Opal_types.term;
  mutable initialized : bool; mutable assigned : bool; mutable used : bool; local_span : Opal_span.t; is_parameter : bool;
  constant_value : Opal_ast.expression option; mutable constant_state : int }
type flow_event = Flow_event of Opal_flow.event | Flow_terminate | Flow_branches of flow_event list list
  | Flow_loop of int * bool * bool * bool * flow_event list | Flow_break of int | Flow_continue of int
type loop_context = { context_id : int; context_label : string option; context_expression : bool;
  context_kind : Opal_ast.loop_kind; context_result_type : Opal_types.term;
  mutable context_has_break : bool; mutable context_break_types : Opal_types.term list }
type loop_semantic_info = { semantic_loop_id : int; semantic_item : local_info option; semantic_kind : Opal_ast.loop_kind;
  semantic_type : Opal_types.term; semantic_step : Opal_ast.expression option; semantic_cannot_fallthrough : bool;
  semantic_is_expression : bool }
module Expression_table=Hashtbl.Make(struct
  type t=Opal_ast.expression
  let equal a b=a==b
  let hash=Hashtbl.hash
end)
module Conditional_table=Hashtbl.Make(struct
  type t=Opal_ast.conditional
  let equal a b=a==b
  let hash=Hashtbl.hash
end)
module Loop_table=Hashtbl.Make(struct
  type t=Opal_ast.loop
  let equal a b=a==b
  let hash=Hashtbl.hash
end)
exception Compile_time_break of string option * Opal_ast.expression option
exception Compile_time_continue of string option
exception Compile_time_fuel_exhausted

let analyze ?(pointer_bits=Sys.word_size) ?(target=Opal_target.Hosted) ?(constants=[]) (program : Opal_ast.program) =
  let diagnostics=ref [] in
  let report ?(code="S0001") ?span ?notes message = diagnostics:=Opal_diagnostic.error ~code ?span ?notes message::!diagnostics in
  let warn ?(code="GEM0001") ?span ?notes message = diagnostics:=Opal_diagnostic.warning ~code ?span ?notes message::!diagnostics in
  let solver=Opal_types.create() in
  let fresh ()=match Opal_types.fresh solver with Opal_types.Variable v->v|_->assert false in
  let rec nested_in_statement = function
    |Nested_function function_ -> [function_]
    |Block(body,_)|Loop_statement{loop_body=body;_}->nested_in_statements body
    |If_statement conditional->List.concat_map(fun branch->nested_in_statements branch.branch_body)conditional.conditional_branches
    |_->[]
  and nested_in_statements statements=List.concat_map nested_in_statement statements in
  let rec flatten_function function_=function_::List.concat_map flatten_function(nested_in_statements function_.body) in
  let program=List.concat_map flatten_function program in
  let captured_constants=Hashtbl.create 16 and forbidden_captures=Hashtbl.create 16 in
  let rec capture_nested inherited_constants inherited_values function_ =
    let inherited_values=inherited_values@List.map(fun (parameter:Opal_ast.parameter)->parameter.name,parameter.span)function_.parameters in
    let rec visit constants values = function
      |[]->()
      |Define({binding_kind=Constant;_} as declaration)::rest->visit(constants@[declaration])values rest
      |Define declaration::rest->visit constants (values@[declaration.binding_name,declaration.binding_name_span]) rest
      |Nested_function child::rest->
          Hashtbl.replace captured_constants child.symbol_name constants;
          Hashtbl.replace forbidden_captures child.symbol_name values;
          capture_nested constants values child;
          visit constants values rest
      |Block(body,_)::rest->visit constants values body;visit constants values rest
      |If_statement conditional::rest->List.iter(fun branch->visit constants values branch.branch_body)conditional.conditional_branches;visit constants values rest
      |Loop_statement loop::rest->visit constants values loop.loop_body;visit constants values rest
      |_::rest->visit constants values rest
    in visit inherited_constants inherited_values function_.body
  in
  List.iter(capture_nested [] []) (List.filter(fun function_->function_.parent_path=[])program);
  let signatures=Hashtbl.create(List.length program) in
  let infos=List.map(fun declaration->{declaration;parameter_types=Array.of_list(List.map(fun _->fresh())declaration.parameters);
    return_type=fresh();captured_constants=Option.value ~default:[] (Hashtbl.find_opt captured_constants declaration.symbol_name);
    forbidden_captures=Option.value ~default:[] (Hashtbl.find_opt forbidden_captures declaration.symbol_name)})program in
  let active_function : function_info option ref=ref None in
  let resolve_signature caller name =
    let owner_path=caller.declaration.parent_path@[caller.declaration.name] in
    let rec parent_scopes path = path::(match path with []->[]|_->parent_scopes(List.rev(List.tl(List.rev path)))) in
    let scopes=parent_scopes owner_path @ parent_scopes caller.declaration.parent_path in
    let rec lookup=function
      |[]->None
      |scope::rest->
          let key=if scope=[] then name else String.concat "$" (scope@[name]) in
          (match Hashtbl.find_opt signatures key with Some fn->Some fn|None->lookup rest)
    in lookup scopes
  in
  List.iter(fun info->
    let f=info.declaration in
    if f.name="debug_print" then report ~code:"S0004" ~span:f.name_span "'debug_print' is a compiler intrinsic and cannot be declared as a function";
    if f.name="debug_read_i32" then report ~code:"S0004" ~span:f.name_span "'debug_read_i32' is a compiler intrinsic and cannot be declared as a function";
    if Hashtbl.mem signatures f.symbol_name then report ~code:"S0002" ~span:f.name_span (Printf.sprintf "duplicate function name '%s' in the same scope; function overloading is not supported" f.name)
    else Hashtbl.add signatures f.symbol_name info;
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
  (match List.filter(fun i->i.declaration.name="main"&&i.declaration.parent_path=[])infos with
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
  let rec calls_in_expression = function
    |Call(name,args,_)->name::List.concat_map calls_in_expression args
    |Mut_argument(value,_)|Grouped(value,_)|Unary_negate(value,_)|Unary(_,value,_)|Convert(_,value,_,_)->calls_in_expression value
    |Binary node->calls_in_expression node.left@calls_in_expression node.right
    |If_expression conditional->List.concat_map(fun branch->Option.fold ~none:[] ~some:calls_in_expression branch.branch_condition @ calls_in_statements branch.branch_body @ Option.fold ~none:[] ~some:calls_in_expression branch.branch_result)conditional.conditional_branches
    |Loop_expression loop->calls_in_statements loop.loop_body
    |_->[]
  and calls_in_statements statements=List.concat_map(function
    |Nested_function _->[]
    |Return(value,_)->Option.fold ~none:[] ~some:calls_in_expression value
    |Expression(value,_) ->calls_in_expression value
    |Block(body,_)|Loop_statement{loop_body=body;_}->calls_in_statements body
    |Define declaration->Option.fold ~none:[] ~some:calls_in_expression declaration.binding_initializer
    |Assign assignment->calls_in_expression assignment.assignment_value
    |If_statement conditional->List.concat_map(fun branch->Option.fold ~none:[] ~some:calls_in_expression branch.branch_condition @ calls_in_statements branch.branch_body)conditional.conditional_branches
    |Break transfer->Option.fold ~none:[] ~some:calls_in_expression transfer.break_value
    |Continue _->[])statements in
  let call_graph=Hashtbl.create(List.length infos) in
  List.iter(fun info->Hashtbl.replace call_graph info.declaration.symbol_name
    (List.filter_map(fun name->Option.map(fun target->target.declaration.symbol_name)(resolve_signature info name))(calls_in_statements info.declaration.body)))infos;
  let rec reaches_self origin current visited =
    let next=Option.value ~default:[](Hashtbl.find_opt call_graph current) in
    List.exists(fun callee->callee=origin || not(List.mem callee visited)&&reaches_self origin callee (current::visited))next in
  List.iter(fun info->let name=info.declaration.symbol_name in
    if info.declaration.return_type=None && reaches_self name name [] then
      report ~code:"S0044" ~span:info.declaration.name_span
        (Printf.sprintf "recursive function '%s' must declare its return type explicitly" name))infos;
  let literals=ref [] and float_variables=ref [] and unary_constraints=ref [] and void_returns=ref [] and discarded_results=ref [] in
  let operator_constraints=ref [] and unary_operator_constraints=ref [] in
  let compound_zero_checks=ref [] in
  let expression_types=Expression_table.create 128 in
  let resolved_calls=Expression_table.create 32 in
  let reachable_conditional_branches=Conditional_table.create 16 in
  let checking_unreachable_branch=ref false in
  let local_references=Expression_table.create 128 in
  let constant_references=Expression_table.create 32 in
  let conversion_constant_references=Expression_table.create 32 in
  let debug_print_calls=Expression_table.create 16 in
  let conversions=ref [] in
  let all_locals=ref [] in
  let assignment_targets=Hashtbl.create 32 in
  let captured_parent_ids=Hashtbl.create 16 in
  let current_flow_events=ref [] in
  let check_conditional_body : (function_info -> (string,local_info) Hashtbl.t -> statement list -> bool) ref = ref (fun _ _ _ -> false) in
  let check_loop_body : (function_info -> (string,local_info) Hashtbl.t -> statement list -> bool) ref = ref (fun _ _ _ -> false) in
  let loop_contexts : loop_context list ref = ref [] in
  let loop_metadata=Loop_table.create 32 in
  let loop_item_ids=Hashtbl.create 16 in
  let jump_target_ids=Hashtbl.create 32 in
  let next_loop_id=ref 0 in
  let fresh_loop_id ()=let id= !next_loop_id in incr next_loop_id;id in
  let emit_flow event=current_flow_events:=Flow_event event::!current_flow_events in
  let next_local_id=ref 0 in
  let fresh_local_id ()=let id= !next_local_id in incr next_local_id;id in
  let global_constants=Hashtbl.create(List.length constants) in
  let constant_depth=ref 0 and constant_fuel=ref 1_000_000 in
  let with_constant f=(if !constant_depth=0 then constant_fuel:=1_000_000);incr constant_depth;Fun.protect ~finally:(fun()->decr constant_depth) f in
  let expression_span = function
    |Integer literal->literal.span|Float literal->literal.span|Boolean(_,span)|Character(_,span)|Unary_negate(_,span)
    |Format_string(_,span)
    |Unary(_,_,span)|Grouped(_,span)|Name(_,span)|Call(_,_,span)|Float_constant(_,_,span)|Mut_argument(_,span)->span
    |If_expression conditional->conditional.conditional_span|Loop_expression loop->loop.loop_span|Convert(_,_,_,span)->span
    |Binary node->node.span
  in
  let rec fold_integer_constant expr =
    let mk value span = Integer {negative=(String.length value>0 && value.[0]='-');digits=(if String.length value>0 && value.[0]='-' then String.sub value 1 (String.length value-1) else value);span} in
    match expr with
    |Grouped(inner,span)->(match fold_integer_constant inner with Integer _ as value->value|_->Grouped(inner,span))
    |Mut_argument(inner,span)->Mut_argument(fold_integer_constant inner,span)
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
    |Mut_argument _->false
    |Name(name,_)->(match Hashtbl.find_opt environment name with Some binding->binding.local_kind=Constant || (binding.local_kind=Immutable && binding.constant_value<>None)|None->Hashtbl.mem global_constants name)
    |Grouped(inner,_)|Unary_negate(inner,_)|Unary(_,inner,_)->compile_time_argument environment inner
    |Binary node->compile_time_argument environment node.left && compile_time_argument environment node.right
    |Convert(_,operand,_,_)->compile_time_argument environment operand
    |If_expression conditional->List.for_all(fun branch->Option.fold ~none:true ~some:(compile_time_argument environment)branch.branch_condition && Option.fold ~none:true ~some:(compile_time_argument environment)branch.branch_result)conditional.conditional_branches
    |Loop_expression loop->(match loop.loop_kind with Infinite_loop->true|_->false) && List.for_all(compile_time_statement environment)loop.loop_body
    |Call(name,args,_)->(match !active_function with Some caller->(match resolve_signature caller name with Some target->target.declaration.permission=Pure && List.for_all(compile_time_argument environment)args|None->false)|None->false)
  and compile_time_statement environment = function
    |Nested_function _->true
    |Return(value,_)->Option.fold ~none:true ~some:(compile_time_argument environment)value
    |Block(body,_) ->List.for_all(compile_time_statement environment)body
    |Define declaration->Option.fold ~none:true ~some:(compile_time_argument environment)declaration.binding_initializer
    |Assign assignment->compile_time_argument environment assignment.assignment_value
    |If_statement conditional->List.for_all(fun branch->Option.fold ~none:true ~some:(compile_time_argument environment)branch.branch_condition && List.for_all(compile_time_statement environment)branch.branch_body && Option.fold ~none:true ~some:(compile_time_argument environment)branch.branch_result)conditional.conditional_branches
    |Loop_statement loop->(match loop.loop_kind with Infinite_loop->true|_->false)&&List.for_all(compile_time_statement environment)loop.loop_body
    |Break value->Option.fold ~none:true ~some:(compile_time_argument environment)value.break_value
    |Continue _|Expression _->false
  in
  let expand_known_constants environment expr =
    let rec aux seen = function
      |Name(name,_) as expr ->
          let binding=match Hashtbl.find_opt environment name with Some local when local.local_kind=Constant->Some local
            |_->Hashtbl.find_opt global_constants name in
          (match binding with Some ({constant_value=Some value;_} as local) when not(List.memq local seen)->aux(local::seen)value|_->expr)
      |Grouped(value,span)->Grouped(aux seen value,span)
      |Mut_argument(value,span)->Mut_argument(aux seen value,span)
      |Convert(policy,value,typ,span)->Convert(policy,aux seen value,typ,span)
      |Unary_negate(value,span)->Unary_negate(aux seen value,span)
      |Unary(op,value,span)->Unary(op,aux seen value,span)
      |Binary node->Binary{node with left=aux seen node.left;right=aux seen node.right}
      |Call(name,args,span)->Call(name,List.map(aux seen)args,span)
      |Loop_expression loop->Loop_expression{loop with loop_body=List.map (fun statement->aux_statement seen statement)loop.loop_body}
      |expr->expr
    and aux_statement seen = function
      |Nested_function _ as statement->statement
      |Return(value,span)->Return(Option.map(aux seen)value,span)
      |Expression(value,span)->Expression(aux seen value,span)
      |Block(body,span)->Block(List.map(aux_statement seen)body,span)
      |Define declaration->Define{declaration with binding_initializer=Option.map(aux seen)declaration.binding_initializer}
      |Assign assignment->Assign{assignment with assignment_value=aux seen assignment.assignment_value}
      |If_statement conditional->If_statement{conditional with conditional_branches=List.map(fun branch->{branch with branch_condition=Option.map(aux seen)branch.branch_condition;branch_body=List.map(aux_statement seen)branch.branch_body;branch_result=Option.map(aux seen)branch.branch_result})conditional.conditional_branches}
      |Loop_statement nested->Loop_statement{nested with loop_body=List.map(aux_statement seen)nested.loop_body}
      |Break transfer->Break{transfer with break_value=Option.map(aux seen)transfer.break_value}
      |Continue _ as statement->statement
    in aux [] expr
  in
  List.iter(fun declaration ->
    if Hashtbl.mem global_constants declaration.binding_name || List.exists(fun fn->fn.parent_path=[]&&fn.name=declaration.binding_name)program then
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
    |If_expression conditional->conditional_type caller environment true conditional
    |Loop_expression loop->loop_type caller environment true loop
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
    |Convert(policy,operand,target_type,span)->
        let source_type=expression caller environment operand in
        conversions:=(policy,source_type,operand,target_type,span)::!conversions;
        if policy=Try_conversion then report ~code:"T0020" ~span "'try to' is reserved for fallible conversions and awaits Opal's result/error types";
        if target_type=Void then report ~code:"T0021" ~span "conversion to or from void is not defined";
        Opal_types.Integer_type target_type
    |Mut_argument(operand,span)->
        report ~code:"S0040" ~span "'mut' is only valid on an argument passed to a mutable parameter";
        expression caller environment operand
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
            Option.iter(fun parent_id->List.iter(fun parent->if parent.local_id=parent_id then parent.used<-true)!all_locals)(Hashtbl.find_opt captured_parent_ids binding.local_id);
            if binding.local_kind<>Constant then emit_flow(Opal_flow.Read{id=binding.local_id;name;span});
            if !constant_depth>0 && binding.local_kind<>Constant && not !checking_unreachable_branch then report ~code:"V0010" ~span (Printf.sprintf "compile-time constant cannot depend on runtime value '%s'" name);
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
              |None->())
            else if binding.local_kind=Immutable then Option.iter(fun value->Expression_table.replace conversion_constant_references expr value)binding.constant_value;
            Expression_table.replace local_references expr binding;
            binding.local_type
        |None->(match Hashtbl.find_opt global_constants name with
          |Some binding->binding.used<-true;
              (match binding.constant_value with
               |Some value->
                   if binding.constant_state=1 then report ~code:"V0011" ~span (Printf.sprintf "cyclic constant definition involving '%s'" name)
                   else if binding.constant_state=0 then begin
                     binding.constant_state<-1;
                     let global_caller=Option.value ~default:caller (List.find_opt(fun info->info.declaration.parent_path=[])infos) in
                     let previous_function= !active_function in
                     active_function:=Some global_caller;
                     let actual=Fun.protect ~finally:(fun()->active_function:=previous_function)
                       (fun()->with_constant(fun()->expression global_caller (Hashtbl.create 0) value)) in
                     constrain ~code:"V0004" binding.local_span ("constant '"^name^"'") actual binding.local_type;
                     binding.constant_state<-2
                   end;
                   Expression_table.replace constant_references expr value
               |None->());
              binding.local_type
          |None when List.exists(fun(captured,_)->captured=name)caller.forbidden_captures->
              let _,declaration_span=List.find(fun(captured,_)->captured=name)caller.forbidden_captures in
              report ~code:"E0002" ~span ~notes:[Printf.sprintf "the value '%s' is declared in the enclosing function" name;"pass it as an explicit parameter or declare it as const"]
                (Printf.sprintf "nested function cannot capture enclosing value '%s'" name);
              ignore declaration_span;Opal_types.Integer_type(Signed 32)
          |None->report ~code:"S0010" ~span (Printf.sprintf "unknown parameter or value '%s'" name);Opal_types.Integer_type(Signed 32)))
    |Call("debug_read_i32",[],span)->
        if caller.declaration.permission=Pure && not !checking_unreachable_branch then report ~code:"E0001" ~span "pure functions cannot call effectful debug_read_i32; declare the caller with 'fn!'";
        if !constant_depth>0 && not !checking_unreachable_branch then report ~code:"V0013" ~span "debug_read_i32 cannot run during compile-time constant evaluation";
        (match target with Opal_target.Hosted->()|_ when !checking_unreachable_branch->()|_->report ~code:"E0002" ~span "debug_read_i32 is available only for hosted targets");
        Opal_types.Integer_type(Signed 32)
    |Call("debug_read_i32",_args,span)->
        List.iter(fun arg->ignore(expression caller environment arg))_args;
        report ~code:"S0037" ~span "debug_read_i32 expects no arguments";
        Opal_types.Integer_type(Signed 32)
    |Call("debug_print",args,span) as call->
        if caller.declaration.permission=Pure && not !checking_unreachable_branch then report ~code:"E0001" ~span "pure functions cannot call effectful debug_print; declare the caller with 'fn!'";
        if !constant_depth>0 && not !checking_unreachable_branch then report ~code:"V0013" ~span "debug_print cannot run during compile-time constant evaluation";
        (match target with Opal_target.Hosted->()|_ when !checking_unreachable_branch->()|_->report ~code:"E0002" ~span "debug_print is available only for hosted targets");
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
    |Call(name,args,span) as call->
        let arguments=List.map(function Mut_argument(value,_)->true,value|value->false,value)args in
        let argument_types=List.map(fun(_,value)->expression caller environment value)arguments in
        (match resolve_signature caller name with
         |None->report ~code:"S0011" ~span (Printf.sprintf "call to unknown function '%s'" name);Opal_types.Integer_type(Signed 32)
         |Some callee->
             Expression_table.replace resolved_calls call callee.declaration.symbol_name;
             if !constant_depth>0 && callee.declaration.permission=General_effects && not !checking_unreachable_branch then
               report ~code:"V0013" ~span (Printf.sprintf "compile-time constant cannot call effectful function '%s'" name);
             if List.length args<>Array.length callee.parameter_types then
               report ~code:"S0012" ~span (Printf.sprintf "function '%s' expects %d argument%s but received %d" name (Array.length callee.parameter_types) (if Array.length callee.parameter_types=1 then "" else "s") (List.length args));
             let mutable_bindings=Hashtbl.create 4 in
             let mutable_arguments_seen=Hashtbl.create 4 in
             List.iteri(fun i (mutable_argument,value)->if i<Array.length callee.parameter_types then begin
               let parameter=List.nth callee.declaration.parameters i in
               let arg_span=expression_span(List.nth args i) in
               constrain ~code:"S0013" arg_span (Printf.sprintf "argument %d to '%s'" (i+1) name) (List.nth argument_types i) (Opal_types.Variable callee.parameter_types.(i));
               if mutable_argument<>parameter.mutable_parameter then
                 report ~code:"S0041" ~span:arg_span (if parameter.mutable_parameter then Printf.sprintf "parameter '%s' requires an argument marked 'mut'" parameter.name else Printf.sprintf "parameter '%s' is read-only; remove 'mut' from this argument" parameter.name);
               if mutable_argument then match value with
                 |Name(local_name,local_span)->(match Hashtbl.find_opt environment local_name with
                    |Some binding when binding.local_kind=Mutable->
                        (match Hashtbl.find_opt mutable_arguments_seen binding.local_id with
                         |Some _ -> report ~code:"S0043" ~span:local_span "the same variable cannot be passed as 'mut' more than once in a call"
                         |None -> Hashtbl.add mutable_arguments_seen binding.local_id i);
                        Hashtbl.replace mutable_bindings binding.local_id (i,local_name,local_span,binding)
                    |Some _->report ~code:"S0042" ~span:local_span "a 'mut' argument must be a mutable var"
                    |None->report ~code:"S0042" ~span:local_span "a 'mut' argument must be a local mutable var")
                 |_->report ~code:"S0042" ~span:arg_span "a 'mut' argument must be a mutable variable name"
             end)arguments;
             let rec referenced_locals expression =
               let own=match Expression_table.find_opt local_references expression with Some local->[local.local_id]|None->[] in
               let children=match expression with
                 |Grouped(value,_)|Unary_negate(value,_)|Unary(_,value,_)|Convert(_,value,_,_)|Mut_argument(value,_)->referenced_locals value
                 |Binary node->referenced_locals node.left@referenced_locals node.right
                 |Call(_,args,_)->List.concat_map referenced_locals args
                 |If_expression conditional->List.concat_map(fun branch->Option.fold ~none:[] ~some:referenced_locals branch.branch_condition @ List.concat_map referenced_statement branch.branch_body @ Option.fold ~none:[] ~some:referenced_locals branch.branch_result)conditional.conditional_branches
                 |Loop_expression loop->List.concat_map referenced_statement loop.loop_body
                 |_->[]
               in List.sort_uniq compare (own@children)
             and referenced_statement = function
               |Nested_function _|Continue _->[]
               |Return(value,_)->Option.fold ~none:[] ~some:referenced_locals value
               |Expression(value,_) -> referenced_locals value
               |Define declaration->Option.fold ~none:[] ~some:referenced_locals declaration.binding_initializer
               |Assign assignment->(match Hashtbl.find_opt environment assignment.assignment_name with Some local->[local.local_id]|None->[])@referenced_locals assignment.assignment_value
               |Block(body,_)|Loop_statement {loop_body=body;_}->List.concat_map referenced_statement body
               |If_statement conditional->List.concat_map(fun branch->Option.fold ~none:[] ~some:referenced_locals branch.branch_condition @ List.concat_map referenced_statement branch.branch_body)conditional.conditional_branches
               |Break transfer->Option.fold ~none:[] ~some:referenced_locals transfer.break_value
             in
             Hashtbl.iter(fun mutable_id (_,local_name,_,_)->
               List.iteri(fun i (_,value)->if not (match List.nth arguments i with true,_->true|_->false)
                   && List.mem mutable_id (referenced_locals value) then
                   report ~code:"S0043" ~span:(expression_span(List.nth args i)) ~notes:[Printf.sprintf "the mutable argument '%s' is supplied here" local_name]
                     "the same variable cannot be mutated and read by two arguments in one call")arguments)mutable_bindings;
             Hashtbl.iter(fun _ (_,name,span,binding)->
               binding.assigned<-true;
               emit_flow(Opal_flow.Write{id=binding.local_id;name;span}))mutable_bindings;
             if caller.declaration.permission=Pure && callee.declaration.permission=General_effects && not !checking_unreachable_branch then
               report ~code:"E0001" ~span (Printf.sprintf "pure function '%s' cannot call effectful function '%s'" caller.declaration.name name);
             if !constant_depth>0 && callee.declaration.permission=Pure then begin
               if not(List.for_all(compile_time_argument environment)args) then
                 report ~code:"V0014" ~span (Printf.sprintf "arguments to pure function '%s' are not compile-time constants" name);
               if List.length args<>List.length callee.declaration.parameters then Opal_types.Variable callee.return_type else
               let values=Hashtbl.create(List.length args) in
               List.iter2(fun (parameter:Opal_ast.parameter) (_,argument)->
                 let value=expand_known_constants environment argument |> fold_integer_constant in
                 Hashtbl.replace values parameter.name (ref(Some value)))callee.declaration.parameters arguments;
               let active_values=ref values and fuel_exhausted=ref false in
               let tick ()=if !constant_fuel=0 then raise Compile_time_fuel_exhausted else decr constant_fuel in
               let rec substitute = function
                 |Name(name,_) as original->(match Hashtbl.find_opt !active_values name with Some value->Option.value ~default:original !value|None->original)
                 |Grouped(value,sp)->Grouped(substitute value,sp)|Unary_negate(value,sp)->Unary_negate(substitute value,sp)
                 |Unary(op,value,sp)->Unary(op,substitute value,sp)
                 |Binary node->Binary{node with left=substitute node.left;right=substitute node.right}
                 |If_expression conditional->If_expression{conditional with conditional_branches=List.map(fun branch->{branch with branch_condition=Option.map substitute branch.branch_condition;branch_result=Option.map substitute branch.branch_result})conditional.conditional_branches}
                 |Call(fn,args,sp)->Call(fn,List.map substitute args,sp)|other->other
               in
               let rec evaluate_condition = function
                 |Boolean(value,_)->Some value
                 |Grouped(value,_)->evaluate_condition value
                 |Unary(Logical_not,value,_)->Option.map not(evaluate_condition value)
                 |Binary node when node.operator=Logical_and->(match evaluate_condition node.left with Some false->Some false|Some true->evaluate_condition node.right|None->None)
                 |Binary node when node.operator=Logical_or->(match evaluate_condition node.left with Some true->Some true|Some false->evaluate_condition node.right|None->None)
                 |Binary node when List.mem node.operator [Equal;Not_equal;Less_than;Less_equal;Greater_than;Greater_equal]->
                     let a=fold_integer_constant(substitute node.left) and b=fold_integer_constant(substitute node.right) in
                     (match a,b with Integer x,Integer y->let cmp=if x.negative<>y.negative then if x.negative then -1 else 1 else let c=Opal_integer.compare(Opal_integer.literal_value x)(Opal_integer.literal_value y) in if x.negative then -c else c in
                        Some(match node.operator with Equal->cmp=0|Not_equal->cmp<>0|Less_than->cmp<0|Less_equal->cmp<=0|Greater_than->cmp>0|Greater_equal->cmp>=0|_->false)|_->None)
                 |Name(name,_) ->(match Hashtbl.find_opt !active_values name with Some value->Option.bind !value evaluate_condition|None->None)
                 |_->None
               in
               let rec evaluate_expression local_values expr_value =
                 tick(); active_values:=local_values;
                 match substitute expr_value with
                 |Loop_expression loop->evaluate_loop local_values loop
                 |Call _ as call->
                     let call=substitute call in
                     ignore(with_constant(fun()->expression caller environment call));
                     (match Expression_table.find_opt constant_references call with Some value->Some(fold_integer_constant value)|None->None)
                 |If_expression conditional->
                     let rec choose=function
                       |[]->None
                       |branch::rest->(match branch.branch_condition with None->Some branch|Some condition->(match evaluate_condition condition with Some true->Some branch|Some false->choose rest|None->None)) in
                     (match choose conditional.conditional_branches with
                      |None->None
                      |Some branch->(match evaluate_statements local_values branch.branch_body with
                          |Some returned->Some returned
                          |None->Option.bind branch.branch_result (evaluate_expression local_values)))
                 |Binary node->Some(fold_integer_constant(Binary{node with left=Option.value ~default:node.left(evaluate_expression local_values node.left);right=Option.value ~default:node.right(evaluate_expression local_values node.right)}))
                 |Unary(op,value,span)->Option.map(fun value->Unary(op,value,span))(evaluate_expression local_values value)
                 |Unary_negate(value,span)->Option.map(fun value->Unary_negate(value,span))(evaluate_expression local_values value)
                 |Grouped(value,span)->Option.map(fun value->Grouped(value,span))(evaluate_expression local_values value)
                 |value->Some value
               and evaluate_statements local_values statements =
                 let previous= !active_values in active_values:=local_values;
                 Fun.protect ~finally:(fun()->active_values:=previous) (fun()->evaluate_statement_sequence local_values statements)
               and evaluate_statement_sequence local_values = function
                 |[]->None
                 |Return(Some value,_)::_->evaluate_expression local_values value |> Option.map fold_integer_constant
                 |Return(None,_)::_->None
                 |Define declaration::rest->
                     tick();
                     let initial=Option.map (fun value->Option.value ~default:(fold_integer_constant(substitute value))(evaluate_expression local_values value)) declaration.binding_initializer in
                     Hashtbl.replace local_values declaration.binding_name (ref initial);
                     evaluate_statements local_values rest
                 |Assign assignment::rest->
                     tick();
                     (match Hashtbl.find_opt local_values assignment.assignment_name with
                      |None->()
                      |Some target->
                          let rhs=Option.value ~default:(substitute assignment.assignment_value)(evaluate_expression local_values assignment.assignment_value) in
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
                 |If_statement conditional::rest->
                     let rec choose = function
                       |[]->None
                       |branch::branches->(match branch.branch_condition with
                           |None->Some branch
                           |Some condition->(match evaluate_condition condition with Some true->Some branch|Some false->choose branches|None->None)) in
                     (match choose conditional.conditional_branches with
                      |Some branch->(match evaluate_statements local_values branch.branch_body with Some value->Some value|None->evaluate_statements local_values rest)
                      |None->evaluate_statements local_values rest)
                 |Loop_statement loop::rest->
                     (match evaluate_loop local_values loop with Some returned->Some returned|None->evaluate_statements local_values rest)
                 |Break transfer::_->
                     let label=Option.map fst transfer.break_label in
                     let value=Option.map(fun value->Option.value ~default:value(evaluate_expression local_values value))transfer.break_value in
                     raise(Compile_time_break(label,value))
                 |Continue transfer::_->raise(Compile_time_continue(Option.map fst transfer.continue_label))
                 |Nested_function _::rest->evaluate_statement_sequence local_values rest
               and evaluate_loop local_values loop =
                 let own_label=Option.map fst loop.loop_label in
                 let catches label=label=None || label=own_label in
                 let item_state=match loop.loop_kind with For_loop range->Some(range.item_name,Hashtbl.find_opt local_values range.item_name)|_->None in
                 Fun.protect ~finally:(fun()->match item_state with Some(name,Some prior)->Hashtbl.replace local_values name prior|Some(name,None)->Hashtbl.remove local_values name|None->()) (fun()->
                 let for_range=match loop.loop_kind with
                   |For_loop range->
                       let get_integer expr=Option.bind(evaluate_expression local_values expr)(fun value->match fold_integer_constant(substitute value)with Integer lit->Some(lit.negative,Opal_integer.literal_value lit)|_->None) in
                       (match get_integer range.start_value,get_integer range.end_value,
                         get_integer(Option.value ~default:(Integer{negative=false;digits="1";span=loop.loop_span})range.step_value) with
                        |Some first,Some last,Some step->Some(range.item_name,range.item_span,range.inclusive,ref first,last,step)
                        |_->None)
                   |_->None in
                 let range_continue inclusive current last step =
                   let compare (an,av)(bn,bv)=if an<>bn then if an then -1 else 1 else let c=Opal_integer.compare av bv in if an then -c else c in
                   let c=compare current last in
                   if snd step="0" then false
                   else if fst step then if inclusive then c>=0 else c>0
                   else if inclusive then c<=0 else c<0 in
                 let rec iterate () =
                   tick(); active_values:=local_values;
                   let allowed=match loop.loop_kind,for_range with
                     |Infinite_loop,_->true
                     |While_loop condition,_->evaluate_condition(substitute condition)=Some true
                     |For_loop _,Some(_,_,inclusive,current,last,step)->range_continue inclusive !current last step
                     |For_loop _,None->false in
                   if not allowed then None else begin
                     (match for_range with
                      |Some(item_name,item_span,_,current,_,_) -> let lit={negative=fst !current;digits=snd !current;span=item_span} in
                          Hashtbl.replace local_values item_name (ref(Some(Integer lit)))
                      |None->());
                     let body_result=try (match evaluate_statements (Hashtbl.copy local_values) loop.loop_body with Some returned->`Return returned|None->`Normal) with
                       |Compile_time_break(label,value) when catches label->`Break value
                       |Compile_time_continue label when catches label->`Continue
                     in
                     match body_result with
                     |`Return returned->Some returned
                     |`Break value->Option.bind value (evaluate_expression local_values)
                     |`Continue|`Normal->
                         (match loop.loop_kind,for_range with
                          |For_loop range,Some(_,item_span,_,current,_,step)->
                              let next=Opal_integer.signed_add !current step in
                              let item_type=match Expression_table.find_opt expression_types range.start_value with
                                |Some term->(match Opal_types.resolve term with Some typ->typ|None->Signed 32)|None->Signed 32 in
                              let fits=match item_type with Signed _|Unsigned _->Opal_integer.literal_fits item_type {negative=fst next;digits=snd next;span=item_span}|_->true in
                              if fits then (current:=next;iterate()) else None
                          |_->iterate())
                   end in
                 try iterate() with
                 |Compile_time_break(label,value) when catches label->Option.bind value (evaluate_expression local_values)
                 |Compile_time_continue label when catches label->iterate())
               in
               (match (try evaluate_statements values callee.declaration.body with
                 |Compile_time_fuel_exhausted->fuel_exhausted:=true;report ~code:"V0017" ~span ("compile-time evaluation exceeded its 1,000,000-step budget while evaluating '"^name^"'");None) with
                |Some expanded->
                    let actual=with_constant(fun()->expression caller environment expanded) in
                    constrain ~code:"V0015" span (Printf.sprintf "compile-time result of '%s'" name) actual (Opal_types.Variable callee.return_type);
                    Expression_table.replace constant_references expr expanded;
                    actual
                |None when not !fuel_exhausted->report ~code:"V0016" ~span (Printf.sprintf "pure function '%s' did not produce a compile-time value" name);
                    Opal_types.Variable callee.return_type
                |None->
                    Opal_types.Variable callee.return_type)
             end else Opal_types.Variable callee.return_type)
    in Expression_table.replace expression_types expr inferred;inferred
  and conditional_type caller environment is_expression conditional =
    let branches=conditional.conditional_branches in
    if is_expression && (match List.rev branches with {branch_condition=None;_}::_->false|_->true) then
      report ~code:"S0050" ~span:conditional.conditional_span "an if expression requires a final else branch";
    let result=ref None in
    let result_source=ref None in
    let rec literal_category=function Integer _->Some `Integer|Float _->Some `Float|Grouped(inner,_)->literal_category inner|Unary_negate(inner,_)->literal_category inner|_->None in
    let type_category term=match Opal_types.resolve term with
      |Some(Signed _|Unsigned _|Isize|Usize)->Some `Integer|Some(F32|F64)->Some `Float|Some Bool->Some `Bool|Some Char->Some `Char|Some Void->Some `Void|None->None in
    let rec floating_constant expression =
      let typ=match Expression_table.find_opt expression_types expression with Some term->(match Opal_types.resolve term with Some(F32|F64 as typ)->typ|_->F64)|None->F64 in
      let parse spelling=try Some(if typ=F32 then Int32.float_of_bits(Opal_float.f32_bits spelling) else Int64.float_of_bits(Opal_float.f64_bits spelling))with _->None in
      match expression with
      |Float literal->parse literal.spelling
      |Float_constant(_,name,_)->Some(if name="NAN" then nan else if name="NEG_INFINITY" then neg_infinity else infinity)
      |Grouped(inner,_)->floating_constant inner
      |Unary_negate(inner,_)->Option.map (~-.) (floating_constant inner)
      |Name _ as name->Option.bind(Expression_table.find_opt constant_references name)floating_constant
      |Binary node when List.mem node.operator [Add;Subtract;Multiply;Divide]->
          (match floating_constant node.left,floating_constant node.right with
           |Some left,Some right->(try let op=match node.operator with Add->"+"|Subtract->"-"|Multiply->"*"|Divide->"/"|_->assert false in
             Some(if typ=F32 then Int32.float_of_bits(Opal_float.f32_binary op (Int32.bits_of_float left)(Int32.bits_of_float right))
                  else Int64.float_of_bits(Opal_float.f64_binary op (Int64.bits_of_float left)(Int64.bits_of_float right)))with _->None)
           |_->None)
      |_->None in
    let rec bool_constant expression = match expression with
      |Boolean(value,_)->Some value
      |Grouped(inner,_)->bool_constant inner
      |Unary(Logical_not,inner,_)->Option.map not (bool_constant inner)
      |Name _ as name->Option.bind(Expression_table.find_opt constant_references name)bool_constant
      |Binary node->(match node.operator with
        |Logical_and->(match bool_constant node.left with Some false->Some false|Some true->bool_constant node.right|None->None)
        |Logical_or->(match bool_constant node.left with Some true->Some true|Some false->bool_constant node.right|None->None)
        |Equal|Not_equal|Less_than|Less_equal|Greater_than|Greater_equal->
            let integer expr=match fold_integer_constant expr with Integer literal->Some(literal.negative,Opal_integer.literal_value literal)|_->None in
            (match integer node.left,integer node.right with
             |Some(ln,lv),Some(rn,rv)->let cmp=if ln<>rn then if ln then -1 else 1 else let c=Opal_integer.compare lv rv in if ln then -c else c in
                Some(match node.operator with Equal->cmp=0|Not_equal->cmp<>0|Less_than->cmp<0|Less_equal->cmp<=0|Greater_than->cmp>0|Greater_equal->cmp>=0|_->false)
             |_->(match floating_constant node.left,floating_constant node.right with
               |Some left,Some right->let unordered=classify_float left=FP_nan||classify_float right=FP_nan in
                   Some(if unordered then node.operator=Not_equal else match node.operator with
                     |Equal->left=right|Not_equal->left<>right|Less_than->left<right|Less_equal->left<=right|Greater_than->left>right|Greater_equal->left>=right|_->false)
               |_->None))
        |_->None)
      |Call _ as call->Option.bind(Expression_table.find_opt constant_references call)bool_constant
      |_->None in
    let rec condition_key expression =
      match expression with
      |Integer x->Some((if x.negative then "-" else "")^x.digits)|Float x->Some x.spelling|Boolean(x,_)->Some(string_of_bool x)
      |Character(x,_)->Some("char:"^string_of_int x)|Name(x,_)->Some("name:"^x)
      |Grouped(inner,_)->condition_key inner
      |Unary_negate(inner,_)->Option.bind(condition_key inner)(fun x->Some("(-"^x^")"))
      |Unary(Logical_not,inner,_)->Option.bind(condition_key inner)(fun x->Some("(not"^x^")"))
      |Unary(Bitwise_not,inner,_)->Option.bind(condition_key inner)(fun x->Some("(~"^x^")"))
      |Binary node->Option.bind(condition_key node.left)(fun left->Option.bind(condition_key node.right)(fun right->Some("("^(match node.operator with Add->"+"|Subtract->"-"|Multiply->"*"|Divide->"/"|Remainder->"%"|Shift_left->"<<"|Shift_right->">>"|Bitwise_and->"&"|Bitwise_xor->"^"|Bitwise_or->"|"|Equal->"=="|Not_equal->"!="|Less_than->"<"|Less_equal->"<="|Greater_than->">"|Greater_equal->">="|Logical_and->"and"|Logical_or->"or")^left^":"^right^")")))
      |Call(name,args,_)->(match resolve_signature caller name with Some fn when fn.declaration.permission=Pure->
          let keys=List.map condition_key args in if List.for_all Option.is_some keys then Some("call:"^name^String.concat ","(List.map Option.get keys))else None|_->None)
      |_->None in
    let seen_conditions=ref [] and earlier_true=ref false and live_branches=ref [] in
    let prior_conditions=ref [] in
    let integer_value expr=match fold_integer_constant expr with Integer literal->Some(literal.negative,Opal_integer.literal_value literal)|_->None in
    let comparison_bound = function
      |Binary node when List.mem node.operator [Less_than;Less_equal;Greater_than;Greater_equal]->
          (match node.left,integer_value node.right with Name(name,_),Some value->Some(name,node.operator,value)|_->None)
      |_->None in
    let impossible_after_false condition = match comparison_bound condition with
      |None->false
      |Some(name,op,(negative,value))->
          List.exists(fun previous->match comparison_bound previous with
            |Some(other,prior,(prior_negative,prior_value)) when other=name && negative=prior_negative->
                let cmp=Opal_integer.compare prior_value value in
                (match prior,op with
                 |Greater_than,Greater_than|Greater_equal,Greater_equal|Greater_equal,Greater_than->cmp<=0
                 |Greater_than,Greater_equal->cmp<0
                 |Less_than,Less_than|Less_equal,Less_equal|Less_equal,Less_than->cmp>=0
                 |Less_than,Less_equal->cmp>0
                 |_->false)
            |_->false)!prior_conditions in
    let outer_events= !current_flow_events in
    let branch_events=List.map(fun branch->
      if is_expression then current_flow_events:=[];
      let branch_is_reachable=ref false in
      (match branch.branch_condition with
      |Some condition->
        let previous_unreachable= !checking_unreachable_branch in
        checking_unreachable_branch:=previous_unreachable || !earlier_true;
        let typ=Fun.protect ~finally:(fun()->checking_unreachable_branch:=previous_unreachable)
          (fun()->expression caller environment condition) in
        let rec abstract_numeric_literal=function Integer _|Float _->true|Grouped(inner,_)->abstract_numeric_literal inner|Unary_negate(inner,_)->abstract_numeric_literal inner|_->false in
        if abstract_numeric_literal condition then report ~code:"T0010" ~span:(expression_span condition) "if condition must have type bool; numeric literals do not convert to bool"
        else constrain ~code:"T0010" (expression_span condition) "if condition" typ (Opal_types.Integer_type Bool);
        (match condition with Call _ when not !checking_unreachable_branch && compile_time_argument environment condition->
          ignore(with_constant(fun()->expression caller environment condition))|_->());
        (match condition with
         |Boolean _->warn ~code:"W0004" ~span:(expression_span condition) "constant boolean condition; use a named const when this is intentional"
         |_->());
        let key=condition_key condition in
        let duplicate=Option.fold ~none:false ~some:(fun key->List.mem key !seen_conditions)key in
        if duplicate || impossible_after_false condition then
          warn ~code:"W0005" ~span:(expression_span condition) "this else-if condition repeats an earlier condition in the same chain";
        Option.iter(fun key->seen_conditions:=key::!seen_conditions)key;
        prior_conditions:=condition::!prior_conditions;
        let known=bool_constant condition in
        branch_is_reachable:=not !earlier_true && known<>Some false;
        (match known with
         |Some false->warn ~code:"W0003" ~span:branch.branch_span "unreachable conditional branch because its condition is always false"
         |Some true when !earlier_true->warn ~code:"W0003" ~span:branch.branch_span "unreachable conditional branch after an earlier condition that is always true"
         |_->());
        if known=Some true then earlier_true:=true
      |None->branch_is_reachable:=not !earlier_true;if !earlier_true then warn ~code:"W0003" ~span:branch.branch_span "unreachable else branch after an earlier condition that is always true");
      if !branch_is_reachable then begin
        let branch=match branch.branch_condition with Some condition when bool_constant condition=Some true->{branch with branch_condition=None}|_->branch in
        live_branches:=branch::!live_branches
      end;
      let prior_unreachable= !checking_unreachable_branch in
      checking_unreachable_branch:=not !branch_is_reachable;
      Fun.protect ~finally:(fun()->checking_unreachable_branch:=prior_unreachable)(fun()->
        if is_expression then ignore((!check_conditional_body) caller (Hashtbl.copy environment) branch.branch_body);
        if is_expression then match branch.branch_result with
          |Some value->let typ=expression caller environment value in
              (match !result with
               |None->result:=Some typ;result_source:=Some value
               |Some expected->
                   let incompatible=match literal_category(Option.value ~default:value !result_source),type_category typ with
                     |Some literal,Some actual when literal<>actual->true
                     |_->(match literal_category value,type_category expected with Some literal,Some actual when literal<>actual->true|_->false) in
                   if incompatible then report ~code:"S0051" ~span:(expression_span value) "if branch result has an incompatible type"
                   else constrain ~code:"S0051" (expression_span value) "if branch result" typ expected)
          |None->(match List.rev branch.branch_body with
              |Return _::_->()
              |_->report ~code:"S0052" ~span:branch.branch_span "each continuing branch of an if expression must end with 'give' or return")
        else Option.iter(fun _->report ~code:"S0053" ~span:branch.branch_span "'give' is only valid in an if expression")branch.branch_result);
      (branch,if !branch_is_reachable then List.rev !current_flow_events else [])
    ) branches in
    Conditional_table.replace reachable_conditional_branches conditional (List.rev !live_branches);
    if is_expression then begin
      let branch_events=List.filter_map(fun(branch,events)->if List.exists(fun live->live.branch_span=branch.branch_span)!live_branches then Some events else None)branch_events in
      let has_reachable_else=match !live_branches with {branch_condition=None;_}::_->true|_->false in
      current_flow_events:=Flow_branches(if has_reachable_else then branch_events else branch_events@[[]])::outer_events
    end;
    (match branches with
     |first_branch::_ when List.length branches=2 ->
         let last=List.nth branches 1 in
         let rec expr_key = function
           |Integer x->(if x.negative then "-" else "")^x.digits|Float x->x.spelling|Boolean(x,_)->string_of_bool x|Character(x,_)->"char"^string_of_int x
           |Float_constant(t,n,_)->"float-constant:"^Opal_integer.type_to_string t^":"^n
           |Format_string(s,_)->"format:"^s|Name(n,_)->"name:"^n|Mut_argument(e,_)->"mut("^expr_key e^")"|Grouped(e,_)->"group("^expr_key e^")"
           |Unary_negate(e,_)->"neg("^expr_key e^")"
           |Unary(op,e,_)->"unary:"^(match op with Bitwise_not->"~"|Logical_not->"not")^"("^expr_key e^")"
           |Binary n->"binary:"^(match n.operator with Add->"+"|Subtract->"-"|Multiply->"*"|Divide->"/"|Remainder->"%"|Shift_left->"<<"|Shift_right->">>"|Bitwise_and->"&"|Bitwise_xor->"^"|Bitwise_or->"|"|Equal->"=="|Not_equal->"!="|Less_than->"<"|Less_equal->"<="|Greater_than->">"|Greater_equal->">="|Logical_and->"and"|Logical_or->"or")^"("^expr_key n.left^","^expr_key n.right^")"
           |Call(n,args,_)->"call:"^n^"("^String.concat ","(List.map expr_key args)^")"
           |If_expression c->"if("^String.concat ";"(List.map branch_key c.conditional_branches)^")"
           |Loop_expression _->"loop-expression"
           |Convert(policy,e,t,_)->"convert:"^(match policy with Safe_conversion->"to"|Wrap_conversion->"wrap"|Saturate_conversion->"saturate"|Bits_conversion->"bits"|Try_conversion->"try")^":"^expr_key e^":"^Opal_integer.type_to_string t
         and branch_key b=(match b.branch_condition with None->"else"|Some e->expr_key e)^"{"^body_key b.branch_body^"}"^(Option.fold ~none:"" ~some:(fun e->"give:"^expr_key e)b.branch_result)
         and stmt_key = function
           |Return(None,_)->"return"|Return(Some e,_)->"return:"^expr_key e
           |Expression(e,_)->"expr:"^expr_key e|Block(body,_)->"block{"^body_key body^"}"
           |Define d->"define:"^(match d.binding_kind with Constant->"const"|Immutable->"val"|Mutable->"var")^":"^d.binding_name^":"^(Option.fold ~none:"" ~some:Opal_integer.type_to_string d.binding_type)^":"^(Option.fold ~none:"" ~some:expr_key d.binding_initializer)
           |Assign a->"assign:"^a.assignment_name^":"^(match a.assignment_operator with Set->"="|Add_assign->"+="|Subtract_assign->"-="|Multiply_assign->"*="|Divide_assign->"/="|Remainder_assign->"%="|Bitwise_and_assign->"&="|Bitwise_or_assign->"|="|Bitwise_xor_assign->"^="|Shift_left_assign->"<<="|Shift_right_assign->">>=")^":"^expr_key a.assignment_value
           |If_statement c->"ifstmt("^String.concat ";"(List.map branch_key c.conditional_branches)^")"
           |Nested_function f->"nested-fn:"^f.name
           |Loop_statement _->"loopstmt"|Break _->"break"|Continue _->"continue"
         and body_key body=String.concat ";"(List.map stmt_key body) in
         (match last.branch_condition with
          |None when body_key first_branch.branch_body=body_key last.branch_body &&
              Option.map expr_key first_branch.branch_result=Option.map expr_key last.branch_result->
              warn ~code:"W0006" ~span:conditional.conditional_span "the if and else branches have structurally identical bodies"
          |_->());
         (match first_branch,last with
          |{branch_condition=Some _;branch_body=[Return(Some(Boolean(true_value,_)),_)];_},
           {branch_condition=None;branch_body=[Return(Some(Boolean(false_value,_)),_)];_} when true_value && not false_value ->
               warn ~code:"W0007" ~span:conditional.conditional_span "boolean return branches are redundant; return the condition directly"
          |{branch_condition=Some _;branch_body=[Return(Some(Boolean(true_value,_)),_)];_},
           {branch_condition=None;branch_body=[Return(Some(Boolean(false_value,_)),_)];_} when not true_value && false_value ->
               warn ~code:"W0007" ~span:conditional.conditional_span "boolean return branches are redundant; return 'not' applied to the condition"
          |_->())
     |_->());
    match !result with Some typ->typ|None when is_expression->Opal_types.Variable(fresh())|None->Opal_types.Integer_type Void
  and loop_type caller environment is_expression loop =
    let id=fresh_loop_id() in
    let label_name=Option.map fst loop.loop_label in
    (match label_name with Some name when List.exists(fun active->active.context_label=Some name)!loop_contexts->
       report ~code:"L0001" ~span:(Option.get loop.loop_label |> snd) (Printf.sprintf "loop label '@%s' is already active" name)|_->());
    if is_expression && loop.loop_kind<>Infinite_loop then
      report ~code:"L0002" ~span:loop.loop_span "only 'loop' can be used as an expression";
    let result_type=if is_expression then Opal_types.Variable(fresh()) else Opal_types.Integer_type Void in
    let static_condition=ref None and static_empty=ref false and static_range_known=ref false and static_iterations=ref None and item=ref None and typed_kind=ref loop.loop_kind in
    (match loop.loop_kind with
     |Infinite_loop->()
     |While_loop condition->
         let actual=expression caller environment condition in
         constrain ~code:"T0010" (expression_span condition) "while condition" actual (Opal_types.Integer_type Bool);
         (match condition with
          |Boolean(true,_)->warn ~code:"W0008" ~span:(expression_span condition) "while true is an infinite loop; use 'loop'"
          |Boolean(false,_)->warn ~code:"W0009" ~span:(expression_span condition) "while false never executes its body"
          |_ ->());
         (match condition with Call _ when compile_time_argument environment condition->
            ignore(with_constant(fun()->expression caller environment condition))|_->());
         let rec evaluate_bool = function
           |Boolean(value,_)->Some value
           |Grouped(value,_)->evaluate_bool value
           |Name _ as value->Option.bind(Expression_table.find_opt constant_references value)evaluate_bool
           |Unary(Logical_not,value,_)->Option.map not(evaluate_bool value)
           |Binary node when node.operator=Logical_and->(match evaluate_bool node.left with Some false->Some false|Some true->evaluate_bool node.right|None->None)
           |Binary node when node.operator=Logical_or->(match evaluate_bool node.left with Some true->Some true|Some false->evaluate_bool node.right|None->None)
           |Binary node when List.mem node.operator [Equal;Not_equal;Less_than;Less_equal;Greater_than;Greater_equal]->
               let value expr=match fold_integer_constant expr with Integer literal->Some(literal.negative,Opal_integer.literal_value literal)|_->None in
               (match value node.left,value node.right with Some(ln,lv),Some(rn,rv)->
                 let cmp=if ln<>rn then if ln then -1 else 1 else let c=Opal_integer.compare lv rv in if ln then -c else c in
                 Some(match node.operator with Equal->cmp=0|Not_equal->cmp<>0|Less_than->cmp<0|Less_equal->cmp<=0|Greater_than->cmp>0|Greater_equal->cmp>=0|_->false)
                |_->Option.bind(Expression_table.find_opt constant_references condition)evaluate_bool)
           |_->Option.bind(Expression_table.find_opt constant_references condition)evaluate_bool in
         static_condition:=evaluate_bool condition
     |For_loop range->
         let start_type=expression caller environment range.start_value in
         let end_type=expression caller environment range.end_value in
         constrain ~code:"L0003" (expression_span range.end_value) "for-loop bounds" start_type end_type;
         if Opal_types.resolve start_type=None && Opal_types.resolve end_type=None then
           constrain ~code:"L0003" (expression_span range.start_value) "default for-loop bound type" start_type (Opal_types.Integer_type(Signed 32));
         let bound_type=match Opal_types.resolve start_type with Some typ->typ|None->Signed 32 in
         let integer_type=match bound_type with Signed _|Unsigned _|Isize|Usize->true|_->false in
         if not integer_type then report ~code:"L0003" ~span:(expression_span range.start_value) "for-loop bounds must have an integer type";
         let step_type=match bound_type with Unsigned bits->Signed bits|Usize->Isize|typ->typ in
         let step_expr=Option.value ~default:(Integer{negative=false;digits="1";span=loop.loop_span}) range.step_value in
         let actual_step=expression caller environment step_expr in
         constrain ~code:"L0004" (expression_span step_expr) "for-loop step" actual_step (Opal_types.Integer_type step_type);
         (match fold_integer_constant(expand_known_constants environment step_expr) with
          |Integer{negative=_;digits="0";_}->report ~code:"L0005" ~span:(expression_span step_expr) "for-loop step cannot be zero"
          |_->());
         let item_binding={local_id=fresh_local_id();local_name=range.item_name;local_kind=Immutable;
           local_type=start_type;initialized=true;assigned=false;used=false;local_span=range.item_span;is_parameter=false;
           constant_value=None;constant_state=0} in
         item:=Some item_binding;
         if range.item_name<>"_" then (all_locals:=item_binding::!all_locals;Hashtbl.replace loop_item_ids item_binding.local_id range.item_span);
         let body_environment=Hashtbl.copy environment in
         if range.item_name<>"_" then Hashtbl.replace body_environment range.item_name item_binding;
         let start_value=match fold_integer_constant(expand_known_constants environment range.start_value)with Integer n->Some(n.negative,Opal_integer.literal_value n)|_->None in
         let end_value=match fold_integer_constant(expand_known_constants environment range.end_value)with Integer n->Some(n.negative,Opal_integer.literal_value n)|_->None in
         let step_value=match fold_integer_constant(expand_known_constants environment step_expr)with Integer n->Some(n.negative,Opal_integer.literal_value n)|_->None in
         (match start_value,end_value,step_value with
          |Some(sn,sv),Some(en,ev),Some(pn,_pv)->
              static_range_known:=true;
              let compare_signed (an,av) (bn,bv)=if an<>bn then if an then -1 else 1 else let c=Opal_integer.compare av bv in if an then -c else c in
              let direction=if pn then -1 else 1 in
              let comparison=compare_signed (sn,sv) (en,ev) in
              static_empty:= if direction>0 then comparison>0 || (comparison=0 && not range.inclusive)
                else comparison<0 || (comparison=0 && not range.inclusive)
                || (direction>0 && comparison=0 && not range.inclusive);
              if !static_empty then static_iterations:=Some 0
              else if _pv<>"0" then begin
                let distance=if direction>0 then Opal_integer.signed_sub (en,ev) (sn,sv)
                  else Opal_integer.signed_sub (sn,sv) (en,ev) in
                let quotient,remainder=Opal_integer.divide_magnitude (snd distance) _pv in
                let cardinality=if range.inclusive then if quotient="0" then 1 else 2
                  else if quotient="0" then if remainder="0" then 0 else 1
                  else if quotient="1" && remainder="0" then 1 else 2 in
                static_iterations:=Some cardinality
              end;
              if !static_empty then warn ~code:"W0010" ~span:loop.loop_span "for-loop interval is empty; its body never executes"
          |_->());
         typed_kind:=For_loop{range with step_value=Some step_expr};
         ignore body_environment);
    let context={context_id=id;context_label=label_name;context_expression=is_expression;context_kind=loop.loop_kind;context_result_type=result_type;
      context_has_break=false;context_break_types=[]} in
    let outer_events= !current_flow_events in
    current_flow_events:=[];
    let body_environment=Hashtbl.copy environment in
    (match !item with Some binding when binding.local_name<>"_"->Hashtbl.replace body_environment binding.local_name binding|_->());
    (match !item with Some binding when binding.local_name<>"_"->emit_flow(Opal_flow.Declare{id=binding.local_id;kind=Opal_flow.Val;initialized=true;span=binding.local_span})|_->());
    loop_contexts:=context::!loop_contexts;
    let prior_unreachable= !checking_unreachable_branch in
    if !static_empty || !static_condition=Some false then checking_unreachable_branch:=true;
    let body_terminates=Fun.protect ~finally:(fun()->loop_contexts:=List.tl !loop_contexts;checking_unreachable_branch:=prior_unreachable)
      (fun()->(!check_loop_body) caller body_environment loop.loop_body) in
    let body_events=List.rev !current_flow_events in
    let can_skip=match loop.loop_kind with
      |Infinite_loop->false
      |While_loop _-> !static_condition<>Some true
      |For_loop _->(match !static_iterations with Some count->count=0|None->true) in
    let can_repeat=match loop.loop_kind with
      |Infinite_loop->true
      |While_loop _-> !static_condition<>Some false
      |For_loop _->(match !static_iterations with Some count->count>1|None->true) in
    let body_reachable=not !static_empty && !static_condition<>Some false in
    current_flow_events:=Flow_loop(id,can_skip,can_repeat,body_reachable,body_events)::outer_events;
    let loop_cannot_fallthrough=match loop.loop_kind with
      |Infinite_loop->not context.context_has_break
      |While_loop _-> !static_condition=Some true && not context.context_has_break
      |For_loop _->false
    in
    Loop_table.replace loop_metadata loop {semantic_loop_id=id;semantic_item= !item;semantic_kind= !typed_kind;
      semantic_type=result_type;semantic_step=(match !typed_kind with For_loop r->r.step_value|_->None);semantic_cannot_fallthrough=loop_cannot_fallthrough;semantic_is_expression=is_expression};
    if loop.loop_kind=Infinite_loop && not context.context_has_break then
      warn ~code:"W0003" ~span:loop.loop_span "loop does not reach a normal exit; following code is unreachable";
    if loop.loop_kind=Infinite_loop && body_terminates && context.context_has_break then
      warn ~code:"W0012" ~span:loop.loop_span "loop exits during its first iteration and never repeats";
    if loop_cannot_fallthrough && (match loop.loop_kind with Infinite_loop|While_loop _->true|_->false) then
      current_flow_events:=Flow_terminate::!current_flow_events;
    if is_expression then result_type else Opal_types.Integer_type Void
  in
  let statement_span = function Return(_,s)|Block(_,s)|Expression(_,s)->s|Define d->d.binding_span|Nested_function f->f.span|Assign a->a.assignment_span|If_statement c->c.conditional_span
    |Loop_statement loop->loop.loop_span|Break b->b.break_span|Continue c->c.continue_span in
  let rec statements info environment unreachable list =
    let terminated=ref false in
    List.iter(fun statement->
      if unreachable|| !terminated then warn ~code:"W0003" ~span:(statement_span statement) "unreachable statement after an unconditional return";
      match statement with
      |Nested_function _->()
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
          discarded_results:=(actual,span)::!discarded_results
      |Block(body,_)->if statements info (Hashtbl.copy environment) (unreachable|| !terminated) body then terminated:=true
      |If_statement conditional->
          ignore(conditional_type info environment false conditional);
          let outer_events= !current_flow_events in
          let live=Option.value ~default:conditional.conditional_branches (Conditional_table.find_opt reachable_conditional_branches conditional) in
          let branch_live branch=List.exists(fun candidate->candidate.branch_span=branch.branch_span)live in
          let branch_results=List.map(fun branch->
            current_flow_events:=[];
            let prior_unreachable= !checking_unreachable_branch in
            checking_unreachable_branch:=not(branch_live branch);
            let exits=statements info (Hashtbl.copy environment) (unreachable|| !terminated) branch.branch_body in
            let branch_events=List.rev !current_flow_events in
            checking_unreachable_branch:=prior_unreachable;
            if branch_live branch then branch_events,(exits) else [],false
          )conditional.conditional_branches in
          let branch_events=List.filteri(fun i _->branch_live(List.nth conditional.conditional_branches i)) (List.map fst branch_results) in
          let branch_returns=List.filteri(fun i _->branch_live(List.nth conditional.conditional_branches i)) (List.map snd branch_results) in
          let has_else=match List.rev live with {branch_condition=None;_}::_->true|_->false in
          current_flow_events:=Flow_branches(if has_else then branch_events else branch_events@[[]])::outer_events;
          if has_else && branch_returns<>[] && List.for_all Fun.id branch_returns then terminated:=true
      |Loop_statement loop->
          ignore(loop_type info environment false loop);
          (match Loop_table.find_opt loop_metadata loop with Some metadata when metadata.semantic_cannot_fallthrough->terminated:=true|_->())
      |Break transfer->
          let target=match transfer.break_label with
            |None->(match !loop_contexts with context::_->Some context|[]->None)
            |Some(name,span)->(match List.find_opt(fun context->context.context_label=Some name)!loop_contexts with
                |Some context->Some context|None->report ~code:"L0007" ~span (Printf.sprintf "loop label '@%s' is not active here" name);None) in
          (match target with
           |None->if transfer.break_label=None then report ~code:"L0008" ~span:transfer.break_span "break is only valid inside a loop"
           |Some context->
               Hashtbl.replace jump_target_ids transfer.break_span.start_pos.offset context.context_id;
               if not unreachable && not !terminated && not !checking_unreachable_branch then context.context_has_break<-true;
               (match transfer.break_value with
                |Some value->
                    if not context.context_expression || context.context_kind<>Infinite_loop then
                      report ~code:"L0009" ~span:transfer.break_span "'break give' must target a loop expression";
                    let actual=expression info environment value in
                    if context.context_expression then constrain ~code:"L0010" (expression_span value) "loop expression result" actual context.context_result_type;
                    (match context.context_break_types with first::_->constrain ~code:"L0010" (expression_span value) "loop break result" actual first|[]->());
                    context.context_break_types<-actual::context.context_break_types
                |None when context.context_expression->report ~code:"L0011" ~span:transfer.break_span "every break from a loop expression must use 'give'"
                |None->());
               current_flow_events:=Flow_break context.context_id::!current_flow_events);
          terminated:=true
      |Continue transfer->
          let target=match transfer.continue_label with
            |None->(match !loop_contexts with context::_->Some context|[]->None)
            |Some(name,span)->(match List.find_opt(fun context->context.context_label=Some name)!loop_contexts with
                |Some context->Some context|None->report ~code:"L0007" ~span (Printf.sprintf "loop label '@%s' is not active here" name);None) in
          (match target with
           |None->if transfer.continue_label=None then report ~code:"L0012" ~span:transfer.continue_span "continue is only valid inside a loop"
           |Some context->Hashtbl.replace jump_target_ids transfer.continue_span.start_pos.offset context.context_id;
               current_flow_events:=Flow_continue context.context_id::!current_flow_events);
          terminated:=true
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
            constant_value=(if declaration.binding_kind=Constant || declaration.binding_kind=Immutable && Option.fold ~none:false ~some:(compile_time_argument environment)initial_value then initial_value else None);
            constant_state=(if declaration.binding_kind=Constant || declaration.binding_kind=Immutable && Option.fold ~none:false ~some:(compile_time_argument environment)initial_value then 2 else 0)} in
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
          Option.iter(fun binding->binding.used<-true)target_before;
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
  check_conditional_body := (fun info environment body->statements info environment false body);
  check_loop_body := (fun info environment body->statements info environment false body);
  List.iter(fun info->
    let f=info.declaration and environment=Hashtbl.create 16 in
    active_function:=Some info;
    current_flow_events:=[];
    List.iter(fun (capture:Opal_ast.binding_decl)->
      let local_type=match capture.binding_type with Some typ->Opal_types.Integer_type typ|None->Opal_types.Variable(fresh()) in
      let parent=List.find_opt(fun outer->outer.local_name=capture.binding_name && outer.local_span=capture.binding_name_span && not outer.is_parameter)!all_locals in
      let binding={local_id=fresh_local_id();local_name="_capture_"^capture.binding_name;local_kind=Constant;local_type;
        initialized=true;assigned=false;used=false;local_span=capture.binding_name_span;is_parameter=false;
        constant_value=capture.binding_initializer;constant_state=0} in
      all_locals:=binding::!all_locals;
      Option.iter(fun parent->Hashtbl.replace captured_parent_ids binding.local_id parent.local_id)parent;
      Hashtbl.replace environment capture.binding_name binding
    )info.captured_constants;
    List.iteri(fun i (parameter:Opal_ast.parameter)->
      if Hashtbl.mem environment parameter.name then report ~code:"S0021" ~span:parameter.span (Printf.sprintf "duplicate parameter '%s'" parameter.name)
      else let binding={local_id=fresh_local_id();local_name=parameter.name;local_kind=(if parameter.mutable_parameter then Mutable else Immutable);
        local_type=Opal_types.Variable info.parameter_types.(i);initialized=true;assigned=false;used=false;
        local_span=parameter.span;is_parameter=true;constant_value=None;constant_state=0} in
        all_locals:=binding::!all_locals;Hashtbl.add environment parameter.name binding;
        emit_flow(Opal_flow.Declare{id=binding.local_id;kind=(if parameter.mutable_parameter then Opal_flow.Var else Opal_flow.Val);initialized=true;span=parameter.span}))f.parameters;
    let rec contains_value_return statements=List.exists(function
      |Return(Some _,_)->true
      |Block(body,_)|Loop_statement{loop_body=body;_}->contains_value_return body
      |If_statement conditional->List.exists(fun branch->contains_value_return branch.branch_body)conditional.conditional_branches
      |_->false)statements in
    let has_value_return=contains_value_return f.body in
    let returns=statements info environment false f.body in
    let must_return_value=match f.return_type with Some Void->false|Some _->true|None when f.name="main"&&f.parent_path=[]->true|None->has_value_return in
    if must_return_value then begin
      if not returns then report ~code:"S0022" ~span:f.span (Printf.sprintf "not every path in function '%s' returns a value" f.name)
    end else constrain ~code:"S0026" f.name_span ("inferred return type of '"^f.name^"'") (Opal_types.Variable info.return_type) (Opal_types.Integer_type Void);
    let nodes=Hashtbl.create 16 and block_id=ref 0 in
    let new_node ()=let id= !block_id in incr block_id;let events=ref [] and successors=ref [] in
      Hashtbl.add nodes id (events,successors);id in
    let entry=new_node() in
    let rec compile_sequence loops sequence start =
      let current=ref start and active=ref true in
      List.iter(function
        |Flow_event event when !active->let events,_=Hashtbl.find nodes !current in events:=event::!events
        |Flow_terminate when !active->active:=false
        |Flow_branches branches when !active->
            let merge=new_node() in
            let entries=List.map(fun _->new_node())branches in
            let _,successors=Hashtbl.find nodes !current in successors:=entries;
            List.iter2(fun branch branch_entry->
              let exit,falls_through=compile_sequence loops branch branch_entry in
              if falls_through then let _,next=Hashtbl.find nodes exit in next:=[merge])branches entries;
            current:=merge
        |Flow_loop(loop_id,can_skip,can_repeat,body_reachable,body) when !active->
            let header=new_node() and body_entry=new_node() and after=new_node() in
            let _,successors=Hashtbl.find nodes !current in successors:=[header];
            let _,header_successors=Hashtbl.find nodes header in
            if not body_reachable then header_successors:=[after]
            else header_successors:=if can_skip then [body_entry;after] else [body_entry];
            let body_exit,body_falls=compile_sequence ((loop_id,header,after)::loops) body body_entry in
            (if body_falls then begin let _,body_successors=Hashtbl.find nodes body_exit in body_successors:=(if can_repeat then [header] else [after]) end);
            current:=after
        |Flow_break loop_id when !active->
            (match List.find_opt(fun(id,_,_)->id=loop_id)loops with
             |Some(_,_,after)->let _,successors=Hashtbl.find nodes !current in successors:=[after]
             |None->());
            active:=false
        |Flow_continue loop_id when !active->
            (match List.find_opt(fun(id,_,_)->id=loop_id)loops with
             |Some(_,header,_)->let _,successors=Hashtbl.find nodes !current in successors:=[header]
             |None->());
            active:=false
        |_->())sequence;
      !current,!active
    in
    ignore(compile_sequence [] (List.rev !current_flow_events) entry);
    let blocks=Hashtbl.fold(fun id (events,successors) acc->{Opal_flow.id=id;events=List.rev !events;successors= !successors}::acc)nodes [] in
    let graph={Opal_flow.entry;blocks} in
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
      (if Hashtbl.mem loop_item_ids local.local_id then
         warn ~code:"W0013" ~span:local.local_span (Printf.sprintf "for-loop item '%s' is never used; use '_' to discard it" local.local_name)
       else warn ~code:"W0001" ~span:local.local_span (Printf.sprintf "'%s' is never used" local.local_name));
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
    |(Name _|Call _) as expression->Option.bind (match Expression_table.find_opt constant_references expression with Some x->Some x|None->Expression_table.find_opt conversion_constant_references expression) integer_constant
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
            |(Name _|Call _) as expr->Option.bind (match Expression_table.find_opt constant_references expr with Some x->Some x|None->Expression_table.find_opt conversion_constant_references expr) float_constant
            |_->None))
    |Float_constant(_,name,_)->if name="INFINITY" then Some infinity else if name="NAN" then Some nan else if name="NEG_INFINITY" then Some neg_infinity else None
    |_->None in
  let effective_type = function Isize->Signed pointer_bits|Usize->Unsigned pointer_bits|typ->typ in
  let integer_width = function Signed n|Unsigned n->Some n|Isize|Usize->Some pointer_bits|_->None in
  let type_width = function F32->Some 32|F64->Some 64|typ->integer_width typ in
  let float_precision = function F32->24|F64->53|_->0 in
  let integer_bounds typ = match effective_integer_type(effective_type typ) with
    |Some typ->let low,high=Opal_integer.bounds typ in low,high
    |None->assert false in
  let type_safe_conversion source destination =
    let source=effective_type source and destination=effective_type destination in
    if source=destination then true else
    match integer_width source,integer_width destination with
    |Some _,Some _->
        let sl,sh=integer_bounds source and dl,dh=integer_bounds destination in
        let compare_signed a b=
          let negative x=String.length x>0&&x.[0]='-' in
          let magnitude x=if negative x then String.sub x 1(String.length x-1)else x in
          if negative a<>negative b then if negative a then -1 else 1 else
          let order=Opal_integer.compare(magnitude a)(magnitude b)in if negative a then -order else order in
        compare_signed sl dl>=0 && compare_signed sh dh<=0
    |_,Some _ when source=Bool->true
    |_,Some _ when source=Char && (destination=Signed 32 || destination=Unsigned 32)->true
    |Some sw,None when is_float destination -> sw<=float_precision destination
    |None,Some _ when is_float source -> false
    |None,None when source=F32 && destination=F64 -> true
    |_,None when source=Bool && is_float destination -> true
    |_,None when source=Char && (destination=F32 || destination=F64) -> true
    |_->false in
  let rec constant_integer_value = function
    |Integer literal->Some(literal.negative,Opal_integer.literal_value literal)
    |Character(scalar,_)->Some(false,string_of_int scalar)
    |Boolean(value,_)->Some(false,if value then "1" else "0")
    |Grouped(inner,_)->constant_integer_value inner
    |Unary_negate(inner,_)->Option.map(fun(negative,digits)->not negative && digits<>"0",digits)(constant_integer_value inner)
    |Convert((Safe_conversion|Wrap_conversion|Saturate_conversion),inner,_,_)->constant_integer_value inner
    |Binary _ as expression->integer_constant expression
    |(Name _|Call _) as expression->Option.bind (match Expression_table.find_opt constant_references expression with Some x->Some x|None->Expression_table.find_opt conversion_constant_references expression) constant_integer_value
    |_->None in
  let exact_integer_float (negative,digits) destination =
    try
      let spelling=(if negative then "-" else "")^digits in
      let value=float_of_string spelling in
      let value=if destination=F32 then Int32.float_of_bits(Opal_float.f32_bits(Printf.sprintf "%.17g" value)) else value in
      Float.is_finite value && Printf.sprintf "%.0f" value=spelling
    with _->false in
  let constant_conversion_is_safe source operand destination =
    let source=effective_type source and destination=effective_type destination in
    match constant_integer_value operand with
    |Some(negative,digits)->
        (match effective_integer_type destination with
         |Some integer->Opal_integer.literal_fits integer {negative;digits;span=expression_span operand}
         |None when is_float destination->exact_integer_float (negative,digits) destination
         |None when destination=Char->not negative && Opal_integer.compare digits "1114111"<=0 && not(Opal_integer.compare digits "55296">=0 && Opal_integer.compare digits "57343"<=0)
         |None when destination=Bool->digits="0"||not negative && digits="1"
         |_->false)
    |None->(match float_constant operand with
      |Some value when is_float source && is_float destination->
          if Float.is_nan value then false else
          let converted=if destination=F32 then Int32.float_of_bits(Opal_float.f32_bits(Printf.sprintf "%.17g" value)) else value in
          converted=value
      |Some value when is_float source->
          if not(Float.is_finite value) then false else
          (match effective_integer_type destination with
           |Some integer->
               let truncated=Float.trunc value in
               if truncated<>value then false else
               let negative=truncated<0. in
               let digits=Printf.sprintf "%.0f" (abs_float truncated) in
               Opal_integer.literal_fits integer {negative;digits;span=expression_span operand}
           |None when destination=Bool->value=0.||value=1.
           |None when destination=Char->Float.trunc value=value && value>=0. && value<=1114111. && not(value>=55296.&&value<=57343.)
           |_->false)
      |Some _->false|None->false) in
  List.iter(fun(policy,source_term,operand,target_type,span)->match resolved_type source_term with
    |None->()
    |Some source->
        let numeric typ=is_integer typ||is_float typ in
        let valid=match policy with
          |Safe_conversion->
              let by_type=type_safe_conversion source target_type in
              if by_type then true else
              let constant=constant_integer_value operand<>None||float_constant operand<>None in
              if constant && constant_conversion_is_safe source operand target_type then true
              else if constant then (report ~code:"T0026" ~span (Printf.sprintf "constant value cannot be converted from %s to %s without losing information" (Opal_integer.type_to_string source) (Opal_integer.type_to_string target_type));false)
              else (report ~code:"T0022" ~span (Printf.sprintf "conversion from %s to %s is not guaranteed to preserve the value; use an explicit boundary policy" (Opal_integer.type_to_string source) (Opal_integer.type_to_string target_type));false)
          |Wrap_conversion->if is_integer source && is_integer target_type then true else (report ~code:"T0023" ~span "'wrap to' requires integer source and destination types";false)
          |Saturate_conversion->if numeric source && numeric target_type then true else (report ~code:"T0024" ~span "'saturate to' requires numeric source and destination types";false)
          |Bits_conversion->if numeric source && numeric target_type && type_width source=type_width target_type then true else (report ~code:"T0025" ~span "'bits to' requires numeric types with the same bit width";false)
          |Try_conversion->false in
        ignore valid
  )!conversions;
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
     |Convert(_,inner,_,_)->inspect_constants inner
     |Call(_,args,_)->List.iter inspect_constants args|_->()) in
  let rec inspect_statement = function
    |Nested_function _->()
    |Return(Some expr,_)|Expression(expr,_)->inspect_constants expr
    |Block(body,_)->List.iter inspect_statement body
    |Define declaration->Option.iter inspect_constants declaration.binding_initializer
    |If_statement conditional->List.iter(fun branch->Option.iter inspect_constants branch.branch_condition;List.iter inspect_statement branch.branch_body;Option.iter inspect_constants branch.branch_result)conditional.conditional_branches
    |Loop_statement loop->(match loop.loop_kind with While_loop condition->inspect_constants condition|For_loop r->inspect_constants r.start_value;inspect_constants r.end_value;Option.iter inspect_constants r.step_value|Infinite_loop->());List.iter inspect_statement loop.loop_body
    |Break transfer->Option.iter inspect_constants transfer.break_value
    |Continue _->()
    |Assign assignment->inspect_constants assignment.assignment_value
    |Return(None,_)->() in
  List.iter(fun info->List.iter inspect_statement info.declaration.body)infos;
  List.iter(fun constant->Option.iter inspect_constants constant.binding_initializer)constants;
  List.iter(fun(term,span)->if Opal_types.resolve term=Some Void then
    report ~code:"S0026" ~span "a void function must use 'return' without an expression")!void_returns;
  List.iter(fun(term,span)->match Opal_types.resolve term with
    |Some Void->()
    |Some _->warn ~code:"W0014" ~span ~notes:["write 'val _ = function_call(...)' when discarding the result is intentional"] "function result is discarded; bind it or discard it explicitly"
    |None->())!discarded_results;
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
      |Typed_convert(policy,operand,target_type,span)->
          let operand=fold_constant operand in
          let target=effective_type target_type in
          let literal negative digits=Typed_integer({negative=negative&&digits<>"0";digits=Opal_integer.normalize digits;span},target_type) in
          let signed_value text=String.length text>0&&text.[0]='-',if String.length text>0&&text.[0]='-' then String.sub text 1(String.length text-1)else text in
          let integer_bounds typ=match typ with Signed _|Unsigned _->Opal_integer.bounds typ|_->assert false in
          let clamp_integer (negative,digits) destination=
            let low,high=integer_bounds destination in
            let low_value=signed_value low and high_value=signed_value high in
            if compare_int (negative,digits) low_value<0 then low_value
            else if compare_int (negative,digits) high_value>0 then high_value
            else negative,digits in
          let bits_for_integer typ value=Opal_integer.to_fixed_bits (effective_type typ) value in
          let bits_as_integer destination bits=let value=Opal_integer.of_fixed_bits (effective_type destination) bits in Typed_integer({value with span},target_type) in
          let source_integer=int_value operand in
          let source_float=Option.bind (match operand with Typed_float(_,t)|Typed_float_constant(t,_,_)->Some t|_->None) (fun typ->float_value typ operand) in
          let exact_integer_as_float (negative,digits) typ =
            let spelling=(if negative then "-" else "")^digits in
            let value=try float_of_string spelling with _->infinity in
            let value=if typ=F32 then Int32.float_of_bits(Int32.bits_of_float value) else value in
            if not(Float.is_finite value) || Printf.sprintf "%.0f" value<>spelling then None else Some(make_float typ value span) in
          let target_integer=match target with Signed _|Unsigned _->true|_->false in
          let result=match policy,operand with
            |Bits_conversion,Typed_integer(_,source_type) when target_integer->Some(bits_as_integer target_type (bits_for_integer source_type (Option.get source_integer)))
            |Bits_conversion,Typed_float(literal,source_type) when target_integer->
                let bits=if source_type=F32 then let value=Opal_float.f32_bits literal.spelling in
                    String.init 32(fun i->if Int32.logand value(Int32.shift_left 1l(31-i))=0l then '0' else '1')
                  else let value=Opal_float.f64_bits literal.spelling in String.init 64(fun i->if Int64.logand value(Int64.shift_left 1L(63-i))=0L then '0' else '1') in
                Some(bits_as_integer target_type bits)
            |(Safe_conversion|Saturate_conversion),Typed_integer(_,_) when target_integer->
                Option.map(fun value->let value=if policy=Saturate_conversion then clamp_integer value target else value in literal(fst value)(snd value))source_integer
            |(Safe_conversion|Saturate_conversion),Typed_integer(_,_) when is_float target->
                Option.bind source_integer(fun value->if policy=Safe_conversion then exact_integer_as_float value target else
                  let spelling=(if fst value then "-" else "")^snd value in
                  let v=try float_of_string spelling with _->if fst value then neg_infinity else infinity in
                  let v=if target=F32 then Int32.float_of_bits(Int32.bits_of_float v) else v in
                  if Float.is_infinite v then let max=if target=F32 then Int32.float_of_bits 0x7f7fffffl else Int64.float_of_bits 0x7fefffffffffffffL in Some(make_float target (if v<0. then -.max else max) span) else Some(make_float target v span))
            |(Safe_conversion|Saturate_conversion),Typed_float(_,_) when target_integer->
                Option.bind source_float(fun value->
                  let low,high=integer_bounds target in let low_value=signed_value low and high_value=signed_value high in
                  if policy=Safe_conversion then
                    if not(Float.is_finite value)||Float.trunc value<>value then None else
                    let negative=value<0. in let digits=Printf.sprintf "%.0f"(abs_float value) in
                    let converted=negative,digits in if compare_int converted low_value<0||compare_int converted high_value>0 then None else Some(literal negative digits)
                  else if Float.is_nan value then Some(literal false "0")
                  else if value=infinity then Some(literal(fst high_value)(snd high_value))
                  else if value=neg_infinity then Some(literal(fst low_value)(snd low_value))
                  else let truncated=Float.trunc value in let converted=(truncated<0.),Printf.sprintf "%.0f"(abs_float truncated) in
                    let converted=if compare_int converted low_value<0 then low_value else if compare_int converted high_value>0 then high_value else converted in
                    Some(literal(fst converted)(snd converted)))
            |(Safe_conversion|Saturate_conversion),Typed_float(_,_) when is_float target->
                Option.map(fun value->
                  let max_f32=Int32.float_of_bits 0x7f7fffffl in
                  let value=if policy=Safe_conversion then value else if Float.is_nan value then 0.
                    else if value=infinity then (if target=F32 then Int32.float_of_bits 0x7f7fffffl else Int64.float_of_bits 0x7fefffffffffffffL)
                    else if value=neg_infinity then (if target=F32 then Int32.float_of_bits 0xff7fffffl else Int64.float_of_bits 0xffeffffffffffffL)
                    else if target=F32 && value>max_f32 then max_f32
                    else if target=F32 && value < -.max_f32 then -.max_f32
                    else value in make_float target value span)source_float
            |(Safe_conversion|Saturate_conversion),Typed_float_constant(source_type,name,_) when target_integer || is_float target->
                let value=if name="NAN" then nan else if name="INFINITY" then infinity else if name="NEG_INFINITY" then neg_infinity else nan in
                (match policy with
                 |Safe_conversion when is_float target && (source_type=target || source_type=F32&&target=F64)->Some(make_float target value span)
                 |Saturate_conversion when target_integer->
                    let low,high=integer_bounds target in let bound=if value=neg_infinity then low else if value=infinity then high else "0" in let negative,digits=signed_value bound in Some(literal negative digits)
                 |Saturate_conversion when is_float target->
                    let result=if Float.is_nan value then 0. else if value=neg_infinity then (if target=F32 then Int32.float_of_bits 0xff7fffffl else Int64.float_of_bits 0xffeffffffffffffL) else if value=infinity then (if target=F32 then Int32.float_of_bits 0x7f7fffffl else Int64.float_of_bits 0x7fefffffffffffffL) else value in Some(make_float target result span)
                 |_->None)
            |Safe_conversion,Typed_character(scalar,_) when target_integer->Some(literal false(string_of_int scalar))
            |Safe_conversion,Typed_boolean(value,_) when target_integer->Some(literal false(if value then "1" else "0"))
            |Safe_conversion,Typed_integer(_,_) when target=Bool->Option.map(fun(negative,digits)->Typed_boolean(not negative&&digits<>"0",span))source_integer
            |Safe_conversion,Typed_integer(_,_) when target=Char->Option.bind source_integer(fun(negative,digits)->if negative then None else try Some(Typed_character(int_of_string digits,span))with _->None)
            |Safe_conversion,Typed_boolean(value,_) when is_float target->Some(make_float target (if value then 1. else 0.) span)
            |Safe_conversion,Typed_character(value,_) when is_float target->Some(make_float target (float_of_int value) span)
            |_->None in
          Option.value ~default:(Typed_convert(policy,operand,target_type,span))result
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
      |Unary_negate(operand,span)->
          (match operand with
           |Integer literal->Typed_integer({literal with negative=not literal.negative},typ)
           |_->let typed_operand=match operand with Float literal->Typed_float(literal,typ)|_->typed_expression operand in
               Typed_unary_negate(typed_operand,typ,span))
      |Unary(operator,operand,span)->Typed_unary(operator,typed_expression operand,typ,span)
      |Binary node->Typed_binary(typed_expression node.left,node.operator,typed_expression node.right,typ,node.span)
      |Convert(policy,operand,target,span)->Typed_convert(policy,typed_expression operand,target,span)
      |If_expression conditional->
          (match Conditional_table.find_opt reachable_conditional_branches conditional with
           |Some [{branch_body=[];branch_result=Some value;branch_condition=None;_}]->fold_constant(typed_expression value)
           |_->Typed_if_expression(typed_conditional conditional typ true))
      |Loop_expression loop->Typed_loop_expression(typed_loop loop)
      |Grouped(operand,_)->typed_expression operand
      |Mut_argument(operand,_)->typed_expression operand
      |Name(name,span)->(match Expression_table.find_opt constant_references expr with
          |Some value->fold_constant(typed_expression value)
          |None->(match Expression_table.find_opt local_references expr with
          |Some local when local.is_parameter && local.local_kind<>Mutable->Typed_parameter(name,typ,span)
          |Some local when local.is_parameter->Typed_local(local.local_id,name,typ,span)
          |Some local->Typed_local(local.local_id,name,typ,span)
          |None->Typed_parameter(name,typ,span)))
      |Call("debug_print",_args,span)->(match Expression_table.find_opt debug_print_calls expr with
          |Some(template,args,_pieces)->Typed_debug_print(template,List.map typed_expression args,span)
          |None->Typed_debug_print("",[],span))
      |Call("debug_read_i32",[],span)->Typed_debug_read_i32 span
      |Call("debug_read_i32",_,span)->Typed_debug_read_i32 span
      |Call(name,args,span)->(match Expression_table.find_opt constant_references expr with
          |Some value->fold_constant(typed_expression value)
          |None->let callee=Option.value ~default:name (Expression_table.find_opt resolved_calls expr) in
              Typed_call(callee,List.map(function Mut_argument(value,_)->{typed_argument_mutable=true;typed_argument_value=typed_expression value}
                |value->{typed_argument_mutable=false;typed_argument_value=typed_expression value})args,typ,span))
      |Float_constant(typ,name,span)->Typed_float_constant(typ,name,span)
    and typed_conditional conditional typ is_expression =
      let branches=Option.value ~default:conditional.conditional_branches (Conditional_table.find_opt reachable_conditional_branches conditional) in
      {typed_conditional_branches=List.map(fun branch->{
        typed_branch_condition=Option.map typed_expression branch.branch_condition;
        typed_branch_body=typed_statements branch.branch_body;
        typed_branch_result=Option.map typed_expression branch.branch_result;
        typed_branch_span=branch.branch_span}) branches;
       typed_conditional_type=typ;typed_conditional_is_expression=is_expression;typed_conditional_span=conditional.conditional_span}
    and typed_loop loop =
      let metadata=Option.value ~default:{semantic_loop_id=(-1);semantic_item=None;semantic_kind=loop.loop_kind;
        semantic_type=Opal_types.Integer_type(Signed 32);semantic_step=None;semantic_cannot_fallthrough=false;semantic_is_expression=false}(Loop_table.find_opt loop_metadata loop) in
      let typed_kind=match metadata.semantic_kind with
        |Infinite_loop->Typed_infinite_loop
        |While_loop condition->Typed_while_loop(typed_expression condition)
        |For_loop range->
            let item=metadata.semantic_item in
            let item_id=Option.fold ~none:(-1) ~some:(fun binding->binding.local_id)item in
            let item_type=Option.fold ~none:(Signed 32) ~some:(fun binding->Option.value ~default:(Signed 32)(Opal_types.resolve binding.local_type))item in
            let step=Option.value ~default:(Integer{negative=false;digits="1";span=loop.loop_span})metadata.semantic_step in
            Typed_for_loop{typed_item_name=range.item_name;typed_item_id=item_id;typed_item_type=item_type;
              typed_start_value=typed_expression range.start_value;typed_inclusive=range.inclusive;
              typed_end_value=typed_expression range.end_value;typed_step_value=typed_expression step} in
      {typed_loop_id=metadata.semantic_loop_id;typed_loop_label=loop.loop_label;typed_loop_kind=typed_kind;
       typed_loop_body=typed_statements loop.loop_body;typed_loop_span=loop.loop_span;typed_loop_is_expression=metadata.semantic_is_expression;
       typed_loop_result_type=Option.value ~default:Void (Opal_types.resolve metadata.semantic_type)}
    and typed_statements statements=List.concat_map(function
      |Nested_function _->[]
      |Return(value,span)->[Typed_return(Option.map typed_expression value,span)]
      |Expression(value,span)->[Typed_expression(typed_expression value,span)]
      |Block(body,span)->[Typed_block(typed_statements body,span)]
      |Define d -> let binding=List.find(fun local->local.local_name=d.binding_name && local.local_span=d.binding_name_span && not local.is_parameter)!all_locals in
          if binding.local_kind=Constant then [] else [Typed_define{local_id=binding.local_id;local_name=binding.local_name;local_kind=binding.local_kind;
            local_type=Option.value ~default:(Signed 32)(Opal_types.resolve binding.local_type);
            local_initializer=Option.map typed_expression d.binding_initializer;local_span=d.binding_span}]
      |If_statement conditional ->
          [Typed_if_statement(typed_conditional conditional Void false)]
      |Loop_statement loop->[Typed_loop_statement(typed_loop loop)]
      |Break transfer->[Typed_break{typed_break_target=Option.value ~default:(-1)(Hashtbl.find_opt jump_target_ids transfer.break_span.start_pos.offset);
          typed_break_value=Option.map typed_expression transfer.break_value;typed_break_span=transfer.break_span}]
      |Continue transfer->[Typed_continue{typed_continue_target=Option.value ~default:(-1)(Hashtbl.find_opt jump_target_ids transfer.continue_span.start_pos.offset);
          typed_continue_span=transfer.continue_span}]
      |Assign a -> let binding=Option.value ~default:{local_id=(-1);local_name=a.assignment_name;local_kind=Mutable;local_type=Opal_types.Integer_type(Signed 32);initialized=true;assigned=false;used=true;local_span=a.assignment_name_span;is_parameter=false;constant_value=None;constant_state=0}(Hashtbl.find_opt assignment_targets a.assignment_span.start_pos.offset) in
          let op=match a.assignment_operator with Set->Opal_ast.Set|Add_assign->Add_assign|Subtract_assign->Subtract_assign|Multiply_assign->Multiply_assign|Divide_assign->Divide_assign|Remainder_assign->Remainder_assign|Bitwise_and_assign->Bitwise_and_assign|Bitwise_or_assign->Bitwise_or_assign|Bitwise_xor_assign->Bitwise_xor_assign|Shift_left_assign->Shift_left_assign|Shift_right_assign->Shift_right_assign in
          [Typed_assign{target_id=binding.local_id;target_name=binding.local_name;target_operator=op;target_value=typed_expression a.assignment_value;
            target_type=Option.value ~default:(Signed 32)(Opal_types.resolve binding.local_type);target_span=a.assignment_span}])statements
    in
    let typed_functions=List.map(fun info->{typed_name=info.declaration.symbol_name;typed_name_span=info.declaration.name_span;
      typed_permission=info.declaration.permission;
      typed_parameters=List.mapi(fun i (parameter:Opal_ast.parameter)->
        let local=List.find_opt(fun local->local.is_parameter&&local.local_name=parameter.name&&local.local_span=parameter.span)!all_locals in
        {typed_name=parameter.name;typed_type=resolve info.parameter_types.(i);typed_mutable=parameter.mutable_parameter;
         typed_local_id=Option.fold ~none:(-1) ~some:(fun local->local.local_id)local;typed_span=parameter.span})info.declaration.parameters;
      typed_return_type=resolve info.return_type;typed_body=typed_statements info.declaration.body;
      typed_documentation=info.declaration.documentation;typed_span=info.declaration.span})infos in
    {typed_constants=[];typed_functions}
  in
  {diagnostics;typed_program}
