let lower (program : Opal_ast.typed_program) : Opal_ir.module_ =
  let integer_type = function
    | Opal_ast.Signed width -> Opal_ir.Signed width | Opal_ast.Unsigned width -> Opal_ir.Unsigned width
    | Opal_ast.Isize -> Opal_ir.Isize | Opal_ast.Usize -> Opal_ir.Usize | Opal_ast.F32 -> Opal_ir.F32
    | Opal_ast.F64 -> Opal_ir.F64 | Opal_ast.Bool -> Opal_ir.Bool | Opal_ast.Char -> Opal_ir.Char | Opal_ast.Void -> Opal_ir.Void in
  let permission = function
    | Opal_ast.Pure -> Opal_ir.Pure
    | Opal_ast.General_effects -> Opal_ir.General_effects
  in
  let rec expression = function
    | Opal_ast.Typed_integer (literal, typ) ->
        Opal_ir.Integer_constant { negative=literal.negative; digits=literal.digits; typ=integer_type typ; span=literal.span }
    | Opal_ast.Typed_float (literal,typ) -> Opal_ir.Float_constant {spelling=literal.spelling;typ=integer_type typ;span=literal.span}
    | Opal_ast.Typed_boolean (value,span) -> Opal_ir.Boolean_constant {value;span}
    | Opal_ast.Typed_character (scalar,span) -> Opal_ir.Character_constant {scalar;span}
    | Opal_ast.Typed_unary_negate (operand,typ,span) -> Opal_ir.Unary_negate {operand=expression operand;typ=integer_type typ;span}
    | Opal_ast.Typed_unary (operator,operand,typ,span) ->
        let operator=match operator with Opal_ast.Bitwise_not->Opal_ir.Bitwise_not|Logical_not->Logical_not in
        Opal_ir.Unary {operator;operand=expression operand;typ=integer_type typ;span}
    | Opal_ast.Typed_binary (left,operator,right,typ,span) ->
        let operator=match operator with
        |Opal_ast.Add->Opal_ir.Add|Subtract->Subtract|Multiply->Multiply|Divide->Divide|Remainder->Remainder
        |Shift_left->Shift_left|Shift_right->Shift_right|Bitwise_and->Bitwise_and|Bitwise_xor->Bitwise_xor|Bitwise_or->Bitwise_or
        |Equal->Equal|Not_equal->Not_equal|Less_than->Less_than|Less_equal->Less_equal|Greater_than->Greater_than|Greater_equal->Greater_equal
        |Logical_and->Logical_and|Logical_or->Logical_or in
        Opal_ir.Binary {left=expression left;operator;right=expression right;typ=integer_type typ;span}
    | Opal_ast.Typed_parameter (name, typ, span) -> Opal_ir.Parameter {name;typ=integer_type typ;span}
    | Opal_ast.Typed_local (id,name,typ,span) -> Opal_ir.Local_variable {id;name;typ=integer_type typ;span}
    | Opal_ast.Typed_call (callee, arguments, typ, span) ->
        Opal_ir.Call {callee;arguments=List.map expression arguments;typ=integer_type typ;span}
    | Opal_ast.Typed_debug_print (format,arguments,span) ->
        Opal_ir.Debug_print {format;arguments=List.map expression arguments;span}
    | Opal_ast.Typed_float_constant (typ,name,span) -> Opal_ir.Float_constant {spelling=name;typ=integer_type typ;span}
  in
  let rec statement = function
    | Opal_ast.Typed_return (value, span) -> Opal_ir.Return (Option.map expression value, span)
    | Opal_ast.Typed_expression (value,span) -> Opal_ir.Expression (expression value,span)
    | Opal_ast.Typed_block (body, span) -> Opal_ir.Block (List.map statement body, span)
    | Opal_ast.Typed_define d -> Opal_ir.Define_local{id=d.local_id;name=d.local_name;kind=d.local_kind;typ=integer_type d.local_type;initial_value=Option.map expression d.local_initializer;span=d.local_span}
    | Opal_ast.Typed_assign a ->
        let operator=match a.target_operator with
        |Opal_ast.Set->Opal_ir.Set|Add_assign->Add_assign|Subtract_assign->Subtract_assign|Multiply_assign->Multiply_assign|Divide_assign->Divide_assign|Remainder_assign->Remainder_assign
        |Bitwise_and_assign->Bitwise_and_assign|Bitwise_or_assign->Bitwise_or_assign|Bitwise_xor_assign->Bitwise_xor_assign|Shift_left_assign->Shift_left_assign|Shift_right_assign->Shift_right_assign in
        Opal_ir.Assign_local{id=a.target_id;name=a.target_name;operator;value=expression a.target_value;typ=integer_type a.target_type;span=a.target_span}
  in
  List.map (fun (fn : Opal_ast.typed_function_decl) ->
    { Opal_ir.name=fn.typed_name; permission=permission fn.typed_permission;
      parameters=List.map (fun (p : Opal_ast.typed_parameter) ->
        {Opal_ir.name=p.typed_name;typ=integer_type p.typed_type;span=p.typed_span}) fn.typed_parameters;
      result=integer_type fn.typed_return_type; body=List.map statement fn.typed_body; span=fn.typed_span }) program.typed_functions
