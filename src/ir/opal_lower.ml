let lower (program : Opal_ast.typed_program) : Opal_ir.module_ =
  Hashtbl.reset Opal_ir.opaque_definitions;
  let rec value_type = function
    | Opal_ast.Named name ->
        if not (Hashtbl.mem Opal_ir.opaque_definitions name) then begin
          Hashtbl.replace Opal_ir.opaque_definitions name (Opal_ir.Opaque name);
          Hashtbl.replace Opal_ir.opaque_definitions name
            (value_type (Opal_nominal.expand (Opal_ast.Named name)))
        end;
        Opal_ir.Opaque name
    | Opal_ast.Signed width -> Opal_ir.Signed width
    | Opal_ast.Unsigned width -> Opal_ir.Unsigned width
    | Opal_ast.Isize -> Opal_ir.Isize
    | Opal_ast.Usize -> Opal_ir.Usize
    | Opal_ast.F32 -> Opal_ir.F32
    | Opal_ast.F64 -> Opal_ir.F64
    | Opal_ast.Bool -> Opal_ir.Bool
    | Opal_ast.Char -> Opal_ir.Char
    | Opal_ast.Void -> Opal_ir.Void
    | Opal_ast.Region -> Opal_ir.Region
    | Opal_ast.Str -> Opal_ir.Str
    | Opal_ast.Mmio (_, target) -> Opal_ir.Mmio (value_type target)
    | Opal_ast.Raw_pointer (_, target) -> Opal_ir.Raw_pointer (value_type target)
    | Opal_ast.Tuple elements -> Opal_ir.Tuple (List.map value_type elements)
    | Opal_ast.Array (length, element) -> Opal_ir.Array (length, value_type element)
    | Opal_ast.Slice (_, element) ->
        (* Mutability is enforced by the semantic pass; the IR sees one slice type. *)
        Opal_ir.Slice (false, value_type element)
    | Opal_ast.View (_, target) -> Opal_ir.View (false, value_type target)
    | Opal_ast.Overlay (tag, variants) ->
        Opal_ir.Overlay
          (value_type tag, List.map (fun (d, fields) -> (d, List.map value_type fields)) variants)
    | Opal_ast.Array_pending _ -> invalid_arg "an unresolved array length reached lowering"
  in
  let permission = function
    | Opal_ast.Pure -> Opal_ir.Pure
    | Opal_ast.General_effects -> Opal_ir.General_effects
  in
  let rec expression = function
    | Opal_ast.Typed_integer (literal, typ) ->
        Opal_ir.Integer_constant
          {
            negative = literal.negative;
            digits = literal.digits;
            typ = value_type typ;
            span = literal.span;
          }
    | Opal_ast.Typed_float (literal, typ) ->
        Opal_ir.Float_constant
          { spelling = literal.spelling; typ = value_type typ; span = literal.span }
    | Opal_ast.Typed_boolean (value, span) -> Opal_ir.Boolean_constant { value; span }
    | Opal_ast.Typed_character (scalar, span) -> Opal_ir.Character_constant { scalar; span }
    | Opal_ast.Typed_unary_negate (operand, typ, span) ->
        Opal_ir.Unary_negate { operand = expression operand; typ = value_type typ; span }
    | Opal_ast.Typed_unary (operator, operand, typ, span) ->
        let operator =
          match operator with
          | Opal_ast.Bitwise_not -> Opal_ir.Bitwise_not
          | Logical_not -> Logical_not
        in
        Opal_ir.Unary { operator; operand = expression operand; typ = value_type typ; span }
    | Opal_ast.Typed_binary (left, operator, right, typ, span) ->
        let operator =
          match operator with
          | Opal_ast.Add -> Opal_ir.Add
          | Subtract -> Subtract
          | Multiply -> Multiply
          | Divide -> Divide
          | Remainder -> Remainder
          | Shift_left -> Shift_left
          | Shift_right -> Shift_right
          | Bitwise_and -> Bitwise_and
          | Bitwise_xor -> Bitwise_xor
          | Bitwise_or -> Bitwise_or
          | Equal -> Equal
          | Not_equal -> Not_equal
          | Less_than -> Less_than
          | Less_equal -> Less_equal
          | Greater_than -> Greater_than
          | Greater_equal -> Greater_equal
          | Logical_and -> Logical_and
          | Logical_or -> Logical_or
        in
        Opal_ir.Binary
          { left = expression left; operator; right = expression right; typ = value_type typ; span }
    | Opal_ast.Typed_parameter (name, typ, span) ->
        Opal_ir.Parameter { name; typ = value_type typ; span }
    | Opal_ast.Typed_local (id, name, typ, span) ->
        Opal_ir.Local_variable { id; name; typ = value_type typ; span }
    | Opal_ast.Typed_call ("opal.str.const_concat", [ a; b ], _, span) -> (
        (* Static concatenation: both sides are literals by now, so the text is joined here. *)
        match
          (expression a.Opal_ast.typed_argument_value, expression b.Opal_ast.typed_argument_value)
        with
        | Opal_ir.String_constant x, Opal_ir.String_constant y ->
            Opal_ir.String_constant { text = x.text ^ y.text; span }
        | _ -> invalid_arg "const_str_concat reached lowering with a non-constant operand")
    | Opal_ast.Typed_call (callee, arguments, typ, span)
      when String.length callee > 9 && String.sub callee 0 9 = "opal.str." ->
        let op =
          match callee with
          | "opal.str.bytes" -> Opal_ir.Str_bytes
          | "opal.str.concat" -> Opal_ir.Str_concat
          | "opal.str.char_at" -> Opal_ir.Str_char_at
          | "opal.str.boundary" -> Opal_ir.Str_boundary
          | other -> invalid_arg ("unknown string operation " ^ other)
        in
        Opal_ir.String_op
          {
            op;
            arguments =
              List.map
                (fun argument ->
                  {
                    Opal_ir.mutable_argument = argument.Opal_ast.typed_argument_mutable;
                    value = expression argument.typed_argument_value;
                  })
                arguments;
            typ = value_type typ;
            span;
          }
    | Opal_ast.Typed_call (callee, arguments, typ, span)
      when String.length callee > 8 && String.sub callee 0 8 = "opal.hw." ->
        let op =
          match callee with
          | "opal.hw.mmio_map" -> Opal_ir.Mmio_map
          | "opal.hw.mmio_read" -> Opal_ir.Mmio_read
          | "opal.hw.mmio_write" -> Opal_ir.Mmio_write
          | "opal.hw.fence" -> Opal_ir.Memory_fence
          | "opal.hw.port_in" -> Opal_ir.Port_in
          | "opal.hw.port_out" -> Opal_ir.Port_out
          | "opal.hw.null" -> Opal_ir.Null_pointer
          | "opal.hw.slice_pointer" -> Opal_ir.Slice_pointer
          | other -> invalid_arg ("unknown hardware operation " ^ other)
        in
        Opal_ir.Hardware_op
          {
            op;
            arguments =
              List.map
                (fun argument ->
                  {
                    Opal_ir.mutable_argument = argument.Opal_ast.typed_argument_mutable;
                    value = expression argument.typed_argument_value;
                  })
                arguments;
            typ = value_type typ;
            span;
          }
    | Opal_ast.Typed_call (callee, arguments, typ, span)
      when String.length callee > 12 && String.sub callee 0 12 = "opal.region." ->
        let op =
          match callee with
          | "opal.region.new" -> Opal_ir.Region_new
          | "opal.region.with_capacity" -> Opal_ir.Region_with_capacity
          | "opal.region.from_buffer" -> Opal_ir.Region_from_buffer
          | "opal.region.reset" -> Opal_ir.Region_reset
          | "opal.region.free" -> Opal_ir.Region_free
          | "opal.region.alloc" -> Opal_ir.Region_alloc
          | "opal.region.alloc_slice" -> Opal_ir.Region_alloc_slice
          | other -> invalid_arg ("unknown region operation " ^ other)
        in
        Opal_ir.Region_op
          {
            op;
            arguments =
              List.map
                (fun argument ->
                  {
                    Opal_ir.mutable_argument = argument.Opal_ast.typed_argument_mutable;
                    value = expression argument.typed_argument_value;
                  })
                arguments;
            typ = value_type typ;
            span;
          }
    | Opal_ast.Typed_call (callee, arguments, typ, span) ->
        Opal_ir.Call
          {
            callee;
            arguments =
              List.map
                (fun argument ->
                  {
                    Opal_ir.mutable_argument = argument.Opal_ast.typed_argument_mutable;
                    value = expression argument.typed_argument_value;
                  })
                arguments;
            typ = value_type typ;
            span;
          }
    | Opal_ast.Typed_debug_print (format, arguments, span) ->
        Opal_ir.Debug_print { format; arguments = List.map expression arguments; span }
    | Opal_ast.Typed_debug_read_i32 span -> Opal_ir.Debug_read_i32 span
    | Opal_ast.Typed_convert (policy, operand, target, span) ->
        let policy =
          match policy with
          | Opal_ast.Safe_conversion -> Opal_ir.Safe_conversion
          | Wrap_conversion -> Wrap_conversion
          | Saturate_conversion -> Saturate_conversion
          | Bits_conversion -> Bits_conversion
          | Try_conversion ->
              invalid_arg
                "'try to' reaches lowering: semantic analysis must reject it (T0020) until Opal \
                 has result types"
        in
        Opal_ir.Convert
          { policy; operand = expression operand; target_type = value_type target; span }
    | Opal_ast.Typed_zero (typ, span) -> Opal_ir.Zero_value { typ = value_type typ; span }
    | Opal_ast.Typed_float_constant (typ, name, span) ->
        Opal_ir.Float_constant { spelling = name; typ = value_type typ; span }
    | Opal_ast.Typed_if_expression conditional -> Opal_ir.Conditional (conditional_node conditional)
    | Opal_ast.Typed_loop_expression loop -> Opal_ir.Loop_expression (loop_node loop)
    | Opal_ast.Typed_tuple (elements, typ, span) ->
        Opal_ir.Tuple_construct
          { elements = List.map expression elements; evaluation = []; typ = value_type typ; span }
    | Opal_ast.Typed_struct (elements, evaluation, typ, span) ->
        Opal_ir.Tuple_construct
          { elements = List.map expression elements; evaluation; typ = value_type typ; span }
    | Opal_ast.Typed_tuple_element (tuple, index, typ, span) ->
        Opal_ir.Tuple_element { tuple = expression tuple; index; typ = value_type typ; span }
    | Opal_ast.Typed_array (elements, typ, span) ->
        Opal_ir.Array_construct
          { elements = List.map expression elements; typ = value_type typ; span }
    | Opal_ast.Typed_array_repeat (element, count, typ, span) ->
        Opal_ir.Array_repeat { element = expression element; count; typ = value_type typ; span }
    | Opal_ast.Typed_index (array, index, typ, span) ->
        Opal_ir.Array_index
          { array = expression array; index = expression index; typ = value_type typ; span }
    | Opal_ast.Typed_slice view ->
        Opal_ir.Slice_make
          {
            base = expression view.slice_base;
            lower = Option.map expression view.slice_lower;
            upper = Option.map expression view.slice_upper;
            inclusive = view.slice_inclusive;
            typ = value_type view.slice_type;
            span = view.slice_span;
          }
    | Opal_ast.Typed_view v ->
        Opal_ir.View_make
          { place = expression v.view_operand; typ = value_type v.view_type; span = v.view_span }
    | Opal_ast.Typed_move (inner, _) -> expression inner
    | Opal_ast.Typed_deref (view, typ, span) ->
        Opal_ir.Deref { view = expression view; typ = value_type typ; span }
    | Opal_ast.Typed_string (text, span) -> Opal_ir.String_constant { text; span }
    | Opal_ast.Typed_slice_length (slice, span) ->
        Opal_ir.Slice_length { slice = expression slice; span }
    | Opal_ast.Typed_array_length (array, length, span) ->
        Opal_ir.Array_length { array = expression array; length; span }
  and conditional_node conditional =
    {
      Opal_ir.branches =
        List.map
          (fun branch ->
            {
              Opal_ir.condition = Option.map expression branch.Opal_ast.typed_branch_condition;
              body = List.map statement branch.typed_branch_body;
              result = Option.map expression branch.typed_branch_result;
              span = branch.typed_branch_span;
            })
          conditional.typed_conditional_branches;
      typ = value_type conditional.typed_conditional_type;
      is_expression = conditional.typed_conditional_is_expression;
      conditional_span = conditional.typed_conditional_span;
    }
  and loop_node loop =
    let kind =
      match loop.Opal_ast.typed_loop_kind with
      | Opal_ast.Typed_infinite_loop -> Opal_ir.Infinite_loop
      | Opal_ast.Typed_while_loop condition -> Opal_ir.While_loop (expression condition)
      | Opal_ast.Typed_for_loop range ->
          Opal_ir.For_loop
            {
              item_id = range.typed_item_id;
              item_name = range.typed_item_name;
              item_type = value_type range.typed_item_type;
              start_value = expression range.typed_start_value;
              inclusive = range.typed_inclusive;
              end_value = expression range.typed_end_value;
              step_value = expression range.typed_step_value;
            }
    in
    {
      Opal_ir.loop_id = loop.typed_loop_id;
      label = Option.map fst loop.typed_loop_label;
      kind;
      loop_body = List.map statement loop.typed_loop_body;
      loop_is_expression = loop.typed_loop_is_expression;
      result_type = value_type loop.typed_loop_result_type;
      loop_span = loop.typed_loop_span;
    }
  and statement = function
    | Opal_ast.Typed_return (value, span) -> Opal_ir.Return (Option.map expression value, span)
    | Opal_ast.Typed_expression (value, span) -> Opal_ir.Expression (expression value, span)
    | Opal_ast.Typed_block (body, span) -> Opal_ir.Block (List.map statement body, span)
    | Opal_ast.Typed_define d ->
        Opal_ir.Define_local
          {
            id = d.local_id;
            name = d.local_name;
            kind = d.local_kind;
            typ = value_type d.local_type;
            initial_value = Option.map expression d.local_initializer;
            span = d.local_span;
          }
    | Opal_ast.Typed_assign a ->
        let operator =
          match a.target_operator with
          | Opal_ast.Set -> Opal_ir.Set
          | Add_assign -> Add_assign
          | Subtract_assign -> Subtract_assign
          | Multiply_assign -> Multiply_assign
          | Divide_assign -> Divide_assign
          | Remainder_assign -> Remainder_assign
          | Bitwise_and_assign -> Bitwise_and_assign
          | Bitwise_or_assign -> Bitwise_or_assign
          | Bitwise_xor_assign -> Bitwise_xor_assign
          | Shift_left_assign -> Shift_left_assign
          | Shift_right_assign -> Shift_right_assign
        in
        Opal_ir.Assign_local
          {
            id = a.target_id;
            path =
              List.map
                (function
                  | Opal_ast.Typed_field index -> Opal_ir.Path_field index
                  | Opal_ast.Typed_element index -> Opal_ir.Path_index (expression index)
                  | Opal_ast.Typed_deref_step -> Opal_ir.Path_deref)
                a.target_path;
            name = a.target_name;
            operator;
            value = expression a.target_value;
            typ = value_type a.target_type;
            span = a.target_span;
          }
    | Opal_ast.Typed_if_statement conditional -> Opal_ir.If (conditional_node conditional)
    | Opal_ast.Typed_loop_statement loop -> Opal_ir.Loop (loop_node loop)
    | Opal_ast.Typed_break transfer ->
        Opal_ir.Break
          {
            target_id = transfer.typed_break_target;
            value = Option.map expression transfer.typed_break_value;
            span = transfer.typed_break_span;
          }
    | Opal_ast.Typed_defer _ -> invalid_arg "a 'defer' block reached lowering: it must be expanded"
    | Opal_ast.Typed_continue transfer ->
        Opal_ir.Continue
          { target_id = transfer.typed_continue_target; span = transfer.typed_continue_span }
  in
  List.map
    (fun (fn : Opal_ast.typed_function_decl) ->
      {
        Opal_ir.name = fn.typed_name;
        permission = permission fn.typed_permission;
        parameters =
          List.map
            (fun (p : Opal_ast.typed_parameter) ->
              {
                Opal_ir.name = p.typed_name;
                typ = value_type p.typed_type;
                mutable_parameter = p.typed_mutable;
                owned_parameter = p.typed_move;
                local_id = p.typed_local_id;
                span = p.typed_span;
              })
            fn.typed_parameters;
        result = value_type fn.typed_return_type;
        is_external = fn.typed_extern;
        body = List.map statement fn.typed_body;
        span = fn.typed_span;
      })
    program.typed_functions
