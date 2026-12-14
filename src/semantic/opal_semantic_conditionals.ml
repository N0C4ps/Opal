(* Checking of if statements and if expressions. *)
open Opal_ast
open Opal_semantic_context

let install (ctx : Opal_semantic_context.t) =
  let {
    report;
    warn;
    fresh;
    constrain;
    resolve_signature;
    expression_types;
    reachable_conditional_branches;
    checking_unreachable_branch;
    constant_references;
    current_flow_events;
    check_conditional_body;
    with_constant;
    expression_hook;
    _;
  } =
    ctx
  in
  let expression caller environment expr = !expression_hook caller environment expr in
  let fold_integer_constant = Opal_semantic_constants.fold_integer_constant in
  let compile_time_argument = Opal_semantic_constants.compile_time_argument ctx in
  let expression_span = Opal_semantic_syntax.expression_span in
  let conditional_type caller environment is_expression conditional =
    let branches = conditional.conditional_branches in
    if
      is_expression
      && match List.rev branches with { branch_condition = None; _ } :: _ -> false | _ -> true
    then
      report ~code:"S0050" ~span:conditional.conditional_span
        "an if expression requires a final else branch";
    let result = ref None in
    let result_source = ref None in
    let rec literal_category = function
      | Integer _ -> Some `Integer
      | Float _ -> Some `Float
      | Grouped (inner, _) -> literal_category inner
      | Unary_negate (inner, _) -> literal_category inner
      | _ -> None
    in
    let type_category term =
      match Opal_types.resolve term with
      | Some (Signed _ | Unsigned _ | Isize | Usize) -> Some `Integer
      | Some (F32 | F64) -> Some `Float
      | Some Bool -> Some `Bool
      | Some Char -> Some `Char
      | Some Void -> Some `Void
      | None -> None
    in
    let rec floating_constant expression =
      let typ =
        match Expression_table.find_opt expression_types expression with
        | Some term -> (
            match Opal_types.resolve term with Some ((F32 | F64) as typ) -> typ | _ -> F64)
        | None -> F64
      in
      let parse spelling =
        try
          Some
            (if typ = F32 then Int32.float_of_bits (Opal_float.f32_bits spelling)
             else Int64.float_of_bits (Opal_float.f64_bits spelling))
        with _ -> None
      in
      match expression with
      | Float literal -> parse literal.spelling
      | Float_constant (_, name, _) ->
          Some
            (if name = "NAN" then nan else if name = "NEG_INFINITY" then neg_infinity else infinity)
      | Grouped (inner, _) -> floating_constant inner
      | Unary_negate (inner, _) -> Option.map ( ~-. ) (floating_constant inner)
      | Name _ as name ->
          Option.bind (Expression_table.find_opt constant_references name) floating_constant
      | Binary node when List.mem node.operator [ Add; Subtract; Multiply; Divide ] -> (
          match (floating_constant node.left, floating_constant node.right) with
          | Some left, Some right -> (
              try
                let op =
                  match node.operator with
                  | Add -> "+"
                  | Subtract -> "-"
                  | Multiply -> "*"
                  | Divide -> "/"
                  | _ -> assert false
                in
                Some
                  (if typ = F32 then
                     Int32.float_of_bits
                       (Opal_float.f32_binary op (Int32.bits_of_float left)
                          (Int32.bits_of_float right))
                   else
                     Int64.float_of_bits
                       (Opal_float.f64_binary op (Int64.bits_of_float left)
                          (Int64.bits_of_float right)))
              with _ -> None)
          | _ -> None)
      | _ -> None
    in
    let rec bool_constant expression =
      match expression with
      | Boolean (value, _) -> Some value
      | Grouped (inner, _) -> bool_constant inner
      | Unary (Logical_not, inner, _) -> Option.map not (bool_constant inner)
      | Name _ as name ->
          Option.bind (Expression_table.find_opt constant_references name) bool_constant
      | Binary node -> (
          match node.operator with
          | Logical_and -> (
              match bool_constant node.left with
              | Some false -> Some false
              | Some true -> bool_constant node.right
              | None -> None)
          | Logical_or -> (
              match bool_constant node.left with
              | Some true -> Some true
              | Some false -> bool_constant node.right
              | None -> None)
          | Equal | Not_equal | Less_than | Less_equal | Greater_than | Greater_equal -> (
              let integer expr =
                match fold_integer_constant expr with
                | Integer literal -> Some (literal.negative, Opal_integer.literal_value literal)
                | _ -> None
              in
              match (integer node.left, integer node.right) with
              | Some (ln, lv), Some (rn, rv) ->
                  let cmp =
                    if ln <> rn then if ln then -1 else 1
                    else
                      let c = Opal_integer.compare lv rv in
                      if ln then -c else c
                  in
                  Some
                    (match node.operator with
                    | Equal -> cmp = 0
                    | Not_equal -> cmp <> 0
                    | Less_than -> cmp < 0
                    | Less_equal -> cmp <= 0
                    | Greater_than -> cmp > 0
                    | Greater_equal -> cmp >= 0
                    | _ -> false)
              | _ -> (
                  match (floating_constant node.left, floating_constant node.right) with
                  | Some left, Some right ->
                      let unordered =
                        classify_float left = FP_nan || classify_float right = FP_nan
                      in
                      Some
                        (if unordered then node.operator = Not_equal
                         else
                           match node.operator with
                           | Equal -> left = right
                           | Not_equal -> left <> right
                           | Less_than -> left < right
                           | Less_equal -> left <= right
                           | Greater_than -> left > right
                           | Greater_equal -> left >= right
                           | _ -> false)
                  | _ -> None))
          | _ -> None)
      | Call _ as call ->
          Option.bind (Expression_table.find_opt constant_references call) bool_constant
      | _ -> None
    in
    let rec condition_key expression =
      match expression with
      | Integer x -> Some ((if x.negative then "-" else "") ^ x.digits)
      | Float x -> Some x.spelling
      | Boolean (x, _) -> Some (string_of_bool x)
      | Character (x, _) -> Some ("char:" ^ string_of_int x)
      | Name (x, _) -> Some ("name:" ^ x)
      | Grouped (inner, _) -> condition_key inner
      | Unary_negate (inner, _) ->
          Option.bind (condition_key inner) (fun x -> Some ("(-" ^ x ^ ")"))
      | Unary (Logical_not, inner, _) ->
          Option.bind (condition_key inner) (fun x -> Some ("(not" ^ x ^ ")"))
      | Unary (Bitwise_not, inner, _) ->
          Option.bind (condition_key inner) (fun x -> Some ("(~" ^ x ^ ")"))
      | Binary node ->
          Option.bind (condition_key node.left) (fun left ->
              Option.bind (condition_key node.right) (fun right ->
                  Some
                    ("("
                    ^ (match node.operator with
                      | Add -> "+"
                      | Subtract -> "-"
                      | Multiply -> "*"
                      | Divide -> "/"
                      | Remainder -> "%"
                      | Shift_left -> "<<"
                      | Shift_right -> ">>"
                      | Bitwise_and -> "&"
                      | Bitwise_xor -> "^"
                      | Bitwise_or -> "|"
                      | Equal -> "=="
                      | Not_equal -> "!="
                      | Less_than -> "<"
                      | Less_equal -> "<="
                      | Greater_than -> ">"
                      | Greater_equal -> ">="
                      | Logical_and -> "and"
                      | Logical_or -> "or")
                    ^ left ^ ":" ^ right ^ ")")))
      | Call (name, args, _) -> (
          match resolve_signature caller name with
          | Some fn when fn.declaration.permission = Pure ->
              let keys = List.map condition_key args in
              if List.for_all Option.is_some keys then
                Some ("call:" ^ name ^ String.concat "," (List.map Option.get keys))
              else None
          | _ -> None)
      | _ -> None
    in
    let seen_conditions = ref [] and earlier_true = ref false and live_branches = ref [] in
    let prior_conditions = ref [] in
    let integer_value expr =
      match fold_integer_constant expr with
      | Integer literal -> Some (literal.negative, Opal_integer.literal_value literal)
      | _ -> None
    in
    let comparison_bound = function
      | Binary node
        when List.mem node.operator [ Less_than; Less_equal; Greater_than; Greater_equal ] -> (
          match (node.left, integer_value node.right) with
          | Name (name, _), Some value -> Some (name, node.operator, value)
          | _ -> None)
      | _ -> None
    in
    let impossible_after_false condition =
      match comparison_bound condition with
      | None -> false
      | Some (name, op, (negative, value)) ->
          List.exists
            (fun previous ->
              match comparison_bound previous with
              | Some (other, prior, (prior_negative, prior_value))
                when other = name && negative = prior_negative -> (
                  let cmp = Opal_integer.compare prior_value value in
                  match (prior, op) with
                  | Greater_than, Greater_than
                  | Greater_equal, Greater_equal
                  | Greater_equal, Greater_than ->
                      cmp <= 0
                  | Greater_than, Greater_equal -> cmp < 0
                  | Less_than, Less_than | Less_equal, Less_equal | Less_equal, Less_than ->
                      cmp >= 0
                  | Less_than, Less_equal -> cmp > 0
                  | _ -> false)
              | _ -> false)
            !prior_conditions
    in
    let outer_events = !current_flow_events in
    let branch_events =
      List.map
        (fun branch ->
          if is_expression then current_flow_events := [];
          let branch_is_reachable = ref false in
          (match branch.branch_condition with
          | Some condition ->
              let previous_unreachable = !checking_unreachable_branch in
              checking_unreachable_branch := previous_unreachable || !earlier_true;
              let typ =
                Fun.protect
                  ~finally:(fun () -> checking_unreachable_branch := previous_unreachable)
                  (fun () -> expression caller environment condition)
              in
              let rec abstract_numeric_literal = function
                | Integer _ | Float _ -> true
                | Grouped (inner, _) -> abstract_numeric_literal inner
                | Unary_negate (inner, _) -> abstract_numeric_literal inner
                | _ -> false
              in
              if abstract_numeric_literal condition then
                report ~code:"T0010" ~span:(expression_span condition)
                  "if condition must have type bool; numeric literals do not convert to bool"
              else
                constrain ~code:"T0010" (expression_span condition) "if condition" typ
                  (Opal_types.Primitive Bool);
              (match condition with
              | Call _
                when (not !checking_unreachable_branch)
                     && compile_time_argument environment condition ->
                  ignore (with_constant (fun () -> expression caller environment condition))
              | _ -> ());
              (match condition with
              | Boolean _ ->
                  warn ~code:"W0004" ~span:(expression_span condition)
                    "constant boolean condition; use a named const when this is intentional"
              | _ -> ());
              let key = condition_key condition in
              let duplicate =
                Option.fold ~none:false ~some:(fun key -> List.mem key !seen_conditions) key
              in
              if duplicate || impossible_after_false condition then
                warn ~code:"W0005" ~span:(expression_span condition)
                  "this else-if condition repeats an earlier condition in the same chain";
              Option.iter (fun key -> seen_conditions := key :: !seen_conditions) key;
              prior_conditions := condition :: !prior_conditions;
              let known = bool_constant condition in
              branch_is_reachable := (not !earlier_true) && known <> Some false;
              (match known with
              | Some false ->
                  warn ~code:"W0003" ~span:branch.branch_span
                    "unreachable conditional branch because its condition is always false"
              | Some true when !earlier_true ->
                  warn ~code:"W0003" ~span:branch.branch_span
                    "unreachable conditional branch after an earlier condition that is always true"
              | _ -> ());
              if known = Some true then earlier_true := true
          | None ->
              branch_is_reachable := not !earlier_true;
              if !earlier_true then
                warn ~code:"W0003" ~span:branch.branch_span
                  "unreachable else branch after an earlier condition that is always true");
          if !branch_is_reachable then begin
            let branch =
              match branch.branch_condition with
              | Some condition when bool_constant condition = Some true ->
                  { branch with branch_condition = None }
              | _ -> branch
            in
            live_branches := branch :: !live_branches
          end;
          let prior_unreachable = !checking_unreachable_branch in
          checking_unreachable_branch := not !branch_is_reachable;
          Fun.protect
            ~finally:(fun () -> checking_unreachable_branch := prior_unreachable)
            (fun () ->
              if is_expression then
                ignore
                  (!check_conditional_body caller (Hashtbl.copy environment) branch.branch_body);
              if is_expression then
                match branch.branch_result with
                | Some value -> (
                    let typ = expression caller environment value in
                    match !result with
                    | None ->
                        result := Some typ;
                        result_source := Some value
                    | Some expected ->
                        let incompatible =
                          match
                            ( literal_category (Option.value ~default:value !result_source),
                              type_category typ )
                          with
                          | Some literal, Some actual when literal <> actual -> true
                          | _ -> (
                              match (literal_category value, type_category expected) with
                              | Some literal, Some actual when literal <> actual -> true
                              | _ -> false)
                        in
                        if incompatible then
                          report ~code:"S0051" ~span:(expression_span value)
                            "if branch result has an incompatible type"
                        else
                          constrain ~code:"S0051" (expression_span value) "if branch result" typ
                            expected)
                | None -> (
                    match List.rev branch.branch_body with
                    | Return _ :: _ -> ()
                    | _ ->
                        report ~code:"S0052" ~span:branch.branch_span
                          "each continuing branch of an if expression must end with 'give' or \
                           return")
              else
                Option.iter
                  (fun _ ->
                    report ~code:"S0053" ~span:branch.branch_span
                      "'give' is only valid in an if expression")
                  branch.branch_result);
          (branch, if !branch_is_reachable then List.rev !current_flow_events else []))
        branches
    in
    Conditional_table.replace reachable_conditional_branches conditional (List.rev !live_branches);
    if is_expression then begin
      let branch_events =
        List.filter_map
          (fun (branch, events) ->
            if List.exists (fun live -> live.branch_span = branch.branch_span) !live_branches then
              Some events
            else None)
          branch_events
      in
      let has_reachable_else =
        match !live_branches with { branch_condition = None; _ } :: _ -> true | _ -> false
      in
      current_flow_events :=
        Flow_branches (if has_reachable_else then branch_events else branch_events @ [ [] ])
        :: outer_events
    end;
    (match branches with
    | first_branch :: _ when List.length branches = 2 -> (
        let last = List.nth branches 1 in
        let rec expr_key = function
          | Integer x -> (if x.negative then "-" else "") ^ x.digits
          | Float x -> x.spelling
          | Boolean (x, _) -> string_of_bool x
          | Character (x, _) -> "char" ^ string_of_int x
          | Float_constant (t, n, _) -> "float-constant:" ^ Opal_integer.type_to_string t ^ ":" ^ n
          | Format_string (s, _) -> "format:" ^ s
          | Name (n, _) -> "name:" ^ n
          | Mut_argument (e, _) -> "mut(" ^ expr_key e ^ ")"
          | Grouped (e, _) -> "group(" ^ expr_key e ^ ")"
          | Unary_negate (e, _) -> "neg(" ^ expr_key e ^ ")"
          | Unary (op, e, _) ->
              "unary:"
              ^ (match op with Bitwise_not -> "~" | Logical_not -> "not")
              ^ "(" ^ expr_key e ^ ")"
          | Binary n ->
              "binary:"
              ^ (match n.operator with
                | Add -> "+"
                | Subtract -> "-"
                | Multiply -> "*"
                | Divide -> "/"
                | Remainder -> "%"
                | Shift_left -> "<<"
                | Shift_right -> ">>"
                | Bitwise_and -> "&"
                | Bitwise_xor -> "^"
                | Bitwise_or -> "|"
                | Equal -> "=="
                | Not_equal -> "!="
                | Less_than -> "<"
                | Less_equal -> "<="
                | Greater_than -> ">"
                | Greater_equal -> ">="
                | Logical_and -> "and"
                | Logical_or -> "or")
              ^ "(" ^ expr_key n.left ^ "," ^ expr_key n.right ^ ")"
          | Call (n, args, _) ->
              "call:" ^ n ^ "(" ^ String.concat "," (List.map expr_key args) ^ ")"
          | If_expression c ->
              "if(" ^ String.concat ";" (List.map branch_key c.conditional_branches) ^ ")"
          | Loop_expression _ -> "loop-expression"
          | Convert (policy, e, t, _) ->
              "convert:"
              ^ (match policy with
                | Safe_conversion -> "to"
                | Wrap_conversion -> "wrap"
                | Saturate_conversion -> "saturate"
                | Bits_conversion -> "bits"
                | Try_conversion -> "try")
              ^ ":" ^ expr_key e ^ ":" ^ Opal_integer.type_to_string t
        and branch_key b =
          (match b.branch_condition with None -> "else" | Some e -> expr_key e)
          ^ "{" ^ body_key b.branch_body ^ "}"
          ^ Option.fold ~none:"" ~some:(fun e -> "give:" ^ expr_key e) b.branch_result
        and stmt_key = function
          | Return (None, _) -> "return"
          | Return (Some e, _) -> "return:" ^ expr_key e
          | Expression (e, _) -> "expr:" ^ expr_key e
          | Block (body, _) -> "block{" ^ body_key body ^ "}"
          | Define d ->
              "define:"
              ^ (match d.binding_kind with
                | Constant -> "const"
                | Immutable -> "val"
                | Mutable -> "var")
              ^ ":" ^ d.binding_name ^ ":"
              ^ Option.fold ~none:"" ~some:Opal_integer.type_to_string d.binding_type
              ^ ":"
              ^ Option.fold ~none:"" ~some:expr_key d.binding_initializer
          | Assign a ->
              "assign:" ^ a.assignment_name ^ ":"
              ^ (match a.assignment_operator with
                | Set -> "="
                | Add_assign -> "+="
                | Subtract_assign -> "-="
                | Multiply_assign -> "*="
                | Divide_assign -> "/="
                | Remainder_assign -> "%="
                | Bitwise_and_assign -> "&="
                | Bitwise_or_assign -> "|="
                | Bitwise_xor_assign -> "^="
                | Shift_left_assign -> "<<="
                | Shift_right_assign -> ">>=")
              ^ ":" ^ expr_key a.assignment_value
          | If_statement c ->
              "ifstmt(" ^ String.concat ";" (List.map branch_key c.conditional_branches) ^ ")"
          | Nested_function f -> "nested-fn:" ^ f.name
          | Loop_statement _ -> "loopstmt"
          | Break _ -> "break"
          | Continue _ -> "continue"
        and body_key body = String.concat ";" (List.map stmt_key body) in
        (match last.branch_condition with
        | None
          when body_key first_branch.branch_body = body_key last.branch_body
               && Option.map expr_key first_branch.branch_result
                  = Option.map expr_key last.branch_result ->
            warn ~code:"W0006" ~span:conditional.conditional_span
              "the if and else branches have structurally identical bodies"
        | _ -> ());
        match (first_branch, last) with
        | ( {
              branch_condition = Some _;
              branch_body = [ Return (Some (Boolean (true_value, _)), _) ];
              _;
            },
            {
              branch_condition = None;
              branch_body = [ Return (Some (Boolean (false_value, _)), _) ];
              _;
            } )
          when true_value && not false_value ->
            warn ~code:"W0007" ~span:conditional.conditional_span
              "boolean return branches are redundant; return the condition directly"
        | ( {
              branch_condition = Some _;
              branch_body = [ Return (Some (Boolean (true_value, _)), _) ];
              _;
            },
            {
              branch_condition = None;
              branch_body = [ Return (Some (Boolean (false_value, _)), _) ];
              _;
            } )
          when (not true_value) && false_value ->
            warn ~code:"W0007" ~span:conditional.conditional_span
              "boolean return branches are redundant; return 'not' applied to the condition"
        | _ -> ())
    | _ -> ());
    match !result with
    | Some typ -> typ
    | None when is_expression -> Opal_types.Variable (fresh ())
    | None -> Opal_types.Primitive Void
  in
  ctx.conditional_type_hook := conditional_type
