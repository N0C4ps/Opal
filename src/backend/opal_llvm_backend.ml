(* LLVM backend: translates the Opal IR to textual LLVM IR. Instruction text is
   produced by [Opal_llvm_text]; arithmetic, conversions and debug intrinsics live
   in their own modules. This module owns control flow and the module layout. *)
open Opal_llvm_text
module State = Opal_llvm_state

let value_of (result : operand option) = Option.get result

let rec expression (st : State.t) (e : Opal_ir.expression) : operand option =
  let target = st.target in
  match e with
  | Opal_ir.Integer_constant { negative; digits; typ; _ } ->
      Some (operand (llvm_type target typ) ((if negative then "-" else "") ^ digits))
  | Opal_ir.Float_constant { spelling; typ; _ } ->
      Some (operand (llvm_type target typ) (float_constant typ spelling))
  | Opal_ir.Boolean_constant { value; _ } -> Some (operand "i1" (if value then "true" else "false"))
  | Opal_ir.Character_constant { scalar; _ } -> Some (operand "i32" (string_of_int scalar))
  | Opal_ir.Unary_negate { operand = inner; typ; _ } ->
      let value = value_of (expression st inner) in
      Some (Opal_llvm_arith.negate st typ value)
  | Opal_ir.Unary { operator; operand = inner; typ; _ } ->
      let value = value_of (expression st inner) in
      Some (Opal_llvm_arith.unary st operator typ value)
  | Opal_ir.Binary
      { left; operator = (Opal_ir.Logical_and | Opal_ir.Logical_or) as operator; right; _ } ->
      Some (short_circuit st operator left right)
  | Opal_ir.Binary
      { left; operator = (Opal_ir.Equal | Opal_ir.Not_equal) as operator; right; _ }
    when (match Opal_ir.expression_type left with Opal_ir.Tuple _ -> true | _ -> false) ->
      let lhs = value_of (expression st left) in
      let rhs = value_of (expression st right) in
      let equal = value_equality st (Opal_ir.expression_type left) lhs rhs in
      if operator = Opal_ir.Equal then Some equal
      else begin
        let dst = State.fresh st in
        instruction st.out "%s = xor i1 %s, true" dst equal.name;
        Some (operand "i1" dst)
      end
  | Opal_ir.Binary { left; operator; right; typ; _ } ->
      let lhs = value_of (expression st left) in
      let rhs = value_of (expression st right) in
      Some
        (Opal_llvm_arith.binary st ~operator ~typ ~left_type:(Opal_ir.expression_type left)
           ~right_type:(Opal_ir.expression_type right) lhs rhs)
  | Opal_ir.Parameter { name; typ; _ } ->
      if typ = Opal_ir.Void then None
      else Some (operand (llvm_type target typ) (argument_name name))
  | Opal_ir.Local_variable { typ; _ } when typ = Opal_ir.Void -> None
  | Opal_ir.Local_variable { id; typ; _ } ->
      let slot = State.slot_of st id in
      let dst = State.fresh st in
      load st.out ~dst (llvm_type target typ) slot;
      Some (operand (llvm_type target typ) dst)
  | Opal_ir.Tuple_construct { elements; typ; _ } -> (
      (* Elements are evaluated left to right; void elements take no field. *)
      let values = List.map (fun element -> expression st element) elements in
      let aggregate = ref (operand (llvm_type target typ) "undef") in
      List.iteri
        (fun index value ->
          match (value, field_index (tuple_elements typ) index) with
          | Some value, Some field ->
              let dst = State.fresh st in
              insert_value st.out ~dst !aggregate value field;
              aggregate := operand !aggregate.ty dst
          | _ -> ())
        values;
      Some !aggregate)
  | Opal_ir.Tuple_element { tuple; index; typ; _ } -> (
      let source = expression st tuple in
      match (source, field_index (tuple_elements (Opal_ir.expression_type tuple)) index) with
      | Some source, Some field ->
          let dst = State.fresh st in
          extract_value st.out ~dst source field;
          Some (operand (llvm_type target typ) dst)
      | _ -> None)
  | Opal_ir.Call { callee; arguments; typ; _ } -> call st ~callee ~arguments ~typ
  | Opal_ir.Debug_print { format; arguments; _ } ->
      Opal_llvm_debug.print st ~evaluate:(expression st) format arguments;
      None
  | Opal_ir.Debug_read_i32 _ -> Some (Opal_llvm_debug.read_i32 st)
  | Opal_ir.Convert { policy; operand = inner; target_type; _ } ->
      let value = value_of (expression st inner) in
      Some
        (Opal_llvm_convert.convert st policy ~source_type:(Opal_ir.expression_type inner)
           ~target_type value)
  | Opal_ir.Conditional c -> conditional st c
  | Opal_ir.Loop_expression l -> loop st l

(* Element-wise equality of two tuple values, left to right, stopping at the first difference. *)
and value_equality st typ (lhs : operand) (rhs : operand) : operand =
  match typ with
  | Opal_ir.Tuple elements ->
      let fields =
        List.mapi (fun index element -> (index, element)) elements
        |> List.filter (fun (_, element) -> element <> Opal_ir.Void)
      in
      if fields = [] then operand "i1" "true"
      else begin
        let differ = State.fresh_block st "opal.eq.diff." in
        let merge = State.fresh_block st "opal.eq.merge." in
        List.iteri
          (fun field (_, element) ->
            let left = State.fresh st in
            let right = State.fresh st in
            extract_value st.out ~dst:left lhs field;
            extract_value st.out ~dst:right rhs field;
            let left = operand (llvm_type st.target element) left in
            let right = operand (llvm_type st.target element) right in
            let same = value_equality st element left right in
            let next = State.fresh_block st "opal.eq.next." in
            conditional_branch st.out same.name next differ;
            label st.out next;
            st.current_block <- next)
          fields;
        let last = st.current_block in
        branch st.out merge;
        label st.out differ;
        branch st.out merge;
        label st.out merge;
        st.current_block <- merge;
        let dst = State.fresh st in
        phi st.out ~dst "i1" [ ("true", last); ("false", differ) ];
        operand "i1" dst
      end
  | _ ->
      Opal_llvm_arith.binary st ~operator:Opal_ir.Equal ~typ:Opal_ir.Bool ~left_type:typ
        ~right_type:typ lhs rhs

(* The address of a place: a local slot, or a field of a tuple stored in one. *)
and place_pointer st (e : Opal_ir.expression) : string option =
  let rec root = function
    | Opal_ir.Local_variable { id; _ } -> Some (id, [])
    | Opal_ir.Tuple_element { tuple; index; _ } ->
        Option.map (fun (id, path) -> (id, path @ [ index ])) (root tuple)
    | _ -> None
  in
  match root e with
  | None -> None
  | Some (id, path) -> element_address st id path

and element_address st id path =
  let slot = State.slot_of st id in
  if path = [] then Some slot
  else begin
    let root_type = Hashtbl.find st.local_types id in
    let rec fields typ = function
      | [] -> Some []
      | index :: rest -> (
          let elements = tuple_elements typ in
          match field_index elements index with
          | None -> None
          | Some field ->
              Option.map (fun more -> field :: more) (fields (List.nth elements index) rest))
    in
    match fields root_type path with
    | None -> None
    | Some indices ->
        let dst = State.fresh st in
        element_pointer st.out ~dst (llvm_type st.target root_type) slot indices;
        Some dst
  end

(* [and] / [or]: the right operand runs only when the left one does not decide the result. *)
and short_circuit st operator left right =
  let lhs = value_of (expression st left) in
  let lhs_block = st.current_block in
  let rhs_block = State.fresh_block st "opal.logic.rhs." in
  let merge_block = State.fresh_block st "opal.logic.merge." in
  let short_value = if operator = Opal_ir.Logical_and then "false" else "true" in
  let yes, no =
    if operator = Opal_ir.Logical_and then (rhs_block, merge_block) else (merge_block, rhs_block)
  in
  conditional_branch st.out lhs.name yes no;
  label st.out rhs_block;
  st.current_block <- rhs_block;
  let rhs = value_of (expression st right) in
  let rhs_end = st.current_block in
  branch st.out merge_block;
  label st.out merge_block;
  st.current_block <- merge_block;
  let dst = State.fresh st in
  phi st.out ~dst "i1" [ (short_value, lhs_block); (rhs.name, rhs_end) ];
  operand "i1" dst

(* Calls pass mutable arguments by address; void parameters carry no argument. *)
and call st ~callee ~arguments ~typ =
  let target_fn = List.find_opt (fun (fn : Opal_ir.function_) -> fn.name = callee) st.functions in
  let rec render_arguments index = function
    | [] -> []
    | (argument : Opal_ir.call_argument) :: rest -> (
        let value =
          if argument.mutable_argument then
            match argument.value with
            | place -> Option.map (fun pointer -> "ptr " ^ pointer) (place_pointer st place)
          else begin
            let rendered = expression st argument.value in
            let is_void =
              match target_fn with
              | Some fn when index < List.length fn.parameters ->
                  (List.nth fn.parameters index).typ = Opal_ir.Void
              | _ -> false
            in
            if is_void then None else Option.map render rendered
          end
        in
        let remaining = render_arguments (index + 1) rest in
        match value with Some value -> value :: remaining | None -> remaining)
  in
  let arguments = String.concat ", " (render_arguments 0 arguments) in
  if typ = Opal_ir.Void then begin
    instruction st.out "call void %s(%s)" (symbol callee) arguments;
    None
  end
  else begin
    let dst = State.fresh st in
    instruction st.out "%s = call %s %s(%s)" dst (llvm_type st.target typ) (symbol callee) arguments;
    Some (operand (llvm_type st.target typ) dst)
  end

(* if / else-if / else chains; as an expression the branch values meet in a phi. *)
and conditional st (c : Opal_ir.conditional) =
  let merge = State.fresh_block st "opal.if.merge." in
  let incoming = ref [] in
  let continuing_blocks = ref [] in
  let has_else =
    match List.rev c.branches with { Opal_ir.condition = None; _ } :: _ -> true | _ -> false
  in
  let rec emit_branches = function
    | [] -> if not has_else then branch st.out merge
    | (b : Opal_ir.conditional_branch) :: rest ->
        let body_label = State.fresh_block st "opal.if.body." in
        let next_label = if rest = [] then merge else State.fresh_block st "opal.if.next." in
        (match b.condition with
        | Some condition ->
            let rendered = value_of (expression st condition) in
            conditional_branch st.out rendered.name body_label next_label
        | None -> branch st.out body_label);
        label st.out body_label;
        st.current_block <- body_label;
        let outer_terminated = st.terminated in
        st.terminated <- false;
        statements st b.body;
        if not st.terminated then begin
          let value = Option.map (expression st) b.result in
          let predecessor = st.current_block in
          continuing_blocks := predecessor :: !continuing_blocks;
          branch st.out merge;
          (match value with
          | Some rendered -> incoming := ((value_of rendered).name, predecessor) :: !incoming
          | None -> ());
          st.terminated <- outer_terminated
        end;
        if rest <> [] then begin
          label st.out next_label;
          st.current_block <- next_label;
          st.terminated <- false
        end;
        emit_branches rest
  in
  emit_branches c.branches;
  label st.out merge;
  st.current_block <- merge;
  let reaches_merge = !continuing_blocks <> [] || not has_else in
  st.terminated <- not reaches_merge;
  if not reaches_merge then begin
    instruction st.out "unreachable";
    None
  end
  else if c.typ = Opal_ir.Void then None
  else begin
    let dst = State.fresh st in
    phi st.out ~dst (llvm_type st.target c.typ) (List.rev !incoming);
    Some (operand (llvm_type st.target c.typ) dst)
  end

(* loop, while and for. A for loop adds a header phi, a bounds test and a checked step. *)
and loop st (l : Opal_ir.loop) =
  let target = st.target in
  let out = st.out in
  let exit_label = State.fresh_block st "opal.loop.exit." in
  let header = State.fresh_block st "opal.loop.head." in
  let body = State.fresh_block st "opal.loop.body." in
  let update = State.fresh_block st "opal.loop.step." in
  let context =
    {
      State.continue_label = (match l.kind with Opal_ir.For_loop _ -> update | _ -> header);
      exit_label;
      incoming = [];
    }
  in
  Hashtbl.replace st.loops l.loop_id context;
  let range =
    match l.kind with
    | Opal_ir.For_loop range ->
        let start = value_of (expression st range.start_value) in
        let finish = value_of (expression st range.end_value) in
        let step = value_of (expression st range.step_value) in
        let typ = llvm_type target range.item_type in
        (match range.step_value with
        | Opal_ir.Integer_constant { digits; _ } when digits <> "0" -> ()
        | _ ->
            let zero = State.fresh st in
            compare_integers out ~dst:zero "eq"
              (llvm_type target (Opal_ir.expression_type range.step_value))
              step.name "0";
            State.trap_if_required st zero);
        Some
          ( start.name,
            finish.name,
            step.name,
            typ,
            range.item_type,
            range.inclusive,
            range.item_id,
            range.step_value )
    | _ -> None
  in
  let preheader = st.current_block in
  branch out header;
  label out header;
  st.current_block <- header;
  let current =
    match range with
    | None -> None
    | Some (start, finish, step, typ, item_type, inclusive, item_id, step_value) ->
        let phi_name = State.fresh st in
        let next_name = "%opal.loop.next." ^ string_of_int l.loop_id in
        phi out ~dst:phi_name typ [ (start, preheader); (next_name, update) ];
        let signed = match item_type with Opal_ir.Signed _ | Opal_ir.Isize -> true | _ -> false in
        let step_type = llvm_type target (Opal_ir.expression_type step_value) in
        let positive = State.fresh st in
        compare_integers out ~dst:positive "sgt" step_type step "0";
        let positive_cmp = State.fresh st in
        let negative_cmp = State.fresh st in
        let cond = State.fresh st in
        let ascending =
          if signed then if inclusive then "sle" else "slt" else if inclusive then "ule" else "ult"
        in
        let descending =
          if signed then if inclusive then "sge" else "sgt" else if inclusive then "uge" else "ugt"
        in
        compare_integers out ~dst:positive_cmp ascending typ phi_name finish;
        compare_integers out ~dst:negative_cmp descending typ phi_name finish;
        select out ~dst:cond positive "i1" positive_cmp negative_cmp;
        conditional_branch out cond body exit_label;
        Some (phi_name, step, typ, item_type, item_id, step_value)
  in
  (match l.kind with
  | Opal_ir.Infinite_loop -> branch out body
  | Opal_ir.While_loop condition ->
      let rendered = value_of (expression st condition) in
      conditional_branch out rendered.name body exit_label
  | Opal_ir.For_loop _ -> ());
  label out body;
  st.current_block <- body;
  st.terminated <- false;
  (match (current, l.kind) with
  | Some (value, _, typ, _, item_id, _), Opal_ir.For_loop _ when item_id >= 0 ->
      store out typ value (State.slot_of st item_id)
  | _ -> ());
  statements st l.loop_body;
  if not st.terminated then begin
    (match l.kind with
    | Opal_ir.Infinite_loop | Opal_ir.While_loop _ -> branch out header
    | Opal_ir.For_loop _ -> branch out update);
    st.terminated <- true
  end;
  (match (current, l.kind) with
  | Some (value, step, typ, item_type, _, step_value), Opal_ir.For_loop _ ->
      label out update;
      st.current_block <- update;
      let wide =
        match item_type with
        | Opal_ir.Signed n | Opal_ir.Unsigned n -> wide_integer_type n
        | Opal_ir.Isize | Opal_ir.Usize -> wide_integer_type (Opal_target.pointer_bits target)
        | _ -> typ
      in
      let signed = match item_type with Opal_ir.Signed _ | Opal_ir.Isize -> true | _ -> false in
      let extend = if signed then "sext" else "zext" in
      let a = State.fresh st in
      let b = State.fresh st in
      let sum = State.fresh st in
      let narrowed = State.fresh st in
      let restored = State.fresh st in
      let overflow = State.fresh st in
      let step_type = llvm_type target (Opal_ir.expression_type step_value) in
      instruction out "%s = %s %s %s to %s" a extend typ value wide;
      instruction out "%s = sext %s %s to %s" b step_type step wide;
      instruction out "%s = add %s %s, %s" sum wide a b;
      instruction out "%s = trunc %s %s to %s" narrowed wide sum typ;
      instruction out "%s = %s %s %s to %s" restored extend typ narrowed wide;
      compare_integers out ~dst:overflow "ne" wide restored sum;
      instruction out "%%opal.loop.next.%d = add %s 0, %s" l.loop_id typ narrowed;
      conditional_branch out overflow exit_label header;
      st.terminated <- true
  | _ -> ());
  label out exit_label;
  st.current_block <- exit_label;
  st.terminated <- false;
  Hashtbl.remove st.loops l.loop_id;
  if l.loop_is_expression then
    if context.incoming = [] then begin
      st.terminated <- true;
      instruction out "unreachable";
      None
    end
    else begin
      let dst = State.fresh st in
      phi out ~dst (llvm_type target l.result_type) (List.rev context.incoming);
      Some (operand (llvm_type target l.result_type) dst)
    end
  else None

and statements st items =
  match items with
  | _ when st.State.terminated -> ()
  | [] -> ()
  | Opal_ir.Return (value, _) :: rest ->
      (match value with
      | None -> instruction st.out "ret void"
      | Some value ->
          let rendered = expression st value in
          if not st.terminated then
            instruction st.out "ret %s" (match rendered with Some r -> render r | None -> ""));
      st.terminated <- true;
      statements st rest
  | Opal_ir.Expression (value, _) :: rest ->
      ignore (expression st value);
      statements st rest
  | Opal_ir.Block (body, _) :: rest ->
      statements st body;
      statements st rest
  | Opal_ir.Define_local { id; typ; initial_value; _ } :: rest ->
      Option.iter
        (fun value ->
          let rendered = expression st value in
          if typ <> Opal_ir.Void && not st.terminated then
            store st.out (llvm_type st.target typ) (value_of rendered).name (local_slot id))
        initial_value;
      statements st rest
  | Opal_ir.Assign_local { id; operator; value; typ; span; path; _ } :: rest ->
      let slot = element_address st id path in
      let computed =
        match operator with
        | Opal_ir.Set -> value
        | _ ->
            let current =
              List.fold_left
                (fun (tuple, elements) index ->
                  ( Opal_ir.Tuple_element
                      { tuple; index; typ = List.nth elements index; span },
                    match List.nth elements index with Opal_ir.Tuple inner -> inner | _ -> [] ))
                ( Opal_ir.Local_variable
                    { id; name = ""; typ = Hashtbl.find st.local_types id; span },
                  tuple_elements (Hashtbl.find st.local_types id) )
                path
              |> fst
            in
            let binary_operator =
              match operator with
              | Opal_ir.Add_assign -> Opal_ir.Add
              | Opal_ir.Subtract_assign -> Opal_ir.Subtract
              | Opal_ir.Multiply_assign -> Opal_ir.Multiply
              | Opal_ir.Divide_assign -> Opal_ir.Divide
              | Opal_ir.Remainder_assign -> Opal_ir.Remainder
              | Opal_ir.Bitwise_and_assign -> Opal_ir.Bitwise_and
              | Opal_ir.Bitwise_or_assign -> Opal_ir.Bitwise_or
              | Opal_ir.Bitwise_xor_assign -> Opal_ir.Bitwise_xor
              | Opal_ir.Shift_left_assign -> Opal_ir.Shift_left
              | Opal_ir.Shift_right_assign -> Opal_ir.Shift_right
              | Opal_ir.Set -> assert false
            in
            Opal_ir.Binary { left = current; operator = binary_operator; right = value; typ; span }
      in
      let rendered = expression st computed in
      (match slot with
      | Some slot when typ <> Opal_ir.Void ->
          store st.out (llvm_type st.target typ) (value_of rendered).name slot
      | _ -> ());
      statements st rest
  | Opal_ir.If c :: rest ->
      ignore (conditional st c);
      statements st rest
  | Opal_ir.Loop l :: rest ->
      ignore (loop st l);
      statements st rest
  | Opal_ir.Break transfer :: rest ->
      (match Hashtbl.find_opt st.loops transfer.target_id with
      | None ->
          instruction st.out "unreachable";
          st.terminated <- true
      | Some context ->
          (match transfer.value with
          | Some value ->
              let rendered = value_of (expression st value) in
              context.incoming <- (rendered.name, st.current_block) :: context.incoming
          | None -> ());
          branch st.out context.exit_label;
          st.terminated <- true);
      statements st rest
  | Opal_ir.Continue transfer :: rest ->
      (match Hashtbl.find_opt st.loops transfer.target_id with
      | None ->
          instruction st.out "unreachable";
          st.terminated <- true
      | Some context ->
          branch st.out context.continue_label;
          st.terminated <- true);
      statements st rest

(* Every local lives in a stack slot allocated in the entry block. *)
let allocate_locals (st : State.t) (fn : Opal_ir.function_) =
  let local_types = Hashtbl.create 32 in
  let note_loop (l : Opal_ir.loop) =
    match l.kind with
    | Opal_ir.For_loop range ->
        if range.item_id >= 0 then Hashtbl.replace local_types range.item_id range.item_type
    | _ -> ()
  in
  Opal_ir_walk.iter_function fn
    ~expression:(function Opal_ir.Loop_expression l -> note_loop l | _ -> ())
    ~statement:(function
      | Opal_ir.Define_local { id; typ; _ } ->
          if typ <> Opal_ir.Void then Hashtbl.replace local_types id typ
      | Opal_ir.Loop l -> note_loop l
      | _ -> ());
  Hashtbl.fold (fun id typ all -> (id, typ) :: all) local_types []
  |> List.sort (fun (a, _) (b, _) -> compare a b)
  |> List.iter (fun (id, typ) ->
      let slot = local_slot id in
      Hashtbl.replace st.local_slots id slot;
      Hashtbl.replace st.local_types id typ;
      instruction st.out "%s = alloca %s, align %d" slot (llvm_type st.target typ)
        (alignment st.target typ))

let emit_function (st : State.t) (fn : Opal_ir.function_) =
  State.start_function st;
  List.iter
    (fun (parameter : Opal_ir.parameter) ->
      if parameter.mutable_parameter then
        begin
          Hashtbl.replace st.local_slots parameter.local_id (argument_name parameter.name ^ ".addr");
          Hashtbl.replace st.local_types parameter.local_id parameter.typ
        end)
    fn.parameters;
  let parameters =
    fn.parameters
    |> List.filter (fun (p : Opal_ir.parameter) -> p.typ <> Opal_ir.Void)
    |> List.map (fun (p : Opal_ir.parameter) ->
        if p.mutable_parameter then "ptr " ^ argument_name p.name ^ ".addr"
        else llvm_type st.target p.typ ^ " " ^ argument_name p.name)
    |> String.concat ", "
  in
  Printf.bprintf st.out "define %s %s(%s) {\nentry:\n" (llvm_type st.target fn.result)
    (symbol fn.name) parameters;
  allocate_locals st fn;
  statements st fn.body;
  if not st.terminated then
    instruction st.out (if fn.result = Opal_ir.Void then "ret void" else "unreachable");
  Buffer.add_string st.out "}\n\n"

let uses_for_loop module_ =
  Opal_ir_walk.exists_in_module
    ~expression:(function
      | Opal_ir.Loop_expression { kind = Opal_ir.For_loop _; _ } -> true | _ -> false)
    ~statement:(function Opal_ir.Loop { kind = Opal_ir.For_loop _; _ } -> true | _ -> false)
    module_

let emit_for_target ?(runtime_checks = true) target (module_ : Opal_ir.module_) =
  match Opal_ir.verify ~pointer_bits:(Opal_target.pointer_bits target) module_ with
  | Error errors -> Error (String.concat "; " errors)
  | Ok () when target <> Opal_target.Hosted && Opal_llvm_debug.uses_any module_ ->
      Error "debug I/O intrinsics are available only for hosted targets"
  | Ok () ->
      let debug_formats = Opal_llvm_runtime.create_debug_formats () in
      Opal_llvm_debug.register_formats debug_formats module_;
      let st = State.create ~target ~runtime_checks ~functions:module_ ~debug_formats in
      let out = st.out in
      let has_debug_read = Opal_llvm_debug.uses_read module_ in
      Buffer.add_string out Opal_llvm_runtime.header;
      Buffer.add_string out (Opal_llvm_runtime.target_preamble target);
      if runtime_checks || uses_for_loop module_ || has_debug_read then
        Buffer.add_string out Opal_llvm_runtime.trap_declaration;
      if has_debug_read then begin
        Buffer.add_string out Opal_llvm_runtime.debug_read_declarations;
        Buffer.add_string out Opal_llvm_runtime.debug_read_function
      end;
      Buffer.add_string out (Opal_llvm_runtime.saturating_conversion_declarations ());
      if Opal_llvm_runtime.debug_formats_used debug_formats then begin
        Buffer.add_string out Opal_llvm_runtime.debug_print_declaration;
        Buffer.add_string out (Opal_llvm_runtime.debug_format_constants debug_formats);
        Buffer.add_string out Opal_llvm_runtime.debug_boolean_strings
      end;
      List.iter (emit_function st) module_;
      Buffer.add_string out (Opal_llvm_runtime.entry_points target);
      Ok (Buffer.contents out)

let emit module_ = emit_for_target Opal_target.Hosted module_

let backend_for ?(runtime_checks = true) target =
  {
    Opal_backend.name = "llvm-" ^ Opal_target.to_string target;
    emit =
      (fun module_ ->
        match emit_for_target ~runtime_checks target module_ with
        | Ok text -> Ok (Opal_backend.Llvm_ir text)
        | Error message -> Error message);
  }

let backend = backend_for Opal_target.Hosted
