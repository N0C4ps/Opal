(* LLVM backend: translates the Opal IR to textual LLVM IR. Instruction text is
   produced by [Opal_llvm_text]; arithmetic, conversions and debug intrinsics live
   in their own modules. This module owns control flow and the module layout. *)
open Opal_llvm_text
module State = Opal_llvm_state

let value_of (result : operand option) = Option.get result

(* [zeroext] or [signext] for integers narrower than the C [int]. *)
let extension_attribute = function
  | Opal_ir.Unsigned n when n < 32 -> " zeroext"
  | Opal_ir.Signed n when n < 32 -> " signext"
  | Opal_ir.Bool -> " zeroext"
  | _ -> ""

(* Arrays are never loaded as LLVM aggregates: an expression of array type evaluates to the
   address of storage that holds the array, so large arrays cost no more than their copies. *)
let is_array = function Opal_ir.Array _ -> true | _ -> false

(* The LLVM type an operand of [typ] has: arrays are addresses. *)
let operand_type st typ = if is_array typ then "ptr" else llvm_type st.State.target typ

let size_of st typ =
  Printf.sprintf "ptrtoint (ptr getelementptr (%s, ptr null, i32 1) to i64)"
    (llvm_type st.State.target typ)

(* Copies one value of [typ]; [memmove] tolerates the same source and destination. *)
let copy_value st typ ~dst ~src =
  instruction st.State.out "call void @llvm.memmove.p0.p0.i64(ptr %s, ptr %s, i64 %s, i1 false)" dst
    src (size_of st typ)

(* Writes [value] into the storage at [pointer]. *)
let store_value st typ (value : operand) pointer =
  if is_array typ then copy_value st typ ~dst:pointer ~src:value.name
  else store st.State.out (llvm_type st.State.target typ) value.name pointer

(* Reads the element of type [typ] stored at [pointer]; an array stays where it is. *)
let load_value st typ pointer =
  if is_array typ then operand "ptr" pointer
  else begin
    let dst = State.fresh st in
    load st.State.out ~dst (llvm_type st.State.target typ) pointer;
    operand (llvm_type st.State.target typ) dst
  end

(* An aggregate that holds arrays as fields is a value; arrays inside it are brought into it. *)
let aggregate_field st typ (value : operand) =
  if is_array typ && value.ty = "ptr" then begin
    let dst = State.fresh st in
    load st.State.out ~dst (llvm_type st.State.target typ) value.name;
    operand (llvm_type st.State.target typ) dst
  end
  else value

(* The reverse: a field extracted from an aggregate becomes addressable storage. *)
let field_storage st typ (value : operand) =
  if is_array typ && value.ty <> "ptr" then begin
    let slot =
      State.entry_alloca st ~llvm_type:value.ty ~alignment:(alignment st.State.target typ)
    in
    store st.State.out value.ty value.name slot;
    operand "ptr" slot
  end
  else value

(* The address of element [index] of the data enum stored at [base]: element 0 is the tag, the
   others are fields of a variant, found inside the blob that the variants share. The variant is
   addressed as a struct of its own fields, so LLVM places every field. *)
let overlay_element_pointer st typ base index =
  match typ with
  | Opal_ir.Overlay _ when Opal_ir.niche_of typ <> None ->
      (* The one field is the whole value; the tag is not stored. *)
      if index = 0 then None else Some base
  | Opal_ir.Overlay (tag, variants) ->
      let ll = llvm_type st.State.target in
      let whole = ll typ in
      if index = 0 then begin
        ignore tag;
        let dst = State.fresh st in
        element_pointer st.State.out ~dst whole base [ 0 ];
        Some dst
      end
      else begin
        let rec locate first = function
          | [] -> None
          | (_, fields) :: rest ->
              if index < first + List.length fields then Some (fields, index - first)
              else locate (first + List.length fields) rest
        in
        match locate 1 variants with
        | None -> None
        | Some (fields, position) -> (
            match field_index fields position with
            | None -> None
            | Some field ->
                let blob = State.fresh st in
                element_pointer st.State.out ~dst:blob whole base [ 1 ];
                let dst = State.fresh st in
                element_pointer st.State.out ~dst (ll (Opal_ir.Tuple fields)) blob [ field ];
                Some dst)
      end
  | _ -> None

(* Runs the elements of a tuple in [evaluation] order (declared order for a reordered struct);
   the results come back in element order. *)
let evaluate_in_order st elements evaluation evaluate =
  if evaluation = [] then List.map (fun element -> evaluate st element) elements
  else begin
    let results = Array.make (List.length elements) None in
    List.iter
      (fun position -> results.(position) <- evaluate st (List.nth elements position))
      evaluation;
    Array.to_list results
  end

let is_overlay = function Opal_ir.Overlay _ -> true | _ -> false

let rec expression (st : State.t) (e : Opal_ir.expression) : operand option =
  let target = st.target in
  match e with
  | Opal_ir.Integer_constant { negative; digits; typ; _ } ->
      Some (operand (llvm_type target typ) ((if negative then "-" else "") ^ digits))
  | Opal_ir.Float_constant { spelling; typ; _ } ->
      Some (operand (llvm_type target typ) (float_constant typ spelling))
  | Opal_ir.Boolean_constant { value; _ } -> Some (operand "i1" (if value then "true" else "false"))
  | Opal_ir.Zero_value { typ; _ } -> Some (operand (llvm_type target typ) "zeroinitializer")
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
  | Opal_ir.Binary { left; operator = (Opal_ir.Equal | Opal_ir.Not_equal) as operator; right; _ }
    when match Opal_ir.expression_type left with
         | Opal_ir.Tuple _ | Opal_ir.Overlay _ | Opal_ir.Array _ | Opal_ir.Slice _ -> true
         | _ -> false ->
      let lhs = value_of (expression st left) in
      let rhs = value_of (expression st right) in
      let equal = value_equality st (Opal_ir.expression_type left) lhs rhs in
      if operator = Opal_ir.Equal then Some equal
      else begin
        let dst = State.fresh st in
        instruction st.out "%s = xor i1 %s, true" dst equal.name;
        Some (operand "i1" dst)
      end
  | Opal_ir.Binary { left; operator; right; _ } when Opal_ir.expression_type left = Opal_ir.Str ->
      (* Byte-wise lexicographic order, which is the order of the Unicode scalar values. *)
      let w = llvm_type target Opal_ir.Usize in
      let lhs = value_of (expression st left) in
      let rhs = value_of (expression st right) in
      let parts (value : operand) =
        let pointer = State.fresh st and length = State.fresh st in
        extract_value st.out ~dst:pointer value 0;
        extract_value st.out ~dst:length value 1;
        (pointer, length)
      in
      let lp, ll = parts lhs and rp, rl = parts rhs in
      let order = State.fresh st in
      instruction st.out "%s = call i32 @opal.str.compare(ptr %s, %s %s, ptr %s, %s %s)" order lp w
        ll rp w rl;
      let predicate =
        match operator with
        | Opal_ir.Equal -> "eq"
        | Opal_ir.Not_equal -> "ne"
        | Opal_ir.Less_than -> "slt"
        | Opal_ir.Less_equal -> "sle"
        | Opal_ir.Greater_than -> "sgt"
        | _ -> "sge"
      in
      let dst = State.fresh st in
      compare_integers st.out ~dst predicate "i32" order "0";
      Some (operand "i1" dst)
  | Opal_ir.Binary { left; operator; right; typ; _ } ->
      let lhs = value_of (expression st left) in
      let rhs = value_of (expression st right) in
      Some
        (Opal_llvm_arith.binary st ~operator ~typ ~left_type:(Opal_ir.expression_type left)
           ~right_type:(Opal_ir.expression_type right) lhs rhs)
  | Opal_ir.Parameter { name; typ; _ } ->
      if typ = Opal_ir.Void then None else Some (operand (operand_type st typ) (argument_name name))
  | Opal_ir.Local_variable { typ; _ } when typ = Opal_ir.Void -> None
  | Opal_ir.Local_variable { id; typ; _ } -> Some (load_value st typ (State.slot_of st id))
  | Opal_ir.Tuple_construct { elements; evaluation; typ = Opal_ir.Overlay _ as typ; _ }
    when Opal_ir.niche_of typ <> None ->
      let empty, full, field = Option.get (Opal_ir.niche_of typ) in
      ignore full;
      let values = evaluate_in_order st elements evaluation expression in
      let is_empty =
        match List.hd elements with
        | Opal_ir.Integer_constant { negative; digits; _ } ->
            (if negative then -1 else 1) * int_of_string digits = empty
        | _ -> false
      in
      if is_empty then
        Some (operand (llvm_type target typ) (if field = Opal_ir.Bool then "2" else "null"))
      else begin
        let value = value_of (List.nth values 1) in
        if field = Opal_ir.Bool then begin
          let dst = State.fresh st in
          cast st.out ~dst "zext" value "i8";
          Some (operand "i8" dst)
        end
        else Some value
      end
  | Opal_ir.Tuple_element { tuple; index = 0; _ }
    when match Opal_ir.expression_type tuple with
         | Opal_ir.Overlay _ as o -> Opal_ir.niche_of o <> None
         | _ -> false ->
      (* The tag of a niche enum is read from the value: null or 2 mean the variant without data. *)
      let overlay = Opal_ir.expression_type tuple in
      let empty, full, field = Option.get (Opal_ir.niche_of overlay) in
      let value = value_of (expression st tuple) in
      let test = State.fresh st in
      if field = Opal_ir.Bool then compare_integers st.out ~dst:test "eq" "i8" value.name "2"
      else compare_integers st.out ~dst:test "eq" "ptr" value.name "null";
      let dst = State.fresh st in
      select st.out ~dst test "i8" (string_of_int empty) (string_of_int full);
      Some (operand "i8" dst)
  | Opal_ir.Tuple_construct { elements; typ = Opal_ir.Overlay _ as typ; _ } ->
      (* The enum is built in a zeroed temporary: the tag, then the fields of the variant, which
         are the elements that are not the zero value of an inactive variant. *)
      let values = List.map (fun element -> expression st element) elements in
      let slot =
        State.entry_alloca st ~llvm_type:(llvm_type target typ) ~alignment:(alignment target typ)
      in
      store st.out (llvm_type target typ) "zeroinitializer" slot;
      List.iteri
        (fun index value ->
          let element = List.nth elements index in
          match (element, value) with
          | Opal_ir.Zero_value _, _ when index > 0 -> ()
          | _, Some value -> (
              match overlay_element_pointer st typ slot index with
              | Some pointer -> store_value st (Opal_ir.expression_type element) value pointer
              | None -> ())
          | _ -> ())
        values;
      Some (load_value st typ slot)
  | Opal_ir.Tuple_element { tuple; index; typ; _ } when is_overlay (Opal_ir.expression_type tuple)
    -> (
      let overlay = Opal_ir.expression_type tuple in
      let address =
        if Opal_ir.niche_of overlay <> None && not (is_place tuple) then (
          (* A niche enum is a bare pointer or byte, never the address of its storage. *)
          match expression st tuple with
          | None -> None
          | Some value ->
              let slot =
                State.entry_alloca st ~llvm_type:value.ty ~alignment:(alignment target overlay)
              in
              store st.out value.ty value.name slot;
              Some slot)
        else aggregate_address st tuple
      in
      match address with
      | None -> None
      | Some base -> (
          match overlay_element_pointer st overlay base index with
          | Some pointer when typ <> Opal_ir.Void -> Some (load_value st typ pointer)
          | _ -> None))
  | Opal_ir.Tuple_construct { elements; evaluation; typ; _ } ->
      (* Elements are evaluated left to right; void elements take no field. *)
      let values = evaluate_in_order st elements evaluation expression in
      let aggregate = ref (operand (llvm_type target typ) "undef") in
      List.iteri
        (fun index value ->
          match (value, field_index (tuple_elements typ) index) with
          | Some value, Some field ->
              let element_type = List.nth elements index |> Opal_ir.expression_type in
              let value = aggregate_field st element_type value in
              let dst = State.fresh st in
              insert_value st.out ~dst !aggregate value field;
              aggregate := operand !aggregate.ty dst
          | _ -> ())
        values;
      Some !aggregate
  | Opal_ir.Tuple_element { tuple; index; typ; _ } -> (
      if is_place e && is_array typ then Option.map (operand "ptr") (place_pointer st e)
      else
        let source = expression st tuple in
        match (source, field_index (tuple_elements (Opal_ir.expression_type tuple)) index) with
        | Some source, Some field ->
            let dst = State.fresh st in
            extract_value st.out ~dst source field;
            Some (field_storage st typ (operand (llvm_type target typ) dst))
        | _ -> None)
  | Opal_ir.Array_construct { typ; _ } | Opal_ir.Array_repeat { typ; _ } ->
      (* An array value is built in a temporary; definitions and assignments build in place. *)
      let slot =
        State.entry_alloca st ~llvm_type:(llvm_type target typ) ~alignment:(alignment target typ)
      in
      array_into st e slot;
      Some (operand "ptr" slot)
  | Opal_ir.Array_index { typ; _ } -> (
      match indexed_pointer st e with
      | Some pointer when typ <> Opal_ir.Void -> Some (load_value st typ pointer)
      | _ -> None)
  | Opal_ir.Array_length { array; length; _ } ->
      (* The operand only runs when it can have an effect; the length is a constant. *)
      let effectful = ref false in
      Opal_ir_walk.iter_expression array
        ~expression:(function
          | Opal_ir.Call _ | Opal_ir.Debug_print _ | Opal_ir.Debug_read_i32 _
          | Opal_ir.Loop_expression _ ->
              effectful := true
          | _ -> ())
        ~statement:(fun _ -> ());
      if !effectful then ignore (expression st array);
      Some (operand (llvm_type target Opal_ir.Usize) (string_of_int length))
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
  | Opal_ir.Slice_make { base; lower; upper; inclusive; typ; _ } ->
      Some (slice_make st ~base ~lower ~upper ~inclusive ~typ)
  | Opal_ir.Slice_length { slice; _ } ->
      let value = value_of (expression st slice) in
      let dst = State.fresh st in
      extract_value st.out ~dst value 1;
      Some (operand (llvm_type target Opal_ir.Usize) dst)
  | Opal_ir.View_make { place; typ; _ } ->
      let target_type = match typ with Opal_ir.View (_, inner) -> inner | other -> other in
      let pointer = view_address st place target_type in
      Some (operand "ptr" pointer)
  | Opal_ir.Deref { view; typ; _ } ->
      let pointer = value_of (expression st view) in
      if typ = Opal_ir.Void then None else Some (load_value st typ pointer.name)
  | Opal_ir.String_constant { text; _ } ->
      let bits = Opal_target.pointer_bits target in
      let pointer =
        if text = "" then Printf.sprintf "inttoptr (i%d 1 to ptr)" bits
        else begin
          let name = Printf.sprintf "@opal.str.%d" st.global_count in
          st.global_count <- st.global_count + 1;
          let escaped = Buffer.create (String.length text * 2) in
          String.iter
            (fun c ->
              if c >= ' ' && c <= '~' && c <> '"' && c <> '\\' then Buffer.add_char escaped c
              else Buffer.add_string escaped (Printf.sprintf "\\%02X" (Char.code c)))
            text;
          Printf.bprintf st.globals
            "%s = private unnamed_addr constant [%d x i8] c\"%s\", align 1\n" name
            (String.length text) (Buffer.contents escaped);
          name
        end
      in
      Some
        (operand (llvm_type target Opal_ir.Str)
           (Printf.sprintf "{ ptr %s, i%d %d }" pointer bits (String.length text)))
  | Opal_ir.Region_op { op; arguments; typ; _ } -> region_op st op arguments typ
  | Opal_ir.Hardware_op { op; arguments; typ; _ } -> hardware_op st op arguments typ
  | Opal_ir.String_op { op; arguments; _ } -> string_op st op arguments
  | Opal_ir.Conditional c -> conditional st c
  | Opal_ir.Loop_expression l -> loop st l

(* Operations on [str]: [.bytes] is the same pair, and [str_concat] copies both texts into a
   region without checking them again, since valid UTF-8 joined stays valid. *)
and string_op st op (arguments : Opal_ir.call_argument list) : operand option =
  let w = llvm_type st.target Opal_ir.Usize in
  match (op, arguments) with
  | Opal_ir.Str_bytes, [ text ] -> Some (value_of (expression st text.value))
  | Opal_ir.Str_boundary, [ text; position ] ->
      let text = value_of (expression st text.value) in
      let position = value_of (expression st position.value) in
      let pointer = State.fresh st and slot = State.fresh st and byte = State.fresh st in
      extract_value st.out ~dst:pointer text 0;
      instruction st.out "%s = getelementptr i8, ptr %s, %s %s" slot pointer w position.name;
      instruction st.out "%s = load i8, ptr %s" byte slot;
      let masked = State.fresh st and result = State.fresh st in
      instruction st.out "%s = and i8 %s, -64" masked byte;
      instruction st.out "%s = icmp ne i8 %s, -128" result masked;
      Some (operand "i1" result)
  | Opal_ir.Str_char_at, [ text; position ] ->
      let text = value_of (expression st text.value) in
      let position = value_of (expression st position.value) in
      let pointer = State.fresh st and result = State.fresh st in
      extract_value st.out ~dst:pointer text 0;
      let index =
        if Opal_target.pointer_bits st.target = 64 then position.name
        else begin
          let dst = State.fresh st in
          instruction st.out "%s = zext %s %s to i64" dst w position.name;
          dst
        end
      in
      instruction st.out "%s = call i32 @opal.str.char_at(ptr %s, i64 %s)" result pointer index;
      Some (operand "i32" result)
  | Opal_ir.Str_concat, [ reg; first; second ] ->
      let slot =
        match place_pointer st reg.value with
        | Some slot -> slot
        | None -> invalid_arg "str_concat on a place without storage"
      in
      let handle = State.fresh st in
      load st.out ~dst:handle "ptr" slot;
      let first = value_of (expression st first.value) in
      let second = value_of (expression st second.value) in
      let parts (value : operand) =
        let pointer = State.fresh st and length = State.fresh st in
        extract_value st.out ~dst:pointer value 0;
        extract_value st.out ~dst:length value 1;
        (pointer, length)
      in
      let fp, fl = parts first and sp, sl = parts second in
      let total = State.fresh st and wrapped = State.fresh st in
      instruction st.out "%s = add %s %s, %s" total w fl sl;
      compare_integers st.out ~dst:wrapped "ult" w total fl;
      State.trap_if_required st wrapped;
      let base = State.fresh st in
      instruction st.out "%s = call ptr @opal.region.alloc(ptr %s, %s %s, %s 1)" base handle w total
        w;
      let widen name =
        if Opal_target.pointer_bits st.target = 64 then name
        else begin
          let dst = State.fresh st in
          instruction st.out "%s = zext %s %s to i64" dst w name;
          dst
        end
      in
      instruction st.out "call void @llvm.memmove.p0.p0.i64(ptr %s, ptr %s, i64 %s, i1 false)" base
        fp (widen fl);
      let tail = State.fresh st in
      instruction st.out "%s = getelementptr i8, ptr %s, %s %s" tail base w fl;
      instruction st.out "call void @llvm.memmove.p0.p0.i64(ptr %s, ptr %s, i64 %s, i1 false)" tail
        sp (widen sl);
      let text_type = llvm_type st.target Opal_ir.Str in
      let with_pointer = State.fresh st and result = State.fresh st in
      insert_value st.out ~dst:with_pointer (operand text_type "undef") (operand "ptr" base) 0;
      insert_value st.out ~dst:result (operand text_type with_pointer) (operand w total) 1;
      Some (operand text_type result)
  | _ -> invalid_arg "malformed string operation"

(* MMIO and the C boundary. Register accesses are volatile: never cached, merged or reordered
   with each other. *)
and hardware_op st op (arguments : Opal_ir.call_argument list) typ : operand option =
  let w = llvm_type st.target Opal_ir.Usize in
  let value (argument : Opal_ir.call_argument) = value_of (expression st argument.value) in
  match (op, arguments) with
  | Opal_ir.Mmio_map, [ address ] ->
      let address = value address in
      let target_type = match typ with Opal_ir.Mmio t -> t | other -> other in
      let bytes = alignment st.target target_type in
      let zero = State.fresh st and low = State.fresh st and misaligned = State.fresh st in
      compare_integers st.out ~dst:zero "eq" w address.name "0";
      State.trap_if_required st zero;
      instruction st.out "%s = and %s %s, %d" low w address.name (bytes - 1);
      compare_integers st.out ~dst:misaligned "ne" w low "0";
      State.trap_if_required st misaligned;
      let dst = State.fresh st in
      instruction st.out "%s = inttoptr %s %s to ptr" dst w address.name;
      Some (operand "ptr" dst)
  | Opal_ir.Mmio_read, [ register ] ->
      let pointer = value register in
      let ty = llvm_type st.target typ in
      let dst = State.fresh st in
      instruction st.out "%s = load volatile %s, ptr %s, align %d" dst ty pointer.name
        (alignment st.target typ);
      Some (operand ty dst)
  | Opal_ir.Mmio_write, [ register; written ] ->
      let slot =
        match place_pointer st register.value with
        | Some slot -> slot
        | None -> invalid_arg "mmio_write on a place without storage"
      in
      let pointer = State.fresh st in
      load st.out ~dst:pointer "ptr" slot;
      let written = value written in
      instruction st.out "store volatile %s %s, ptr %s, align %d" written.ty written.name pointer
        (alignment st.target (Opal_ir.expression_type (List.nth arguments 1).value));
      None
  | Opal_ir.Memory_fence, [] ->
      instruction st.out "fence seq_cst";
      None
  | Opal_ir.Port_in, [ port ] ->
      let port = value port in
      let ty = llvm_type st.target typ in
      let dst = State.fresh st in
      let register, mnemonic =
        match typ with
        | Opal_ir.Unsigned 8 -> ("al", "inb %dx, %al")
        | Opal_ir.Unsigned 16 -> ("ax", "inw %dx, %ax")
        | _ -> ("eax", "inl %dx, %eax")
      in
      instruction st.out "%s = call %s asm sideeffect \"%s\", \"={%s},{dx},~{memory}\"(i16 %s)" dst
        ty mnemonic register port.name;
      Some (operand ty dst)
  | Opal_ir.Port_out, [ port; written ] ->
      let port = value port and written = value written in
      let register, mnemonic =
        match written.ty with
        | "i8" -> ("al", "outb %al, %dx")
        | "i16" -> ("ax", "outw %ax, %dx")
        | _ -> ("eax", "outl %eax, %dx")
      in
      instruction st.out "call void asm sideeffect \"%s\", \"{%s},{dx},~{memory}\"(%s %s, i16 %s)"
        mnemonic register written.ty written.name port.name;
      None
  | Opal_ir.Null_pointer, [] -> Some (operand "ptr" "null")
  | Opal_ir.Slice_pointer, [ source ] -> (
      let operand_value = value source in
      match Opal_ir.expression_type source.value with
      | Opal_ir.Slice _ ->
          let dst = State.fresh st in
          extract_value st.out ~dst operand_value 0;
          Some (operand "ptr" dst)
      | _ -> Some operand_value)
  | _ -> invalid_arg "malformed hardware operation"

(* The runtime calls behind [Region] values; the region handle of a [mut] argument is read from
   the place that holds it. *)
and region_op st op (arguments : Opal_ir.call_argument list) typ : operand option =
  let w = llvm_type st.target Opal_ir.Usize in
  let handle (argument : Opal_ir.call_argument) =
    match place_pointer st argument.value with
    | Some slot ->
        let dst = State.fresh st in
        load st.out ~dst "ptr" slot;
        dst
    | None -> invalid_arg "region operation on a place without storage"
  in
  let native name =
    Printf.sprintf "ptrtoint (ptr getelementptr (%s, ptr null, i32 1) to %s)" name w
  in
  let size_native typ = native (llvm_type st.target typ) in
  let align_native typ = Printf.sprintf "%d" (alignment st.target typ) in
  let call_returning_pointer fmt =
    Printf.ksprintf
      (fun text ->
        let dst = State.fresh st in
        instruction st.out "%s = %s" dst text;
        dst)
      fmt
  in
  match (op, arguments) with
  | Opal_ir.Region_new, _ ->
      Some (operand "ptr" (call_returning_pointer "call ptr @opal.region.new()"))
  | Opal_ir.Region_with_capacity, [ capacity ] ->
      let capacity = value_of (expression st capacity.value) in
      Some
        (operand "ptr"
           (call_returning_pointer "call ptr @opal.region.with_capacity(%s %s)" w capacity.name))
  | Opal_ir.Region_from_buffer, [ buffer ] ->
      let slice = value_of (expression st buffer.value) in
      let pointer = State.fresh st and length = State.fresh st in
      extract_value st.out ~dst:pointer slice 0;
      extract_value st.out ~dst:length slice 1;
      Some
        (operand "ptr"
           (call_returning_pointer "call ptr @opal.region.from_buffer(ptr %s, %s %s)" pointer w
              length))
  | Opal_ir.Region_reset, [ reg ] ->
      let reg = handle reg in
      instruction st.out "call void @opal.region.reset(ptr %s)" reg;
      None
  | Opal_ir.Region_free, [ reg ] ->
      let reg = value_of (expression st reg.value) in
      instruction st.out "call void @opal.region.free(ptr %s)" reg.name;
      None
  | Opal_ir.Region_alloc, [ reg; value ] ->
      let reg = handle reg in
      let element = Opal_ir.expression_type value.value in
      let stored = expression st value.value in
      if element = Opal_ir.Void then
        Some (operand "ptr" (Printf.sprintf "inttoptr (%s 1 to ptr)" w))
      else begin
        let pointer =
          call_returning_pointer "call ptr @opal.region.alloc(ptr %s, %s %s, %s %s)" reg w
            (size_native element) w (align_native element)
        in
        store_value st element (value_of stored) pointer;
        Some (operand "ptr" pointer)
      end
  | Opal_ir.Region_alloc_slice, [ reg; count; value ] ->
      let reg = handle reg in
      let element = Opal_ir.expression_type value.value in
      let count = value_of (expression st count.value) in
      let stored = expression st value.value in
      let slice_type = llvm_type st.target typ in
      let pointer =
        if element = Opal_ir.Void then Printf.sprintf "inttoptr (%s 1 to ptr)" w
        else begin
          (* [n * size_of(T)] overflowing is a trap, like running out of memory. *)
          let product = State.fresh st in
          instruction st.out "%s = call { %s, i1 } @llvm.umul.with.overflow.%s(%s %s, %s %s)"
            product w w w count.name w (size_native element);
          let bytes = State.fresh st and overflow = State.fresh st in
          instruction st.out "%s = extractvalue { %s, i1 } %s, 0" bytes w product;
          instruction st.out "%s = extractvalue { %s, i1 } %s, 1" overflow w product;
          let trap = State.fresh_block st "opal.region.overflow." in
          let continue = State.fresh_block st "opal.region.sized." in
          conditional_branch st.out overflow trap continue;
          label st.out trap;
          instruction st.out "call void @llvm.trap()";
          instruction st.out "unreachable";
          label st.out continue;
          st.current_block <- continue;
          let base =
            call_returning_pointer "call ptr @opal.region.alloc(ptr %s, %s %s, %s %s)" reg w bytes w
              (align_native element)
          in
          (* Every element starts as the given value. *)
          let before = st.current_block in
          let head = State.fresh_block st "opal.fill.head." in
          let body = State.fresh_block st "opal.fill.body." in
          let exit = State.fresh_block st "opal.fill.exit." in
          branch st.out head;
          label st.out head;
          st.current_block <- head;
          let index = State.fresh st and next = State.fresh st in
          phi st.out ~dst:index w [ ("0", before); (next, body) ];
          let more = State.fresh st in
          compare_integers st.out ~dst:more "ult" w index count.name;
          conditional_branch st.out more body exit;
          label st.out body;
          st.current_block <- body;
          let slot = State.fresh st in
          instruction st.out "%s = getelementptr %s, ptr %s, %s %s" slot
            (llvm_type st.target element) base w index;
          store_value st element (value_of stored) slot;
          instruction st.out "%s = add %s %s, 1" next w index;
          branch st.out head;
          label st.out exit;
          st.current_block <- exit;
          base
        end
      in
      let first = State.fresh st and second = State.fresh st in
      instruction st.out "%s = insertvalue %s undef, ptr %s, 0" first slice_type pointer;
      instruction st.out "%s = insertvalue %s %s, %s %s, 1" second slice_type first w count.name;
      Some (operand slice_type second)
  | _ -> invalid_arg "malformed region operation"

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
            let left = field_storage st element (operand (llvm_type st.target element) left) in
            let right = field_storage st element (operand (llvm_type st.target element) right) in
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
  | Opal_ir.Overlay _ when Opal_ir.niche_of typ <> None ->
      let dst = State.fresh st in
      compare_integers st.out ~dst "eq" lhs.ty lhs.name rhs.name;
      operand "i1" dst
  | Opal_ir.Overlay (tag, variants) ->
      (* The tags first; then the fields of the variant they select, as a tuple of its own. *)
      let spill (value : operand) =
        let slot = State.entry_alloca st ~llvm_type:value.ty ~alignment:(alignment st.target typ) in
        store st.out value.ty value.name slot;
        slot
      in
      let left = spill lhs and right = spill rhs in
      let result = State.entry_alloca st ~llvm_type:"i1" ~alignment:1 in
      store st.out "i1" "false" result;
      let merge = State.fresh_block st "opal.eq.merge." in
      let tag_of slot =
        let pointer = State.fresh st in
        element_pointer st.out ~dst:pointer (llvm_type st.target typ) slot [ 0 ];
        load_value st tag pointer
      in
      let left_tag = tag_of left and right_tag = tag_of right in
      let same = value_equality st tag left_tag right_tag in
      let selected = State.fresh_block st "opal.eq.tags." in
      conditional_branch st.out same.name selected merge;
      label st.out selected;
      st.current_block <- selected;
      List.iter
        (fun (discriminant, fields) ->
          let body = State.fresh_block st "opal.eq.variant." in
          let next = State.fresh_block st "opal.eq.other." in
          let is_variant = State.fresh st in
          compare_integers st.out ~dst:is_variant "eq" left_tag.ty left_tag.name
            (string_of_int discriminant);
          conditional_branch st.out is_variant body next;
          label st.out body;
          st.current_block <- body;
          let as_tuple = Opal_ir.Tuple fields in
          let fields_of slot =
            let blob = State.fresh st in
            element_pointer st.out ~dst:blob (llvm_type st.target typ) slot [ 1 ];
            let value = State.fresh st in
            load st.out ~dst:value (llvm_type st.target as_tuple) blob;
            operand (llvm_type st.target as_tuple) value
          in
          let equal = value_equality st as_tuple (fields_of left) (fields_of right) in
          store st.out "i1" equal.name result;
          branch st.out merge;
          label st.out next;
          st.current_block <- next)
        variants;
      store st.out "i1" "true" result;
      branch st.out merge;
      label st.out merge;
      st.current_block <- merge;
      let dst = State.fresh st in
      load st.out ~dst "i1" result;
      operand "i1" dst
  | Opal_ir.Str ->
      (* A str is laid out like a [[]u8]: compare its bytes. *)
      value_equality st (Opal_ir.Slice (false, Opal_ir.Unsigned 8)) lhs rhs
  | Opal_ir.Slice (_, element) ->
      let length_of (value : operand) =
        let dst = State.fresh st in
        extract_value st.out ~dst value 1;
        operand (llvm_type st.target Opal_ir.Usize) dst
      in
      let pointer_of (value : operand) =
        let dst = State.fresh st in
        extract_value st.out ~dst value 0;
        dst
      in
      let ty = llvm_type st.target Opal_ir.Usize in
      let left_length = length_of lhs and right_length = length_of rhs in
      let left_pointer = pointer_of lhs and right_pointer = pointer_of rhs in
      let before = st.current_block in
      let same_length = State.fresh st in
      compare_integers st.out ~dst:same_length "eq" ty left_length.name right_length.name;
      if element = Opal_ir.Void then operand "i1" same_length
      else begin
        let head = State.fresh_block st "opal.seq.head." in
        let body = State.fresh_block st "opal.seq.body." in
        let step = State.fresh_block st "opal.seq.step." in
        let same_exit = State.fresh_block st "opal.seq.same." in
        let differ = State.fresh_block st "opal.seq.diff." in
        let merge = State.fresh_block st "opal.seq.merge." in
        let loop_start = head in
        conditional_branch st.out same_length loop_start differ;
        label st.out head;
        st.current_block <- head;
        let position = State.fresh st and next = State.fresh st in
        phi st.out ~dst:position ty [ ("0", before); (next, step) ];
        let more = State.fresh st in
        compare_integers st.out ~dst:more "ult" ty position left_length.name;
        conditional_branch st.out more body same_exit;
        label st.out body;
        st.current_block <- body;
        let load_element pointer =
          let slot = State.fresh st in
          instruction st.out "%s = getelementptr %s, ptr %s, %s %s" slot
            (llvm_type st.target element) pointer ty position;
          load_value st element slot
        in
        let left = load_element left_pointer in
        let right = load_element right_pointer in
        let same = value_equality st element left right in
        conditional_branch st.out same.name step differ;
        label st.out step;
        st.current_block <- step;
        instruction st.out "%s = add %s %s, 1" next ty position;
        branch st.out head;
        label st.out same_exit;
        branch st.out merge;
        label st.out differ;
        branch st.out merge;
        label st.out merge;
        st.current_block <- merge;
        let dst = State.fresh st in
        phi st.out ~dst "i1" [ ("true", same_exit); ("false", differ) ];
        operand "i1" dst
      end
  | Opal_ir.Array (length, element) ->
      if length = 0 || element = Opal_ir.Void then operand "i1" "true"
      else begin
        let before = st.current_block in
        let head = State.fresh_block st "opal.aeq.head." in
        let body = State.fresh_block st "opal.aeq.body." in
        let step = State.fresh_block st "opal.aeq.step." in
        let same_exit = State.fresh_block st "opal.aeq.same." in
        let differ = State.fresh_block st "opal.aeq.diff." in
        let merge = State.fresh_block st "opal.aeq.merge." in
        branch st.out head;
        label st.out head;
        st.current_block <- head;
        let position = State.fresh st and next = State.fresh st in
        phi st.out ~dst:position "i64" [ ("0", before); (next, step) ];
        let more = State.fresh st in
        compare_integers st.out ~dst:more "ult" "i64" position (string_of_int length);
        conditional_branch st.out more body same_exit;
        label st.out body;
        st.current_block <- body;
        let load_element (base : operand) =
          let pointer = State.fresh st in
          instruction st.out "%s = getelementptr %s, ptr %s, i32 0, i64 %s" pointer
            (llvm_type st.target typ) base.name position;
          load_value st element pointer
        in
        let left = load_element lhs in
        let right = load_element rhs in
        let same = value_equality st element left right in
        conditional_branch st.out same.name step differ;
        label st.out step;
        st.current_block <- step;
        instruction st.out "%s = add i64 %s, 1" next position;
        branch st.out head;
        label st.out same_exit;
        branch st.out merge;
        label st.out differ;
        branch st.out merge;
        label st.out merge;
        st.current_block <- merge;
        let dst = State.fresh st in
        phi st.out ~dst "i1" [ ("true", same_exit); ("false", differ) ];
        operand "i1" dst
      end
  | _ ->
      Opal_llvm_arith.binary st ~operator:Opal_ir.Equal ~typ:Opal_ir.Bool ~left_type:typ
        ~right_type:typ lhs rhs

(* A place is a local, or a tuple field or array element of a place. *)
and is_place = function
  | Opal_ir.Local_variable _ -> true
  | Opal_ir.Tuple_element { tuple; _ } -> is_place tuple
  | Opal_ir.Deref _ -> true
  | Opal_ir.Array_index { array; _ } ->
      (match Opal_ir.expression_type array with Opal_ir.Slice _ -> true | _ -> false)
      || is_place array
  | _ -> false

(* The address of the aggregate [e]: its own storage when it is a place, otherwise a spilled copy. *)
and aggregate_address st (e : Opal_ir.expression) : string option =
  if is_place e then place_pointer st e
  else
    match expression st e with
    | None -> None
    | Some value when value.ty = "ptr" && is_array (Opal_ir.expression_type e) -> Some value.name
    | Some value ->
        let typ = Opal_ir.expression_type e in
        let slot =
          State.entry_alloca st ~llvm_type:(llvm_type st.target typ)
            ~alignment:(alignment st.target typ)
        in
        store st.out value.ty value.name slot;
        Some slot

(* The address of a place; [None] for a void element, which has no storage. *)
and place_pointer st (e : Opal_ir.expression) : string option =
  match e with
  | Opal_ir.Local_variable { id; typ; _ } ->
      if typ = Opal_ir.Void then None else Some (State.slot_of st id)
  | Opal_ir.Tuple_element { tuple; index; _ } when is_overlay (Opal_ir.expression_type tuple) -> (
      match aggregate_address st tuple with
      | Some base -> overlay_element_pointer st (Opal_ir.expression_type tuple) base index
      | None -> None)
  | Opal_ir.Tuple_element { tuple; index; _ } -> (
      let elements = tuple_elements (Opal_ir.expression_type tuple) in
      match (aggregate_address st tuple, field_index elements index) with
      | Some base, Some field ->
          let dst = State.fresh st in
          element_pointer st.out ~dst
            (llvm_type st.target (Opal_ir.expression_type tuple))
            base [ field ];
          Some dst
      | _ -> None)
  | Opal_ir.Array_index _ -> indexed_pointer st e
  | Opal_ir.Deref { view; typ; _ } ->
      let pointer = value_of (expression st view) in
      if typ = Opal_ir.Void then None else Some pointer.name
  | _ -> None

(* The address a view of [place] holds. A void or empty target has no storage, so the view
   holds a dangling, aligned, non-null address. A constant is data in the program. *)
and view_address st (place : Opal_ir.expression) target_type : string =
  let dangling () =
    Printf.sprintf "inttoptr (i%d %d to ptr)"
      (Opal_target.pointer_bits st.target)
      (alignment st.target target_type)
  in
  if target_type = Opal_ir.Void then begin
    ignore (if is_place place then place_pointer st place else None);
    dangling ()
  end
  else if is_place place then
    match place_pointer st place with Some pointer -> pointer | None -> dangling ()
  else
    match constant_global st place with
    | Some name -> name
    | None -> Option.value ~default:(dangling ()) (aggregate_address st place)

(* A private global holding the constant [e] (scalars and tuples and arrays of them). *)
and constant_global st (e : Opal_ir.expression) : string option =
  let rec constant (e : Opal_ir.expression) : string option =
    match e with
    | Opal_ir.Integer_constant _ | Opal_ir.Float_constant _ | Opal_ir.Boolean_constant _
    | Opal_ir.Character_constant _ ->
        let v = value_of (expression st e) in
        Some (v.ty ^ " " ^ v.name)
    | Opal_ir.Array_construct { elements; typ; _ } ->
        let items = List.map constant elements in
        if List.exists Option.is_none items then None
        else
          Some
            (Printf.sprintf "%s [%s]" (llvm_type st.target typ)
               (String.concat ", " (List.map Option.get items)))
    | Opal_ir.Tuple_construct { typ = Opal_ir.Overlay _; _ } -> None
    | Opal_ir.Tuple_construct { elements; typ; _ } ->
        let items =
          List.filter_map
            (fun e -> if Opal_ir.expression_type e = Opal_ir.Void then None else Some (constant e))
            elements
        in
        if List.exists Option.is_none items then None
        else
          Some
            (Printf.sprintf "%s { %s }" (llvm_type st.target typ)
               (String.concat ", " (List.map Option.get items)))
    | _ -> None
  in
  match constant e with
  | Some text ->
      let typ = Opal_ir.expression_type e in
      let name = Printf.sprintf "@opal.const.%d" st.global_count in
      st.global_count <- st.global_count + 1;
      let prefix = llvm_type st.target typ ^ " " in
      let initializer_ =
        String.sub text (String.length prefix) (String.length text - String.length prefix)
      in
      Printf.bprintf st.globals "%s = private unnamed_addr constant %s %s, align %d\n" name
        (llvm_type st.target typ) initializer_ (alignment st.target typ);
      Some name
  | None -> None

(* [array[index]]: the array, then the index, then the bounds check, then the element address. *)
and indexed_pointer st (e : Opal_ir.expression) : string option =
  match e with
  | Opal_ir.Array_index { array; index; _ }
    when match Opal_ir.expression_type array with Opal_ir.Slice _ -> true | _ -> false ->
      let slice = value_of (expression st array) in
      let position = value_of (expression st index) in
      slice_element st slice position (Opal_ir.expression_type e)
  | Opal_ir.Array_index { array; index; _ } ->
      let base = aggregate_address st array in
      let position = value_of (expression st index) in
      element_of st ~base ~array_type:(Opal_ir.expression_type array) position
  | _ -> None

(* A constant array is data in the program, so a slice of it may outlive the function. *)
and static_address (st : State.t) (base : Opal_ir.expression) : string option =
  (* The initializer of a constant of scalars, nested arrays and tuples of them. *)
  let rec constant (e : Opal_ir.expression) : string option =
    match e with
    | Opal_ir.Integer_constant _ | Opal_ir.Float_constant _ | Opal_ir.Boolean_constant _
    | Opal_ir.Character_constant _ ->
        let v = value_of (expression st e) in
        Some (v.ty ^ " " ^ v.name)
    | Opal_ir.Array_construct { elements; typ; _ } ->
        let items = List.map constant elements in
        if List.exists Option.is_none items then None
        else
          Some
            (Printf.sprintf "%s [%s]" (llvm_type st.target typ)
               (String.concat ", " (List.map Option.get items)))
    | Opal_ir.Tuple_construct { typ = Opal_ir.Overlay _; _ } -> None
    | Opal_ir.Tuple_construct { elements; typ; _ } ->
        let items =
          List.filter_map
            (fun e -> if Opal_ir.expression_type e = Opal_ir.Void then None else Some (constant e))
            elements
        in
        if List.exists Option.is_none items then None
        else
          Some
            (Printf.sprintf "%s { %s }" (llvm_type st.target typ)
               (String.concat ", " (List.map Option.get items)))
    | _ -> None
  in
  match base with
  | Opal_ir.Array_construct { elements; typ = Opal_ir.Array (_, element) as typ; _ }
    when elements <> [] && element <> Opal_ir.Void -> (
      match constant base with
      | Some text ->
          let name = Printf.sprintf "@opal.const.%d" st.global_count in
          st.global_count <- st.global_count + 1;
          (* [text] is "<type> [items]"; the global takes the initializer only. *)
          let initializer_ =
            String.sub text
              (String.length (llvm_type st.target typ) + 1)
              (String.length text - String.length (llvm_type st.target typ) - 1)
          in
          Printf.bprintf st.globals "%s = private unnamed_addr constant %s %s, align %d\n" name
            (llvm_type st.target typ) initializer_ (alignment st.target typ);
          Some name
      | None -> aggregate_address st base)
  | _ -> aggregate_address st base

(* [slice[position]]: the bounds check against the runtime length, then the element address. *)
and slice_element st (slice : operand) (position : operand) element : string option =
  let pointer = State.fresh st and length = State.fresh st in
  extract_value st.out ~dst:pointer slice 0;
  extract_value st.out ~dst:length slice 1;
  let outside = State.fresh st in
  compare_integers st.out ~dst:outside "uge" position.ty position.name length;
  State.trap_if_required st outside;
  if element = Opal_ir.Void then None
  else begin
    let dst = State.fresh st in
    instruction st.out "%s = getelementptr %s, ptr %s, %s %s" dst (llvm_type st.target element)
      pointer position.ty position.name;
    Some dst
  end

(* [base[lower..upper]]: base, lower, upper, then the checks, which always trap on violation. *)
and slice_make st ~base ~lower ~upper ~inclusive ~typ : operand =
  let ty = llvm_type st.target Opal_ir.Usize in
  let element =
    match typ with
    | Opal_ir.Slice (_, element) -> element
    | Opal_ir.Str -> Opal_ir.Unsigned 8
    | _ -> Opal_ir.Void
  in
  let pointer, length =
    match Opal_ir.expression_type base with
    | Opal_ir.Array (n, _) ->
        ( Option.value
            ~default:
              (Printf.sprintf "inttoptr (i%d %d to ptr)"
                 (Opal_target.pointer_bits st.target)
                 (alignment st.target element))
            (static_address st base),
          string_of_int n )
    | _ ->
        let value = value_of (expression st base) in
        let pointer = State.fresh st and length = State.fresh st in
        extract_value st.out ~dst:pointer value 0;
        extract_value st.out ~dst:length value 1;
        (pointer, length)
  in
  let lower = Option.map (fun e -> (value_of (expression st e)).name) lower in
  let upper = Option.map (fun e -> (value_of (expression st e)).name) upper in
  let constant name = int_of_string_opt name in
  let check predicate a b proven =
    if not proven then begin
      let bad = State.fresh st in
      compare_integers st.out ~dst:bad predicate ty a b;
      State.trap_if_required st bad
    end
  in
  let upper_end =
    match upper with
    | None -> length
    | Some hi ->
        if inclusive then
          check "uge" hi length
            (match (constant hi, constant length) with Some h, Some l -> h < l | _ -> false)
        else
          check "ugt" hi length
            (match (constant hi, constant length) with Some h, Some l -> h <= l | _ -> false);
        hi
  in
  let start = Option.value ~default:"0" lower in
  (match (lower, upper) with
  | None, _ -> ()
  | Some lo, Some hi ->
      check
        (if inclusive then "ugt" else "ugt")
        lo hi
        (match (constant lo, constant hi) with Some a, Some b -> a <= b | _ -> false)
  | Some lo, None ->
      check "ugt" lo length
        (match (constant lo, constant length) with Some a, Some l -> a <= l | _ -> false));
  let finish =
    if inclusive && upper <> None then begin
      let dst = State.fresh st in
      instruction st.out "%s = add %s %s, 1" dst ty upper_end;
      dst
    end
    else upper_end
  in
  (* A [str] slice must begin and end on a character boundary: the byte there may not be a
     continuation byte (10xxxxxx). The end of the text is always a boundary. *)
  if typ = Opal_ir.Str then begin
    let boundary offset =
      if offset <> "0" then begin
        let at_end = State.fresh st in
        compare_integers st.out ~dst:at_end "eq" ty offset length;
        let probe = State.fresh_block st "opal.utf8.probe." in
        let ok = State.fresh_block st "opal.utf8.ok." in
        conditional_branch st.out at_end ok probe;
        label st.out probe;
        st.current_block <- probe;
        let address = State.fresh st and byte = State.fresh st in
        instruction st.out "%s = getelementptr i8, ptr %s, %s %s" address pointer ty offset;
        instruction st.out "%s = load i8, ptr %s" byte address;
        let top = State.fresh st and continuation = State.fresh st in
        instruction st.out "%s = and i8 %s, -64" top byte;
        compare_integers st.out ~dst:continuation "eq" "i8" top "-128";
        State.trap_if_required st continuation;
        branch st.out ok;
        label st.out ok;
        st.current_block <- ok
      end
    in
    boundary start;
    boundary finish
  end;
  let size = State.fresh st in
  instruction st.out "%s = sub %s %s, %s" size ty finish start;
  let moved = State.fresh st in
  instruction st.out "%s = getelementptr %s, ptr %s, %s %s" moved
    (if element = Opal_ir.Void then "i8" else llvm_type st.target element)
    pointer ty start;
  let slice_type = llvm_type st.target typ in
  let with_pointer = State.fresh st and result = State.fresh st in
  insert_value st.out ~dst:with_pointer (operand slice_type "undef") (operand "ptr" moved) 0;
  insert_value st.out ~dst:result (operand slice_type with_pointer) (operand ty size) 1;
  operand slice_type result

(* Checks [position < length] (always, even without runtime checks) and addresses the element. *)
and element_of st ~base ~array_type (position : operand) : string option =
  match array_type with
  | Opal_ir.Array (length, element) -> (
      let proven =
        match int_of_string_opt position.name with Some n -> n >= 0 && n < length | None -> false
      in
      if not proven then begin
        let outside = State.fresh st in
        compare_integers st.out ~dst:outside "uge" position.ty position.name (string_of_int length);
        State.trap_if_required st outside
      end;
      match (base, element) with
      | Some base, element when element <> Opal_ir.Void ->
          let dst = State.fresh st in
          instruction st.out "%s = getelementptr %s, ptr %s, i32 0, %s %s" dst
            (llvm_type st.target array_type) base position.ty position.name;
          Some dst
      | _ -> None)
  | _ -> None

(* The address of the element a path reaches inside a local; the index operands ran first. *)
and path_address st id (steps : [ `Field of int | `Index of operand | `Deref ] list) =
  let rec walk pointer typ = function
    | [] -> Some pointer
    | `Deref :: rest -> (
        match typ with
        | Opal_ir.View (_, target) ->
            let loaded = load_value st typ pointer in
            if target = Opal_ir.Void then None
            else walk loaded.name (Opal_ir.resolve_opaque target) rest
        | _ -> None)
    | `Field index :: rest when is_overlay typ -> (
        match overlay_element_pointer st typ pointer index with
        | None -> None
        | Some dst ->
            let element =
              match Opal_ir.tuple_like_elements typ with
              | Some elements -> List.nth elements index
              | None -> Opal_ir.Void
            in
            walk dst element rest)
    | `Field index :: rest -> (
        let elements = tuple_elements typ in
        match field_index elements index with
        | None -> None
        | Some field ->
            let dst = State.fresh st in
            element_pointer st.out ~dst (llvm_type st.target typ) pointer [ field ];
            walk dst (List.nth elements index) rest)
    | `Index position :: rest -> (
        match typ with
        | Opal_ir.Slice (_, element) -> (
            let slice = load_value st typ pointer in
            match slice_element st slice position element with
            | None -> None
            | Some element_name -> walk element_name element rest)
        | _ -> (
            match element_of st ~base:(Some pointer) ~array_type:typ position with
            | None -> None
            | Some element_name ->
                let element =
                  match typ with Opal_ir.Array (_, element) -> element | other -> other
                in
                walk element_name element rest))
  in
  let root_type = Hashtbl.find st.local_types id in
  if root_type = Opal_ir.Void then None else walk (State.slot_of st id) root_type steps

and prepare_path st (path : Opal_ir.path_step list) =
  List.map
    (function
      | Opal_ir.Path_field index -> `Field index
      | Opal_ir.Path_index position -> `Index (value_of (expression st position))
      | Opal_ir.Path_deref -> `Deref)
    path

(* Builds the array [e] directly in the storage at [dest]. Other expressions are copied. *)
and array_into st (e : Opal_ir.expression) dest =
  let typ = Opal_ir.expression_type e in
  let array_type = llvm_type st.target typ in
  match e with
  | Opal_ir.Array_construct { elements; typ = Opal_ir.Array (_, element_type); _ } ->
      (* Left to right; every element is evaluated before any is stored, as a whole literal
         such as [[a[1], a[0]]] may read the array it replaces. *)
      let values = List.map (fun element -> expression st element) elements in
      List.iteri
        (fun index value ->
          match value with
          | Some value when element_type <> Opal_ir.Void ->
              let pointer = State.fresh st in
              instruction st.out "%s = getelementptr %s, ptr %s, i32 0, i32 %d" pointer array_type
                dest index;
              store_value st element_type value pointer
          | _ -> ())
        values
  | Opal_ir.Array_repeat { element; count; typ = Opal_ir.Array (_, element_type); _ } -> (
      let value = expression st element in
      match value with
      | Some value when count > 0 && element_type <> Opal_ir.Void ->
          let zero = value.name = "0" || value.name = "false" in
          if zero then
            instruction st.out "call void @llvm.memset.p0.i64(ptr %s, i8 0, i64 %s, i1 false)" dest
              (size_of st typ)
          else begin
            let before = st.current_block in
            let head = State.fresh_block st "opal.fill.head." in
            let body = State.fresh_block st "opal.fill.body." in
            let exit = State.fresh_block st "opal.fill.exit." in
            branch st.out head;
            label st.out head;
            st.current_block <- head;
            let position = State.fresh st and next = State.fresh st in
            phi st.out ~dst:position "i64" [ ("0", before); (next, body) ];
            let more = State.fresh st in
            compare_integers st.out ~dst:more "ult" "i64" position (string_of_int count);
            conditional_branch st.out more body exit;
            label st.out body;
            st.current_block <- body;
            let pointer = State.fresh st in
            instruction st.out "%s = getelementptr %s, ptr %s, i32 0, i64 %s" pointer array_type
              dest position;
            store_value st element_type value pointer;
            instruction st.out "%s = add i64 %s, 1" next position;
            branch st.out head;
            label st.out exit;
            st.current_block <- exit
          end
      | _ -> ())
  | _ -> (
      match expression st e with
      | Some source -> copy_value st typ ~dst:dest ~src:source.name
      | None -> ())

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
  let external_call = match target_fn with Some fn -> fn.is_external | None -> false in
  let symbol name = if external_call then "@" ^ name else symbol name in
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
        let value =
          match (value, target_fn) with
          | Some rendered, Some fn when external_call && index < List.length fn.parameters -> (
              (* The C ABI wants small integers extended by the caller. *)
              match String.index_opt rendered ' ' with
              | Some cut ->
                  let attribute = extension_attribute (List.nth fn.parameters index).typ in
                  Some
                    (String.sub rendered 0 cut ^ attribute
                    ^ String.sub rendered cut (String.length rendered - cut))
              | None -> Some rendered)
          | _ -> value
        in
        let remaining = render_arguments (index + 1) rest in
        match value with Some value -> value :: remaining | None -> remaining)
  in
  let arguments = render_arguments 0 arguments in
  if typ = Opal_ir.Void then begin
    instruction st.out "call void %s(%s)" (symbol callee) (String.concat ", " arguments);
    None
  end
  else if is_array typ then begin
    (* An array result is written by the callee into storage the caller provides. *)
    let slot =
      State.entry_alloca st ~llvm_type:(llvm_type st.target typ)
        ~alignment:(alignment st.target typ)
    in
    instruction st.out "call void %s(%s)" (symbol callee)
      (String.concat ", " (("ptr " ^ slot) :: arguments));
    Some (operand "ptr" slot)
  end
  else begin
    let dst = State.fresh st in
    instruction st.out "%s = call%s %s %s(%s)" dst
      (if external_call then extension_attribute typ else "")
      (llvm_type st.target typ) (symbol callee) (String.concat ", " arguments);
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
    phi st.out ~dst (operand_type st c.typ) (List.rev !incoming);
    Some (operand (operand_type st c.typ) dst)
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
      phi out ~dst (operand_type st l.result_type) (List.rev context.incoming);
      Some (operand (operand_type st l.result_type) dst)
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
            if is_array (Opal_ir.expression_type value) then begin
              (* The caller's result storage is the first parameter. *)
              (match rendered with
              | Some source ->
                  copy_value st (Opal_ir.expression_type value) ~dst:"%opal.ret" ~src:source.name
              | None -> ());
              instruction st.out "ret void"
            end
            else instruction st.out "ret %s" (match rendered with Some r -> render r | None -> ""));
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
          if is_array typ then array_into st value (local_slot id)
          else begin
            let rendered = expression st value in
            if typ <> Opal_ir.Void && not st.terminated then
              store st.out (llvm_type st.target typ) (value_of rendered).name (local_slot id)
          end)
        initial_value;
      statements st rest
  | Opal_ir.Assign_local { id; operator; value; typ; path; _ } :: rest ->
      (* The target's index operands run first, then the value; the bounds check and the write
         come last, and a compound operator reads the element once. *)
      let steps = prepare_path st path in
      let rendered = expression st value in
      (match (path_address st id steps, rendered) with
      | Some pointer, Some rhs when typ <> Opal_ir.Void ->
          let llvm = llvm_type st.target typ in
          let computed : operand =
            match operator with
            | Opal_ir.Set -> rhs
            | _ ->
                let current = State.fresh st in
                load st.out ~dst:current llvm pointer;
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
                Opal_llvm_arith.binary st ~operator:binary_operator ~typ ~left_type:typ
                  ~right_type:(Opal_ir.expression_type value) (operand llvm current) rhs
          in
          store_value st typ computed pointer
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

(* Traps before the body runs when the estimated stack use would pass the stack limit. *)
let stack_guard (st : State.t) use =
  let ty = Printf.sprintf "i%d" (Opal_target.pointer_bits st.target) in
  let id = State.fresh st in
  Printf.bprintf st.out
    "  %s.sp = call ptr @llvm.frameaddress.p0(i32 0)\n\
    \  %s.sp.int = ptrtoint ptr %s.sp to %s\n\
    \  %s.low = load %s, ptr @opal.stack.low\n\
    \  %s.need = add %s %s.low, %d\n\
    \  %s.over = icmp ult %s %s.sp.int, %s.need\n\
    \  br i1 %s.over, label %%%s.overflow, label %%%s.fits\n\
     %s.overflow:\n\
    \  call void @llvm.trap()\n\
    \  unreachable\n\
     %s.fits:\n"
    id id id ty id ty id ty id use id ty id id id
    (String.sub id 1 (String.length id - 1))
    (String.sub id 1 (String.length id - 1))
    (String.sub id 1 (String.length id - 1))
    (String.sub id 1 (String.length id - 1));
  st.current_block <- String.sub id 1 (String.length id - 1) ^ ".fits"

let declare_external (st : State.t) (fn : Opal_ir.function_) =
  let parameters =
    fn.parameters
    |> List.filter (fun (p : Opal_ir.parameter) -> p.typ <> Opal_ir.Void)
    |> List.map (fun (p : Opal_ir.parameter) ->
        llvm_type st.target p.typ ^ extension_attribute p.typ)
    |> String.concat ", "
  in
  Printf.bprintf st.out "declare%s %s @%s(%s)\n" (extension_attribute fn.result)
    (llvm_type st.target fn.result) fn.name parameters

let emit_function ?(guards = Hashtbl.create 1) (st : State.t) (fn : Opal_ir.function_) =
  State.start_function st;
  List.iter
    (fun (parameter : Opal_ir.parameter) ->
      if parameter.mutable_parameter then begin
        Hashtbl.replace st.local_slots parameter.local_id (argument_name parameter.name ^ ".addr");
        Hashtbl.replace st.local_types parameter.local_id parameter.typ
      end)
    fn.parameters;
  let parameters =
    fn.parameters
    |> List.filter (fun (p : Opal_ir.parameter) -> p.typ <> Opal_ir.Void)
    |> List.map (fun (p : Opal_ir.parameter) ->
        if p.mutable_parameter then "ptr " ^ argument_name p.name ^ ".addr"
        else operand_type st p.typ ^ " " ^ argument_name p.name)
    |> String.concat ", "
  in
  (* An array result is written through a leading pointer parameter. *)
  let parameters =
    if is_array fn.result then
      if parameters = "" then "ptr %opal.ret" else "ptr %opal.ret, " ^ parameters
    else parameters
  in
  Printf.bprintf st.out "define %s %s(%s) {\nentry:\n"
    (if is_array fn.result then "void" else llvm_type st.target fn.result)
    (symbol fn.name) parameters;
  allocate_locals st fn;
  List.iter
    (fun (parameter : Opal_ir.parameter) ->
      match parameter.typ with
      | _
        when parameter.owned_parameter
             || (match parameter.typ with Opal_ir.Slice _ | Opal_ir.View _ -> true | _ -> false)
                && not parameter.mutable_parameter ->
          let slot = local_slot parameter.local_id in
          Hashtbl.replace st.local_slots parameter.local_id slot;
          Hashtbl.replace st.local_types parameter.local_id parameter.typ;
          let llvm = llvm_type st.target parameter.typ in
          instruction st.out "%s = alloca %s, align %d" slot llvm
            (alignment st.target parameter.typ);
          store st.out llvm (argument_name parameter.name) slot
      | _ -> ())
    fn.parameters;
  let entry_end = Buffer.length st.out in
  (match Hashtbl.find_opt guards fn.name with Some use -> stack_guard st use | None -> ());
  statements st fn.body;
  if not st.terminated then
    instruction st.out (if fn.result = Opal_ir.Void then "ret void" else "unreachable");
  Buffer.add_string st.out "}\n\n";
  (* Spilled aggregates are allocated in the entry block, after the locals. *)
  if Buffer.length st.entry_allocas > 0 then begin
    let tail = Buffer.sub st.out entry_end (Buffer.length st.out - entry_end) in
    Buffer.truncate st.out entry_end;
    Buffer.add_buffer st.out st.entry_allocas;
    Buffer.add_string st.out tail
  end

let uses_for_loop module_ =
  Opal_ir_walk.exists_in_module
    ~expression:(function
      | Opal_ir.Loop_expression { kind = Opal_ir.For_loop _; _ } -> true | _ -> false)
    ~statement:(function Opal_ir.Loop { kind = Opal_ir.For_loop _; _ } -> true | _ -> false)
    module_

let uses_hardware module_ =
  Opal_ir_walk.exists_in_module
    ~expression:(function Opal_ir.Hardware_op { op = Opal_ir.Mmio_map; _ } -> true | _ -> false)
    module_

let uses_str_compare module_ =
  Opal_ir_walk.exists_in_module
    ~expression:(function
      | Opal_ir.Binary { left; _ } -> Opal_ir.expression_type left = Opal_ir.Str | _ -> false)
    module_

let uses_char_at module_ =
  Opal_ir_walk.exists_in_module
    ~expression:(function Opal_ir.String_op { op = Opal_ir.Str_char_at; _ } -> true | _ -> false)
    module_

let uses_region module_ =
  Opal_ir_walk.exists_in_module
    ~expression:(function
      | Opal_ir.Region_op _ | Opal_ir.String_op { op = Opal_ir.Str_concat; _ } -> true | _ -> false)
    ~statement:(fun _ -> false)
    module_

let uses_array_index module_ =
  Opal_ir_walk.exists_in_module
    ~expression:(function Opal_ir.Array_index _ | Opal_ir.Slice_make _ -> true | _ -> false)
    ~statement:(function
      | Opal_ir.Assign_local { path; _ } ->
          List.exists
            (function
              | Opal_ir.Path_index _ -> true | Opal_ir.Path_field _ | Opal_ir.Path_deref -> false)
            path
      | _ -> false)
    module_

let emit_for_target ?(runtime_checks = true) ?(windows = false) target (module_ : Opal_ir.module_) =
  match Opal_ir.verify ~pointer_bits:(Opal_target.pointer_bits target) module_ with
  | Error errors -> Error (String.concat "; " errors)
  | Ok () when target <> Opal_target.Hosted && Opal_llvm_debug.uses_any module_ ->
      Error "debug I/O intrinsics are available only for hosted targets"
  | Ok () ->
      let debug_formats = Opal_llvm_runtime.create_debug_formats () in
      Opal_llvm_debug.register_formats debug_formats module_;
      let st = State.create ~target ~runtime_checks ~functions:module_ ~debug_formats in
      let out = st.out in
      let guards = Opal_stack_guard.analyze ~bits:(Opal_target.pointer_bits target) module_ in
      let guarded = Hashtbl.length guards > 0 in
      let has_debug_read = Opal_llvm_debug.uses_read module_ in
      Buffer.add_string out Opal_llvm_runtime.header;
      Buffer.add_string out (Opal_llvm_runtime.target_preamble target);
      if
        runtime_checks || uses_for_loop module_ || has_debug_read || uses_array_index module_
        || uses_region module_ || guarded || uses_hardware module_ || uses_str_compare module_
      then Buffer.add_string out Opal_llvm_runtime.trap_declaration;
      if has_debug_read then begin
        Buffer.add_string out Opal_llvm_runtime.debug_read_declarations;
        Buffer.add_string out Opal_llvm_runtime.debug_read_function
      end;
      Buffer.add_string out Opal_llvm_runtime.memory_declarations;
      if uses_str_compare module_ then
        Buffer.add_string out
          (Opal_llvm_runtime.str_compare ~bits:(Opal_target.pointer_bits target));
      if uses_char_at module_ then Buffer.add_string out Opal_llvm_runtime.str_char_at;
      if uses_region module_ then begin
        Buffer.add_string out "declare { i32, i1 } @llvm.umul.with.overflow.i32(i32, i32)\n";
        Buffer.add_string out "declare { i64, i1 } @llvm.umul.with.overflow.i64(i64, i64)\n";
        Buffer.add_string out
          (Opal_llvm_runtime.region_runtime ~bits:(Opal_target.pointer_bits target)
             ~hosted:(target = Opal_target.Hosted))
      end;
      Buffer.add_string out (Opal_llvm_runtime.saturating_conversion_declarations ());
      if Opal_llvm_runtime.debug_formats_used debug_formats then begin
        Buffer.add_string out Opal_llvm_runtime.debug_print_declaration;
        Buffer.add_string out (Opal_llvm_runtime.debug_format_constants debug_formats);
        Buffer.add_string out Opal_llvm_runtime.debug_boolean_strings
      end;
      if guarded then
        Buffer.add_string out
          (Opal_llvm_runtime.stack_declarations ~bits:(Opal_target.pointer_bits target));
      List.iter
        (fun (fn : Opal_ir.function_) -> if fn.is_external then declare_external st fn)
        module_;
      List.iter
        (fun (fn : Opal_ir.function_) -> if not fn.is_external then emit_function ~guards st fn)
        module_;
      Buffer.add_buffer out st.globals;
      let entry = Opal_llvm_runtime.entry_points target in
      Buffer.add_string out
        (if guarded then Opal_llvm_runtime.with_stack_limit ~windows target entry else entry);
      Ok (Buffer.contents out)

let emit module_ = emit_for_target Opal_target.Hosted module_

let backend_for ?(runtime_checks = true) ?(windows = false) target =
  {
    Opal_backend.name = "llvm-" ^ Opal_target.to_string target;
    emit =
      (fun module_ ->
        match emit_for_target ~runtime_checks ~windows target module_ with
        | Ok text -> Ok (Opal_backend.Llvm_ir text)
        | Error message -> Error message);
  }

let backend = backend_for Opal_target.Hosted
