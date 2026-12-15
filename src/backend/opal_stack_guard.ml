(* Static stack-use estimate and the choice of which functions need a runtime stack guard.

   A function is guarded when it is recursive, or when the stack its own frame and its unguarded
   callees can use exceeds [free_headroom]. A guarded function traps, before running, when the
   stack pointer minus its estimated use would pass the stack limit. Every other function is
   covered by the guard of some caller, or fits in [free_headroom] by itself, which is how the
   guard is eliminated statically. Guarded callees check their own entry, so they add nothing to
   their callers' estimate. *)

let free_headroom = 4096

(* Fixed slack of a frame: saved registers, the return address and the runtime helpers a function
   may call. *)
let frame_slack = 512

(* Size and alignment of a value in memory, with the padding of a struct-like layout. *)
let rec layout ~bits (typ : Opal_ir.value_type) =
  let pointer = bits / 8 in
  match typ with
  | Opal_ir.Signed n | Opal_ir.Unsigned n ->
      let bytes = max 1 (n / 8) in
      (bytes, min bytes 16)
  | Isize | Usize | Region | View _ | Mmio _ | Raw_pointer _ -> (pointer, pointer)
  | F32 -> (4, 4)
  | F64 -> (8, 8)
  | Bool -> (1, 1)
  | Char -> (4, 4)
  | Void -> (0, 1)
  | Tuple elements ->
      let align = List.fold_left (fun a e -> max a (snd (layout ~bits e))) 1 elements in
      let total =
        List.fold_left
          (fun offset e ->
            let size, alignment = layout ~bits e in
            ((offset + alignment - 1) / alignment * alignment) + size)
          0 elements
      in
      ((total + align - 1) / align * align, align)
  | Array (n, element) ->
      let size, alignment = layout ~bits element in
      (n * size, alignment)
  | Slice _ | Str -> (2 * pointer, pointer)

let size ~bits typ = fst (layout ~bits typ)

(* An upper bound of a frame, assuming the worst code generator: every value of every
   expression gets its own slot (unoptimised code), arrays produced by expressions get a
   temporary, and the outgoing arguments of the largest call sit on the stack. Locals and
   parameters count twice (the variable and its spill). *)
let frame ~bits (fn : Opal_ir.function_) =
  let locals = Hashtbl.create 16 in
  let nodes = ref 0 and temporaries = ref 0 and outgoing = ref 0 in
  Opal_ir_walk.iter_function fn
    ~expression:(fun e ->
      incr nodes;
      (match e with
      | Opal_ir.Loop_expression { kind = Opal_ir.For_loop range; _ } when range.item_id >= 0 ->
          Hashtbl.replace locals range.item_id range.item_type
      | Opal_ir.Call { arguments; _ } ->
          let bytes =
            List.fold_left
              (fun sum (a : Opal_ir.call_argument) ->
                sum + max (bits / 8) (size ~bits (Opal_ir.expression_type a.value)))
              0 arguments
          in
          outgoing := max !outgoing bytes
      | _ -> ());
      match Opal_ir.expression_type e with
      | Opal_ir.Array _ as array -> temporaries := !temporaries + size ~bits array
      | _ -> ())
    ~statement:(function
      | Opal_ir.Define_local { id; typ; _ } -> Hashtbl.replace locals id typ | _ -> ());
  let total = Hashtbl.fold (fun _ typ sum -> sum + size ~bits typ) locals 0 in
  let total =
    List.fold_left (fun sum (p : Opal_ir.parameter) -> sum + size ~bits p.typ) total fn.parameters
  in
  frame_slack + (2 * total) + !temporaries + !outgoing + (!nodes * 2 * (bits / 8))

let callees (fn : Opal_ir.function_) =
  let names = Hashtbl.create 8 in
  Opal_ir_walk.iter_function fn
    ~expression:(function Opal_ir.Call { callee; _ } -> Hashtbl.replace names callee () | _ -> ())
    ~statement:(fun _ -> ());
  Hashtbl.fold (fun name () all -> name :: all) names []

(* Maps each function name to [Some estimate] when it needs a guard checking that many bytes. *)
let analyze ~bits (module_ : Opal_ir.module_) : (string, int) Hashtbl.t =
  let functions = Hashtbl.create 16 in
  List.iter (fun (fn : Opal_ir.function_) -> Hashtbl.replace functions fn.name fn) module_;
  let edges = Hashtbl.create 16 in
  List.iter
    (fun (fn : Opal_ir.function_) ->
      Hashtbl.replace edges fn.name (List.filter (Hashtbl.mem functions) (callees fn)))
    module_;
  (* A function is recursive when it can reach itself. *)
  let recursive name =
    let seen = Hashtbl.create 16 in
    let rec reach current =
      List.exists
        (fun next ->
          next = name
          || (not (Hashtbl.mem seen next))
             && begin
               Hashtbl.replace seen next ();
               reach next
             end)
        (Hashtbl.find edges current)
    in
    reach name
  in
  let guarded = Hashtbl.create 16 in
  let chain = Hashtbl.create 16 in
  let rec estimate name =
    match Hashtbl.find_opt chain name with
    | Some value -> value
    | None ->
        let fn = Hashtbl.find functions name in
        let is_recursive = recursive name in
        (* Recursive functions are marked first so cycles terminate. *)
        if is_recursive then Hashtbl.replace guarded name 0;
        let below =
          List.fold_left
            (fun best callee ->
              if recursive callee then best
              else
                let value = estimate callee in
                if Hashtbl.mem guarded callee then best else max best value)
            0 (Hashtbl.find edges name)
        in
        let value = frame ~bits fn + below in
        if is_recursive || value > free_headroom then Hashtbl.replace guarded name value;
        Hashtbl.replace chain name value;
        value
  in
  List.iter (fun (fn : Opal_ir.function_) -> ignore (estimate fn.name)) module_;
  guarded
