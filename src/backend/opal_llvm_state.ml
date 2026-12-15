(* Mutable state shared by the emitters while one module is generated. *)

type loop_context = {
  continue_label : string;
  exit_label : string;
  mutable incoming : (string * string) list; (* [break give] values and their blocks, newest first *)
}

type t = {
  target : Opal_target.t;
  runtime_checks : bool;
  functions : Opal_ir.function_ list;
  out : Buffer.t;
  globals : Buffer.t; (* constant data that slices of constants point into *)
  mutable global_count : int;
  debug_formats : Opal_llvm_runtime.debug_formats;
  local_slots : (int, string) Hashtbl.t;
  local_types : (int, Opal_ir.value_type) Hashtbl.t;
  entry_allocas : Buffer.t; (* temporaries that must live in the entry block *)
  loops : (int, loop_context) Hashtbl.t;
  mutable current_block : string;
  mutable block_id : int;
  mutable temp : int;
  mutable terminated : bool;
}

let create ~target ~runtime_checks ~functions ~debug_formats =
  {
    target;
    runtime_checks;
    functions;
    out = Buffer.create 1024;
    globals = Buffer.create 64;
    global_count = 0;
    debug_formats;
    local_slots = Hashtbl.create 32;
    local_types = Hashtbl.create 32;
    entry_allocas = Buffer.create 64;
    loops = Hashtbl.create 16;
    current_block = "entry";
    block_id = 0;
    temp = 0;
    terminated = false;
  }

(* Resets the per-function counters before emitting the next function. *)
let start_function st =
  st.current_block <- "entry";
  st.block_id <- 0;
  st.temp <- 0;
  st.terminated <- false;
  Hashtbl.clear st.local_slots;
  Hashtbl.clear st.local_types;
  Buffer.clear st.entry_allocas

let fresh st =
  let id = st.temp in
  st.temp <- id + 1;
  Opal_llvm_text.temporary id

let fresh_block st prefix =
  let id = st.block_id in
  st.block_id <- id + 1;
  prefix ^ string_of_int id

let slot_of st id =
  Option.value ~default:(Opal_llvm_text.local_slot id) (Hashtbl.find_opt st.local_slots id)

(* Branches to a trapping block when [condition] holds, then continues in a new block. *)
let trap_if_required st condition =
  let trap = fresh_block st "opal.trap." in
  let continue = fresh_block st "opal.cont." in
  Printf.bprintf st.out
    "  br i1 %s, label %%%s, label %%%s\n%s:\n  call void @llvm.trap()\n  unreachable\n%s:\n"
    condition trap continue trap continue;
  st.current_block <- continue

(* Runtime checks (overflow, division by zero, oversized shifts) disappear with --no-runtime-checks. *)
let trap_if st condition = if st.runtime_checks then trap_if_required st condition

(* A stack temporary for aggregates that are spilled to memory; it is allocated in the entry
   block so that a loop does not grow the stack. *)
let entry_alloca st ~llvm_type ~alignment =
  let id = st.temp in
  st.temp <- id + 1;
  let slot = Printf.sprintf "%%opal.spill.%d" id in
  Printf.bprintf st.entry_allocas "  %s = alloca %s, align %d\n" slot llvm_type alignment;
  slot
