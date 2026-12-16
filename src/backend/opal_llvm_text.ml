(* The textual form of LLVM IR used by the backend. Every spelling of an LLVM
   type, name or instruction lives here or in [Opal_llvm_runtime], so the rest of
   the backend never splices raw LLVM syntax out of other strings. *)

(* A typed LLVM value such as [{ ty = "i32"; name = "%opal.tmp.3" }]. *)
type operand = { ty : string; name : string }

let operand ty name = { ty; name }
let render { ty; name } = ty ^ " " ^ name

(* A void element of a tuple takes no storage, so only the other elements become LLVM fields. *)
let rec llvm_type target = function
  | Opal_ir.Signed n | Opal_ir.Unsigned n -> "i" ^ string_of_int n
  | Opal_ir.Isize | Opal_ir.Usize -> "i" ^ string_of_int (Opal_target.pointer_bits target)
  | Opal_ir.F32 -> "float"
  | Opal_ir.F64 -> "double"
  | Opal_ir.Bool -> "i1"
  | Opal_ir.Char -> "i32"
  | Opal_ir.Void -> "void"
  | Opal_ir.Opaque _ -> "{}"
  | Opal_ir.Tuple elements ->
      let fields =
        List.filter_map
          (fun element -> if element = Opal_ir.Void then None else Some (llvm_type target element))
          elements
      in
      if fields = [] then "{}" else "{ " ^ String.concat ", " fields ^ " }"
  | Opal_ir.Array (length, Opal_ir.Void) ->
      ignore length;
      "[0 x i8]"
  | Opal_ir.Array (length, element) -> Printf.sprintf "[%d x %s]" length (llvm_type target element)
  | Opal_ir.Slice _ | Opal_ir.Str -> Printf.sprintf "{ ptr, i%d }" (Opal_target.pointer_bits target)
  | Opal_ir.View _ | Opal_ir.Region | Opal_ir.Mmio _ | Opal_ir.Raw_pointer _ -> "ptr"
  | Opal_ir.Overlay _ as overlay when Opal_ir.niche_of overlay <> None -> (
      match Opal_ir.niche_of overlay with Some (_, _, Opal_ir.Bool) -> "i8" | _ -> "ptr")
  | Opal_ir.Overlay (tag, variants) ->
      let align, size = overlay_blob target variants in
      Printf.sprintf "{ %s, [%d x i%d] }" (llvm_type target tag) (size / align) (align * 8)

(* The alignment and size, in bytes, of the blob the variants of a data enum share. *)
and overlay_blob target variants =
  Opal_ir.overlay_blob ~bits:(Opal_target.pointer_bits target) variants

let tuple_elements = function Opal_ir.Tuple elements -> elements | _ -> []

(* The LLVM field that holds tuple element [index], or [None] for a void element. *)
let field_index elements index =
  if List.nth elements index = Opal_ir.Void then None
  else
    let before = List.filteri (fun i element -> i < index && element <> Opal_ir.Void) elements in
    Some (List.length before)

let type_width target = function
  | Opal_ir.Signed n | Opal_ir.Unsigned n -> n
  | Opal_ir.Isize | Opal_ir.Usize -> Opal_target.pointer_bits target
  | Opal_ir.F32 -> 32
  | Opal_ir.F64 -> 64
  | Opal_ir.Bool -> 1
  | Opal_ir.Char -> 32
  | Opal_ir.Void | Opal_ir.Opaque _ -> 0
  | Opal_ir.Tuple _ | Opal_ir.Overlay _ | Opal_ir.Array _ | Opal_ir.Slice _ | Opal_ir.Str
  | Opal_ir.View _ | Opal_ir.Region | Opal_ir.Mmio _ | Opal_ir.Raw_pointer _ ->
      0

let integer_type = function
  | Opal_ir.Signed _ | Opal_ir.Unsigned _ | Opal_ir.Isize | Opal_ir.Usize -> true
  | _ -> false

let float_type = function Opal_ir.F32 | Opal_ir.F64 -> true | _ -> false
let signed_type = function Opal_ir.Signed _ | Opal_ir.Isize -> true | _ -> false

(* Storage alignment of a local slot, in bytes. *)
let rec alignment target = function
  | Opal_ir.Signed n | Opal_ir.Unsigned n -> max 1 (n / 8)
  | Opal_ir.Isize | Opal_ir.Usize -> Opal_target.pointer_bits target / 8
  | Opal_ir.Bool -> 1
  | Opal_ir.Char | Opal_ir.F32 -> 4
  | Opal_ir.F64 -> 8
  | Opal_ir.Void | Opal_ir.Opaque _ -> 1
  | Opal_ir.Tuple elements ->
      List.fold_left (fun widest element -> max widest (alignment target element)) 1 elements
  | Opal_ir.Array (_, element) -> alignment target element
  | Opal_ir.Overlay _ as overlay when Opal_ir.niche_of overlay <> None -> (
      match Opal_ir.niche_of overlay with
      | Some (_, _, Opal_ir.Bool) -> 1
      | _ -> Opal_target.pointer_bits target / 8)
  | Opal_ir.Overlay (tag, variants) ->
      max (alignment target tag) (fst (overlay_blob target variants))
  | Opal_ir.Slice _ | Opal_ir.Str | Opal_ir.View _ | Opal_ir.Region | Opal_ir.Mmio _
  | Opal_ir.Raw_pointer _ ->
      Opal_target.pointer_bits target / 8

(* Doubles the width of an integer type, for overflow checks done in a wider type. *)
let wide_integer_type bits = "i" ^ string_of_int (bits * 2)
let symbol name = if name = "main" then "@opal_main" else "@opal.fn." ^ name
let argument_name name = "%opal.arg." ^ name
let local_slot id = Printf.sprintf "%%opal.local.%d" id
let temporary id = "%opal.tmp." ^ string_of_int id

let float_constant typ spelling =
  if typ = Opal_ir.F32 then Opal_float.llvm_constant_f32 spelling
  else Opal_float.llvm_constant_f64 spelling

(* LLVM [c"..."] escaping: every byte as a two-digit hexadecimal escape. *)
let c_string text =
  let b = Buffer.create (String.length text * 3) in
  String.iter (fun c -> Buffer.add_string b (Printf.sprintf "\\%02X" (Char.code c))) text;
  Buffer.contents b

(* ---- instruction and label printers ---- *)

let instruction buffer fmt =
  Printf.ksprintf (fun text -> Buffer.add_string buffer ("  " ^ text ^ "\n")) fmt

let label buffer name = Buffer.add_string buffer (name ^ ":\n")
let branch buffer target = instruction buffer "br label %%%s" target

let conditional_branch buffer condition yes no =
  instruction buffer "br i1 %s, label %%%s, label %%%s" condition yes no

let cast buffer ~dst opcode (source : operand) to_type =
  instruction buffer "%s = %s %s %s to %s" dst opcode source.ty source.name to_type

let compare_integers buffer ~dst predicate ty left right =
  instruction buffer "%s = icmp %s %s %s, %s" dst predicate ty left right

let compare_floats buffer ~dst predicate ty left right =
  instruction buffer "%s = fcmp %s %s %s, %s" dst predicate ty left right

let select buffer ~dst condition ty yes no =
  instruction buffer "%s = select i1 %s, %s %s, %s %s" dst condition ty yes ty no

let phi buffer ~dst ty incoming =
  let incoming =
    List.map (fun (value, block) -> Printf.sprintf "[ %s, %%%s ]" value block) incoming
  in
  instruction buffer "%s = phi %s %s" dst ty (String.concat ", " incoming)

let load buffer ~dst ty slot = instruction buffer "%s = load %s, ptr %s" dst ty slot
let store buffer ty value slot = instruction buffer "store %s %s, ptr %s" ty value slot

let extract_value buffer ~dst (aggregate : operand) index =
  instruction buffer "%s = extractvalue %s %s, %d" dst aggregate.ty aggregate.name index

let insert_value buffer ~dst (aggregate : operand) (element : operand) index =
  instruction buffer "%s = insertvalue %s %s, %s %s, %d" dst aggregate.ty aggregate.name element.ty
    element.name index

let element_pointer buffer ~dst aggregate_type slot indices =
  instruction buffer "%s = getelementptr %s, ptr %s, i32 0%s" dst aggregate_type slot
    (String.concat "" (List.map (fun index -> ", i32 " ^ string_of_int index) indices))
