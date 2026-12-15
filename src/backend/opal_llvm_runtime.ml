(* Static LLVM text: file preamble, runtime support routines and per-target entry
   points. Opal emits LLVM's textual IR and relies on the opaque-pointer syntax
   ([ptr]) and the saturating conversion intrinsics, so it needs LLVM 17 or newer
   (Apple clang 16 or newer). *)

let minimum_llvm_major = 17
let minimum_apple_clang_major = 16

let header =
  "; Opal LLVM backend output\n\
   ; Floating operations stay separate: no fast-math or contract flags are emitted.\n"

(* The target triple of bare-metal profiles. Hosted code leaves it out and takes
   the triple of the clang that builds it. *)
let target_preamble = function
  | Opal_target.Hosted -> ""
  | Opal_target.X86_qemu_multiboot -> "target triple = \"i686-unknown-none-elf\"\n"
  | Opal_target.X86_64_qemu_uefi ->
      "target triple = \"x86_64-pc-windows-msvc\"\n@_fltused = global i32 0\n"
  | Opal_target.Riscv32_qemu_virt -> "target triple = \"riscv32-unknown-none-elf\"\n"
  | Opal_target.Riscv64_qemu_virt -> "target triple = \"riscv64-unknown-none-elf\"\n"
  | Opal_target.Armv7_qemu_virt -> "target triple = \"armv7a-none-eabi\"\n"
  | Opal_target.Aarch64_qemu_virt -> "target triple = \"aarch64-unknown-none-elf\"\n"

(* Byte-wise lexicographic comparison of two texts: -1, 0 or 1. *)
let str_compare ~bits =
  Printf.sprintf
    "define internal i32 @opal.str.compare(ptr %%a, i%d %%alen, ptr %%b, i%d %%blen) {\n\
     entry:\n\
    \  %%shorter = icmp ult i%d %%alen, %%blen\n\
    \  %%min = select i1 %%shorter, i%d %%alen, i%d %%blen\n\
    \  br label %%head\n\
     head:\n\
    \  %%i = phi i%d [ 0, %%entry ], [ %%next, %%step ]\n\
    \  %%more = icmp ult i%d %%i, %%min\n\
    \  br i1 %%more, label %%body, label %%tail\n\
     body:\n\
    \  %%pa = getelementptr i8, ptr %%a, i%d %%i\n\
    \  %%pb = getelementptr i8, ptr %%b, i%d %%i\n\
    \  %%ca = load i8, ptr %%pa\n\
    \  %%cb = load i8, ptr %%pb\n\
    \  %%differ = icmp ne i8 %%ca, %%cb\n\
    \  br i1 %%differ, label %%decide, label %%step\n\
     step:\n\
    \  %%next = add i%d %%i, 1\n\
    \  br label %%head\n\
     decide:\n\
    \  %%below = icmp ult i8 %%ca, %%cb\n\
    \  %%order = select i1 %%below, i32 -1, i32 1\n\
    \  ret i32 %%order\n\
     tail:\n\
    \  %%less = icmp ult i%d %%alen, %%blen\n\
    \  %%greater = icmp ugt i%d %%alen, %%blen\n\
    \  %%first = select i1 %%less, i32 -1, i32 0\n\
    \  %%last = select i1 %%greater, i32 1, i32 %%first\n\
    \  ret i32 %%last\n\
     }\n"
    bits bits bits bits bits bits bits bits bits bits bits bits

(* Decodes the scalar that starts at byte [i] of a valid UTF-8 text. *)
let str_char_at =
  "define internal i32 @opal.str.char_at(ptr %s, i64 %i) {\n\
   entry:\n\
  \  %p0 = getelementptr i8, ptr %s, i64 %i\n\
  \  %b0 = load i8, ptr %p0\n\
  \  %c0 = zext i8 %b0 to i32\n\
  \  %ascii = icmp ult i32 %c0, 128\n\
  \  br i1 %ascii, label %one, label %multi\n\
   one:\n\
  \  ret i32 %c0\n\
   multi:\n\
  \  %j1 = add i64 %i, 1\n\
  \  %p1 = getelementptr i8, ptr %s, i64 %j1\n\
  \  %b1 = load i8, ptr %p1\n\
  \  %c1 = zext i8 %b1 to i32\n\
  \  %t1 = and i32 %c1, 63\n\
  \  %two = icmp ult i32 %c0, 224\n\
  \  br i1 %two, label %two.b, label %more\n\
   two.b:\n\
  \  %h2 = and i32 %c0, 31\n\
  \  %s2 = shl i32 %h2, 6\n\
  \  %r2 = or i32 %s2, %t1\n\
  \  ret i32 %r2\n\
   more:\n\
  \  %j2 = add i64 %i, 2\n\
  \  %p2 = getelementptr i8, ptr %s, i64 %j2\n\
  \  %b2 = load i8, ptr %p2\n\
  \  %c2 = zext i8 %b2 to i32\n\
  \  %t2 = and i32 %c2, 63\n\
  \  %three = icmp ult i32 %c0, 240\n\
  \  br i1 %three, label %three.b, label %four.b\n\
   three.b:\n\
  \  %h3 = and i32 %c0, 15\n\
  \  %s3 = shl i32 %h3, 12\n\
  \  %m3 = shl i32 %t1, 6\n\
  \  %a3 = or i32 %s3, %m3\n\
  \  %r3 = or i32 %a3, %t2\n\
  \  ret i32 %r3\n\
   four.b:\n\
  \  %j3 = add i64 %i, 3\n\
  \  %p3 = getelementptr i8, ptr %s, i64 %j3\n\
  \  %b3 = load i8, ptr %p3\n\
  \  %c3 = zext i8 %b3 to i32\n\
  \  %t3 = and i32 %c3, 63\n\
  \  %h4 = and i32 %c0, 7\n\
  \  %s4 = shl i32 %h4, 18\n\
  \  %m4 = shl i32 %t1, 12\n\
  \  %n4 = shl i32 %t2, 6\n\
  \  %a4 = or i32 %s4, %m4\n\
  \  %b4 = or i32 %a4, %n4\n\
  \  %r4 = or i32 %b4, %t3\n\
  \  ret i32 %r4\n\
   }\n"

let trap_declaration = "declare void @llvm.trap()\n"

let memory_declarations =
  "declare void @llvm.memmove.p0.p0.i64(ptr, ptr, i64, i1)\n\
   declare void @llvm.memset.p0.i64(ptr, i8, i64, i1)\n"

(* [debug_read_i32] support: libc declarations followed by the reader itself. *)
let debug_read_declarations =
  "declare i32 @scanf(ptr, ...)\n\
   declare i64 @strtoll(ptr, ptr, i32)\n\
   declare i64 @strlen(ptr)\n\
   @.opal.debug.read.format = private unnamed_addr constant [5 x i8] c\"%12s\\00\", align 1\n"

let debug_read_function =
  "define internal i32 @opal.debug.read.i32() {\n\
   entry:\n\
  \  %buf = alloca [13 x i8], align 1\n\
  \  %end.slot = alloca ptr, align 8\n\
  \  %bufptr = getelementptr inbounds [13 x i8], ptr %buf, i64 0, i64 0\n\
  \  store i8 0, ptr %bufptr, align 1\n\
  \  %fmt = getelementptr inbounds [5 x i8], ptr @.opal.debug.read.format, i64 0, i64 0\n\
  \  %count = call i32 (ptr, ...) @scanf(ptr %fmt, ptr %bufptr)\n\
  \  %got = icmp eq i32 %count, 1\n\
  \  %len = call i64 @strlen(ptr %bufptr)\n\
  \  %short = icmp ule i64 %len, 11\n\
  \  %parsed = call i64 @strtoll(ptr %bufptr, ptr %end.slot, i32 10)\n\
  \  %end = load ptr, ptr %end.slot, align 8\n\
  \  %expected.end = getelementptr inbounds i8, ptr %bufptr, i64 %len\n\
  \  %complete = icmp eq ptr %end, %expected.end\n\
  \  %above.min = icmp sge i64 %parsed, -2147483648\n\
  \  %below.max = icmp sle i64 %parsed, 2147483647\n\
  \  %range = and i1 %above.min, %below.max\n\
  \  %parsed.ok = and i1 %short, %complete\n\
  \  %valid = and i1 %got, %parsed.ok\n\
  \  %valid.range = and i1 %valid, %range\n\
  \  br i1 %valid.range, label %read.ok, label %read.error\n\
   read.error:\n\
  \  call void @llvm.trap()\n\
  \  unreachable\n\
   read.ok:\n\
  \  %value = trunc i64 %parsed to i32\n\
  \  ret i32 %value\n\
   }\n"

let debug_print_declaration = "declare i32 @printf(ptr, ...)\n"

let debug_boolean_strings =
  "@.opal.debug.true = private unnamed_addr constant [5 x i8] c\"\\74\\72\\75\\65\\00\", align 1\n\
   @.opal.debug.false = private unnamed_addr constant [6 x i8] c\"\\66\\61\\6C\\73\\65\\00\", \
   align 1\n"

(* Saturating float-to-integer conversions are called through LLVM intrinsics. *)
let saturating_conversion_declarations () =
  let buffer = Buffer.create 4096 in
  List.iter
    (fun width ->
      List.iter
        (fun suffix ->
          let typ = "i" ^ string_of_int width in
          let source = if suffix = "f32" then "float" else "double" in
          Buffer.add_string buffer
            (Printf.sprintf "declare %s @llvm.fptosi.sat.%s.%s(%s)\n" typ typ suffix source);
          Buffer.add_string buffer
            (Printf.sprintf "declare %s @llvm.fptoui.sat.%s.%s(%s)\n" typ typ suffix source))
        [ "f32"; "f64" ])
    [ 8; 16; 32; 64; 128 ];
  Buffer.contents buffer

(* The code that turns [opal_main] into the target's entry point. *)
let entry_points = function
  | Opal_target.Hosted ->
      "define i32 @main() {\n\
       entry:\n\
      \  %opal.exit = call i8 @opal_main()\n\
      \  %opal.exit.wide = zext i8 %opal.exit to i32\n\
      \  ret i32 %opal.exit.wide\n\
       }\n"
  | Opal_target.X86_qemu_multiboot | Opal_target.X86_64_qemu_uefi ->
      "declare void @opal_target_exit(i8) noreturn\n\n\
       define void @opal_entry() noreturn {\n\
       entry:\n\
      \  %opal.exit = call i8 @opal_main()\n\
      \  call void @opal_target_exit(i8 %opal.exit)\n\
      \  unreachable\n\
       }\n"
  | Opal_target.Riscv32_qemu_virt | Opal_target.Riscv64_qemu_virt ->
      "define void @opal_entry() noreturn {\n\
       entry:\n\
      \  %opal.exit = call i8 @opal_main()\n\
      \  call void @opal_target_exit(i8 %opal.exit)\n\
      \  unreachable\n\
       }\n\n\
       define void @opal_target_exit(i8 %opal.code) noreturn {\n\
       entry:\n\
      \  %opal.code.wide = zext i8 %opal.code to i32\n\
      \  %opal.code.shifted = shl i32 %opal.code.wide, 16\n\
      \  %opal.finish.value = or i32 %opal.code.shifted, 21845\n\
      \  store volatile i32 %opal.finish.value, ptr inttoptr (i64 1048576 to ptr), align 4\n\
      \  br label %opal.halt\n\
       opal.halt:\n\
      \  call void asm sideeffect \"wfi\", \"~{memory}\"()\n\
      \  br label %opal.halt\n\
       }\n"
  | Opal_target.Armv7_qemu_virt | Opal_target.Aarch64_qemu_virt ->
      "declare void @opal_target_exit(i8) noreturn\n\n\
       define void @opal_entry() noreturn {\n\
       entry:\n\
      \  %opal.exit = call i8 @opal_main()\n\
      \  call void @opal_target_exit(i8 %opal.exit)\n\
      \  unreachable\n\
       }\n"

(* The lowest stack address the guarded functions may reach, taken from the stack pointer when
   the program starts. The budget is what the target's stack is known to hold. *)
let stack_budget ?(windows = false) = function
  | Opal_target.Hosted -> if windows || Sys.win32 then 786432 else 6291456
  | Opal_target.X86_64_qemu_uefi -> 65536
  | _ -> 12288

let stack_declarations ~bits =
  Printf.sprintf "declare ptr @llvm.frameaddress.p0(i32)\n@opal.stack.low = internal global i%d 0\n"
    bits

let with_stack_limit ?(windows = false) target text =
  let bits = Opal_target.pointer_bits target in
  let setup =
    Printf.sprintf
      "  %%opal.sp = call ptr @llvm.frameaddress.p0(i32 0)\n\
      \  %%opal.sp.int = ptrtoint ptr %%opal.sp to i%d\n\
      \  %%opal.sp.short = icmp ult i%d %%opal.sp.int, %d\n\
      \  %%opal.sp.base = sub i%d %%opal.sp.int, %d\n\
      \  %%opal.sp.low = select i1 %%opal.sp.short, i%d 0, i%d %%opal.sp.base\n\
      \  store i%d %%opal.sp.low, ptr @opal.stack.low\n"
      bits bits (stack_budget ~windows target) bits (stack_budget ~windows target) bits bits bits
  in
  let key = "entry:\n" in
  let rec find i =
    if i + String.length key > String.length text then None
    else if String.sub text i (String.length key) = key then Some i
    else find (i + 1)
  in
  match find 0 with
  | None -> text
  | Some i ->
      let cut = i + String.length key in
      String.sub text 0 cut ^ setup ^ String.sub text cut (String.length text - cut)

(* Printf formats of [debug_print], registered while the module is emitted and
   declared as constants afterwards. *)
type debug_formats = { names : (string, string) Hashtbl.t; mutable order : string list }

let create_debug_formats () = { names = Hashtbl.create 8; order = [] }

let register_debug_format formats text =
  match Hashtbl.find_opt formats.names text with
  | Some name -> name
  | None ->
      let name = Printf.sprintf "@.opal.debug.fmt.%d" (List.length formats.order) in
      Hashtbl.add formats.names text name;
      formats.order <- text :: formats.order;
      name

let debug_format_name formats text = Hashtbl.find formats.names text
let debug_formats_used formats = formats.order <> []

let debug_format_constants formats =
  let buffer = Buffer.create 256 in
  List.iter
    (fun text ->
      Buffer.add_string buffer
        (Printf.sprintf "%s = private unnamed_addr constant [%d x i8] c\"%s\\00\", align 1\n"
           (debug_format_name formats text)
           (String.length text + 1)
           (Opal_llvm_text.c_string text)))
    (List.rev formats.order);
  Buffer.contents buffer

(* ---- Regions: the arena allocator behind [Region] ----

   A region is a header { cur, end, chain, growable, first_end } followed by its first block.
   Allocation bumps [cur]. A hosted region that runs out chains a new block (a large request
   gets a block of its own); one built over a caller buffer cannot grow and traps instead.
   Everything is internal LLVM text so every target, hosted or freestanding, shares it.
   [$W] is the pointer-sized integer type, [$B] its size in bytes and [$H] the header size. *)
let region_template =
  {|%opal.region = type { ptr, ptr, ptr, $W, ptr }

define internal ptr @opal.region.from_buffer(ptr %base, $W %length) {
entry:
  %base.int = ptrtoint ptr %base to $W
  %plus = add $W %base.int, $BM
  %up = and $W %plus, $BI
  %delta = sub $W %up, %base.int
  %reg = getelementptr i8, ptr %base, $W %delta
  %need = add $W %delta, $H
  %short = icmp ult $W %length, %need
  br i1 %short, label %fail, label %ready
fail:
  call void @llvm.trap()
  unreachable
ready:
  %start = getelementptr i8, ptr %reg, $W $H
  %end = getelementptr i8, ptr %base, $W %length
  %cur.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 0
  %end.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 1
  %chain.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 2
  %growable.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 3
  %first.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 4
  store ptr %start, ptr %cur.slot
  store ptr %end, ptr %end.slot
  store ptr null, ptr %chain.slot
  store $W 0, ptr %growable.slot
  store ptr %end, ptr %first.slot
  ret ptr %reg
}

define internal void @opal.region.reset(ptr %reg) {
entry:
$RELEASE_CALL  %cur.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 0
  %end.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 1
  %first.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 4
  %start = getelementptr i8, ptr %reg, $W $H
  %first = load ptr, ptr %first.slot
  store ptr %start, ptr %cur.slot
  store ptr %first, ptr %end.slot
  ret void
}

$HOSTED
define internal ptr @opal.region.alloc(ptr %reg, $W %size, $W %align) {
entry:
  %empty = icmp eq $W %size, 0
  br i1 %empty, label %zero, label %sized
zero:
  %dangling = inttoptr $W %align to ptr
  ret ptr %dangling
fail:
  call void @llvm.trap()
  unreachable
sized:
  %cur.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 0
  %end.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 1
  %cur = load ptr, ptr %cur.slot
  %end = load ptr, ptr %end.slot
  %cur.int = ptrtoint ptr %cur to $W
  %mask = sub $W %align, 1
  %inverse = xor $W %mask, -1
  %plus = add $W %cur.int, %mask
  %up = and $W %plus, %inverse
  %end.int = ptrtoint ptr %end to $W
  %no.wrap = icmp uge $W %up, %cur.int
  %inside = icmp ule $W %up, %end.int
  %room = sub $W %end.int, %up
  %enough = icmp ule $W %size, %room
  %both = and i1 %no.wrap, %inside
  %fits = and i1 %both, %enough
  br i1 %fits, label %fast, label %slow
fast:
  %delta = sub $W %up, %cur.int
  %aligned = getelementptr i8, ptr %cur, $W %delta
  %after = getelementptr i8, ptr %aligned, $W %size
  store ptr %after, ptr %cur.slot
  ret ptr %aligned
$SLOW}
|}

let region_hosted_template =
  {|declare ptr @malloc($W)
declare void @free(ptr)

define internal void @opal.region.release(ptr %reg) {
entry:
  %chain.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 2
  br label %head
head:
  %block = load ptr, ptr %chain.slot
  %done = icmp eq ptr %block, null
  br i1 %done, label %exit, label %body
body:
  %next = load ptr, ptr %block
  store ptr %next, ptr %chain.slot
  call void @free(ptr %block)
  br label %head
exit:
  ret void
}

define internal ptr @opal.region.with_capacity($W %capacity) {
entry:
  %total = add $W %capacity, $H
  %wrapped = icmp ult $W %total, %capacity
  br i1 %wrapped, label %fail, label %reserve
fail:
  call void @llvm.trap()
  unreachable
reserve:
  %reg = call ptr @malloc($W %total)
  %missing = icmp eq ptr %reg, null
  br i1 %missing, label %fail, label %ready
ready:
  %start = getelementptr i8, ptr %reg, $W $H
  %end = getelementptr i8, ptr %reg, $W %total
  %cur.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 0
  %end.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 1
  %chain.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 2
  %growable.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 3
  %first.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 4
  store ptr %start, ptr %cur.slot
  store ptr %end, ptr %end.slot
  store ptr null, ptr %chain.slot
  store $W 1, ptr %growable.slot
  store ptr %end, ptr %first.slot
  ret ptr %reg
}

define internal ptr @opal.region.new() {
entry:
  %reg = call ptr @opal.region.with_capacity($W 65536)
  ret ptr %reg
}

define internal void @opal.region.free(ptr %reg) {
entry:
  %growable.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 3
  %growable = load $W, ptr %growable.slot
  %owned = icmp ne $W %growable, 0
  br i1 %owned, label %release, label %done
release:
  call void @opal.region.release(ptr %reg)
  call void @free(ptr %reg)
  br label %done
done:
  ret void
}

|}

let region_freestanding_template =
  {|define internal void @opal.region.free(ptr %reg) {
entry:
  ret void
}

|}

let region_slow_hosted =
  {|slow:
  %growable.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 3
  %growable = load $W, ptr %growable.slot
  %can.grow = icmp ne $W %growable, 0
  br i1 %can.grow, label %grow, label %fail
grow:
  %big = icmp ugt $W %size, 32768
  %body = select i1 %big, $W %size, $W 65536
  %need0 = add $W %body, %align
  %need = add $W %need0, $B
  %wrapped = icmp ult $W %need, %size
  br i1 %wrapped, label %fail, label %reserve
reserve:
  %block = call ptr @malloc($W %need)
  %missing = icmp eq ptr %block, null
  br i1 %missing, label %fail, label %link
link:
  %chain.slot = getelementptr %opal.region, ptr %reg, i32 0, i32 2
  %old.chain = load ptr, ptr %chain.slot
  store ptr %old.chain, ptr %block
  store ptr %block, ptr %chain.slot
  %data = getelementptr i8, ptr %block, $W $B
  %data.int = ptrtoint ptr %data to $W
  %data.plus = add $W %data.int, %mask
  %data.up = and $W %data.plus, %inverse
  %data.delta = sub $W %data.up, %data.int
  %block.aligned = getelementptr i8, ptr %data, $W %data.delta
  %block.after = getelementptr i8, ptr %block.aligned, $W %size
  br i1 %big, label %dedicated, label %fresh
fresh:
  store ptr %block.after, ptr %cur.slot
  %block.end = getelementptr i8, ptr %block, $W %need
  store ptr %block.end, ptr %end.slot
  ret ptr %block.aligned
dedicated:
  ret ptr %block.aligned
|}

let region_slow_freestanding = "slow:\n  br label %fail\n"

let region_runtime ~bits ~hosted =
  let word = bits / 8 in
  let replace_one text key value =
    let n = String.length key in
    let buffer = Buffer.create (String.length text) in
    let i = ref 0 in
    while !i < String.length text do
      if !i + n <= String.length text && String.sub text !i n = key then begin
        Buffer.add_string buffer value;
        i := !i + n
      end
      else begin
        Buffer.add_char buffer text.[!i];
        incr i
      end
    done;
    Buffer.contents buffer
  in
  let replace text pairs =
    List.fold_left (fun text (key, value) -> replace_one text key value) text pairs
  in
  let pairs =
    [
      ("$RELEASE_CALL", if hosted then "  call void @opal.region.release(ptr %reg)\n" else "");
      ("$HOSTED", if hosted then region_hosted_template else region_freestanding_template);
      ("$SLOW", if hosted then region_slow_hosted else region_slow_freestanding);
      ("$BM", string_of_int (word - 1));
      ("$BI", string_of_int (-word));
      ("$B", string_of_int word);
      ( "$H",
        Printf.sprintf "ptrtoint (ptr getelementptr (%%opal.region, ptr null, i32 1) to i%d)" bits
      );
      ("$W", Printf.sprintf "i%d" bits);
    ]
  in
  (* Longer keys first, and nested templates are expanded before the outer text is scanned. *)
  let expanded = replace region_template pairs in
  replace expanded pairs
