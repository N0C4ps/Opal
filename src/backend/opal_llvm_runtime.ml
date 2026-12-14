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
