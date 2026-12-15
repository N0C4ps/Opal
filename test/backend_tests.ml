(* Backend regressions: generated LLVM must be accepted by clang and behave correctly. *)
let check condition message = if not condition then failwith message

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec search i = i + n <= h && (String.sub haystack i n = needle || search (i + 1)) in
  search 0

let compile source =
  let compiled = Opal_compiler.compile_source ~file:"backend-test.op" source in
  check
    (not (Opal_diagnostic.has_errors compiled.diagnostics))
    ("test program was rejected: "
    ^ String.concat "; " (List.map (fun d -> d.Opal_diagnostic.message) compiled.diagnostics));
  compiled

let llvm_of ?(runtime_checks = true) source =
  match
    Opal_llvm_backend.emit_for_target ~runtime_checks Opal_target.Hosted (compile source).ir
  with
  | Ok text -> text
  | Error message -> failwith ("LLVM emission failed: " ^ message)

(* Builds [source] with clang and returns the exit status of the program. *)
let build_and_run ?(runtime_checks = true) ~optimization source =
  let text = llvm_of ~runtime_checks source in
  let executable = Filename.temp_file "opal-backend-test-" "" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove executable with _ -> ())
    (fun () ->
      check
        (Opal_linker.link_llvm ~clang:"clang" ~optimization ~output:executable text = 0)
        "generated LLVM did not assemble and link";
      let pid =
        Unix.create_process executable [| executable |] Unix.stdin Unix.stdout Unix.stderr
      in
      snd (Unix.waitpid [] pid))

(* Operands come from mutable variables so that nothing is folded at compile time. *)
let division_program =
  {|
fn! main(): u8 {
    var dividend: i32 = 85
    dividend += 1
    var divisor: i32 = 2
    divisor += 0
    val quotient = dividend / divisor
    val remainder = dividend % 5
    var big: u32 = 4000000000
    big += 0
    val half = big / 4
    var running: i64 = 1000
    running /= 8
    running %= 100
    if quotient == 43 and remainder == 1 and half == 1000000000 and running == 25 { return 42 }
    return 1
}
|}

let saturation_program =
  {|
fn! main(): u8 {
    var high: f32 = 1.0e20
    high *= 1.0
    var low: f64 = -5.5
    low *= 1.0
    val clamped_high = high saturate to i32
    val clamped_low = low saturate to u8
    if clamped_high == 2147483647 and clamped_low == 0 { return 42 }
    return 1
}
|}

let () =
  (* Division and remainder used to emit only their checks and never the operation. *)
  List.iter
    (fun optimization ->
      check
        (build_and_run ~optimization division_program = Unix.WEXITED 42)
        (Printf.sprintf "checked runtime division or remainder gave the wrong result at -O%d"
           optimization))
    [ 0; 2 ];
  check
    (build_and_run ~runtime_checks:false ~optimization:0 division_program = Unix.WEXITED 42)
    "unchecked runtime division or remainder gave the wrong result";
  let division_ir = llvm_of division_program in
  check
    (contains division_ir "sdiv i32" && contains division_ir "srem i32")
    "signed division did not emit sdiv/srem";
  check (contains division_ir "udiv i32") "unsigned division did not emit udiv";
  (* Saturating float-to-integer conversions call the intrinsic mangled with the float type. *)
  let saturation_ir = llvm_of saturation_program in
  check
    (contains saturation_ir "call i32 @llvm.fptosi.sat.i32.f32(float")
    "f32 -> i32 saturation used the wrong intrinsic";
  check
    (contains saturation_ir "call i8 @llvm.fptoui.sat.i8.f64(double")
    "f64 -> u8 saturation used the wrong intrinsic";
  check
    (not (contains saturation_ir ".i32.i32("))
    "saturation intrinsic was mangled with the integer type";
  check
    (build_and_run ~optimization:0 saturation_program = Unix.WEXITED 42)
    "saturating conversions gave the wrong result";
  (* Locals are allocated in a deterministic order. *)
  let locals_ir =
    llvm_of "fn! main(): u8 { val a = 1 var b = 2 b += a val c = 3 if b > c { return 1 } return 0 }"
  in
  let position name =
    let n = String.length name in
    let rec scan i = if String.sub locals_ir i n = name then i else scan (i + 1) in
    scan 0
  in
  check
    (position "%opal.local.0 = alloca" < position "%opal.local.1 = alloca"
    && position "%opal.local.1 = alloca" < position "%opal.local.2 = alloca")
    "local slots were not allocated in id order";
  (* The IR walker reaches nodes nested in every form. *)
  let nested =
    (compile
       "fn! main(): u8 { var i = 0 while i < 3 { if i == 1 { debug_print(\"seen {}\\n\", i) } i += \
        1 } return 0 }")
      .ir
  in
  check (Opal_llvm_debug.uses_any nested) "walker missed a debug_print nested in a while and an if";
  check (not (Opal_llvm_debug.uses_read nested)) "walker invented a debug_read_i32";
  (* An if without else whose only condition is provably false leaves no branch to lower. *)
  let dead_if = "fn! main(): u8 {\n    if 1 > 2 { return 1 }\n    return 42\n}\n" in
  check (build_and_run ~optimization:0 dead_if = Unix.WEXITED 42) "dead 'if' did not lower away";
  (* 'try to' is rejected by semantic analysis and must never reach lowering. *)
  let lowering_rejects_try =
    let span = Opal_span.point "test" { Opal_span.offset = 0; line = 1; column = 1 } in
    let operand =
      Opal_ast.Typed_integer ({ Opal_ast.negative = false; digits = "1"; span }, Opal_ast.Signed 32)
    in
    let body =
      [
        Opal_ast.Typed_return
          ( Some
              (Opal_ast.Typed_convert (Opal_ast.Try_conversion, operand, Opal_ast.Unsigned 8, span)),
            span );
      ]
    in
    let fn =
      {
        Opal_ast.typed_name = "main";
        typed_name_span = span;
        typed_permission = Opal_ast.General_effects;
        typed_parameters = [];
        typed_return_type = Opal_ast.Unsigned 8;
        typed_return_in = None;
        typed_extern = false;
        typed_body = body;
        typed_documentation = [];
        typed_span = span;
      }
    in
    match Opal_lower.lower { Opal_ast.typed_constants = []; typed_functions = [ fn ] } with
    | _ -> false
    | exception Invalid_argument _ -> true
  in
  check lowering_rejects_try "lowering silently accepted a 'try to' conversion";
  (* The clang version gate understands the --version banners of common toolchains. *)
  let major banner =
    Option.map (fun v -> (v.Opal_clang.major, v.apple)) (Opal_clang.parse_version banner)
  in
  check
    (major "clang version 22.1.8 (Fedora 22.1.8-4.fc44)\nTarget: x86_64\n" = Some (22, false))
    "Fedora clang banner";
  check (major "Ubuntu clang version 18.1.3 (1ubuntu1)\n" = Some (18, false)) "Ubuntu clang banner";
  check
    (major "Apple clang version 17.0.0 (clang-1700.0.13.5)\n" = Some (17, true))
    "Apple clang banner";
  check (major "not a compiler" = None) "garbage banner was accepted";
  let supported banner =
    match Opal_clang.parse_version banner with Some v -> Opal_clang.supported v | None -> false
  in
  check
    (supported "clang version 17.0.1\n" && not (supported "clang version 16.0.6\n"))
    "LLVM 17 is the minimum";
  check
    (supported "Apple clang version 16.0.0\n" && not (supported "Apple clang version 15.0.0\n"))
    "Apple clang 16 is the minimum";
  (* Hosted IR gets clang's own triple unless it already names one. *)
  let with_triple = Opal_clang.with_host_triple "clang" "; module\n" in
  check (contains with_triple "target triple = \"") "hosted IR was not given a target triple";
  check
    (Opal_clang.with_host_triple "clang" "target triple = \"x\"\n" = "target triple = \"x\"\n")
    "an existing triple was replaced";
  print_endline "backend tests passed"
