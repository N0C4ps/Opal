let check condition message = if not condition then failwith message
let diagnostics source = (Opal_compiler.compile_source ~file:"semantic.op" source).diagnostics
let has_code code ds = List.exists (fun d -> d.Opal_diagnostic.code = Some code) ds
let errors ds = Opal_diagnostic.has_errors ds

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec loop i = i + n <= h && (String.sub haystack i n = needle || loop (i + 1)) in
  loop 0

let lit ?(negative = false) digits : Opal_ast.integer_literal =
  { negative; digits; span = Opal_span.point "range.op" { offset = 0; line = 1; column = 1 } }

let flow_span offset = Opal_span.point "flow.op" { offset; line = 1; column = offset + 1 }

let () =
  check
    (diagnostics "fn identity(value: u8) { return value } fn! main() { return identity(0) }" = [])
    "whole-program inference did not infer the function result and main result with typed \
     parameters";
  let inferred_program =
    Opal_compiler.compile_source ~file:"inferred.op"
      "fn identity(value: u8) { return value } fn! main() { return identity(0) }"
  in
  (match inferred_program.typed_ast.typed_functions with
  | [
   {
     typed_name = "identity";
     typed_parameters = [ { typed_type = Unsigned 8; _ } ];
     typed_return_type = Unsigned 8;
     _;
   };
   { typed_name = "main"; typed_return_type = Unsigned 8; _ };
  ] ->
      ()
  | _ -> failwith "semantic analysis did not expose inferred types in the typed AST");
  let defaults =
    Opal_compiler.compile_source ~file:"defaults.op"
      "fn ordinary() { return 1 } fn! main() { return 0 }"
  in
  (match defaults.typed_ast.typed_functions with
  | [ { typed_name = "ordinary"; typed_return_type = Signed 32; _ }; _ ] -> ()
  | _ -> failwith "unconstrained integer literals did not infer i32");
  check
    (has_code "I0001" (diagnostics "fn too_large() { return 2147483648 } fn! main() { return 0 }"))
    "unannotated integer literal outside i32 did not require an explicit wider type";
  check
    (diagnostics
       "fn left(): u8 { return right() } fn right(): u8 { return left() } fn! main(): u8 { return \
        left() }"
    = [])
    "explicitly typed recursive cycle was rejected";
  check
    (has_code "S0044"
       (diagnostics
          "fn left() { return right() } fn right() { return left() } fn! main(): u8 { return 0 }"))
    "recursive functions without explicit result types were accepted";
  check
    (errors (diagnostics "fn! main(): u8 { return 256 }"))
    "semantic analysis accepted a statically out-of-range u8 literal";
  check
    (has_code "I0001" (diagnostics "fn! main() { return 256 }"))
    "inferred main did not apply the u8 range to its return literal";
  check
    (has_code "I0001"
       (diagnostics "fn accept(value: u8): u8 { return value } fn! main() { return accept(256) }"))
    "compile-time overflow in a function argument was not rejected";
  check
    (has_code "I0001" (diagnostics "fn! main() { return -1 }"))
    "negative return was accepted for inferred u8 main";
  check
    (not (errors (diagnostics "fn! main() { return 255 }")))
    "u8 accepted maximum value 255 as an error";
  check
    (has_code "I0001" (diagnostics "fn narrow(): i8 { return 128 } fn! main() { return 0 }"))
    "signed i8 overflow was not rejected";
  check
    (not (errors (diagnostics "fn narrow(): i8 { return -128 } fn! main() { return 0 }")))
    "signed i8 minimum was rejected";
  check
    (has_code "S0013"
       (diagnostics
          "fn accept(value: i8): i8 { return value } fn get(): u8 { return 1 } fn! main() { return \
           accept(get()) }"))
    "signed/unsigned parameter mismatch was accepted";
  check
    (not
       (errors
          (diagnostics
             "fn maximum(): u128 { return 340282366920938463463374607431768211455 } fn! main() { \
              return 0 }")))
    "maximum u128 literal was rejected";
  let u_max =
    [
      "255";
      "65535";
      "4294967295";
      "18446744073709551615";
      "340282366920938463463374607431768211455";
    ]
  in
  let i_max =
    [
      "127"; "32767"; "2147483647"; "9223372036854775807"; "170141183460469231731687303715884105727";
    ]
  in
  let i_min =
    [
      "128"; "32768"; "2147483648"; "9223372036854775808"; "170141183460469231731687303715884105728";
    ]
  in
  let widths = [ 8; 16; 32; 64; 128 ] in
  List.iter2
    (fun bits maximum ->
      check
        (Opal_integer.literal_fits (Unsigned bits) (lit maximum))
        ("u" ^ string_of_int bits ^ " rejected its maximum"))
    widths u_max;
  List.iter2
    (fun bits maximum ->
      check
        (Opal_integer.literal_fits (Signed bits) (lit maximum))
        ("i" ^ string_of_int bits ^ " rejected its maximum"))
    widths i_max;
  List.iter2
    (fun bits minimum ->
      check
        (Opal_integer.literal_fits (Signed bits) (lit ~negative:true minimum))
        ("i" ^ string_of_int bits ^ " rejected its minimum"))
    widths i_min;
  check
    (Opal_integer.range_string (Signed 8) = "-128..127")
    "signed integer range formatting is wrong";
  check
    (Opal_integer.range_string (Unsigned 8) = "0..255")
    "unsigned integer range formatting is wrong";
  check
    (has_code "E0001"
       (diagnostics
          "fn impure(): u8 { return 1 } fn! effect(): u8 { return 1 } fn pure(): u8 { return \
           effect() } fn! main() { return impure() }"))
    "pure fn was allowed to call fn!";
  check
    (not
       (errors
          (diagnostics
             "fn pure(): u8 { return 1 } fn! effect(): u8 { return pure() } fn! main() { return \
              effect() }")))
    "fn! was prevented from calling a pure function";
  check
    (not (errors (diagnostics "fn! main() { debug_print(\"answer = {}\\n\", 42) return 0 }")))
    "hosted debug_print rejected a valid format string and primitive argument";
  check
    (has_code "E0001"
       (diagnostics "fn pure(): void { debug_print(\"nope\") return } fn! main() { return 0 }"))
    "pure function was allowed to call debug_print";
  check
    (has_code "E0002"
       (Opal_compiler.compile_source ~target:Opal_target.Riscv64_qemu_virt ~file:"baremetal.op"
          "fn! main() { debug_print(\"not available\") return 0 }")
         .diagnostics)
    "bare-metal target accepted hosted debug_print";
  check
    (has_code "S0033" (diagnostics "fn! main() { debug_print(\"{} {}\", 1) return 0 }"))
    "debug_print accepted a format placeholder count mismatch";
  check
    (has_code "S0034"
       (diagnostics "fn! main() { val huge: u128 = 1 debug_print(\"{}\", huge) return 0 }"))
    "debug_print silently truncated a u128 value";
  check
    (has_code "S0036" (diagnostics "fn! main() { debug_print(\"before\\0after\") return 0 }"))
    "debug_print accepted a NUL that would truncate the host C format string";
  check
    (has_code "S0004" (diagnostics "fn debug_print(): void { return } fn! main() { return 0 }"))
    "user function was allowed to collide with the debug_print intrinsic";
  check
    (has_code "E0001"
       (diagnostics "fn read(): i32 { return debug_read_i32() } fn! main() { return 0 }"))
    "pure function was allowed to call debug_read_i32";
  check
    (has_code "E0002"
       (Opal_compiler.compile_source ~target:Opal_target.Riscv64_qemu_virt ~file:"baremetal.op"
          "fn! main() { val input = debug_read_i32() return 0 }")
         .diagnostics)
    "bare-metal target accepted hosted debug_read_i32";
  check
    (has_code "S0037" (diagnostics "fn! main() { val input = debug_read_i32(1) return 0 }"))
    "debug_read_i32 accepted arguments";
  check
    (not
       (errors
          (diagnostics "fn widen(value: i16): i64 { return value to i64 } fn! main() { return 0 }")))
    "safe integer widening was rejected";
  check
    (not
       (errors
          (diagnostics "fn! main() { val value: i32 = 100 val small = value to u8 return small }")))
    "a compile-time-proven narrowing conversion was rejected";
  check
    (has_code "T0022"
       (diagnostics "fn narrow(value: i64): u8 { return value to u8 } fn! main() { return 0 }"))
    "a runtime narrowing conversion was allowed through safe 'to'";
  check
    (has_code "T0026"
       (diagnostics "fn! main() { val value: i32 = 300 val small = value to u8 return 0 }"))
    "a constant lossy conversion did not report a compile-time error";
  check
    (not
       (errors
          (diagnostics
             "fn! main() { val wrapped = -1 wrap to u8 val bits = (1.0 to f32) bits to u32 val \
              clamped = 300 saturate to u8 return 0 }")))
    "valid wrap, same-width bit reinterpretation, or saturation was rejected";
  check
    (has_code "T0023" (diagnostics "fn! main() { val invalid = 1.0 wrap to u8 return 0 }"))
    "wrap conversion accepted a non-integer source";
  check
    (has_code "T0025" (diagnostics "fn! main() { val invalid = 1.0 bits to u8 return 0 }"))
    "bits conversion accepted different widths";
  check
    (has_code "T0020" (diagnostics "fn! main() { val pending = 1 try to u8 return 0 }"))
    "try conversion was implemented before result/error types exist";
  check
    (has_code "S0031" (diagnostics "fn! main() { debug_print(\"bad escape: \\q\") return 0 }"))
    "debug_print silently accepted an unknown string escape";
  check
    (has_code "S0032" (diagnostics "fn! main() { debug_print(\"unclosed {\") return 0 }"))
    "debug_print silently accepted an unmatched format brace";
  check
    (has_code "S0002"
       (diagnostics
          "fn same(): u8 { return 0 } fn same(value: u8): u8 { return value } fn! main() { return \
           0 }"))
    "overloading a function name was accepted";
  check
    (has_code "S0010" (diagnostics "fn! main(): u8 { return missing }"))
    "unknown parameter reference was accepted";
  check
    (has_code "S0011" (diagnostics "fn! main(): u8 { return missing() }"))
    "unknown function call was accepted";
  check
    (has_code "S0012"
       (diagnostics "fn one(value: u8): u8 { return value } fn! main() { return one() }"))
    "incorrect function call arity was accepted";
  check
    (not
       (errors
          (diagnostics
             "fn increment(mut value: i32): void { value += 1 return } fn! main(): u8 { var count \
              = 0 increment(mut count) return count saturate to u8 }")))
    "valid mutable parameter call was rejected";
  check
    (has_code "S0041"
       (diagnostics
          "fn increment(mut value: i32): void { value += 1 return } fn! main(): u8 { var count = 0 \
           increment(count) return 0 }"))
    "mutable parameter call without explicit mut was accepted";
  check
    (has_code "S0041"
       (diagnostics
          "fn read(value: i32): void { return } fn! main(): u8 { var count = 0 read(mut count) \
           return 0 }"))
    "read-only parameter accepted a mut argument";
  check
    (has_code "S0043"
       (diagnostics
          "fn update(mut value: i32, other: i32): void { value += other return } fn! main(): u8 { \
           var count = 0 update(mut count, count) return 0 }"))
    "mutable argument aliasing with a read argument was accepted";
  check
    (has_code "S0043"
       (diagnostics
          "fn update(mut a: i32, mut b: i32): void { a += 1 b += 1 return } fn! main(): u8 { var \
           count = 0 update(mut count, mut count) return 0 }"))
    "the same variable passed as mutable twice was accepted";
  let discarded =
    diagnostics "fn calculate(): i32 { return 42 } fn! main(): u8 { calculate() return 0 }"
  in
  check
    (has_code "W0014" discarded && not (errors discarded))
    "discarding a non-void result did not produce a warning";
  check
    (not (has_code "W0014" (diagnostics "fn! main(): u8 { debug_print(\"ok\") return 0 }")))
    "discarded void call produced a result-discard warning";
  check
    (not (errors (diagnostics "fn do_nothing() {} fn! main(): u8 { do_nothing() return 0 }")))
    "a function without value returns did not infer void";
  check
    (not
       (errors
          (diagnostics
             "const FACT: u64 = factorial(5) fn factorial(n: u64): u64 { if n <= 1 { return 1 } \
              return n * factorial(n - 1) } fn! main() { return FACT to u8 }")))
    "direct recursive pure call was not evaluated in a compile-time constant";
  check
    (not
       (errors
          (diagnostics
             "const SUM: u64 = descend(5000) fn descend(n: u64): u64 { if n == 0 { return 0 } \
              return n + descend(n - 1) } fn! main() { return SUM saturate to u8 }")))
    "recursive constant evaluation did not stay bounded as arguments were reduced";
  check
    (not
       (errors
          (diagnostics
             "fn! main(): u8 { const OFFSET: u8 = 40 fn calculate(value: u8): u8 { return value + \
              OFFSET } return calculate(2) }")))
    "a nested function could not use a visible enclosing const";
  check
    (has_code "E0002"
       (diagnostics
          "fn! main(): u8 { val offset = 40 fn calculate(): u8 { return offset } return \
           calculate() }"))
    "a nested function silently captured an enclosing runtime value";
  check
    (not
       (errors
          (diagnostics
             "fn! first(): u8 { fn helper(): u8 { return 1 } return helper() } fn! second(): u8 { \
              fn helper(): u8 { return 2 } return helper() } fn! main() { return first() }")))
    "same-spelled nested functions in separate scopes collided";
  check
    (has_code "S0022"
       (diagnostics "fn choose(flag: bool): u8 { if flag { return 1 } } fn! main() { return 0 }"))
    "non-void function with a path reaching the end was accepted";
  check
    (has_code "E0001"
       (diagnostics
          "fn! effect(): void { return } fn intermediate(): void { effect() return } fn \
           pure_caller(): void { intermediate() return } fn! main() { return 0 }"))
    "a pure call chain was allowed to reach an effectful function";
  check
    (not
       (has_code "W0014"
          (diagnostics
             "fn calculate(): i32 { return 42 } fn! main(): u8 { val _ = calculate() return 0 }")))
    "explicitly discarded function result still produced a warning";
  let style = diagnostics "fn Bad_name(): u8 { return 1 } fn! main() { return 0 }" in
  check
    (has_code "GEM0001" style && not (errors style))
    "non-snake-case name did not produce a non-failing warning";
  check
    (errors (Opal_diagnostic.promote_warnings style))
    "strict mode failed to promote a style warning";
  List.iter
    (fun name ->
      check
        (has_code "GEM0001"
           (diagnostics (Printf.sprintf "fn %s(): u8 { return 1 } fn! main() { return 0 }" name)))
        ("invalid snake_case name was not warned: " ^ name))
    [ "_leading"; "trailing_"; "two__underscores" ];
  check
    (not (errors (diagnostics "fn valid_name2(): u8 { return 1 } fn! main() { return 0 }")))
    "valid snake_case name was rejected";
  check
    (has_code "S0021"
       (diagnostics
          "fn duplicate(value: u8, value: u8): u8 { return value } fn! main() { return 0 }"))
    "duplicate parameter names were accepted";
  check
    (has_code "S0022" (diagnostics "fn! main(): u8 {}"))
    "function without a return value was accepted";
  check
    (has_code "W0003" (diagnostics "fn! main(): u8 { return 0 return 42 }")
    && not (errors (diagnostics "fn! main(): u8 { return 0 return 42 }")))
    "statement after return did not produce a non-failing unreachable-code warning";
  check
    (has_code "W0003" (diagnostics "fn! main(): u8 { { return 0 } return 42 }"))
    "statement after return from a nested block was silently accepted";
  check
    (has_code "W0003" (diagnostics "fn! main(): u8 { return 0 { return 42 } }"))
    "nested block after return was silently accepted";
  check
    (not (errors (diagnostics "fn! main() { return 0 }")))
    "main without an annotation was not inferred as u8";
  check
    (not
       (errors
          (diagnostics
             "fn choose(flag: bool): u8 { return if flag { give 1 } else { give 0 } } fn! main() { \
              return choose(true) }")))
    "if expression with explicit give values was rejected";
  check
    (has_code "S0050"
       (diagnostics
          "fn choose(flag: bool): u8 { return if flag { give 1 } } fn! main() { return 0 }"))
    "if expression without else was accepted";
  check
    (has_code "T0010" (diagnostics "fn! main() { if 1 { return 0 } return 0 }"))
    "if condition with a non-bool type was accepted";
  check
    (has_code "W0004" (diagnostics "fn! main() { if true { return 0 } return 0 }"))
    "literal boolean condition did not produce its cleanup warning";
  check
    (not
       (has_code "W0004"
          (diagnostics "const DEBUG_MODE = false fn! main() { if DEBUG_MODE { return 0 } return 0 }")))
    "named const condition incorrectly produced the literal-condition warning";
  check
    (has_code "W0005"
       (diagnostics
          "fn! main() { if true { return 0 } else if true { return 0 } else { return 0 } }"))
    "repeated else-if condition did not produce its warning";
  check
    (has_code "W0006" (diagnostics "fn! main() { if true { return 0 } else { return 0 } }"))
    "identical if/else bodies did not produce their warning";
  check
    (has_code "W0007"
       (diagnostics
          "fn predicate(): bool { if true { return true } else { return false } } fn! main() { \
           return 0 }"))
    "redundant boolean return branches did not produce their warning";
  check
    (has_code "S0051"
       (diagnostics
          "fn choose(flag: bool) { return if flag { give 1 } else { give true } } fn! main() { \
           return 0 }"))
    "if expression accepted branch results with different types";
  check
    (has_code "S0053" (diagnostics "fn! main() { if true { give 0 } return 0 }"))
    "give was accepted in an if statement whose result is discarded";
  check
    (not
       (errors
          (diagnostics
             "fn! main() { val success = true val status: u8 if success { status = 1 } else { \
              status = 0 } return status }")))
    "definite assignment did not merge mutually exclusive if branches";
  check
    (has_code "V0001"
       (diagnostics
          "fn! main() { val success = true val status: u8 if success { status = 1 } return status }"))
    "definite assignment ignored the path where an if without else does not run";
  check
    (not (errors (diagnostics "fn! main() { var result: u8 result = 7 return result }")))
    "a local var could not be initialized later and read afterwards";
  check
    (has_code "V0001" (diagnostics "fn! main() { val result: u8 return result }"))
    "a read before definite initialization was accepted";
  check
    (not (errors (diagnostics "fn! main() { val result: u8 result = 7 return result }")))
    "a val could not receive its one delayed initialization";
  check
    (has_code "V0007"
       (diagnostics "fn! main() { val result: u8 result = 7 result = 8 return result }"))
    "a val was assigned more than once";
  check
    (has_code "V0008" (diagnostics "fn! main() { var result: u8 = 0 result = true return result }"))
    "assignment with a different type was accepted";
  check
    (not (errors (diagnostics "fn! main() { var total: u8 = 1 total += 4 return total }")))
    "compound assignment did not preserve the variable type";
  check
    (has_code "V0009" (diagnostics "fn! main() { val total: u8 = 1 total += 4 return total }"))
    "compound assignment to val was accepted";
  check
    (not
       (errors
          (diagnostics "fn! main() { val value: u8 = 4 { val value: bool = true } return value }")))
    "block shadowing did not restore the outer binding";
  check
    (not (errors (diagnostics "fn! main() { val value = 4 val value = value + 1 return value }")))
    "same-scope shadowing did not read the outer binding in its initializer";
  check
    (has_code "W0001" (diagnostics "fn! main() { val unused_value = 1 return 0 }"))
    "unused local value did not produce a warning";
  check
    (not (has_code "W0001" (diagnostics "fn! main() { val _unused_value = 1 return 0 }")))
    "leading underscore did not suppress the unused-value warning";
  check
    (has_code "W0002" (diagnostics "fn! main() { var unchanged = 1 return 0 }"))
    "unmodified var did not suggest val";
  check
    (has_code "GEM0001" (diagnostics "fn! main() { val BadName = 1 return BadName }"))
    "non-snake-case local did not produce the naming warning";
  check
    (has_code "GEM0001" (diagnostics "const answer = 42 fn! main() { return 0 }"))
    "non-SCREAMING_SNAKE_CASE constant did not produce the naming warning";
  check
    (not (errors (diagnostics "const ANSWER: u8 = 42 fn! main() { return ANSWER }")))
    "a file-scope const was not visible inside a function";
  check
    (not (errors (diagnostics "fn! main() { const answer: u8 = 42 return answer }")))
    "a local compile-time const was not usable";
  check
    (has_code "V0010"
       (diagnostics "fn! main() { var runtime: u8 = 4 const answer = runtime return answer }"))
    "a const depending on a runtime value was accepted";
  check
    (has_code "V0011"
       (diagnostics "const first = second const second = first fn! main() { return 0 }"))
    "cyclic file-scope constants were accepted";
  check
    (not
       (errors
          (diagnostics
             "fn add_one(value: u8): u8 { return value + 1 } const ANSWER: u8 = add_one(41) fn! \
              main() { return ANSWER }")))
    "a pure function call with constant arguments was not evaluated for const";
  check
    (not
       (errors
          (diagnostics
             "fn transform(seed: u8): u8 { var result: u8 = seed result += 1 return result } fn! \
              main() { return ANSWER } const ANSWER: u8 = transform(41)")))
    "compile-time evaluation did not handle pure functions with local mutation or forward constants";
  check
    (has_code "V0013"
       (diagnostics
          "fn! read_input(): u8 { return 1 } const ANSWER: u8 = read_input() fn! main() { return 0 \
           }"))
    "a const was allowed to call an effectful function";
  check
    (has_code "C0001"
       (diagnostics
          "const ZERO: i32 = 1 - 1 fn divide(value: i32): i32 { return value / ZERO } fn! main() { \
           return 0 }"))
    "division by a named integer constant that evaluates to zero was accepted";
  check
    (has_code "C0001"
       (diagnostics
          "const FLOAT_ZERO: f64 = 1.0 - 1.0 fn divide(value: f64): f64 { return value / \
           FLOAT_ZERO } fn! main() { return 0 }"))
    "division by a named float constant that evaluates to zero was accepted";
  check
    (has_code "C0001"
       (diagnostics
          "const FLOAT_ZERO: f32 = 1.00000005 - 1.0 fn divide(value: f32): f32 { return value / \
           FLOAT_ZERO } fn! main() { return 0 }"))
    "f32 constant evaluation did not round operands before detecting a zero divisor";
  check
    (has_code "C0001"
       (diagnostics
          "fn zero(value: f32): f32 { var result: f32 = value result -= value return result } \
           const FLOAT_ZERO: f32 = zero(1.00000005) fn divide(value: f32): f32 { return value / \
           FLOAT_ZERO } fn! main() { return 0 }"))
    "pure-function float const evaluation failed to detect a rounded zero divisor";
  let open Opal_flow in
  let branch_graph =
    {
      entry = 0;
      blocks =
        [
          {
            id = 0;
            events = [ Declare { id = 7; kind = Val; initialized = false; span = flow_span 0 } ];
            successors = [ 1; 2 ];
          };
          {
            id = 1;
            events = [ Write { id = 7; name = "answer"; span = flow_span 1 } ];
            successors = [ 3 ];
          };
          {
            id = 2;
            events = [ Write { id = 7; name = "answer"; span = flow_span 2 } ];
            successors = [ 3 ];
          };
          {
            id = 3;
            events = [ Read { id = 7; name = "answer"; span = flow_span 3 } ];
            successors = [];
          };
        ];
    }
  in
  check
    (analyze branch_graph = [])
    "definite-assignment join rejected val initialized on both exclusive branches";
  let missing_branch =
    {
      branch_graph with
      blocks =
        [
          List.nth branch_graph.blocks 0;
          List.nth branch_graph.blocks 1;
          { id = 2; events = []; successors = [ 3 ] };
          List.nth branch_graph.blocks 3;
        ];
    }
  in
  check
    (List.exists (fun issue -> issue.code = "FL0010") (analyze missing_branch))
    "definite-assignment join accepted a path that leaves val uninitialized";
  let loop_graph =
    {
      entry = 0;
      blocks =
        [
          {
            id = 0;
            events = [ Declare { id = 9; kind = Val; initialized = false; span = flow_span 4 } ];
            successors = [ 1; 2 ];
          };
          {
            id = 1;
            events = [ Write { id = 9; name = "loop_value"; span = flow_span 5 } ];
            successors = [ 1; 2 ];
          };
          {
            id = 2;
            events = [ Read { id = 9; name = "loop_value"; span = flow_span 6 } ];
            successors = [];
          };
        ];
    }
  in
  check
    (List.exists (fun issue -> issue.code = "FL0011") (analyze loop_graph))
    "flow analysis failed to find a val written more than once across loop iterations";
  let primitive source = Opal_compiler.compile_source ~file:"primitive.op" source in
  let check_primitive source =
    let result = primitive source in
    check (result.diagnostics = []) ("primitive program rejected: " ^ source);
    result
  in
  let bases =
    check_primitive
      "fn hex(): u16 { return 0x1A_2B } fn binary(): u8 { return 0b1010_0101 } fn octal(): u16 { \
       return 0o755 } fn! main() { return 0 }"
  in
  check
    (List.length bases.typed_ast.typed_functions = 4)
    "based integer literals did not pass through semantic analysis";
  (match bases.typed_ast.typed_functions with
  | {
      typed_body = [ Typed_return (Some (Typed_integer ({ digits = "6699"; _ }, Unsigned 16)), _) ];
      _;
    }
    :: {
         typed_body = [ Typed_return (Some (Typed_integer ({ digits = "165"; _ }, Unsigned 8)), _) ];
         _;
       }
    :: {
         typed_body =
           [ Typed_return (Some (Typed_integer ({ digits = "493"; _ }, Unsigned 16)), _) ];
         _;
       }
    :: _ ->
      ()
  | _ -> failwith "integer literal bases were not normalized to their exact values");
  List.iter
    (fun source ->
      check
        (errors (primitive ("fn! main() { return " ^ source ^ " }")).diagnostics)
        ("invalid integer literal was accepted: " ^ source))
    [ "0755"; "010"; "0x_FF"; "1__000"; "100_"; "0b102"; "0o8"; "255u8" ];
  ignore
    (check_primitive
       "fn decimal(): f64 { return 3.14 } fn exponent(): f64 { return 1e6 } fn hex_float(): f64 { \
        return 0x1.fp3 } fn! main() { return 0 }");
  List.iter
    (fun source ->
      check
        (errors (primitive ("fn! main() { return " ^ source ^ " }")).diagnostics)
        ("malformed float literal was accepted: " ^ source))
    [ ".5"; "5."; "3_.14"; "3._14"; "1e+"; "0x.1p3"; "0x1.p3"; "1.0f32" ];
  let float_context =
    check_primitive "fn narrowed(): f32 { return 3.14 } fn! main() { return 0 }"
  in
  (match float_context.typed_ast.typed_functions with
  | {
      typed_name = "narrowed";
      typed_return_type = F32;
      typed_return_in = None;
      typed_extern = false;
      typed_body = [ Typed_return (Some (Typed_float (_, F32)), _) ];
      _;
    }
    :: _ ->
      ()
  | _ -> failwith "float literal did not adapt to the f32 return context");
  check
    (has_code "F0001"
       (primitive "fn too_large(): f32 { return 1e100 } fn! main() { return 0 }").diagnostics)
    "floating literal overflow for f32 was not rejected";
  check
    (has_code "T0003"
       (primitive "fn wrong_type(): u8 { return 3.14 } fn! main() { return 0 }").diagnostics)
    "floating literal was accepted with an integer type";
  check
    (not
       (errors
          (primitive "fn negate(value: i32): i32 { return -value } fn! main() { return 0 }")
            .diagnostics))
    "runtime integer negation was rejected despite the checked backend implementation";
  ignore
    (check_primitive
       "fn identity(value: bool): bool { return value } fn rocket(): char { return '\\u{1F680}' } \
        fn! main() { return 0 }");
  List.iter
    (fun source ->
      check
        (errors (primitive ("fn! main() { return " ^ source ^ " }")).diagnostics)
        ("invalid character literal was accepted: " ^ source))
    [ "''"; "'ab'"; "'\\q'"; "'\\x41'"; "'\\u{D800}'"; "'\\u{110000}'"; "'\\077'" ];
  check
    (has_code "T0003"
       (primitive "fn accept(value: bool): bool { return value } fn! main() { return accept(1) }")
         .diagnostics)
    "integer was implicitly accepted as bool";
  ignore (check_primitive "fn! empty(): void { return } fn! main() { empty() return 0 }");
  check
    (has_code "S0026"
       (primitive "fn! empty(): void { return } fn! main(): void { return empty() }").diagnostics)
    "void call was accepted as a return expression";
  let x86 = Option.get (Result.to_option (Opal_target.of_string "x86-qemu-multiboot")) in
  let size_program =
    Opal_compiler.compile_source ~target:x86 ~file:"size.op"
      "fn id(value: isize): isize { return value } fn! main() { return 0 }"
  in
  check (size_program.diagnostics = []) "isize failed to typecheck for 32-bit target";
  let size_llvm =
    match Opal_compiler.emit_with (Opal_llvm_backend.backend_for x86) size_program with
    | Ok (Opal_backend.Llvm_ir text) -> text
    | _ -> failwith "isize backend failed"
  in
  check
    (contains size_llvm "define i32 @opal.fn.id(i32")
    "isize did not follow 32-bit target pointer width";
  check
    (has_code "I0001"
       (Opal_compiler.compile_source ~target:x86 ~file:"size.op"
          "fn value(): isize { return 2147483648 } fn! main() { return 0 }")
         .diagnostics)
    "32-bit isize accepted a value outside its signed range";
  let x64 = Option.get (Result.to_option (Opal_target.of_string "riscv64-qemu-virt")) in
  let size64 =
    Opal_compiler.compile_source ~target:x64 ~file:"size.op"
      "fn id(value: isize): isize { return value } fn value(): isize { return 2147483648 } fn! \
       main() { return 0 }"
  in
  check (size64.diagnostics = []) "64-bit isize rejected a valid 64-bit value";
  let size64_llvm =
    match Opal_compiler.emit_with (Opal_llvm_backend.backend_for x64) size64 with
    | Ok (Opal_backend.Llvm_ir text) -> text
    | _ -> failwith "64-bit isize backend failed"
  in
  check
    (contains size64_llvm "define i64 @opal.fn.id(i64")
    "isize did not follow 64-bit target pointer width";
  check
    (has_code "S0001" (diagnostics "fn! main(): i32 { return 0 }"))
    "main with a non-u8 result type was accepted";
  check (has_code "S0001" (diagnostics "fn main(): u8 { return 0 }")) "pure main was accepted";
  check
    (has_code "S0001" (diagnostics "fn! main(value: u8): u8 { return value }"))
    "main parameters were accepted";
  check
    (has_code "S0001" (diagnostics "fn calculate(): u8 { return 1 }"))
    "program without main was accepted";
  let loops =
    diagnostics
      "fn sum(limit: i32): i32 { var total = 0 @count for i in 0..=limit step 1 { total += i } \
       while total < 0 { total += 1 } loop { break } return total } fn loop_value(): i32 { val \
       answer = @exit loop { break @exit give 42 } return answer } fn! main() { return 0 }"
  in
  check
    (not (errors loops))
    ("valid loop forms failed semantic analysis: "
    ^ String.concat "; " (List.map (fun d -> d.Opal_diagnostic.message) loops));
  check
    (not
       (errors
          (diagnostics "fn! main() { val result: u8 loop { result = 42 break } return result }")))
    "loop break did not preserve definite initialization";
  check
    (not
       (errors
          (diagnostics "fn! main() { val result: u8 for i in 0..1 { result = 42 } return result }")))
    "a statically single-iteration for loop did not prove definite initialization";
  check
    (not
       (errors
          (diagnostics
             "const MAX_VALUE: i128 = 170141183460469231731687303715884105727 fn! main() { val \
              result: u8 for i in MAX_VALUE..=MAX_VALUE { result = 42 } return result }")))
    "arbitrary-precision loop cardinality failed to prove a one-iteration i128 interval";
  check
    (has_code "V0007"
       (diagnostics "fn! main() { val result: u8 for i in 0..2 { result = 42 } return result }"))
    "a for loop with multiple iterations did not detect repeated val initialization";
  check
    (has_code "L0008" (diagnostics "fn! main() { break return 0 }"))
    "break outside a loop was accepted";
  check
    (has_code "L0012" (diagnostics "fn! main() { continue return 0 }"))
    "continue outside a loop was accepted";
  check
    (has_code "L0007" (diagnostics "fn! main() { @inner loop { break @missing } return 0 }"))
    "unknown loop label was accepted";
  check
    (has_code "L0001"
       (diagnostics "fn! main() { @same loop { @same loop { break } break } return 0 }"))
    "active loop-label shadowing was accepted";
  check
    (has_code "L0005" (diagnostics "fn! main() { for i in 0..10 step 0 { } return 0 }"))
    "constant zero for-step was accepted";
  check
    (has_code "L0004"
       (diagnostics
          "fn test(start: u8, finish: u8, increment: u8) { for i in start..finish step increment { \
           } return } fn! main() { return 0 }"))
    "unsigned for-step type did not require its signed counterpart";
  check
    (has_code "L0009" (diagnostics "fn! main() { while true { break give 1 } return 0 }"))
    "break give targeting while was accepted";
  check
    (not
       (errors
          (diagnostics
             "fn diverging(): i32 { val unused: i32 = loop { return 7 } return unused } fn! main() \
              { return 0 }")))
    "return from every path of a loop expression incorrectly required break give";
  check
    (has_code "T0003" (diagnostics "fn! main() { while 1 { break } return 0 }"))
    "while accepted a non-bool condition";
  check
    (has_code "W0010" (diagnostics "fn! main() { for i in 10..0 { } return 0 }"))
    "statically empty for interval did not warn";
  check
    (has_code "P0061" (diagnostics "fn! main() { continue give 1 return 0 }"))
    "continue give was not rejected by the parser";
  check
    (has_code "P0002" (diagnostics "fn! main() { loop true { break } return 0 }"))
    "loop accepted a condition/header";
  check
    (has_code "P0002" (diagnostics "fn! main() { while true return 0 }"))
    "loop body without braces was accepted";
  print_endline "semantic tests passed"
