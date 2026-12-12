let check condition message = if not condition then failwith message
let contains haystack needle =
  let h=String.length haystack and n=String.length needle in
  let rec search i=i+n<=h && (String.sub haystack i n=needle || search(i+1)) in
  search 0

let () =
  let lexed=Opal_lexer.lex ~file:"tokens.op" "alpha 123 \"text\" +" in
  check (lexed.diagnostics=[]) "lexer rejected basic token classes";
  (match lexed.tokens with
   | [{kind=Opal_token.Word "alpha";_};{kind=Number "123";_};{kind=Quoted "text";_};{kind=Symbol "+";_};{kind=Eof;_}]->()
   | _->failwith "lexer did not preserve generic token classes");
  let comment_lex=Opal_lexer.lex ~file:"comments.op" "alpha // ignored\n/// summary\nbeta /* outer /* nested */ end */ gamma" in
  check (comment_lex.diagnostics=[]) "lexer rejected valid line or nested block comments";
  (match comment_lex.tokens with
   | [{kind=Opal_token.Word "alpha";_};{kind=Doc_comment " summary";_};{kind=Word "beta";_};{kind=Word "gamma";_};{kind=Eof;_}]->()
   | _->failwith "lexer did not discard comments or preserve doc comments");
  let unclosed_comment=Opal_lexer.lex ~file:"comments.op" "/* outer /* inner */" in
  check (Opal_diagnostic.has_errors unclosed_comment.diagnostics) "lexer accepted unterminated nested block comment";
  let lexical_error=Opal_lexer.lex ~file:"location.op" "\n  `" in
  (match lexical_error.diagnostics with
   | [{Opal_diagnostic.span=Some {Opal_span.start_pos={line=2;column=3;_};_};_}]->()
   | _->failwith "lexer did not report a precise source location");
  let non_ascii_name=Opal_lexer.lex ~file:"ascii.op" "café" in
  check (List.length non_ascii_name.diagnostics=1) "lexer did not reject a non-ASCII identifier as one character";
  let warning_span : Opal_span.t = {file="warning.op";start_pos={offset=0;line=1;column=2};end_pos={offset=2;line=1;column=4}} in
  let warning=Opal_diagnostic.warning ~code:"style001" ~span:warning_span ~notes:["use the canonical spelling"] "nonstandard spelling" in
  let rendered=Opal_diagnostic.render_many ~source:"abc" [warning] in
  check (contains rendered "warning[style001]" && contains rendered "abc" && contains rendered "^^") "diagnostic renderer omitted source context or code";
  check (contains rendered "note: use the canonical spelling") "diagnostic renderer omitted explanatory note";
  check (not(Opal_diagnostic.has_errors [warning])) "a warning was counted as an error";
  let strict_diagnostics=Opal_diagnostic.promote_warnings [warning] in
  check (Opal_diagnostic.has_errors strict_diagnostics && Opal_diagnostic.count Opal_diagnostic.Warning strict_diagnostics=0) "strict mode did not promote warnings";
  let error=Opal_diagnostic.error ~span:warning_span "sample error" in
  check (Opal_diagnostic.has_errors [warning;error]) "diagnostic engine failed to detect errors";
  let many=Opal_diagnostic.render_many ~source:"abc" [warning;error] in
  check (contains many "1 error, 1 warning") "diagnostic renderer omitted aggregate counts";
  let main_source="/// program entry\nfn! main(): u8 { return 0 }" in
  let main_tokens=Opal_lexer.lex ~file:"main.op" main_source in
  let main_parse=Opal_parser.parse main_tokens.tokens in
  check (main_parse.diagnostics=[]) "parser rejected the documented main syntax";
  (match main_parse.program with
   | [{name="main";permission=Opal_ast.General_effects;parameters=[];return_type=Some(Unsigned 8);body=[Return(Some(Integer{negative=false;digits="0";_}),_)];documentation=[" program entry"];_}]->()
   | _->failwith "parser built the wrong AST for main");
  let inferred="fn! main() { return 0 }" in
  let inferred_parse=Opal_parser.parse (Opal_lexer.lex ~file:"inferred.op" inferred).tokens in
  check (inferred_parse.diagnostics=[]) "parser rejected main with inferred return type";
  check ((Opal_compiler.compile_source ~file:"main.op" main_source).diagnostics=[]) "compiler pipeline rejected valid front-end syntax";
  (match Opal_compiler.emit_with Opal_llvm_backend.backend (Opal_compiler.compile_source ~file:"main.op" main_source) with
   | Ok (Opal_backend.Llvm_ir text) -> check (contains text "@opal_main" && contains text "zext i8") "LLVM entry adapter did not preserve Opal main's u8 ABI"
   | _->failwith "pipeline did not lower the typed AST to LLVM");
  let typed_parameter="fn calculate(value: i16): i32 { return -2 }" in
  let parameter_parse=Opal_parser.parse (Opal_lexer.lex ~file:"parameter.op" typed_parameter).tokens in
  (match parameter_parse.program with
   | [{name="calculate";parameters=[{name="value";typ=Some(Signed 16);_}];return_type=Some(Signed 32);body=[Return(Some(Unary_negate(Integer{negative=false;digits="2";_},_)),_)];_}]->check (parameter_parse.diagnostics=[]) "parser diagnosed valid typed function"
   | _->failwith "parser failed to retain parameter and signed integer types");
  let inferred_parameter="fn identity(value): u8 { return value }" in
  let inferred_parameter_parse=Opal_parser.parse (Opal_lexer.lex ~file:"inferred-parameter.op" inferred_parameter).tokens in
  (match inferred_parameter_parse.program with [{parameters=[{name="value";typ=None;_}];_}]->check (inferred_parameter_parse.diagnostics=[]) "parser diagnosed unannotated parameter"
   | _->failwith "parser failed to preserve an unannotated parameter for inference");
  let nested="fn! main(): u8 { { return 0 } }" in
  let nested_parse=Opal_parser.parse (Opal_lexer.lex ~file:"nested.op" nested).tokens in
  (match nested_parse.program with [{body=[Block([Return _],_)];_}]->()|_->failwith "parser failed to preserve nested lexical scope");
  let calls="fn identity(value: u8): u8 { return value } fn! main(): u8 { return identity(0) }" in
  let calls_parse=Opal_parser.parse (Opal_lexer.lex ~file:"calls.op" calls).tokens in
  (match calls_parse.program with
   | [{name="identity";body=[Return(Some(Name("value",_)),_)];_};{name="main";body=[Return(Some(Call("identity",[Integer _],_)),_)];_}]->check (calls_parse.diagnostics=[]) "parser diagnosed valid parameter reference and function call"
   | _->failwith "parser failed to parse function calls and parameter references");
  let semicolon="fn! main(): u8 { return 0; }" in
  check ((Opal_parser.parse (Opal_lexer.lex ~file:"semicolon.op" semicolon).tokens).diagnostics<>[]) "parser accepted a semicolon";
  let multiple_errors=Opal_compiler.compile_source ~file:"multiple-errors.op" "fn main() {\n  return 0;\n}\n" in
  let codes=List.filter_map(fun diagnostic->diagnostic.Opal_diagnostic.code)multiple_errors.diagnostics in
  check (List.mem "P0024" codes && List.mem "S0001" codes)
    "compiler did not report the semicolon and invalid main effect permission in one pass";
  let rendered=Opal_diagnostic.render_many ~source:"fn main() {\n  return 0;\n}\n" multiple_errors.diagnostics in
  check (contains rendered "remove the semicolon" && contains rendered "program entry point must be declared with 'fn!'" && contains rendered "general effect permission")
    "compiler diagnostics did not explain both errors and the reason for fn! on main";
  let recovered_errors=Opal_compiler.compile_source ~file:"recovered-errors.op"
      "fn! main() { return ) return ] return 0 }" in
  let recovered_codes=List.filter_map(fun diagnostic->diagnostic.Opal_diagnostic.code)recovered_errors.diagnostics in
  check (List.length(List.filter((=)"P0014")recovered_codes)=2 && not(List.mem "S0022" recovered_codes))
    "parser did not recover across multiple malformed statements without cascading a missing-return error";
  let recovery="?\nfn! main() { return 0 }" in
  let recovery_parse=Opal_parser.parse (Opal_lexer.lex ~file:"recovery.op" recovery).tokens in
  check (List.length recovery_parse.diagnostics=1 && List.length recovery_parse.program=1) "parser did not recover at the next function declaration";
  let ir_compilation=Opal_compiler.compile_source ~file:"native.op" "fn! main(): u8 { return 42 }" in
  let llvm=match Opal_llvm_backend.emit ir_compilation.ir with Ok text->text|Error e->failwith e in
  check (contains llvm "ret i8 42" && contains llvm "zext i8") "LLVM backend emitted no useful module or entry adapter";
  let custom_backend : Opal_backend.t = {name="test";emit=(fun module_->if module_=[] then Error "empty IR" else Ok(Opal_backend.Llvm_ir "test"))} in
  (match Opal_compiler.emit_with custom_backend {ast=[];typed_ast=[];ir=ir_compilation.ir;diagnostics=[]} with Ok(Opal_backend.Llvm_ir "test")->()|_->failwith "pipeline ignored pluggable backend");
  List.iter (fun code ->
    let source=Printf.sprintf "fn! main(): u8 { return %d }" code in
    let compiled=Opal_compiler.compile_source ~file:"native.op" source in
    check (compiled.diagnostics=[]) "valid native main did not compile semantically";
    let text=match Opal_llvm_backend.emit compiled.ir with Ok text->text|Error e->failwith e in
    let native=Filename.temp_file "opal-native-test-" "" in
    Fun.protect ~finally:(fun()->try Sys.remove native with _->()) (fun()->
      let rc=Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:native text in
      check (rc=0) "native compilation or linking failed";
      let pid=Unix.create_process native [|native|] Unix.stdin Unix.stdout Unix.stderr in
      let _,status=Unix.waitpid [] pid in
      check (status=Unix.WEXITED code) (Printf.sprintf "native executable returned the wrong status for %d" code))) [0;42;255];
  let call_source="fn identity(value: u8): u8 { return value } fn! main(): u8 { return identity(42) }" in
  let called=Opal_compiler.compile_source ~file:"call.op" call_source in
  let called_llvm=match Opal_llvm_backend.emit called.ir with Ok text->text|Error e->failwith e in
  check (contains called_llvm "@opal.fn.identity" && contains called_llvm "call i8 @opal.fn.identity") "function call lowering failed";
  let malformed_ir = [{Opal_ir.name="main";permission=Opal_ir.General_effects;parameters=[];result=Opal_ir.Unsigned 8;
    body=[Opal_ir.Return(Some(Opal_ir.Parameter{name="missing";typ=Opal_ir.Unsigned 8;span=warning_span}),warning_span)];span=warning_span}] in
  (match Opal_ir.verify malformed_ir with Error messages when List.exists (fun message -> contains message "unknown parameter 'missing'") messages -> ()
   | _ -> failwith "backend-independent IR verifier accepted an undeclared parameter");
  let verify_fails needle module_ = match Opal_ir.verify module_ with
    | Error messages when List.exists (fun message -> contains message needle) messages -> ()
    | _ -> failwith ("backend-independent IR verifier missed: "^needle) in
  let constant typ value = Opal_ir.Integer_constant {negative=false;digits=string_of_int value;typ;span=warning_span} in
  let main_with body = {Opal_ir.name="main";permission=Opal_ir.General_effects;parameters=[];result=Opal_ir.Unsigned 8;body;span=warning_span} in
  verify_fails "unreachable statement" [main_with [Opal_ir.Return(Some(constant (Opal_ir.Unsigned 8) 0),warning_span);
    Opal_ir.Return(Some(constant (Opal_ir.Unsigned 8) 42),warning_span)]];
  verify_fails "unreachable statement" [main_with [Opal_ir.Block([
    Opal_ir.Return(Some(constant (Opal_ir.Unsigned 8) 0),warning_span)],warning_span);
    Opal_ir.Return(Some(constant (Opal_ir.Unsigned 8) 42),warning_span)]];
  let pure_bad={Opal_ir.name="pure_bad";permission=Opal_ir.Pure;parameters=[];result=Opal_ir.Unsigned 8;
    body=[Opal_ir.Return(Some(Opal_ir.Call{callee="effectful";arguments=[];typ=Opal_ir.Unsigned 8;span=warning_span}),warning_span)];span=warning_span} in
  let effectful={Opal_ir.name="effectful";permission=Opal_ir.General_effects;parameters=[];result=Opal_ir.Unsigned 8;
    body=[Opal_ir.Return(Some(constant (Opal_ir.Unsigned 8) 0),warning_span)];span=warning_span} in
  verify_fails "pure IR function calls an effectful function" [pure_bad;effectful;main_with [Opal_ir.Return(Some(constant (Opal_ir.Unsigned 8) 0),warning_span)]];
  verify_fails "unknown function 'absent'" [main_with [Opal_ir.Return(Some(Opal_ir.Call{callee="absent";arguments=[];typ=Opal_ir.Unsigned 8;span=warning_span}),warning_span)]];
  let helper={Opal_ir.name="helper";permission=Opal_ir.Pure;parameters=[{Opal_ir.name="value";typ=Opal_ir.Unsigned 16;span=warning_span}];result=Opal_ir.Unsigned 16;
    body=[Opal_ir.Return(Some(Opal_ir.Parameter{name="value";typ=Opal_ir.Unsigned 16;span=warning_span}),warning_span)];span=warning_span} in
  verify_fails "argument type mismatch" [helper;main_with [Opal_ir.Return(Some(Opal_ir.Call{callee="helper";arguments=[constant (Opal_ir.Unsigned 8) 1];typ=Opal_ir.Unsigned 8;span=warning_span}),warning_span)]];
  let native_call=Filename.temp_file "opal-call-test-" "" in
  Fun.protect ~finally:(fun()->try Sys.remove native_call with _->()) (fun()->
    check (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:native_call called_llvm=0) "native function-call program failed to link";
    let pid=Unix.create_process native_call [|native_call|] Unix.stdin Unix.stdout Unix.stderr in
    let _,status=Unix.waitpid [] pid in
    check (status=Unix.WEXITED 42) "native function-call program returned an unexpected status");
  let orthogonality_source = "/// Passes a value through a pure function with globally inferred types.\nfn identity(value) { /* outer /* nested */ comment */ { return value } }\nfn pass_through(value: u8) { return identity(value) }\nfn! effectful_bridge(value) { { return pass_through(value) } }\nfn! main() { return effectful_bridge(42) }\n" in
  let orthogonal = Opal_compiler.compile_source ~file:"orthogonality.op" orthogonality_source in
  check (orthogonal.diagnostics=[]) "combined functions, effects, inference, scopes, comments, and main did not compose";
  (match orthogonal.typed_ast with
   | [{typed_name="identity";typed_parameters=[{typed_type=Unsigned 8;_}];typed_return_type=Unsigned 8;typed_documentation=[_];_};
      {typed_name="pass_through";typed_parameters=[{typed_type=Unsigned 8;_}];typed_return_type=Unsigned 8;_};
      {typed_name="effectful_bridge";typed_permission=General_effects;typed_parameters=[{typed_type=Unsigned 8;_}];typed_return_type=Unsigned 8;_};
      {typed_name="main";typed_permission=General_effects;typed_return_type=Unsigned 8;_}] -> ()
   | _ -> failwith "combined program did not infer and preserve its function types/effects/documentation");
  let orthogonal_exe=Filename.temp_file "opal-orthogonality-test-" "" in
  Fun.protect ~finally:(fun()->try Sys.remove orthogonal_exe with _->()) (fun()->
    let text=match Opal_llvm_backend.emit orthogonal.ir with Ok text->text|Error e->failwith e in
    check (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:orthogonal_exe text=0)
      "combined orthogonality proof did not link to a native executable";
    let pid=Unix.create_process orthogonal_exe [|orthogonal_exe|] Unix.stdin Unix.stdout Unix.stderr in
    let _,status=Unix.waitpid [] pid in
    check (status=Unix.WEXITED 42) "combined orthogonality proof produced the wrong exit code");
  let primitive_source = "fn hexadecimal(): u16 { return 0x1A_2B }\nfn binary(): u8 { return 0b1010_0101 }\nfn octal(): u16 { return 0o755 }\nfn decimal_float(): f64 { return 3.141_592_653_589_793 }\nfn hexadecimal_float(): f32 { return 0x1.fp3 }\nfn nan_value(): f64 { return f64.NAN }\nfn infinity_value(): f32 { return f32.INFINITY }\nfn enabled(): bool { return true }\nfn rocket(): char { return '\\u{1F680}' }\nfn! no_value(): void { return }\nfn! consume_unit(unit: void): void { return }\nfn! main() { consume_unit(no_value()) return 42 }\n" in
  let primitive_program=Opal_compiler.compile_source ~file:"primitive-types.op" primitive_source in
  check(primitive_program.diagnostics=[]) "primitive type integration program failed semantic analysis";
  let primitive_llvm=match Opal_llvm_backend.emit primitive_program.ir with Ok text->text|Error e->failwith("primitive type IR did not verify: "^e) in
  check (contains primitive_llvm "define float @opal.fn.hexadecimal_float" && contains primitive_llvm "define i1 @opal.fn.enabled"
    && contains primitive_llvm "define i32 @opal.fn.rocket" && contains primitive_llvm "ret void")
    "primitive types were not mapped to their LLVM scalar representations";
  let rounding=Opal_compiler.compile_source ~file:"rounding.op" "fn tie(): f32 { return 1.000000059604644775390626 } fn! main() { return 0 }" in
  check(rounding.diagnostics=[]) "valid f32 halfway-neighbor literal failed semantic analysis";
  let rounding_llvm=match Opal_llvm_backend.emit rounding.ir with Ok text->text|Error e->failwith e in
  check (contains rounding_llvm "ret float 0x3FF0000020000000")
    "f32 literal conversion double-rounded a value just above a halfway point";
  let primitive_exe=Filename.temp_file "opal-primitives-test-" "" in
  Fun.protect ~finally:(fun()->try Sys.remove primitive_exe with _->()) (fun()->
    check (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:primitive_exe primitive_llvm=0)
      "primitive type module did not assemble and link";
    let pid=Unix.create_process primitive_exe [|primitive_exe|] Unix.stdin Unix.stdout Unix.stderr in
    let _,status=Unix.waitpid [] pid in
    check (status=Unix.WEXITED 42) "primitive type executable returned the wrong exit code");
  print_endline "compiler infrastructure tests passed"
