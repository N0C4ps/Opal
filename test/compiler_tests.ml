let check condition message = if not condition then failwith message

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec search i = i + n <= h && (String.sub haystack i n = needle || search (i + 1)) in
  search 0

let () =
  let lexed = Opal_lexer.lex ~file:"tokens.op" "alpha 123 \"text\" +" in
  check (lexed.diagnostics = []) "lexer rejected basic token classes";
  (match lexed.tokens with
  | [
   { kind = Opal_token.Word "alpha"; _ };
   { kind = Number "123"; _ };
   { kind = Quoted "text"; _ };
   { kind = Symbol "+"; _ };
   { kind = Eof; _ };
  ] ->
      ()
  | _ -> failwith "lexer did not preserve generic token classes");
  let operator_tokens = Opal_lexer.lex ~file:"operators.op" "== != <= >= << >> ++ -- && || ^ ~" in
  check
    (operator_tokens.diagnostics = []
    && List.map (fun token -> token.Opal_token.kind) operator_tokens.tokens
       = [
           Symbol "==";
           Symbol "!=";
           Symbol "<=";
           Symbol ">=";
           Symbol "<<";
           Symbol ">>";
           Symbol "++";
           Symbol "--";
           Symbol "&&";
           Symbol "||";
           Symbol "^";
           Symbol "~";
           Eof;
         ])
    "lexer failed to recognize the closed operator tokens";
  let range_tokens = Opal_lexer.lex ~file:"ranges.op" "0..4 0..=4" in
  check
    (range_tokens.diagnostics = []
    && List.map (fun t -> t.Opal_token.kind) range_tokens.tokens
       = [ Number "0"; Symbol ".."; Number "4"; Number "0"; Symbol "..="; Number "4"; Eof ])
    "lexer did not separate integer literals from exclusive/inclusive range operators";
  let element_tokens = Opal_lexer.lex ~file:"elements.op" "t.0.1 t.12 1.5 pair.0" in
  check
    (element_tokens.diagnostics = []
    && List.map (fun t -> t.Opal_token.kind) element_tokens.tokens
       = [
           Word "t";
           Symbol ".";
           Number "0";
           Symbol ".";
           Number "1";
           Word "t";
           Symbol ".";
           Number "12";
           Number "1.5";
           Word "pair";
           Symbol ".";
           Number "0";
           Eof;
         ])
    "lexer did not split tuple element access into name, dot and integer tokens";
  let comment_lex =
    Opal_lexer.lex ~file:"comments.op"
      "alpha // ignored\n/// summary\nbeta /* outer /* nested */ end */ gamma"
  in
  check (comment_lex.diagnostics = []) "lexer rejected valid line or nested block comments";
  (match comment_lex.tokens with
  | [
   { kind = Opal_token.Word "alpha"; _ };
   { kind = Doc_comment " summary"; _ };
   { kind = Word "beta"; _ };
   { kind = Word "gamma"; _ };
   { kind = Eof; _ };
  ] ->
      ()
  | _ -> failwith "lexer did not discard comments or preserve doc comments");
  let unclosed_comment = Opal_lexer.lex ~file:"comments.op" "/* outer /* inner */" in
  check
    (Opal_diagnostic.has_errors unclosed_comment.diagnostics)
    "lexer accepted unterminated nested block comment";
  let lexical_error = Opal_lexer.lex ~file:"location.op" "\n  `" in
  (match lexical_error.diagnostics with
  | [ { Opal_diagnostic.span = Some { Opal_span.start_pos = { line = 2; column = 3; _ }; _ }; _ } ]
    ->
      ()
  | _ -> failwith "lexer did not report a precise source location");
  let non_ascii_name = Opal_lexer.lex ~file:"ascii.op" "café" in
  check
    (List.length non_ascii_name.diagnostics = 1)
    "lexer did not reject a non-ASCII identifier as one character";
  let warning_span : Opal_span.t =
    {
      file = "warning.op";
      start_pos = { offset = 0; line = 1; column = 2 };
      end_pos = { offset = 2; line = 1; column = 4 };
    }
  in
  let warning =
    Opal_diagnostic.warning ~code:"style001" ~span:warning_span
      ~notes:[ "use the canonical spelling" ] "nonstandard spelling"
  in
  let rendered = Opal_diagnostic.render_many ~source:"abc" [ warning ] in
  check
    (contains rendered "warning[style001]" && contains rendered "abc" && contains rendered "^^")
    "diagnostic renderer omitted source context or code";
  check
    (contains rendered "note: use the canonical spelling")
    "diagnostic renderer omitted explanatory note";
  check (not (Opal_diagnostic.has_errors [ warning ])) "a warning was counted as an error";
  let strict_diagnostics = Opal_diagnostic.promote_warnings [ warning ] in
  check
    (Opal_diagnostic.has_errors strict_diagnostics
    && Opal_diagnostic.count Opal_diagnostic.Warning strict_diagnostics = 0)
    "strict mode did not promote warnings";
  let error = Opal_diagnostic.error ~span:warning_span "sample error" in
  check (Opal_diagnostic.has_errors [ warning; error ]) "diagnostic engine failed to detect errors";
  let many = Opal_diagnostic.render_many ~source:"abc" [ warning; error ] in
  check (contains many "1 error, 1 warning") "diagnostic renderer omitted aggregate counts";
  let main_source = "/// program entry\nfn! main(): u8 { return 0 }" in
  let main_tokens = Opal_lexer.lex ~file:"main.op" main_source in
  let main_parse = Opal_parser.parse main_tokens.tokens in
  check (main_parse.diagnostics = []) "parser rejected the documented main syntax";
  (match main_parse.program with
  | [
   {
     name = "main";
     permission = Opal_ast.General_effects;
     parameters = [];
     return_type = Some (Unsigned 8);
     body = [ Return (Some (Integer { negative = false; digits = "0"; _ }), _) ];
     documentation = [ " program entry" ];
     _;
   };
  ] ->
      ()
  | _ -> failwith "parser built the wrong AST for main");
  let inferred = "fn! main() { return 0 }" in
  let inferred_parse = Opal_parser.parse (Opal_lexer.lex ~file:"inferred.op" inferred).tokens in
  check (inferred_parse.diagnostics = []) "parser rejected main with inferred return type";
  check
    ((Opal_compiler.compile_source ~file:"main.op" main_source).diagnostics = [])
    "compiler pipeline rejected valid front-end syntax";
  (match
     Opal_compiler.emit_with Opal_llvm_backend.backend
       (Opal_compiler.compile_source ~file:"main.op" main_source)
   with
  | Ok (Opal_backend.Llvm_ir text) ->
      check
        (contains text "@opal_main" && contains text "zext i8")
        "LLVM entry adapter did not preserve Opal main's u8 ABI"
  | _ -> failwith "pipeline did not lower the typed AST to LLVM");
  let folded_conditionals =
    Opal_compiler.compile_source ~file:"folded-if.op"
      "fn static_choice() { return true } fn pure_probe(): bool { if true { return true } else { \
       debug_print(\"dead pure effect\") return false } } fn! main() { if static_choice() { \
       debug_print(\"kept effect\") } else { debug_print(\"dead effect\") } return if \
       static_choice() { give 7 } else { give 8 } }"
  in
  check
    (not (Opal_diagnostic.has_errors folded_conditionals.diagnostics))
    "constant conditions or dead-branch effect suppression failed semantic analysis";
  let folded_llvm =
    match Opal_compiler.emit_with Opal_llvm_backend.backend folded_conditionals with
    | Ok (Opal_backend.Llvm_ir text) -> text
    | Error e -> failwith ("constant conditional failed to lower to LLVM: " ^ e)
    | _ -> failwith "constant conditional selected unexpected backend output"
  in
  check
    (contains folded_llvm "\\6B\\65\\70\\74\\20\\65\\66\\66\\65\\63\\74"
    && (not (contains folded_llvm "\\64\\65\\61\\64\\20\\65\\66\\66\\65\\63\\74"))
    && not (contains folded_llvm "\\64\\65\\61\\64\\20\\70\\75\\72\\65"))
    "constant branch elimination retained dead code or removed the selected effect";
  check
    (contains folded_llvm "ret i8 7" && not (contains folded_llvm "ret i8 8"))
    "compile-time if expression did not fold to the selected branch result";
  let typed_parameter = "fn calculate(value: i16): i32 { return -2 }" in
  let parameter_parse =
    Opal_parser.parse (Opal_lexer.lex ~file:"parameter.op" typed_parameter).tokens
  in
  (match parameter_parse.program with
  | [
   {
     name = "calculate";
     parameters = [ { name = "value"; typ = Some (Signed 16); _ } ];
     return_type = Some (Signed 32);
     body = [ Return (Some (Unary_negate (Integer { negative = false; digits = "2"; _ }, _)), _) ];
     _;
   };
  ] ->
      check (parameter_parse.diagnostics = []) "parser diagnosed valid typed function"
  | _ -> failwith "parser failed to retain parameter and signed integer types");
  let inferred_parameter = "fn identity(value: u8): u8 { return value }" in
  let inferred_parameter_parse =
    Opal_parser.parse (Opal_lexer.lex ~file:"inferred-parameter.op" inferred_parameter).tokens
  in
  (match inferred_parameter_parse.program with
  | [
   { parameters = [ { name = "value"; typ = Some (Unsigned 8); mutable_parameter = false; _ } ]; _ };
  ] ->
      check (inferred_parameter_parse.diagnostics = []) "parser diagnosed typed parameter"
  | _ -> failwith "parser failed to preserve an explicitly typed parameter");
  let untyped_parameter = "fn identity(value) { return value }" in
  let untyped_parameter_parse =
    Opal_parser.parse (Opal_lexer.lex ~file:"untyped-parameter.op" untyped_parameter).tokens
  in
  check
    (List.exists
       (fun d -> d.Opal_diagnostic.code = Some "P0015")
       untyped_parameter_parse.diagnostics)
    "parser accepted a parameter without its required explicit type";
  let nested = "fn! main(): u8 { { return 0 } }" in
  let nested_parse = Opal_parser.parse (Opal_lexer.lex ~file:"nested.op" nested).tokens in
  (match nested_parse.program with
  | [ { body = [ Block ([ Return _ ], _) ]; _ } ] -> ()
  | _ -> failwith "parser failed to preserve nested lexical scope");
  let calls = "fn identity(value: u8): u8 { return value } fn! main(): u8 { return identity(0) }" in
  let calls_parse = Opal_parser.parse (Opal_lexer.lex ~file:"calls.op" calls).tokens in
  (match calls_parse.program with
  | [
   { name = "identity"; body = [ Return (Some (Name ("value", _)), _) ]; _ };
   { name = "main"; body = [ Return (Some (Call ("identity", [ Integer _ ], _)), _) ]; _ };
  ] ->
      check (calls_parse.diagnostics = [])
        "parser diagnosed valid parameter reference and function call"
  | _ -> failwith "parser failed to parse function calls and parameter references");
  let parse_expression text =
    Opal_parser.parse
      (Opal_lexer.lex ~file:"expression.op"
         ("fn calculate(a: i32, b: i32, c: i32): i32 { return " ^ text ^ " }"))
        .tokens
  in
  let arithmetic_precedence = parse_expression "a + b * c" in
  (match arithmetic_precedence.program with
  | [
   {
     body =
       [
         Return
           ( Some
               (Binary
                  {
                    operator = Add;
                    left = Name ("a", _);
                    right =
                      Binary { operator = Multiply; left = Name ("b", _); right = Name ("c", _); _ };
                    _;
                  }),
             _ );
       ];
     _;
   };
  ] ->
      check
        (arithmetic_precedence.diagnostics = [])
        "parser rejected ordinary arithmetic precedence"
  | _ -> failwith "multiplication did not bind more tightly than addition");
  let left_associative = parse_expression "a - b - c" in
  (match left_associative.program with
  | [
   {
     body =
       [
         Return
           ( Some
               (Binary
                  {
                    operator = Subtract;
                    left = Binary { operator = Subtract; _ };
                    right = Name ("c", _);
                    _;
                  }),
             _ );
       ];
     _;
   };
  ] ->
      ()
  | _ -> failwith "subtraction was not parsed left-associatively");
  let bitwise_precedence = parse_expression "a & b == c" in
  (match bitwise_precedence.program with
  | [
   {
     body =
       [
         Return
           (Some (Binary { operator = Equal; left = Binary { operator = Bitwise_and; _ }; _ }), _);
       ];
     _;
   };
  ] ->
      check
        (bitwise_precedence.diagnostics = [])
        "parser rejected bitwise operations before a comparison"
  | _ -> failwith "bitwise operators did not bind more tightly than comparisons");
  let not_grouping = parse_expression "not (a < b)" in
  (match not_grouping.program with
  | [
   {
     body =
       [
         Return (Some (Unary (Logical_not, Grouped (Binary { operator = Less_than; _ }, _), _)), _);
       ];
     _;
   };
  ] ->
      check (not_grouping.diagnostics = []) "parser rejected explicitly grouped logical negation"
  | _ -> failwith "not did not preserve unary binding and explicit comparison grouping");
  List.iter
    (fun (source, code) ->
      let parsed = parse_expression source in
      check
        (List.exists
           (fun diagnostic -> diagnostic.Opal_diagnostic.code = Some code)
           parsed.diagnostics)
        ("parser accepted an invalid operator combination: " ^ source ^ "; codes: "
        ^ String.concat ","
            (List.filter_map (fun diagnostic -> diagnostic.Opal_diagnostic.code) parsed.diagnostics)
        ))
    [
      ("a < b < c", "P0033");
      ("a | b & c", "P0036");
      ("a or b and c", "P0035");
      ("a & 0xFF + 1", "P0034");
      ("1 << 4 + 1", "P0034");
      ("+5", "P0030");
      ("++a", "P0031");
      ("a--", "P0031");
      ("a && b", "P0032");
    ];
  List.iter
    (fun (source, expected) ->
      let parsed = parse_expression source in
      check (parsed.diagnostics = []) ("parser rejected explicit grouping: " ^ source);
      match parsed.program with
      | [ { body = [ Return (Some (Binary node), _) ]; _ } ] ->
          let preserved =
            match (source, node.operator, node.left, node.right) with
            | "(1 << 4) + 1", Add, Grouped (Binary { operator = Shift_left; _ }, _), Integer _ ->
                true
            | "1 << (4 + 1)", Shift_left, Integer _, Grouped (Binary { operator = Add; _ }, _) ->
                true
            | _ -> false
          in
          check preserved ("parser did not preserve the explicit group: " ^ expected)
      | _ -> failwith ("parser did not preserve explicit grouping: " ^ expected))
    [ ("(1 << 4) + 1", "shift then add"); ("1 << (4 + 1)", "add shift amount") ];
  let semicolon = "fn! main(): u8 { return 0; }" in
  check
    ((Opal_parser.parse (Opal_lexer.lex ~file:"semicolon.op" semicolon).tokens).diagnostics <> [])
    "parser accepted a semicolon";
  let multiple_errors =
    Opal_compiler.compile_source ~file:"multiple-errors.op" "fn main() {\n  return 0;\n}\n"
  in
  let codes =
    List.filter_map (fun diagnostic -> diagnostic.Opal_diagnostic.code) multiple_errors.diagnostics
  in
  check
    (List.mem "P0024" codes && List.mem "S0001" codes)
    "compiler did not report the semicolon and invalid main effect permission in one pass";
  let rendered =
    Opal_diagnostic.render_many ~source:"fn main() {\n  return 0;\n}\n" multiple_errors.diagnostics
  in
  check
    (contains rendered "remove the semicolon"
    && contains rendered "program entry point must be declared with 'fn!'"
    && contains rendered "general effect permission")
    "compiler diagnostics did not explain both errors and the reason for fn! on main";
  let recovered_errors =
    Opal_compiler.compile_source ~file:"recovered-errors.op"
      "fn! main() { return ) return ] return 0 }"
  in
  let recovered_codes =
    List.filter_map (fun diagnostic -> diagnostic.Opal_diagnostic.code) recovered_errors.diagnostics
  in
  check
    (List.length (List.filter (( = ) "P0014") recovered_codes) = 2
    && not (List.mem "S0022" recovered_codes))
    "parser did not recover across multiple malformed statements without cascading a \
     missing-return error";
  let recovery = "?\nfn! main() { return 0 }" in
  let recovery_parse = Opal_parser.parse (Opal_lexer.lex ~file:"recovery.op" recovery).tokens in
  check
    (List.length recovery_parse.diagnostics = 1 && List.length recovery_parse.program = 1)
    "parser did not recover at the next function declaration";
  let ir_compilation =
    Opal_compiler.compile_source ~file:"native.op" "fn! main(): u8 { return 42 }"
  in
  let llvm =
    match Opal_llvm_backend.emit ir_compilation.ir with Ok text -> text | Error e -> failwith e
  in
  check
    (contains llvm "ret i8 42" && contains llvm "zext i8")
    "LLVM backend emitted no useful module or entry adapter";
  let custom_backend : Opal_backend.t =
    {
      name = "test";
      emit =
        (fun module_ -> if module_ = [] then Error "empty IR" else Ok (Opal_backend.Llvm_ir "test"));
    }
  in
  (match
     Opal_compiler.emit_with custom_backend
       {
         ast = [];
         typed_ast = { typed_constants = []; typed_functions = [] };
         ir = ir_compilation.ir;
         diagnostics = [];
       }
   with
  | Ok (Opal_backend.Llvm_ir "test") -> ()
  | _ -> failwith "pipeline ignored pluggable backend");
  List.iter
    (fun code ->
      let source = Printf.sprintf "fn! main(): u8 { return %d }" code in
      let compiled = Opal_compiler.compile_source ~file:"native.op" source in
      check (compiled.diagnostics = []) "valid native main did not compile semantically";
      let text =
        match Opal_llvm_backend.emit compiled.ir with Ok text -> text | Error e -> failwith e
      in
      let native = Filename.temp_file "opal-native-test-" "" in
      Fun.protect
        ~finally:(fun () -> try Sys.remove native with _ -> ())
        (fun () ->
          let rc = Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:native text in
          check (rc = 0) "native compilation or linking failed";
          let pid = Unix.create_process native [| native |] Unix.stdin Unix.stdout Unix.stderr in
          let _, status = Unix.waitpid [] pid in
          check (status = Unix.WEXITED code)
            (Printf.sprintf "native executable returned the wrong status for %d" code)))
    [ 0; 42; 255 ];
  let call_source =
    "fn identity(value: u8): u8 { return value } fn! main(): u8 { return identity(42) }"
  in
  let called = Opal_compiler.compile_source ~file:"call.op" call_source in
  let called_llvm =
    match Opal_llvm_backend.emit called.ir with Ok text -> text | Error e -> failwith e
  in
  check
    (contains called_llvm "@opal.fn.identity" && contains called_llvm "call i8 @opal.fn.identity")
    "function call lowering failed";
  let malformed_ir =
    [
      {
        Opal_ir.name = "main";
        permission = Opal_ir.General_effects;
        parameters = [];
        result = Opal_ir.Unsigned 8;
        is_external = false;
        body =
          [
            Opal_ir.Return
              ( Some
                  (Opal_ir.Parameter
                     { name = "missing"; typ = Opal_ir.Unsigned 8; span = warning_span }),
                warning_span );
          ];
        span = warning_span;
      };
    ]
  in
  (match Opal_ir.verify malformed_ir with
  | Error messages
    when List.exists (fun message -> contains message "unknown parameter 'missing'") messages ->
      ()
  | _ -> failwith "backend-independent IR verifier accepted an undeclared parameter");
  let verify_fails needle module_ =
    match Opal_ir.verify module_ with
    | Error messages when List.exists (fun message -> contains message needle) messages -> ()
    | _ -> failwith ("backend-independent IR verifier missed: " ^ needle)
  in
  let constant typ value =
    Opal_ir.Integer_constant
      { negative = false; digits = string_of_int value; typ; span = warning_span }
  in
  let main_with body =
    {
      Opal_ir.name = "main";
      permission = Opal_ir.General_effects;
      parameters = [];
      result = Opal_ir.Unsigned 8;
      is_external = false;
      body;
      span = warning_span;
    }
  in
  let bool value = Opal_ir.Boolean_constant { value; span = warning_span } in
  let branch ?condition ?result body : Opal_ir.conditional_branch =
    { condition; body; result; span = warning_span }
  in
  let valid_branch_local =
    Opal_ir.Conditional
      {
        is_expression = true;
        typ = Opal_ir.Unsigned 8;
        conditional_span = warning_span;
        branches =
          [
            branch ~condition:(bool true)
              ~result:
                (Opal_ir.Local_variable
                   { id = 91; name = "branch_value"; typ = Opal_ir.Unsigned 8; span = warning_span })
              [
                Opal_ir.Define_local
                  {
                    id = 91;
                    name = "branch_value";
                    kind = Opal_ast.Immutable;
                    typ = Opal_ir.Unsigned 8;
                    initial_value = Some (constant (Opal_ir.Unsigned 8) 7);
                    span = warning_span;
                  };
              ];
            branch ~result:(constant (Opal_ir.Unsigned 8) 0) [];
          ];
      }
  in
  (match
     Opal_ir.verify [ main_with [ Opal_ir.Return (Some valid_branch_local, warning_span) ] ]
   with
  | Ok () -> ()
  | Error messages ->
      failwith
        ("IR rejected a result using a local declared in its branch: " ^ String.concat "; " messages));
  let invalid_conditional ?(is_expression = true) ?(typ = Opal_ir.Unsigned 8) branches =
    Opal_ir.Conditional { branches; typ; is_expression; conditional_span = warning_span }
  in
  verify_fails "non-bool condition"
    [
      main_with
        [
          Opal_ir.Return
            ( Some
                (invalid_conditional
                   [
                     branch ~condition:(constant (Opal_ir.Unsigned 8) 1)
                       ~result:(constant (Opal_ir.Unsigned 8) 0) [];
                     branch ~result:(constant (Opal_ir.Unsigned 8) 0) [];
                   ]),
              warning_span );
        ];
    ];
  verify_fails "requires a final else"
    [
      main_with
        [
          Opal_ir.Return
            ( Some
                (invalid_conditional
                   [ branch ~condition:(bool true) ~result:(constant (Opal_ir.Unsigned 8) 1) [] ]),
              warning_span );
        ];
    ];
  verify_fails "result type mismatch"
    [
      main_with
        [
          Opal_ir.Return
            ( Some
                (invalid_conditional
                   [
                     branch ~condition:(bool true) ~result:(constant (Opal_ir.Unsigned 8) 1) [];
                     branch ~result:(constant (Opal_ir.Unsigned 16) 2) [];
                   ]),
              warning_span );
        ];
    ];
  let bad_shift_function =
    {
      Opal_ir.name = "bad_shift";
      permission = Opal_ir.Pure;
      parameters =
        [
          {
            Opal_ir.name = "count";
            typ = Opal_ir.Signed 32;
            mutable_parameter = false;
            owned_parameter = false;
            local_id = -1;
            span = warning_span;
          };
        ];
      result = Opal_ir.Unsigned 8;
      is_external = false;
      body =
        [
          Opal_ir.Return
            ( Some
                (Opal_ir.Binary
                   {
                     left = constant (Opal_ir.Unsigned 8) 1;
                     operator = Opal_ir.Shift_left;
                     right =
                       Opal_ir.Parameter
                         { name = "count"; typ = Opal_ir.Signed 32; span = warning_span };
                     typ = Opal_ir.Unsigned 8;
                     span = warning_span;
                   }),
              warning_span );
        ];
      span = warning_span;
    }
  in
  verify_fails "shift count must be unsigned"
    [
      bad_shift_function;
      main_with [ Opal_ir.Return (Some (constant (Opal_ir.Unsigned 8) 0), warning_span) ];
    ];
  verify_fails "outside the operand width"
    [
      main_with
        [
          Opal_ir.Define_local
            {
              id = 92;
              name = "v";
              kind = Opal_ast.Mutable;
              typ = Opal_ir.Unsigned 8;
              initial_value = Some (constant (Opal_ir.Unsigned 8) 1);
              span = warning_span;
            };
          Opal_ir.Assign_local
            {
              id = 92;
              name = "v";
              operator = Opal_ir.Shift_left_assign;
              value = constant (Opal_ir.Unsigned 8) 8;
              typ = Opal_ir.Unsigned 8;
              span = warning_span;
              path = [];
            };
          Opal_ir.Return (Some (constant (Opal_ir.Unsigned 8) 0), warning_span);
        ];
    ];
  (match
     Opal_ir.verify ~pointer_bits:16
       [ main_with [ Opal_ir.Return (Some (constant (Opal_ir.Unsigned 8) 0), warning_span) ] ]
   with
  | Error messages when List.exists (fun message -> contains message "pointer width") messages -> ()
  | _ -> failwith "IR verifier accepted an unsupported pointer width");
  (match
     Opal_ir.verify
       [
         main_with
           [
             Opal_ir.Return (Some (constant (Opal_ir.Unsigned 8) 0), warning_span);
             Opal_ir.Return (Some (constant (Opal_ir.Unsigned 8) 42), warning_span);
           ];
       ]
   with
  | Ok () -> ()
  | Error _ -> failwith "IR rejected unreachable code that is surfaced as a warning");
  (match
     Opal_ir.verify
       [
         main_with
           [
             Opal_ir.Block
               ( [ Opal_ir.Return (Some (constant (Opal_ir.Unsigned 8) 0), warning_span) ],
                 warning_span );
             Opal_ir.Return (Some (constant (Opal_ir.Unsigned 8) 42), warning_span);
           ];
       ]
   with
  | Ok () -> ()
  | Error _ -> failwith "IR rejected code after a diverging block");
  let pure_bad =
    {
      Opal_ir.name = "pure_bad";
      permission = Opal_ir.Pure;
      parameters = [];
      result = Opal_ir.Unsigned 8;
      is_external = false;
      body =
        [
          Opal_ir.Return
            ( Some
                (Opal_ir.Call
                   {
                     callee = "effectful";
                     arguments = [];
                     typ = Opal_ir.Unsigned 8;
                     span = warning_span;
                   }),
              warning_span );
        ];
      span = warning_span;
    }
  in
  let effectful =
    {
      Opal_ir.name = "effectful";
      permission = Opal_ir.General_effects;
      parameters = [];
      result = Opal_ir.Unsigned 8;
      is_external = false;
      body = [ Opal_ir.Return (Some (constant (Opal_ir.Unsigned 8) 0), warning_span) ];
      span = warning_span;
    }
  in
  verify_fails "pure IR function calls an effectful function"
    [
      pure_bad;
      effectful;
      main_with [ Opal_ir.Return (Some (constant (Opal_ir.Unsigned 8) 0), warning_span) ];
    ];
  verify_fails "unknown function 'absent'"
    [
      main_with
        [
          Opal_ir.Return
            ( Some
                (Opal_ir.Call
                   {
                     callee = "absent";
                     arguments = [];
                     typ = Opal_ir.Unsigned 8;
                     span = warning_span;
                   }),
              warning_span );
        ];
    ];
  let helper =
    {
      Opal_ir.name = "helper";
      permission = Opal_ir.Pure;
      parameters =
        [
          {
            Opal_ir.name = "value";
            typ = Opal_ir.Unsigned 16;
            mutable_parameter = false;
            owned_parameter = false;
            local_id = -1;
            span = warning_span;
          };
        ];
      result = Opal_ir.Unsigned 16;
      is_external = false;
      body =
        [
          Opal_ir.Return
            ( Some
                (Opal_ir.Parameter
                   { name = "value"; typ = Opal_ir.Unsigned 16; span = warning_span }),
              warning_span );
        ];
      span = warning_span;
    }
  in
  verify_fails "argument type mismatch"
    [
      helper;
      main_with
        [
          Opal_ir.Return
            ( Some
                (Opal_ir.Call
                   {
                     callee = "helper";
                     arguments =
                       [
                         {
                           Opal_ir.mutable_argument = false;
                           value = constant (Opal_ir.Unsigned 8) 1;
                         };
                       ];
                     typ = Opal_ir.Unsigned 8;
                     span = warning_span;
                   }),
              warning_span );
        ];
    ];
  let native_call = Filename.temp_file "opal-call-test-" "" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove native_call with _ -> ())
    (fun () ->
      check
        (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:native_call called_llvm = 0)
        "native function-call program failed to link";
      let pid =
        Unix.create_process native_call [| native_call |] Unix.stdin Unix.stdout Unix.stderr
      in
      let _, status = Unix.waitpid [] pid in
      check (status = Unix.WEXITED 42) "native function-call program returned an unexpected status");
  let orthogonality_source =
    "/// Passes a value through a pure function with globally inferred return types.\n\
     fn identity(value: u8) { /* outer /* nested */ comment */ { return value } }\n\
     fn pass_through(value: u8) { return identity(value) }\n\
     fn! effectful_bridge(value: u8) { { return pass_through(value) } }\n\
     fn! main() { return effectful_bridge(42) }\n"
  in
  let orthogonal = Opal_compiler.compile_source ~file:"orthogonality.op" orthogonality_source in
  check (orthogonal.diagnostics = [])
    "combined functions, effects, inference, scopes, comments, and main did not compose";
  (match orthogonal.typed_ast.typed_functions with
  | [
   {
     typed_name = "identity";
     typed_parameters = [ { typed_type = Unsigned 8; _ } ];
     typed_return_type = Unsigned 8;
     typed_documentation = [ _ ];
     _;
   };
   {
     typed_name = "pass_through";
     typed_parameters = [ { typed_type = Unsigned 8; _ } ];
     typed_return_type = Unsigned 8;
     _;
   };
   {
     typed_name = "effectful_bridge";
     typed_permission = General_effects;
     typed_parameters = [ { typed_type = Unsigned 8; _ } ];
     typed_return_type = Unsigned 8;
     _;
   };
   { typed_name = "main"; typed_permission = General_effects; typed_return_type = Unsigned 8; _ };
  ] ->
      ()
  | _ ->
      failwith
        "combined program did not infer and preserve its function types/effects/documentation");
  let orthogonal_exe = Filename.temp_file "opal-orthogonality-test-" "" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove orthogonal_exe with _ -> ())
    (fun () ->
      let text =
        match Opal_llvm_backend.emit orthogonal.ir with Ok text -> text | Error e -> failwith e
      in
      check
        (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:orthogonal_exe text = 0)
        "combined orthogonality proof did not link to a native executable";
      let pid =
        Unix.create_process orthogonal_exe [| orthogonal_exe |] Unix.stdin Unix.stdout Unix.stderr
      in
      let _, status = Unix.waitpid [] pid in
      check (status = Unix.WEXITED 42) "combined orthogonality proof produced the wrong exit code");
  let primitive_source =
    "fn hexadecimal(): u16 { return 0x1A_2B }\n\
     fn binary(): u8 { return 0b1010_0101 }\n\
     fn octal(): u16 { return 0o755 }\n\
     fn decimal_float(): f64 { return 3.141_592_653_589_793 }\n\
     fn hexadecimal_float(): f32 { return 0x1.fp3 }\n\
     fn nan_value(): f64 { return f64.NAN }\n\
     fn infinity_value(): f32 { return f32.INFINITY }\n\
     fn enabled(): bool { return true }\n\
     fn rocket(): char { return '\\u{1F680}' }\n\
     fn! no_value(): void { return }\n\
     fn! consume_unit(unit: void): void { return }\n\
     fn! main() { consume_unit(no_value()) return 42 }\n"
  in
  let primitive_program =
    Opal_compiler.compile_source ~file:"primitive-types.op" primitive_source
  in
  check
    (not (Opal_diagnostic.has_errors primitive_program.diagnostics))
    "primitive type integration program failed semantic analysis";
  let primitive_llvm =
    match Opal_llvm_backend.emit primitive_program.ir with
    | Ok text -> text
    | Error e -> failwith ("primitive type IR did not verify: " ^ e)
  in
  check
    (contains primitive_llvm "define float @opal.fn.hexadecimal_float"
    && contains primitive_llvm "define i1 @opal.fn.enabled"
    && contains primitive_llvm "define i32 @opal.fn.rocket"
    && contains primitive_llvm "ret void")
    "primitive types were not mapped to their LLVM scalar representations";
  let operator_source =
    "fn calculate(a: u8, b: u8): u8 { return ((a << 3) + (b * 2)) ^ 0 }\n\
     fn below(a: i32, b: i32): bool { return a < b }\n\
     fn combine(a: bool, b: bool): bool { return a and b }\n\
     fn! main() { return calculate(5, 1) }\n"
  in
  let operator_program = Opal_compiler.compile_source ~file:"operators.op" operator_source in
  check
    (operator_program.diagnostics = [])
    ("typed operators failed semantic analysis: "
    ^ String.concat "; "
        (List.map (fun d -> d.Opal_diagnostic.message) operator_program.diagnostics));
  let operator_llvm =
    match Opal_llvm_backend.emit operator_program.ir with
    | Ok text -> text
    | Error e -> failwith ("operator IR failed verification: " ^ e)
  in
  check
    (contains operator_llvm "add i16" && contains operator_llvm "mul i16"
   && contains operator_llvm "shl i8"
    && contains operator_llvm "icmp slt i32")
    "arithmetic, shifts, or comparisons were not emitted to LLVM";
  check
    (contains operator_llvm "phi i1" && contains operator_llvm "br i1")
    "logical and did not lower to short-circuit control flow";
  let operator_exe = Filename.temp_file "opal-operators-test-" "" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove operator_exe with _ -> ())
    (fun () ->
      check
        (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:operator_exe operator_llvm = 0)
        "operator module did not assemble and link";
      let pid =
        Unix.create_process operator_exe [| operator_exe |] Unix.stdin Unix.stdout Unix.stderr
      in
      let _, status = Unix.waitpid [] pid in
      check (status = Unix.WEXITED 42) "operator executable returned the wrong exit code");
  let invalid_operator =
    Opal_compiler.compile_source ~file:"invalid-operator.op"
      "fn bad(a: bool): i32 { return a + 1 } fn! main() { return 0 }"
  in
  check
    (invalid_operator.typed_ast.typed_functions = []
    && List.exists (fun d -> d.Opal_diagnostic.code = Some "T0012") invalid_operator.diagnostics)
    "semantics accepted arithmetic on bool";
  List.iter
    (fun typ ->
      let source =
        Printf.sprintf
          "fn arithmetic(a: %s, b: %s): %s { return (a + b) - (a * b) / b }\n\
           fn bits(a: %s, b: %s): %s { return ~((a & b) ^ (a | b)) }\n\
           fn shifts(a: %s, n: usize): %s { return (a << n) >> n }\n\
           fn ordered(a: %s, b: %s): bool { return a < b }\n\
           fn! main() { return 0 }\n"
          typ typ typ typ typ typ typ typ typ typ
      in
      let compiled = Opal_compiler.compile_source ~file:"operator-matrix.op" source in
      check (compiled.diagnostics = [])
        ("operator family failed for " ^ typ ^ ": "
        ^ String.concat "; " (List.map (fun d -> d.Opal_diagnostic.message) compiled.diagnostics));
      match Opal_llvm_backend.emit compiled.ir with
      | Ok _ -> ()
      | Error e -> failwith ("operator IR failed verification for " ^ typ ^ ": " ^ e))
    [ "i8"; "i16"; "i32"; "i64"; "i128"; "u8"; "u16"; "u32"; "u64"; "u128"; "isize"; "usize" ];
  List.iter
    (fun typ ->
      let source =
        Printf.sprintf
          "fn arithmetic(a: %s, b: %s): %s { return (a + b) - (a * b) / b }\n\
           fn ordered(a: %s, b: %s): bool { return a <= b }\n\
           fn! main() { return 0 }\n"
          typ typ typ typ typ
      in
      let compiled = Opal_compiler.compile_source ~file:"float-operator-matrix.op" source in
      check (compiled.diagnostics = []) ("floating operator family failed for " ^ typ))
    [ "f32"; "f64" ];
  let no_fma =
    Opal_compiler.compile_source ~file:"no-fma.op"
      "fn multiply_add(a: f64, b: f64, c: f64): f64 { return a * b + c } fn! main() { return 0 }"
  in
  check (no_fma.diagnostics = []) "multiply-add expression failed semantic analysis";
  let no_fma_ir =
    match Opal_llvm_backend.emit no_fma.ir with Ok text -> text | Error e -> failwith e
  in
  check
    (contains no_fma_ir "fmul double" && contains no_fma_ir "fadd double"
    && (not (contains no_fma_ir "fmul contract"))
    && not (contains no_fma_ir "fadd contract"))
    "floating multiply-add did not preserve two separately rounded operations";
  let builtin_float_constants =
    Opal_compiler.compile_source ~file:"float-constants.op"
      "fn reciprocal(): f64 { return 1.0 / f64.INFINITY } fn nan_value(): f64 { return f64.NAN } \
       fn! main() { return 0 }"
  in
  check
    (builtin_float_constants.diagnostics = [])
    "built-in NaN/infinity constants were not accepted as known values";
  let bool_char_matrix =
    Opal_compiler.compile_source ~file:"bool-char-operators.op"
      "fn logic(a: bool, b: bool): bool { return (not a) or b }\n\
       fn same(a: char, b: char): bool { return a == b }\n\
       fn ordered(a: char, b: char): bool { return a <= b }\n\
       fn! main() { return 0 }"
  in
  check
    (bool_char_matrix.diagnostics = [])
    "boolean or Unicode scalar comparison failed semantic analysis";
  let overflow =
    Opal_compiler.compile_source ~file:"constant-overflow.op"
      "fn bad(): u8 { return 200 + 100 } fn! main() { return 0 }"
  in
  check
    (overflow.typed_ast.typed_functions = []
    && List.exists (fun d -> d.Opal_diagnostic.code = Some "I0002") overflow.diagnostics)
    "constant arithmetic overflow was not rejected at compile time";
  let zero_division =
    Opal_compiler.compile_source ~file:"constant-zero.op"
      "fn bad(): i32 { return 10 / (3 - 3) } fn! main() { return 0 }"
  in
  check
    (zero_division.typed_ast.typed_functions = []
    && List.exists (fun d -> d.Opal_diagnostic.code = Some "C0001") zero_division.diagnostics)
    "division by a constant expression evaluating to zero was not rejected";
  let min_divided =
    Opal_compiler.compile_source ~file:"min-divided.op"
      "fn bad(): i8 { return -128 / -1 } fn! main() { return 0 }"
  in
  check
    (min_divided.typed_ast.typed_functions = []
    && List.exists (fun d -> d.Opal_diagnostic.code = Some "C0003") min_divided.diagnostics)
    "signed minimum divided by -1 was not rejected at compile time";
  let float_zero =
    Opal_compiler.compile_source ~file:"float-zero.op"
      "fn bad(): f64 { return 1.0 / (2.0 - 2.0) } fn! main() { return 0 }"
  in
  check
    (float_zero.typed_ast.typed_functions = []
    && List.exists (fun d -> d.Opal_diagnostic.code = Some "C0001") float_zero.diagnostics)
    "floating division by a constant expression evaluating to zero was not rejected";
  let bad_shift =
    Opal_compiler.compile_source ~file:"bad-shift.op"
      "fn bad(value: u8): u8 { return value << 8 } fn! main() { return 0 }"
  in
  check
    (bad_shift.typed_ast.typed_functions = []
    && List.exists (fun d -> d.Opal_diagnostic.code = Some "C0002") bad_shift.diagnostics)
    "constant shift by the operand width was not rejected";
  let float_warning =
    Opal_compiler.compile_source ~file:"float-warning.op"
      "fn compare(value: f64): bool { return value == 0.1 } fn! main() { return 0 }"
  in
  check
    (float_warning.diagnostics <> []
    && List.exists
         (fun d -> d.Opal_diagnostic.severity = Opal_diagnostic.Warning)
         float_warning.diagnostics)
    "comparison against an inexact decimal float literal did not warn";
  let exact_float =
    Opal_compiler.compile_source ~file:"exact-float.op"
      "fn compare(value: f64): bool { return value == 0.5 } fn! main() { return 0 }"
  in
  check
    (not
       (List.exists
          (fun d -> d.Opal_diagnostic.severity = Opal_diagnostic.Warning)
          exact_float.diagnostics))
    "comparison against an exactly representable float literal produced a warning";
  let rounding =
    Opal_compiler.compile_source ~file:"rounding.op"
      "fn tie(): f32 { return 1.000000059604644775390626 } fn! main() { return 0 }"
  in
  check (rounding.diagnostics = []) "valid f32 halfway-neighbor literal failed semantic analysis";
  let rounding_llvm =
    match Opal_llvm_backend.emit rounding.ir with Ok text -> text | Error e -> failwith e
  in
  check
    (contains rounding_llvm "ret float 0x3FF0000020000000")
    "f32 literal conversion double-rounded a value just above a halfway point";
  let primitive_exe = Filename.temp_file "opal-primitives-test-" "" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove primitive_exe with _ -> ())
    (fun () ->
      check
        (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:primitive_exe primitive_llvm
        = 0)
        "primitive type module did not assemble and link";
      let pid =
        Unix.create_process primitive_exe [| primitive_exe |] Unix.stdin Unix.stdout Unix.stderr
      in
      let _, status = Unix.waitpid [] pid in
      check (status = Unix.WEXITED 42) "primitive type executable returned the wrong exit code");
  let variables =
    Opal_compiler.compile_source ~file:"variables.op"
      "fn! main() { var code: u8 = 40 code += 2 return code }"
  in
  check
    (not (Opal_diagnostic.has_errors variables.diagnostics))
    "local variable program failed semantic analysis";
  let variables_llvm =
    match Opal_llvm_backend.emit variables.ir with
    | Ok text -> text
    | Error e -> failwith ("local variable IR failed: " ^ e)
  in
  let variables_exe = Filename.temp_file "opal-variables-test-" "" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove variables_exe with _ -> ())
    (fun () ->
      check
        (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:variables_exe variables_llvm
        = 0)
        "local variable program did not assemble and link";
      let pid =
        Unix.create_process variables_exe [| variables_exe |] Unix.stdin Unix.stdout Unix.stderr
      in
      let _, status = Unix.waitpid [] pid in
      check (status = Unix.WEXITED 42) "local variable executable returned the wrong exit code");
  let constant_program =
    Opal_compiler.compile_source ~file:"constants.op"
      "fn transform(seed: u8): u8 { var result: u8 = seed result += 1 return result } fn! main() { \
       const local = ANSWER return local } const ANSWER: u8 = transform(41)"
  in
  check
    (not (Opal_diagnostic.has_errors constant_program.diagnostics))
    "compile-time constant program failed semantic analysis";
  let constant_llvm =
    match Opal_llvm_backend.emit constant_program.ir with
    | Ok text -> text
    | Error e -> failwith ("constant IR failed: " ^ e)
  in
  check
    (not (contains constant_llvm "call i8 @opal.fn.transform"))
    "const pure function call was emitted as runtime work";
  let constant_exe = Filename.temp_file "opal-constants-test-" "" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove constant_exe with _ -> ())
    (fun () ->
      check
        (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:constant_exe constant_llvm = 0)
        "constant program did not assemble and link";
      let pid =
        Unix.create_process constant_exe [| constant_exe |] Unix.stdin Unix.stdout Unix.stderr
      in
      let _, status = Unix.waitpid [] pid in
      check (status = Unix.WEXITED 42) "constant expression/pure call produced the wrong exit code");
  let folded =
    Opal_compiler.compile_source ~file:"folded-constants.op"
      "const MASK: u8 = (0xF0 & 0x3C) << 1 const FLOAT_RESULT: f32 = (1.5 + 2.25) * 2.0 const \
       HEX_FLOAT: f64 = 0x1.fp3 + 0.5 const NAN_EQ: bool = f64.NAN == f64.NAN const NAN_NE: bool = \
       f64.NAN != f64.NAN const BIT_XOR: u8 = 0xAA ^ 0x0F const BIT_OR: u8 = 0xF0 | 0x0F const \
       BIT_NOT: u8 = ~0x0F const SHIFT_LEFT: u8 = 1 << 4 const SIGNED_SHIFT: i8 = (-8) >> 2 const \
       ADD: u8 = 8 + 3 const SUBTRACT: u8 = 8 - 3 const MULTIPLY: u8 = 8 * 3 const DIVIDE: u8 = 8 \
       / 3 const REMAINDER: u8 = 8 % 3 const LOGICAL_NOT: bool = not false const LOGICAL_AND: bool \
       = true and false const LOGICAL_OR: bool = false or true const LESS: bool = 1 < 2 const \
       EQUAL: bool = 2 == 2 const CHAR_LESS: bool = 'A' < 'B' fn get_float(): f32 { return \
       FLOAT_RESULT } fn get_hex_float(): f64 { return HEX_FLOAT } fn nan_equal(): bool { return \
       NAN_EQ } fn nan_different(): bool { return NAN_NE } fn get_xor(): u8 { return BIT_XOR } fn \
       get_or(): u8 { return BIT_OR } fn get_not(): u8 { return BIT_NOT } fn get_shift_left(): u8 \
       { return SHIFT_LEFT } fn get_signed_shift(): i8 { return SIGNED_SHIFT } fn get_add(): u8 { \
       return ADD } fn get_subtract(): u8 { return SUBTRACT } fn get_multiply(): u8 { return \
       MULTIPLY } fn get_divide(): u8 { return DIVIDE } fn get_remainder(): u8 { return REMAINDER \
       } fn logical_not(): bool { return LOGICAL_NOT } fn logical_and(): bool { return LOGICAL_AND \
       } fn logical_or(): bool { return LOGICAL_OR } fn less(): bool { return LESS } fn equal(): \
       bool { return EQUAL } fn char_less(): bool { return CHAR_LESS } fn! main() { return MASK }"
  in
  check
    (not (Opal_diagnostic.has_errors folded.diagnostics))
    ("constant folding matrix failed semantic analysis: "
    ^ String.concat "; " (List.map (fun d -> d.Opal_diagnostic.message) folded.diagnostics));
  (match List.find (fun fn -> fn.Opal_ast.typed_name = "main") folded.typed_ast.typed_functions with
  | {
   typed_body =
     [ Typed_return (Some (Typed_integer ({ digits = "96"; negative = false; _ }, Unsigned 8)), _) ];
   _;
  } ->
      ()
  | _ -> failwith "constant bitwise/shift operators were not folded at their fixed width");
  (match
     List.find (fun fn -> fn.Opal_ast.typed_name = "get_float") folded.typed_ast.typed_functions
   with
  | { typed_body = [ Typed_return (Some (Typed_float (literal, F32)), _) ]; _ }
    when Opal_float.f32_bits literal.spelling = Opal_float.f32_bits "7.5" ->
      ()
  | _ -> failwith "f32 constant arithmetic did not fold with f32 rounding");
  (match
     ( List.find (fun fn -> fn.Opal_ast.typed_name = "nan_equal") folded.typed_ast.typed_functions,
       List.find
         (fun fn -> fn.Opal_ast.typed_name = "nan_different")
         folded.typed_ast.typed_functions )
   with
  | ( { typed_body = [ Typed_return (Some (Typed_boolean (false, _)), _) ]; _ },
      { typed_body = [ Typed_return (Some (Typed_boolean (true, _)), _) ]; _ } ) ->
      ()
  | _ -> failwith "NaN constant comparisons did not preserve IEEE ordered/unordered behavior");
  let folded_fn name =
    List.find (fun fn -> fn.Opal_ast.typed_name = name) folded.typed_ast.typed_functions
  in
  let check_u8 name expected =
    match (folded_fn name).typed_body with
    | [ Typed_return (Some (Typed_integer ({ digits; negative = false; _ }, Unsigned 8)), _) ] ->
        check
          (digits = string_of_int expected)
          (name ^ " constant folded to " ^ digits ^ ", expected " ^ string_of_int expected)
    | _ -> failwith (name ^ " did not fold to a u8 literal")
  in
  List.iter
    (fun (name, value) -> check_u8 name value)
    [
      ("get_xor", 165);
      ("get_or", 255);
      ("get_not", 240);
      ("get_shift_left", 16);
      ("get_add", 11);
      ("get_subtract", 5);
      ("get_multiply", 24);
      ("get_divide", 2);
      ("get_remainder", 2);
    ];
  (match (folded_fn "get_signed_shift").typed_body with
  | [ Typed_return (Some (Typed_integer ({ digits = "2"; negative = true; _ }, Signed 8)), _) ] ->
      ()
  | _ -> failwith "signed arithmetic shift constant did not fold correctly");
  List.iter
    (fun name ->
      match (folded_fn name).typed_body with
      | [ Typed_return (Some (Typed_boolean (value, _)), _) ] ->
          check value (name ^ " constant did not fold to true")
      | _ -> failwith (name ^ " did not fold to a bool literal"))
    [ "logical_not"; "logical_or"; "less"; "equal"; "char_less" ];
  (match (folded_fn "logical_and").typed_body with
  | [ Typed_return (Some (Typed_boolean (false, _)), _) ] -> ()
  | _ -> failwith "logical and constant did not fold to false");
  (match (folded_fn "get_hex_float").typed_body with
  | [ Typed_return (Some (Typed_float (literal, F64)), _) ]
    when Opal_float.f64_bits literal.spelling = Opal_float.f64_bits "16.0" ->
      ()
  | _ -> failwith "hexadecimal f64 constant arithmetic did not fold");
  let folded_llvm =
    match Opal_llvm_backend.emit folded.ir with
    | Ok text -> text
    | Error e -> failwith ("folded constant IR failed: " ^ e)
  in
  check
    ((not (contains folded_llvm "fadd")) && not (contains folded_llvm "fmul"))
    "compile-time floating-point arithmetic remained as runtime instructions";
  let loop_source =
    "fn! main() { var total: i32 = 0 @outer for i in 10..=0 step -1 { while i == 5 { continue \
     @outer } total += i } val answer = @search loop { while total == 50 { break @search give 42 } \
     break @search give 1 } return answer }"
  in
  let loop_program = Opal_compiler.compile_source ~file:"loops.op" loop_source in
  check
    (not (Opal_diagnostic.has_errors loop_program.diagnostics))
    ("loop integration program failed semantic analysis: "
    ^ String.concat "; " (List.map (fun d -> d.Opal_diagnostic.message) loop_program.diagnostics));
  let loop_llvm =
    match Opal_llvm_backend.emit loop_program.ir with
    | Ok text -> text
    | Error e -> failwith ("loop IR failed verification: " ^ e)
  in
  check
    (contains loop_llvm "opal.loop.head."
    && contains loop_llvm "opal.loop.step."
    && contains loop_llvm "phi i32")
    "loops did not lower to explicit LLVM control flow";
  let loop_exe = Filename.temp_file "opal-loops-test-" "" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove loop_exe with _ -> ())
    (fun () ->
      check
        (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:loop_exe loop_llvm = 0)
        "loop program did not assemble and link";
      let pid = Unix.create_process loop_exe [| loop_exe |] Unix.stdin Unix.stdout Unix.stderr in
      let _, status = Unix.waitpid [] pid in
      check (status = Unix.WEXITED 42)
        "nested labeled continue, descending for, or loop expression produced the wrong result");
  let loop_opt_exe = Filename.temp_file "opal-loops-o2-test-" "" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove loop_opt_exe with _ -> ())
    (fun () ->
      check
        (Opal_linker.link_llvm ~clang:"clang" ~optimization:2 ~output:loop_opt_exe loop_llvm = 0)
        "optimized loop program did not assemble and link";
      let pid =
        Unix.create_process loop_opt_exe [| loop_opt_exe |] Unix.stdin Unix.stdout Unix.stderr
      in
      let _, status = Unix.waitpid [] pid in
      check (status = Unix.WEXITED 42) "optimized loop program produced the wrong result");
  let zero_step =
    Opal_compiler.compile_source ~file:"runtime-zero-step.op"
      "fn! run(increment: i32): u8 { for i in 0..10 step increment { } return 0 } fn! main(): u8 { \
       return run(0) }"
  in
  check
    (not (Opal_diagnostic.has_errors zero_step.diagnostics))
    "runtime for-step zero was rejected before runtime";
  let zero_step_llvm =
    match Opal_llvm_backend.emit zero_step.ir with
    | Ok text -> text
    | Error e -> failwith ("runtime step-zero IR failed: " ^ e)
  in
  let unchecked_zero_step =
    match
      (Opal_llvm_backend.backend_for ~runtime_checks:false Opal_target.Hosted).Opal_backend.emit
        zero_step.ir
    with
    | Ok (Opal_backend.Llvm_ir text) -> text
    | Ok _ -> failwith "unchecked step-zero backend returned an unexpected artifact"
    | Error e -> failwith ("unchecked step-zero IR generation failed: " ^ e)
  in
  check
    (contains unchecked_zero_step "@llvm.trap")
    "--no-runtime-checks incorrectly removed the mandatory step-zero trap";
  let zero_step_exe = Filename.temp_file "opal-loop-zero-step-" "" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove zero_step_exe with _ -> ())
    (fun () ->
      check
        (Opal_linker.link_llvm ~clang:"clang" ~optimization:0 ~output:zero_step_exe zero_step_llvm
        = 0)
        "runtime zero-step program did not assemble and link";
      let pid =
        Unix.create_process zero_step_exe [| zero_step_exe |] Unix.stdin Unix.stdout Unix.stderr
      in
      let _, status = Unix.waitpid [] pid in
      check (status <> Unix.WEXITED 0) "runtime step zero did not trap");
  let const_loop_program =
    Opal_compiler.compile_source ~file:"constant-loops.op"
      "fn sum(limit: i32): i32 { var total = 0 for i in 0..limit { total += i } return total } \
       const EXPECTED: bool = sum(5) == 10 fn! main() { if EXPECTED { return 42 } else { return 0 \
       } }"
  in
  check
    (not (Opal_diagnostic.has_errors const_loop_program.diagnostics))
    ("for loop in a compile-time pure call failed: "
    ^ String.concat "; "
        (List.map (fun d -> d.Opal_diagnostic.message) const_loop_program.diagnostics));
  let const_loop_llvm =
    match Opal_llvm_backend.emit const_loop_program.ir with
    | Ok text -> text
    | Error e -> failwith ("constant-loop IR failed: " ^ e)
  in
  check
    (not (contains const_loop_llvm "call i32 @opal.fn.sum"))
    "compile-time for loop remained as runtime work";
  (match
     List.find
       (fun fn -> fn.Opal_ast.typed_name = "main")
       const_loop_program.typed_ast.typed_functions
   with
  | {
   typed_body =
     [
       Typed_if_statement
         {
           typed_conditional_branches =
             [ { typed_branch_condition = Some (Typed_boolean (true, _)); _ }; _ ];
           _;
         };
       Typed_return _;
     ];
   _;
  } ->
      ()
  | _ -> ());
  let const_while_program =
    Opal_compiler.compile_source ~file:"constant-while.op"
      "fn sum(limit: i32): i32 { var index = 0 var total = 0 while index < limit { total += index \
       index += 1 } return total } const EXPECTED: bool = sum(5) == 10 fn! main() { if EXPECTED { \
       return 42 } else { return 0 } }"
  in
  check
    (not (Opal_diagnostic.has_errors const_while_program.diagnostics))
    ("while loop in a compile-time pure call failed: "
    ^ String.concat "; "
        (List.map (fun d -> d.Opal_diagnostic.message) const_while_program.diagnostics));
  let nested_const_call =
    Opal_compiler.compile_source ~file:"constant-loop-call.op"
      "fn increment(value: i32): i32 { return value + 1 } fn sum(limit: i32): i32 { var index = 0 \
       var total = 0 while index < limit { total += increment(index) index += 1 } return total } \
       const EXPECTED: bool = sum(3) == 6 fn! main() { if EXPECTED { return 42 } else { return 0 } \
       }"
  in
  check
    (not (Opal_diagnostic.has_errors nested_const_call.diagnostics))
    ("pure calls inside a compile-time loop failed: "
    ^ String.concat "; "
        (List.map (fun d -> d.Opal_diagnostic.message) nested_const_call.diagnostics));
  let diverging_loop =
    Opal_compiler.compile_source ~file:"diverging-loop-expression.op"
      "fn diverging(): i32 { val unused: i32 = loop { return 7 } return unused } fn! main() { \
       return 42 }"
  in
  check
    (not (Opal_diagnostic.has_errors diverging_loop.diagnostics))
    "a divergent loop expression incorrectly required break give";
  (match Opal_llvm_backend.emit diverging_loop.ir with
  | Ok _ -> ()
  | Error e -> failwith ("divergent loop-expression IR failed verification: " ^ e));
  let exhausted_constant =
    Opal_compiler.compile_source ~file:"constant-loop-fuel.op"
      "fn spin(): u8 { loop { } } const VALUE: u8 = spin() fn! main() { return 0 }"
  in
  check
    (List.exists (fun d -> d.Opal_diagnostic.code = Some "V0017") exhausted_constant.diagnostics
    && not
         (List.exists
            (fun d -> d.Opal_diagnostic.code = Some "V0016")
            exhausted_constant.diagnostics))
    "compile-time loop fuel exhaustion did not produce one focused diagnostic";
  (* The linear rules, exercised by calling a char a linear resource. *)
  let linear_codes source =
    let parsed = Opal_parser.parse (Opal_lexer.lex ~file:"linear.op" source).tokens in
    let category = function
      | Opal_ast.Char -> Opal_semantic_moves.Linear
      | t -> Opal_semantic_moves.category t
    in
    let analyzed = Opal_semantic.analyze ~category parsed.program in
    List.filter_map
      (fun d ->
        if d.Opal_diagnostic.severity = Opal_diagnostic.Error then d.Opal_diagnostic.code else None)
      analyzed.diagnostics
  in
  (* [eat] has no way to consume its parameter, so it reports once by itself. *)
  let eat = "fn eat(move c: char) { } " in
  check
    (linear_codes "fn! main(): u8 { val c: char = 'a' return 0 }" = [ "S0088" ])
    "a linear value that is never consumed was accepted";
  check
    (linear_codes (eat ^ "fn! main(): u8 { val c: char = 'a' eat(move c) return 0 }") = [ "S0088" ])
    "a linear value that is consumed was rejected";
  check
    (linear_codes
       (eat
      ^ "fn! main(): u8 { val c: char = 'a' if debug_read_i32() == 1 { eat(move c) } return 0 }")
    = [ "S0088"; "S0088" ])
    "a linear value consumed in one branch only was accepted";
  check
    (linear_codes (eat ^ "fn! main(): u8 { val c: char = 'a' defer eat(move c) return 0 }")
    = [ "S0088" ])
    "a linear value consumed by a defer was rejected";
  check
    (linear_codes
       (eat
      ^ "fn! main(): u8 { val c: char = 'a' if debug_read_i32() == 1 { return 1 } defer eat(move \
         c) return 0 }")
    = [ "S0088"; "S0088" ])
    "a return before the defer line with the resource active was accepted";
  print_endline "compiler infrastructure tests passed"
