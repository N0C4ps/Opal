type compilation = {
  ast : Opal_ast.program;
  typed_ast : Opal_ast.typed_program;
  ir : Opal_ir.module_;
  diagnostics : Opal_diagnostic.t list;
}

let compile_source ?(target = Opal_target.Hosted) ~file source =
  let l = Opal_lexer.lex ~file source in
  if Opal_diagnostic.has_errors l.diagnostics then
    {
      ast = [];
      typed_ast = { typed_constants = []; typed_functions = [] };
      ir = [];
      diagnostics = l.diagnostics;
    }
  else
    let p = Opal_parser.parse l.tokens in
    let diagnostics = l.diagnostics @ p.diagnostics in
    let s =
      Opal_semantic.analyze ~target ~pointer_bits:(Opal_target.pointer_bits target)
        ~constants:p.constants ~types:p.types p.program
    in
    let diagnostics = diagnostics @ s.diagnostics in
    if Opal_diagnostic.has_errors diagnostics then
      {
        ast = p.program;
        typed_ast = { typed_constants = []; typed_functions = [] };
        ir = [];
        diagnostics;
      }
    else
      {
        ast = p.program;
        typed_ast = s.typed_program;
        ir = Opal_lower.lower s.typed_program;
        diagnostics;
      }

let emit_with (backend : Opal_backend.t) compilation =
  if Opal_diagnostic.has_errors compilation.diagnostics then
    Error "cannot emit a program with errors"
  else backend.emit compilation.ir
