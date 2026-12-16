open Opal_token

type result = { tokens : Opal_token.t list; diagnostics : Opal_diagnostic.t list }

let lex ~file source =
  let n = String.length source and i = ref 0 and line = ref 1 and column = ref 1 in
  let tokens = ref [] and diagnostics = ref [] in
  let position () = { Opal_span.offset = !i; line = !line; column = !column } in
  let advance () =
    let c = source.[!i] in
    incr i;
    if c = '\n' then (
      incr line;
      column := 1)
    else if Char.code c land 0xC0 <> 0x80 then incr column;
    c
  in
  let emit start kind =
    tokens :=
      { Opal_token.kind; span = { Opal_span.file; start_pos = start; end_pos = position () } }
      :: !tokens
  in
  let is_word_start = function 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false in
  let is_word_char = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false in
  let is_symbol = function
    | '(' | ')' | '{' | '}' | '[' | ']' | ',' | ':' | ';' | '.' | '+' | '-' | '*' | '/' | '%' | '='
    | '!' | '<' | '>' | '&' | '|' | '^' | '~' | '?' | '@' | '#' | '$' | '\\' ->
        true
    | _ -> false
  in
  let starts_with_at text =
    let len = String.length text in
    !i + len <= n && String.sub source !i len = text
  in
  let is_number_char = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' -> true
    | _ -> false
  in
  let scan_number () =
    let start = position () and begin_at = !i in
    let previous = ref '\000' in
    while
      !i < n
      && (not (starts_with_at ".."))
      && (is_number_char source.[!i]
         || (source.[!i] = '+' || source.[!i] = '-')
            && (!previous = 'e' || !previous = 'E' || !previous = 'p' || !previous = 'P'))
    do
      previous := source.[!i];
      ignore (advance ())
    done;
    emit start (Number (String.sub source begin_at (!i - begin_at)))
  in
  let scan_character () =
    let start = position () in
    ignore (advance ());
    let value = Buffer.create 8 in
    let rec read () =
      if !i >= n then
        diagnostics :=
          Opal_diagnostic.error
            ~span:{ Opal_span.file; start_pos = start; end_pos = position () }
            "unterminated character literal"
          :: !diagnostics
      else
        match source.[!i] with
        | '\'' ->
            ignore (advance ());
            emit start (Character_literal (Buffer.contents value))
        | '\n' | '\r' ->
            diagnostics :=
              Opal_diagnostic.error
                ~span:{ Opal_span.file; start_pos = start; end_pos = position () }
                "newline in character literal"
              :: !diagnostics;
            ignore (advance ())
        | '\\' ->
            Buffer.add_char value (advance ());
            if !i < n then Buffer.add_char value (advance ());
            read ()
        | _ ->
            Buffer.add_char value (advance ());
            read ()
    in
    read ()
  in
  let rec loop () =
    if !i >= n then emit (position ()) Eof
    else
      match source.[!i] with
      | ' ' | '\t' | '\r' | '\n' ->
          ignore (advance ());
          loop ()
      | '/' when starts_with_at "///" ->
          let start = position () in
          ignore (advance ());
          ignore (advance ());
          ignore (advance ());
          let begin_at = !i in
          while !i < n && source.[!i] <> '\n' do
            ignore (advance ())
          done;
          emit start (Doc_comment (String.sub source begin_at (!i - begin_at)));
          loop ()
      | '/' when starts_with_at "//" ->
          while !i < n && source.[!i] <> '\n' do
            ignore (advance ())
          done;
          loop ()
      | '/' when starts_with_at "/*" ->
          let start = position () in
          ignore (advance ());
          ignore (advance ());
          let depth = ref 1 in
          while !i < n && !depth > 0 do
            if starts_with_at "/*" then (
              ignore (advance ());
              ignore (advance ());
              incr depth)
            else if starts_with_at "*/" then (
              ignore (advance ());
              ignore (advance ());
              decr depth)
            else ignore (advance ())
          done;
          if !depth > 0 then
            diagnostics :=
              Opal_diagnostic.error
                ~span:{ Opal_span.file; start_pos = start; end_pos = position () }
                "unterminated block comment"
              :: !diagnostics;
          loop ()
      | c when is_word_start c ->
          let start = position () and begin_at = !i in
          while !i < n && is_word_char source.[!i] do
            ignore (advance ())
          done;
          emit start (Word (String.sub source begin_at (!i - begin_at)));
          loop ()
      | '0' .. '9' when match !tokens with { kind = Symbol "."; _ } :: _ -> true | _ -> false ->
          (* After a member dot a number is only an index, so [t.0.1] is t . 0 . 1 and never the
             float literal 0.1. *)
          let start = position () and begin_at = !i in
          while
            !i < n
            &&
            match source.[!i] with
            | '0' .. '9' | '_' | 'a' .. 'z' | 'A' .. 'Z' -> true
            | _ -> false
          do
            ignore (advance ())
          done;
          emit start (Number (String.sub source begin_at (!i - begin_at)));
          loop ()
      | '0' .. '9' ->
          scan_number ();
          loop ()
      | '\'' ->
          scan_character ();
          loop ()
      | '"' when !i + 2 < n && source.[!i + 1] = '"' && source.[!i + 2] = '"' ->
          (* A raw string: no escapes, and the newline right after the opening quotes is dropped.
             Its backslashes are doubled so the common decoder reads them back literally. *)
          let start = position () in
          for _ = 1 to 3 do
            ignore (advance ())
          done;
          if !i < n && source.[!i] = '\n' then ignore (advance ())
          else if !i + 1 < n && source.[!i] = '\r' && source.[!i + 1] = '\n' then begin
            ignore (advance ());
            ignore (advance ())
          end;
          let value = Buffer.create 64 in
          let rec read_raw () =
            if !i >= n then
              diagnostics :=
                Opal_diagnostic.error
                  ~span:{ Opal_span.file; start_pos = start; end_pos = position () }
                  "unterminated raw string"
                :: !diagnostics
            else if
              !i + 2 < n + 0 && source.[!i] = '"' && source.[!i + 1] = '"' && source.[!i + 2] = '"'
            then begin
              for _ = 1 to 3 do
                ignore (advance ())
              done;
              emit start (Quoted (Buffer.contents value))
            end
            else begin
              (match advance () with
              | '\\' -> Buffer.add_string value "\\\\"
              | c -> Buffer.add_char value c);
              read_raw ()
            end
          in
          read_raw ();
          loop ()
      | '"' ->
          let start = position () in
          ignore (advance ());
          let value = Buffer.create 16 in
          let rec read_string () =
            if !i >= n then
              diagnostics :=
                Opal_diagnostic.error
                  ~span:{ Opal_span.file; start_pos = start; end_pos = position () }
                  "unterminated quoted token"
                :: !diagnostics
            else
              match advance () with
              | '"' -> emit start (Quoted (Buffer.contents value))
              | '\\' when !i < n ->
                  Buffer.add_char value '\\';
                  Buffer.add_char value (advance ());
                  read_string ()
              | c ->
                  Buffer.add_char value c;
                  read_string ()
          in
          read_string ();
          loop ()
      | c when is_symbol c ->
          let start = position () in
          let three_char = [ "<<="; ">>="; "..=" ]
          and two_char =
            [
              "==";
              "=>";
              "!=";
              "<=";
              ">=";
              "<<";
              ">>";
              "++";
              "--";
              "&&";
              "||";
              "+=";
              "-=";
              "*=";
              "/=";
              "%=";
              "&=";
              "|=";
              "^=";
              "..";
              ".*";
            ]
          in
          (match List.find_opt starts_with_at three_char with
          | Some symbol ->
              ignore (advance ());
              ignore (advance ());
              ignore (advance ());
              emit start (Symbol symbol)
          | None -> (
              match List.find_opt starts_with_at two_char with
              | Some symbol ->
                  ignore (advance ());
                  ignore (advance ());
                  emit start (Symbol symbol)
              | None ->
                  ignore (advance ());
                  emit start (Symbol (String.make 1 c))));
          loop ()
      | c ->
          let start = position () in
          ignore (advance ());
          while !i < n && Char.code source.[!i] land 0xC0 = 0x80 do
            ignore (advance ())
          done;
          diagnostics :=
            Opal_diagnostic.error
              ~span:{ Opal_span.file; start_pos = start; end_pos = position () }
              (Printf.sprintf "unexpected character %C" c)
            :: !diagnostics;
          loop ()
  in
  loop ();
  { tokens = List.rev !tokens; diagnostics = List.rev !diagnostics }
