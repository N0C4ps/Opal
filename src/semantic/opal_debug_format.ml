type piece = Text of string | Hole

let decode raw =
  let out = Buffer.create (String.length raw) and n = String.length raw in
  let hex c =
    match c with
    | '0' .. '9' -> Char.code c - 48
    | 'a' .. 'f' -> Char.code c - 87
    | 'A' .. 'F' -> Char.code c - 55
    | _ -> -1
  in
  let add_scalar cp =
    if cp < 0 || cp > 0x10ffff || (cp >= 0xd800 && cp <= 0xdfff) then
      Error "invalid Unicode scalar escape"
    else (
      Buffer.add_utf_8_uchar out (Uchar.of_int cp);
      Ok ())
  in
  let rec loop i =
    if i = n then Ok (Buffer.contents out)
    else if raw.[i] <> '\\' then (
      Buffer.add_char out raw.[i];
      loop (i + 1))
    else if i + 1 >= n then Error "unfinished escape in debug_print format string"
    else
      match raw.[i + 1] with
      | 'n' ->
          Buffer.add_char out '\n';
          loop (i + 2)
      | 'r' ->
          Buffer.add_char out '\r';
          loop (i + 2)
      | 't' ->
          Buffer.add_char out '\t';
          loop (i + 2)
      | '0' ->
          Buffer.add_char out '\000';
          loop (i + 2)
      | '\\' ->
          Buffer.add_char out '\\';
          loop (i + 2)
      | '"' ->
          Buffer.add_char out '"';
          loop (i + 2)
      | '\'' ->
          Buffer.add_char out '\'';
          loop (i + 2)
      | 'x' when i + 3 < n ->
          let a = hex raw.[i + 2] and b = hex raw.[i + 3] in
          if a < 0 || b < 0 then Error "\\x escape requires exactly two hexadecimal digits"
          else (
            Buffer.add_char out (Char.chr ((a * 16) + b));
            loop (i + 4))
      | 'u' when i + 2 < n && raw.[i + 2] = '{' -> (
          match if i + 3 >= n then None else String.index_from_opt raw (i + 3) '}' with
          | None -> Error "Unicode escape must end with '}'"
          | Some close when close = i + 3 || close - i > 8 ->
              Error "Unicode escape requires one to six hexadecimal digits"
          | Some close -> (
              let cp = ref 0 and valid = ref true in
              for j = i + 3 to close - 1 do
                let d = hex raw.[j] in
                if d < 0 then valid := false else cp := (!cp lsl 4) lor d
              done;
              if not !valid then Error "Unicode escape contains a non-hexadecimal digit"
              else match add_scalar !cp with Error e -> Error e | Ok () -> loop (close + 1)))
      | c -> Error (Printf.sprintf "unknown escape sequence \\%c in debug_print format string" c)
  in
  loop 0

let parse template =
  let pieces = ref [] and text = Buffer.create (String.length template) and holes = ref 0 in
  let flush () =
    if Buffer.length text > 0 then (
      pieces := Text (Buffer.contents text) :: !pieces;
      Buffer.clear text)
  in
  let rec loop i =
    if i >= String.length template then (
      flush ();
      Ok (List.rev !pieces, !holes))
    else
      match template.[i] with
      | '{' when i + 1 < String.length template && template.[i + 1] = '{' ->
          Buffer.add_char text '{';
          loop (i + 2)
      | '}' when i + 1 < String.length template && template.[i + 1] = '}' ->
          Buffer.add_char text '}';
          loop (i + 2)
      | '{' when i + 1 < String.length template && template.[i + 1] = '}' ->
          flush ();
          incr holes;
          pieces := Hole :: !pieces;
          loop (i + 2)
      | '{' ->
          Error
            "unmatched '{' in debug_print format string; use '{}' for a value or '{{' for a \
             literal brace"
      | '}' -> Error "unmatched '}' in debug_print format string; use '}}' for a literal brace"
      | c ->
          Buffer.add_char text c;
          loop (i + 1)
  in
  loop 0
