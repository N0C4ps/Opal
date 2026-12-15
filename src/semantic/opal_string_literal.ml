(* The text of a string literal: escapes decoded and the result checked as UTF-8. The lexer keeps
   the raw source between the quotes, so every consumer decodes it here. *)

type error = Bad_escape of string | Bad_utf8

(* Appends the UTF-8 encoding of the scalar value [code]. *)
let add_scalar buffer code =
  if code < 0x80 then Buffer.add_char buffer (Char.chr code)
  else if code < 0x800 then begin
    Buffer.add_char buffer (Char.chr (0xC0 lor (code lsr 6)));
    Buffer.add_char buffer (Char.chr (0x80 lor (code land 0x3F)))
  end
  else if code < 0x10000 then begin
    Buffer.add_char buffer (Char.chr (0xE0 lor (code lsr 12)));
    Buffer.add_char buffer (Char.chr (0x80 lor ((code lsr 6) land 0x3F)));
    Buffer.add_char buffer (Char.chr (0x80 lor (code land 0x3F)))
  end
  else begin
    Buffer.add_char buffer (Char.chr (0xF0 lor (code lsr 18)));
    Buffer.add_char buffer (Char.chr (0x80 lor ((code lsr 12) land 0x3F)));
    Buffer.add_char buffer (Char.chr (0x80 lor ((code lsr 6) land 0x3F)));
    Buffer.add_char buffer (Char.chr (0x80 lor (code land 0x3F)))
  end

let valid_scalar code = code >= 0 && code <= 0x10FFFF && not (code >= 0xD800 && code <= 0xDFFF)

(* True when [text] is well-formed UTF-8: no stray continuation byte, no overlong form, no
   surrogate, nothing past U+10FFFF. *)
let valid_utf8 text =
  let n = String.length text in
  let byte i = Char.code text.[i] in
  let continuation i = i < n && byte i land 0xC0 = 0x80 in
  let rec go i =
    if i >= n then true
    else
      let b = byte i in
      if b < 0x80 then go (i + 1)
      else if b >= 0xC2 && b <= 0xDF then continuation (i + 1) && go (i + 2)
      else if b >= 0xE0 && b <= 0xEF then
        continuation (i + 1)
        && continuation (i + 2)
        && (let c = ((b land 0x0F) lsl 12) lor ((byte (i + 1) land 0x3F) lsl 6) in
            c >= 0x800 && not (c >= 0xD800 && c <= 0xDFFF))
        && go (i + 3)
      else if b >= 0xF0 && b <= 0xF4 then
        continuation (i + 1)
        && continuation (i + 2)
        && continuation (i + 3)
        && (let c =
              ((b land 0x07) lsl 18)
              lor ((byte (i + 1) land 0x3F) lsl 12)
              lor ((byte (i + 2) land 0x3F) lsl 6)
              lor (byte (i + 3) land 0x3F)
            in
            c >= 0x10000 && c <= 0x10FFFF)
        && go (i + 4)
      else false
  in
  go 0

let hex_value c =
  match c with
  | '0' .. '9' -> Some (Char.code c - 48)
  | 'a' .. 'f' -> Some (Char.code c - 87)
  | 'A' .. 'F' -> Some (Char.code c - 55)
  | _ -> None

let decode raw : (string, error) result =
  let n = String.length raw in
  let out = Buffer.create n in
  let rec go i =
    if i >= n then Ok ()
    else if raw.[i] <> '\\' then begin
      Buffer.add_char out raw.[i];
      go (i + 1)
    end
    else if i + 1 >= n then Error (Bad_escape "\\")
    else
      match raw.[i + 1] with
      | 'n' ->
          Buffer.add_char out '\n';
          go (i + 2)
      | 'r' ->
          Buffer.add_char out '\r';
          go (i + 2)
      | 't' ->
          Buffer.add_char out '\t';
          go (i + 2)
      | '\\' ->
          Buffer.add_char out '\\';
          go (i + 2)
      | '"' ->
          Buffer.add_char out '"';
          go (i + 2)
      | '0' ->
          Buffer.add_char out '\000';
          go (i + 2)
      | 'x' -> (
          if i + 3 >= n then Error (Bad_escape "\\x")
          else
            match (hex_value raw.[i + 2], hex_value raw.[i + 3]) with
            | Some hi, Some lo when (hi * 16) + lo <= 0x7F ->
                Buffer.add_char out (Char.chr ((hi * 16) + lo));
                go (i + 4)
            | _ -> Error (Bad_escape (String.sub raw i 4)))
      | 'u' -> (
          if i + 2 >= n || raw.[i + 2] <> '{' then Error (Bad_escape "\\u")
          else
            match String.index_from_opt raw (i + 3) '}' with
            | None -> Error (Bad_escape "\\u{")
            | Some close -> (
                let digits = String.sub raw (i + 3) (close - i - 3) in
                let all_hex = digits <> "" && String.length digits <= 6 in
                let value =
                  String.fold_left
                    (fun acc c ->
                      match (acc, hex_value c) with
                      | Some a, Some d -> Some ((a * 16) + d)
                      | _ -> None)
                    (Some 0) digits
                in
                match value with
                | Some code when all_hex && valid_scalar code ->
                    add_scalar out code;
                    go (close + 1)
                | _ -> Error (Bad_escape (String.sub raw i (close - i + 1)))))
      | c -> Error (Bad_escape (Printf.sprintf "\\%c" c))
  in
  match go 0 with
  | Error e -> Error e
  | Ok () ->
      let text = Buffer.contents out in
      if valid_utf8 text then Ok text else Error Bad_utf8
