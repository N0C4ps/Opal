type severity = Error | Warning

type t = {
  severity : severity;
  code : string option;
  message : string;
  span : Opal_span.t option;
  notes : string list;
}

let make severity ?code ?span ?(notes = []) message = { severity; code; message; span; notes }
let error ?code ?span ?notes message = make Error ?code ?span ?notes message
let warning ?code ?span ?notes message = make Warning ?code ?span ?notes message
let has_errors diagnostics = List.exists (fun d -> d.severity = Error) diagnostics

let count severity diagnostics =
  List.length (List.filter (fun d -> d.severity = severity) diagnostics)

let promote_warnings diagnostics =
  List.map
    (fun d -> match d.severity with Warning -> { d with severity = Error } | Error -> d)
    diagnostics

let format_header d =
  let level = match d.severity with Error -> "error" | Warning -> "warning" in
  let code = match d.code with None -> "" | Some c -> "[" ^ c ^ "]" in
  match d.span with
  | None -> Printf.sprintf "%s%s: %s" level code d.message
  | Some s -> Printf.sprintf "%s: %s%s: %s" (Opal_span.to_string s) level code d.message

let lines source = Array.of_list (String.split_on_char '\n' source)
let trim_cr s = if String.ends_with ~suffix:"\r" s then String.sub s 0 (String.length s - 1) else s
let paint enabled code text = if enabled then "\027[" ^ code ^ "m" ^ text ^ "\027[0m" else text

let render ?(color = false) ~source d =
  let out = Buffer.create 256 in
  let level, level_color =
    match d.severity with Error -> ("error", "1;31") | Warning -> ("warning", "1;33")
  in
  let level = paint color level_color level in
  let code = match d.code with None -> "" | Some c -> "[" ^ c ^ "]" in
  Buffer.add_string out
    (match d.span with
    | None -> Printf.sprintf "%s%s: %s\n" level code d.message
    | Some span ->
        Printf.sprintf "%s:%d:%d: %s%s: %s\n" span.file span.start_pos.line span.start_pos.column
          level code d.message);
  (match d.span with
  | None -> ()
  | Some span ->
      let source_lines = lines source in
      let line_no = span.start_pos.line in
      if line_no > 0 && line_no <= Array.length source_lines then (
        let line = trim_cr source_lines.(line_no - 1) in
        let width = String.length (string_of_int line_no) in
        Buffer.add_string out
          (Printf.sprintf " %s--> %s:%d:%d\n" (String.make width ' ') span.file line_no
             span.start_pos.column);
        Buffer.add_string out (Printf.sprintf " %s |\n" (String.make width ' '));
        Buffer.add_string out (Printf.sprintf "%*d | %s\n" width line_no line);
        let start_col = max 1 span.start_pos.column in
        let end_col =
          if span.end_pos.line = line_no then max (start_col + 1) span.end_pos.column
          else String.length line + 1
        in
        let end_col = min (String.length line + 1) end_col in
        let marker_len = max 1 (end_col - start_col) in
        let marker = String.make (start_col - 1) ' ' ^ String.make marker_len '^' in
        Buffer.add_string out
          (Printf.sprintf " %s | %s\n" (String.make width ' ') (paint color level_color marker))));
  List.iter (fun note -> Buffer.add_string out ("  = note: " ^ note ^ "\n")) d.notes;
  Buffer.contents out

let render_many ?(color = false) ~source diagnostics =
  let out = Buffer.create 512 in
  List.iter (fun d -> Buffer.add_string out (render ~color ~source d)) diagnostics;
  let errors = count Error diagnostics and warnings = count Warning diagnostics in
  (if errors > 0 || warnings > 0 then
     let summary =
       Printf.sprintf "opc: %d error%s, %d warning%s\n" errors
         (if errors = 1 then "" else "s")
         warnings
         (if warnings = 1 then "" else "s")
     in
     Buffer.add_string out summary);
  Buffer.contents out
