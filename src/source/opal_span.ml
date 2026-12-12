type position = { offset : int; line : int; column : int }
type t = { file : string; start_pos : position; end_pos : position }

let point file pos = { file; start_pos = pos; end_pos = pos }
let to_string s =
  Printf.sprintf "%s:%d:%d" s.file s.start_pos.line s.start_pos.column
