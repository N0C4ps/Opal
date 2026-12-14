type kind =
  | Word of string
  | Number of string
  | Character_literal of string
  | Quoted of string
  | Symbol of string
  | Doc_comment of string
  | Eof

type t = { kind : kind; span : Opal_span.t }

let describe = function
  | Word s -> Printf.sprintf "word '%s'" s
  | Number n -> n
  | Character_literal _ -> "character literal"
  | Quoted _ -> "quoted token"
  | Symbol s -> Printf.sprintf "symbol '%s'" s
  | Doc_comment _ -> "documentation comment"
  | Eof -> "end of file"
