open Opal_token
open Opal_ast

type result = {
  program : Opal_ast.program;
  types : Opal_nominal.declaration list;
  constants : Opal_ast.binding_decl list;
  diagnostics : Opal_diagnostic.t list;
}

exception Parse_error of Opal_diagnostic.t

let parse (tokens : Opal_token.t list) =
  let tokens = match tokens with [] -> [] | xs -> xs in
  let eof_span =
    match List.rev tokens with
    | t :: _ -> t.span
    | [] ->
        {
          Opal_span.file = "<input>";
          start_pos = { offset = 0; line = 1; column = 1 };
          end_pos = { offset = 0; line = 1; column = 1 };
        }
  in
  let eof = { kind = Eof; span = eof_span } in
  let a = Array.of_list (if tokens = [] then [ eof ] else tokens) in
  let index = ref 0 in
  let current () = a.(min !index (Array.length a - 1)) in
  let kind () = (current ()).kind in
  let take () =
    let t = current () in
    if !index < Array.length a - 1 then incr index;
    t
  in
  let cover first last = { first with Opal_span.end_pos = last.Opal_span.end_pos } in
  let diagnostics = ref [] in
  let current_function_scope = ref [] in
  let function_decl_ref : (string list -> string list -> Opal_ast.function_decl) ref =
    ref (fun _ _ -> assert false)
  in
  let report_at ?(code = "P0001") span message =
    diagnostics := Opal_diagnostic.error ~code ~span message :: !diagnostics
  in
  let fail_at ?(code = "P0001") span message =
    raise (Parse_error (Opal_diagnostic.error ~code ~span message))
  in
  let fail ?(code = "P0001") message = fail_at ~code (current ()).span message in
  let accept_word w =
    if kind () = Word w then (
      ignore (take ());
      true)
    else false
  in
  let accept_symbol s = if kind () = Symbol s then Some (take ()) else None in
  let parse_conditional_ref : (unit -> Opal_ast.conditional) ref = ref (fun () -> assert false) in
  let parse_match_ref : (bool -> Opal_ast.expression) ref = ref (fun _ -> assert false) in
  let parse_loop_ref : ((string * Opal_span.t) option -> Opal_ast.loop) ref =
    ref (fun _ -> assert false)
  in
  let parse_expression_ref : (int -> Opal_ast.expression) ref = ref (fun _ -> assert false) in
  let expression_span_ref : (Opal_ast.expression -> Opal_span.t) ref =
    ref (fun _ -> assert false)
  in
  let expect_symbol s =
    match accept_symbol s with
    | Some t -> t
    | None ->
        fail ~code:"P0002"
          (Printf.sprintf "expected '%s', found %s" s (Opal_token.describe (kind ())))
  in
  let expect_word s =
    match kind () with
    | Word found when found = s -> take ()
    | _ ->
        fail ~code:"P0002"
          (Printf.sprintf "expected '%s', found %s" s (Opal_token.describe (kind ())))
  in
  let reserved =
    [
      "fn";
      "mut";
      "return";
      "const";
      "val";
      "var";
      "if";
      "else";
      "match";
      "is";
      "give";
      "and";
      "or";
      "not";
      "loop";
      "while";
      "for";
      "in";
      "step";
      "break";
      "continue";
      "i8";
      "i16";
      "i32";
      "i64";
      "i128";
      "u8";
      "u16";
      "u32";
      "u64";
      "u128";
      "isize";
      "usize";
      "f32";
      "f64";
      "bool";
      "char";
      "void";
      "Region";
      "str";
      "extern";
      "type";
      "struct";
      "enum";
      "priv";
      "mmio";
      "raw_ptr";
      "repeat";
      "view";
      "move";
      "defer";
      "true";
      "false";
    ]
  in
  let identifier () =
    match take () with
    | { kind = Word name; _ } when not (List.mem name reserved) -> name
    | token ->
        fail_at ~code:"P0003" token.span
          (Printf.sprintf "expected an identifier, found %s" (Opal_token.describe token.kind))
  in
  let rec value_type () =
    match take () with
    | { kind = Word (("i8" | "i16" | "i32" | "i64" | "i128") as name); _ } ->
        Signed (int_of_string (String.sub name 1 (String.length name - 1)))
    | { kind = Word (("u8" | "u16" | "u32" | "u64" | "u128") as name); _ } ->
        Unsigned (int_of_string (String.sub name 1 (String.length name - 1)))
    | { kind = Word "isize"; _ } -> Isize
    | { kind = Word "usize"; _ } -> Usize
    | { kind = Word "f32"; _ } -> F32
    | { kind = Word "f64"; _ } -> F64
    | { kind = Word "bool"; _ } -> Bool
    | { kind = Word "char"; _ } -> Char
    | { kind = Word "void"; _ } -> Void
    | { kind = Word "Region"; _ } -> Region
    | { kind = Word "str"; _ } -> Str
    | { kind = Word name; _ }
      when (not (List.mem name reserved)) && name <> "" && name.[0] >= 'A' && name.[0] <= 'Z' ->
        Named name
    | { kind = Word "mut"; _ } when kind () = Word "mmio" ->
        ignore (take ());
        Mmio (true, value_type ())
    | { kind = Word "mmio"; _ } -> Mmio (false, value_type ())
    | { kind = Word "mut"; _ } when kind () = Word "raw_ptr" ->
        ignore (take ());
        Raw_pointer (true, value_type ())
    | { kind = Word "raw_ptr"; _ } -> Raw_pointer (false, value_type ())
    | { kind = Symbol "("; span } -> (
        if kind () = Symbol ")" then
          fail_at ~code:"P0070" span
            "'()' is not a type; the unit type is 'void' and tuples need at least two elements";
        let rec elements acc =
          let element = value_type () in
          match kind () with
          | Symbol "," ->
              ignore (take ());
              if kind () = Symbol ")" then
                fail ~code:"P0072" "a tuple type cannot end with a trailing comma"
              else elements (element :: acc)
          | Symbol ")" -> List.rev (element :: acc)
          | _ -> fail ~code:"P0074" "expected ',' or ')' in a tuple type"
        in
        let types = elements [] in
        ignore (expect_symbol ")");
        match types with
        | [ _ ] ->
            fail_at ~code:"P0071" span
              "a tuple type needs at least two elements; write the type itself for one element"
        | types -> Tuple types)
    | { kind = Word "mut"; _ } when kind () = Word "view" ->
        ignore (take ());
        View (true, value_type ())
    | { kind = Word "view"; _ } -> View (false, value_type ())
    | { kind = Word "mut"; _ } ->
        ignore (expect_symbol "[");
        ignore (expect_symbol "]");
        Slice (true, value_type ())
    | { kind = Symbol "["; _ } when kind () = Symbol "]" ->
        ignore (take ());
        Slice (false, value_type ())
    | { kind = Symbol "["; span } -> (
        let rec length_of = function
          | Integer literal -> Length_integer literal
          | Name (name, name_span) -> Length_name (name, name_span)
          | Grouped (inner, _) -> length_of inner
          | Binary
              {
                left;
                operator = (Add | Subtract | Multiply | Divide | Remainder) as operator;
                right;
                span;
                _;
              } ->
              Length_binary (length_of left, operator, length_of right, span)
          | other ->
              fail_at ~code:"P0079"
                (expression_span_ref.contents other)
                "an array length must be an integer literal, a constant name or arithmetic on them"
        in
        let length = length_of (!parse_expression_ref 0) in
        ignore (expect_symbol "]");
        let element = value_type () in
        ignore span;
        match length with
        | Length_integer { negative = false; digits; _ } when String.length digits <= 9 ->
            Array (int_of_string digits, element)
        | length -> Array_pending (length, element))
    | token ->
        fail_at ~code:"P0004" token.span
          (Printf.sprintf "expected a type, found %s" (Opal_token.describe token.kind))
  in
  let is_float spelling =
    if String.starts_with ~prefix:"0x" spelling then
      String.contains spelling 'p' || String.contains spelling 'P'
    else
      String.contains spelling '.' || String.contains spelling 'e' || String.contains spelling 'E'
  in
  let is_digit base c =
    match c with
    | '0' .. '9' -> Char.code c - 48 < base
    | 'a' .. 'f' -> base = 16
    | 'A' .. 'F' -> base = 16
    | _ -> false
  in
  let valid_digit_group base text =
    String.length text > 0
    &&
    let valid = ref true in
    String.iteri
      (fun i c ->
        if c = '_' then (
          if
            i = 0
            || i = String.length text - 1
            || text.[i - 1] = '_'
            || text.[i + 1] = '_'
            || (not (is_digit base text.[i - 1]))
            || not (is_digit base text.[i + 1])
          then valid := false)
        else if not (is_digit base c) then valid := false)
      text;
    !valid
  in
  let decimal_integer_value raw =
    let base, body =
      if String.starts_with ~prefix:"0x" raw then (16, String.sub raw 2 (String.length raw - 2))
      else if String.starts_with ~prefix:"0b" raw then (2, String.sub raw 2 (String.length raw - 2))
      else if String.starts_with ~prefix:"0o" raw then (8, String.sub raw 2 (String.length raw - 2))
      else (10, raw)
    in
    if body = "" || not (valid_digit_group base body) then
      Error "invalid integer literal or digit separator"
    else
      let digits = String.to_seq body |> Seq.filter (fun c -> c <> '_') |> String.of_seq in
      if base = 10 && String.length digits > 1 && digits.[0] = '0' then
        Error "decimal integer literals cannot have leading zeroes; use the 0o prefix for octal"
      else
        let out = ref "0" in
        String.iter
          (fun c ->
            let d =
              if c >= '0' && c <= '9' then Char.code c - 48
              else if c >= 'a' && c <= 'f' then Char.code c - 87
              else Char.code c - 55
            in
            let carry = ref d
            and buf = Bytes.make (String.length !out + 8) '0'
            and pos = ref (String.length !out + 7) in
            for i = String.length !out - 1 downto 0 do
              let v = ((Char.code !out.[i] - 48) * base) + !carry in
              Bytes.set buf !pos (Char.chr (48 + (v mod 10)));
              carry := v / 10;
              decr pos
            done;
            while !carry > 0 do
              Bytes.set buf !pos (Char.chr (48 + (!carry mod 10)));
              carry := !carry / 10;
              decr pos
            done;
            out := Bytes.sub_string buf (!pos + 1) (Bytes.length buf - !pos - 1))
          digits;
        Ok !out
  in
  let valid_float raw =
    let split_once chars text =
      let found = ref None and valid = ref true in
      String.iteri
        (fun i c ->
          if List.mem c chars then
            match !found with None -> found := Some i | Some _ -> valid := false)
        text;
      if not !valid then None
      else
        Option.map
          (fun i -> (String.sub text 0 i, String.sub text (i + 1) (String.length text - i - 1)))
          !found
    in
    let exponent_valid base exp =
      let exp =
        if String.length exp > 0 && (exp.[0] = '+' || exp.[0] = '-') then
          String.sub exp 1 (String.length exp - 1)
        else exp
      in
      valid_digit_group base exp
    in
    if String.starts_with ~prefix:"0x" raw then
      let body = String.sub raw 2 (String.length raw - 2) in
      match split_once [ 'p'; 'P' ] body with
      | Some (mantissa, exponent) ->
          let mantissa_ok =
            match split_once [ '.' ] mantissa with
            | None -> valid_digit_group 16 mantissa
            | Some (left, right) -> valid_digit_group 16 left && valid_digit_group 16 right
          in
          mantissa_ok && exponent_valid 10 exponent
      | None -> false
    else
      let mantissa, exponent =
        match split_once [ 'e'; 'E' ] raw with None -> (raw, None) | Some (m, e) -> (m, Some e)
      in
      let mantissa_ok =
        match split_once [ '.' ] mantissa with
        | None -> exponent <> None && valid_digit_group 10 mantissa
        | Some (left, right) -> valid_digit_group 10 left && valid_digit_group 10 right
      in
      mantissa_ok && match exponent with None -> true | Some e -> exponent_valid 10 e
  in
  let decode_character raw span =
    let scalar_valid cp = cp >= 0 && cp <= 0x10ffff && not (cp >= 0xd800 && cp <= 0xdfff) in
    let hex c =
      match c with
      | '0' .. '9' -> Char.code c - 48
      | 'a' .. 'f' -> Char.code c - 87
      | 'A' .. 'F' -> Char.code c - 55
      | _ -> -1
    in
    let utf8_one s =
      let n = String.length s in
      if n = 0 then None
      else
        let b i = Char.code s.[i] in
        let first = b 0 in
        let len, cp, min =
          if first < 0x80 then (1, first, 0)
          else if first land 0xe0 = 0xc0 then (2, first land 0x1f, 0x80)
          else if first land 0xf0 = 0xe0 then (3, first land 0x0f, 0x800)
          else if first land 0xf8 = 0xf0 then (4, first land 0x07, 0x10000)
          else (0, 0, 0)
        in
        if len = 0 || n <> len then None
        else
          let value = ref cp and valid = ref true in
          for i = 1 to len - 1 do
            let next = b i in
            if next land 0xc0 <> 0x80 then valid := false
            else value := (!value lsl 6) lor (next land 0x3f)
          done;
          if (not !valid) || !value < min || not (scalar_valid !value) then None else Some !value
    in
    let decoded =
      if String.length raw > 0 && raw.[0] = '\\' then begin
        if String.length raw < 2 then None
        else
          match raw.[1] with
          | 'n' when String.length raw = 2 -> Some 10
          | 'r' when String.length raw = 2 -> Some 13
          | 't' when String.length raw = 2 -> Some 9
          | '0' when String.length raw = 2 -> Some 0
          | '\\' when String.length raw = 2 -> Some 92
          | '\'' when String.length raw = 2 -> Some 39
          | '"' when String.length raw = 2 -> Some 34
          | 'x' -> None
          | 'u' when String.length raw >= 5 && raw.[2] = '{' && raw.[String.length raw - 1] = '}' ->
              let value = ref 0 and valid = ref true in
              for i = 3 to String.length raw - 2 do
                let d = hex raw.[i] in
                if d < 0 then valid := false else value := (!value lsl 4) lor d
              done;
              if !valid && String.length raw >= 5 && String.length raw <= 10 && scalar_valid !value
              then Some !value
              else None
          | _ -> None
      end
      else utf8_one raw
    in
    match decoded with
    | Some cp -> cp
    | None ->
        fail_at ~code:"P0020" span
          "character literal must contain exactly one valid Unicode scalar value"
  in
  let is_relational = function
    | Equal | Not_equal | Less_than | Less_equal | Greater_than | Greater_equal -> true
    | _ -> false
  in
  let infix = function
    | Symbol "*" -> Some (Multiply, 80)
    | Symbol "/" -> Some (Divide, 80)
    | Symbol "%" -> Some (Remainder, 80)
    | Symbol "+" -> Some (Add, 70)
    | Symbol "-" -> Some (Subtract, 70)
    | Symbol "<<" -> Some (Shift_left, 60)
    | Symbol ">>" -> Some (Shift_right, 60)
    | Symbol "&" -> Some (Bitwise_and, 50)
    | Symbol "^" -> Some (Bitwise_xor, 50)
    | Symbol "|" -> Some (Bitwise_or, 50)
    | Symbol "==" -> Some (Equal, 40)
    | Symbol "!=" -> Some (Not_equal, 40)
    | Symbol "<" -> Some (Less_than, 40)
    | Symbol "<=" -> Some (Less_equal, 40)
    | Symbol ">" -> Some (Greater_than, 40)
    | Symbol ">=" -> Some (Greater_equal, 40)
    | Word "and" -> Some (Logical_and, 30)
    | Word "or" -> Some (Logical_or, 20)
    | _ -> None
  in
  (* [.Variant], [.Variant(a, _)], [.Variant { f, g: h, _ }] (also written [Type.Variant ...]). *)
  let parse_variant_pattern () =
    let start = current () in
    (match kind () with
    | Word w when w <> "" && w.[0] >= 'A' && w.[0] <= 'Z' && not (List.mem w reserved) ->
        ignore (take ())
    | _ -> ());
    ignore (expect_symbol ".");
    let variant_token = current () in
    let pattern_variant = identifier () in
    let binder () =
      match kind () with
      | Word "_" ->
          let token = take () in
          Ignore token.span
      | _ ->
          let bind_mutable = accept_word "mut" in
          let token = current () in
          let bind_name = identifier () in
          Bind { bind_name; bind_mutable; bind_span = token.span }
    in
    let pattern_payload, last_span =
      match kind () with
      | Symbol "(" ->
          ignore (take ());
          let rec binders acc =
            let b = binder () in
            match kind () with
            | Symbol "," ->
                ignore (take ());
                if kind () = Symbol ")" then List.rev (b :: acc) else binders (b :: acc)
            | Symbol ")" -> List.rev (b :: acc)
            | _ -> fail ~code:"P0074" "expected ',' or ')' in a variant pattern"
          in
          let list = binders [] in
          let close = expect_symbol ")" in
          (Pattern_positional list, close.span)
      | Symbol "{" ->
          ignore (take ());
          let rec fields acc rest =
            match kind () with
            | Symbol "}" -> (List.rev acc, rest)
            | Eof -> fail ~code:"P0005" "expected '}' before end of file"
            | Word "_" ->
                ignore (take ());
                separator acc true
            | _ ->
                let token = current () in
                let name = identifier () in
                let b =
                  if accept_symbol ":" <> None then binder ()
                  else Bind { bind_name = name; bind_mutable = false; bind_span = token.span }
                in
                separator ((name, b, token.span) :: acc) rest
          and separator acc rest =
            match kind () with
            | Symbol "," ->
                ignore (take ());
                fields acc rest
            | Symbol "}" -> (List.rev acc, rest)
            | _ -> fail ~code:"P0074" "expected ',' or '}' in a variant pattern"
          in
          let listed, rest = fields [] false in
          let close = expect_symbol "}" in
          (Pattern_fields (listed, rest), close.span)
      | _ -> (Pattern_unit, variant_token.span)
    in
    { pattern_variant; pattern_payload; pattern_variant_span = cover start.span last_span }
  in
  (* True inside the condition of [if]/[while]/[for]: [Name {] there opens the body, so a struct
     literal needs parentheses. *)
  let no_struct_literal = ref false in
  let rec parse_expression minimum =
    let left = parse_prefix () in
    parse_tail left minimum
  and parse_prefix () = parse_postfix (parse_primary ())
  (* Tuple element access binds tighter than every operator: [-t.0] is [-(t.0)]. *)
  and parse_postfix expression =
    match (kind (), a.(min (!index + 1) (Array.length a - 1)).kind) with
    | Symbol ".", Number spelling ->
        ignore (take ());
        let index_token = take () in
        let valid =
          spelling <> ""
          && String.for_all (fun c -> c >= '0' && c <= '9') spelling
          && (spelling = "0" || spelling.[0] <> '0')
        in
        if not valid then
          fail_at ~code:"P0073" index_token.span
            "a tuple index must be a decimal integer literal such as 0 or 1";
        let position =
          match int_of_string_opt spelling with
          | Some value -> value
          | None -> fail_at ~code:"P0073" index_token.span "tuple index is too large"
        in
        parse_postfix
          (Tuple_access (expression, position, cover (expression_span expression) index_token.span))
    | Symbol ".", Word "ptr" ->
        (* [s.ptr]: the C pointer to the first element of a slice or view. *)
        ignore (take ());
        let property = take () in
        let span = cover (expression_span expression) property.span in
        parse_postfix (Call ("opal.slice_pointer", [ expression ], span))
    | Symbol ".", Word "bytes" ->
        (* [s.bytes]: the bytes of a str as a read-only slice. *)
        ignore (take ());
        let property = take () in
        let span = cover (expression_span expression) property.span in
        parse_postfix (Call ("opal.str.bytes", [ expression ], span))
    | Symbol ".", Word "len" ->
        ignore (take ());
        let property = take () in
        parse_postfix (Array_length (expression, cover (expression_span expression) property.span))
    | Symbol ".", Word variant
      when (match expression with
             | Name (n, _) -> n <> "" && n.[0] >= 'A' && n.[0] <= 'Z'
             | _ -> false)
           && variant <> ""
           && variant.[0] >= 'A'
           && variant.[0] <= 'Z'
           && not (List.mem variant reserved) ->
        (* [Type.Variant...]: a variant of an enum. *)
        ignore (take ());
        let token = take () in
        let type_name = match expression with Name (n, _) -> Some n | _ -> None in
        parse_postfix (enum_literal type_name (expression_span expression) token)
    | Symbol ".", Word name
      when (not (List.mem name reserved))
           && !index + 2 < Array.length a
           && a.(!index + 2).kind = Symbol "(" ->
        (* [obj.method(args)] and [Type.function(args)]. *)
        ignore (take ());
        ignore (take ());
        ignore (take ());
        let rec arguments acc =
          match kind () with
          | Symbol ")" -> List.rev acc
          | Eof -> fail ~code:"P0012" "expected ')' after call arguments"
          | _ -> (
              let arg = parse_expression 0 in
              match kind () with
              | Symbol "," ->
                  ignore (take ());
                  arguments (arg :: acc)
              | Symbol ")" -> List.rev (arg :: acc)
              | _ -> fail ~code:"P0013" "expected ',' or ')' after call argument")
        in
        let saved_literals = !no_struct_literal in
        no_struct_literal := false;
        let args = arguments [] in
        no_struct_literal := saved_literals;
        let close = expect_symbol ")" in
        parse_postfix
          (Method_call
             {
               method_receiver = expression;
               method_name = name;
               method_args = args;
               method_span = cover (expression_span expression) close.span;
               method_resolved = None;
             })
    | Symbol ".", Word name when not (List.mem name reserved) ->
        (* [p.x]: a struct field, resolved by the semantic phase once the type is known. *)
        ignore (take ());
        let property = take () in
        parse_postfix
          (Field_access (expression, name, cover (expression_span expression) property.span))
    | Symbol ".*", _ ->
        let star = take () in
        parse_postfix (Deref (expression, cover (expression_span expression) star.span))
    | Symbol "[", _ ->
        ignore (take ());
        let range_follows () = match kind () with Symbol (".." | "..=") -> true | _ -> false in
        let finish_slice lower =
          let inclusive = kind () = Symbol "..=" in
          ignore (take ());
          let upper = match kind () with Symbol "]" -> None | _ -> Some (parse_expression 0) in
          let close = expect_symbol "]" in
          Slice_expression
            {
              base = expression;
              lower;
              upper;
              inclusive;
              mutable_view = false;
              span = cover (expression_span expression) close.span;
            }
        in
        if range_follows () then parse_postfix (finish_slice None)
        else
          let position = parse_expression 0 in
          if range_follows () then parse_postfix (finish_slice (Some position))
          else
            let close = expect_symbol "]" in
            parse_postfix
              (Index (expression, position, cover (expression_span expression) close.span))
    | _ -> expression
  (* [Name { x: 1, y }] or [.{ x: 1 }], with [{] as the current token. Parentheses, call arguments
     and brackets allow it again inside a condition. *)
  and struct_literal type_name start =
    let saved = !no_struct_literal in
    no_struct_literal := false;
    ignore (expect_symbol "{");
    let rec fields acc =
      match kind () with
      | Symbol "}" -> List.rev acc
      | Eof -> fail ~code:"P0005" "expected '}' before end of file"
      | _ -> (
          let name_token = current () in
          let name = identifier () in
          let field =
            if accept_symbol ":" <> None then (name, parse_expression 0, name_token.span)
            else (name, Name (name, name_token.span), name_token.span)
          in
          match kind () with
          | Symbol "," ->
              ignore (take ());
              fields (field :: acc)
          | Symbol "}" -> List.rev (field :: acc)
          | _ -> fail ~code:"P0090" "expected ',' or '}' in a struct literal")
    in
    let literal_fields = fields [] in
    let close = expect_symbol "}" in
    no_struct_literal := saved;
    Struct_literal
      { literal_type = type_name; literal_fields; literal_span = cover start close.span }
  (* After [Type.Variant] or [.Variant]: the optional [(args)] or [{ fields }]. *)
  and enum_literal type_name start variant_token =
    let variant = match variant_token.kind with Word w -> w | _ -> "" in
    let finish payload close_span =
      Enum_literal
        {
          enum_type = type_name;
          enum_variant = variant;
          enum_payload = payload;
          enum_span = cover start close_span;
        }
    in
    match kind () with
    | Symbol "(" ->
        ignore (take ());
        let rec arguments acc =
          match kind () with
          | Symbol ")" -> List.rev acc
          | Eof -> fail ~code:"P0012" "expected ')' after the variant data"
          | _ -> (
              let arg = parse_expression 0 in
              match kind () with
              | Symbol "," ->
                  ignore (take ());
                  arguments (arg :: acc)
              | Symbol ")" -> List.rev (arg :: acc)
              | _ -> fail ~code:"P0013" "expected ',' or ')' after the variant data")
        in
        let saved = !no_struct_literal in
        no_struct_literal := false;
        let args = arguments [] in
        no_struct_literal := saved;
        let close = expect_symbol ")" in
        finish (Payload_positional args) close.span
    | Symbol "{" when not !no_struct_literal -> (
        match struct_literal None start with
        | Struct_literal { literal_fields; literal_span; _ } ->
            finish (Payload_named literal_fields) literal_span
        | _ -> assert false)
    | _ -> finish Payload_none variant_token.span
  and parse_primary () =
    match take () with
    | { kind = Symbol "-"; span } ->
        let operand = parse_expression 90 in
        Unary_negate (operand, cover span (expression_span operand))
    | { kind = Symbol "~"; span } ->
        let operand = parse_expression 90 in
        Unary (Bitwise_not, operand, cover span (expression_span operand))
    | { kind = Word "not"; span } ->
        let operand = parse_expression 90 in
        Unary (Logical_not, operand, cover span (expression_span operand))
    | { kind = Symbol "+"; span } ->
        fail_at ~code:"P0030" span "unary '+' is not part of Opal; write the value without it"
    | { kind = Symbol (("++" | "--") as op); span } ->
        fail_at ~code:"P0031" span ("'" ^ op ^ "' increment operators are not part of Opal")
    | { kind = Symbol (("&&" | "||") as op); span } ->
        fail_at ~code:"P0032" span ("logical operators use 'and' and 'or', not '" ^ op ^ "'")
    | { kind = Symbol "!"; span } ->
        fail_at ~code:"P0032" span
          "logical negation uses 'not'; '!' is reserved for function effect permission"
    | { kind = Symbol "("; span } -> (
        if kind () = Symbol ")" then
          fail_at ~code:"P0070" span
            "'()' is not a value; the unit type is 'void' and tuples need at least two elements";
        let saved_literals = !no_struct_literal in
        no_struct_literal := false;
        let first = parse_expression 0 in
        match kind () with
        | Symbol "," ->
            let rec rest acc =
              match kind () with
              | Symbol "," ->
                  ignore (take ());
                  if kind () = Symbol ")" then
                    fail ~code:"P0072" "a tuple cannot end with a trailing comma"
                  else rest (parse_expression 0 :: acc)
              | Symbol ")" -> List.rev acc
              | _ -> fail ~code:"P0074" "expected ',' or ')' in a tuple"
            in
            let elements = rest [ first ] in
            let close = expect_symbol ")" in
            no_struct_literal := saved_literals;
            Tuple_expression (elements, cover span close.span)
        | _ ->
            let close = expect_symbol ")" in
            no_struct_literal := saved_literals;
            Grouped (first, cover span close.span))
    | { kind = Symbol "."; span } when kind () = Symbol "{" -> struct_literal None span
    | { kind = Symbol "."; span }
      when match kind () with
           | Word w -> w <> "" && w.[0] >= 'A' && w.[0] <= 'Z' && not (List.mem w reserved)
           | _ -> false ->
        let variant = take () in
        enum_literal None span variant
    | { kind = Symbol "["; span } -> (
        if kind () = Symbol "]" then
          let close = take () in
          Array_expression ([], cover span close.span)
        else
          let first = parse_expression 0 in
          match kind () with
          | Word "repeat" ->
              ignore (take ());
              let count = parse_expression 0 in
              let close = expect_symbol "]" in
              Array_repeat (first, count, cover span close.span)
          | _ ->
              let rec rest acc =
                match kind () with
                | Symbol "," ->
                    ignore (take ());
                    if kind () = Symbol "]" then
                      fail ~code:"P0072" "an array literal cannot end with a trailing comma"
                    else rest (parse_expression 0 :: acc)
                | Symbol "]" -> List.rev acc
                | _ -> fail ~code:"P0074" "expected ',', 'repeat' or ']' in an array literal"
              in
              let elements = rest [ first ] in
              let close = expect_symbol "]" in
              Array_expression (elements, cover span close.span))
    | { kind = Number spelling; span } -> (
        if is_float spelling then
          if not (valid_float spelling) then
            fail_at ~code:"P0023" span ("malformed floating-point literal " ^ spelling)
          else Float { spelling; hexadecimal = String.starts_with ~prefix:"0x" spelling; span }
        else
          match decimal_integer_value spelling with
          | Ok digits -> Integer { negative = false; digits; span }
          | Error message -> fail_at ~code:"P0023" span message)
    | { kind = Character_literal raw; span } -> Character (decode_character raw span, span)
    | { kind = Quoted raw; span } -> Format_string (raw, span)
    | { kind = Word "if"; _ } ->
        decr index;
        If_expression (!parse_conditional_ref ())
    | { kind = Word "match"; _ } ->
        decr index;
        !parse_match_ref false
    | { kind = Word "loop"; _ } ->
        decr index;
        Loop_expression (!parse_loop_ref None)
    | { kind = Symbol "@"; span } ->
        let identifier_token = current () in
        let name = identifier () in
        let double_underscore =
          let rec has i =
            i + 1 < String.length name && ((name.[i] = '_' && name.[i + 1] = '_') || has (i + 1))
          in
          has 0
        in
        let valid =
          String.length name > 0
          && name.[0] >= 'a'
          && name.[0] <= 'z'
          && name.[String.length name - 1] <> '_'
          && (not double_underscore)
          && String.for_all
               (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '_')
               name
        in
        if not valid then
          fail_at ~code:"P0060" identifier_token.span
            "loop labels must use lowercase ASCII snake_case and cannot start/end with '_' or \
             contain '__'";
        let loop = !parse_loop_ref (Some (name, cover span identifier_token.span)) in
        Loop_expression loop
    | { kind = Word "true"; span } -> Boolean (true, span)
    | { kind = Word "false"; span } -> Boolean (false, span)
    | { kind = Word "view"; span } ->
        let operand = parse_prefix () in
        View_expression
          { operand; mutable_view = false; span = cover span (expression_span operand) }
    | { kind = Word "move"; span } ->
        let operand = parse_prefix () in
        Move_expression (operand, cover span (expression_span operand))
    | { kind = Word "mut"; span } -> (
        (* Above the comparison level, so that [mut v is .A(x)] tests [mut v]. *)
        let value = parse_expression 41 in
        match value with
        | View_expression view ->
            View_expression { view with mutable_view = true; span = cover span view.span }
        | Slice_expression view ->
            (* [mut array[a..b]] is a writable view, not a place passed by reference. *)
            Slice_expression { view with mutable_view = true; span = cover span view.span }
        | _ -> Mut_argument (value, cover span (expression_span value)))
    | { kind = Word (("f32" | "f64") as name); span } when accept_symbol "." <> None -> (
        let typ = if name = "f32" then F32 else F64 in
        match take () with
        | { kind = Word (("NAN" | "INFINITY") as member); _ } -> Float_constant (typ, member, span)
        | token ->
            fail_at ~code:"P0021" token.span "expected NAN or INFINITY after floating-point type")
    | { kind = Word name; span } when not (List.mem name reserved) ->
        (* [arch.x86.name(...)]: the intrinsics of the x86 system module. *)
        let name =
          if
            name = "arch"
            && kind () = Symbol "."
            && !index + 3 < Array.length a
            && a.(!index + 1).kind = Word "x86" && a.(!index + 2).kind = Symbol "."
            && match a.(!index + 3).kind with Word _ -> true | _ -> false
          then begin
            ignore (take ());
            ignore (take ());
            ignore (take ());
            match take () with { kind = Word member; _ } -> "arch.x86." ^ member | _ -> name
          end
          else name
        in
        if accept_symbol "(" <> None then (
          let rec arguments acc =
            match kind () with
            | Symbol ")" -> List.rev acc
            | Eof -> fail ~code:"P0012" "expected ')' after call arguments"
            | _ -> (
                let arg = parse_expression 0 in
                match kind () with
                | Symbol "," ->
                    ignore (take ());
                    arguments (arg :: acc)
                | Symbol ")" -> List.rev (arg :: acc)
                | _ -> fail ~code:"P0013" "expected ',' or ')' after call argument")
          in
          let saved_literals = !no_struct_literal in
          no_struct_literal := false;
          let args = arguments [] in
          no_struct_literal := saved_literals;
          let close = expect_symbol ")" in
          Call (name, args, cover span close.span))
        else if
          (not !no_struct_literal)
          && kind () = Symbol "{"
          && name <> ""
          && name.[0] >= 'A'
          && name.[0] <= 'Z'
        then struct_literal (Some name) span
        else Name (name, span)
    | token ->
        fail_at ~code:"P0014" token.span
          (Printf.sprintf "expected a value, parameter name, or function call; found %s"
             (Opal_token.describe token.kind))
  and parse_tail left minimum =
    match infix (kind ()) with
    | Some (operator, precedence) when precedence >= minimum ->
        let token = take () in
        if
          is_relational operator
          &&
          match left with
          | Binary { operator = previous; _ } -> is_relational previous
          | _ -> false
        then
          fail_at ~code:"P0033" token.span
            "relational operators cannot be chained; combine comparisons explicitly with 'and'"
        else
          let right = parse_expression (precedence + 1) in
          let combined =
            Binary
              {
                left;
                operator;
                right;
                operator_span = token.span;
                span = cover (expression_span left) (expression_span right);
              }
          in
          parse_tail combined minimum
    | None when kind () = Word "is" && 40 >= minimum ->
        let is_token = take () in
        let pattern = parse_variant_pattern () in
        parse_tail
          (Is_expression
             {
               is_operand = left;
               is_pattern = pattern;
               is_span = cover (expression_span left) pattern.pattern_variant_span;
             })
          minimum
        |> fun e ->
        ignore is_token;
        e
    | None
      when (match kind () with
             | Word ("to" | "wrap" | "saturate" | "bits" | "try") -> true
             | _ -> false)
           && 85 >= minimum ->
        let operator = take () in
        let policy =
          match operator.kind with
          | Word "to" -> Safe_conversion
          | Word "wrap" ->
              ignore (expect_word "to");
              Wrap_conversion
          | Word "saturate" ->
              ignore (expect_word "to");
              Saturate_conversion
          | Word "bits" ->
              ignore (expect_word "to");
              Bits_conversion
          | Word "try" ->
              ignore (expect_word "to");
              Try_conversion
          | _ -> assert false
        in
        let target = value_type () in
        let combined =
          Convert (policy, left, target, cover (expression_span left) a.(!index - 1).span)
        in
        parse_tail combined minimum
    | None when match kind () with Symbol ("++" | "--") -> true | _ -> false ->
        let token = take () in
        fail_at ~code:"P0031" token.span
          (Printf.sprintf "'%s' increment operators are not part of Opal"
             (match token.kind with Symbol s -> s | _ -> ""))
    | None when match kind () with Symbol ("&&" | "||") -> true | _ -> false ->
        let token = take () in
        fail_at ~code:"P0032" token.span
          (Printf.sprintf "logical operators use 'and' and 'or', not '%s'"
             (match token.kind with Symbol s -> s | _ -> ""))
    | None when kind () = Symbol "!" ->
        fail ~code:"P0032"
          "logical negation uses 'not'; '!' is reserved for function effect permission"
    | _ -> left
  and expression_span = function
    | Integer x -> x.span
    | Float x -> x.span
    | Boolean (_, s)
    | Character (_, s)
    | Unary_negate (_, s)
    | Unary (_, _, s)
    | Grouped (_, s)
    | Format_string (_, s)
    | Name (_, s)
    | Mut_argument (_, s)
    | Call (_, _, s)
    | Tuple_expression (_, s)
    | Tuple_access (_, _, s)
    | Field_access (_, _, s)
    | Array_expression (_, s)
    | Array_repeat (_, _, s)
    | Index (_, _, s)
    | Array_length (_, s)
    | Float_constant (_, _, s) ->
        s
    | Slice_expression { span; _ } -> span
    | View_expression { span; _ } -> span
    | Struct_literal { literal_span; _ } -> literal_span
    | Method_call { method_span; _ } -> method_span
    | Is_expression { is_span; _ } -> is_span
    | Match_expression { match_span; _ } -> match_span
    | Enum_literal { enum_span; _ } -> enum_span
    | Deref (_, s) | Move_expression (_, s) -> s
    | If_expression conditional -> conditional.conditional_span
    | Loop_expression loop -> loop.loop_span
    | Convert (_, _, _, span) -> span
    | Binary node -> node.span
  in
  parse_expression_ref := parse_expression;
  expression_span_ref := expression_span;
  let expression () =
    let parsed = parse_expression 0 in
    let rec validate_regions expression =
      let arithmetic = ref false
      and bitwise = ref false
      and logical_and = ref false
      and logical_or = ref false in
      let mask_operators = ref []
      and mixed_span = ref None
      and logic_span = ref None
      and mask_span = ref None in
      let mark_span (destination : Opal_span.t option ref) (span : Opal_span.t) =
        match !destination with
        | None -> destination := Some span
        | Some current when span.start_pos.offset > current.start_pos.offset ->
            destination := Some span
        | Some _ -> ()
      in
      let rec collect = function
        | Grouped (inner, _) -> validate_regions inner
        | Call (_, arguments, _) -> List.iter validate_regions arguments
        | Method_call { method_receiver; method_args; _ } ->
            collect method_receiver;
            List.iter validate_regions method_args
        | Tuple_expression (elements, _) -> List.iter validate_regions elements
        | Tuple_access (inner, _, _)
        | Field_access (inner, _, _)
        | Array_length (inner, _)
        | Deref (inner, _)
        | Move_expression (inner, _) ->
            collect inner
        | Struct_literal { literal_fields; _ } ->
            List.iter (fun (_, value, _) -> validate_regions value) literal_fields
        | View_expression { operand; _ } -> collect operand
        | Array_expression (elements, _) -> List.iter validate_regions elements
        | Array_repeat (value, count, _) ->
            validate_regions value;
            validate_regions count
        | Index (array, position, _) ->
            collect array;
            validate_regions position
        | Slice_expression { base; lower; upper; _ } ->
            collect base;
            Option.iter validate_regions lower;
            Option.iter validate_regions upper
        | Unary_negate (operand, span) ->
            arithmetic := true;
            collect operand;
            ignore span
        | Unary (Bitwise_not, operand, _) ->
            bitwise := true;
            collect operand
        | Unary (Logical_not, operand, _) -> collect operand
        | Convert (_, operand, _, _) -> collect operand
        | Binary node ->
            (match node.operator with
            | Add | Subtract | Multiply | Divide | Remainder -> arithmetic := true
            | Shift_left | Shift_right -> bitwise := true
            | Bitwise_and | Bitwise_xor | Bitwise_or ->
                bitwise := true;
                mask_operators := node.operator :: !mask_operators;
                mark_span mask_span node.operator_span
            | Logical_and ->
                logical_and := true;
                mark_span logic_span node.operator_span
            | Logical_or ->
                logical_or := true;
                mark_span logic_span node.operator_span
            | Equal | Not_equal | Less_than | Less_equal | Greater_than | Greater_equal -> ());
            if
              node.operator = Bitwise_and || node.operator = Bitwise_xor
              || node.operator = Bitwise_or
            then mark_span mixed_span node.operator_span;
            collect node.left;
            collect node.right
        | _ -> ()
      in
      collect expression;
      (if !arithmetic && !bitwise then
         let span = Option.value ~default:(expression_span expression) !mixed_span in
         report_at ~code:"P0034" span
           "arithmetic and bitwise operators cannot be mixed without explicit parentheses");
      (if !logical_and && !logical_or then
         let span = Option.value ~default:(expression_span expression) !logic_span in
         report_at ~code:"P0035" span "'and' and 'or' cannot be mixed without explicit parentheses");
      let distinct_mask_operators =
        (List.mem Bitwise_and !mask_operators && List.mem Bitwise_xor !mask_operators)
        || (List.mem Bitwise_and !mask_operators && List.mem Bitwise_or !mask_operators)
        || (List.mem Bitwise_xor !mask_operators && List.mem Bitwise_or !mask_operators)
      in
      if distinct_mask_operators then
        let span = Option.value ~default:(expression_span expression) !mask_span in
        report_at ~code:"P0036" span "different bitwise operators require explicit parentheses"
    in
    validate_regions parsed;
    parsed
  in
  let rec parse_pattern () =
    match current () with
    | { kind = Symbol "("; span } ->
        ignore (take ());
        if kind () = Symbol ")" then
          fail_at ~code:"P0070" span
            "'()' is not a pattern; the unit type is 'void' and tuples need at least two elements";
        let rec elements acc =
          let element = parse_pattern () in
          match kind () with
          | Symbol "," ->
              ignore (take ());
              if kind () = Symbol ")" then
                fail ~code:"P0072" "a tuple pattern cannot end with a trailing comma"
              else elements (element :: acc)
          | Symbol ")" -> List.rev (element :: acc)
          | _ -> fail ~code:"P0074" "expected ',' or ')' in a tuple pattern"
        in
        let patterns = elements [] in
        let close = expect_symbol ")" in
        if List.length patterns < 2 then
          fail_at ~code:"P0071" span "a tuple pattern needs at least two elements";
        Pattern_tuple (patterns, cover span close.span)
    | { kind = Word "_"; span } ->
        ignore (take ());
        Pattern_discard span
    | { kind = Symbol "{"; span } ->
        ignore (take ());
        let rec fields acc rest =
          match kind () with
          | Symbol "}" -> (List.rev acc, rest)
          | Eof -> fail ~code:"P0005" "expected '}' before end of file"
          | Word "_" ->
              ignore (take ());
              next acc true
          | _ ->
              let token = current () in
              let field = identifier () in
              let sub =
                if accept_symbol ":" <> None then parse_pattern ()
                else Pattern_name (field, token.span)
              in
              next ((field, sub, token.span) :: acc) rest
        and next acc rest =
          match kind () with
          | Symbol "," ->
              ignore (take ());
              fields acc rest
          | Symbol "}" -> (List.rev acc, rest)
          | _ -> fail ~code:"P0074" "expected ',' or '}' in a struct pattern"
        in
        let listed, rest = fields [] false in
        let close = expect_symbol "}" in
        if listed = [] && not rest then
          fail_at ~code:"P0071" span "a struct pattern needs at least one field";
        Pattern_struct (listed, rest, cover span close.span)
    | token ->
        let name = identifier () in
        Pattern_name (name, token.span)
  in
  let parse_pattern_binding binding_kind =
    let keyword = take () in
    if binding_kind = Constant then
      fail_at ~code:"P0075" keyword.span "const cannot destructure a tuple; bind it to one name";
    let pattern = parse_pattern () in
    let annotation = if accept_symbol ":" <> None then Some (value_type ()) else None in
    if accept_symbol "=" = None then
      fail ~code:"P0076" "a destructuring definition requires an initializer";
    let initializer_ = expression () in
    Define_pattern
      {
        pattern_kind = binding_kind;
        pattern;
        pattern_type = annotation;
        pattern_initializer = initializer_;
        pattern_span = cover keyword.span (expression_span initializer_);
      }
  in
  let parse_binding binding_kind =
    let keyword = take () in
    let name_token = current () in
    let name = identifier () in
    let annotation = if accept_symbol ":" <> None then Some (value_type ()) else None in
    let init_expr = if accept_symbol "=" <> None then Some (expression ()) else None in
    if binding_kind = Constant && init_expr = None then
      fail_at ~code:"P0040" keyword.span "const requires an initializer in its definition";
    if binding_kind <> Constant && init_expr = None && annotation = None then
      fail_at ~code:"P0041" name_token.span
        "val/var without an initializer requires an explicit type";
    let last =
      match init_expr with Some value -> expression_span value | None -> a.(!index - 1).span
    in
    {
      binding_kind;
      binding_name = name;
      binding_name_span = name_token.span;
      binding_type = annotation;
      binding_initializer = init_expr;
      binding_span = cover keyword.span last;
    }
  in
  let starts_statement () =
    match kind () with
    | Word
        ( "fn" | "return" | "const" | "val" | "var" | "if" | "match" | "loop" | "while" | "for"
        | "break" | "continue" )
    | Symbol "{"
    | Symbol "@" ->
        true
    | Word name when not (List.mem name reserved) ->
        !index + 1 < Array.length a && a.(!index + 1).kind = Symbol "("
    | _ -> false
  in
  let recover_statement previous_index =
    if !index = previous_index && kind () <> Eof && kind () <> Symbol "}" then ignore (take ());
    while kind () <> Eof && kind () <> Symbol "}" && not (starts_statement ()) do
      ignore (take ())
    done
  in
  let assignment_operator = function
    | "=" -> Some Set
    | "+=" -> Some Add_assign
    | "-=" -> Some Subtract_assign
    | "*=" -> Some Multiply_assign
    | "/=" -> Some Divide_assign
    | "%=" -> Some Remainder_assign
    | "&=" -> Some Bitwise_and_assign
    | "|=" -> Some Bitwise_or_assign
    | "^=" -> Some Bitwise_xor_assign
    | "<<=" -> Some Shift_left_assign
    | ">>=" -> Some Shift_right_assign
    | _ -> None
  in
  let loop_prelude : statement list ref = ref [] in
  (* A [for] over a computed array first binds the array to a hidden value. *)
  let wrap_prelude (loop : Opal_ast.loop) =
    match !loop_prelude with
    | [] -> Loop_statement loop
    | prelude ->
        loop_prelude := [];
        Block (prelude @ [ Loop_statement loop ], loop.loop_span)
  in
  let rec statement () =
    match kind () with
    | Symbol "{" ->
        let open_brace = take () in
        let rec body acc =
          match kind () with
          | Symbol "}" ->
              let close = take () in
              Block (List.rev acc, cover open_brace.span close.span)
          | Eof -> fail ~code:"P0005" "expected '}' before end of file"
          | Doc_comment _ ->
              ignore (take ());
              body acc
          | _ -> (
              let previous_index = !index in
              try body (statement () :: acc)
              with Parse_error diagnostic ->
                diagnostics := diagnostic :: !diagnostics;
                recover_statement previous_index;
                body acc)
        in
        body []
    | Word "return" ->
        let start = take () in
        let result =
          if kind () = Symbol "}" then Return (None, start.span)
          else
            let value = expression () in
            Return (Some value, cover start.span (expression_span value))
        in
        (match kind () with
        | Symbol ";" ->
            let token = take () in
            report_at ~code:"P0024" token.span
              "Opal statements do not end with ';'; remove the semicolon"
        | _ -> ());
        result
    | Word "defer" ->
        let start = take () in
        let deferred = statement () in
        let body = match deferred with Block (body, _) -> body | other -> [ other ] in
        Defer (body, cover start.span a.(!index - 1).span)
    | Word "fn" -> Nested_function (!function_decl_ref !current_function_scope [])
    | Word (("const" | "val" | "var") as keyword) ->
        let binding_kind =
          match keyword with "const" -> Constant | "val" -> Immutable | _ -> Mutable
        in
        if
          match a.(min (!index + 1) (Array.length a - 1)).kind with
          | Symbol ("(" | "{") -> true
          | _ -> false
        then parse_pattern_binding binding_kind
        else Define (parse_binding binding_kind)
    | Word "match" ->
        let m = !parse_match_ref true in
        Expression (m, expression_span m)
    | Word "if" -> If_statement (!parse_conditional_ref ())
    | Word ("loop" | "while" | "for") ->
        let loop = !parse_loop_ref None in
        wrap_prelude loop
    | Symbol "@" ->
        let at = take () in
        let label_token = current () in
        let name = identifier () in
        let double_underscore =
          let rec has i =
            i + 1 < String.length name && ((name.[i] = '_' && name.[i + 1] = '_') || has (i + 1))
          in
          has 0
        in
        let valid =
          String.length name > 0
          && name.[0] >= 'a'
          && name.[0] <= 'z'
          && name.[String.length name - 1] <> '_'
          && (not double_underscore)
          && String.for_all
               (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '_')
               name
        in
        if not valid then
          fail_at ~code:"P0060" label_token.span
            "loop labels must use lowercase ASCII snake_case and cannot start/end with '_' or \
             contain '__'";
        let loop = !parse_loop_ref (Some (name, cover at.span label_token.span)) in
        wrap_prelude loop
    | Word "break" ->
        let start = take () in
        let label =
          if accept_symbol "@" <> None then
            let token = current () in
            Some (identifier (), token.span)
          else None
        in
        let value =
          if kind () = Word "give" then (
            ignore (take ());
            Some (expression ()))
          else None
        in
        let finish =
          match value with
          | Some value -> expression_span value
          | None -> ( match label with Some (_, span) -> span | None -> start.span)
        in
        Break { break_label = label; break_value = value; break_span = cover start.span finish }
    | Word "continue" ->
        let start = take () in
        let label =
          if accept_symbol "@" <> None then
            let token = current () in
            Some (identifier (), token.span)
          else None
        in
        if kind () = Word "give" then
          fail_at ~code:"P0061" (current ()).span "continue cannot carry a value";
        Continue
          {
            continue_label = label;
            continue_span =
              cover start.span (match label with Some (_, span) -> span | None -> start.span);
          }
    | Word _ | Symbol "(" -> (
        let value = expression () in
        let assignment_follows () =
          match kind () with Symbol op -> assignment_operator op <> None | _ -> false
        in
        let take_operator () =
          let op_token = take () in
          Option.value ~default:Set
            (assignment_operator (match op_token.kind with Symbol op -> op | _ -> assert false))
        in
        let rec rooted_place = function
          | Name (name, _) -> name <> "_"
          | Tuple_access (inner, _, _)
          | Field_access (inner, _, _)
          | Index (inner, _, _)
          | Deref (inner, _) ->
              rooted_place inner
          | _ -> false
        in
        let rec target_of = function
          | Name ("_", span) -> Target_discard span
          | (Name _ | Tuple_access _ | Field_access _ | Index _ | Deref _) as place
            when rooted_place place ->
              Target_place place
          | Tuple_expression (elements, span) -> Target_tuple (List.map target_of elements, span)
          | other ->
              fail_at ~code:"P0077" (expression_span other)
                "this expression cannot be assigned to; use a variable, a tuple element or '_'"
        in
        match value with
        | Name (name, name_span) when assignment_follows () ->
            let operator = take_operator () in
            let rhs = expression () in
            if kind () = Symbol "=" then
              fail_at ~code:"P0042" (current ()).span
                "assignment is a statement and cannot be chained";
            Assign
              {
                assignment_name = name;
                assignment_name_span = name_span;
                assignment_operator = operator;
                assignment_value = rhs;
                assignment_span = cover name_span (expression_span rhs);
              }
        | (Tuple_access _ | Field_access _ | Index _ | Deref _)
          when assignment_follows () && rooted_place value ->
            let operator = take_operator () in
            let rhs = expression () in
            if kind () = Symbol "=" then
              fail_at ~code:"P0042" (current ()).span
                "assignment is a statement and cannot be chained";
            Assign_place
              {
                place = value;
                place_operator = operator;
                place_value = rhs;
                place_span = cover (expression_span value) (expression_span rhs);
              }
        | Tuple_expression (_, span) when kind () = Symbol "=" ->
            ignore (take ());
            let targets = target_of value in
            let rhs = expression () in
            if kind () = Symbol "=" then
              fail_at ~code:"P0042" (current ()).span
                "assignment is a statement and cannot be chained";
            Assign_tuple
              {
                tuple_targets = targets;
                tuple_value = rhs;
                tuple_span = cover span (expression_span rhs);
              }
        | Tuple_expression (_, span) when assignment_follows () ->
            fail_at ~code:"P0078" span
              "a tuple of targets only supports plain '=' assignment; compound operators apply to \
               one element at a time"
        | Call _ | Method_call _ ->
            (match kind () with
            | Symbol ";" ->
                let token = take () in
                report_at ~code:"P0024" token.span
                  "Opal statements do not end with ';'; remove the semicolon"
            | _ -> ());
            Expression (value, expression_span value)
        | _ ->
            fail_at ~code:"P0022" (expression_span value)
              "only function calls may be used as standalone statements")
    | Symbol ";" ->
        fail_at ~code:"P0024" (current ()).span
          "Opal statements do not end with ';'; remove the semicolon"
    | _ ->
        fail ~code:"P0007"
          (Printf.sprintf "expected a declaration, assignment, return, or nested block, found %s"
             (Opal_token.describe (kind ())))
  in
  let condition_expression () =
    let saved = !no_struct_literal in
    no_struct_literal := true;
    let value =
      try expression ()
      with e ->
        no_struct_literal := saved;
        raise e
    in
    no_struct_literal := saved;
    value
  in
  let parse_conditional () =
    let first = take () in
    let parse_branch start branch_condition =
      ignore (expect_symbol "{");
      let rec body acc =
        match kind () with
        | Symbol "}" ->
            let close = take () in
            (List.rev acc, None, close.span)
        | Word "give" ->
            let give = take () in
            let value = expression () in
            if kind () <> Symbol "}" then
              fail_at ~code:"P0051" (current ()).span
                "'give' must be the final item in its conditional branch";
            let close = take () in
            (List.rev acc, Some value, cover give.span close.span)
        | Eof -> fail ~code:"P0005" "expected '}' before end of file"
        | Doc_comment _ ->
            ignore (take ());
            body acc
        | _ -> body (statement () :: acc)
      in
      let statements, result, close_span = body [] in
      ( {
          branch_condition;
          branch_body = statements;
          branch_result = result;
          branch_span = cover start close_span;
        },
        close_span )
    in
    if first.kind <> Word "if" then fail_at ~code:"P0050" first.span "expected 'if'";
    let first_condition = condition_expression () in
    let first_branch, first_close = parse_branch first.span (Some first_condition) in
    let rec remaining branches last_span =
      match kind () with
      | Word "else" -> (
          let else_token = take () in
          match kind () with
          | Word "if" ->
              let if_token = take () in
              let condition = condition_expression () in
              let branch, close_span = parse_branch if_token.span (Some condition) in
              remaining (branch :: branches) close_span
          | Symbol "{" ->
              let branch, close_span = parse_branch else_token.span None in
              (List.rev (branch :: branches), close_span)
          | _ -> fail ~code:"P0052" "expected 'if' or a braced 'else' body after 'else'")
      | _ -> (List.rev branches, last_span)
    in
    let branches, last_span = remaining [ first_branch ] first_close in
    {
      conditional_branches = branches;
      conditional_span = cover first.span last_span;
      conditional_total = false;
    }
  in
  parse_conditional_ref := parse_conditional;
  let parse_match is_statement =
    let keyword = take () in
    let mode =
      match kind () with
      | Word "mut" ->
          ignore (take ());
          Match_mutable
      | Word "move" ->
          ignore (take ());
          Match_move
      | _ -> Match_read
    in
    let scrutinee = condition_expression () in
    ignore (expect_symbol "{");
    let parse_arm () =
      let start = current () in
      let pattern =
        match kind () with
        | Word "_" ->
            ignore (take ());
            None
        | _ -> Some (parse_variant_pattern ())
      in
      ignore (expect_symbol "=>");
      let body, result =
        match kind () with
        | Symbol "{" ->
            ignore (take ());
            let rec body acc =
              match kind () with
              | Symbol "}" ->
                  ignore (take ());
                  (List.rev acc, None)
              | Word "give" ->
                  ignore (take ());
                  let value = expression () in
                  if kind () <> Symbol "}" then
                    fail_at ~code:"P0051" (current ()).span
                      "'give' must be the final item in its match arm";
                  ignore (take ());
                  (List.rev acc, Some value)
              | Eof -> fail ~code:"P0005" "expected '}' before end of file"
              | Doc_comment _ ->
                  ignore (take ());
                  body acc
              | _ -> body (statement () :: acc)
            in
            body []
        | _ -> if is_statement then ([ statement () ], None) else ([], Some (expression ()))
      in
      (match kind () with Symbol "," -> ignore (take ()) | _ -> ());
      {
        arm_pattern = pattern;
        arm_body = body;
        arm_result = result;
        arm_span = cover start.span a.(!index - 1).span;
      }
    in
    let rec arms acc =
      match kind () with
      | Symbol "}" -> List.rev acc
      | Eof -> fail ~code:"P0005" "expected '}' before end of file"
      | _ -> arms (parse_arm () :: acc)
    in
    let match_arms = arms [] in
    let close = expect_symbol "}" in
    if match_arms = [] then fail_at ~code:"P0096" keyword.span "a match needs at least one arm";
    Match_expression
      {
        match_scrutinee = scrutinee;
        match_mode = mode;
        match_arms;
        match_span = cover keyword.span close.span;
        match_is_statement = is_statement;
        match_resolved = None;
        match_statements = [];
      }
  in
  parse_match_ref := parse_match;
  let parse_loop label =
    let keyword = take () in
    let element_definition = ref None in
    let own_prelude = ref [] in
    let loop_kind =
      match keyword.kind with
      | Word "loop" -> Infinite_loop
      | Word "while" -> While_loop (condition_expression ())
      | Word "for" -> (
          let item_token = current () in
          let item_name = identifier () in
          (match take () with
          | { kind = Word "in"; _ } -> ()
          | token -> fail_at ~code:"P0062" token.span "expected 'in' after for-loop item");
          let start_value = condition_expression () in
          (match kind () with Symbol (".." | "..=") -> None | _ -> Some start_value) |> function
          | Some array ->
              (* [for item in array]: an index loop that binds [item] from [array[index]]. A
                 computed array is evaluated once into a hidden value first. *)
              let item_span = item_token.span in
              let rec is_place = function
                | Name _ -> true
                | Tuple_access (inner, _, _)
                | Field_access (inner, _, _)
                | Index (inner, _, _)
                | Deref (inner, _) ->
                    is_place inner
                | _ -> false
              in
              let array_reference =
                if is_place array then array
                else begin
                  own_prelude :=
                    [
                      Define
                        {
                          binding_kind = Immutable;
                          binding_name = "_array";
                          binding_name_span = item_span;
                          binding_type = None;
                          binding_initializer = Some array;
                          binding_span = expression_span array;
                        };
                    ];
                  Name ("_array", item_span)
                end
              in
              element_definition :=
                Some
                  (Define
                     {
                       binding_kind = Immutable;
                       binding_name = item_name;
                       binding_name_span = item_span;
                       binding_type = None;
                       binding_initializer =
                         Some (Index (array_reference, Name ("_index", item_span), item_span));
                       binding_span = item_span;
                     });
              For_loop
                {
                  item_name = "_index";
                  item_span;
                  start_value = Integer { negative = false; digits = "0"; span = item_span };
                  inclusive = false;
                  end_value = Array_length (array_reference, item_span);
                  step_value = None;
                }
          | None ->
              let inclusive =
                match kind () with
                | Symbol ".." ->
                    ignore (take ());
                    false
                | _ ->
                    ignore (take ());
                    true
              in
              let end_value = condition_expression () in
              let step_value =
                if kind () = Word "step" then (
                  ignore (take ());
                  Some (condition_expression ()))
                else None
              in
              For_loop
                {
                  item_name;
                  item_span = item_token.span;
                  start_value;
                  inclusive;
                  end_value;
                  step_value;
                })
      | _ -> fail_at ~code:"P0064" keyword.span "expected loop, while, or for after loop label"
    in
    let open_brace = expect_symbol "{" in
    let rec parse_body acc =
      match kind () with
      | Symbol "}" ->
          let close = take () in
          (List.rev acc, close.span)
      | Eof -> fail ~code:"P0005" "expected '}' before end of file"
      | Doc_comment _ ->
          ignore (take ());
          parse_body acc
      | _ -> (
          let previous = !index in
          try parse_body (statement () :: acc)
          with Parse_error diagnostic ->
            diagnostics := diagnostic :: !diagnostics;
            recover_statement previous;
            parse_body acc)
    in
    let loop_body, close_span = parse_body [] in
    let loop_body = Option.to_list !element_definition @ loop_body in
    (* Only after the body: a nested [for] must not consume this loop's prelude. *)
    loop_prelude := !own_prelude;
    let start_span = match label with Some (_, span) -> span | None -> keyword.span in
    let loop_body_span = cover open_brace.span close_span in
    {
      loop_label = label;
      loop_kind;
      loop_body;
      loop_body_span;
      loop_span = cover start_span close_span;
    }
  in
  parse_loop_ref := parse_loop;
  let function_decl ?extern_abi ?owner parent_path docs =
    let fn_token = take () in
    let permission = if accept_symbol "!" <> None then General_effects else Pure in
    if extern_abi <> None && permission = Pure then
      fail_at ~code:"P0080" fn_token.span
        "an extern function must be declared 'fn!': it has effects the compiler cannot see";
    let name_span = (current ()).span in
    let name = identifier () in
    (* A method is the function [Type.name]; its [self] has the type of its owner. *)
    let name = match owner with Some o -> o ^ "." ^ name | None -> name in
    ignore (expect_symbol "(");
    let rec parameters acc =
      match kind () with
      | Symbol ")" -> List.rev acc
      | Eof -> fail ~code:"P0008" "expected ')' after function parameters"
      | _ -> (
          let mutable_parameter, move_parameter =
            match kind () with
            | Word "mut" ->
                ignore (take ());
                (true, false)
            | Word "move" ->
                ignore (take ());
                (false, true)
            | _ -> (false, false)
          in
          let name_token = current () in
          let pname = identifier () in
          let typ = if accept_symbol ":" <> None then Some (value_type ()) else None in
          let typ =
            match (typ, owner) with None, Some o when pname = "self" -> Some (Named o) | _ -> typ
          in
          (match typ with
          | None ->
              fail_at ~code:"P0015" name_token.span
                (Printf.sprintf "parameter '%s' requires an explicit type" pname)
          | Some _ -> ());
          let param =
            {
              name = pname;
              typ;
              mutable_parameter;
              move_parameter;
              span =
                (match typ with
                | None -> name_token.span
                | Some _ -> cover name_token.span a.(!index - 1).span);
            }
          in
          match kind () with
          | Symbol "," ->
              ignore (take ());
              parameters (param :: acc)
          | Symbol ")" -> List.rev (param :: acc)
          | _ -> fail ~code:"P0009" "expected ',' or ')' after parameter")
    in
    let parameters = parameters [] in
    ignore (expect_symbol ")");
    let return_type = if accept_symbol ":" <> None then Some (value_type ()) else None in
    let return_region =
      match kind () with
      | Word "in" ->
          ignore (take ());
          let token = current () in
          let name = identifier () in
          Some (name, token.span)
      | _ -> None
    in
    if extern_abi <> None then
      {
        name;
        symbol_name = name;
        parent_path;
        name_span;
        permission;
        parameters;
        return_type;
        return_region;
        extern_abi;
        body = [];
        documentation = docs;
        span = cover fn_token.span a.(!index - 1).span;
      }
    else
      let previous_scope = !current_function_scope in
      current_function_scope := parent_path @ [ name ];
      let parsed_body =
        Fun.protect
          ~finally:(fun () -> current_function_scope := previous_scope)
          (fun () -> statement ())
      in
      let body, body_span =
        match parsed_body with Block (items, span) -> (items, span) | _ -> assert false
      in
      let symbol_name = String.concat "$" (parent_path @ [ name ]) in
      {
        name;
        symbol_name;
        parent_path;
        name_span;
        permission;
        parameters;
        return_type;
        return_region;
        extern_abi = None;
        body;
        documentation = docs;
        span = cover fn_token.span body_span;
      }
  in
  function_decl_ref := function_decl;
  let synchronize () =
    while
      kind () <> Eof
      && kind () <> Word "fn"
      && kind () <> Word "const"
      && kind () <> Word "type"
      && kind () <> Word "struct"
      && kind () <> Word "enum"
    do
      ignore (take ())
    done
  in
  let types = ref [] in
  let methods = ref [] in
  let pending_repr_c = ref false in
  let type_declaration () =
    let repr_c = !pending_repr_c in
    pending_repr_c := false;
    let keyword = take () in
    let name_token = current () in
    let name = identifier () in
    if keyword.kind = Word "type" then begin
      ignore (expect_symbol "=");
      let target = value_type () in
      types :=
        Opal_nominal.Alias { name; target; span = cover keyword.span name_token.span } :: !types
    end
    else if keyword.kind = Word "enum" then begin
      let underlying = if accept_symbol ":" <> None then Some (value_type ()) else None in
      ignore (expect_symbol "{");
      let rec variants acc =
        match kind () with
        | Symbol "}" -> List.rev acc
        | Eof -> fail ~code:"P0005" "expected '}' before end of file"
        | Word "fn" -> enum_method false acc
        | Word "priv" when a.(min (!index + 1) (Array.length a - 1)).kind = Word "fn" ->
            ignore (take ());
            enum_method true acc
        | _ ->
            let variant_token = current () in
            let variant_name = identifier () in
            let fields_of_types types =
              List.mapi
                (fun i t ->
                  {
                    Opal_nominal.field_name = string_of_int i;
                    field_type = t;
                    field_default = None;
                    field_private = false;
                    field_span = variant_token.span;
                  })
                types
            in
            let variant_fields, variant_positional =
              match kind () with
              | Symbol "(" ->
                  ignore (take ());
                  let rec types acc =
                    let t = value_type () in
                    match kind () with
                    | Symbol "," ->
                        ignore (take ());
                        if kind () = Symbol ")" then List.rev (t :: acc) else types (t :: acc)
                    | Symbol ")" -> List.rev (t :: acc)
                    | _ -> fail ~code:"P0093" "expected ',' or ')' in the data of a variant"
                  in
                  let list = types [] in
                  ignore (expect_symbol ")");
                  (fields_of_types list, true)
              | Symbol "{" ->
                  ignore (take ());
                  let rec named acc =
                    match kind () with
                    | Symbol "}" -> List.rev acc
                    | Eof -> fail ~code:"P0005" "expected '}' before end of file"
                    | _ -> (
                        let field_token = current () in
                        let field_name = identifier () in
                        ignore (expect_symbol ":");
                        let field_type = value_type () in
                        let field =
                          {
                            Opal_nominal.field_name;
                            field_type;
                            field_default = None;
                            field_private = false;
                            field_span = field_token.span;
                          }
                        in
                        match kind () with
                        | Symbol "," ->
                            ignore (take ());
                            named (field :: acc)
                        | Symbol "}" -> List.rev (field :: acc)
                        | _ -> fail ~code:"P0093" "expected ',' or '}' in the data of a variant")
                  in
                  let list = named [] in
                  ignore (expect_symbol "}");
                  (list, false)
              | _ -> ([], false)
            in
            let variant_discriminant =
              if accept_symbol "=" <> None then begin
                let negative = accept_symbol "-" <> None in
                match take () with
                | { kind = Number spelling; span } -> (
                    match int_of_string_opt spelling with
                    | Some n -> Some (if negative then -n else n)
                    | None -> fail_at ~code:"P0094" span "a discriminant must be a plain integer")
                | { span; _ } -> fail_at ~code:"P0094" span "a discriminant must be a plain integer"
              end
              else None
            in
            let variant =
              {
                Opal_nominal.variant_name;
                variant_fields;
                variant_positional;
                variant_discriminant;
                variant_span = variant_token.span;
              }
            in
            (match kind () with
            | Symbol "," -> ignore (take ())
            | Symbol "}" | Word ("fn" | "priv") -> ()
            | _ -> fail ~code:"P0095" "expected ',' or '}' after an enum variant");
            variants (variant :: acc)
      and enum_method private_method acc =
        let f = function_decl ~owner:name [] [] in
        methods := f :: !methods;
        if private_method then types := Opal_nominal.Private_method f.name :: !types;
        variants acc
      in
      let variants = variants [] in
      let close = expect_symbol "}" in
      types :=
        Opal_nominal.Enum { name; underlying; variants; span = cover keyword.span close.span }
        :: !types
    end
    else begin
      ignore (expect_symbol "{");
      let rec method_item private_method acc =
        let f = function_decl ~owner:name [] [] in
        methods := f :: !methods;
        if private_method then types := Opal_nominal.Private_method f.name :: !types;
        fields acc
      and fields acc =
        match kind () with
        | Symbol "}" -> List.rev acc
        | Eof -> fail ~code:"P0005" "expected '}' before end of file"
        | Word "fn" -> method_item false acc
        | Word "priv" when a.(min (!index + 1) (Array.length a - 1)).kind = Word "fn" ->
            ignore (take ());
            method_item true acc
        | _ ->
            let field_private = accept_word "priv" in
            let field_token = current () in
            let field_name = identifier () in
            ignore (expect_symbol ":");
            let field_type = value_type () in
            let field_default =
              if accept_symbol "=" <> None then Some (parse_expression 0) else None
            in
            let field =
              {
                Opal_nominal.field_name;
                field_type;
                field_default;
                field_private;
                field_span = field_token.span;
              }
            in
            (match kind () with
            | Symbol "," -> ignore (take ())
            | Symbol "}" -> ()
            | _ -> fail ~code:"P0092" "expected ',' or '}' after a struct field");
            fields (field :: acc)
      in
      let fields = fields [] in
      let close = expect_symbol "}" in
      types :=
        Opal_nominal.Struct { name; fields; repr_c; span = cover keyword.span close.span } :: !types
    end
  in
  let rec declarations docs acc constants =
    match kind () with
    | Eof ->
        {
          program = List.rev acc @ List.rev !methods;
          types = List.rev !types;
          constants = List.rev constants;
          diagnostics = List.rev !diagnostics;
        }
    | Doc_comment text ->
        ignore (take ());
        declarations (text :: docs) acc constants
    | Word "fn" -> (
        try
          let f = function_decl [] (List.rev docs) in
          declarations [] (f :: acc) constants
        with Parse_error d ->
          diagnostics := d :: !diagnostics;
          synchronize ();
          declarations [] acc constants)
    | Word "extern" -> (
        try
          let extern_token = take () in
          let abi =
            match take () with
            | { kind = Quoted "C"; _ } -> "C"
            | { span; _ } ->
                fail_at ~code:"P0081" span "an extern function names its ABI: extern \"C\" fn!"
          in
          if kind () <> Word "fn" then
            fail_at ~code:"P0082" extern_token.span "'extern \"C\"' must be followed by 'fn!'";
          let f = function_decl ~extern_abi:abi [] (List.rev docs) in
          declarations [] (f :: acc) constants
        with Parse_error d ->
          diagnostics := d :: !diagnostics;
          synchronize ();
          declarations [] acc constants)
    | Symbol "@" -> (
        try
          let at = take () in
          let name_token = current () in
          let name = identifier () in
          if name <> "repr_c" then
            fail_at ~code:"P0095" name_token.span
              (Printf.sprintf "unknown attribute '@%s': the only attribute is @repr_c" name);
          (match kind () with
          | Word ("struct" | "enum") -> ()
          | _ -> fail_at ~code:"P0096" at.span "'@repr_c' goes right before a struct or an enum");
          pending_repr_c := true;
          declarations docs acc constants
        with Parse_error d ->
          diagnostics := d :: !diagnostics;
          synchronize ();
          declarations [] acc constants)
    | Word ("type" | "struct" | "enum") -> (
        try
          type_declaration ();
          declarations [] acc constants
        with Parse_error d ->
          diagnostics := d :: !diagnostics;
          synchronize ();
          declarations [] acc constants)
    | Word "const" -> (
        try
          let constant = parse_binding Constant in
          declarations [] acc (constant :: constants)
        with Parse_error d ->
          diagnostics := d :: !diagnostics;
          synchronize ();
          declarations [] acc constants)
    | _ ->
        let d =
          Opal_diagnostic.error ~code:"P0010" ~span:(current ()).span
            (Printf.sprintf "expected a function declaration, found %s"
               (Opal_token.describe (kind ())))
        in
        diagnostics := d :: !diagnostics;
        synchronize ();
        declarations [] acc constants
  in
  declarations [] [] []
