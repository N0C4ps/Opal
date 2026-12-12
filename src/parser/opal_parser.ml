open Opal_token
open Opal_ast

type result = { program : Opal_ast.program; diagnostics : Opal_diagnostic.t list }
exception Parse_error of Opal_diagnostic.t

let parse (tokens : Opal_token.t list) =
  let tokens=match tokens with []->[]|xs->xs in
  let eof_span=match List.rev tokens with t::_->t.span|[]->{Opal_span.file="<input>";start_pos={offset=0;line=1;column=1};end_pos={offset=0;line=1;column=1}} in
  let eof={kind=Eof;span=eof_span} in
  let a=Array.of_list (if tokens=[] then [eof] else tokens) in
  let index=ref 0 in
  let current ()=a.(min !index (Array.length a-1)) in
  let kind ()=(current()).kind in
  let take ()=let t=current() in if !index<Array.length a-1 then incr index;t in
  let cover first last={first with Opal_span.end_pos=last.Opal_span.end_pos} in
  let diagnostics=ref [] in
  let report_at ?(code="P0001") span message=
    diagnostics:=Opal_diagnostic.error ~code ~span message::!diagnostics in
  let fail_at ?(code="P0001") span message=raise(Parse_error(Opal_diagnostic.error ~code ~span message)) in
  let fail ?(code="P0001") message=fail_at ~code (current()).span message in
  let accept_symbol s=if kind()=Symbol s then Some(take()) else None in
  let expect_symbol s=match accept_symbol s with Some t->t|None->fail ~code:"P0002" (Printf.sprintf "expected '%s', found %s" s (Opal_token.describe(kind()))) in
  let reserved=["fn";"return";"i8";"i16";"i32";"i64";"i128";"u8";"u16";"u32";"u64";"u128";"isize";"usize";"f32";"f64";"bool";"char";"void";"true";"false"] in
  let identifier ()=match take() with
    | {kind=Word name;_} when not(List.mem name reserved)->name
    | token->fail_at ~code:"P0003" token.span (Printf.sprintf "expected an identifier, found %s" (Opal_token.describe token.kind)) in
  let primitive_type ()=match take() with
    | {kind=Word ("i8"|"i16"|"i32"|"i64"|"i128" as name);_}->Signed(int_of_string(String.sub name 1 (String.length name-1)))
    | {kind=Word ("u8"|"u16"|"u32"|"u64"|"u128" as name);_}->Unsigned(int_of_string(String.sub name 1 (String.length name-1)))
    | {kind=Word "isize";_}->Isize | {kind=Word "usize";_}->Usize
    | {kind=Word "f32";_}->F32 | {kind=Word "f64";_}->F64 | {kind=Word "bool";_}->Bool
    | {kind=Word "char";_}->Char | {kind=Word "void";_}->Void
    | token->fail_at ~code:"P0004" token.span (Printf.sprintf "expected a primitive type, found %s" (Opal_token.describe token.kind)) in
  let is_float spelling =
    if String.starts_with ~prefix:"0x" spelling then
      String.contains spelling 'p' || String.contains spelling 'P'
    else String.contains spelling '.' || String.contains spelling 'e' || String.contains spelling 'E'
  in
  let is_digit base c=match c with
    |'0'..'9'->Char.code c-48<base
    |'a'..'f'->base=16
    |'A'..'F'->base=16
    |_->false in
  let valid_digit_group base text =
    String.length text>0 &&
    let valid=ref true in
    String.iteri(fun i c->
      if c='_' then
        (if i=0 || i=String.length text-1 || text.[i-1]='_' || text.[i+1]='_' || not(is_digit base text.[i-1]) || not(is_digit base text.[i+1]) then valid:=false)
      else if not(is_digit base c) then valid:=false)text;
    !valid
  in
  let decimal_integer_value raw =
    let base,body=if String.starts_with ~prefix:"0x" raw then 16,String.sub raw 2 (String.length raw-2)
      else if String.starts_with ~prefix:"0b" raw then 2,String.sub raw 2 (String.length raw-2)
      else if String.starts_with ~prefix:"0o" raw then 8,String.sub raw 2 (String.length raw-2)
      else 10,raw in
    if body="" || not(valid_digit_group base body) then Error "invalid integer literal or digit separator"
    else
      let digits=String.to_seq body |> Seq.filter(fun c->c<>'_') |> String.of_seq in
      if base=10 && String.length digits>1 && digits.[0]='0' then Error "decimal integer literals cannot have leading zeroes; use the 0o prefix for octal"
      else
        let out=ref "0" in
        String.iter(fun c->let d=if c>='0'&&c<='9' then Char.code c-48 else if c>='a'&&c<='f' then Char.code c-87 else Char.code c-55 in
          let carry=ref d and buf=Bytes.make(String.length !out+8)'0' and pos=ref(String.length !out+7) in
          for i=String.length !out-1 downto 0 do let v=(Char.code(!out).[i]-48)*base+ !carry in Bytes.set buf !pos(Char.chr(48+v mod 10));carry:=v/10;decr pos done;
          while !carry>0 do Bytes.set buf !pos(Char.chr(48+ !carry mod 10));carry:= !carry/10;decr pos done;
          out:=Bytes.sub_string buf (!pos+1)(Bytes.length buf- !pos-1))digits;
        Ok !out
  in
  let valid_float raw =
    let split_once chars text =
      let found=ref None and valid=ref true in
      String.iteri(fun i c->if List.mem c chars then match !found with None->found:=Some i|Some _->valid:=false)text;
      if not !valid then None else Option.map(fun i->String.sub text 0 i,String.sub text (i+1)(String.length text-i-1))!found
    in
    let exponent_valid base exp =
      let exp=if String.length exp>0 && (exp.[0]='+'||exp.[0]='-') then String.sub exp 1 (String.length exp-1) else exp in
      valid_digit_group base exp
    in
    if String.starts_with ~prefix:"0x" raw then
      let body=String.sub raw 2 (String.length raw-2) in
      (match split_once ['p';'P'] body with
       |Some(mantissa,exponent)->
          let mantissa_ok=match split_once ['.'] mantissa with
            |None->valid_digit_group 16 mantissa
            |Some(left,right)->valid_digit_group 16 left && valid_digit_group 16 right in
          mantissa_ok && exponent_valid 10 exponent
       |None->false)
    else
      let mantissa,exponent=match split_once ['e';'E'] raw with None->raw,None|Some(m,e)->m,Some e in
      let mantissa_ok=match split_once ['.'] mantissa with
        |None->exponent<>None && valid_digit_group 10 mantissa
        |Some(left,right)->valid_digit_group 10 left && valid_digit_group 10 right in
      mantissa_ok && (match exponent with None->true|Some e->exponent_valid 10 e)
  in
  let decode_character raw span =
    let scalar_valid cp=cp>=0 && cp<=0x10ffff && not(cp>=0xd800 && cp<=0xdfff) in
    let hex c=match c with '0'..'9'->Char.code c-48|'a'..'f'->Char.code c-87|'A'..'F'->Char.code c-55|_-> -1 in
    let utf8_one s =
      let n=String.length s in
      if n=0 then None else
      let b i=Char.code s.[i] in
      let first=b 0 in
      let len,cp,min=if first<0x80 then 1,first,0 else if first land 0xe0=0xc0 then 2,first land 0x1f,0x80
        else if first land 0xf0=0xe0 then 3,first land 0x0f,0x800 else if first land 0xf8=0xf0 then 4,first land 0x07,0x10000 else 0,0,0 in
      if len=0 || n<>len then None else
      let value=ref cp and valid=ref true in
      for i=1 to len-1 do let next=b i in if next land 0xc0<>0x80 then valid:=false else value:=(!value lsl 6) lor (next land 0x3f) done;
      if not !valid || !value<min || not(scalar_valid !value) then None else Some !value
    in
    let decoded=if String.length raw>0 && raw.[0]='\\' then begin
      if String.length raw<2 then None else match raw.[1] with
      | 'n' when String.length raw=2->Some 10 | 'r' when String.length raw=2->Some 13
      | 't' when String.length raw=2->Some 9 | '0' when String.length raw=2->Some 0
      | '\\' when String.length raw=2->Some 92 | '\'' when String.length raw=2->Some 39
      | '"' when String.length raw=2->Some 34
      | 'x'->None
      | 'u' when String.length raw>=5 && raw.[2]='{' && raw.[String.length raw-1]='}' ->
          let value=ref 0 and valid=ref true in
          for i=3 to String.length raw-2 do let d=hex raw.[i] in if d<0 then valid:=false else value:=(!value lsl 4) lor d done;
          if !valid && String.length raw>=5 && String.length raw<=10 && scalar_valid !value then Some !value else None
      | _->None
    end else utf8_one raw in
    match decoded with Some cp->cp|None->fail_at ~code:"P0020" span "character literal must contain exactly one valid Unicode scalar value"
  in
  let rec expression ()=match take() with
    | {kind=Symbol "-";span=minus_span}->let operand=expression() in
        let end_span=match operand with Integer x->x.span|Float x->x.span|Boolean(_,s)|Character(_,s)|Unary_negate(_,s)|Name(_,s)|Call(_,_,s)|Float_constant(_,_,s)->s in
        Unary_negate(operand,cover minus_span end_span)
    | {kind=Number spelling;span}->
        if is_float spelling then
          if not(valid_float spelling) then fail_at ~code:"P0023" span ("malformed floating-point literal "^spelling)
          else Float{spelling;hexadecimal=String.starts_with ~prefix:"0x" spelling;span}
        else (match decimal_integer_value spelling with
          |Ok digits->Integer{negative=false;digits;span}
          |Error message->fail_at ~code:"P0023" span message)
    | {kind=Character_literal raw;span}->Character(decode_character raw span,span)
    | {kind=Word "true";span}->Boolean(true,span)
    | {kind=Word "false";span}->Boolean(false,span)
    | {kind=Word ("f32"|"f64" as name);span} when accept_symbol "."<>None ->
        let typ=if name="f32" then F32 else F64 in
        (match take() with
         |{kind=Word ("NAN"|"INFINITY" as member);_}->Float_constant(typ,member,span)
         |token->fail_at ~code:"P0021" token.span "expected NAN or INFINITY after floating-point type")
    | {kind=Word name;span} when not(List.mem name reserved)->
        if accept_symbol "("<>None then
          let rec arguments acc=match kind() with
            | Symbol ")"->List.rev acc
            | Eof->fail ~code:"P0012" "expected ')' after call arguments"
            | _->let arg=expression() in (match kind() with Symbol ","->ignore(take());arguments(arg::acc)|Symbol ")"->List.rev(arg::acc)|_->fail ~code:"P0013" "expected ',' or ')' after call argument")
          in
          let args=arguments [] in let close=expect_symbol ")" in Call(name,args,cover span close.span)
        else Name(name,span)
    | token->fail_at ~code:"P0014" token.span (Printf.sprintf "expected a value, parameter name, or function call; found %s" (Opal_token.describe token.kind))
  in
  let expression_span = function
    | Integer x->x.span|Float x->x.span|Boolean(_,s)|Character(_,s)|Unary_negate(_,s)|Name(_,s)|Call(_,_,s)|Float_constant(_,_,s)->s
  in
  let starts_statement () =
    match kind() with
    | Word "return" | Symbol "{" -> true
    | Word name when not(List.mem name reserved) ->
        !index+1<Array.length a && a.(!index+1).kind=Symbol "("
    | _ -> false
  in
  let recover_statement previous_index =
    if !index=previous_index && kind()<>Eof && kind()<>Symbol "}" then ignore(take());
    while kind()<>Eof && kind()<>Symbol "}" && not(starts_statement()) do ignore(take()) done
  in
  let rec statement ()=match kind() with
    | Symbol "{" -> let open_brace=take() in let rec body acc=match kind() with
        | Symbol "}" -> let close=take() in Block(List.rev acc,cover open_brace.span close.span)
        | Eof -> fail ~code:"P0005" "expected '}' before end of file"
        | Doc_comment _ -> ignore(take());body acc
        | _ ->
            let previous_index= !index in
            (try body(statement()::acc) with Parse_error diagnostic ->
              diagnostics:=diagnostic::!diagnostics;
              recover_statement previous_index;
              body acc)
      in body []
    | Word "return" -> let start=take() in
        let result=if kind()=Symbol "}" then Return(None,start.span)
          else let value=expression() in Return(Some value,cover start.span (expression_span value)) in
        (match kind() with
         |Symbol ";"->let token=take() in report_at ~code:"P0024" token.span "Opal statements do not end with ';'; remove the semicolon"
         |_ ->());
        result
    | Word _ -> let value=expression() in
        (match value with
         |Call _->
             (match kind() with
              |Symbol ";"->let token=take() in report_at ~code:"P0024" token.span "Opal statements do not end with ';'; remove the semicolon"
              |_ ->());
             Expression(value,expression_span value)
         |_->fail_at ~code:"P0022" (expression_span value) "only function calls may be used as standalone statements")
    | Symbol ";" -> fail_at ~code:"P0024" (current()).span "Opal statements do not end with ';'; remove the semicolon"
    | _->fail ~code:"P0007" (Printf.sprintf "expected 'return' or a nested block, found %s" (Opal_token.describe(kind())))
  in
  let function_decl docs =
    let fn_token=take() in
    let permission=if accept_symbol "!"<>None then General_effects else Pure in
    let name_span=(current()).span in
    let name=identifier() in
    ignore(expect_symbol "(");
    let rec parameters acc=match kind() with
      | Symbol ")"->List.rev acc
      | Eof->fail ~code:"P0008" "expected ')' after function parameters"
      | _->let name_token=current() in let pname=identifier() in
        let typ=if accept_symbol ":"<>None then Some(primitive_type()) else None in
        let param={name=pname;typ;span=(match typ with None->name_token.span|Some _->cover name_token.span (a.(!index-1).span))} in
        (match kind() with Symbol ","->ignore(take());parameters(param::acc)|Symbol ")"->List.rev(param::acc)|_->fail ~code:"P0009" "expected ',' or ')' after parameter")
    in
    let parameters=parameters [] in
    ignore(expect_symbol ")");
    let return_type=if accept_symbol ":"<>None then Some(primitive_type()) else None in
    let body,body_span=match statement() with Block(items,span)->items,span|_->assert false in
    {name;name_span;permission;parameters;return_type;body;documentation=docs;span=cover fn_token.span body_span}
  in
  let synchronize ()=while kind()<>Eof && kind()<>Word "fn" do ignore(take()) done in
  let rec declarations docs acc = match kind() with
    | Eof->{program=List.rev acc;diagnostics=List.rev !diagnostics}
    | Doc_comment text->ignore(take());declarations (text::docs) acc
    | Word "fn" ->
        (try let f=function_decl (List.rev docs) in declarations [] (f::acc)
         with Parse_error d->diagnostics:=d::!diagnostics;synchronize();declarations [] acc)
    | _ -> let d=Opal_diagnostic.error ~code:"P0010" ~span:(current()).span
        (Printf.sprintf "expected a function declaration, found %s" (Opal_token.describe(kind()))) in
        diagnostics:=d::!diagnostics;synchronize();declarations [] acc
  in
  declarations [] []
