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
  let fail_at ?(code="P0001") span message=raise(Parse_error(Opal_diagnostic.error ~code ~span message)) in
  let fail ?(code="P0001") message=fail_at ~code (current()).span message in
  let accept_symbol s=if kind()=Symbol s then Some(take()) else None in
  let expect_symbol s=match accept_symbol s with Some t->t|None->fail ~code:"P0002" (Printf.sprintf "expected '%s', found %s" s (Opal_token.describe(kind()))) in
  let identifier ()=match take() with
    | {kind=Word name;_} when not(List.mem name ["fn";"return";"i8";"i16";"i32";"i64";"i128";"u8";"u16";"u32";"u64";"u128"])->name
    | token->fail_at ~code:"P0003" token.span (Printf.sprintf "expected an identifier, found %s" (Opal_token.describe token.kind)) in
  let integer_type ()=match take() with
    | {kind=Word ("i8"|"i16"|"i32"|"i64"|"i128" as name);_}->Signed(int_of_string(String.sub name 1 (String.length name-1)))
    | {kind=Word ("u8"|"u16"|"u32"|"u64"|"u128" as name);_}->Unsigned(int_of_string(String.sub name 1 (String.length name-1)))
    | token->fail_at ~code:"P0004" token.span (Printf.sprintf "expected an integer type, found %s" (Opal_token.describe token.kind)) in
  let rec expression ()=match take() with
    | {kind=Symbol "-";span=minus_span}->(match take() with
        | {kind=Number digits;span}->Integer{negative=true;digits;span=cover minus_span span}
        | token->fail_at ~code:"P0011" token.span "expected an integer literal after unary '-'")
    | {kind=Number digits;span}->Integer{negative=false;digits;span}
    | {kind=Word name;span} when not(List.mem name ["fn";"return";"i8";"i16";"i32";"i64";"i128";"u8";"u16";"u32";"u64";"u128"])->
        if accept_symbol "("<>None then
          let rec arguments acc=match kind() with
            | Symbol ")"->List.rev acc
            | Eof->fail ~code:"P0012" "expected ')' after call arguments"
            | _->let arg=expression() in (match kind() with Symbol ","->ignore(take());arguments(arg::acc)|Symbol ")"->List.rev(arg::acc)|_->fail ~code:"P0013" "expected ',' or ')' after call argument")
          in
          let args=arguments [] in let close=expect_symbol ")" in Call(name,args,cover span close.span)
        else Name(name,span)
    | token->fail_at ~code:"P0014" token.span (Printf.sprintf "expected an integer value, parameter name, or function call; found %s" (Opal_token.describe token.kind))
  in
  let rec statement ()=match kind() with
    | Symbol "{" -> let open_brace=take() in let rec body acc=match kind() with
        | Symbol "}" -> let close=take() in Block(List.rev acc,cover open_brace.span close.span)
        | Eof -> fail ~code:"P0005" "expected '}' before end of file"
        | Doc_comment _ -> ignore(take());body acc
        | _ -> body(statement()::acc)
      in body []
    | Word "return" -> let start=take() in
        let value=expression() in
        let end_span=match value with Integer x->x.span|Name(_,span)|Call(_,_,span)->span in
        Return(value,cover start.span end_span)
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
        let typ=if accept_symbol ":"<>None then Some(integer_type()) else None in
        let param={name=pname;typ;span=(match typ with None->name_token.span|Some _->cover name_token.span (a.(!index-1).span))} in
        (match kind() with Symbol ","->ignore(take());parameters(param::acc)|Symbol ")"->List.rev(param::acc)|_->fail ~code:"P0009" "expected ',' or ')' after parameter")
    in
    let parameters=parameters [] in
    ignore(expect_symbol ")");
    let return_type=if accept_symbol ":"<>None then Some(integer_type()) else None in
    let body,body_span=match statement() with Block(items,span)->items,span|_->assert false in
    {name;name_span;permission;parameters;return_type;body;documentation=docs;span=cover fn_token.span body_span}
  in
  let synchronize ()=while kind()<>Eof && kind()<>Word "fn" do ignore(take()) done in
  let rec declarations docs acc diagnostics = match kind() with
    | Eof->{program=List.rev acc;diagnostics=List.rev diagnostics}
    | Doc_comment text->ignore(take());declarations (text::docs) acc diagnostics
    | Word "fn" ->
        (try let f=function_decl (List.rev docs) in declarations [] (f::acc) diagnostics
         with Parse_error d->synchronize();declarations [] acc (d::diagnostics))
    | _ -> let d=Opal_diagnostic.error ~code:"P0010" ~span:(current()).span
        (Printf.sprintf "expected a function declaration, found %s" (Opal_token.describe(kind()))) in
        synchronize();declarations [] acc (d::diagnostics)
  in
  declarations [] [] []
