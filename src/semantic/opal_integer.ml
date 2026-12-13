let normalize s =
  let rec first i = if i+1<String.length s && s.[i]='0' then first(i+1) else i in
  if s="" then "0" else let i=first 0 in String.sub s i (String.length s-i)

let compare a b =
  let a=normalize a and b=normalize b in
  let by_length=Int.compare (String.length a) (String.length b) in
  if by_length<>0 then by_length else String.compare a b

let subtract_one s =
  let chars=Bytes.of_string(normalize s) in
  let i=ref(Bytes.length chars-1) in
  while !i>=0 && Bytes.get chars !i='0' do Bytes.set chars !i '9';decr i done;
  if !i>=0 then Bytes.set chars !i (Char.chr(Char.code(Bytes.get chars !i)-1));normalize(Bytes.to_string chars)

let multiply_small s multiplier =
  let carry=ref 0 and out=Bytes.make(String.length s+8) '0' and pos=ref(String.length s+7) in
  for i=String.length s-1 downto 0 do
    let product=(Char.code s.[i]-48)*multiplier+ !carry in
    Bytes.set out !pos (Char.chr(48+product mod 10));carry:=product/10;decr pos
  done;
  while !carry>0 do Bytes.set out !pos (Char.chr(48+ !carry mod 10));carry:= !carry/10;decr pos done;
  normalize(Bytes.sub_string out (!pos+1) (Bytes.length out- !pos-1))

let power_two_cache=Hashtbl.create 8
let power_of_two n = match Hashtbl.find_opt power_two_cache n with
  |Some s->s
  |None->let value=ref "1" in for _=1 to n do value:=multiply_small !value 2 done;Hashtbl.add power_two_cache n !value;!value

let bounds = function
  | Opal_ast.Unsigned bits -> "0",subtract_one(power_of_two bits)
  | Opal_ast.Signed bits -> let limit=power_of_two(bits-1) in "-"^limit,subtract_one limit
  | _ -> invalid_arg "bounds: expected a fixed-width integer type"

let range_string typ =
  let low,high=bounds typ in
  low^".."^high

let literal_value literal=normalize literal.Opal_ast.digits
let literal_fits typ literal =
  let value=literal_value literal in
  match typ with
  | Opal_ast.Unsigned bits ->
      let max=subtract_one(power_of_two bits) in
      (not literal.negative || value="0") && compare value max<=0
  | Opal_ast.Signed bits ->
      let max_abs=power_of_two(bits-1) in
      if literal.negative && value<>"0" then compare value max_abs<=0
      else compare value (subtract_one max_abs)<=0
  | _ -> false

let default_type literals =
  let fits_all typ=List.for_all(literal_fits typ)literals in
  let candidates=if List.exists(fun x->x.Opal_ast.negative && literal_value x<>"0")literals
    then [Opal_ast.Signed 32;Opal_ast.Signed 64;Opal_ast.Signed 128]
    else [Opal_ast.Signed 32;Opal_ast.Signed 64;Opal_ast.Signed 128;Opal_ast.Unsigned 128] in
  List.find_opt fits_all candidates

let to_string literal=(if literal.Opal_ast.negative && literal_value literal<>"0" then "-" else "")^literal_value literal

let add_magnitude a b =
  let i=ref(String.length a-1) and j=ref(String.length b-1) and carry=ref 0 and out=Buffer.create(max(String.length a)(String.length b)+1) in
  while !i>=0 || !j>=0 || !carry>0 do
    let x=if !i>=0 then Char.code a.[!i]-48 else 0 and y=if !j>=0 then Char.code b.[!j]-48 else 0 in
    let n=x+y+ !carry in Buffer.add_char out(Char.chr(48+n mod 10));carry:=n/10;decr i;decr j
  done;
  String.init (Buffer.length out)(fun k->Buffer.nth out (Buffer.length out-k-1))

let subtract_magnitude a b =
  (* Requires a >= b. *)
  let i=ref(String.length a-1) and j=ref(String.length b-1) and borrow=ref 0 and out=Buffer.create(String.length a) in
  while !i>=0 do
    let x=Char.code a.[!i]-48- !borrow and y=if !j>=0 then Char.code b.[!j]-48 else 0 in
    let n=x-y in Buffer.add_char out(Char.chr(48+(if n<0 then n+10 else n)));borrow:=if n<0 then 1 else 0;decr i;decr j
  done;
  normalize(String.init (Buffer.length out)(fun k->Buffer.nth out(Buffer.length out-k-1)))

let multiply_magnitude a b =
  let digits=Array.make(String.length a+String.length b) 0 in
  for i=String.length a-1 downto 0 do for j=String.length b-1 downto 0 do
    digits.(i+j+1)<-digits.(i+j+1)+(Char.code a.[i]-48)*(Char.code b.[j]-48)
  done done;
  for i=Array.length digits-1 downto 1 do digits.(i-1)<-digits.(i-1)+digits.(i)/10;digits.(i)<-digits.(i) mod 10 done;
  normalize(String.init(Array.length digits)(fun i->Char.chr(48+digits.(i))))

let signed_add (negative_a,a) (negative_b,b) =
  let a=normalize a and b=normalize b in
  if negative_a=negative_b then negative_a,add_magnitude a b
  else let c=compare a b in if c=0 then false,"0" else if c>0 then negative_a,subtract_magnitude a b else negative_b,subtract_magnitude b a

let signed_sub a (negative,b) = signed_add a (not negative,b)
let signed_multiply (na,a) (nb,b) = (na<>nb),multiply_magnitude (normalize a) (normalize b)

let divide_magnitude dividend divisor =
  let divisor=normalize divisor in
  if divisor="0" then invalid_arg "divide_magnitude by zero";
  let quotient=Buffer.create(String.length dividend) and remainder=ref "0" in
  String.iter(fun digit->
    remainder:=normalize(!remainder ^ String.make 1 digit);
    let q=ref 0 in while compare !remainder divisor>=0 do remainder:=subtract_magnitude !remainder divisor;incr q done;
    Buffer.add_char quotient(Char.chr(48+ !q))) (normalize dividend);
  normalize(Buffer.contents quotient),!remainder

let signed_divide (negative_a,a) (negative_b,b) =
  let q,r=divide_magnitude (normalize a) (normalize b) in
  (negative_a<>negative_b && q<>"0",q),(negative_a && r<>"0",r)

let type_to_string = function
  | Opal_ast.Signed bits->"i"^string_of_int bits
  | Opal_ast.Unsigned bits->"u"^string_of_int bits
  | Opal_ast.Isize->"isize" | Opal_ast.Usize->"usize"
  | Opal_ast.F32->"f32" | Opal_ast.F64->"f64"
  | Opal_ast.Bool->"bool" | Opal_ast.Char->"char" | Opal_ast.Void->"void"
