let normalize s =
  let rec first i = if i + 1 < String.length s && s.[i] = '0' then first (i + 1) else i in
  if s = "" then "0"
  else
    let i = first 0 in
    String.sub s i (String.length s - i)

let compare a b =
  let a = normalize a and b = normalize b in
  let by_length = Int.compare (String.length a) (String.length b) in
  if by_length <> 0 then by_length else String.compare a b

let subtract_one s =
  let chars = Bytes.of_string (normalize s) in
  let i = ref (Bytes.length chars - 1) in
  while !i >= 0 && Bytes.get chars !i = '0' do
    Bytes.set chars !i '9';
    decr i
  done;
  if !i >= 0 then Bytes.set chars !i (Char.chr (Char.code (Bytes.get chars !i) - 1));
  normalize (Bytes.to_string chars)

let multiply_small s multiplier =
  let carry = ref 0
  and out = Bytes.make (String.length s + 8) '0'
  and pos = ref (String.length s + 7) in
  for i = String.length s - 1 downto 0 do
    let product = ((Char.code s.[i] - 48) * multiplier) + !carry in
    Bytes.set out !pos (Char.chr (48 + (product mod 10)));
    carry := product / 10;
    decr pos
  done;
  while !carry > 0 do
    Bytes.set out !pos (Char.chr (48 + (!carry mod 10)));
    carry := !carry / 10;
    decr pos
  done;
  normalize (Bytes.sub_string out (!pos + 1) (Bytes.length out - !pos - 1))

let power_two_cache = Hashtbl.create 8

let power_of_two n =
  match Hashtbl.find_opt power_two_cache n with
  | Some s -> s
  | None ->
      let value = ref "1" in
      for _ = 1 to n do
        value := multiply_small !value 2
      done;
      Hashtbl.add power_two_cache n !value;
      !value

let bounds = function
  | Opal_ast.Unsigned bits -> ("0", subtract_one (power_of_two bits))
  | Opal_ast.Signed bits ->
      let limit = power_of_two (bits - 1) in
      ("-" ^ limit, subtract_one limit)
  | _ -> invalid_arg "bounds: expected a fixed-width integer type"

let range_string typ =
  let low, high = bounds typ in
  low ^ ".." ^ high

let literal_value literal = normalize literal.Opal_ast.digits

let literal_fits typ literal =
  let value = literal_value literal in
  match typ with
  | Opal_ast.Unsigned bits ->
      let max = subtract_one (power_of_two bits) in
      ((not literal.negative) || value = "0") && compare value max <= 0
  | Opal_ast.Signed bits ->
      let max_abs = power_of_two (bits - 1) in
      if literal.negative && value <> "0" then compare value max_abs <= 0
      else compare value (subtract_one max_abs) <= 0
  | _ -> false

let default_type literals =
  ignore literals;
  Some (Opal_ast.Signed 32)

let divide_small value divisor =
  let carry = ref 0 and out = Bytes.make (String.length value) '0' in
  String.iteri
    (fun i digit ->
      let n = (!carry * 10) + Char.code digit - 48 in
      Bytes.set out i (Char.chr (48 + (n / divisor)));
      carry := n mod divisor)
    value;
  (normalize (Bytes.to_string out), !carry)

let decimal_to_bits width value =
  let remaining = ref (normalize value) and bits = ref "" in
  while !remaining <> "0" do
    let quotient, remainder = divide_small !remaining 2 in
    bits := (if remainder = 0 then "0" else "1") ^ !bits;
    remaining := quotient
  done;
  let bits =
    if String.length !bits > width then String.sub !bits (String.length !bits - width) width
    else String.make (width - String.length !bits) '0' ^ !bits
  in
  bits

let bits_to_decimal bits =
  let value = ref "0" in
  let add_one value =
    let out = Bytes.of_string value and carry = ref true in
    for i = Bytes.length out - 1 downto 0 do
      if !carry then
        if Bytes.get out i = '9' then Bytes.set out i '0'
        else (
          Bytes.set out i (Char.chr (Char.code (Bytes.get out i) + 1));
          carry := false)
    done;
    (if !carry then "1" else "") ^ Bytes.to_string out
  in
  String.iter
    (fun bit ->
      value := multiply_small !value 2;
      if bit = '1' then value := add_one !value)
    bits;
  normalize !value

let increment_bits bits =
  let chars = Bytes.of_string bits and carry = ref true in
  for i = Bytes.length chars - 1 downto 0 do
    if !carry then
      if Bytes.get chars i = '0' then (
        Bytes.set chars i '1';
        carry := false)
      else Bytes.set chars i '0'
  done;
  Bytes.to_string chars

let invert_bits bits = String.map (fun bit -> if bit = '0' then '1' else '0') bits

let fixed_width = function
  | Opal_ast.Signed n | Opal_ast.Unsigned n -> n
  | _ -> invalid_arg "fixed-width integer operation requires a resolved integer type"

let to_fixed_bits typ (negative, digits) =
  let width = fixed_width typ in
  let magnitude = decimal_to_bits width digits in
  if negative then increment_bits (invert_bits magnitude) else magnitude

let of_fixed_bits typ bits =
  let negative = match typ with Opal_ast.Signed _ -> bits.[0] = '1' | _ -> false in
  let magnitude = if negative then increment_bits (invert_bits bits) else bits in
  {
    Opal_ast.negative;
    digits = bits_to_decimal magnitude;
    span = Opal_span.point "<constant>" { offset = 0; line = 1; column = 1 };
  }

let fixed_bitwise typ operator (negative_a, a) (negative_b, b) =
  let left = to_fixed_bits typ (negative_a, a) and right = to_fixed_bits typ (negative_b, b) in
  let bits =
    String.mapi
      (fun i bit ->
        let other = right.[i] in
        match (operator, bit, other) with
        | `And, '1', '1' -> '1'
        | `Or, '1', _ | `Or, _, '1' -> '1'
        | `Xor, a, b when a <> b -> '1'
        | _ -> '0')
      left
  in
  of_fixed_bits typ bits

let fixed_not typ value = of_fixed_bits typ (invert_bits (to_fixed_bits typ value))

let fixed_shift typ direction (negative, digits) count =
  let width = fixed_width typ and bits = to_fixed_bits typ (negative, digits) in
  if compare count (string_of_int width) >= 0 then
    if direction = `Right && match typ with Opal_ast.Signed _ -> negative | _ -> false then
      of_fixed_bits typ (String.make width '1')
    else of_fixed_bits typ (String.make width '0')
  else
    let count = int_of_string count in
    let shifted =
      match direction with
      | `Left -> String.sub bits count (width - count) ^ String.make count '0'
      | `Right ->
          let fill =
            if match typ with Opal_ast.Signed _ -> bits.[0] = '1' | _ -> false then '1' else '0'
          in
          String.make count fill ^ String.sub bits 0 (width - count)
    in
    of_fixed_bits typ shifted

let to_string literal =
  (if literal.Opal_ast.negative && literal_value literal <> "0" then "-" else "")
  ^ literal_value literal

let add_magnitude a b =
  let i = ref (String.length a - 1)
  and j = ref (String.length b - 1)
  and carry = ref 0
  and out = Buffer.create (max (String.length a) (String.length b) + 1) in
  while !i >= 0 || !j >= 0 || !carry > 0 do
    let x = if !i >= 0 then Char.code a.[!i] - 48 else 0
    and y = if !j >= 0 then Char.code b.[!j] - 48 else 0 in
    let n = x + y + !carry in
    Buffer.add_char out (Char.chr (48 + (n mod 10)));
    carry := n / 10;
    decr i;
    decr j
  done;
  String.init (Buffer.length out) (fun k -> Buffer.nth out (Buffer.length out - k - 1))

let subtract_magnitude a b =
  (* Requires a >= b. *)
  let i = ref (String.length a - 1)
  and j = ref (String.length b - 1)
  and borrow = ref 0
  and out = Buffer.create (String.length a) in
  while !i >= 0 do
    let x = Char.code a.[!i] - 48 - !borrow and y = if !j >= 0 then Char.code b.[!j] - 48 else 0 in
    let n = x - y in
    Buffer.add_char out (Char.chr (48 + if n < 0 then n + 10 else n));
    borrow := if n < 0 then 1 else 0;
    decr i;
    decr j
  done;
  normalize (String.init (Buffer.length out) (fun k -> Buffer.nth out (Buffer.length out - k - 1)))

let multiply_magnitude a b =
  let digits = Array.make (String.length a + String.length b) 0 in
  for i = String.length a - 1 downto 0 do
    for j = String.length b - 1 downto 0 do
      digits.(i + j + 1) <- digits.(i + j + 1) + ((Char.code a.[i] - 48) * (Char.code b.[j] - 48))
    done
  done;
  for i = Array.length digits - 1 downto 1 do
    digits.(i - 1) <- digits.(i - 1) + (digits.(i) / 10);
    digits.(i) <- digits.(i) mod 10
  done;
  normalize (String.init (Array.length digits) (fun i -> Char.chr (48 + digits.(i))))

let signed_add (negative_a, a) (negative_b, b) =
  let a = normalize a and b = normalize b in
  if negative_a = negative_b then (negative_a, add_magnitude a b)
  else
    let c = compare a b in
    if c = 0 then (false, "0")
    else if c > 0 then (negative_a, subtract_magnitude a b)
    else (negative_b, subtract_magnitude b a)

let signed_sub a (negative, b) = signed_add a (not negative, b)
let signed_multiply (na, a) (nb, b) = (na <> nb, multiply_magnitude (normalize a) (normalize b))

let divide_magnitude dividend divisor =
  let divisor = normalize divisor in
  if divisor = "0" then invalid_arg "divide_magnitude by zero";
  let quotient = Buffer.create (String.length dividend) and remainder = ref "0" in
  String.iter
    (fun digit ->
      remainder := normalize (!remainder ^ String.make 1 digit);
      let q = ref 0 in
      while compare !remainder divisor >= 0 do
        remainder := subtract_magnitude !remainder divisor;
        incr q
      done;
      Buffer.add_char quotient (Char.chr (48 + !q)))
    (normalize dividend);
  (normalize (Buffer.contents quotient), !remainder)

let signed_divide (negative_a, a) (negative_b, b) =
  let q, r = divide_magnitude (normalize a) (normalize b) in
  ((negative_a <> negative_b && q <> "0", q), (negative_a && r <> "0", r))

let rec type_to_string = function
  | Opal_ast.Signed bits -> "i" ^ string_of_int bits
  | Opal_ast.Unsigned bits -> "u" ^ string_of_int bits
  | Opal_ast.Isize -> "isize"
  | Opal_ast.Usize -> "usize"
  | Opal_ast.F32 -> "f32"
  | Opal_ast.F64 -> "f64"
  | Opal_ast.Bool -> "bool"
  | Opal_ast.Char -> "char"
  | Opal_ast.Void -> "void"
  | Opal_ast.Region -> "Region"
  | Opal_ast.Str -> "str"
  | Opal_ast.Named name -> name
  | Opal_ast.Tuple types -> "(" ^ String.concat ", " (List.map type_to_string types) ^ ")"
  | Opal_ast.Array (length, element) -> "[" ^ string_of_int length ^ "]" ^ type_to_string element
  | Opal_ast.Slice (mutable_view, element) ->
      (if mutable_view then "mut []" else "[]") ^ type_to_string element
  | Opal_ast.View (mutable_view, target) ->
      (if mutable_view then "mut view " else "view ") ^ type_to_string target
  | Opal_ast.Mmio (mutable_register, target) ->
      (if mutable_register then "mut mmio " else "mmio ") ^ type_to_string target
  | Opal_ast.Raw_pointer (mutable_pointer, target) ->
      (if mutable_pointer then "mut raw_ptr " else "raw_ptr ") ^ type_to_string target
  | Opal_ast.Array_pending (_, element) -> "[?]" ^ type_to_string element
  | Opal_ast.Overlay _ -> "enum"
