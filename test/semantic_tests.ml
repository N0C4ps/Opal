let check condition message=if not condition then failwith message
let diagnostics source=(Opal_compiler.compile_source ~file:"semantic.op" source).diagnostics
let has_code code ds=List.exists(fun d->d.Opal_diagnostic.code=Some code)ds
let errors ds=Opal_diagnostic.has_errors ds
let lit ?(negative=false) digits : Opal_ast.integer_literal={negative;digits;span=Opal_span.point "range.op" {offset=0;line=1;column=1}}

let ()=
  check (diagnostics "fn identity(value) { return value } fn! main() { return identity(0) }"=[])
    "whole-program inference did not infer the unannotated parameter, function result, and main result";
  let inferred_program=Opal_compiler.compile_source ~file:"inferred.op" "fn identity(value) { return value } fn! main() { return identity(0) }" in
  (match inferred_program.typed_ast with
   |[{typed_name="identity";typed_parameters=[{typed_type=Unsigned 8;_}];typed_return_type=Unsigned 8;_};{typed_name="main";typed_return_type=Unsigned 8;_}]->()
   |_->failwith "semantic analysis did not expose inferred types in the typed AST");
  let defaults=Opal_compiler.compile_source ~file:"defaults.op" "fn ordinary() { return 1 } fn wide() { return 2147483648 } fn! main() { return 0 }" in
  (match defaults.typed_ast with
   |[{typed_name="ordinary";typed_return_type=Signed 32;_};{typed_name="wide";typed_return_type=Signed 64;_};_]->()
   |_->failwith "unconstrained integer literals did not infer the documented default widths");
  check (diagnostics "fn left() { return right() } fn right() { return left() } fn! main(): u8 { return left() }"=[])
    "global inference did not resolve a recursive cycle anchored by main's u8 result";
  check (has_code "T0001" (diagnostics "fn identity(value) { return value } fn! main(): u8 { return 0 }"))
    "semantic analysis accepted a parameter/result cycle with no type information";
  check (errors(diagnostics "fn! main(): u8 { return 256 }"))
    "semantic analysis accepted a statically out-of-range u8 literal";
  check (has_code "I0001" (diagnostics "fn! main() { return 256 }"))
    "inferred main did not apply the u8 range to its return literal";
  check (has_code "I0001" (diagnostics "fn accept(value: u8): u8 { return value } fn! main() { return accept(256) }"))
    "compile-time overflow in a function argument was not rejected";
  check (has_code "I0001" (diagnostics "fn! main() { return -1 }"))
    "negative return was accepted for inferred u8 main";
  check (not(errors(diagnostics "fn! main() { return 255 }")))
    "u8 accepted maximum value 255 as an error";
  check (has_code "I0001" (diagnostics "fn narrow(): i8 { return 128 } fn! main() { return 0 }"))
    "signed i8 overflow was not rejected";
  check (not(errors(diagnostics "fn narrow(): i8 { return -128 } fn! main() { return 0 }")))
    "signed i8 minimum was rejected";
  check (has_code "S0013" (diagnostics "fn accept(value: i8): i8 { return value } fn get(): u8 { return 1 } fn! main() { return accept(get()) }"))
    "signed/unsigned parameter mismatch was accepted";
  check (not(errors(diagnostics "fn maximum(): u128 { return 340282366920938463463374607431768211455 } fn! main() { return 0 }")))
    "maximum u128 literal was rejected";
  let u_max=["255";"65535";"4294967295";"18446744073709551615";"340282366920938463463374607431768211455"] in
  let i_max=["127";"32767";"2147483647";"9223372036854775807";"170141183460469231731687303715884105727"] in
  let i_min=["128";"32768";"2147483648";"9223372036854775808";"170141183460469231731687303715884105728"] in
  let widths=[8;16;32;64;128] in
  List.iter2(fun bits maximum->check (Opal_integer.literal_fits (Unsigned bits) (lit maximum)) ("u"^string_of_int bits^" rejected its maximum"))widths u_max;
  List.iter2(fun bits maximum->check (Opal_integer.literal_fits (Signed bits) (lit maximum)) ("i"^string_of_int bits^" rejected its maximum"))widths i_max;
  List.iter2(fun bits minimum->check (Opal_integer.literal_fits (Signed bits) (lit ~negative:true minimum)) ("i"^string_of_int bits^" rejected its minimum"))widths i_min;
  check (Opal_integer.range_string (Signed 8)="-128..127") "signed integer range formatting is wrong";
  check (Opal_integer.range_string (Unsigned 8)="0..255") "unsigned integer range formatting is wrong";
  check (has_code "E0001" (diagnostics "fn impure(): u8 { return 1 } fn! effect(): u8 { return 1 } fn pure(): u8 { return effect() } fn! main() { return impure() }"))
    "pure fn was allowed to call fn!";
  check (not(errors(diagnostics "fn pure(): u8 { return 1 } fn! effect(): u8 { return pure() } fn! main() { return effect() }")))
    "fn! was prevented from calling a pure function";
  check (has_code "S0002" (diagnostics "fn same(): u8 { return 0 } fn same(value: u8): u8 { return value } fn! main() { return 0 }"))
    "overloading a function name was accepted";
  check (has_code "S0010" (diagnostics "fn! main(): u8 { return missing }"))
    "unknown parameter reference was accepted";
  check (has_code "S0011" (diagnostics "fn! main(): u8 { return missing() }"))
    "unknown function call was accepted";
  check (has_code "S0012" (diagnostics "fn one(value: u8): u8 { return value } fn! main() { return one() }"))
    "incorrect function call arity was accepted";
  let style=diagnostics "fn Bad_name(): u8 { return 1 } fn! main() { return 0 }" in
  check (has_code "GEM0001" style && not(errors style)) "non-snake-case name did not produce a non-failing warning";
  check (errors(Opal_diagnostic.promote_warnings style)) "strict mode failed to promote a style warning";
  List.iter(fun name->check (has_code "GEM0001" (diagnostics (Printf.sprintf "fn %s(): u8 { return 1 } fn! main() { return 0 }" name))) ("invalid snake_case name was not warned: "^name)) ["_leading";"trailing_";"two__underscores"];
  check (not(errors(diagnostics "fn valid_name2(): u8 { return 1 } fn! main() { return 0 }"))) "valid snake_case name was rejected";
  check (has_code "S0021" (diagnostics "fn duplicate(value: u8, value: u8): u8 { return value } fn! main() { return 0 }"))
    "duplicate parameter names were accepted";
  check (has_code "S0022" (diagnostics "fn! main(): u8 {}"))
    "function without a return value was accepted";
  check (not(errors(diagnostics "fn! main() { return 0 }")))
    "main without an annotation was not inferred as u8";
  check (has_code "S0001" (diagnostics "fn! main(): i32 { return 0 }"))
    "main with a non-u8 result type was accepted";
  check (has_code "S0001" (diagnostics "fn main(): u8 { return 0 }"))
    "pure main was accepted";
  check (has_code "S0001" (diagnostics "fn! main(value: u8): u8 { return value }"))
    "main parameters were accepted";
  check (has_code "S0001" (diagnostics "fn calculate(): u8 { return 1 }"))
    "program without main was accepted";
  print_endline "semantic tests passed"
