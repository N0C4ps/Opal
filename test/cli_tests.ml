let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec search i = i + n <= h && (String.sub haystack i n = needle || search (i + 1)) in
  search 0

let read path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let write path text =
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> output_string oc text)

let require condition message = if not condition then failwith message

let () =
  if Array.length Sys.argv <> 2 then failwith "expected path to opc executable";
  let opc = Sys.argv.(1) in
  let root = Filename.temp_file "opal-cli-test-" "" in
  Sys.remove root;
  Unix.mkdir root 0o700;
  Fun.protect
    ~finally:(fun () ->
      let rec remove path =
        if Sys.is_directory path then (
          Array.iter (fun name -> remove (Filename.concat path name)) (Sys.readdir path);
          Unix.rmdir path)
        else Sys.remove path
      in
      try remove root with _ -> ())
    (fun () ->
      let source = Filename.concat root "program.op" in
      let stdout = Filename.concat root "stdout.txt"
      and stderr = Filename.concat root "stderr.txt" in
      let output = Filename.concat root "native-program" in
      let run ?input args =
        let out = open_out_bin stdout and err = open_out_bin stderr in
        close_out out;
        close_out err;
        let out_fd = Unix.openfile stdout [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
        let err_fd = Unix.openfile stderr [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
        let argv = Array.of_list (opc :: args) in
        let in_fd =
          Option.fold ~none:Unix.stdin
            ~some:(fun path -> Unix.openfile path [ Unix.O_RDONLY ] 0o600)
            input
        in
        let pid = Unix.create_process opc argv in_fd out_fd err_fd in
        (match input with Some _ -> Unix.close in_fd | None -> ());
        Unix.close out_fd;
        Unix.close err_fd;
        let _, status = Unix.waitpid [] pid in
        let code =
          match status with
          | Unix.WEXITED n -> n
          | Unix.WSIGNALED n -> 128 + n
          | Unix.WSTOPPED n -> 128 + n
        in
        (code, read stdout, read stderr)
      in
      write source
        "fn identity(value: u8): u8 { return value }\nfn! main() { return identity(42) }\n";
      let code, out, err = run [ "check"; "--color=never"; source ] in
      require
        (code = 0 && contains out "ok" && err = "")
        "opc check did not accept a valid .op program";
      let code, out, _ = run [ "--version" ] in
      require (code = 0 && contains out "opc 0.1.0") "opc --version returned incorrect output";
      let code, out, _ = run [ "--help" ] in
      require
        (code = 0 && contains out "emit-llvm" && contains out "--strict"
        && contains out "--no-runtime-checks")
        "opc --help omitted documented commands or options";
      let code, _, err = run [ "check" ] in
      require
        (code = 2 && contains err "missing input file")
        "opc check without an input did not report usage error";
      let code, _, err = run [ "check"; "--color=invalid"; source ] in
      require
        (code = 2 && contains err "--color must be")
        "opc accepted an invalid diagnostic color mode";
      let code, _, err = run [ "check"; "--target"; "unknown-target"; source ] in
      require (code = 2 && contains err "unsupported target") "opc accepted an unsupported target";
      let code, _, err = run [ "check"; source; source ] in
      require (code = 2 && contains err "only one input file") "opc accepted multiple input files";
      let wrong_extension = Filename.concat root "program.txt" in
      write wrong_extension "";
      let code, _, err = run [ "check"; wrong_extension ] in
      require
        (code = 2 && contains err ".op extension")
        "opc accepted a source file without the .op extension";
      let code, out, err = run [ "emit-llvm"; source ] in
      require
        (code = 0 && contains out "@opal_main" && err = "")
        "opc emit-llvm did not emit LLVM IR";
      let code, out, err = run [ "emit-llvm"; "--no-runtime-checks"; source ] in
      require
        (code = 0 && contains out "@opal_main" && (not (contains out "@llvm.trap")) && err = "")
        "opc --no-runtime-checks did not remove runtime trap support";
      let code, _, err = run [ "build"; "--clang"; "clang"; "-O0"; "-o"; output; source ] in
      require (code = 0 && Sys.file_exists output) ("opc build failed: " ^ err);
      let pid = Unix.create_process output [| output |] Unix.stdin Unix.stdout Unix.stderr in
      let _, status = Unix.waitpid [] pid in
      require (status = Unix.WEXITED 42) "opc build output returned the wrong exit code";
      let code, _, err = run [ "run"; source ] in
      require (code = 42) ("opc run did not propagate main's u8 exit code: " ^ err);
      write source
        "fn! main() { debug_print(\"{{value}} = {}, bool = {}, char = {}, float = {} 100%\\n\", \
         42, true, 'A', 2.5) return 0 }\n";
      let code, out, err = run [ "run"; source ] in
      require
        (code = 0 && out = "{value} = 42, bool = true, char = 65, float = 2.5 100%\n")
        ("debug_print did not format hosted primitive values correctly: " ^ out ^ err);
      let input_file = Filename.concat root "stdin.txt" in
      write input_file "42\n";
      write source
        "fn! main() { val input = debug_read_i32() debug_print(\"read {}\\n\", input) return 0 }\n";
      let code, out, err = run ~input:input_file [ "run"; source ] in
      require
        (code = 0 && out = "read 42\n")
        ("debug_read_i32 did not read a hosted i32 token: " ^ out ^ err);
      write input_file "-2147483648\n";
      let code, out, err = run ~input:input_file [ "run"; source ] in
      require
        (code = 0 && out = "read -2147483648\n")
        ("debug_read_i32 rejected the i32 minimum: " ^ out ^ err);
      write input_file "not-an-integer\n";
      let code, _, _ = run ~input:input_file [ "run"; source ] in
      require (code <> 0) "debug_read_i32 did not trap on invalid input";
      write input_file "2147483648\n";
      let code, _, _ = run ~input:input_file [ "run"; source ] in
      require (code <> 0) "debug_read_i32 did not trap on an out-of-range value";
      write input_file "";
      let code, _, _ = run ~input:input_file [ "run"; source ] in
      require (code <> 0) "debug_read_i32 did not trap on end of input";
      write source
        "fn clamp_signed(value: u64): i8 { return value saturate to i8 }\n\
         fn clamp_unsigned(value: i32): u8 { return value saturate to u8 }\n\
         fn! main() { val wide: i16 = 400 val widened = wide to i64 val wrapped = -1 wrap to u8 \
         val raw = (1.0 to f32) bits to u32 debug_print(\"{} {} {} {} {}\\n\", widened, \
         clamp_signed(200), clamp_unsigned(-2), wrapped, raw) return 0 }\n";
      let code, out, err = run [ "run"; source ] in
      require
        (code = 0 && out = "400 127 0 255 1065353216\n")
        ("numeric conversions produced incorrect results: " ^ out ^ err);
      write source
        "fn clamp(value: f64): i32 { return value saturate to i32 }\n\
         fn! main() { debug_print(\"{} {} {} {}\\n\", clamp(3.9), clamp(-3.9), f64.INFINITY \
         saturate to i32, f64.NAN saturate to i32) return 0 }\n";
      let code, out, err = run [ "run"; source ] in
      require
        (code = 0 && out = "3 -3 2147483647 0\n")
        ("float saturation did not truncate/clamp/normalize IEEE values: " ^ out ^ err);
      write source
        "fn tick(mut count: i32): i32 { count += 1 return count }\n\
         fn combine(left: i32, right: i32): i32 { return left * 10 + right }\n\
         fn! main(): u8 { var count = 0 val pair = combine(tick(mut count), tick(mut count)) if \
         pair == 12 and count == 2 { return 42 } else { return 1 } }\n";
      let code, _, err = run [ "run"; source ] in
      require (code = 42)
        ("mutable parameters did not update the original, or call arguments were not evaluated \
          left-to-right: " ^ err);
      write source
        "fn! main(): u8 { const OFFSET: u8 = 40 fn calculate(value: u8): u8 { return value + \
         OFFSET } return calculate(2) }\n";
      let code, _, err = run [ "run"; source ] in
      require (code = 42) ("nested function with a const capture failed: " ^ err);
      write source
        "fn! main(): u8 { fn is_even(n: u8): bool { if n == 0 { return true } return is_odd(n - 1) \
         } fn is_odd(n: u8): bool { if n == 0 { return false } return is_even(n - 1) } if \
         is_even(10) { return 42 } else { return 1 } }\n";
      let code, _, err = run [ "run"; source ] in
      require (code = 42) ("mutually recursive nested functions failed: " ^ err);
      write source
        "fn is_even(n: u8): bool { if n == 0 { return true } return is_odd(n - 1) } fn is_odd(n: \
         u8): bool { if n == 0 { return false } return is_even(n - 1) } fn! main(): u8 { if \
         is_even(10) { return 42 } else { return 1 } }\n";
      let code, _, err = run [ "run"; source ] in
      require (code = 42) ("mutually recursive explicitly typed functions failed at runtime: " ^ err);
      write source
        "fn descend(n: u32, result: u8): u8 { if n == 0 { return result } return descend(n - 1, \
         result) } fn! main(): u8 { return descend(200000, 42) }\n";
      let code, _, err = run [ "run"; source ] in
      require (code = 42) ("optimized tail recursion did not keep native stack use bounded: " ^ err);
      write source
        "fn! next(): bool { debug_print(\"check\\n\") return false }\n\
         fn! main() { if next() { debug_print(\"first\\n\") } else if next() { \
         debug_print(\"second\\n\") } else { debug_print(\"last\\n\") } return 0 }\n";
      let code, out, err = run [ "run"; source ] in
      require
        (code = 0 && out = "check\ncheck\nlast\n")
        ("conditional effects did not run top-down exactly once: " ^ out ^ err);
      write source
        "fn increment(value: u8): u8 { return value + 1 }\nfn! main() { return increment(255) }\n";
      let code, _, _ = run [ "run"; source ] in
      require (code <> 0) "checked runtime integer overflow did not trap";
      write source "fn zero(): u8 { return 0 }\nfn! main() { return 1 / zero() }\n";
      let code, _, _ = run [ "run"; source ] in
      require (code <> 0) "checked runtime integer division by zero did not trap";
      write source
        "fn shift(value: u8, amount: usize): u8 { return value << amount }\n\
         fn! main() { return shift(1, 8) }\n";
      let code, _, _ = run [ "run"; source ] in
      require (code <> 0) "checked runtime shift outside the operand width did not trap";
      let code, _, err = run [ "run"; "--no-runtime-checks"; source ] in
      require (code = 0) ("unchecked oversized left shift did not return deterministic zero: " ^ err);
      let code, _, err = run [ "check"; "--bogus"; source ] in
      require (code = 2 && contains err "unknown option") "opc did not reject an unknown option";
      write source "fn! main(): u8 {\n  return 256\n}\n";
      let code, _, err = run [ "check"; "--color=never"; source ] in
      require
        (code = 1 && contains err "2:")
        "opc did not report a source line for an integer overflow";
      write source "fn helperName(): u8 { return 1 }\nfn! main(): u8 { return 0 }\n";
      let code, _, err = run [ "check"; source ] in
      require (code = 0 && contains err "warning[") "opc did not emit a naming warning";
      let code, _, err = run [ "check"; "--strict"; source ] in
      require
        (code = 1 && contains err "error[")
        "opc --strict did not promote a warning to an error";
      write source "fn! main() { if true { debug_print(\"debug\\n\") } return 0 }\n";
      let code, _, err = run [ "check"; "--strict"; source ] in
      require
        (code = 1 && contains err "W0004" && contains err "error[")
        "opc --strict did not promote the literal-condition warning";
      print_endline "CLI integration tests passed")
