(* Runs every example with [opc run] and compares the exit status. An example missing from the
   table is an error, so new examples must be registered here. *)

let expected =
  [
    ("arrays.op", 5);
    ("conditional_effects.op", 0);
    ("conditionals.op", 0);
    ("constants.op", 42);
    ("conversions.op", 0);
    ("debug_input.op", 123);
    ("debug_output.op", 0);
    ("defer.op", 3);
    ("exit_code.op", 42);
    ("function_reinforcement.op", 0);
    ("hello.op", 0);
    ("loops.op", 42);
    ("operators.op", 42);
    ("orthogonality.op", 42);
    ("primitive-types.op", 42);
    ("recursion.op", 21);
    ("regions.op", 3);
    ("slices.op", 5);
    ("tuples.op", 5);
    ("variables.op", 42);
    ("views.op", 4);
  ]

(* A trap exits with 123 on Linux and Windows and with 103 on macOS. *)
let is_trap code = code = 123 || code = 103

let run opc file =
  let null = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0 in
  let pid = Unix.create_process opc [| opc; "run"; file |] null null null in
  let _, status = Unix.waitpid [] pid in
  Unix.close null;
  match status with Unix.WEXITED n -> n | _ -> 255

let () =
  if Array.length Sys.argv <> 3 then failwith "usage: examples_tests OPC DIRECTORY";
  let opc = Sys.argv.(1) in
  let opc = if Filename.is_relative opc then Filename.concat (Sys.getcwd ()) opc else opc in
  let directory = Sys.argv.(2) in
  let failures = ref 0 in
  Sys.readdir directory |> Array.to_list |> List.sort compare
  |> List.filter (fun f -> Filename.check_suffix f ".op" && f <> "testing_errors.op")
  |> List.iter (fun file ->
      match List.assoc_opt file expected with
      | None ->
          incr failures;
          Printf.printf "example %s is not registered in examples_tests.ml\n" file
      | Some code ->
          let got = run opc (Filename.concat directory file) in
          if got <> code && not (is_trap code && is_trap got) then begin
            incr failures;
            Printf.printf "example %s exited %d, expected %d\n" file got code
          end);
  (* Runaway recursion must hit the stack guard, which traps with status 123 (103 on macOS). *)
  let runaway = Filename.temp_file "opal-runaway-" ".op" in
  let oc = open_out runaway in
  output_string oc
    "fn forever(n: u32): u32 { return forever(n + 1) + 1 }\n\
     fn! main(): u8 { return forever(0) wrap to u8 }\n";
  close_out oc;
  let got = run opc runaway in
  Sys.remove runaway;
  if not (is_trap got) then begin
    incr failures;
    Printf.printf "runaway recursion exited %d, expected the stack guard trap (123 or 103)\n" got
  end;
  if !failures > 0 then exit 1;
  print_endline "examples tests passed"
