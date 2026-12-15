(* Golden tests of compiler diagnostics. Each [diagnostics/NAME.op] is checked with
   [opc check --color=never] and its output compared with [NAME.expected]
   (the output followed by an "exit: N" line). Set UPDATE_GOLDEN=1 to rewrite them. *)

let read path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let write path text =
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> output_string oc text)

(* A first line [// target: NAME] selects the compilation target of a diagnostics test. *)
let target_flag file =
  let prefix = "// target: " in
  try
    let ic = open_in_bin file in
    let line = try input_line ic with End_of_file -> "" in
    close_in_noerr ic;
    let n = String.length prefix in
    if String.length line > n && String.sub line 0 n = prefix then
      [ "--target=" ^ String.trim (String.sub line n (String.length line - n)) ]
    else []
  with Sys_error _ -> []

(* Runs opc inside [directory] so diagnostics show the bare file name. *)
let run_check ~opc ~directory file =
  let output = Filename.temp_file "opal-golden-" ".txt" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove output with _ -> ())
    (fun () ->
      let fd = Unix.openfile output [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
      let previous = Sys.getcwd () in
      Sys.chdir directory;
      let pid =
        Unix.create_process opc
          (Array.of_list ([ opc; "check"; "--color=never" ] @ target_flag file @ [ file ]))
          Unix.stdin fd fd
      in
      let _, status = Unix.waitpid [] pid in
      Sys.chdir previous;
      Unix.close fd;
      let code = match status with Unix.WEXITED n -> n | _ -> 255 in
      Printf.sprintf "%sexit: %d\n" (read output) code)

let () =
  if Array.length Sys.argv <> 3 then failwith "usage: golden_tests OPC DIRECTORY";
  let opc = Sys.argv.(1) in
  let opc = if Filename.is_relative opc then Filename.concat (Sys.getcwd ()) opc else opc in
  let directory = Sys.argv.(2) in
  let update = Sys.getenv_opt "UPDATE_GOLDEN" = Some "1" in
  let sources =
    Sys.readdir directory |> Array.to_list
    |> List.filter (fun name -> Filename.check_suffix name ".op")
    |> List.sort compare
  in
  if sources = [] then failwith "no golden diagnostic programs found";
  let failures =
    List.filter
      (fun file ->
        let expected_path =
          Filename.concat directory (Filename.chop_suffix file ".op" ^ ".expected")
        in
        let actual = run_check ~opc ~directory file in
        if update then (
          write expected_path actual;
          false)
        else if not (Sys.file_exists expected_path) then (
          Printf.eprintf "missing %s; run with UPDATE_GOLDEN=1\n" expected_path;
          true)
        else if read expected_path <> actual then (
          Printf.eprintf "--- %s differs\n--- expected\n%s--- actual\n%s" file (read expected_path)
            actual;
          true)
        else false)
      sources
  in
  if failures <> [] then
    failwith (Printf.sprintf "%d golden diagnostic test(s) failed" (List.length failures));
  print_endline "golden diagnostic tests passed"
