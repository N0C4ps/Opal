let usage =
  "Usage: opc <check|emit-llvm|build|run> [options] <file.op>\n\n\
   Commands:\n\
  \  check       parse and semantically analyze a source file\n\
  \  emit-llvm   print generated LLVM IR\n\
  \  build       compile and link an executable\n\
  \  run         build and execute an executable\n\n\
   Options:\n\
  \  -o PATH         output path for build (default: a.out)\n\
  \  --target NAME   host, x86-qemu-multiboot, x86_64-qemu-uefi, riscv32-qemu-virt,\n\
  \                  riscv64-qemu-virt, armv7-qemu-virt, aarch64-qemu-virt\n\
  \  --clang PATH    clang executable (default: clang)\n\
  \  --qemu PATH     QEMU executable override for run\n\
  \  -O0..-O3        optimization level (default: -O2)\n\
  \  --color=MODE    diagnostic colors: auto, always, never\n\
  \  --strict        promote all warnings to errors\n\
  \  -h, --help      show this help\n\
  \  --version       show compiler version\n"

let usage = usage ^ "  --no-runtime-checks  omit checked-build traps (default: checks enabled)\n"

let die msg =
  prerr_endline ("opc: " ^ msg);
  exit 2

let read_file path =
  try
    let ic = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () -> really_input_string ic (in_channel_length ic))
  with Sys_error e -> die e

let report ~source ~color ds = prerr_string (Opal_diagnostic.render_many ~source ~color ds)

(* True when the clang that builds hosted code targets Windows, whose stacks are much smaller. *)
let targets_windows clang =
  try
    let ic = Unix.open_process_args_in clang [| clang; "-dumpmachine" |] in
    let line = try input_line ic with End_of_file -> "" in
    ignore (Unix.close_process_in ic);
    let has part =
      let n = String.length part in
      let rec go i = i + n <= String.length line && (String.sub line i n = part || go (i + 1)) in
      go 0
    in
    has "windows" || has "mingw" || has "w64"
  with _ -> false

let emit_llvm ~windows target runtime_checks compilation =
  match
    Opal_compiler.emit_with
      (Opal_llvm_backend.backend_for ~runtime_checks ~windows target)
      compilation
  with
  | Ok (Opal_backend.Llvm_ir text) -> text
  | Ok (Opal_backend.Object_file _) -> die "selected backend did not return LLVM IR"
  | Error message -> die message

let () =
  let args = Array.to_list Sys.argv |> List.tl in
  match args with
  | [] | [ "--help" ] | [ "-h" ] -> print_string usage
  | [ "--version" ] -> print_endline "opc 0.1.0 (initial compiler foundation)"
  | command :: rest -> (
      let output = ref "a.out"
      and clang = ref "clang"
      and qemu = ref None
      and target_name = ref "host"
      and opt = ref 2
      and input = ref None
      and bad = ref None
      and color_mode = ref "auto"
      and strict = ref false
      and runtime_checks = ref true in
      let rec parse = function
        | [] -> ()
        | "-o" :: v :: xs ->
            output := v;
            parse xs
        | "--clang" :: v :: xs ->
            clang := v;
            parse xs
        | "--qemu" :: v :: xs ->
            qemu := Some v;
            parse xs
        | "--target" :: v :: xs ->
            target_name := v;
            parse xs
        | x :: xs when String.starts_with ~prefix:"--target=" x ->
            target_name := String.sub x 9 (String.length x - 9);
            parse xs
        | "--strict" :: xs ->
            strict := true;
            parse xs
        | "--no-runtime-checks" :: xs ->
            runtime_checks := false;
            parse xs
        | x :: xs when String.starts_with ~prefix:"--color=" x ->
            color_mode := String.sub x 8 (String.length x - 8);
            parse xs
        | x :: xs
          when String.length x = 3 && String.sub x 0 2 = "-O" && x.[2] >= '0' && x.[2] <= '3' ->
            opt := Char.code x.[2] - 48;
            parse xs
        | ("-h" | "--help") :: _ ->
            print_string usage;
            exit 0
        | x :: _ when String.length x > 0 && x.[0] = '-' -> bad := Some ("unknown option " ^ x)
        | x :: xs -> (
            match !input with
            | None ->
                input := Some x;
                parse xs
            | Some _ -> bad := Some "only one input file is supported")
      in
      parse rest;
      (match !bad with Some m -> die m | None -> ());
      if not (List.mem !color_mode [ "auto"; "always"; "never" ]) then
        die "--color must be auto, always, or never";
      let target =
        match Opal_target.of_string !target_name with
        | Ok target -> target
        | Error message -> die message
      in
      match !input with
      | None -> die "missing input file"
      | Some file -> (
          if not (Filename.check_suffix file ".op") then
            die "source files must use the .op extension";
          let source = read_file file in
          let c = Opal_compiler.compile_source ~target ~file source in
          let diagnostics =
            if !strict then Opal_diagnostic.promote_warnings c.diagnostics else c.diagnostics
          in
          let color =
            match !color_mode with
            | "always" -> true
            | "never" -> false
            | _ -> Unix.isatty Unix.stderr
          in
          if diagnostics <> [] then report ~source ~color diagnostics;
          if Opal_diagnostic.has_errors diagnostics then exit 1;
          match command with
          | "check" -> print_endline "ok"
          | "emit-llvm" ->
              print_string
                (emit_llvm
                   ~windows:(target = Opal_target.Hosted && targets_windows !clang)
                   target !runtime_checks c)
          | "build" ->
              let rc =
                Opal_linker.link_llvm ~target ~clang:!clang ~optimization:!opt ~output:!output
                  (emit_llvm
                     ~windows:(target = Opal_target.Hosted && targets_windows !clang)
                     target !runtime_checks c)
              in
              exit rc
          | "run" ->
              let exe = if !output = "a.out" then Filename.temp_file "opal-run-" "" else !output in
              let rc =
                Opal_linker.link_llvm ~target ~clang:!clang ~optimization:!opt ~output:exe
                  (emit_llvm
                     ~windows:(target = Opal_target.Hosted && targets_windows !clang)
                     target !runtime_checks c)
              in
              if rc <> 0 then exit rc;
              let code = Opal_linker.run_target ?qemu:!qemu target exe in
              (if exe <> !output then try Sys.remove exe with _ -> ());
              exit code
          | _ -> die ("unknown command '" ^ command ^ "'")))
