(* Facts about the clang that builds Opal's textual LLVM IR. The IR text format
   changes between LLVM releases, so the version is checked and reported. *)

(* Runs a command and returns its standard output, or None if it cannot run or fails. *)
let capture argv =
  try
    let read, write = Unix.pipe ~cloexec:true () in
    let pid = Unix.create_process argv.(0) argv Unix.stdin write Unix.stderr in
    Unix.close write;
    let channel = Unix.in_channel_of_descr read in
    let text = In_channel.input_all channel in
    close_in channel;
    match snd (Unix.waitpid [] pid) with Unix.WEXITED 0 -> Some text | _ -> None
  with Unix.Unix_error _ | Sys_error _ -> None

type version = { major : int; apple : bool; text : string }

let find_substring text pattern =
  let n = String.length text and m = String.length pattern in
  let rec go i =
    if i + m > n then None else if String.sub text i m = pattern then Some i else go (i + 1)
  in
  go 0

(* Reads the major version from the first line of [clang --version]. *)
let parse_version output =
  let first_line = match String.split_on_char '\n' output with line :: _ -> line | [] -> "" in
  match find_substring first_line "clang version " with
  | None -> None
  | Some at ->
      let start = at + String.length "clang version " in
      let stop = ref start in
      while
        !stop < String.length first_line && first_line.[!stop] >= '0' && first_line.[!stop] <= '9'
      do
        incr stop
      done;
      if !stop = start then None
      else
        Some
          {
            major = int_of_string (String.sub first_line start (!stop - start));
            apple = find_substring first_line "Apple clang" <> None;
            text = first_line;
          }

let version clang = Option.bind (capture [| clang; "--version" |]) parse_version

let supported { major; apple; _ } =
  major
  >=
  if apple then Opal_llvm_runtime.minimum_apple_clang_major
  else Opal_llvm_runtime.minimum_llvm_major

(* The target triple clang compiles for by default. *)
let host_triple clang =
  match Option.map String.trim (capture [| clang; "-print-target-triple" |]) with
  | Some "" -> None
  | triple -> triple

(* Hosted IR leaves the target triple out; fixing it to clang's own avoids clang's
   "overriding the module target triple" warning on every build. *)
let with_host_triple clang ir =
  if find_substring ir "target triple" <> None then ir
  else
    match host_triple clang with
    | Some triple -> Printf.sprintf "target triple = \"%s\"\n%s" triple ir
    | None -> ir

(* Called after clang rejected generated IR: says so when the cause may be an old clang. *)
let explain_failure clang =
  match version clang with
  | Some v when not (supported v) ->
      prerr_endline
        (Printf.sprintf
           "opc: %s is too old for the LLVM IR that Opal emits (needs LLVM %d or newer, or Apple \
            clang %d or newer); use --clang to select a newer clang"
           v.text Opal_llvm_runtime.minimum_llvm_major Opal_llvm_runtime.minimum_apple_clang_major)
  | _ -> ()
