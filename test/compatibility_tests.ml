let read path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let write path contents =
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> output_string oc contents)

let require condition message = if not condition then failwith message

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec loop i = i + n <= h && (String.sub haystack i n = needle || loop (i + 1)) in
  loop 0

let status_code = function
  | Unix.WEXITED code -> code
  | Unix.WSIGNALED signal | Unix.WSTOPPED signal -> 128 + signal

let run argv =
  let output = Filename.temp_file "opal-compatibility-" ".log" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove output with _ -> ())
    (fun () ->
      let fd = Unix.openfile output [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
      let pid = Unix.create_process argv.(0) argv Unix.stdin fd fd in
      Unix.close fd;
      let _, status = Unix.waitpid [] pid in
      (status_code status, read output))

let command_output argv =
  let code, output = run argv in
  require (code = 0) (String.concat " " (Array.to_list argv) ^ " failed: " ^ output);
  String.trim output

let tool name =
  let code, _ = run [| "sh"; "-c"; "command -v \"$1\" >/dev/null"; "sh"; name |] in
  require (code = 0) ("required compatibility tool is missing: " ^ name)

let with_workspace f =
  let root = Filename.temp_file "opal-compat-" "" in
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
    (fun () -> f root)

let source_for path expected =
  write path
    (Printf.sprintf
       "fn signed_min(): i8 { return -128 }\n\
        fn wide(): u128 { return 0xFFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF }\n\
        fn pointer_sized(value: usize): usize { return value }\n\
        fn signed_pointer_sized(value: isize): isize { return value }\n\
        fn float32(): f32 { return 0x1.fp3 }\n\
        fn float64(): f64 { return 3.141592653589793 }\n\
        fn nan_value(): f64 { return f64.NAN }\n\
        fn infinity_value(): f32 { return f32.INFINITY }\n\
        fn enabled(): bool { return true }\n\
        fn rocket(): char { return '\\u{1F680}' }\n\
        fn! no_value(): void { return }\n\
        fn! consume_unit(unit: void): void { return }\n\
        fn add_one(value: u8): u8 { return value + 1 }\n\
        fn next(mut count: i32): i32 { count += 1 return count }\n\
        fn combine(left: i32, right: i32): i32 { return left * 10 + right }\n\
        fn touch(mut value: i32): void { value += 1 return }\n\
        fn loop_sum(): i32 { var total = 0 @outer for item in 0..10 { while item == 2 { continue \
        @outer } total += item } return total }\n\
        fn nested_probe(): bool { const OFFSET: u8 = 40 fn add_offset(value: u8): u8 { return \
        value + OFFSET } return add_offset(2) == 42 }\n\
        fn conversion_probe(): bool { val signed: i16 = -129 val wide = signed to i32 val wrapped \
        = signed wrap to u8 val clamped = signed saturate to u8 val raw = (1.0 to f32) bits to u32 \
        val restored = raw bits to f32 val infinity = f64.INFINITY saturate to i32 var sequence: \
        i32 = 0 val order = combine(next(mut sequence), next(mut sequence)) var changed: i32 = 0 \
        touch(mut changed) return wide == -129 and wrapped == 127 and clamped == 0 and restored == \
        1.0 and infinity == 2147483647 and order == 12 and sequence == 2 and changed == 1 }\n\
        fn quotient(left: i32): i32 { return left / 5 }\n\
        fn remainder(left: i32): i32 { return left %% 8 }\n\
        fn unsigned_quotient(left: u32): u32 { return left / 2 }\n\
        fn arithmetic_probe(): bool { var total: i32 = 85 total /= 5 total %%= 5 return \
        quotient(-85) == -17 and remainder(85) == 5 and unsigned_quotient(85) == 42 and total == 2 \
        }\n\
        fn split(value: i32): (i32, i32) { return (value / 5, value %% 5) }\n\
        fn swap_pair(mut pair: (i32, i32)) { (pair.0, pair.1) = (pair.1, pair.0) }\n\
        fn bump(mut value: i32) { value += 1 }\n\
        fn tuple_probe(): bool { val (quotient, remainder) = split(17) var pair = (quotient, \
        remainder) swap_pair(mut pair) bump(mut pair.0) var nested = ((1, 2), (true, 7)) \
        nested.1.1 += 1 var total = (0, 0) for item in 1..=4 { total.0 += item total.1 += 1 } val \
        chosen = if pair.0 >= pair.1 { give (pair.0, pair.1) } else { give (0, 0) } return \
        quotient == 3 and remainder == 2 and pair == (3, 3) and nested == ((1, 2), (true, 8)) and \
        total == (10, 4) and chosen == (3, 3) }\n\
        fn fill(mut cells: [4]i32, base: i32) { for i in 0..cells.len { cells[i] = base + (i wrap \
        to i32) } }\n\
        fn doubled(values: [4]i32): [4]i32 { var result: [4]i32 = [0 repeat 4] for i in \
        0..values.len { result[i] = values[i] * 2 } return result }\n\
        const PRIMES: [5]u8 = [2, 3, 5, 7, 11]\n\
        fn array_probe(): bool { var cells: [4]i32 = [0 repeat 4] fill(mut cells, 10) var grid = \
        [[0 repeat 3] repeat 2] grid[1][2] = 7 grid[0][0] += 5 var sum: u8 = 0 for prime in PRIMES \
        { sum += prime } var seen = 0 for row in grid { for cell in row { seen += cell } } val \
        copy = cells cells[0] = 99 return cells[3] == 13 and doubled(cells)[1] == 22 and grid == \
        [[5, 0, 0], [0, 0, 7]] and sum == 28 and seen == 12 and copy[0] == 10 and cells.len == 4 \
        and PRIMES[4] == 11 }\n\
        fn zero(d: mut []i32) { for i in 0..d.len { d[i] = 0 } }\n\
        fn total(d: []i32): i32 { var t = 0 for x in d { t += x } return t }\n\
        fn tail(d: []i32): []i32 { return d[1..] }\n\
        const SLICE_TABLE: []u8 = [4, 5, 6][..]\n\
        fn table_tail(): []u8 { return SLICE_TABLE[1..] }\n\
        const GRID_TABLE: [][2]u8 = [[1, 2], [3, 4], [5, 6]][..]\n\
        fn grid_tail(): [][2]u8 { return GRID_TABLE[1..] }\n\
        fn flow_pick(a: []i32): []i32 { val spare = [9, 9] var s = spare[..] s = a[1..] return s }\n\
        fn slice_probe(): bool { var v: [5]i32 = [1, 2, 3, 4, 5] zero(mut v[..2]) val edit = mut \
        v[3..] edit[0] += 10 val whole = v[..] val mid = whole[1..=3] val rest = tail(whole) var \
        cursor = whole cursor = cursor[2..] return total(whole) == 22 and total(mid) == 17 and \
        rest.len == 4 and cursor[0] == 3 and v[3] == 14 and whole[2..2].len == 0 and whole[..2] == \
        v[..2] and table_tail()[1] == 6 and table_tail().len == 2 and grid_tail()[1][0] == 5 and \
        flow_pick(whole)[0] == 0 }\n\
        fn bump_view(v: mut view i32) { v.* += 1 }\n\
        fn read_view(v: view i32): i32 { return v.* }\n\
        fn cell(mut t: (i32, u8)): mut view i32 { return mut view t.0 }\n\
        const VIEW_K: i32 = 7\n\
        fn field_probe(): bool { var q: (i32, i32) = (1, 2) val low = mut view q.0 q.1 = 5 low.* = \
        3 return q.0 == 3 and q.1 == 5 }\n\
        fn defer_push(mut log: i32, digit: i32) { log = log * 10 + digit }\n\
        fn defer_work(mut log: i32, early: bool): i32 { defer defer_push(mut log, 1) defer { \
        defer_push(mut log, 2) defer_push(mut log, 3) } if early { return 100 } defer_push(mut \
        log, 9) return 200 }\n\
        fn defer_probe(): bool { var a: i32 = 0 var b: i32 = 0 var c: i32 = 0 val first = \
        defer_work(mut a, true) val second = defer_work(mut b, false) for i in 0..3 { defer \
        defer_push(mut c, 7) if i == 1 { continue } defer_push(mut c, i) } return first == 100 and \
        second == 200 and a == 231 and b == 9231 and c == 7727 }\n\
        fn take_view(move v: mut view i32) { v.* += 1 }\n\
        fn rebind(move v: mut view i32, other: mut view i32) { v.* += 1 v = mut view other.* v.* \
        += 10 }\n\
        fn move_probe(): bool { var x: i32 = 1 val a = mut view x val b = move a take_view(move b) \
        var y: i32 = 5 var c = mut view x c = mut view y take_view(move c) c = mut view x \
        take_view(move c) var p: i32 = 1 var q: i32 = 2 val pv = mut view p val qv = mut view q \
        rebind(move pv, qv) return x == 3 and y == 6 and p == 2 and q == 12 }\n\
        fn! region_fill(mut reg: Region, n: usize): mut []i32 in reg { return alloc_slice(mut reg, \
        n, 3) }\n\
        fn! region_probe(): bool { var memory: [512]u8 = [0 repeat 512] var reg = \
        new_region_from_buffer(mut memory[..]) val cell = alloc(mut reg, 5) cell.* += 1 val xs = \
        region_fill(mut reg, 10) xs[9] = 4 val ok = cell.* == 6 and xs.len == 10 and xs[0] + xs[9] \
        == 7 reset_region(mut reg) val again = alloc(mut reg, (1, 2)) val fine = again.*.1 == 2 \
        free_region(move reg) return ok and fine }\n\
        fn depth(n: u32): u32 { if n == 0 { return 0 } return depth(n - 1) + 1 }\n\
        fn view_probe(): bool { var x: i32 = 1 var pair: (i32, u8) = (2, 3) var grid: [2]u8 = [4, \
        5] val m = mut view x bump_view(m) m.* += 10 val c = cell(mut pair) c.* = 20 val g = mut \
        view grid g.*[1] = 9 val k = view VIEW_K return read_view(view x) == 12 and pair.0 == 20 \
        and grid[1] == 9 and k.* == 7 and field_probe() }\n\
        const LOOP_CHECK: bool = loop_sum() == 43\n\
        fn! main(): u8 { consume_unit(no_value()) val found = loop { if LOOP_CHECK { break give \
        true } break give false } if found and conversion_probe() and arithmetic_probe() and \
        tuple_probe() and array_probe() and slice_probe() and view_probe() and move_probe() and \
        defer_probe() and region_probe() and depth(40) == 40 and nested_probe() { var output: u8 = \
        0 while output < %d { output += 1 } return output } return 1 }\n"
       expected)

let test_binaries opc root source target inspect =
  List.iter
    (fun expected ->
      source_for source expected;
      let binary = Filename.concat root (Printf.sprintf "opal-%d" expected) in
      let args = [ opc; "build"; "-O2"; "-o"; binary; source ] in
      let args =
        if target = "host" then args
        else [ opc; "build"; "--target=" ^ target; "-O2"; "-o"; binary; source ]
      in
      let code, detail = run (Array.of_list args) in
      require (code = 0 && Sys.file_exists binary) ("opc build failed: " ^ detail);
      inspect binary;
      let actual, detail = run [| binary |] in
      require (actual = expected)
        (Printf.sprintf "expected exit code %d, got %d: %s" expected actual detail))
    [ 0; 42; 255 ]

let test_baremetal opc source target =
  List.iter
    (fun expected ->
      source_for source expected;
      let code, detail = run [| opc; "run"; "--target=" ^ target; source |] in
      require (code = expected)
        (Printf.sprintf "%s: expected exit code %d, got %d: %s" target expected code detail))
    [ 0; 42; 255 ]

(* Runs the runtime-support program, which needs the compiler support routines of each target
   (soft-float, wide division, 128-bit conversions). It is built without optimization so that
   clang cannot fold the operations away, and every helper is effectful for the same reason. *)
let test_runtime_support opc target =
  let source = "test/runtime/runtime_support.op" in
  require (Sys.file_exists source) ("missing " ^ source ^ " (run from the repository root)");
  List.iter
    (fun optimization ->
      let code, detail = run [| opc; "run"; optimization; "--target=" ^ target; source |] in
      require (code = 42)
        (Printf.sprintf "%s runtime support at %s: expected exit code 42, got %d: %s" target
           optimization code detail))
    [ "-O0"; "-O2" ]

(* Reads one register of a device that every QEMU machine of the target has, with a value that
   never changes: the PL011 peripheral id on the ARM virt boards, the 16550 line status on the
   RISC-V virt boards (transmitter idle) and the HPET revision on the x86 PC. *)
let test_hardware opc root target =
  let address, width, expected =
    match target with
    | "armv7-qemu-virt" | "aarch64-qemu-virt" -> ("0x09000FE0", "u32", 0x11)
    | "riscv32-qemu-virt" | "riscv64-qemu-virt" -> ("0x10000005", "u8", 0x60)
    | _ -> ("0xFED00000", "u32", 1)
  in
  let source = Filename.concat root "hardware.op" in
  write source
    (Printf.sprintf
       "fn! main(): u8 { val reg: mmio %s = mmio_map(%s) memory_fence() return mmio_read(reg) wrap \
        to u8 }\n"
       width address);
  let code, detail = run [| opc; "run"; "--target=" ^ target; source |] in
  require (code = expected)
    (Printf.sprintf "%s MMIO register read: expected %d, got %d: %s" target expected code detail);
  (* x86 only: select CMOS register D through port 0x70 and read it back from port 0x71; its
     top bit ("battery good") is always set. *)
  if target = "x86-qemu-multiboot" || target = "x86_64-qemu-uefi" then begin
    let ports = Filename.concat root "ports.op" in
    write ports
      "fn! main(): u8 { val select: u8 = 0x0D arch.x86.port_out(0x70, select) val status: u8 = \
       arch.x86.port_in(0x71) return status }\n";
    let code, detail = run [| opc; "run"; "--target=" ^ target; ports |] in
    require (code = 0x80)
      (Printf.sprintf "%s port I/O: expected 128, got %d: %s" target code detail)
  end

(* The strings example needs no host: literals in read-only data, slicing, UTF-8 iteration and a
   concatenation into a region built over a stack buffer. *)
let test_example opc target name =
  let source = "examples/" ^ name ^ ".op" in
  require (Sys.file_exists source) ("missing " ^ source ^ " (run from the repository root)");
  let code, detail = run [| opc; "run"; "--target=" ^ target; source |] in
  require (code = 42) (Printf.sprintf "%s %s: expected 42, got %d: %s" target name code detail)

let test_strings opc target = test_example opc target "strings"

let test_structs opc target =
  test_example opc target "structs";
  test_example opc target "methods";
  test_example opc target "destructuring";
  test_example opc target "enums"

let test_macos_x86_64_build opc root source output_dir =
  tool "clang";
  tool "file";
  require
    (not (Sys.file_exists output_dir))
    ("cross-build output directory already exists: " ^ output_dir);
  Unix.mkdir output_dir 0o755;
  let wrapper = Filename.concat root "clang-x86_64.sh" in
  write wrapper "#!/bin/sh\nexec clang -arch x86_64 \"$@\"\n";
  Unix.chmod wrapper 0o700;
  List.iter
    (fun expected ->
      source_for source expected;
      let binary = Filename.concat output_dir (Printf.sprintf "opal-%d" expected) in
      let code, detail = run [| opc; "build"; "--clang"; wrapper; "-O2"; "-o"; binary; source |] in
      require (code = 0 && Sys.file_exists binary) ("macOS x86_64 cross-link failed: " ^ detail);
      let description = command_output [| "file"; binary |] in
      require
        (contains description "Mach-O" && contains description "x86_64")
        ("expected x86_64 Mach-O executable, got: " ^ description))
    [ 0; 42; 255 ]

let test_windows opc root source =
  tool "clang";
  tool "wine";
  tool "x86_64-w64-mingw32-gcc";
  let gcc = "x86_64-w64-mingw32-gcc" in
  let sysroot = command_output [| gcc; "-print-sysroot" |] in
  let mingw_lib = Filename.dirname (command_output [| gcc; "-print-file-name=libmingw32.a" |]) in
  let gcc_lib = Filename.dirname (command_output [| gcc; "-print-file-name=libgcc.a" |]) in
  let sysroot =
    let mingw = Filename.concat sysroot "mingw" in
    if Sys.file_exists (Filename.concat mingw "lib") then mingw else sysroot
  in
  let quote s = "'" ^ String.concat "'\\''" (String.split_on_char '\'' s) ^ "'" in
  let wrapper = Filename.concat root "clang-windows.sh" in
  write wrapper
    ("#!/bin/sh\nexec clang --no-default-config --target=x86_64-w64-windows-gnu --sysroot="
   ^ quote sysroot ^ " -fuse-ld=lld -L" ^ quote mingw_lib ^ " -L" ^ quote gcc_lib
   ^ " -Wno-override-module \"$@\"\n");
  Unix.chmod wrapper 0o700;
  let wine_prefix = Filename.concat root "wine-prefix" in
  let run_wine binary =
    let stdout = Filename.concat root "wine.stdout"
    and stderr = Filename.concat root "wine.stderr" in
    let out_fd = Unix.openfile stdout [ Unix.O_CREAT; Unix.O_TRUNC; Unix.O_WRONLY ] 0o600 in
    let err_fd = Unix.openfile stderr [ Unix.O_CREAT; Unix.O_TRUNC; Unix.O_WRONLY ] 0o600 in
    let env =
      Unix.environment () |> Array.to_list
      |> List.filter (fun x ->
          not
            (String.starts_with ~prefix:"WINEPREFIX=" x || String.starts_with ~prefix:"WINEDEBUG=" x))
      |> fun xs -> Array.of_list (("WINEPREFIX=" ^ wine_prefix) :: "WINEDEBUG=-all" :: xs)
    in
    let pid = Unix.create_process_env "wine" [| "wine"; binary |] env Unix.stdin out_fd err_fd in
    Unix.close out_fd;
    Unix.close err_fd;
    let _, status = Unix.waitpid [] pid in
    (status_code status, read stdout, read stderr)
  in
  List.iter
    (fun expected ->
      source_for source expected;
      let binary = Filename.concat root (Printf.sprintf "windows-%d.exe" expected) in
      let code, detail = run [| opc; "build"; "--clang"; wrapper; "-O2"; "-o"; binary; source |] in
      require
        (code = 0 && Sys.file_exists binary)
        (Printf.sprintf "Windows link failed (opc exit %d): %s" code detail);
      let file = command_output [| "file"; binary |] in
      require (contains file "PE32") ("expected a PE/COFF executable, got: " ^ file);
      let actual, _, err = run_wine binary in
      require (actual = expected)
        (Printf.sprintf "Wine: expected exit code %d, got %d: %s" expected actual err))
    [ 0; 42; 255 ];
  write source "fn! main() { debug_print(\"windows = {}\\n\", 42) return 0 }\n";
  let binary = Filename.concat root "windows-debug-print.exe" in
  let code, detail = run [| opc; "build"; "--clang"; wrapper; "-O2"; "-o"; binary; source |] in
  require (code = 0 && Sys.file_exists binary) ("Windows debug_print link failed: " ^ detail);
  let code, output, err = run_wine binary in
  require
    (code = 0 && (output = "windows = 42\n" || output = "windows = 42\r\n"))
    ("Windows debug_print output mismatch: " ^ output ^ err)

let main () =
  if Array.length Sys.argv < 3 then
    failwith "usage: compatibility_tests PROFILE OPC [TARGET_OR_ARCH]";
  let profile = Sys.argv.(1) and opc = Sys.argv.(2) in
  let arg n = if Array.length Sys.argv > n then Sys.argv.(n) else "" in
  require (Sys.file_exists opc) ("opc executable not found: " ^ opc);
  with_workspace (fun root ->
      let source = Filename.concat root "program.op" in
      match profile with
      | "linux" ->
          tool "file";
          test_binaries opc root source "host" (fun binary ->
              let file = command_output [| "file"; binary |] in
              require (contains file "ELF") ("expected ELF executable, got: " ^ file));
          test_windows opc root source;
          print_endline "Linux ELF and Windows PE/COFF via Wine passed"
      | "macos" | "macos-arch" ->
          let expected_arch = if profile = "macos-arch" then arg 3 else "" in
          (if expected_arch <> "" then
             let actual = command_output [| "uname"; "-m" |] in
             let actual = if actual = "aarch64" then "arm64" else actual in
             require (actual = expected_arch)
               (Printf.sprintf "expected architecture %s, got %s" expected_arch actual));
          test_binaries opc root source "host" (fun binary ->
              let file = command_output [| "file"; binary |] in
              require (contains file "Mach-O") ("expected Mach-O executable, got: " ^ file));
          print_endline "macOS Mach-O execution passed"
      | "macos-x86_64-build" ->
          let output_dir = arg 3 in
          require (output_dir <> "") "macos-x86_64-build profile requires an output directory";
          test_macos_x86_64_build opc root source output_dir;
          print_endline "macOS x86_64 Mach-O cross-build passed"
      | "baremetal" ->
          let target = arg 3 in
          require (target <> "") "baremetal profile requires a target";
          test_baremetal opc source target;
          test_runtime_support opc target;
          test_hardware opc root target;
          test_strings opc target;
          test_structs opc target;
          print_endline (target ^ " QEMU execution passed")
      | _ -> failwith ("unknown compatibility profile: " ^ profile))

let () =
  try main ()
  with Failure message ->
    prerr_endline ("compatibility test failed: " ^ message);
    exit 1
