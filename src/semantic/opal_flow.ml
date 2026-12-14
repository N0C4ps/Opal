type binding_kind = Val | Var

type event =
  | Declare of { id : int; kind : binding_kind; initialized : bool; span : Opal_span.t }
  | Read of { id : int; name : string; span : Opal_span.t }
  | Write of { id : int; name : string; span : Opal_span.t }

type block = { id : int; events : event list; successors : int list }
type graph = { entry : int; blocks : block list }
type issue = { code : string; message : string; span : Opal_span.t }

(* A bitset of possible path states: bit 0 = uninitialized, bit 1 = initialized,
   bit 2 = val already initialized more than once. Merges are set union, so the
   transfer functions form a finite monotone dataflow problem even with loops. *)
type state = (int, int) Hashtbl.t

let analyze graph =
  let errors = Hashtbl.create 16 in
  let add_error code id span message =
    let key = (code, id, span.Opal_span.file, span.start_pos.offset) in
    if not (Hashtbl.mem errors key) then Hashtbl.add errors key { code; message; span }
  in
  let blocks = Hashtbl.create (List.length graph.blocks) in
  let kinds = Hashtbl.create 16 in
  List.iter
    (fun block ->
      List.iter
        (function
          | Declare { id; kind; span; _ } -> (
              match Hashtbl.find_opt kinds id with
              | Some prior when prior <> kind ->
                  add_error "FL0013" id span "binding changes mutability in the flow graph"
              | Some _ ->
                  add_error "FL0014" id span
                    "binding id is declared more than once in the flow graph"
              | None -> Hashtbl.add kinds id kind)
          | _ -> ())
        block.events)
    graph.blocks;
  List.iter
    (fun block ->
      if Hashtbl.mem blocks block.id then
        add_error "FL0001" block.id
          (match block.events with
          | Declare { span; _ } :: _ | Read { span; _ } :: _ | Write { span; _ } :: _ -> span
          | [] -> Opal_span.point "<ir>" { offset = 0; line = 1; column = 1 })
          "duplicate block id in flow graph"
      else Hashtbl.add blocks block.id block)
    graph.blocks;
  if not (Hashtbl.mem blocks graph.entry) then
    add_error "FL0002" graph.entry
      (Opal_span.point "<ir>" { offset = 0; line = 1; column = 1 })
      "flow graph entry block does not exist";
  List.iter
    (fun block ->
      List.iter
        (fun successor ->
          if not (Hashtbl.mem blocks successor) then
            let span =
              match block.events with
              | Declare { span; _ } :: _ | Read { span; _ } :: _ | Write { span; _ } :: _ -> span
              | [] -> Opal_span.point "<ir>" { offset = 0; line = 1; column = 1 }
            in
            add_error "FL0003" block.id span
              (Printf.sprintf "flow graph edge targets missing block %d" successor))
        block.successors)
    graph.blocks;
  if Hashtbl.mem blocks graph.entry then begin
    let incoming : (int, state) Hashtbl.t = Hashtbl.create (List.length graph.blocks) in
    let empty = Hashtbl.create 8 in
    Hashtbl.add incoming graph.entry empty;
    let work = Queue.create () in
    Queue.add graph.entry work;
    while not (Queue.is_empty work) do
      let id = Queue.take work in
      let block = Hashtbl.find blocks id in
      let output = Hashtbl.copy (Hashtbl.find incoming id) in
      List.iter
        (function
          | Declare { id; kind = _; initialized; span = _ } ->
              Hashtbl.replace output id (if initialized then 2 else 1)
          | Read { id; name; span } ->
              let mask = Option.value ~default:1 (Hashtbl.find_opt output id) in
              if not (Hashtbl.mem kinds id) then
                add_error "FL0012" id span
                  (Printf.sprintf "read refers to unknown binding '%s'" name);
              if mask land 1 <> 0 then
                add_error "FL0010" id span
                  (Printf.sprintf "'%s' may be read before initialization on some path" name)
          | Write { id; name; span } ->
              let mask = Option.value ~default:1 (Hashtbl.find_opt output id) in
              let is_val = Hashtbl.find_opt kinds id = Some Val in
              if not (Hashtbl.mem kinds id) then
                add_error "FL0012" id span
                  (Printf.sprintf "assignment refers to unknown binding '%s'" name);
              if is_val && mask land (2 lor 4) <> 0 then
                add_error "FL0011" id span
                  (Printf.sprintf "val '%s' may be initialized more than once on a path" name);
              let next =
                if is_val then
                  (if mask land 1 <> 0 then 2 else 0) lor if mask land (2 lor 4) <> 0 then 4 else 0
                else 2
              in
              Hashtbl.replace output id (if next = 0 then 2 else next))
        block.events;
      List.iter
        (fun successor ->
          if Hashtbl.mem blocks successor then
            let dest =
              match Hashtbl.find_opt incoming successor with
              | Some existing -> Some existing
              | None ->
                  let state = Hashtbl.copy output in
                  Hashtbl.add incoming successor state;
                  None
            in
            match dest with
            | None -> Queue.add successor work
            | Some dest ->
                let changed = ref false in
                Hashtbl.iter
                  (fun variable _ ->
                    let old = Option.value ~default:1 (Hashtbl.find_opt dest variable) in
                    let incoming_mask =
                      Option.value ~default:1 (Hashtbl.find_opt output variable)
                    in
                    let merged = old lor incoming_mask in
                    if merged <> old then (
                      Hashtbl.replace dest variable merged;
                      changed := true))
                  kinds;
                if !changed then Queue.add successor work)
        block.successors
    done
  end;
  Hashtbl.fold (fun _ issue all -> issue :: all) errors []
  |> List.sort (fun a b ->
      let c = Int.compare a.span.start_pos.offset b.span.start_pos.offset in
      if c <> 0 then c else String.compare a.code b.code)
