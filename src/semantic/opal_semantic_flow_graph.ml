(* Builds the control-flow graph used by the definite-assignment analysis. *)
open Opal_semantic_context

let build (events : flow_event list) : Opal_flow.graph =
  let nodes = Hashtbl.create 16 and block_id = ref 0 in
  let new_node () =
    let id = !block_id in
    incr block_id;
    let events = ref [] and successors = ref [] in
    Hashtbl.add nodes id (events, successors);
    id
  in
  let entry = new_node () in
  let rec compile_sequence loops sequence start =
    let current = ref start and active = ref true in
    List.iter
      (function
        | Flow_event event when !active ->
            let events, _ = Hashtbl.find nodes !current in
            events := event :: !events
        | Flow_terminate when !active -> active := false
        | Flow_branches branches when !active ->
            let merge = new_node () in
            let entries = List.map (fun _ -> new_node ()) branches in
            let _, successors = Hashtbl.find nodes !current in
            successors := entries;
            List.iter2
              (fun branch branch_entry ->
                let exit, falls_through = compile_sequence loops branch branch_entry in
                if falls_through then
                  let _, next = Hashtbl.find nodes exit in
                  next := [ merge ])
              branches entries;
            current := merge
        | Flow_loop (loop_id, can_skip, can_repeat, body_reachable, body) when !active ->
            let header = new_node () and body_entry = new_node () and after = new_node () in
            let _, successors = Hashtbl.find nodes !current in
            successors := [ header ];
            let _, header_successors = Hashtbl.find nodes header in
            if not body_reachable then header_successors := [ after ]
            else header_successors := if can_skip then [ body_entry; after ] else [ body_entry ];
            let body_exit, body_falls =
              compile_sequence ((loop_id, header, after) :: loops) body body_entry
            in
            if body_falls then begin
              let _, body_successors = Hashtbl.find nodes body_exit in
              body_successors := if can_repeat then [ header ] else [ after ]
            end;
            current := after
        | Flow_break loop_id when !active ->
            (match List.find_opt (fun (id, _, _) -> id = loop_id) loops with
            | Some (_, _, after) ->
                let _, successors = Hashtbl.find nodes !current in
                successors := [ after ]
            | None -> ());
            active := false
        | Flow_continue loop_id when !active ->
            (match List.find_opt (fun (id, _, _) -> id = loop_id) loops with
            | Some (_, header, _) ->
                let _, successors = Hashtbl.find nodes !current in
                successors := [ header ]
            | None -> ());
            active := false
        | _ -> ())
      sequence;
    (!current, !active)
  in
  ignore (compile_sequence [] events entry);
  let blocks =
    Hashtbl.fold
      (fun id (events, successors) acc ->
        { Opal_flow.id; events = List.rev !events; successors = !successors } :: acc)
      nodes []
  in
  let graph = { Opal_flow.entry; blocks } in
  graph
