(* Warnings about unused or never reassigned bindings. *)
open Opal_ast
open Opal_semantic_context

let warn_unused (ctx : Opal_semantic_context.t) =
  let { warn; all_locals; loop_item_ids; _ } = ctx in
  List.iter
    (fun local ->
      if (not local.used) && not (String.length local.local_name > 0 && local.local_name.[0] = '_')
      then
        if Hashtbl.mem loop_item_ids local.local_id then
          warn ~code:"W0013" ~span:local.local_span
            (Printf.sprintf "for-loop item '%s' is never used; use '_' to discard it"
               local.local_name)
        else
          warn ~code:"W0001" ~span:local.local_span
            (Printf.sprintf "'%s' is never used" local.local_name);
      if local.local_kind = Mutable && (not local.assigned) && not local.is_parameter then
        warn ~code:"W0002" ~span:local.local_span
          (Printf.sprintf "var '%s' is never reassigned; consider val" local.local_name))
    !all_locals;
  ()
