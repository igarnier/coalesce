open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

let begun_earlier = " It was begun earlier and finished now: what the workspace held was not looked at again."

let record ~client ~project ~me ~root ~members ~collected ~lost =
  let host = C.As_host.of_client client in
  let failed what e = Format.asprintf "%s: %a" what C.pp_error e in
  let sessions =
    List.filter_map
      (fun (v : Task_view.t) ->
        if v.task.hosted.session = None || not (Handle.equal v.task.owner me) then None
        else
          match C.As_host.update_hosted host project v.task.id [ Hosted.Set_session None ] with
          | Ok _ -> None
          | Error e -> Some (failed ("the session of " ^ Id.to_string v.task.id ^ " could not be cleared") e))
      members
  in
  let mark = match collected with Some write when sessions = [] -> write () | _ -> Ok () in
  match (sessions, mark) with
  | _ :: _, _ when collected <> None -> sessions @ [ "so it isn't recorded as done: the next run of this command, or the host, does that" ]
  | _, Error e -> [ "the mark's Collected (" ^ e ^ "): the next run of this command, or the host, writes it" ]
  | _, Ok () -> (
      match
        C.As_host.post host project (Entry.Task root) Note
          (Printf.sprintf
             "**Reset** by whoever runs %s's agent host: this workstream's sandbox and its volumes are deleted, \
              the agent's session with them; the next sandbox starts from scratch.%s"
             (Handle.to_string me) lost)
      with
      | Ok _ -> sessions
      | Error e -> sessions @ [ failed ("the note on " ^ Id.to_string root ^ " could not be posted") e ])
