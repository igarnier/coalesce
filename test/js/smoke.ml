open Coalesce_core

let h = Handle.of_string_exn
let id = Id.of_string_exn
let now = Timestamp.of_string_exn "2026-11-11T12:00:00Z"
let ctx = { Op.actor = h "ilias"; now; is_member = (fun _ -> true); kind = Human }

let apply st op =
  match Op.apply ctx st op with
  | Ok (st, _) -> st
  | Error e -> failwith (Format.asprintf "%a" Op.pp_error e)

let () =
  let a = id "aaaaaaaa" and b = id "bbbbbbbb" and p = id "pppppppp" in
  let st =
    List.fold_left apply State.empty
      [
        Op.Create { id = p; task = Op.create ~title:"Parent" ~description:"p" () };
        Op.Create { id = a; task = Op.create ~title:"A" ~description:"a" ~parent:p () };
        Op.Create
          { id = b; task = Op.create ~title:"B" ~description:"b" ~owner:(h "bob") ~depends_on:(Id.Set.singleton p) () };
      ]
  in
  let st' = apply st (Op.Complete { task = a; force = false; reason = None }) in
  let events = Event.diff ~actor:(Some (h "ilias")) st st' in
  let got = List.sort compare (List.map (fun (e : Event.t) -> Event.kind_name e.kind) events) in
  let rejected =
    match Op.apply ctx st (Op.Dep_add { dependent = p; prereq = b }) with
    | Error (Op.Invariant _) -> true
    | _ -> false
  in
  let task = State.get st' a in
  let roundtrip =
    match Coalesce_format.Task_file.parse ~id:a (Coalesce_format.Task_file.print task) with
    | Ok t -> Task.equal t task
    | Error _ -> false
  in
  let api_roundtrip =
    let open Coalesce_api in
    let v = V1.Task_view.of_state st' ~etag:"e" a in
    match J.decode V1.Task_view.of_json (J.to_string (V1.Task_view.to_json v)) with
    | Ok v' -> Task.equal v'.task task && v'.effective_status = Eff.Done
    | Error _ -> false
  in
  if
    (not api_roundtrip)
    || State.eff st' p <> Eff.Done
    || got <> [ "prereq_done"; "task_ready" ]
    || (not rejected) || not roundtrip
  then begin
    prerr_endline ("JS smoke test failed: " ^ String.concat "," got);
    exit 1
  end
