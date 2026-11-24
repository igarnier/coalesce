(* The agents page (#/agents, SPEC §10.2): what each agent principal is
   doing. Read-only. For each agent: its presence (its host's lease, §9.2),
   and its workstreams (§10.4): each task it holds at the top of a subtree
   of its own, with the sandbox's state, the open question, and the tasks in
   it with the work pushed. app.ml fetches the principals, the presence and
   every project's tasks (on the page, and after revisions of a project).
   Pure. *)

open Coalesce_core
open Coalesce_api

type t = {
  principals : V1.Principal.t list;
  tasks : (string * V1.Task_view.t list) list;  (** per project, in the order of the project list *)
}

let empty = { principals = []; tasks = [] }
let set_principals t principals = { t with principals }

let set_tasks t project views =
  let old = Option.value (List.assoc_opt project t.tasks) ~default:[] in
  let views = Common.merge_views old views in
  if List.mem_assoc project t.tasks then
    { t with tasks = List.map (fun (p, l) -> if p = project then (p, views) else (p, l)) t.tasks }
  else { t with tasks = t.tasks @ [ (project, views) ] }

(* ---------- Workstreams (as the agent host computes them) ---------- *)

let open_ (v : V1.Task_view.t) = not (Eff.is_terminal v.effective_status)

(** [agent]'s workstreams in one project: each open root (the topmost task,
    among a task and its ancestors, that is [agent]'s and open, reached
    through such tasks) with the tasks below it that are [agent]'s, the root
    first. *)
let workstreams agent (views : V1.Task_view.t list) =
  let by_id = List.fold_left (fun m (v : V1.Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty views in
  let mine (v : V1.Task_view.t) = Handle.equal v.task.owner agent in
  let rec root id =
    match Id.Map.find_opt id by_id with
    | Some { task = { parent = Some p; _ }; _ } -> (
        match Id.Map.find_opt p by_id with Some pv when mine pv && open_ pv -> root p | _ -> id)
    | _ -> id
  in
  let rec under r id =
    Id.equal id r
    || match Id.Map.find_opt id by_id with Some { task = { parent = Some p; _ }; _ } -> under r p | _ -> false
  in
  let roots =
    List.sort_uniq Id.compare
      (List.filter_map (fun (v : V1.Task_view.t) -> if mine v && open_ v then Some (root v.task.id) else None) views)
  in
  List.map
    (fun r ->
      let members = List.filter (fun (v : V1.Task_view.t) -> mine v && under r v.task.id) views in
      let root, rest = List.partition (fun (v : V1.Task_view.t) -> Id.equal v.task.id r) members in
      (r, root @ rest))
    roots

(* ---------- View ---------- *)

let field (v : V1.Task_view.t) k = Task.String_map.find_opt k v.task.fields

let presence_line (p : V1.Presence.t option) =
  match p with
  | Some p when p.online ->
      Dom.elt "span" ~a:[ Dom.class_ "presence online" ]
        [ Dom.text (Printf.sprintf "online: %s, since %s" p.host (Common.time p.since)) ]
  | Some p ->
      Dom.elt "span" ~a:[ Dom.class_ "presence offline" ]
        [ Dom.text (Printf.sprintf "offline since %s (last host: %s)" (Common.time p.last_seen) p.host) ]
  | None -> Dom.elt "span" ~a:[ Dom.class_ "presence unknown" ] [ Dom.text "no host since the server started" ]

let member project (v : V1.Task_view.t) =
  let t = v.task in
  let work =
    match field v Task.Host.export with
    | Some "none" -> [ Dom.txt_span ~a:[ Dom.class_ "export" ] "nothing to push" ]
    | Some "failed" -> [ Dom.txt_span ~a:[ Dom.class_ "export failed" ] "push failed" ]
    | Some sha -> [ Dom.txt_span ~a:[ Dom.class_ "export" ] (Printf.sprintf "pushed coalesce/%s@%s" (Id.to_string t.id) sha) ]
    | None -> []
  in
  Dom.elt "li" ~key:(Id.to_string t.id)
    ~a:[ Dom.class_ ("member " ^ Common.status_class v.effective_status) ]
    ([
       Common.link ~cls:"id" (Common.task_href project t.id) [ Dom.text (Id.to_string t.id) ];
       Common.link ~cls:"title" (Common.task_href project t.id) [ Dom.line t.title ];
       Common.status_badge v.effective_status;
       Common.waiting_badge v;
     ]
    @ work)

let workstream project (r, members) =
  match members with
  | [] -> Dom.text ""
  | (root : V1.Task_view.t) :: _ ->
      Dom.elt "li" ~key:(project ^ "/" ^ Id.to_string r)
        ~a:[ Dom.class_ "workstream" ]
        [
          Dom.div ~a:[ Dom.class_ "ws-head" ]
            [
              Dom.txt_span ~a:[ Dom.class_ "project" ] project;
              Common.link ~cls:"title" (Common.task_href project r) [ Dom.line root.task.title ];
              (match field root Task.Host.sandbox with
              | Some s -> Dom.txt_span ~a:[ Dom.class_ ("sandbox sandbox-" ^ s) ] ("sandbox: " ^ s)
              | None -> Dom.text "");
            ];
          Dom.elt "ul" ~a:[ Dom.class_ "members" ] (List.map (member project) members);
        ]

let agent_section t ~presence (p : V1.Principal.t) =
  let ws = List.concat_map (fun (project, views) -> List.map (fun w -> (project, w)) (workstreams p.handle views)) t.tasks in
  Dom.elt "section" ~key:(Handle.to_string p.handle)
    ~a:[ Dom.class_ "agent"; Dom.attr "data-handle" (Handle.to_string p.handle) ]
    [
      Dom.elt "h3"
        [
          Dom.text (Handle.to_string p.handle);
          (if p.display_name <> "" then Dom.txt_span ~a:[ Dom.class_ "muted" ] (" " ^ p.display_name) else Dom.text "");
          Dom.text " ";
          presence_line (List.find_opt (fun (x : V1.Presence.t) -> Handle.equal x.handle p.handle) presence);
        ];
      (match p.sponsor with
      | Some s -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text ("Sponsored by " ^ Handle.to_string s) ]
      | None -> Dom.text "");
      (match ws with
      | [] -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "No workstream." ]
      | ws -> Dom.elt "ul" ~a:[ Dom.class_ "workstreams" ] (List.map (fun (project, w) -> workstream project w) ws));
    ]

(** Agents only; those [me] sponsors first, then by handle. *)
let view ~me ~presence t =
  let agents = List.filter (fun (p : V1.Principal.t) -> p.kind = V1.Principal.Agent) t.principals in
  let mine (p : V1.Principal.t) = match p.sponsor with Some s -> Handle.equal s me | None -> false in
  let agents =
    List.stable_sort
      (fun (a : V1.Principal.t) (b : V1.Principal.t) ->
        match (mine a, mine b) with true, false -> -1 | false, true -> 1 | _ -> Handle.compare a.handle b.handle)
      agents
  in
  Dom.div
    [
      Dom.elt "h2" [ Dom.text "Agents" ];
      (match agents with
      | [] -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "No agent principal." ]
      | l -> Dom.div (List.map (agent_section t ~presence) l));
    ]
