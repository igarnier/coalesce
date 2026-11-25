(* Membership changes that reach into a project's store (SPEC §1.3): a
   principal leaving a project (removed, made a viewer, disabled), its
   open tasks reassigned or kept; and the admin a project keeps. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1
open Api_http
open Server_state

(* [h] may no longer work on project [p] (SPEC §1.3: removed, made a
   viewer, disabled): its open tasks to [reassign_to] (else Holds_tasks),
   no longer a watcher or reviewer, its questions back to their askers
   (Store.leave); out of the project's reviewers; that project's
   notifications dropped from its inbox. *)
(* The open tasks [h] owns in a store's current state. *)
let open_owned store h =
  let st = (Store.snapshot store).state in
  List.filter_map
    (fun ((id : Id.t), (x : Task.t)) -> if Handle.equal x.owner h && not (Eff.is_terminal (State.eff st id)) then Some id else None)
    (Id.Map.bindings (State.tasks st))

(* Whether [h] can leave [p] now, and with [reassign_to] taking its open
   tasks: the checks [leaving] makes, made first (so that disabling, over
   several projects, never stops half-way: 84jyqfmf §1.7). *)
let can_leave t (p : Registry.project) store ?reassign_to h =
  (match Store.problems (Store.snapshot store) with
  | [] -> ()
  | ps -> fail (Api_error.make 423 "read_only" ~details:[ ("project", J.string p.id); ("problems", J.list J.string ps) ] ("project " ^ p.id ^ " is read-only")));
  match (open_owned store h, reassign_to) with
  | [], _ -> ()
  | ids, None -> fail (store_error (Store.Holds_tasks (h, ids)))
  | _, Some k ->
      if Handle.equal k h || not (Registry.is_member t.registry p k) then
        fail
          (Api_error.bad_request ~field:"reassign_to"
             (Printf.sprintf "%s cannot take %s's tasks in %s: not a member there, other than the one leaving"
                (Handle.to_string k) (Handle.to_string h) p.id))

let leaving t (caller : Caller.t) (p : Registry.project) store ?reassign_to ?(keep_tasks = false) h =
  if not keep_tasks then can_leave t p store ?reassign_to h;
  (* Leaving changes no host field by a patch (its tasks' owners change,
     which drops them): no mark needed or given. *)
  let ctx = op_ctx t ~kind:(match Caller.kind caller with Principal.Human -> Human | Principal.Agent -> Agent { via_host = false }) (Caller.handle caller) p in
  (match Store.leave store ~ctx ?reassign_to ~keep_tasks h with
  | Error e -> fail (store_error e)
  | Ok (pending, own) -> Publish.process t p (pending @ Option.to_list own));
  (* The project's reviewers left with the rest, in the same revision. *)
  Notifier.forget_project t.notifier ~project:p.id h

let keeps_an_admin t p h = Registry.keeps_an_admin t.registry p h
