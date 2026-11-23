(* Membership changes that reach into a project's store (SPEC §1.3): a
   principal leaving a project (removed, made a viewer, disabled), its
   open tasks reassigned or kept; and the registry's refusals as answers. *)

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

let leaving t (caller : Principal.t) (p : Registry.project) store ?reassign_to ?(keep_tasks = false) h =
  if not keep_tasks then can_leave t p store ?reassign_to h;
  let ctx = op_ctx t caller p in
  (match Store.leave store ~ctx ?reassign_to ~keep_tasks h with
  | Error e -> fail (store_error e)
  | Ok (pending, own) -> Publish.process t p (pending @ Option.to_list own));
  (* The project's reviewers left with the rest, in the same revision. *)
  Notifier.forget_project t.notifier ~project:p.id h

let keeps_an_admin t p h = Registry.keeps_an_admin t.registry p h

(* The registry's refusals (its integrity rules) as answers. *)
let registry_error : Registry.error -> Api_error.t = function
  | Principal_exists -> conflict ~reason:"already_exists" "principal exists"
  | No_such_principal -> Api_error.not_found "no such principal"
  | Profile_for_non_agent -> Api_error.bad_request ~field:"profile" "only agents have a profile"
  | No_such_profile name -> Api_error.bad_request ~field:"profile" ("no such profile " ^ name)
  | Profile_not_found -> Api_error.not_found "no such profile"
  | Profile_in_use users ->
      conflict ~reason:"in_use" ("the profile is in use by " ^ String.concat ", " (List.map Handle.to_string users))
  | Github_taken { login; by } ->
      conflict ~reason:"github_taken" (Printf.sprintf "GitHub login %s is already %s's" login (Handle.to_string by))
  | Last_admin -> conflict ~reason:"last_admin" "the project's last admin"
  | Project_exists pid -> conflict ~reason:"already_exists" ("project exists: " ^ pid)
  | Invalid_profile e -> Api_error.bad_request e

let or_fail = function Ok x -> x | Error e -> fail (registry_error e)

