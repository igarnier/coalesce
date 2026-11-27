(* Every operation coalesce offers (SPEC §4, §10.2), as one record type
   with a field per operation. Each surface (the CLI, the web UI, the MCP
   toolset) builds a value of ['impl offer t] saying, for every operation,
   how it offers it, which other entry covers it, or why it doesn't: a
   surface that forgets an operation does not compile, and a new operation
   here breaks every surface until it decides (task 24k5vpe0). *)

type 'impl offer =
  | Offered of 'impl  (** how this surface offers it *)
  | Via of string  (** covered by another of its entries (named, e.g. "task_edit") *)
  | Withheld of string  (** deliberately not offered: why *)

type 'o t = {
  (* Tasks *)
  task_create : 'o;  (** O1, as a root or a subtask *)
  task_edit : 'o;  (** O2: title, description, priority, labels, due, acceptance *)
  task_links : 'o;  (** O2: links *)
  task_fields : 'o;  (** O2: custom fields (set, unset) *)
  task_watchers : 'o;  (** O2: watchers, watching oneself included *)
  task_move : 'o;  (** O3 *)
  dep_add : 'o;  (** O4 *)
  dep_rm : 'o;  (** O4 *)
  task_start : 'o;  (** O5 *)
  task_claim : 'o;  (** O5b *)
  task_release : 'o;  (** O5c *)
  task_take : 'o;  (** O6, to oneself *)
  task_assign : 'o;  (** O6, to anyone *)
  task_complete : 'o;  (** O7, forced included; with reviewers, submitting for review *)
  task_review : 'o;  (** O13: a reviewer's verdict, approve or request changes *)
  task_reopen : 'o;  (** O8 *)
  task_cancel : 'o;  (** O9 *)
  task_delete : 'o;  (** O10 *)
  task_give_up : 'o;  (** O15: a person gives the host's work on a task up *)
  task_lift : 'o;  (** O16: a refusal of the host's work lifted *)
  task_read : 'o;  (** a task, its context and its timeline *)
  task_list : 'o;  (** the project's tasks, filtered *)
  (* Entries (O11) *)
  post : 'o;  (** note, decision, message, handoff on a task *)
  ask : 'o;  (** a question, with choices *)
  resolve : 'o;  (** answering or closing a question *)
  project_log_read : 'o;  (** the project's own entries *)
  project_log_post : 'o;
  (* Artifacts (O12) *)
  artifact_put : 'o;
  artifact_get : 'o;
  artifact_list : 'o;
  artifact_rm : 'o;
  (* Projects *)
  project_create : 'o;
  project_read : 'o;  (** the projects, one's settings *)
  project_settings : 'o;  (** name, repository, branch *)
  members_read : 'o;
  member_set : 'o;  (** add, or change the role *)
  member_rm : 'o;
  (* The registry *)
  principals_read : 'o;
  principal_add : 'o;
  principal_edit : 'o;  (** an agent's profile *)
  principal_disable : 'o;  (** disabling (leaving every project) or enabling a principal *)
  tokens_read : 'o;
  token_create : 'o;
  token_revoke : 'o;
  password_set : 'o;
  profiles_read : 'o;
  profile_set : 'o;
  profile_rm : 'o;
  (* Oneself *)
  whoami : 'o;
  inbox_read : 'o;
  inbox_ack : 'o;
  waiting_read : 'o;  (** the questions waiting on someone *)
  ready_read : 'o;  (** one's ready tasks *)
  presence_read : 'o;  (** which agent hosts are online *)
}

(** Every operation, named. Destructures every field (no [_]), so that a
    field added above and not here fails to compile (warning 9). *)
let to_list
    {
      task_create;
      task_edit;
      task_links;
      task_fields;
      task_watchers;
      task_move;
      dep_add;
      dep_rm;
      task_start;
      task_claim;
      task_release;
      task_take;
      task_assign;
      task_complete;
      task_review;
      task_reopen;
      task_cancel;
      task_delete;
      task_give_up;
      task_lift;
      task_read;
      task_list;
      post;
      ask;
      resolve;
      project_log_read;
      project_log_post;
      artifact_put;
      artifact_get;
      artifact_list;
      artifact_rm;
      project_create;
      project_read;
      project_settings;
      members_read;
      member_set;
      member_rm;
      principals_read;
      principal_add;
      principal_edit;
      principal_disable;
      tokens_read;
      token_create;
      token_revoke;
      password_set;
      profiles_read;
      profile_set;
      profile_rm;
      whoami;
      inbox_read;
      inbox_ack;
      waiting_read;
      ready_read;
      presence_read;
    } =
  [
    ("task_create", task_create);
    ("task_edit", task_edit);
    ("task_links", task_links);
    ("task_fields", task_fields);
    ("task_watchers", task_watchers);
    ("task_move", task_move);
    ("dep_add", dep_add);
    ("dep_rm", dep_rm);
    ("task_start", task_start);
    ("task_claim", task_claim);
    ("task_release", task_release);
    ("task_take", task_take);
    ("task_assign", task_assign);
    ("task_complete", task_complete);
    ("task_review", task_review);
    ("task_reopen", task_reopen);
    ("task_cancel", task_cancel);
    ("task_delete", task_delete);
    ("task_give_up", task_give_up);
    ("task_lift", task_lift);
    ("task_read", task_read);
    ("task_list", task_list);
    ("post", post);
    ("ask", ask);
    ("resolve", resolve);
    ("project_log_read", project_log_read);
    ("project_log_post", project_log_post);
    ("artifact_put", artifact_put);
    ("artifact_get", artifact_get);
    ("artifact_list", artifact_list);
    ("artifact_rm", artifact_rm);
    ("project_create", project_create);
    ("project_read", project_read);
    ("project_settings", project_settings);
    ("members_read", members_read);
    ("member_set", member_set);
    ("member_rm", member_rm);
    ("principals_read", principals_read);
    ("principal_add", principal_add);
    ("principal_edit", principal_edit);
    ("principal_disable", principal_disable);
    ("tokens_read", tokens_read);
    ("token_create", token_create);
    ("token_revoke", token_revoke);
    ("password_set", password_set);
    ("profiles_read", profiles_read);
    ("profile_set", profile_set);
    ("profile_rm", profile_rm);
    ("whoami", whoami);
    ("inbox_read", inbox_read);
    ("inbox_ack", inbox_ack);
    ("waiting_read", waiting_read);
    ("ready_read", ready_read);
    ("presence_read", presence_read);
  ]

(** What a surface offers, in the order above. *)
let offered t = List.filter_map (function _, Offered x -> Some x | _ -> None) (to_list t)

(** A [Via] names an operation of the same surface that is [Offered]. *)
let check t =
  let l = to_list t in
  List.filter_map
    (fun (name, o) ->
      match o with
      | Via other -> (
          match List.assoc_opt other l with
          | Some (Offered _) -> None
          | Some _ -> Some (Printf.sprintf "%s: via %s, which is not offered" name other)
          | None -> Some (Printf.sprintf "%s: via %s, which is no operation" name other))
      | Withheld "" -> Some (name ^ ": withheld without a reason")
      | _ -> None)
    l
