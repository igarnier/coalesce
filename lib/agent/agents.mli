(** Where the agent host's agents live (SPEC §10.4): a local agent with a
    worktree per task ({!Local}), or an agent per workstream in a sandbox
    (its attach links). What the runner needs of either, so that it never
    asks which. *)

open Coalesce_core
open Coalesce_api
open V1

(** Work on a task that excludes a session's registration on it
    (vaz0thbc): the local sweep's integration; a session registers inside
    it. Identity where nothing needs it (sandboxes). *)
type exclusive = { run : 'a. Id.t -> (unit -> 'a) -> 'a }

type t = {
  protocol : Id.t -> string;  (** the agent protocol for a session on a task (its variant applied) *)
  reviews : bool;  (** agents can review here (a sandbox holds the reviewed branch) *)
  answers : bool;
      (** agents answer questions on others' tasks here (in a sandbox of
          their own, not someone's checkout) *)
  link_for : Id.t -> Sessions.link option;
      (** the agent connection for a task's session, if reachable now: in
          its sandbox, its workstream's or a visit's own (Sandbox_rules.root_of) *)
  owed_in : Id.t -> (unit, string) result;
      (** before each prompt of a workstream [root]'s own session: the
          branches owed to its sandbox there, else why not (ckp0nwm0;
          Attach_links.owed_in); always [Ok ()] without sandboxes *)
  relink : Id.t -> unit;
      (** the task's link asked for again, if there is none and its sandbox
          runs ({!Attach_links.relink}); nothing without sandboxes *)
  idle : Id.t -> channel:string -> [ `Idle of int | `In_turn | `Not_idle ];
      (** whether nothing of the agent on [channel] runs, or it is in a turn,
          for the task's sandbox, read now ({!Attach_links.idle}); always [`Not_idle]
          without sandboxes *)
  workdir : Id.t -> (string, string) result;  (** a session's working directory; [Error]: none now, already said, to try again *)
  after_turn : Sessions.session -> unit;  (** after each turn (the exports) *)
  finished : Sessions.session -> Task_view.t -> unit;  (** once its task is done (the integration) *)
  exclusive : exclusive;  (** a session registers inside it (Runner.register) *)
}
