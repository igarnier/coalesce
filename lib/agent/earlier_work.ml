(* What became of a task's earlier work, told to its agent before its next
   session's first prompt (76bc52rg). See earlier_work.mli. *)

open Coalesce_core
open Coalesce_api
open V1
module F = Coalesce_forge.Forge

type case = Merged of F.change option | Kept of F.change | Unknown

(* A head as the export writes it: a commit's hex name, nothing else. A
   link is the task's, which whoever may edit the task can write: text
   that is no commit's name is not earlier work, and never reaches the
   agent's prompt nor the marker (coalesce-4c). *)
module Head : sig
  type t = private string

  val of_link : string -> t option
end = struct
  type t = string

  let of_link s = if Code.commit_name s then Some s else None
end

(* The head of the task's earlier work: its last link to its own branch
   (coalesce/<task>@<head>), which the export adds. *)
let earlier_head (v : Task_view.t) branch =
  let prefix = branch ^ "@" in
  Option.bind
    (List.fold_left
       (fun acc (l : Task.link) ->
         if l.rel = Task.Commit && String.starts_with ~prefix l.target then
           Some (String.sub l.target (String.length prefix) (String.length l.target - String.length prefix))
         else acc)
       None v.task.links)
    Head.of_link

let pushed_head (v : Task_view.t) =
  match v.task.hosted.work with
  | At_forge { head; _ } -> Some (Hosted.head_to_string head)
  | Unknown | Nothing_to_push _ | Waiting _ | Refused _ ->
      Option.map (fun (h : Head.t) -> (h :> string)) (earlier_head v (Code.Task_branch.of_task v.task.id :> string))

type standing = Has_it | Behind | May_lack_it

let standing c ~me (v : Task_view.t option) ~local ~pushed =
  let ours =
    match v with
    | Some v -> (
        Handle.equal v.task.owner me
        && match v.task.hosted.work with At_forge { head; _ } -> Hosted.head_to_string head = pushed | _ -> false)
    | None -> false
  in
  if ours || Code.contains c ~ancestor:pushed ~descendant:local then Has_it
  else if Code.contains c ~ancestor:local ~descendant:pushed then Behind
  else May_lack_it

(* A recorded head (12 hex at least) against a tip: a full id (40 or 64)
   by equality, an older 12-character prefix (or any shorter than a full
   one) as a prefix. Once host.export's rule (gone at 80f2dfbq's B6). *)
let is_tip h ~tip =
  let n = String.length h in
  if n = 40 || n = 64 then String.equal h tip else n >= 12 && String.starts_with ~prefix:h tip

(* Its pull request, believed only if it is about this work (coalesce-4c):
   a link is the task's, which its agent may edit, so the forge's answer
   must name the task's branch and a head that is the earlier work's (by
   is_tip's rule) or contains it (the mirror's ancestry). *)
let believed c ~branch ~(head : Head.t) (ch : F.change) =
  let head = (head :> string) in
  ch.branch = branch && (is_tip head ~tip:ch.head || Code.contains c ~ancestor:head ~descendant:ch.head)

let case (ws : Workstream.t) c (v : Task_view.t) ~branch ~(head : Head.t) =
  if not (Code.has_commit c (head :> string)) then Unknown
  else
    let from_forge =
      match ws.forge with
      | None -> None
      | Some make -> (
          match make ~url:(Code.url c) with
          | Error _ -> None
          | Ok f -> (
              let prs = List.filter_map (fun (l : Task.link) -> if l.rel = Task.Pr then f.change_number l.target else None) v.task.links in
              match List.rev prs with
              | [] -> None
              | n :: _ -> (
                  match f.get_change n with
                  | Ok ch when believed c ~branch ~head ch -> (
                      match ch.state with F.Merged -> Some (Merged (Some ch)) | F.Closed -> Some (Kept ch) | F.Open -> Some Unknown)
                  | Ok ch ->
                      ws.log (Printf.sprintf "%s: earlier work: pull request #%d not believed (branch %s, head %s)" (Id.to_string v.task.id) n (Log_text.shown ch.branch) (Log_text.shown ch.head));
                      None
                  | Error e ->
                      (* Said, so that "unknown" in a transcript can be
                         traced to the forge having been away. *)
                      ws.log (Printf.sprintf "%s: earlier work: pull request #%d: %s" (Id.to_string v.task.id) n (Log_text.shown ~max:1000 (F.error_to_string e)));
                      None)))
    in
    match from_forge with
    | Some k -> k
    | None -> (
        (* No forge, or no answer it can be believed for: the mirror says
           merged when the base holds the earlier head (a merge commit);
           otherwise it cannot tell. *)
        match Code.tip c with Ok tip when Code.contains c ~ancestor:(head :> string) ~descendant:tip -> Merged None | _ -> Unknown)

let message c ~branch ~(head : Head.t) case =
  let head = (head :> string) in
  match case with
  | Merged ch ->
      Printf.sprintf
        "Your earlier work on this task (up to %s)%s was merged into %s; its branch %s is gone from the repository. Start \
         new work from the current %s (upstream/%s): rebase what is new onto it, or start the branch afresh from it. Do \
         not propose again commits already merged. Rewriting your branch is fine here: it is no longer pushed."
        head
        (match ch with Some ch -> Printf.sprintf " (pull request #%d)" ch.number | None -> "")
        (Code.branch c) branch (Code.branch c) (Code.branch c)
  | Kept ch ->
      Printf.sprintf
        "Your earlier work on this task (up to %s) was not merged: its pull request #%d was closed, and its branch %s is \
         gone from the repository. That work now exists only here: keep it, and continue on your branch."
        head ch.number branch
  | Unknown ->
      Printf.sprintf
        "Your earlier work on this task (up to %s) is no longer a branch in the repository (%s): it may have been \
         squash-merged into %s, or dropped. Compare your branch with upstream/%s before going on: if the base already \
         holds your changes, start from it (rewriting your branch is fine: it is no longer pushed); if not, keep them \
         and continue on your branch."
        head branch (Code.branch c) (Code.branch c)

(* The told mark: the session that has it in its history was told
   (80f2dfbq, B4b). A new session ([fresh]) is told whatever it says. The
   mark holds the full name; a link, the export's short one: the same
   commit when the full name starts with it. *)
let told_head (v : Task_view.t) =
  List.find_map (function Hosted.Told.Earlier_work h -> Some (Hosted.head_to_string h) | _ -> None) (Hosted.Told.elements v.task.hosted.told)

let told_of v (head : Head.t) = match told_head v with Some h -> String.starts_with ~prefix:(head :> string) h | None -> false

let check (ws : Workstream.t) ~fresh (v : Task_view.t) =
  if (not (Handle.equal v.task.owner ws.me)) || Eff.is_terminal v.effective_status then Ok None
  else
    let tb = Code.Task_branch.of_task v.task.id in
    let branch = (tb :> string) in
    match earlier_head v branch with
    | None -> Ok None
    | Some head when (not fresh) && told_of v head -> Ok None
    | Some head -> (
        match ws.code () with
        | None -> Ok None
        | Some c ->
            (* Gone from the repository, established positively: by a mirror
               that can tell, as the seed's rule (2yngrpsp), one that has the
               commit pushed, or just fetched (rtfvdnq5). *)
            let ( let* ) = Result.bind in
            let* there = Code.has_branch c tb in
            let* there =
              if there || Code.has_commit c (head :> string) then Ok there
              else
                let* () =
                  Result.map_error
                    (fun e -> Printf.sprintf "%s was pushed at %s, which the mirror lacks, and the mirror's fetch failed: %s" branch (head :> string) e)
                    (Code.fetch c)
                in
                Code.has_branch c tb
            in
            if there then Ok None
            else
              let k = case ws c v ~branch ~head in
              Ok (Some ((head :> string), Shown.literal (message c ~branch ~head k))))

(* For the body of the pull request that follows: the earlier work the
   agent was told of (the marker's head), and its pull request only when
   the forge's answer is believed (case's rule), so a reviewer sees what
   was already reviewed. *)
let in_body (ws : Workstream.t) c (v : Task_view.t) =
  (* The earlier work its agent was told of: the link's head, if marked. *)
  let branch = (Code.Task_branch.of_task v.task.id :> string) in
  match Option.bind (earlier_head v branch) (fun h -> if told_of v h then Some h else None) with
  | None -> None
  | Some h -> (
      let head = (h :> string) in
      let branch = (Code.Task_branch.of_task v.task.id :> string) in
      match case ws c v ~branch ~head:h with
      | Merged (Some ch) ->
          Some (Printf.sprintf "This follows earlier work on the task, up to %s, merged as #%d (%s): only what came after is new." head ch.number ch.url)
      | Merged None -> Some (Printf.sprintf "This follows earlier work on the task, up to %s, already merged into %s: only what came after is new." head (Code.branch c))
      | Kept ch ->
          Some (Printf.sprintf "This follows earlier work on the task, up to %s, proposed as #%d (%s) and closed without being merged: it is proposed again here." head ch.number ch.url)
      | Unknown -> Some (Printf.sprintf "This follows earlier work on the task, up to %s, no longer a branch here: it may already have been merged (squashed)." head))

(* The link's short head, resolved by the mirror to the full name a told
   mark holds; a commit the mirror lacks is not marked (logged), so it is
   told again at the next start. *)
let mark (ws : Workstream.t) (v : Task_view.t) head =
  match Option.bind (Option.bind (ws.code ()) (fun c -> Code.full_commit c head)) (fun s -> Result.to_option (Hosted.head_of_string s)) with
  | None -> ws.log (Printf.sprintf "%s: earlier work %s: not in the mirror, not marked" (Id.to_string v.task.id) head)
  | Some h -> ignore (Workstream.errors ws "earlier work" (Coalesce_client.Client.As_host.update_hosted ws.poster ws.project v.task.id [ Hosted.Add_told (Earlier_work h) ]))
