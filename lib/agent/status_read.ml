(* A running sandbox's status for Host_needs. See status_read.mli. *)

open Coalesce_core
module N = Coalesce_api.Host_needs

let of_git ~code ~turn_running ~copy_ref (g : Control_plane.git_state) =
  match Code.tip code with
  | Error e -> Error ("the base's tip in the mirror: " ^ e)
  | Ok base ->
      (* A task's branch with a tip this code cannot read is not "no
         branch" (which K-3 would settle and the occupants would not
         hold): the whole read is not known (the review of 9b11876's R1). *)
      let ( let* ) = Result.bind in
      let* tips =
        List.fold_left
          (fun acc (name, tip) ->
            let* m = acc in
            match String.split_on_char '/' name with
            | [ "coalesce"; t ] -> (
                match Id.of_string t with
                | Error _ -> Ok m
                | Ok id -> (
                    match Hosted.head_of_string tip with
                    | Error e -> Error (Printf.sprintf "branch %s: its tip %S: %s" name tip e)
                    | Ok head ->
                        let ahead = if Code.contains code ~ancestor:tip ~descendant:base then 0 else 1 in
                        (* Against the ref, not the typed head: the head's
                           objects may outlive it (S1). *)
                        let copy =
                          let branch = Code.Task_branch.of_task id in
                          let held_by =
                            match copy_ref id with
                            | Some N.Pending -> ( match Code.pending_head code branch with Ok h -> h | Error _ -> None)
                            | Some N.Pushed -> Result.to_option (Code.tip ~branch code)
                            | None -> None
                          in
                          match held_by with Some h -> Code.contains code ~ancestor:tip ~descendant:h | None -> false
                        in
                        Ok (Id.Map.add id { N.head = Some head; ahead; copy } m)))
            | _ -> Ok m)
          (Ok Id.Map.empty) g.branches
      in
      Ok { N.tips; turn_running }
