(* A running sandbox's status for Host_needs. See status_read.mli. *)

open Coalesce_core
module N = Coalesce_api.Host_needs

let of_git ~code ~turn_running ~copy_head (g : Control_plane.git_state) =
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
                        let copy =
                          match copy_head id with
                          | Some h -> Code.contains code ~ancestor:tip ~descendant:(Hosted.head_to_string h)
                          | None -> false
                        in
                        Ok (Id.Map.add id { N.head = Some head; ahead; copy } m)))
            | _ -> Ok m)
          (Ok Id.Map.empty) g.branches
      in
      Ok { N.tips; turn_running }
