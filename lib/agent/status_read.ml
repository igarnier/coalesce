(* A running sandbox's status for Host_needs. See status_read.mli. *)

open Coalesce_core
module N = Coalesce_api.Host_needs

let of_git ~code ~turn_running (g : Control_plane.git_state) =
  match Code.tip code with
  | Error e -> Error ("the base's tip in the mirror: " ^ e)
  | Ok base ->
      let tips =
        List.fold_left
          (fun m (name, tip) ->
            match String.split_on_char '/' name with
            | [ "coalesce"; t ] -> (
                match (Id.of_string t, Hosted.head_of_string tip) with
                | Ok id, Ok head ->
                    let ahead = if Code.contains code ~ancestor:tip ~descendant:base then 0 else 1 in
                    Id.Map.add id { N.head = Some head; ahead } m
                | _ -> m)
            | _ -> m)
          Id.Map.empty g.branches
      in
      Ok { N.tips; turn_running }
