(* Agent profiles in API v1 (SPEC §9.2, Profiles): read by anyone signed
   in, created, replaced and removed by server admins. *)

open Coalesce_api
open V1
open Api_http
open Server_state
open Auth

let handle t (req : request) (caller : Caller.t) rest =
  match (req.meth, rest) with
  (* An invalid one (a rule made since it was stored) listed with why, and
     never handed out as a profile: a host following it learns why. *)
  | `GET, [ "profiles" ] -> json (J.list Profile.entry_to_json (Registry.profile_entries t.registry))
  | `GET, [ "profiles"; name ] -> (
      match Registry.find_profile t.registry name with
      | Some (Valid x) -> json (Profile.to_json x)
      | Some (Invalid { why; _ }) ->
          error_response
            (conflict ~reason:"invalid_profile" ~details:[ ("why", J.string why) ]
               ("profile " ^ name ^ " no longer passes the check: " ^ why ^ "; a server admin must fix it"))
      | None -> fail (Api_error.not_found "no such profile"))
  | `PUT, [ "profiles"; name ] ->
      (* Created or replaced whole, by server admins (§9.2, Profiles):
         checked while decoded (Profile.of_json, through make: 400). *)
      require_server_admin caller;
      let x = decode_body req (fun j -> Profile.of_json (match j with `Assoc l -> `Assoc (("name", `String name) :: List.remove_assoc "name" l) | j -> j)) in
      let existed = or_fail (Registry.put_profile t.registry x) in
      json ~status:(if existed then 200 else 201) (Profile.to_json x)
  | `DELETE, [ "profiles"; name ] ->
      require_server_admin caller;
      or_fail (Registry.delete_profile t.registry name);
      ok_empty ()
  | _ -> error_response (Api_error.not_found "no such endpoint")
