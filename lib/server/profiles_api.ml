(* Agent profiles in API v1 (SPEC §9.2, Profiles): read by anyone signed
   in, created, replaced and removed by server admins. *)

open Coalesce_api
open V1
open Api_http
open Server_state
open Auth

let handle t (req : request) (caller : Principal.t) rest =
  match (req.meth, rest) with
  | `GET, [ "profiles" ] -> json (J.list Profile.to_json t.registry.profiles)
  | `GET, [ "profiles"; name ] -> (
      match List.find_opt (fun (x : Profile.t) -> x.name = name) t.registry.profiles with
      | Some x -> json (Profile.to_json x)
      | None -> fail (Api_error.not_found "no such profile"))
  | `PUT, [ "profiles"; name ] ->
      (* Created or replaced whole, by server admins (§9.2, Profiles). *)
      require_server_admin caller;
      let x = decode_body req (fun j -> Profile.of_json (match j with `Assoc l -> `Assoc (("name", `String name) :: List.remove_assoc "name" l) | j -> j)) in
      let existed = or_fail (Registry.put_profile t.registry x) in
      json ~status:(if existed then 200 else 201) (Profile.to_json x)
  | `DELETE, [ "profiles"; name ] ->
      require_server_admin caller;
      or_fail (Registry.delete_profile t.registry name);
      ok_empty ()
  | _ -> error_response (Api_error.not_found "no such endpoint")
