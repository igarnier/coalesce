open Coalesce_api
open V1

module Pattern = struct
  type reach = Host of string | Subdomains of string
  type t = { reach : reach; port : int }

  (* abscind's Egress_policy.normalize_name (egress_policy.ml at 0e0a906):
     lowercased, a final dot dropped, labels of letters, digits, hyphens
     and underscores (not starting or ending with a hyphen, at most 63),
     at least two, at most 253 bytes, the last neither all digits nor
     starting with "0x". *)
  let normalize_name s =
    let s = String.lowercase_ascii s in
    let s = if String.length s > 0 && s.[String.length s - 1] = '.' then String.sub s 0 (String.length s - 1) else s in
    let label_ok l =
      l <> "" && String.length l <= 63
      && String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' | '_' -> true | _ -> false) l
      && l.[0] <> '-'
      && l.[String.length l - 1] <> '-'
    in
    let labels = String.split_on_char '.' s in
    if String.length s > 253 || List.length labels < 2 || not (List.for_all label_ok labels) then None
    else
      let last = List.nth labels (List.length labels - 1) in
      if String.for_all (function '0' .. '9' -> true | _ -> false) last || String.starts_with ~prefix:"0x" last then None
      else Some s

  (* Its Egress_policy.split_port. *)
  let split_port s =
    match String.rindex_opt s ':' with
    | None -> Ok (s, None)
    | Some i -> (
        let p = String.sub s (i + 1) (String.length s - i - 1) in
        match int_of_string_opt p with
        | Some n when n >= 1 && n <= 65535 && String.length p <= 5 && String.for_all (function '0' .. '9' -> true | _ -> false) p ->
            Ok (String.sub s 0 i, Some n)
        | _ -> Error ("bad port in " ^ s))

  (* Its Egress_policy.pattern_of_string. *)
  let of_string s =
    match split_port s with
    | Error e -> Error e
    | Ok (h, port) -> (
        let port = Option.value port ~default:443 in
        let wild, h = if String.starts_with ~prefix:"*." h then (true, String.sub h 2 (String.length h - 2)) else (false, h) in
        match normalize_name h with
        | None -> Error ("not a host name: " ^ s)
        | Some h -> Ok { reach = (if wild then Subdomains h else Host h); port })

  let to_string { reach; port } =
    let h = match reach with Host h -> h | Subdomains d -> "*." ^ d in
    if port = 443 then h else Printf.sprintf "%s:%d" h port

  (* Its Egress_policy.matches, on a name its proxy would read. *)
  let reaches { reach; port } ~host ~port:p =
    match normalize_name host with
    | None -> false
    | Some h -> (
        p = port && match reach with Host e -> e = h | Subdomains d -> String.ends_with ~suffix:("." ^ d) h)

  let covers a b =
    a.port = b.port
    &&
    match (a.reach, b.reach) with
    | Host x, Host y -> x = y
    | Subdomains d, Host x -> String.ends_with ~suffix:("." ^ d) x
    | Subdomains d, Subdomains e -> e = d || String.ends_with ~suffix:("." ^ d) e
    | Host _, Subdomains _ -> false
end

type t = {
  max_permissions : Profile.policy option;
  no_open_egress : bool;
  egress_within : Pattern.t list option;  (** [Some []]: no extra host *)
  allowed_images : string option list option;  (** [None] in it: the control plane's default *)
}

let none = { max_permissions = None; no_open_egress = false; egress_within = None; allowed_images = None }
let is_none t = t = none

let make ?max_permissions ?(no_open_egress = false) ?(egress_within = []) ?(allowed_images = []) () =
  let ( let* ) = Result.bind in
  let* egress_within =
    match egress_within with
    | [] -> Ok None
    | [ "-" ] -> Ok (Some [])
    | l when List.mem "-" l -> Error "--egress-allow-within: - (no extra host) cannot go with patterns"
    | l ->
        List.fold_right
          (fun s acc ->
            let* acc = acc in
            match Pattern.of_string s with
            | Ok p -> Ok (p :: acc)
            | Error e -> Error ("--egress-allow-within: " ^ e))
          l (Ok [])
        |> Result.map Option.some
  in
  let allowed_images =
    match allowed_images with [] -> None | l -> Some (List.sort_uniq compare (List.map (function "-" -> None | i -> Some i) l))
  in
  Ok { max_permissions; no_open_egress; egress_within; allowed_images }

let describe t =
  if is_none t then "no ceiling"
  else
    String.concat ", "
      (List.concat
         [
           (match t.max_permissions with Some p -> [ "permissions at most " ^ Profile.policy_to_string p ] | None -> []);
           (if t.no_open_egress then [ "no open egress" ] else []);
           (match t.egress_within with
           | None -> []
           | Some [] -> [ "no extra egress host" ]
           | Some l -> [ "egress within " ^ String.concat " " (List.map Pattern.to_string l) ]);
           (match t.allowed_images with
           | None -> []
           | Some l ->
               [ "images " ^ String.concat " " (List.map (function None -> "(the control plane's default)" | Some i -> i) l) ]);
         ])

type policy = Profile.policy

type settings = {
  permissions : policy;
  open_egress : bool;
  egress_allow : string list;
  image : (string option, string) result;
}

type lowered =
  | Permissions of Profile.policy * Profile.policy
  | Open_egress
  | Egress_dropped of string list
  | Image_refused of string option

let image_name = function None -> "the control plane's default image" | Some i -> "image " ^ i

let lowered_to_string = function
  | Permissions (asked, applied) ->
      Printf.sprintf "permissions %s applied as %s (--max-permissions)" (Profile.policy_to_string asked)
        (Profile.policy_to_string applied)
  | Open_egress -> "open egress not accepted (--no-open-egress)"
  | Egress_dropped l -> Printf.sprintf "egress hosts left out: %s (--egress-allow-within)" (String.concat " " l)
  | Image_refused i -> Printf.sprintf "%s refused: no sandbox is created (--allowed-image)" (image_name i)

let rank = function `Deny -> 0 | `Ask -> 1 | `Auto -> 2 | `Allow -> 3

let cap_permissions t asked =
  match t.max_permissions with
  | Some m when rank asked > rank m -> (m, [ Permissions (asked, m) ])
  | _ -> (asked, [])

let cap_egress t patterns =
  match t.egress_within with
  | None -> (patterns, [])
  | Some within ->
      (* A pattern abscind would not read reaches what is unknown: never
         kept under a ceiling. *)
      let kept, dropped =
        List.partition
          (fun s -> match Pattern.of_string s with Ok p -> List.exists (fun w -> Pattern.covers w p) within | Error _ -> false)
          patterns
      in
      (kept, if dropped = [] then [] else [ Egress_dropped dropped ])

let image_allowed t image = match t.allowed_images with None -> true | Some l -> List.mem image l

let refusal image = Printf.sprintf "the %s is not among this host's --allowed-image" (image_name image)

let of_profile t (p : Profile.t) =
  let permissions, l1 = cap_permissions t p.permissions in
  let open_egress, l2 = if p.open_egress && t.no_open_egress then (false, [ Open_egress ]) else (p.open_egress, []) in
  let egress_allow, l3 = cap_egress t p.egress_allow in
  let image, l4 = if image_allowed t p.image then (Ok p.image, []) else (Error (refusal p.image), [ Image_refused p.image ]) in
  ({ permissions; open_egress; egress_allow; image }, l1 @ l2 @ l3 @ l4)

let of_flags t ?permissions ?(open_egress = false) ?(egress_allow = []) ?image () =
  let ( let* ) = Result.bind in
  let* permissions, lowered =
    match permissions with
    | None -> Ok (cap_permissions t `Auto)
    | Some p -> (
        match cap_permissions t p with
        | _, [] -> Ok (p, [])
        | m, _ ->
            Error
              (Printf.sprintf "--permissions %s is past --max-permissions %s" (Profile.policy_to_string p)
                 (Profile.policy_to_string m)))
  in
  let* () =
    if open_egress && t.no_open_egress then Error "--allow-open-egress is past --no-open-egress" else Ok ()
  in
  let* () =
    match List.find_opt (fun s -> Result.is_error (Pattern.of_string s)) egress_allow with
    | Some s -> Error ("not an egress pattern: " ^ s)
    | None -> (
        match cap_egress t egress_allow with
        | _, [] -> Ok ()
        | _, _ -> Error "an egress host past --egress-allow-within")
  in
  let* () = if image_allowed t image then Ok () else Error ("--image: " ^ refusal image) in
  Ok ({ permissions; open_egress; egress_allow; image = Ok image }, lowered)

let permissions s = s.permissions
let open_egress s = s.open_egress
let egress_allow s = s.egress_allow
let image s = s.image
let same_sandbox (a : settings) b = a.open_egress = b.open_egress && a.egress_allow = b.egress_allow && a.image = b.image
