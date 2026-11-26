(** An operator's ceilings over what a profile decides on its host
    (d1pma4vc, SPEC §10.4, Profile): given on the host's command line, each
    lets a profile tighten a setting but never loosen it past the ceiling.
    The capped settings ({!settings}) are made only here, so that no
    profile's field reaches the host without going through its ceilings. *)

open Coalesce_api
open V1

(** {1 Egress patterns} *)

(** A pattern of [egress.allow], read as abscind's egress proxy reads it
    (Egress_policy.pattern_of_string and Egress_policy.matches, abscind
    agent/libs/egress_policy/egress_policy.ml at 0e0a906): a host name,
    lowercased and without a final dot, exactly or its subdomains
    ([*.domain]), on a port, 443 unless given. *)
module Pattern : sig
  type reach = Host of string | Subdomains of string  (** [*.d]: any name ending in [.d], never [d] *)
  type t = private { reach : reach; port : int }

  (** What abscind's proxy would read, or why not: the same name rules (a
      DNS name of at least two labels, its last neither all digits nor
      [0x]…) and port rule (1 to 65535, at most 5 digits). *)
  val of_string : string -> (t, string) result

  (** As abscind writes it back: [:443] left out. *)
  val to_string : t -> string

  (** Whether [t] lets [host] through on [port]: abscind's
      Egress_policy.matches, on the name normalized as its proxy does (a
      name it would not read is reached by nothing). *)
  val reaches : t -> host:string -> port:int -> bool

  (** [covers a b]: whatever [b] reaches, [a] reaches. That is, the same
      port, and [a = b], or [a] is [*.d] and [b] is [x.d], or [*.e] with
      [e] equal to [d] or ending in [.d]. This implication is the property
      the ceiling rests on (tested over hosts and ports). *)
  val covers : t -> t -> bool
end

(** {1 Ceilings} *)

(** The operator's ceilings, from the host's flags; [none]: no ceiling. *)
type t

val none : t

(** [max_permissions]: the most permissive policy applied (deny < ask <
    auto < allow). [no_open_egress]: open egress is never accepted.
    [egress_within]: the patterns a profile's [egress_allow] must be
    covered by, those that are not dropped; ["-"] alone: none at all (the
    model API only). [allowed_images]: the images a profile may name,
    ["-"] for the control plane's default (no [image]). Each list absent
    or empty: no ceiling there. A bad pattern, or ["-"] with other
    patterns, is an error, for the usage message. *)
val make :
  ?max_permissions:Profile.policy ->
  ?no_open_egress:bool ->
  ?egress_within:string list ->
  ?allowed_images:string list ->
  unit ->
  (t, string) result

(** Whether any ceiling is given. *)
val is_none : t -> bool

(** The ceilings, one line, for the log. *)
val describe : t -> string

(** {1 Capped settings} *)

(** The tool-call policy, once capped: made only by {!permissions}, so
    that no other value (an answer's, a profile's) can be taken for it.
    Coerced to [Profile.policy] to be matched. *)
type policy = private [ `Auto | `Ask | `Allow | `Deny ]

(** The settings a host applies, its ceilings applied. *)
type settings

(** What a ceiling lowered or refused, by setting. *)
type lowered =
  | Permissions of Profile.policy * Profile.policy  (** asked, applied *)
  | Open_egress  (** open egress asked, not accepted *)
  | Egress_dropped of string list  (** these patterns are not covered: left out *)
  | Image_refused of string option  (** this image (none: the control plane's default) is not allowed *)

(** One line for each, the flag named: the notice's, the log's. *)
val lowered_to_string : lowered -> string

(** A profile's settings under the ceilings, and what they lowered. *)
val of_profile : t -> Profile.t -> settings * lowered list

(** The host's own flags (no profile) under its ceilings: a flag past its
    own ceiling is an error (for the usage message); the default policy
    ([permissions] absent: [`Auto]) is lowered, and said. [egress_allow]
    (none from the host's flags today) must be patterns. *)
val of_flags :
  t ->
  ?permissions:Profile.policy ->
  ?open_egress:bool ->
  ?egress_allow:string list ->
  ?image:string ->
  unit ->
  (settings * lowered list, string) result

val permissions : settings -> policy
val open_egress : settings -> bool

(** The patterns kept, as the profile wrote them. *)
val egress_allow : settings -> string list

(** The image (none: the control plane's default), or, refused, the
    reason. *)
val image : settings -> (string option, string) result

(** Whether the sandboxes' part (image, open egress, egress hosts) is the
    same: what a change of sandbox settings is, the policy apart. *)
val same_sandbox : settings -> settings -> bool
