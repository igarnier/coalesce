(* The invariants as the rest of the code sees them (Invariants is private
   to the library): [violations] always complete; only Op skips the
   constraint-graph check, when it cannot have changed. *)

include Invariants

let violations st = Invariants.violations st

let check ?known_principal ?is_member st = (violations st, warnings ?known_principal ?is_member st)
