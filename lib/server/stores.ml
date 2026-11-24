(* The projects' open stores, by project id. See stores.mli. *)

open Coalesce_store

type t = (string, Store.t) Hashtbl.t

let create () = Hashtbl.create 8
let find t pid = Hashtbl.find_opt t pid
let add t pid store = Hashtbl.replace t pid store
