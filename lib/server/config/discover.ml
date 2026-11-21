(* The C flags of libargon2 (Password's stubs): from pkg-config when it
   knows the library (Homebrew on Apple Silicon installs under
   /opt/homebrew, which the compiler does not search by default), else the
   plain -largon2 that works where the library is on the default paths
   (most Linux distributions). Writes c_flags.sexp and c_library_flags.sexp
   for lib/server/dune. *)

module C = Configurator.V1

let () =
  C.main ~name:"coalesce-argon2" (fun c ->
      let default : C.Pkg_config.package_conf = { libs = [ "-largon2" ]; cflags = [] } in
      let conf =
        match C.Pkg_config.get c with
        | None -> default
        | Some pc -> ( match C.Pkg_config.query pc ~package:"libargon2" with Some conf -> conf | None -> default)
      in
      C.Flags.write_sexp "c_flags.sexp" conf.cflags;
      C.Flags.write_sexp "c_library_flags.sexp" conf.libs)
