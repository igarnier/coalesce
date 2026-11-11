(* Usage: embed FILE...

   Prints an OCaml module with one value, [files], associating the basename
   of each FILE with its contents. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let () =
  print_string "(* Generated at build time by web/embed from the built web UI. *)\n\n";
  print_string "let files = [\n";
  Array.iteri
    (fun i path -> if i > 0 then Printf.printf "  (%S,\n   %S);\n" (Filename.basename path) (read path))
    Sys.argv;
  print_string "]\n"
