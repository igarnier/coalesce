(* docs/operations.md: every operation of the API (Coalesce_api.Operations)
   and how each surface offers it, from the surfaces' own records (task
   24k5vpe0). The CLI's column comes from `coalesce operations` (its record
   lives in the executable), given as a file. Checked by `dune build
   @runtest`: a difference fails, and `dune promote` updates the page. *)

open Coalesce_api

let column o ~offered =
  match o with
  | Operations.Offered x -> offered x
  | Via other -> "via " ^ other
  | Withheld why -> "withheld: " ^ why

let () =
  let cli =
    In_channel.with_open_bin Sys.argv.(1) In_channel.input_all
    |> String.split_on_char '\n'
    |> List.filter_map (fun l -> match String.index_opt l '\t' with Some i -> Some (String.sub l 0 i, String.sub l (i + 1) (String.length l - i - 1)) | None -> None)
  in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  (* The toolset's record: no request is made to build it. *)
  let client = Coalesce_client.Client.make ~sw ~net:(Eio.Stdenv.net env) ~server:"http://127.0.0.1:1" ~token:"-" () in
  let mcp = Operations.to_list (Coalesce_mcp.Tools.surface { client; project = "p"; scope = None; review = false; on_event = ignore }) in
  let web = Operations.to_list Coalesce_web.Surface.surface in
  let cell s = String.map (function '|' -> '/' | c -> c) s in
  print_string
    "# Operations, and how each surface offers them\n\n\
     Generated from the surfaces' records over `Coalesce_api.Operations` by\n\
     test/operations (`dune build @runtest`, then `dune promote`): do not edit.\n\
     A surface that doesn't address an operation fails to compile.\n\n\
     | Operation | CLI | Web UI | MCP (agents) |\n\
     |---|---|---|---|\n";
  List.iter
    (fun (name, w) ->
      let c = Option.value (List.assoc_opt name cli) ~default:"(missing)" in
      let m = List.assoc name mcp in
      Printf.printf "| `%s` | %s | %s | %s |\n" name (cell c)
        (cell (column w ~offered:(fun (o : Coalesce_web.Surface.offer) -> o.where)))
        (cell
           (column m ~offered:(fun l -> String.concat ", " (List.map (fun (t : Coalesce_mcp.Mcp.tool) -> "`" ^ t.name ^ "`") l)))))
    web
