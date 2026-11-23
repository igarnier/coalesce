(* The web UI (SPEC §10.2), embedded in the binary at build time
   (Web_assets, generated from web/ by web/embed) and served same-origin
   with the API (SPEC §9.2, "Web UI"). Paths outside /api only. *)

type asset = { content_type : string; body : string; etag : string }

let asset file content_type =
  match List.assoc_opt file Web_assets.files with
  | Some body -> { content_type; body; etag = Printf.sprintf "\"%s\"" (Digest.to_hex (Digest.string body)) }
  | None -> invalid_arg ("Static: no embedded file " ^ file)

(** Decoded path segments -> asset. index.html loads /assets/main.js. *)
let routes =
  [
    ([], asset "index.html" "text/html; charset=utf-8");
    ([ "assets"; "main.js" ], asset "main.bc.js" "text/javascript; charset=utf-8");
  ]

let text status msg = (status, [ ("content-type", "text/plain; charset=utf-8") ], msg ^ "\n")

let matches etag = function
  | None -> false
  | Some h -> List.exists (fun t -> t = "*" || t = etag) (List.map String.trim (String.split_on_char ',' h))

(** [serve ~meth ~header path] answers a request for a non-API path:
    [(status, headers, body)]. Unknown paths are 404: the UI routes within
    the page with the URL fragment, so the server needs no fallback. Assets
    carry an ETag and must be revalidated (no-cache), so a new server
    version is picked up on the next load. *)
(* The UI's Content-Security-Policy (s958jbcb): its script, its API and its
   event stream from this server only, no inline script, no framing, no
   plugins; inline styles allowed (the page's own <style>, and style
   attributes the UI sets, e.g. a markdown table's alignment). Agent-written
   text is rendered as text nodes; this is the second line. *)
let csp =
  String.concat "; "
    [
      "default-src 'self'";
      "script-src 'self'";
      "style-src 'self' 'unsafe-inline'";
      "img-src 'self' data:";
      "connect-src 'self'";
      "object-src 'none'";
      "base-uri 'none'";
      "form-action 'self'";
      "frame-ancestors 'none'";
    ]

let serve ~(meth : Http.Method.t) ~header path =
  match List.assoc_opt path routes with
  | None -> text 404 "Not found"
  | Some _ when meth <> `GET -> (405, [ ("allow", "GET"); ("content-type", "text/plain; charset=utf-8") ], "Method not allowed\n")
  | Some a ->
      let headers =
        [ ("etag", a.etag); ("cache-control", "no-cache"); ("x-content-type-options", "nosniff"); ("content-security-policy", csp) ]
      in
      if matches a.etag (header "if-none-match") then (304, headers, "")
      else (200, ("content-type", a.content_type) :: headers, a.body)
