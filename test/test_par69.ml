open Ocaml_opencode_lib

(* par69: web bundle embedded in the binary + web/ packaging.
   The serve UI must open complete with no sibling files and no
   runtime download; an explicit OPENCODE_WEB_DIR bundle wins
   whole over the embedded bytes. *)

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i = i + m <= n && (String.sub haystack i m = needle || go (i + 1)) in
  go 0

let req ?(method_ = "GET") ?(headers = []) path : Http_server.request =
  { method_; path; query = []; headers; body = "" }

let header name (response : Http_server.response) =
  List.assoc_opt name response.headers

(* Locate the web/ sources by walking up from the cwd (dune runs
   tests under _build/); None outside a checkout skips drift. *)
let find_web_root () =
  let rec up dir depth =
    let candidate = Filename.concat dir "web/index.html" in
    if Sys.file_exists candidate then Some (Filename.concat dir "web")
    else if depth = 0 then None
    else up (Filename.dirname dir) (depth - 1)
  in
  up (Sys.getcwd ()) 6

let read_file path =
  let channel = open_in_bin path in
  let body = really_input_string channel (in_channel_length channel) in
  close_in channel;
  body

let () =
  (* embedded bundle: complete, small, self-contained *)
  let files = Web_bundle.files in
  assert_true "bundle has index" (List.mem_assoc "index.html" files);
  assert_true "bundle has app.js" (List.mem_assoc "assets/app.js" files);
  assert_true "bundle has app.css" (List.mem_assoc "assets/app.css" files);
  assert_true "bundle total matches"
    (Web_bundle.total_bytes
     = List.fold_left (fun acc (_, body) -> acc + String.length body) 0 files);
  (* lightweight budget: the whole UI stays well under 128 KiB so
     embedding it costs neither binary size nor RSS. *)
  assert_true "bundle under 128KiB" (Web_bundle.total_bytes < 128 * 1024);
  List.iter
    (fun (key, body) ->
      (* SVG xmlns is a namespace identifier, not a download. *)
      let body =
        if key = "icons/icon.svg" then
          let needle = "http://www.w3.org/2000/svg" in
          let i =
            let rec go i =
              if String.sub body i (String.length needle) = needle then i
              else go (i + 1)
            in
            go 0
          in
          String.sub body 0 i
          ^ String.sub body (i + String.length needle)
              (String.length body - i - String.length needle)
        else body
      in
      assert_true ("no external URL in " ^ key)
        (not (contains body "http://" || contains body "https://")))
    files;
  (* the app talks to the v2 serve API, same-origin *)
  let app_js = List.assoc "assets/app.js" files in
  List.iter
    (fun marker ->
      assert_true ("app.js uses " ^ marker) (contains app_js marker))
    [
      "/api/session";
      "/api/event";
      "/prompt";
      "/message?order=desc&limit=";
      "/api/model";
      "/api/agent";
      "/api/info";
      "/interrupt";
      "/compact";
      "/permission/";
      "/form/";
      "session.execution.succeeded";
      "session.text.delta";
    ];
  let index = List.assoc "index.html" files in
  assert_true "index loads app.js" (contains index "/assets/app.js");
  assert_true "index loads app.css" (contains index "/assets/app.css");
  assert_true "index has no inline script"
    (not (contains index "<script>"));

  (* drift: embedded bytes equal the web/ sources *)
  (match find_web_root () with
   | None -> ()
   | Some root ->
       List.iter
         (fun (key, body) ->
           let path =
             List.fold_left Filename.concat root (String.split_on_char '/' key)
           in
           assert_true ("embedded matches web/" ^ key)
             (read_file path = body))
         files);

  (* serve: embedded UI by default, no disk bundle needed *)
  Http_server.register_web_disk_root "";
  let handler _ _ _ = None in
  assert_true "bundle available by default"
    (Http_server.web_bundle_available ());
  let response = Http_server.handle ~handler (req "/") in
  assert_true "GET / 200" (response.status = 200);
  assert_true "GET / is the UI" (response.body = index);
  assert_true "GET / html" (header "content-type" response = Some "text/html");
  assert_true "GET / csp" (header "content-security-policy" response <> None);
  assert_true "GET / etag" (header "etag" response <> None);
  let response = Http_server.handle ~handler (req "/assets/app.js") in
  assert_true "app.js 200" (response.status = 200 && response.body = app_js);
  assert_true "app.js mime"
    (header "content-type" response = Some "text/javascript");
  let response = Http_server.handle ~handler (req "/assets/app.css") in
    assert_true "app.css 200" (response.status = 200);
  assert_true "app.css mime" (header "content-type" response = Some "text/css");
  let response = Http_server.handle ~handler (req "/manifest.webmanifest") in
  assert_true "manifest 200" (response.status = 200);
  let response = Http_server.handle ~handler (req "/icons/icon.svg") in
  assert_true "icon 200" (response.status = 200);
  (* SPA fallback + missing static asset *)
  let response = Http_server.handle ~handler (req "/some/session/route") in
  assert_true "spa fallback" (response.status = 200 && response.body = index);
  let response = Http_server.handle ~handler (req "/assets/missing.js") in
  assert_true "missing asset 404" (response.status = 404 && response.body = "");
  (* API paths are never the shell *)
  let response = Http_server.handle ~handler (req "/api/session") in
  assert_true "api not shell" (response.body <> index);

  (* explicit disk bundle wins whole; its gaps 404, no mixing *)
  let dir = Filename.temp_file "par69web" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let write name body =
    let channel = open_out_bin (Filename.concat dir name) in
    output_string channel body;
    close_out channel
  in
  write "index.html" "<html>custom shell</html>";
  Http_server.register_web_disk_root dir;
  let response = Http_server.handle ~handler (req "/") in
  assert_true "explicit bundle wins"
    (response.body = "<html>custom shell</html>");
  let response = Http_server.handle ~handler (req "/assets/app.js") in
  assert_true "explicit bundle gaps 404" (response.status = 404);
  Http_server.register_web_disk_root "";
  let response = Http_server.handle ~handler (req "/") in
  assert_true "embedded back after unregister" (response.body = index);

  print_endline "test_par69 ok"
