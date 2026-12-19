(* par104 serve web HTML fallback / old v1 paths, 1:1 vs
   original cli/src/services/web-ui.ts serveUI + handler:
   - any pathname outside /api, /api/*, /auth/*, /openapi.json
     (and request targets starting "//") is the web shell:
     old v1 paths (/session, /config, /doc, ...) fall back to
     index.html on GET/HEAD, 405 on other methods, before API
     authentication;
   - missing static assets 404 no-store (before the method
     check); API paths are never swallowed by the fallback;
   - the pathname is the WHATWG URL pathname: dot segments
     (including %2e forms) resolve, empty segments and trailing
     slashes survive, backslashes are separators, and percent
     encoding is preserved for asset lookup / classification. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par104: " ^ name)

let shell = "<html><body>par104 shell</body></html>"
let app_js = "console.log('par104')"

let handler _ _ _ = None

let req ?(method_ = "GET") ?(headers = []) path : Http_server.request =
  { method_; path; query = []; headers; body = "" }

let call ?password ?method_ ?headers path =
  Http_server.handle ?password ~handler (req ?method_ ?headers path)

let header name response = List.assoc_opt name response.Http_server.headers

let () =
  Http_server.register_web_assets
    ~files:[ ("index.html", shell); ("assets/app.js", app_js) ]
    ~brotli:[];
  Http_server.register_web_disk_root "";
  (* old v1 paths fall back to the shell *)
  List.iter
    (fun path ->
      let r = call path in
      check ("v1 shell " ^ path) (r.status = 200 && r.body = shell);
      check ("v1 html " ^ path) (header "content-type" r = Some "text/html");
      check ("v1 no-cache " ^ path)
        (header "cache-control" r = Some "no-cache");
      check ("v1 nosniff " ^ path)
        (header "x-content-type-options" r = Some "nosniff");
      check ("v1 csp " ^ path)
        (header "content-security-policy" r <> None);
      check ("v1 etag " ^ path) (header "etag" r <> None))
    [
      "/";
      "/doc";
      "/session";
      "/session/ses_123/message";
      "/config";
      "/provider";
      "/project";
      "/global/health";
      "/event";
      "/find";
      "/file";
      "/permission";
      "/mcp";
      "/agent";
      "/command";
      "/skill";
      "/lsp";
      "/formatter";
      "/log";
      "/instance/dispose";
      "/workspace/example.js";
      "/auth";
      "/API/info";
      "/openapi.json/";
    ];
  (* shell before authentication; API paths still authenticate *)
  let r = call ~password:"secret" "/session" in
  check "v1 shell before auth" (r.status = 200 && r.body = shell);
  let r = call ~password:"secret" ~method_:"POST" "/session" in
  check "v1 POST 405 before auth" (r.status = 405 && r.body = "");
  List.iter
    (fun path ->
      let r = call ~password:"secret" path in
      check ("api auth " ^ path) (r.status = 401);
      let r = call path in
      check ("api 404 " ^ path) (r.status = 404 && r.body = ""))
    [ "/api"; "/api/missing"; "/auth/"; "/auth/connect" ];
  let r = call ~password:"secret" "/openapi.json" in
  check "openapi auth" (r.status = 401);
  let r = call "/openapi.json" in
  check "openapi doc not shell" (r.status = 200 && r.body <> shell);
  (* methods: fallback and existing assets 405, missing static
     assets 404 no-store regardless of method *)
  let r = call ~method_:"POST" "/assets/app.js" in
  check "asset POST 405" (r.status = 405 && r.body = "");
  let r = call ~method_:"DELETE" "/assets/missing.js" in
  check "missing static DELETE 404"
    (r.status = 404 && r.body = ""
    && header "cache-control" r = Some "no-store");
  let r = call ~method_:"HEAD" "/session" in
  check "v1 HEAD 200 empty"
    (r.status = 200 && r.body = ""
    && header "content-type" r = Some "text/html"
    && header "etag" r <> None);
  let r = call ~method_:"HEAD" "/assets/app.js" in
  check "asset HEAD 200 empty"
    (r.status = 200 && r.body = ""
    && header "content-type" r = Some "text/javascript");
  (* ETag revalidation, but the method check wins over 304 *)
  let etag = Option.get (header "etag" (call "/session")) in
  let r = call ~headers:[ ("if-none-match", etag) ] "/session" in
  check "shell 304" (r.status = 304 && r.body = "");
  let r = call ~headers:[ ("if-none-match", "W/" ^ etag) ] "/session" in
  check "shell weak 304" (r.status = 304);
  let r = call ~headers:[ ("if-none-match", "*") ] "/session" in
  check "shell star 304" (r.status = 304);
  let r =
    call ~method_:"POST" ~headers:[ ("if-none-match", etag) ] "/session"
  in
  check "POST beats 304" (r.status = 405);
  (* WHATWG pathname: dot segments, empty segments, trailing
     slash, backslashes, authority forms *)
  let r = call "/x/../assets/app.js" in
  check "dot segment to asset" (r.status = 200 && r.body = app_js);
  let r = call "/assets/../secret" in
  check "dot segment out of static" (r.status = 200 && r.body = shell);
  let r = call "/api/../info" in
  check "api dot out is shell" (r.status = 200 && r.body = shell);
  let r = call "/api//../info" in
  check "empty segment dot stays api" (r.status = 404 && r.body = "");
  let r = call "/./api/info" in
  check "leading dot api" (r.status = 404 && r.body = "");
  let r = call "/assets/" in
  check "static trailing slash 404"
    (r.status = 404 && header "cache-control" r = Some "no-store");
  let r = call "/assets/app.js/.." in
  check "asset dotdot static 404" (r.status = 404 && r.body = "");
  let r = call "//api/info" in
  check "double slash api branch" (r.status = 404 && r.body = "");
  let r = call "//a:b/api/info" in
  check "malformed authority api branch" (r.status = 404 && r.body = "");
  let r = call "/\\api/info" in
  check "slash-backslash authority shell" (r.status = 200 && r.body = shell);
  let r = call "/api\\info" in
  check "backslash api separator" (r.status = 404 && r.body = "");
  let r = call "\\api\\info" in
  check "leading backslash api" (r.status = 404 && r.body = "");
  (* percent encoding survives into pathname classification and
     asset lookup *)
  let r = call "/assets/%61pp.js" in
  check "encoded asset name static 404"
    (r.status = 404 && header "cache-control" r = Some "no-store");
  let r = call "/%61ssets/app.js" in
  check "encoded static prefix shell" (r.status = 200 && r.body = shell);
  let r = call "/openapi%2ejson" in
  check "encoded openapi shell" (r.status = 200 && r.body = shell);
  let r = call "/assets/%2e%2e/secret" in
  check "encoded dotdot shell" (r.status = 200 && r.body = shell);
  let r = call "/%2e/api/info" in
  check "encoded dot api" (r.status = 404 && r.body = "");
  (* end to end through request parsing: the raw target decides *)
  let raw_call target =
    match
      Http_server.parse_request
        ("GET " ^ target
       ^ " HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n")
    with
    | Ok request -> Http_server.handle ~handler request
    | Error message -> failwith ("par104 parse " ^ target ^ ": " ^ message)
  in
  let r = raw_call "/assets/%61pp.js" in
  check "raw encoded asset 404" (r.status = 404 && r.body = "");
  let r = raw_call "/%61pi/info" in
  check "raw encoded api shell" (r.status = 200 && r.body = shell);
  let r = raw_call "/assets/app.js" in
  check "raw asset 200" (r.status = 200 && r.body = app_js);
  let r = raw_call "/session?x=1" in
  check "raw v1 query shell" (r.status = 200 && r.body = shell);
  (* explicit disk bundle without favicon.ico: not a static
     asset in the original, so it falls back to that shell *)
  let dir = Filename.temp_file "par104web" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let channel = open_out_bin (Filename.concat dir "index.html") in
  output_string channel "<html>disk shell</html>";
  close_out channel;
  Http_server.register_web_disk_root dir;
  let r = call "/favicon.ico" in
  check "disk favicon fallback"
    (r.status = 200 && r.body = "<html>disk shell</html>");
  Http_server.register_web_disk_root "";
  Sys.remove (Filename.concat dir "index.html");
  Unix.rmdir dir;
  (* mime-types lookup is case-insensitive; br q=0. is zero *)
  check "mime upper png"
    (Server9.asset_content_type "x.PNG" = "image/png");
  check "mime upper js"
    (Server9.asset_content_type "x.JS" = "text/javascript");
  check "brotli q=0. rejected"
    (not (Server9.accepts_brotli (Some "br;q=0.")));
  Http_server.register_web_assets ~files:Web_bundle.files ~brotli:[];
  print_endline "par104 ok"
