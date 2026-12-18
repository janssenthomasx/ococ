open Ocaml_opencode_lib

let check name cond = if not cond then failwith name

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  go 0

let request ?(method_ = "GET") ?(headers = []) ?(body = "") path =
  let path, query = Http_server.split_target path in
  {
    Http_server.method_;
    path = Http_server.percent_decode_path path;
    query;
    headers;
    body;
  }

let handler _ _ _ =
  Some { Http_server.status = 200; headers = []; body = "{}" }

let () =
  (* RequestSite: cross-site navigate to /api rejected, artifact exempt *)
  let cross =
    Http_server.handle ~handler
      (request
         ~headers:
           [ ("sec-fetch-site", "cross-site");
             ("sec-fetch-mode", "navigate") ]
         "/api/info")
  in
  check "request-site 403" (cross.status = 403);
  check "request-site message"
    (contains cross.body "Cross-site requests to the API are not allowed");
  let artifact =
    Http_server.handle ~handler
      (request
         ~headers:
           [ ("sec-fetch-site", "cross-site");
             ("sec-fetch-mode", "navigate") ]
         "/api/experimental/artifacts/art_1/view/index.html")
  in
  check "request-site artifact exempt" (artifact.status <> 403);
  let same_origin =
    Http_server.handle ~handler
      (request
         ~headers:
           [ ("sec-fetch-site", "same-site");
             ("origin", "http://localhost:4096");
             ("host", "localhost:4096") ]
         "/api/info")
  in
  check "request-site same host passes" (same_origin.status = 200);

  (* 415 only for payload routes *)
  let no_payload =
    Http_server.handle ~handler
      (request ~method_:"POST"
         ~headers:[ ("content-type", "text/plain") ] ~body:"hello"
         "/api/location/reload")
  in
  check "415 skipped no-payload" (no_payload.status = 200);
  let payload =
    Http_server.handle ~handler
      (request ~method_:"POST"
         ~headers:[ ("content-type", "text/plain") ] ~body:"hello"
         "/api/session")
  in
  check "415 payload route" (payload.status = 415);

  (* parse_request: version/host/header/CL/chunked/dup merge *)
  (match
     Http_server.parse_request
       "GET /api/info HTTP/9.9\r\nHost: x\r\n\r\n"
   with
   | Error _ -> ()
   | Ok _ -> failwith "bad version accepted");
  (match Http_server.parse_request "GET /api/info HTTP/1.1\r\n\r\n" with
   | Error _ -> ()
   | Ok _ -> failwith "missing host accepted");
  (match
     Http_server.parse_request
       "GET / HTTP/1.1\r\nHost: x\r\nBadLine\r\n\r\n"
   with
   | Error _ -> ()
   | Ok _ -> failwith "bad header line accepted");
  (match
     Http_server.parse_request
       "POST /x HTTP/1.1\r\nHost: x\r\nContent-Length: 3\r\n\
        Content-Length: 4\r\n\r\nabc"
   with
   | Error _ -> ()
   | Ok _ -> failwith "conflicting CL accepted");
  (match
     Http_server.parse_request
       "POST /x HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n\
        3\r\nabc\r\n2\r\nde\r\n0\r\n\r\n"
   with
   | Ok req -> check "chunked body" (req.body = "abcde")
   | Error e -> failwith ("chunked parse: " ^ e));
  (match
     Http_server.parse_request
       "POST /x HTTP/1.1\r\nHost: x\r\nContent-Length: 3\r\n\r\nabcdef"
   with
   | Ok req -> check "CL truncate" (req.body = "abc")
   | Error e -> failwith e);
  (match
     Http_server.parse_request
       "POST /x HTTP/1.1\r\nHost: x\r\nContent-Length: 10\r\n\r\nabc"
   with
   | Error _ -> ()
   | Ok _ -> failwith "truncated body accepted");
  (match
     Http_server.parse_request
       "GET / HTTP/1.1\r\nHost: x\r\nCookie: a=1\r\nCookie: b=2\r\n\r\n"
   with
   | Ok req ->
       check "cookie merge"
         (Http_server.header req "cookie" = Some "a=1; b=2")
   | Error e -> failwith e);

  (* render: Date, keep-alive, reason phrases *)
  let rendered =
    Http_server.render_response ~keep_alive:true
      { Http_server.status = 206; headers = []; body = "x" }
  in
  check "206 reason" (contains rendered "206 Partial Content");
  check "date header" (contains rendered "date: ");
  check "keep-alive" (contains rendered "connection: keep-alive");
  check "416 reason" (Http_server.reason 416 = "Range Not Satisfiable");
  check "413 reason" (Http_server.reason 413 = "Payload Too Large");
  check "431 reason"
    (Http_server.reason 431 = "Request Header Fields Too Large");
  check "keep-alive 1.0 close"
    (not
       (Http_server.keep_alive_of_request
          (request ~headers:[ ("x-http-version", "HTTP/1.0") ] "/")));
  check "keep-alive close token"
    (not
       (Http_server.keep_alive_of_request
          (request ~headers:[ ("connection", "close") ] "/")));

  (* gzip negotiation, no-transform respected *)
  let big = String.make 4096 'a' in
  let big_handler _ _ _ =
    Some { Http_server.status = 200; headers = []; body = big }
  in
  let gz =
    Http_server.handle ~handler:big_handler
      (request ~headers:[ ("accept-encoding", "gzip") ] "/api/info")
  in
  check "gzip encoding"
    (List.assoc_opt "content-encoding" gz.headers = Some "gzip");
  check "gzip smaller" (String.length gz.body < String.length big);
  let no_transform_handler _ _ _ =
    Some
      {
        Http_server.status = 200;
        headers = [ ("cache-control", "private, no-cache, no-transform") ];
        body = big;
      }
  in
  let plain =
    Http_server.handle ~handler:no_transform_handler
      (request ~headers:[ ("accept-encoding", "gzip") ] "/api/info")
  in
  check "no-transform identity"
    (List.assoc_opt "content-encoding" plain.headers = None);

  (* JS Number lexing *)
  check "js number exp" (Http_server.js_number_of_string "1e2" = Some 100.0);
  check "js number spaces" (Http_server.js_number_of_string " 5 " = Some 5.0);
  check "js number empty" (Http_server.js_number_of_string "" = Some 0.0);
  check "js number hex" (Http_server.js_number_of_string "0x10" = Some 16.0);
  check "js number underscore"
    (Http_server.js_number_of_string "1_0" = None);

  (* plugin builtin inventory *)
  check "builtin count" (List.length Plugin.builtin_ids = 117);
  let pre, post = Plugin.builtin_infos ~removes:[ "opencode.tool.*" ] in
  check "builtin remove wildcard"
    (not
       (List.exists
          (fun (info : Plugin.info) ->
            match info.id with
            | Some id ->
                String.length id > 14
                && String.sub id 0 14 = "opencode.tool."
            | None -> false)
          (pre @ post)));
  let pre, post = Plugin.builtin_infos ~removes:[ "*" ] in
  check "builtin remove all keeps guarded"
    (List.length (pre @ post) = 2);
  check "builtin features server"
    ((Plugin.builtin_info "opencode.agent").features.server);

  (* SSE chunked head *)
  let head = Server_sse.response_head in
  check "sse chunked" (contains head "transfer-encoding: chunked");
  check "sse keep-alive" (contains head "connection: keep-alive");
  check "chunk frame" (Server_sse.chunk_frame "abc" = "3\r\nabc\r\n");

  (* mime corrections *)
  check "ico mime"
    (Server9.asset_content_type "favicon.ico"
     = "image/vnd.microsoft.icon");
  check "md mime"
    (Server9.asset_content_type "x.md" = "text/markdown; charset=utf-8");
  check "favicon static" (Server9.is_static_asset_path "favicon.ico");

  print_endline "test_par59 ok"
