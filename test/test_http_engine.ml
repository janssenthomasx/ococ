(* Http_engine: generic HTTP call sites run through sqrequest
   (curl fallback only). Local HTTP server + the real sqrequest
   binary (OPENCODE_SQREQUEST), PATH without curl for the
   sqrequest cases; a fake curl proves custom curl_path pinning. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let check name cond =
  if not cond then failwith ("FAIL " ^ name) else Printf.printf "ok %s\n%!" name

(* One-shot HTTP server: captures the request, replies by path. *)
let serve_once () =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 1;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> failwith "sockname"
  in
  let captured = ref "" in
  let thread =
    Thread.create
      (fun () ->
        let client, _ = Unix.accept sock in
        let buf = Buffer.create 4096 in
        let chunk = Bytes.create 4096 in
        let header_end () =
          let s = Buffer.contents buf in
          let rec find i =
            if i + 4 <= String.length s && String.sub s i 4 = "\r\n\r\n" then
              Some (i + 4)
            else if i < String.length s then find (i + 1)
            else None
          in
          find 0
        in
        let content_length s =
          String.split_on_char '\n' s
          |> List.find_map (fun line ->
                 let line = String.trim line in
                 let lower = String.lowercase_ascii line in
                 if
                   String.length lower > 15
                   && String.sub lower 0 15 = "content-length:"
                 then
                   int_of_string_opt
                     (String.trim
                        (String.sub line 15 (String.length line - 15)))
                 else None)
          |> Option.value ~default:0
        in
        let rec loop () =
          match header_end () with
          | Some head_len
            when Buffer.length buf
                 >= head_len + content_length (Buffer.contents buf) ->
              ()
          | _ -> (
              match Unix.read client chunk 0 (Bytes.length chunk) with
              | 0 -> ()
              | n ->
                  Buffer.add_subbytes buf chunk 0 n;
                  loop ())
        in
        loop ();
        captured := Buffer.contents buf;
        let request = !captured in
        let response =
          if contains request " /redirect " then
            "HTTP/1.1 302 Found\r\nlocation: /target\r\ncontent-length: \
             0\r\nconnection: close\r\n\r\n"
          else if contains request " /target " then
            "HTTP/1.1 200 OK\r\ncontent-type: text/plain\r\n\
             content-length: 6\r\nconnection: close\r\n\r\ntarget"
          else
            "HTTP/1.1 200 OK\r\ncontent-type: application/json\r\n\
             content-length: 2\r\nconnection: close\r\n\r\n{}"
        in
        ignore
          (Unix.write_substring client response 0 (String.length response));
        Unix.close client;
        Unix.close sock)
      ()
  in
  (port, captured, thread)

let sqrequest_path () =
  (* _build/default/test/test_http_engine.exe -> ../sqrequest *)
  let exe = Sys.executable_name in
  let candidate =
    Filename.concat
      (Filename.dirname (Filename.dirname exe))
      "sqrequest/sqrequest.exe"
  in
  if Sys.file_exists candidate then candidate
  else
    match Sys.getenv_opt "OPENCODE_SQREQUEST" with
    | Some path -> path
    | None -> failwith ("sqrequest binary not found at " ^ candidate)

let () =
  let sq = sqrequest_path () in
  Unix.putenv "OPENCODE_SQREQUEST" sq;
  Unix.putenv "OPENCODE_TRANSPORT" "sqrequest";
  (* No curl on PATH: sqrequest cases must not need it. *)
  let old_path = Sys.getenv_opt "PATH" in
  Unix.putenv "PATH" "/nonexistent";

  (* POST with body + duplicate headers through sqrequest *)
  let port, captured, thread = serve_once () in
  let result =
    Http_engine.request ~method_:"POST"
      ~url:(Printf.sprintf "http://127.0.0.1:%d/echo" port)
      ~headers:
        [
          ("content-type", "application/json");
          ("x-dup", "a");
          ("x-dup", "b");
          ("expect", "");
        ]
      ~body:(Some "{\"a\":1}") ~redirects:0
      ~curl_argv:(fun _ -> failwith "curl must not run")
      ()
  in
  Thread.join thread;
  check "sq post ok"
    (match result with
     | Ok collected ->
         collected.status = Unix.WEXITED 0
         && (match Http_engine.split_head collected.raw with
             | Some (200, _, "{}") -> true
             | _ -> false)
     | Error _ -> false);
  check "sq post body+length"
    (contains !captured "{\"a\":1}"
    && contains (String.lowercase_ascii !captured) "content-length: 7");
  check "sq duplicate headers merged" (contains !captured "a, b");
  check "sq empty expect dropped"
    (not (contains (String.lowercase_ascii !captured) "expect:"));

  (* Bodyless POST sends Content-Length: 0 *)
  let port, captured, thread = serve_once () in
  let result =
    Oauth_exec.curl_transport
      {
        Oauth_exec.meth = "POST";
        url = Printf.sprintf "http://127.0.0.1:%d/hex" port;
        headers = [ ("content-type", "application/json") ];
        body = "";
      }
  in
  Thread.join thread;
  check "oauth bodyless post ok"
    (match result with Ok r -> r.status = 200 | Error _ -> false);
  check "oauth bodyless content-length 0"
    (contains (String.lowercase_ascii !captured) "content-length: 0");

  (* Redirect budget: 0 = manual 302, 20 = followed *)
  let port, _captured, thread = serve_once () in
  let result =
    Http_engine.request ~method_:"GET"
      ~url:(Printf.sprintf "http://127.0.0.1:%d/redirect" port)
      ~headers:[] ~body:None ~redirects:0
      ~curl_argv:(fun _ -> failwith "curl must not run")
      ()
  in
  Thread.join thread;
  check "redirects 0 manual"
    (match result with
     | Ok collected -> (
         match Http_engine.split_head collected.raw with
         | Some (302, headers, _) ->
             List.assoc_opt "location" headers = Some "/target"
         | _ -> false)
     | Error _ -> false);
  (* Following needs a second accept; serve target on a fresh port
     is not the redirect target, so use a two-connection server via
     two serve_once calls is racy -- instead verify the meta field
     reaches sqrequest by following to a same-server path. *)
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 4;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> failwith "sockname"
  in
  let server =
    Thread.create
      (fun () ->
        for _ = 1 to 2 do
          let client, _ = Unix.accept sock in
          let chunk = Bytes.create 4096 in
          let n = Unix.read client chunk 0 (Bytes.length chunk) in
          let request = Bytes.sub_string chunk 0 n in
          let response =
            if contains request " /redirect " then
              "HTTP/1.1 302 Found\r\nlocation: /target\r\n\
               content-length: 0\r\nconnection: close\r\n\r\n"
            else
              "HTTP/1.1 200 OK\r\ncontent-length: 6\r\nconnection: \
               close\r\n\r\ntarget"
          in
          ignore
            (Unix.write_substring client response 0
               (String.length response));
          Unix.close client
        done;
        Unix.close sock)
      ()
  in
  let result =
    Http_engine.request ~method_:"GET"
      ~url:(Printf.sprintf "http://127.0.0.1:%d/redirect" port)
      ~headers:[] ~body:None ~redirects:20
      ~curl_argv:(fun _ -> failwith "curl must not run")
      ()
  in
  Thread.join server;
  check "redirects 20 followed"
    (match result with
     | Ok collected -> (
         match Http_engine.split_head collected.raw with
         | Some (200, _, "target") -> true
         | _ -> false)
     | Error _ -> false);

  (* Webfetch through sqrequest (no curl on PATH) *)
  let port, _captured, thread = serve_once () in
  let result =
    Tool_web.Webfetch.execute ~authorize:(fun _ -> Ok ())
      ~assert_not_denied:(fun _ -> Ok ())
      {
        Tool_web.Webfetch.url =
          Printf.sprintf "http://127.0.0.1:%d/target" port;
        format = Tool_web.Webfetch.Text;
        timeout = Some 5.;
      }
  in
  Thread.join thread;
  check "webfetch via sqrequest"
    (match result with Ok r -> r.content = "target" | Error _ -> false);

  (* Custom curl_path pins curl even with sqrequest available *)
  let dir = Filename.temp_file "http-engine" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let fake = Filename.concat dir "curl" in
  let oc = open_out fake in
  output_string oc
    "#!/bin/sh\nprintf 'HTTP/1.1 200 OK\\r\\ncontent-length: \
     4\\r\\n\\r\\nfake'\n";
  close_out oc;
  Unix.chmod fake 0o755;
  (match old_path with Some path -> Unix.putenv "PATH" path | None -> ());
  let result =
    Http_engine.request ~curl_path:fake ~method_:"GET"
      ~url:"http://127.0.0.1:1/" ~headers:[] ~body:None ~redirects:0
      ~curl_argv:(fun _ -> [ fake; "-sS"; "-i"; "http://127.0.0.1:1/" ])
      ()
  in
  check "custom curl_path pins curl"
    (match result with
     | Ok collected ->
         collected.engine = Sqrequest.Curl && contains collected.raw "fake"
     | Error _ -> false);

  (* OPENCODE_TRANSPORT=curl pins curl *)
  Unix.putenv "OPENCODE_TRANSPORT" "curl";
  check "transport=curl resolves curl"
    (Sqrequest.resolve ~curl_path:"curl" = Sqrequest.Curl);
  Unix.putenv "OPENCODE_TRANSPORT" "sqrequest";
  check "transport=sqrequest resolves sqrequest"
    (match Sqrequest.resolve ~curl_path:"curl" with
     | Sqrequest.Sqrequest _ -> true
     | Sqrequest.Curl -> false);

  (* deps: curl optional, sqlite3 required *)
  check "curl optional in deps"
    (List.exists
       (fun (d : Deps.dep) -> d.name = "curl" && not d.required)
       Deps.optional_deps
    && not
         (List.exists
            (fun (d : Deps.dep) -> d.name = "curl")
            Deps.required_deps));

  print_endline "test_http_engine ok"
