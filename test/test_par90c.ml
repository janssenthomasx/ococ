(* par90c: sqrequest cross-origin redirect credential-header
   stripping. Fetch only mandates deleting Authorization, but
   providers authenticate with api-key style headers; none of
   them (nor Cookie) may leak to a redirect target on another
   origin, while ordinary headers, 307/308 method+body, and
   same-origin hops keep fetch semantics. Spawns the built
   sqrequest binary against local fork servers (two ports =
   two origins); skips loudly when the binary is absent, same
   convention as test_par26. *)

let check name cond =
  if not cond then failwith ("par90c: " ^ name)

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub hay i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let contains_ci hay needle =
  contains (String.lowercase_ascii hay)
    (String.lowercase_ascii needle)

let find_binary () =
  let candidates =
    (match Sys.getenv_opt "SQREQUEST_BIN" with
     | Some p -> [ p ]
     | None -> [])
    @ [
        Filename.concat
          (Filename.dirname Sys.executable_name)
          "../sqrequest/sqrequest.exe";
        "sqrequest/sqrequest";
        "_build/default/sqrequest/sqrequest.exe";
      ]
  in
  List.find_opt
    (fun p ->
      try
        Unix.access p [ Unix.X_OK ];
        true
      with Unix.Unix_error _ -> false)
    candidates

let write_all fd s =
  let b = Bytes.unsafe_of_string s in
  let rec go off =
    if off < Bytes.length b then
      go (off + Unix.write fd b off (Bytes.length b - off))
  in
  go 0

let read_all fd =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 65536 in
  let rec go () =
    let n = Unix.read fd chunk 0 (Bytes.length chunk) in
    if n > 0 then begin
      Buffer.add_subbytes buf chunk 0 n;
      go ()
    end
  in
  go ();
  Buffer.contents buf

let read_head fd =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec go () =
    let s = Buffer.contents buf in
    let rec find i =
      if i + 4 > String.length s then None
      else if String.sub s i 4 = "\r\n\r\n" then Some i
      else find (i + 1)
    in
    match find 0 with
    | Some i ->
        ( String.sub s 0 i,
          String.sub s (i + 4) (String.length s - i - 4) )
    | None ->
        let n = Unix.read fd chunk 0 (Bytes.length chunk) in
        if n = 0 then (Buffer.contents buf, "")
        else begin
          Buffer.add_subbytes buf chunk 0 n;
          go ()
        end
  in
  go ()

(* Read one full request (head + content-length body). *)
let read_request fd =
  let head, leftover = read_head fd in
  let content_length =
    String.split_on_char '\n' head
    |> List.find_map (fun line ->
           let line = String.trim line in
           let lower = String.lowercase_ascii line in
           if contains lower "content-length:" then
             match String.split_on_char ':' line with
             | _ :: v :: _ -> int_of_string_opt (String.trim v)
             | _ -> None
           else None)
    |> Option.value ~default:0
  in
  let body = Buffer.create content_length in
  Buffer.add_string body leftover;
  let chunk = Bytes.create 4096 in
  while Buffer.length body < content_length do
    let n = Unix.read fd chunk 0 (Bytes.length chunk) in
    if n = 0 then failwith "par90c: eof in request body";
    Buffer.add_subbytes body chunk 0 n
  done;
  head ^ "\r\n\r\n" ^ Buffer.contents body

let respond fd status headers body =
  write_all fd
    (Printf.sprintf "HTTP/1.1 %s\r\n%sContent-Length: %d\r\n\r\n%s"
       status
       (headers
        |> List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n")
        |> String.concat "")
       (String.length body) body)

let listen_loopback () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt fd Unix.SO_REUSEADDR true;
  Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen fd 16;
  let port =
    match Unix.getsockname fd with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> failwith "par90c: no port"
  in
  (fd, port)

let server_pids = ref []

let fork_server_on listen_fd port handler =
  match Unix.fork () with
  | 0 ->
      (try
         while true do
           let fd, _ = Unix.accept listen_fd in
           (try handler fd with _ -> ());
           (try Unix.close fd with _ -> ())
         done
       with _ -> ());
      exit 0
  | pid ->
      Unix.close listen_fd;
      server_pids := pid :: !server_pids;
      (port, pid)

let kill pid =
  (try Unix.kill pid Sys.sigkill with _ -> ());
  ignore (Unix.waitpid [] pid)

let proxy_env_names =
  [ "http_proxy"; "HTTP_PROXY"; "https_proxy"; "HTTPS_PROXY";
    "all_proxy"; "ALL_PROXY"; "no_proxy"; "NO_PROXY" ]

let run_sq binary ~meta ~body =
  let env =
    Unix.environment () |> Array.to_list
    |> List.filter (fun kv ->
           match String.index_opt kv '=' with
           | Some i ->
               not
                 (List.mem (String.sub kv 0 i) proxy_env_names)
           | None -> true)
    |> Array.of_list
  in
  let in_r, in_w = Unix.pipe ~cloexec:true () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_r, err_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process_env binary
      [| binary; "--curl-compat" |]
      env in_r out_w err_w
  in
  Unix.close in_r;
  Unix.close out_w;
  Unix.close err_w;
  write_all in_w (meta ^ "\n" ^ body);
  Unix.close in_w;
  let stdout = read_all out_r in
  Unix.close out_r;
  let stderr = read_all err_r in
  Unix.close err_r;
  let _, status = Unix.waitpid [] pid in
  let code =
    match status with Unix.WEXITED n -> n | _ -> -1
  in
  (code, stdout, stderr)

(* Every credential header spelling providers use, each with a
   unique marker value so leakage is checked by value. *)
let secret_headers =
  [ "Authorization"; "Proxy-Authorization"; "Cookie"; "Cookie2";
    "X-Api-Key"; "api-key"; "apikey"; "X-Goog-Api-Key";
    "xi-api-key"; "X-Portkey-Api-Key"; "X-Provider-API-Keys";
    "cf-aig-authorization"; "Ocp-Apim-Subscription-Key";
    "X-Amz-Security-Token"; "X-Auth-Token"; "X-Access-Token";
    "X-Bf-Vk"; "X-Azure-Custom-Key" ]
  |> List.mapi (fun i name ->
         (name, Printf.sprintf "sekrit-%d-%s" i name))

let ordinary_headers =
  [ ("X-Request-Id", "req-90c"); ("X-Custom-Trace", "trace-90c");
    ("Content-Type", "application/json") ]

let meta url meth headers =
  let hs =
    headers
    |> List.map (fun (k, v) -> Printf.sprintf "\"%s\":\"%s\"" k v)
    |> String.concat ","
  in
  Printf.sprintf "{\"url\":\"%s\",\"method\":\"%s\",\"headers\":{%s}}"
    url meth hs

let () =
  match find_binary () with
  | None ->
      print_string
        "test_par90c: sqrequest binary not found, skipping\n"
  | Some binary ->
      at_exit (fun () ->
          List.iter
            (fun pid ->
              try Unix.kill pid Sys.sigkill with _ -> ())
            !server_pids);
      let tmp =
        Filename.temp_file "par90c" "" |> fun f ->
        Unix.unlink f;
        Unix.mkdir f 0o755;
        f
      in
      let capture_path name = Filename.concat tmp name in
      let record name text =
        let oc =
          open_out_gen
            [ Open_append; Open_creat; Open_text ]
            0o644 (capture_path name)
        in
        output_string oc text;
        output_string oc "\n@@@\n";
        close_out oc
      in
      let records name =
        let s =
          try
            let ic = open_in (capture_path name) in
            let s = read_all (Unix.descr_of_in_channel ic) in
            close_in ic;
            s
          with _ -> ""
        in
        (* split on the record separator *)
        let sep = "\n@@@\n" in
        let rec go acc start i =
          if i + String.length sep > String.length s then
            List.rev (String.sub s start (String.length s - start) :: acc)
          else if String.sub s i (String.length sep) = sep then
            go (String.sub s start (i - start) :: acc)
              (i + String.length sep)
              (i + String.length sep)
          else go acc start (i + 1)
        in
        go [] 0 0
        |> List.filter (fun r -> String.trim r <> "")
      in
      let record_for name case_id =
        match
          List.find_opt
            (fun r -> contains_ci r ("x-case-id: " ^ case_id))
            (records name)
        with
        | Some r -> r
        | None -> failwith ("par90c: no capture for " ^ case_id)
      in
      let origin_listen, origin_port_v = listen_loopback () in
      let other_listen, other_port_v = listen_loopback () in
      let other_port = ref other_port_v in
      let origin_handler fd =
        let req = read_request fd in
        record "origin" req;
        let path =
          match String.split_on_char ' ' req with
          | _ :: p :: _ -> p
          | _ -> "/"
        in
        match path with
        | "/redir-cross-307" ->
            respond fd "307 Temporary Redirect"
              [ ( "Location",
                  Printf.sprintf "http://127.0.0.1:%d/target"
                    !other_port ) ]
              ""
        | "/redir-cross-302" ->
            respond fd "302 Found"
              [ ( "Location",
                  Printf.sprintf "http://127.0.0.1:%d/target"
                    !other_port ) ]
              ""
        | "/redir-same-307" ->
            respond fd "307 Temporary Redirect"
              [ ("Location", "/target") ] ""
        | "/redir-same-302" ->
            respond fd "302 Found" [ ("Location", "/target") ] ""
        | _ -> respond fd "200 OK" [] "origin-ok"
      in
      let other_handler fd =
        let req = read_request fd in
        record "other" req;
        respond fd "200 OK" [] "other-ok"
      in
      let p1, pid1 =
        fork_server_on origin_listen origin_port_v origin_handler
      in
      let _p2, pid2 =
        fork_server_on other_listen other_port_v other_handler
      in
      let origin_url path =
        Printf.sprintf "http://127.0.0.1:%d%s" p1 path
      in
      let run_case case_id path body =
        let headers =
          secret_headers @ ordinary_headers
          @ [ ("X-Case-Id", case_id) ]
        in
        let code, out, err =
          run_sq binary
            ~meta:(meta (origin_url path) "POST" headers)
            ~body
        in
        check (case_id ^ " exit 0 (stderr: " ^ err ^ ")")
          (code = 0);
        out
      in
      let check_no_secrets case_id captured =
        List.iter
          (fun (name, value) ->
            check
              (case_id ^ " strips " ^ name)
              (not (contains captured value)
               && not (contains_ci captured (name ^ ":"))))
          secret_headers
      in
      let check_secrets_kept case_id captured =
        List.iter
          (fun (name, value) ->
            check (case_id ^ " keeps " ^ name)
              (contains captured value))
          secret_headers
      in
      let check_ordinary case_id captured =
        List.iter
          (fun (name, value) ->
            check (case_id ^ " keeps ordinary " ^ name)
              (contains captured value))
          ordinary_headers
      in
      (* --- 307 cross-origin: credentials stripped, ordinary
             headers + method + body preserved --- *)
      let out =
        run_case "cross307" "/redir-cross-307" "{\"q\":\"payload-307\"}"
      in
      check "cross307 body ok" (contains out "other-ok");
      let cap = record_for "other" "cross307" in
      check_no_secrets "cross307" cap;
      check_ordinary "cross307" cap;
      check "cross307 method preserved"
        (contains cap "POST /target HTTP/1.1");
      check "cross307 body preserved"
        (contains cap "payload-307");
      (* first hop did carry the credentials *)
      check_secrets_kept "cross307 first hop"
        (record_for "origin" "cross307");
      (* --- 302 cross-origin: GET rewrite, body + content
             headers dropped, credentials stripped, ordinary
             non-content headers kept --- *)
      let out =
        run_case "cross302" "/redir-cross-302" "{\"q\":\"payload-302\"}"
      in
      check "cross302 body ok" (contains out "other-ok");
      let cap = record_for "other" "cross302" in
      check_no_secrets "cross302" cap;
      check "cross302 method rewritten to GET"
        (contains cap "GET /target HTTP/1.1");
      check "cross302 body dropped"
        (not (contains cap "payload-302"));
      check "cross302 content-type dropped"
        (not (contains_ci cap "content-type:"));
      check "cross302 ordinary kept"
        (contains cap "req-90c" && contains cap "trace-90c");
      (* --- 307 same-origin: nothing stripped, method + body
             preserved. The /target capture is the origin record
             whose request line is POST /target. --- *)
      let out =
        run_case "same307" "/redir-same-307" "{\"q\":\"payload-same\"}"
      in
      check "same307 body ok" (contains out "origin-ok");
      let cap =
        match
          List.find_opt
            (fun r ->
              contains_ci r "x-case-id: same307"
              && contains r "POST /target HTTP/1.1")
            (records "origin")
        with
        | Some r -> r
        | None -> failwith "par90c: no same307 target capture"
      in
      (* Proxy-Authorization is the one exception: it belongs
         to the proxy leg and is dropped on every hop. *)
      List.iter
        (fun (name, value) ->
          if name = "Proxy-Authorization" then
            check "same307 drops proxy-authorization"
              (not (contains cap value))
          else
            check ("same307 keeps " ^ name) (contains cap value))
        secret_headers;
      check_ordinary "same307" cap;
      check "same307 body preserved" (contains cap "payload-same");
      (* --- 302 same-origin: credentials kept, GET rewrite --- *)
      let out =
        run_case "same302" "/redir-same-302" "{\"q\":\"payload-s302\"}"
      in
      check "same302 body ok" (contains out "origin-ok");
      let cap =
        match
          List.find_opt
            (fun r ->
              contains_ci r "x-case-id: same302"
              && contains r "GET /target HTTP/1.1")
            (records "origin")
        with
        | Some r -> r
        | None -> failwith "par90c: no same302 target capture"
      in
      List.iter
        (fun (name, value) ->
          if name <> "Proxy-Authorization" then
            check ("same302 keeps " ^ name) (contains cap value))
        secret_headers;
      check "same302 body dropped"
        (not (contains cap "payload-s302"));
      kill pid1;
      kill pid2;
      print_string "test_par90c ok\n"
