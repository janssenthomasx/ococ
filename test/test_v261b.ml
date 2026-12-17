open Ocaml_opencode_lib

(* opencode 2.6.1 fix-log audit B (system/service): bodyless POST
   Content-Length, >4KiB subprocess stdin, tabs persistence
   migration, XDG_STATE_HOME, serve version. *)

let check name cond = if not cond then failwith ("check failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let write_file path text =
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc

(* One-shot HTTP capture server: reads headers + Content-Length
   body, replies 200 {}. Returns (port, captured ref). *)
let capture_server () =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 1;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> assert false
  in
  let captured = ref "" in
  let thread =
    Thread.create
      (fun () ->
        let client, _ = Unix.accept sock in
        let buf = Buffer.create 4096 in
        let chunk = Bytes.create 8192 in
        let header_end () =
          let text = Buffer.contents buf in
          let rec find i =
            if i + 4 <= String.length text
               && String.sub text i 4 = "\r\n\r\n"
            then Some (i + 4)
            else if i < String.length text then find (i + 1)
            else None
          in
          find 0
        in
        let content_length text =
          String.split_on_char '\n' text
          |> List.find_map (fun line ->
                 let line = String.lowercase_ascii (String.trim line) in
                 if String.length line > 15
                    && String.sub line 0 15 = "content-length:"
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
        let response =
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

let () =
  (* --- bodyless POST sends Content-Length: 0 (#72112) --- *)
  let port, captured, thread = capture_server () in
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
  check "bodyless post ok"
    (match result with Ok response -> response.status = 200 | Error _ -> false);
  check "bodyless post content-length 0"
    (contains (String.lowercase_ascii !captured) "content-length: 0");

  (* --- large stdin payload arrives whole (#72058 class) --- *)
  let port, captured, thread = capture_server () in
  let big = String.make 300_000 'x' in
  let result =
    Oauth_exec.curl_transport
      {
        Oauth_exec.meth = "POST";
        url = Printf.sprintf "http://127.0.0.1:%d/big" port;
        headers = [ ("content-type", "text/plain") ];
        body = big;
      }
  in
  Thread.join thread;
  check "big post ok"
    (match result with Ok response -> response.status = 200 | Error _ -> false);
    check "big post whole body"
    (contains (String.lowercase_ascii !captured) "content-length: 300000"
    && String.length !captured > 300_000);

  (* provider transport headers always carry the length, incl. 0 *)
  (match
     Provider_transport.request_headers
       (Provider_transport.make_request ~url:"http://127.0.0.1/" ~body:"" ())
   with
   | Ok headers ->
       check "provider bodyless length"
         (List.assoc_opt "content-length" headers = Some "0")
   | Error _ -> check "provider bodyless length" false);

  (* --- tabs persistence migration (#72087 class) --- *)
  let dir = Filename.temp_file "v261b" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let path = Filename.concat dir "tabs.json" in
  let ids tabs =
    List.map (fun (tab : Tui_sidebar.tab) -> tab.session_id) tabs
  in
  write_file path {|[{"sessionID":"ses_old","title":"Old"}]|};
  check "legacy flat tabs"
    (ids (Tui_sidebar.load_stored_tabs ~path ~directory:"/proj" ())
    = [ "ses_old" ]);
  write_file path {|{"tabs":[{"sessionID":"ses_flat"}]}|};
  check "legacy tabs key"
    (ids (Tui_sidebar.load_stored_tabs ~path ~directory:"/proj" ())
    = [ "ses_flat" ]);
  write_file path {|{"global":[{"sessionID":"ses_g"}]}|};
  check "legacy global array"
    (ids
       (Tui_sidebar.load_stored_tabs ~path ~scope:"global"
          ~directory:"/proj" ())
    = [ "ses_g" ]);
  (* current shape round-trips, atomic save leaves no tmp *)
  Tui_sidebar.save_stored_tabs ~path ~directory:"/proj"
    [ Tui_sidebar.make_tab ~title:"New" "ses_new" ];
  check "tabs roundtrip"
    (ids (Tui_sidebar.load_stored_tabs ~path ~directory:"/proj" ())
    = [ "ses_new" ]);
  check "tabs save atomic" (not (Sys.file_exists (path ^ ".tmp")));

  (* --- XDG_STATE_HOME alignment (#72071) --- *)
  let paths =
    Global_paths.of_env (function
      | "HOME" -> Some "/home/u"
      | "XDG_STATE_HOME" -> Some "/state/x"
      | "XDG_DATA_HOME" -> Some "/data/x"
      | _ -> None)
  in
  check "xdg state" (paths.Global_paths.state = "/state/x/opencode");
  check "xdg data" (paths.Global_paths.data = "/data/x/opencode");

  (* --- serve version is the real release, not 0.0.1 (#72078) --- *)
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:"/proj" ~version:"2.5.1" store
  in
  (match Server_handlers.server_info ctx with
   | Ok response ->
       check "serve version" (contains response.Http_server.body "2.5.1");
       check "serve version not placeholder"
         (not (contains response.Http_server.body "0.0.1"))
   | Error _ -> check "serve version" false);

  print_endline "test_v261b ok"
