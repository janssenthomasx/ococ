(* sqrequest HTTP layer: streaming body, in-program decompression
   (Bun fetch contract), resident host frames + cancel.
   Spawns the built sqrequest binary against a local fork server.
   Binary discovery: $SQREQUEST_BIN, else the dune build output
   next to this test, else sqrequest/sqrequest from the repo
   root. Skips (loudly) when no binary is present so registering
   this test never breaks a build that did not build sqrequest;
   CI should build sqrequest and set SQREQUEST_BIN. *)
open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("sqhttp: " ^ name)

let plain =
  let buf = Buffer.create 3200 in
  for _ = 1 to 200 do
    Buffer.add_string buf "hello sqrequest "
  done;
  Buffer.contents buf

let of_hex hex =
  let n = String.length hex / 2 in
  String.init n (fun i ->
      Char.chr (int_of_string ("0x" ^ String.sub hex (2 * i) 2)))

let gzip_plain =
  of_hex
    "1f8b0800c5ff236b02ffedc7b10900200c00b0577caee050905afddf2bdc922d3332\
     d7e8da5137fa8ce9eeeeeeeeeefee90f2443ef0a800c0000"

let brotli_plain =
  of_hex "1b7f0cf88d946ede445d8616372741d8deaa97c76a001d90daad420000"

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

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub hay i ln = needle || go (i + 1))
  in
  go 0

let respond fd status headers body =
  let head =
    Printf.sprintf "HTTP/1.1 %s\r\n%sContent-Length: %d\r\n\r\n"
      status
      (headers
       |> List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n")
       |> String.concat "")
      (String.length body)
  in
  write_all fd head;
  write_all fd body

let serve listen_fd =
  while true do
    let fd, _ = Unix.accept listen_fd in
    (try
       let buf = Bytes.create 65536 in
       let n = Unix.read fd buf 0 (Bytes.length buf) in
       let req = Bytes.sub_string buf 0 n in
       let path =
         match String.split_on_char ' ' req with
         | _ :: p :: _ -> p
         | _ -> "/"
       in
       (match path with
        | "/plain" -> respond fd "200 OK" [] plain
        | "/gzip" ->
            respond fd "200 OK"
              [ ("Content-Encoding", "gzip") ]
              gzip_plain
        | "/br" ->
            respond fd "200 OK" [ ("Content-Encoding", "br") ]
              brotli_plain
        | "/slow" ->
            Unix.sleep 5;
            respond fd "200 OK" [] "slow"
        | _ -> respond fd "404 Not Found" [] "nf")
     with _ -> ());
    (try Unix.close fd with _ -> ())
  done

let spawn args =
  let in_r, in_w = Unix.pipe ~cloexec:true () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process (List.hd args) (Array.of_list args) in_r
      out_w Unix.stderr
  in
  Unix.close in_r;
  Unix.close out_w;
  (pid, in_w, out_r)

let () =
  (* codec: bunhost/sqrequest head headers are [[k,v],..] pairs *)
  (match
     Sqrequest.parse_response_frame
       "{\"id\":3,\"type\":\"head\",\"status\":200,\"headers\":\
        [[\"content-encoding\",\"gzip\"],[\"x-a\",\"1\"]]}"
   with
   | Some (Sqrequest.Head { id = 3; status = 200; headers }) ->
       check "head pair headers"
         (headers
          = [ ("content-encoding", "gzip"); ("x-a", "1") ])
   | _ -> check "head pair headers parse" false);
  match find_binary () with
  | None ->
      print_string
        "test_sqhttp: sqrequest binary not found, skipping \
         process tests\n"
  | Some binary ->
      let listen_fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.setsockopt listen_fd Unix.SO_REUSEADDR true;
      Unix.bind listen_fd
        (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      Unix.listen listen_fd 16;
      let port =
        match Unix.getsockname listen_fd with
        | Unix.ADDR_INET (_, p) -> p
        | _ -> failwith "sqhttp: no port"
      in
      let server_pid =
        match Unix.fork () with
        | 0 ->
            serve listen_fd;
            exit 0
        | pid -> pid
      in
      Unix.close listen_fd;
      let url path =
        Printf.sprintf "http://127.0.0.1:%d%s" port path
      in
      (* one-shot: gzip + br decompressed in-program, headers
         retained verbatim (Bun fetch contract) *)
      List.iter
        (fun (path, encoding) ->
          let pid, in_w, out_r = spawn [ binary; "--curl-compat" ] in
          write_all in_w
            (Printf.sprintf
               "{\"url\":\"%s\",\"method\":\"GET\",\"headers\":{}}\n"
               (url path));
          Unix.close in_w;
          let output = read_all out_r in
          Unix.close out_r;
          let _, status = Unix.waitpid [] pid in
          check ("one-shot " ^ path ^ " exit")
            (status = Unix.WEXITED 0);
          check ("one-shot " ^ path ^ " body")
            (contains output plain);
          check ("one-shot " ^ path ^ " header retained")
            (contains output ("content-encoding: " ^ encoding)))
        [ ("/gzip", "gzip"); ("/br", "br") ];
      (* host mode: two concurrent ids, one cancel, one error *)
      let pid, in_w, out_r = spawn [ binary ] in
      let send frame _body = write_all in_w frame in
      send
        (Sqrequest.request_frame ~id:1 ~url:(url "/gzip")
           ~method_:"GET" ~headers:[] ~body:"")
        "";
      send
        (Sqrequest.request_frame ~id:2 ~url:(url "/slow")
           ~method_:"GET" ~headers:[] ~body:"")
        "";
      send
        (Sqrequest.request_frame ~id:3
           ~url:"http://127.0.0.1:1/nope" ~method_:"GET"
           ~headers:[] ~body:"")
        "";
      Unix.sleepf 0.2;
      send (Sqrequest.cancel_frame ~id:2) "";
      let bodies = Hashtbl.create 4 in
      let ended = ref [] in
      let errored = ref [] in
      let in_channel = Unix.in_channel_of_descr out_r in
      let deadline = Unix.gettimeofday () +. 10. in
      while
        (not (List.mem 1 !ended && List.mem 3 !errored))
        && Unix.gettimeofday () < deadline
      do
        let line = input_line in_channel in
        match Sqrequest.parse_response_frame line with
        | Some (Sqrequest.Chunk { id; len }) ->
            let payload = really_input_string in_channel len in
            let prev =
              Option.value (Hashtbl.find_opt bodies id) ~default:""
            in
            Hashtbl.replace bodies id (prev ^ payload)
        | Some (Sqrequest.End { id }) -> ended := id :: !ended
        | Some (Sqrequest.Error_frame { id; _ }) ->
            errored := id :: !errored
        | Some (Sqrequest.Head _) -> ()
        | None -> check ("host frame parses: " ^ line) false
      done;
      check "host gzip body"
        (Hashtbl.find_opt bodies 1 = Some plain);
      check "host error frame" (List.mem 3 !errored);
      check "host cancelled silent" (not (List.mem 2 !ended));
      Unix.close in_w;
      let _, status = Unix.waitpid [] pid in
      check "host EOF exit" (status = Unix.WEXITED 0);
      Unix.kill server_pid Sys.sigkill;
      ignore (Unix.waitpid [] server_pid);
      print_string "test_sqhttp ok\n"
