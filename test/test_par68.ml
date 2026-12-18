(* par68: codemode fetch streaming (fetch.ts StreamingResponse),
   repl fork/revert/forget + visible_seq (repl.ts projector
   wiring), video Blob storage layer (video-generation.ts kv +
   leader lease + blob_v2). *)
open Ocaml_opencode_lib

module CE = Codemode_exec
module VG = Video_generation

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let assert_true name value =
  if not value then failwith ("assert failed: " ^ name)

let entry path =
  {
    CE.path;
    description = path;
    signature = "tools." ^ path ^ "(input: object): Promise<object>";
    freeform = false;
    parameters = [];
    namespace_description = [];
    input_schema = None;
    output_schema = None;
    pinned = false;
  }

let handler =
  {
    CE.call_tool = (fun _ _ -> Ok Message.Null);
    agents = None;
  }

(* Loopback server: /stream sends head + first chunk, waits, then
   the rest; /json, /dup duplicate headers, /redirect with a body
   that must not be downloaded, /slow never finishes quickly. *)
let start_server () =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 8;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> assert false
  in
  let write fd text =
    ignore (Unix.write_substring fd text 0 (String.length text))
  in
  ignore
    (Thread.create
       (fun () ->
         while true do
           let fd, _ = Unix.accept sock in
           ignore
             (Thread.create
                (fun () ->
                  let buf = Bytes.create 8192 in
                  let n = Unix.read fd buf 0 (Bytes.length buf) in
                  let request = Bytes.sub_string buf 0 n in
                  (try
                     if contains request " /stream" then begin
                       write fd
                         "HTTP/1.1 200 Streamy\r\nContent-Type: text/plain\r\n\
                          Transfer-Encoding: chunked\r\n\r\n5\r\nfirst\r\n";
                       Thread.delay 0.4;
                       write fd "6\r\nsecond\r\n0\r\n\r\n"
                     end
                     else if contains request " /json" then
                       write fd
                         "HTTP/1.1 200 OK\r\nContent-Length: 7\r\n\r\n{\"a\":1}"
                     else if contains request " /dup" then
                       write fd
                         "HTTP/1.1 418 Teapot Time\r\nX-Dup: one\r\n\
                          X-Dup: two\r\nContent-Length: 2\r\n\r\nok"
                     else if contains request " /redirect" then begin
                       write fd
                         "HTTP/1.1 302 Found\r\nLocation: /json\r\n\
                          Content-Length: 100000\r\n\r\n";
                       (* Body trickles; a client that downloads the
                          hop body would stall here. *)
                       Thread.delay 2.0;
                       write fd (String.make 100000 'x')
                     end
                     else
                       write fd
                         "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello"
                   with Unix.Unix_error _ -> ());
                  (try Unix.close fd with Unix.Unix_error _ -> ()))
                ())
         done)
       ());
  port

let temp_dir name =
  let dir = Filename.temp_file name "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  dir

let open_db dir =
  match Sqlite_store.open_store (Filename.concat dir "opencode.db") with
  | Ok db ->
      ignore (Sqlite_store.exec db "PRAGMA foreign_keys=OFF;");
      db
  | Error e -> failwith (Sqlite_store.error_to_string e)

let () =
  Random.init 68;
  let port = start_server () in
  let base = Printf.sprintf "http://127.0.0.1:%d" port in
  let host = CE.spawn ~entries:[ entry "read" ] ~handler () in
  let mode =
    { Codemode.full = false; agents = false; repl = true; subagent = false }
  in
  let tool code =
    match
      CE.execute_tool host ~session_id:"s1" ~mode
        (Message.Object [ ("code", Message.String code) ])
    with
    | Ok (text, _, _) -> text
    | Error message -> failwith message
  in
  (* streaming read: first chunk arrives before the body completes *)
  let started = Unix.gettimeofday () in
  let text =
    tool
      (Printf.sprintf
         "let r = fetch \"%s/stream\" in let c = fetch_read r in return \
          (c.value ^ \":\" ^ string_of_json c.done ^ \":\" ^ r.statusText)"
         base)
  in
  let elapsed = Unix.gettimeofday () -. started in
  assert_true ("first chunk streamed: " ^ text) (contains text "first:false:Streamy");
  assert_true "head before body end" (elapsed < 0.35);
  (* read to completion via chunks *)
  let text =
    tool
      (Printf.sprintf
         "let r = fetch \"%s/stream\" in let a = fetch_read r in let b = \
          fetch_read r in let c = fetch_read r in return (a.value ^ b.value \
          ^ \":\" ^ string_of_json c.done)"
         base)
  in
  assert_true "chunks assemble" (contains text "firstsecond:true");
  (* single-consume: text after a partial read fails *)
  let text =
    tool
      (Printf.sprintf
         "let r = fetch \"%s/stream\" in let a = fetch_read r in return \
          (fetch_text r)"
         base)
  in
  assert_true "text after read disturbed" (contains text "disturbed");
  (* r.body / fetch_text / fetch_json collect *)
  let text =
    tool (Printf.sprintf "let r = fetch \"%s/stream\" in return r.body" base)
  in
  assert_true "body collects" (contains text "firstsecond");
  let text =
    tool
      (Printf.sprintf
         "let r = fetch \"%s/json\" in let j = fetch_json r in return \
          (string_of_json j.a)"
         base)
  in
  assert_true "fetch_json" (contains text "1");
  (* r.text bound builtin *)
  let text =
    tool
      (Printf.sprintf "let r = fetch \"%s/json\" in return (r.text ())" base)
  in
  assert_true "r.text" (contains text "{\"a\":1}");
  (* duplicate headers merge, wire statusText kept *)
  let text =
    tool
      (Printf.sprintf
         "let r = fetch \"%s/dup\" in return (r.headers.[\"x-dup\"] ^ \":\" ^ \
          r.statusText ^ \":\" ^ string_of_json r.status)"
         base)
  in
  assert_true ("dup headers + reason: " ^ text)
    (contains text "one, two:Teapot Time:418");
  (* redirect hop body is cancelled, not downloaded *)
  let started = Unix.gettimeofday () in
  let text =
    match
      CE.execute host ~session_id:"s1" ~mode
        (Printf.sprintf "let r = fetch \"%s/redirect\" in return r.body" base)
    with
    | CE.Success { value; _ } -> Codemode.json_compact value
    | CE.Failure { error; _ } -> error.message
  in
  let elapsed = Unix.gettimeofday () -. started in
  assert_true ("redirect followed: " ^ text) (contains text "a");
  assert_true (Printf.sprintf "redirect body not downloaded %.2f" elapsed) (elapsed < 1.5);
  (* cancel drops the live body *)
  let started = Unix.gettimeofday () in
  let text =
    tool
      (Printf.sprintf
         "let r = fetch \"%s/stream\" in let a = fetch_read r in let _ = \
          fetch_cancel r in let c = fetch_read r in return (a.value ^ \":\" \
          ^ string_of_json c.done)"
         base)
  in
  assert_true "cancel" (contains text "first:true");
  assert_true "cancel fast" (Unix.gettimeofday () -. started < 0.35);

  (* ---- repl visible_seq / fork / releaseFrom / forget ---- *)
  let dir = temp_dir "par68-repl" in
  let db = open_db dir in
  let host = CE.spawn ~entries:[ entry "read" ] ~handler () in
  CE.set_repl_db host db ~agents:false;
  ignore
    (Sqlite_store.exec db
       "INSERT INTO session_message (id, session_id, type, seq, data, \
        time_created, time_updated) VALUES ('msg_1', 'ses_a', 'user', 7, \
        '{}', 1, 1);");
  host.CE.repl_message_id <- Some "msg_1";
  (match
     CE.execute host ~session_id:"ses_a" ~mode "let x = 41 ;; return x"
   with
   | CE.Success _ -> ()
   | CE.Failure { error; _ } -> failwith error.message);
  let visible session =
    match
      Sqlite_store.query_one db [ "visible_seq" ]
        ("FROM codemode_repl_session WHERE session_id = "
        ^ Sqlite_store.sql_text session)
    with
    | Ok (Some [ Some value ]) -> int_of_string value
    | _ -> -1
  in
  assert_true "visible_seq from message" (visible "ses_a" = 7);
  (* fork at/after latest cell shares the snapshot *)
  CE.repl_fork host db ~source_id:"ses_a" ~target_id:"ses_b"
    ~through_seq:(Some 7);
  assert_true "fork shares" (visible "ses_b" = 7);
  (match CE.execute host ~session_id:"ses_b" ~mode "let z = x + 1 in return z" with
   | CE.Success { value; _ } -> assert_true "fork bindings" (value = Message.Int 42)
   | CE.Failure { error; _ } -> failwith error.message);
  (* fork before latest cell starts empty *)
  CE.repl_fork host db ~source_id:"ses_a" ~target_id:"ses_c"
    ~through_seq:(Some 3);
  assert_true "early fork empty" (visible "ses_c" = -1);
  (* releaseFrom at boundary drops, before keeps *)
  CE.repl_release_from host db ~session_id:"ses_b" ~seq:8;
  assert_true "releaseFrom keeps earlier" (visible "ses_b" = 7);
  CE.repl_release_from host db ~session_id:"ses_b" ~seq:7;
  assert_true "releaseFrom drops at boundary" (visible "ses_b" = -1);
  (* forget drops warm bindings only *)
  CE.repl_forget host ~session_id:"ses_a";
  assert_true "forget keeps persisted" (visible "ses_a" = 7);
  assert_true "is_empty false with row"
    (not (CE.repl_is_empty host db ~session_id:"ses_a"));
  CE.repl_release_session host db ~session_id:"ses_a";
  assert_true "releaseSession drops" (visible "ses_a" = -1);
  assert_true "is_empty true" (CE.repl_is_empty host db ~session_id:"ses_a");

  (* ---- video generation ---- *)
  assert_true "video_path first" (VG.video_path "cat.mp4" 0 = "cat.mp4");
  assert_true "video_path second" (VG.video_path "cat.mp4" 1 = "cat-1.mp4");
  assert_true "video_path win"
    (VG.video_path "C:\\v\\cat.mp4" 2 = "C:\\v\\cat-2.mp4");
  assert_true "video_path no ext" (VG.video_path "cat" 1 = "cat-1");
  let progress =
    VG.to_job_progress
      {
        VG.empty_progress with
        queue_position = Some 3.;
        queue_wait_seconds = Some 12.;
      }
  in
  (match progress with
   | Some json ->
       let text = Json.to_string json in
       assert_true "queue message" (contains text "Queued (#3)");
       assert_true "queue phase" (contains text "\"queued\"")
   | None -> failwith "progress missing");
  let progress =
    VG.to_job_progress
      {
        VG.empty_progress with
        phase = Some "refining";
        refine_step = Some 2.;
        refine_total = Some 5.;
      }
  in
  (match progress with
   | Some json ->
       assert_true "refining" (contains (Json.to_string json) "Refining 2 of 5")
   | None -> failwith "progress missing");

  (* service over kv + blobs with fake provider callbacks *)
  let dir = temp_dir "par68-video" in
  let db = open_db dir in
  let blob_dir = Filename.concat dir "blobs" in
  let service = VG.make_service ~db ~blob_dir in
  let now = 1_800_000_000_000 in
  VG.store service "vid_1"
    (VG.Running
       {
         remote = "remote-1";
         session_id = Some "ses_a";
         name = Some "cat.mp4";
         model =
           Json.Object
             [ ("providerID", Json.String "xai"); ("id", Json.String "vid-1") ];
         location = Json.Object [ ("directory", Json.String dir) ];
         created = now;
       });
  let checks = ref 0 in
  let callbacks : VG.callbacks =
    {
      status =
        (fun ~id:_ _ ->
          incr checks;
          Ok VG.Status_completed);
      download =
        (fun ~id:_ _ ->
          Ok
            [
              {
                VG.bytes = "FAKEVIDEO";
                mime = "video/mp4";
                duration_ms = Some 5000;
              };
            ]);
      cancel = (fun ~id:_ _ -> ());
      progress = (fun ~id:_ _ -> ());
    }
  in
  VG.tick service callbacks ~retry_delay_s:0. now;
  let rec wait_job n =
    match VG.public_job service "vid_1" now with
    | Some job
      when (match Json.find "status" job with
            | Some (Json.String "completed") -> true
            | _ -> false) ->
        job
    | _ when n > 0 ->
        Thread.delay 0.02;
        wait_job (n - 1)
    | _ -> failwith "video never completed"
  in
  let job = wait_job 250 in
  let text = Json.to_string job in
  assert_true "completed blobs shape" (contains text "\"blobs\"");
  assert_true "blob type video" (contains text "\"type\":\"video\"");
  assert_true "blob name" (contains text "cat.mp4");
  assert_true "blob session" (contains text "ses_a");
  assert_true "remote hidden" (not (contains text "remote-1"));
  let blob_id =
    match Json.find "blobs" job with
    | Some (Json.Array (first :: _)) -> (
        match Json.find "id" first with
        | Some (Json.String id) -> id
        | _ -> failwith "blob id")
    | _ -> failwith "blobs missing"
  in
  assert_true "blob bytes"
    (VG.blob_bytes service blob_id = Some "FAKEVIDEO");
  (* a second service (restart) reads the same record + blob *)
  let service2 = VG.make_service ~db ~blob_dir in
  (match VG.public_job service2 "vid_1" now with
   | Some job ->
       assert_true "restart reads completed"
         (contains (Json.to_string job) "\"completed\"")
   | None -> failwith "restart lost job");
  (* deleted blob drops; all gone is not found *)
  VG.remove_blob service blob_id;
  assert_true "all blobs gone not found"
    (VG.public_job service "vid_1" now = None);
  (* retention: finished 24h ago swept by tick *)
  VG.store service "vid_old"
    (VG.Error_record
       {
         reason = "failed";
         error = "boom";
         finished = now - VG.retention_ms;
         model = Json.Object [];
         location = Json.Object [];
         created = now - VG.retention_ms - 1000;
       });
  VG.tick service callbacks ~retry_delay_s:0. now;
  assert_true "expired swept" (VG.load service "vid_old" = None);
  (* deadline: running past 2h fails unknown *)
  VG.store service "vid_late"
    (VG.Running
       {
         remote = "remote-late";
         session_id = None;
         name = None;
         model = Json.Object [];
         location = Json.Object [];
         created = now - VG.deadline_ms;
       });
  VG.tick service callbacks ~retry_delay_s:0. now;
  let rec wait_error n =
    match VG.public_job service "vid_late" now with
    | Some job when contains (Json.to_string job) "\"unknown\"" -> ()
    | _ when n > 0 ->
        Thread.delay 0.02;
        wait_error (n - 1)
    | _ -> failwith "deadline not applied"
  in
  wait_error 250;
  (* cancel records cancelled before provider cancel *)
  VG.store service "vid_cancel"
    (VG.Running
       {
         remote = "remote-c";
         session_id = None;
         name = None;
         model = Json.Object [];
         location = Json.Object [];
         created = now;
       });
  let cancelled = ref false in
  let callbacks =
    { callbacks with cancel = (fun ~id:_ _ -> cancelled := true) }
  in
  assert_true "cancel known" (VG.cancel service callbacks "vid_cancel" now);
  (match VG.public_job service "vid_cancel" now with
   | Some job ->
       assert_true "cancelled record"
         (contains (Json.to_string job) "\"cancelled\"")
   | None -> failwith "cancelled job missing");
  Thread.delay 0.05;
  assert_true "provider cancel forked" !cancelled;
  assert_true "cancel unknown"
    (not (VG.cancel service callbacks "vid_nope" now));

  (* generate_ops end-to-end with db: create -> tick -> blobs *)
  let model : Models_catalog.model_info =
    {
      id = "vid-1";
      model_id = "vid-1";
      provider_id = "xai";
      canonical = None;
      type_ = "video";
      family = None;
      name = "vid-1";
      package = None;
      settings = None;
      headers = None;
      body = None;
      capabilities =
        {
          Models_catalog.tools = true;
          input = [ "text" ];
          output = [ "text" ];
          temperature = None;
          reasoning_updates = None;
          tools_async = None;
          reasoning_block_binding = None;
          tools_freeform = None;
          tools_updates = [];
          system_updates = None;
        };
      variants = [];
      released = 1_700_000_000_000.;
      cost = [];
      status = "active";
      enabled = true;
      speed = None;
      promotion = None;
      limit_context = 0;
      limit_input = None;
      limit_output = 0;
    }
  in
  let catalog =
    [
      {
        Models_catalog.provider =
          {
            (Models_catalog.empty_provider "xai") with
            name = "xai";
            package = "@opencode/ai/providers/xai";
          };
        models = [ model ];
        environment = [ "XAI_API_KEY" ];
      };
    ]
  in
  let mock_http (request : Provider_transport.request) =
    let ok body =
      Ok ({ Provider_transport.status = 200; headers = [] }, body)
    in
    if contains request.url "/videos/generations" then
      ok {|{"request_id":"job-123"}|}
    else if contains request.url "/videos/job-123" then
      ok {|{"status":"completed","video":{"url":"https://cdn.example/v.mp4"}}|}
    else if contains request.url "cdn.example" then ok "VIDEOBYTES"
    else
      Error
        (Provider_transport.make_error
           ~message:("unexpected url " ^ request.url)
           ~problem:"network" ())
  in
  let dir = temp_dir "par68-gen" in
  let db = open_db dir in
  let make_env () =
    Generate_ops.make_env ~catalog
      ~credentials:(Credential.create_store ())
      ~getenv:(function "XAI_API_KEY" -> Some "sk-xai" | _ -> None)
      ~http:mock_http
      ~text_generate:(fun ~prompt ~model:_ -> Ok prompt)
      ~now_ms:(fun () -> now) ~db
      ~blob_dir:(Filename.concat dir "blobs")
      ~directory:dir ~video_retry_delay_s:0. ()
  in
  let env = make_env () in
  let payload =
    match
      Json.parse
        {|{"model":{"providerID":"xai","id":"vid-1"},"prompt":"a wave","sessionID":"ses_a","name":"wave.mp4"}|}
    with
    | Ok json -> json
    | Error _ -> assert false
  in
  let video_id =
    match Generate_ops.video_create env payload with
    | Ok json -> (
        match Json.find "id" json with
        | Some (Json.String id) -> id
        | _ -> failwith "video id missing")
    | Error _ -> failwith "video create failed"
  in
  Generate_ops.video_tick env;
  let rec wait_completed n =
    match Generate_ops.video_get env video_id with
    | Ok json
      when (match Json.find "status" json with
            | Some (Json.String "completed") -> true
            | _ -> false) ->
        json
    | _ when n > 0 ->
        Thread.delay 0.02;
        Generate_ops.video_tick env;
        wait_completed (n - 1)
    | _ -> failwith "generate video never completed"
  in
  let json = wait_completed 250 in
  let text = Json.to_string json in
  assert_true "generate completed blobs" (contains text "\"blobs\"");
  assert_true "generate blob name" (contains text "wave.mp4");
  assert_true "no videos url shape" (not (contains text "cdn.example"));
  (match Generate_ops.video_download env video_id with
   | Ok (_info, bytes) ->
       assert_true "download blob bytes" (bytes = "VIDEOBYTES")
   | Error _ -> failwith "video download failed");
  (* fresh env over same db (restart) still resolves the job *)
  let env2 = make_env () in
  (match Generate_ops.video_get env2 video_id with
   | Ok json ->
       assert_true "restart get completed"
         (contains (Json.to_string json) "\"completed\"")
   | Error _ -> failwith "restart video get failed");
  print_endline "test_par68 ok"
