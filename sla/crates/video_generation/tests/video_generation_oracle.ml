(* Video_generation oracle: real lib/video_generation.ml +
   lib/kv.ml + lib/blob_store.ml over a temp dir, stub
   Sqlite_store/Message/Provider_bedrock faces. Scripted
   callbacks mirror the SLA harness queues. *)

open Video_generation

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let show_opt_str = function Some s -> esc s | None -> "-"
let show_opt_json = function Some j -> esc (Json.to_string j) | None -> "-"

let events : string list ref = ref []
let status_queue : (provider_status, string) result list ref = ref []
let download_queue : (downloaded list, string * string) result list ref = ref []
let cancel_during = ref false
let service_ref : service option ref = ref None

let pop_status () =
  match !status_queue with
  | x :: rest -> status_queue := rest; x
  | [] -> Ok (Status_running empty_progress)

let pop_download () =
  match !download_queue with
  | x :: rest -> download_queue := rest; x
  | [] -> Error ("", "no scripted download")

let rec callbacks : callbacks =
  {
    status =
      (fun ~id _ ->
        (* tick forks one thread per job; key the tick-phase
           statuses by id so thread scheduling cannot swap them *)
        if id = "job11" then
          Ok (Status_running { empty_progress with rendered_seconds = Some 3.0 })
        else if id = "job12" then Ok (Status_failed "tick fail")
        else pop_status ());
    download =
      (fun ~id _ ->
        let result = pop_download () in
        if !cancel_during then begin
          cancel_during := false;
          match !service_ref with
          | Some service -> ignore (cancel service callbacks id 2000)
          | None -> ()
        end;
        result);
    cancel =
      (fun ~id _ -> events := !events @ [ "cancel:" ^ id ]);
    progress =
      (fun ~id progress ->
        events := !events @ [ "progress:" ^ id ^ ":" ^ Json.to_string progress ]);
  }

let model = Json.Object [ ("providerID", Json.String "p"); ("modelID", Json.String "m") ]
let location = Json.Object [ ("path", Json.String "/tmp/x") ]

let running_record created =
  Running
    {
      remote = "remote-1";
      session_id = Some "ses1";
      name = Some "cat.mp4";
      model;
      location;
      created;
    }

let () =
  let dir = Filename.concat (Sys.getcwd ()) "blobdir" in
  let service = make_service ~db:() ~blob_dir:dir in
  service_ref := Some service;
  (* pure probes *)
  Printf.printf "retryable %b %b %b %b\n" (retryable_reason "provider")
    (retryable_reason "overloaded") (retryable_reason "rate_limit")
    (retryable_reason "auth");
  let vp file index = Printf.printf "vp %s %d %s\n" (esc file) index (esc (video_path file index)) in
  vp "cat.mp4" 0; vp "cat.mp4" 1; vp "cat.mp4" 2; vp "noext" 1;
  vp ".hidden" 1; vp "a/b.tar.gz" 3; vp "C:\\v\\cat.mp4" 1;
  vp "C:/v/cat" 2; vp "\\\\srv\\x.mp4" 1; vp "//srv/x.mp4" 1;
  vp "dir/." 1; vp ".." 1; vp "a." 1; vp "" 1;
  let show_progress label fields =
    Printf.printf "%s msg=%s job=%s\n" label
      (show_opt_str (format_video_message fields))
      (show_opt_json (to_job_progress fields))
  in
  show_progress "prog1"
    { empty_progress with queue_position = Some 3.0; queue_wait_seconds = Some 42.4 };
  show_progress "prog2" { empty_progress with queue_position = Some 1.0 };
  show_progress "prog3"
    { empty_progress with phase = Some "Refining"; refine_step = Some 2.0; refine_total = Some 5.0 };
  show_progress "prog4" { empty_progress with phase = Some "refining" };
  show_progress "prog5"
    {
      empty_progress with
      rendered_seconds = Some 12.5;
      window = Some 2.0;
      total_windows = Some 4.0;
      step = Some 7.0;
      total_steps = Some 10.0;
    };
  show_progress "prog6" { empty_progress with phase = Some "warming up" };
  show_progress "prog7" empty_progress;
  show_progress "prog8"
    {
      empty_progress with
      progress = Some 0.123456789;
      eta_seconds = Some 65.0;
      preview_urls = [ "http://x/1"; "http://x/2" ];
    };
  show_progress "prog9"
    { empty_progress with queue_position = Some 2.5; queue_wait_seconds = Some 0.4 };
  show_progress "prog10"
    { empty_progress with step = Some 3.0; total_steps = Some 0.0 };
  (* store/load/public *)
  store service "job1" (running_record 1000);
  Printf.printf "pub1 %s\n" (show_opt_json (public_job service "job1" 2000));
  Printf.printf "pubmissing %s\n" (show_opt_json (public_job service "nope" 2000));
  (* check: running with progress *)
  status_queue :=
    [
      Ok
        (Status_running
           {
             empty_progress with
             queue_position = Some 2.0;
             eta_seconds = Some 30.0;
           });
    ];
  check service callbacks ~retry_delay_s:0.0 "job1" 2000;
  Printf.printf "pub2 %s\n" (show_opt_json (public_job service "job1" 2000));
  (* check: status error -> stays running, no progress *)
  status_queue := [ Error "boom" ];
  check service callbacks ~retry_delay_s:0.0 "job1" 2100;
  Printf.printf "pub3 %s\n" (show_opt_json (public_job service "job1" 2100));
  (* check: completed download two videos *)
  status_queue := [ Ok Status_completed ];
  download_queue :=
    [
      Ok
        [
          { bytes = "video-bytes-1"; mime = "video/mp4"; duration_ms = Some 5000 };
          { bytes = "video-bytes-2"; mime = "video/mp4"; duration_ms = None };
        ];
    ];
  check service callbacks ~retry_delay_s:0.0 "job1" 3000;
  Printf.printf "pub4 %s\n" (show_opt_json (public_job service "job1" 3000));
  (match load service "job1" with
   | Some (Completed r) ->
       List.iter
         (fun id ->
           Printf.printf "blob %s bytes=%s\n" id
             (show_opt_str (blob_bytes service id)))
         r.blobs
   | _ -> Printf.printf "blob none\n");
  (* cancel completed -> true, no event *)
  Printf.printf "cancelcompleted %b\n" (cancel service callbacks "job1" 3100);
  (* failed job *)
  store service "job2" (running_record 1000);
  status_queue := [ Ok (Status_failed "provider exploded") ];
  check service callbacks ~retry_delay_s:0.0 "job2" 2000;
  Printf.printf "pub5 %s\n" (show_opt_json (public_job service "job2" 2000));
  (* other status *)
  store service "job3" (running_record 1000);
  status_queue := [ Ok (Status_other "mystery") ];
  check service callbacks ~retry_delay_s:0.0 "job3" 2000;
  Printf.printf "pub6 %s\n" (show_opt_json (public_job service "job3" 2000));
  (* deadline *)
  store service "job4" (running_record 1000);
  check service callbacks ~retry_delay_s:0.0 "job4" (1000 + deadline_ms);
  Printf.printf "pub7 %s\n" (show_opt_json (public_job service "job4" (1000 + deadline_ms)));
  (* download retries: provider then ok *)
  store service "job5" (running_record 1000);
  status_queue := [ Ok Status_completed ];
  download_queue :=
    [
      Error ("provider", "try again");
      Ok [ { bytes = "vid5"; mime = "video/webm"; duration_ms = None } ];
    ];
  check service callbacks ~retry_delay_s:0.0 "job5" 2000;
  Printf.printf "pub8 %s\n" (show_opt_json (public_job service "job5" 2000));
  (* retries exhausted *)
  store service "job6" (running_record 1000);
  status_queue := [ Ok Status_completed ];
  download_queue :=
    [
      Error ("rate_limit", "slow down");
      Error ("overloaded", "busy");
      Error ("provider", "still bad");
    ];
  check service callbacks ~retry_delay_s:0.0 "job6" 2000;
  Printf.printf "pub9 %s\n" (show_opt_json (public_job service "job6" 2000));
  (* non-retryable *)
  store service "job7" (running_record 1000);
  status_queue := [ Ok Status_completed ];
  download_queue := [ Error ("auth", "bad key") ];
  check service callbacks ~retry_delay_s:0.0 "job7" 2000;
  Printf.printf "pub10 %s\n" (show_opt_json (public_job service "job7" 2000));
  (* empty second video: first written then removed *)
  store service "job8" (running_record 1000);
  status_queue := [ Ok Status_completed ];
  download_queue :=
    [
      Ok
        [
          { bytes = "vid8"; mime = "video/mp4"; duration_ms = None };
          { bytes = ""; mime = "video/mp4"; duration_ms = None };
        ];
    ];
  check service callbacks ~retry_delay_s:0.0 "job8" 2000;
  Printf.printf "pub11 %s\n" (show_opt_json (public_job service "job8" 2000));
  Printf.printf "blobrows %d\n" (List.length !Sqlite_store.rows);
  (* cancel running *)
  store service "job9" (running_record 1000);
  Printf.printf "cancel9 %b\n" (cancel service callbacks "job9" 2000);
  Printf.printf "pub12 %s\n" (show_opt_json (public_job service "job9" 2000));
  Printf.printf "cancelmissing %b\n" (cancel service callbacks "nope" 2000);
  (* cancel during download: finish loses, blobs dropped *)
  store service "job10" (running_record 1000);
  status_queue := [ Ok Status_completed ];
  download_queue :=
    [ Ok [ { bytes = "vid10"; mime = "video/mp4"; duration_ms = None } ] ];
  cancel_during := true;
  check service callbacks ~retry_delay_s:0.0 "job10" 2000;
  Printf.printf "pub13 %s\n" (show_opt_json (public_job service "job10" 5000));
  (* tick: bad record + expired + two running *)
  Kv.set () "video:bad" (Json.Object [ ("status", Json.String "weird") ]);
  store service "old1"
    (Completed
       { blobs = []; finished = 1000; model; location; created = 900 });
  store service "job11" (running_record 1000);
  store service "job12" (running_record 1000);
  tick service callbacks ~retry_delay_s:0.0 2000;
  (* tick forks threads; wait for checks to land *)
  let rec wait n =
    if n <= 0 then ()
    else
      match (load service "job12", load service "bad", load service "old1") with
      | Some (Error_record _), None, None -> ()
      | _ ->
          Thread.delay 0.05;
          wait (n - 1)
  in
  wait 40;
  Printf.printf "pub14 %s\n" (show_opt_json (public_job service "job11" 2000));
  Printf.printf "pub15 %s\n" (show_opt_json (public_job service "job12" 2000));
  Printf.printf "badgone %b oldgone %b\n" (load service "bad" = None)
    (load service "old1" = None);
  (* second tick with another owner: lease held by service owner *)
  let service2 = { service with owner = "other-owner" } in
  store service "job13" (running_record 1000);
  status_queue := [ Ok (Status_failed "should not run") ];
  tick service2 callbacks ~retry_delay_s:0.0 3000;
  Thread.delay 0.3;
  Printf.printf "pub16 %s\n" (show_opt_json (public_job service "job13" 3000));
  (* after lease expiry the other owner leads *)
  status_queue := [ Ok (Status_failed "now it runs") ];
  tick service2 callbacks ~retry_delay_s:0.0 (2000 + leader_ttl_ms + 1);
  let rec wait2 n =
    if n <= 0 then ()
    else
      match load service "job13" with
      | Some (Error_record _) -> ()
      | _ ->
          Thread.delay 0.05;
          wait2 (n - 1)
  in
  wait2 40;
  Printf.printf "pub17 %s\n" (show_opt_json (public_job service "job13" (2000 + leader_ttl_ms + 1)));
  (* expired public job *)
  Printf.printf "pub18 %s\n"
    (show_opt_json (public_job service "job2" (2000 + retention_ms)));
  (* events *)
  List.iter (fun e -> Printf.printf "event %s\n" (esc e)) (List.sort String.compare !events);
  (* kv dump *)
  let entries = Kv.scan_all () ~limit:500. "video:" in
  List.iter
    (fun (entry : Kv.entry) ->
      Printf.printf "kv %s %s\n" entry.key (esc (Json.to_string entry.value)))
    entries;
  Printf.printf "done\n"
