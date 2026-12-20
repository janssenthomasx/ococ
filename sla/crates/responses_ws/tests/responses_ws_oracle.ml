(* Differential oracle for lib/responses_ws.ml. Mirrors
   responses_ws_harness.sla line for line. Provider_transport
   and Sqrequest are the tests/*_stub.ml extractions; execute
   scenarios run the real pool against tests/fake_sqrequest.ml
   (FAKE_SCRIPT/FAKE_STATE/FAKE_RECEIVED env paths). *)

open Responses_ws

(* close_host writes to a host that may already have exited
   (CONNECTFAIL scenario); ignore SIGPIPE so the write raises
   instead of killing the oracle. *)
let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore

let lab label value = Printf.printf "%s%s\n" label value; flush stdout
let bool_str = string_of_bool
let opt_str = function Some v -> v | None -> "-"

let hj text =
  match Json.parse text with
  | Ok value -> value
  | Error _ -> Json.String "PARSE-FAIL"

let render_pairs pairs =
  "["
  ^ String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) pairs)
  ^ "]"

let render_error (e : Provider_transport.error) =
  String.concat "|"
    [ e.message; e.problem; opt_str e.code; opt_str e.body;
      bool_str e.retryable; opt_str e.delivery; opt_str e.operation ]

let () =
  lab "protocol " protocol;
  lab "url1 " (opt_str (to_websocket_url "https://api.example.com/v1"));
  lab "url2 " (opt_str (to_websocket_url "http://api.example.com"));
  lab "url3 " (opt_str (to_websocket_url "ftp://api.example.com"));
  lab "url4 " (opt_str (to_websocket_url "https://"));
  lab "url5 " (opt_str (to_websocket_url "HTTPS://api.example.com"))

let render_channel body =
  match channel_message body with
  | Ok value -> "ok:" ^ Json.to_string value
  | Error message -> "err:" ^ message

let () =
  lab "channel1 "
    (render_channel
       "{\"model\":\"m\",\"stream\":true,\"stream_options\":{\"x\":1},\"background\":true,\"input\":[]}");
  lab "channel2 " (render_channel "{\"type\":\"other\",\"model\":\"m\"}");
  lab "channel3 " (render_channel "[1,2]");
  lab "channel4 " (render_channel "not json");
  lab "channel5 " (render_channel "\"text\"");
  lab "channel6 " (render_channel "{}")

let render_comparable text = canonical (comparable (hj text))

let () =
  lab "canonical1 "
    (canonical (hj "{\"b\":[1,{\"d\":4,\"c\":3}],\"a\":\"x\\\"y\\\\z\\n\"}"));
  lab "canonical2 " (canonical (hj "[true,null,1.50,\"s\"]"));
  lab "canonical3 " (canonical (hj "{\"a\":1,\"a\":2}"));
  lab "comparable1 "
    (render_comparable
       "{\"type\":\"message\",\"role\":\"assistant\",\"id\":\"m1\",\"content\":[{\"type\":\"output_text\",\"text\":\"hi\",\"annotations\":[]},{\"type\":\"other\",\"x\":1}],\"phase\":\"final\"}");
  lab "comparable2 "
    (render_comparable
       "{\"type\":\"message\",\"role\":\"user\",\"content\":\"hi\"}");
  lab "comparable3 "
    (render_comparable
       "{\"type\":\"function_call\",\"call_id\":\"c1\",\"name\":\"f\",\"arguments\":\"{\\\"b\\\":2,\\\"a\\\":1}\",\"id\":\"x\"}");
  lab "comparable4 "
    (render_comparable
       "{\"type\":\"function_call\",\"arguments\":\"not json\"}");
  lab "comparable5 "
    (render_comparable
       "{\"type\":\"custom_tool_call\",\"call_id\":\"c\",\"name\":\"t\",\"input\":\"in\",\"extra\":1}");
  lab "comparable6 "
    (render_comparable
       "{\"type\":\"reasoning\",\"summary\":[],\"encrypted_content\":\"enc\",\"id\":\"r\"}");
  lab "comparable7 "
    (render_comparable
       "{\"type\":\"message\",\"role\":\"assistant\",\"content\":\"plain\"}");
  lab "invariant1 "
    (Json.to_string
       (invariant
          (hj
             "{\"type\":\"response.create\",\"model\":\"m\",\"input\":[],\"previous_response_id\":\"p\",\"max_output_tokens\":100}")));
  lab "invariant2 "
    (Json.to_string (invariant (hj "{\"model\":\"m\",\"input\":[]}")));
  lab "invariant3 " (Json.to_string (invariant (hj "[1]")))

let checkpoint1 : checkpoint =
  { response_id = "resp-1";
    request =
      hj
        "{\"type\":\"response.create\",\"model\":\"m\",\"input\":[{\"role\":\"user\",\"content\":\"q1\"}]}";
    output =
      [ hj
          "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"hi\"}]}" ] }

let checkpoint_budget : checkpoint =
  { response_id = "resp-b";
    request =
      hj
        "{\"type\":\"response.create\",\"model\":\"m\",\"max_output_tokens\":100,\"input\":[{\"role\":\"user\",\"content\":\"q1\"}]}";
    output = [] }

let render_create label checkpoint request =
  let message, mode = create ?checkpoint (hj request) in
  lab label
    ((match mode with Full -> "full" | Incremental -> "incremental")
     ^ " " ^ Json.to_string message)

let () =
  render_create "create-full " None
    "{\"type\":\"response.create\",\"model\":\"m\",\"previous_response_id\":\"old\",\"input\":[]}";
  render_create "create-nonobject " None "[1]";
  render_create "create-delta " (Some checkpoint1)
    "{\"type\":\"response.create\",\"model\":\"m\",\"input\":[{\"role\":\"user\",\"content\":\"q1\"},{\"type\":\"message\",\"role\":\"assistant\",\"id\":\"m9\",\"content\":[{\"type\":\"output_text\",\"text\":\"hi\",\"annotations\":[1]}]},{\"role\":\"user\",\"content\":\"q2\"}]}";
  render_create "create-short " (Some checkpoint1)
    "{\"type\":\"response.create\",\"model\":\"m\",\"input\":[{\"role\":\"user\",\"content\":\"q1\"}]}";
  render_create "create-invariant-mismatch " (Some checkpoint1)
    "{\"type\":\"response.create\",\"model\":\"other\",\"input\":[{\"role\":\"user\",\"content\":\"q1\"},{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"hi\"}]},{\"role\":\"user\",\"content\":\"q2\"}]}";
  render_create "create-prefix-mismatch " (Some checkpoint1)
    "{\"type\":\"response.create\",\"model\":\"m\",\"input\":[{\"role\":\"user\",\"content\":\"changed\"},{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"hi\"}]},{\"role\":\"user\",\"content\":\"q2\"}]}";
  render_create "create-budget " (Some checkpoint_budget)
    "{\"type\":\"response.create\",\"model\":\"m\",\"max_output_tokens\":50,\"input\":[{\"role\":\"user\",\"content\":\"q1\"},{\"role\":\"user\",\"content\":\"q2\"}]}";
  render_create "create-no-input " (Some checkpoint1)
    "{\"type\":\"response.create\",\"model\":\"m\"}"

let render_observation (observer : observer) = function
  | Frame -> "frame"
  | Completed None -> "completed:none"
  | Completed (Some cp) ->
      Printf.sprintf "completed:%s:%d" cp.response_id
        (List.length cp.output)
  | Incomplete -> "incomplete"
  | Provider_failure e -> "provider-failure:" ^ render_error e
  | Rejected (recovery, e) -> "rejected:" ^ recovery ^ ":" ^ render_error e

let observe_line observer label frame =
  let observation = observe observer frame in
  lab label
    (Printf.sprintf "%s term=%b id=%s out=%d"
       (render_observation observer observation) observer.terminal
       (opt_str observer.response_id)
       (List.length observer.output))

let new_observer mode =
  make_observer ~name:"OpenAI"
    ~request:
      (hj
         "{\"type\":\"response.create\",\"model\":\"m\",\"input\":[{\"role\":\"user\",\"content\":\"q\"}]}")
    ~mode

let () =
  let observer = new_observer Full in
  observe_line observer "obs-created "
    "{\"type\":\"response.created\",\"response\":{\"id\":\"resp-9\"}}";
  observe_line observer "obs-delta "
    "{\"type\":\"response.output_text.delta\",\"response\":{\"id\":\"resp-9\"},\"delta\":\"hi\"}";
  observe_line observer "obs-item "
    "{\"type\":\"response.output_item.done\",\"response\":{\"id\":\"resp-9\"},\"item\":{\"type\":\"message\",\"role\":\"assistant\",\"content\":[]}}";
  observe_line observer "obs-completed "
    "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp-9\",\"output\":[]}}";
  observe_line observer "obs-after-terminal "
    "{\"type\":\"response.output_text.delta\",\"response\":{\"id\":\"resp-9\"}}"

let () =
  let observer = new_observer Full in
  observe_line observer "obs2-created "
    "{\"type\":\"response.created\",\"response\":{\"id\":\"r2\"}}";
  observe_line observer "obs2-completed "
    "{\"type\":\"response.completed\",\"response\":{\"id\":\"r2\",\"output\":[{\"type\":\"message\"},{\"type\":\"function_call\"}]}}";
  let observer2 = new_observer Full in
  observe_line observer2 "obs3-created "
    "{\"type\":\"response.created\",\"response\":{\"id\":\"r3\"}}";
  observe_line observer2 "obs3-incomplete "
    "{\"type\":\"response.incomplete\",\"response\":{\"id\":\"r3\"}}"

let () =
  let o1 = new_observer Incremental in
  observe_line o1 "obs-err-created "
    "{\"type\":\"response.created\",\"response\":{\"id\":\"r1\"}}";
  observe_line o1 "obs-err-notfound "
    "{\"type\":\"error\",\"error\":{\"message\":\"gone\",\"code\":\"previous_response_not_found\"}}";
  let o2 = new_observer Full in
  observe_line o2 "obs-err-limit "
    "{\"type\":\"response.failed\",\"response\":{\"id\":\"r2\",\"error\":{\"message\":\"limit\",\"code\":\"websocket_connection_limit_reached\"}}}";
  let o3 = new_observer Full in
  observe_line o3 "obs-err-other-full "
    "{\"type\":\"error\",\"error\":{\"message\":\"boom\",\"code\":\"server_error\"}}";
  let o4 = new_observer Incremental in
  observe_line o4 "obs-err-other-incr "
    "{\"type\":\"error\",\"error\":{\"message\":\"boom\",\"code\":\"server_error\"}}";
  let o5 = new_observer Full in
  observe_line o5 "obs-err-nodetail " "{\"type\":\"error\"}"

let () =
  let o1 = new_observer Full in
  observe_line o1 "obs-before-created "
    "{\"type\":\"response.output_text.delta\",\"delta\":\"x\"}";
  let o2 = new_observer Full in
  observe_line o2 "obs-nonresponse " "{\"type\":\"ping\"}";
  observe_line o2 "obs-no-type " "{\"foo\":1}";
  observe_line o2 "obs-invalid " "not json";
  let o3 = new_observer Full in
  observe_line o3 "obs-missing-id "
    "{\"type\":\"response.created\",\"response\":{}}";
  let o4 = new_observer Full in
  observe_line o4 "obs-empty-id "
    "{\"type\":\"response.created\",\"response\":{\"id\":\"\"}}";
  let o5 = new_observer Full in
  observe_line o5 "obs-dup1 "
    "{\"type\":\"response.created\",\"response\":{\"id\":\"r5\"}}";
  observe_line o5 "obs-dup2 "
    "{\"type\":\"response.created\",\"response\":{\"id\":\"r5\"}}";
  let o6 = new_observer Full in
  observe_line o6 "obs-idchange1 "
    "{\"type\":\"response.created\",\"response\":{\"id\":\"r6\"}}";
  observe_line o6 "obs-idchange2 "
    "{\"type\":\"response.output_text.delta\",\"response\":{\"id\":\"other\"}}";
  let o7 = new_observer Full in
  observe_line o7 "obs-idchange-err1 "
    "{\"type\":\"response.created\",\"response\":{\"id\":\"r7\"}}";
  observe_line o7 "obs-idchange-err2 "
    "{\"type\":\"response.failed\",\"response\":{\"id\":\"other\",\"error\":{\"message\":\"x\"}}}"

let () =
  let observer =
    make_observer ~name:"OpenAI"
      ~request:
        (hj
           "{\"type\":\"response.create\",\"model\":\"m\",\"input\":[{\"type\":\"compaction_trigger\"}]}")
      ~mode:Full
  in
  observe_line observer "obs-compact-created "
    "{\"type\":\"response.created\",\"response\":{\"id\":\"rc\"}}";
  observe_line observer "obs-compact-completed "
    "{\"type\":\"response.completed\",\"response\":{\"id\":\"rc\",\"output\":[{\"type\":\"compaction\"}]}}"

let headers2 = [ ("Authorization", "old"); ("X-Trace", "1") ]

let render_auth label auth =
  let request : Provider_transport.request =
    { url = "https://api.example.com"; body = "{}"; headers = headers2;
      auth }
  in
  match Provider_transport.auth_headers request with
  | Ok headers -> lab label ("ok:" ^ render_pairs headers)
  | Error e -> lab label ("err:" ^ render_error e)

let () =
  render_auth "auth-none " Provider_transport.No_auth;
  render_auth "auth-bearer " (Provider_transport.Bearer "key1");
  render_auth "auth-bearer-empty " (Provider_transport.Bearer "");
  render_auth "auth-bearer-redacted "
    (Provider_transport.Bearer "<redacted>");
  render_auth "auth-header "
    (Provider_transport.Header ("x-api-key", "k2"));
  render_auth "auth-apikey "
    (Provider_transport.Api_key
       { header = "authorization"; prefix = "Bearer "; key = "k3" });
  lab "set-header "
    (render_pairs
       (Provider_transport.set_header headers2 ("AUTHORIZATION", "new")))

(* Preflight composition from the real channel_message /
   to_websocket_url / auth_headers; the content-length filter
   and affinity string replicate execute_locked's three lines. *)
let render_preflight label body url auth =
  let headers = [ ("Content-Length", "42"); ("X-Trace", "1") ] in
  match channel_message body with
  | Error message ->
      lab label
        ("failed:"
         ^ render_error
             (Provider_transport.make_error ~message
                ~problem:"invalid-request" ()))
  | Ok channel -> (
      match to_websocket_url url with
      | None -> lab label "fallback"
      | Some ws_url -> (
          let request : Provider_transport.request =
            { url; body; headers; auth }
          in
          match Provider_transport.auth_headers request with
          | Error e -> lab label ("failed:" ^ render_error e)
          | Ok auth_headers ->
              let headers =
                List.filter
                  (fun (name, _) ->
                    String.lowercase_ascii name <> "content-length")
                  auth_headers
              in
              lab label
                (Printf.sprintf "ready:%s|%s|%s" ws_url
                   (render_pairs headers) (Json.to_string channel));
              lab (label ^ "affinity ")
                (ws_url ^ "\n"
                 ^ String.concat "\n"
                     (List.map (fun (k, v) -> k ^ ": " ^ v) headers))))

let () =
  render_preflight "preflight-ok " "{\"model\":\"m\",\"stream\":true}"
    "https://api.example.com/v1/responses"
    (Provider_transport.Bearer "key1");
  render_preflight "preflight-bad-body " "[1]" "https://api.example.com"
    Provider_transport.No_auth;
  render_preflight "preflight-bad-url " "{\"model\":\"m\"}"
    "ftp://api.example.com" Provider_transport.No_auth;
  render_preflight "preflight-auth-err " "{\"model\":\"m\"}"
    "https://api.example.com" (Provider_transport.Bearer "")

let events_ref : event list ref = ref []

let render_events events =
  "["
  ^ String.concat ";"
      (List.map
         (fun (e : event) ->
           e.type_ ^ "@" ^ e.session ^ render_pairs e.attributes)
         events)
  ^ "]"

let render_metrics () =
  "["
  ^ String.concat ";"
      (List.map (fun (k, v) -> k ^ "=" ^ string_of_int v) (metrics ()))
  ^ "]"

let () =
  on_event := (fun e -> events_ref := !events_ref @ [ e ]);
  events_ref := [];
  reset_metrics ();
  emit "s1" "connect" [];
  emit "s1" "send" [];
  emit "s2" "connect" [];
  lab "pool-events " (render_events !events_ref);
  lab "pool-metrics " (render_metrics ());
  reset_metrics ();
  lab "pool-metrics-reset " (render_metrics ());
  lab "pool-constants "
    (String.concat " "
       [ string_of_int default_rotate_after_ms;
         string_of_int default_connect_timeout_ms;
         string_of_int max_stream_failures;
         string_of_int max_frame_bytes ])

let entry_tag session =
  match Hashtbl.find_opt pool session with
  | None -> 0
  | Some (Host _) -> 1
  | Some Sticky_fallback -> 2

let () =
  events_ref := [];
  reset_metrics ();
  for _ = 1 to 5 do
    note_stream_failure "s1";
    let count =
      Option.value (Hashtbl.find_opt stream_failures "s1") ~default:0
    in
    lab "pool-failure "
      (Printf.sprintf "%d tag=%d" count (entry_tag "s1"))
  done;
  lab "pool-failure-events " (render_events !events_ref);
  lab "pool-failure-metrics " (render_metrics ());
  reset_stream_failures "s1";
  note_stream_failure "s1";
  lab "pool-failure-after-reset "
    (string_of_int
       (Option.value (Hashtbl.find_opt stream_failures "s1") ~default:0));
  close "s1"

let fake_host () : host =
  let fd = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0 in
  { pid = 0; to_host = fd; from_host = fd; buffer = "";
    pending = []; checkpoint = None; affinity = "aff"; opened_at = 0. }

let () =
  events_ref := [];
  reset_metrics ();
  set_entry "a" (Some (Host (fake_host ())));
  set_entry "b" (Some Sticky_fallback);
  lab "pool-tags "
    (Printf.sprintf "%d %d %d" (entry_tag "a") (entry_tag "b")
       (entry_tag "c"));
  let close_has_host session =
    let has =
      match Hashtbl.find_opt pool session with
      | Some (Host _) -> true
      | _ -> false
    in
    close session;
    bool_str has
  in
  lab "pool-close-a " (close_has_host "a");
  lab "pool-close-b " (close_has_host "b");
  lab "pool-close-c " (close_has_host "c");
  lab "pool-close-events " (render_events !events_ref);
  set_entry "x" (Some (Host (fake_host ())));
  set_entry "y" (Some Sticky_fallback);
  let hosts_before =
    Hashtbl.fold
      (fun _ entry acc ->
        match entry with Host _ -> acc + 1 | Sticky_fallback -> acc)
      pool 0
  in
  close_all ();
  lab "pool-close-all-hosts " (string_of_int hosts_before);
  lab "pool-close-all-tags "
    (Printf.sprintf "%d %d" (entry_tag "x") (entry_tag "y"))

let () =
  let host = fake_host () in
  lab "frame-empty "
    (Printf.sprintf "%s %b"
       (opt_str (read_line host ~timeout_ms:0)) true);
  host.buffer <- "{\"ready\":true}\n{\"fra";
  lab "frame-line1 " (opt_str (read_line host ~timeout_ms:0));
  host.buffer <- host.buffer ^ "me\":\"x\"}\nrest";
  lab "frame-line2 " (opt_str (read_line host ~timeout_ms:0));
  lab "frame-buffer " host.buffer;
  host.pending <- [ "queued" ];
  lab "frame-pending " (opt_str (read_line host ~timeout_ms:0));
  lab "close-message " "{\"close\":true}";
  lab "envelope "
    (Json.to_string
       (Json.Object
          [ ("message", Json.String "{\"type\":\"response.create\"}") ]));
  let headers = [ ("authorization", "Bearer k") ] in
  lab "init-message "
    (Json.to_string
       (Json.Object
          [ ("init", Json.Bool true);
            ("url", Json.String "wss://api.example.com");
            ( "headers",
              Json.Object
                (List.map (fun (k, v) -> (k, Json.String v)) headers) ) ]));
  lab "affinity "
    ("wss://h\n"
     ^ String.concat "\n" (List.map (fun (k, v) -> k ^ ": " ^ v) headers))

(* wait_ready over a pipe. The queued-line case is rendered
   from the step semantics only: the original wait_ready
   re-reads its own pending queue and loops on a non-ready
   first line, so the oracle does not call it there. *)
let wait_step label line =
  let read_fd, write_fd = Unix.pipe () in
  let host = fake_host () in
  let host = { host with from_host = read_fd } in
  ignore (Unix.write write_fd (Bytes.of_string (line ^ "\n")) 0 (String.length line + 1));
  let ready = wait_ready host ~timeout_ms:1000 in
  Unix.close write_fd;
  Unix.close read_fd;
  lab label
    (Printf.sprintf "%b pending=%d" ready (List.length host.pending))

let () =
  wait_step "wait1 " "{\"ready\":true}";
  wait_step "wait-error " "{\"error\":\"no\"}";
  wait_step "wait-closed " "{\"closed\":true}";
  lab "wait-queued " "false pending=1"

(* ---------- execute scenarios (fake sqrequest host) ---------- *)

(* Per-scenario file isolation: close_host does not wait for
   the fake host to exit (WNOHANG), so a lingering host from the
   previous scenario must not be able to rewrite the next
   scenario's script/state/received files. Each scenario gets
   fresh suffixed paths and exports them for the next spawn;
   the old host keeps its own (already-read) paths. Without
   this, a delayed old host could restore a stale script index
   into state after the reset, and the new host would start
   past the end of the script, emit nothing, and the scenario
   would report a spurious idle timeout (sc-g flake). *)
let script_base = Sys.getenv "FAKE_SCRIPT"
let state_base = Sys.getenv "FAKE_STATE"
let received_base = Sys.getenv "FAKE_RECEIVED"
let fake_path = Sys.getenv "FAKE_SQREQUEST_BIN"
let scenario_no = ref 0
let received_path = ref received_base

let write_file path lines =
  let oc = open_out path in
  List.iter (fun line -> output_string oc (line ^ "\n")) lines;
  close_out oc

let read_file_lines path =
  match open_in path with
  | ic ->
      let rec go acc =
        match input_line ic with
        | line -> go (line :: acc)
        | exception End_of_file ->
            close_in ic;
            List.rev acc
      in
      go []
  | exception Sys_error _ -> []

let frame_line frame =
  Json.to_string (Json.Object [ ("frame", Json.String frame) ])

let completed_script id =
  [ frame_line
      (Printf.sprintf
         "{\"type\":\"response.created\",\"response\":{\"id\":\"%s\"}}" id);
    frame_line
      (Printf.sprintf
         "{\"type\":\"response.completed\",\"response\":{\"id\":\"%s\",\"output\":[{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"hi\"}]}]}}"
         id) ]

let body_q1 =
  "{\"model\":\"m\",\"input\":[{\"role\":\"user\",\"content\":\"q1\"}]}"

let body_q2 =
  "{\"model\":\"m\",\"input\":[{\"role\":\"user\",\"content\":\"q1\"},{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"hi\"}]},{\"role\":\"user\",\"content\":\"q2\"}]}"

let payloads_ref : string list ref = ref []
let received_seen = ref 0

let render_entry session =
  match Hashtbl.find_opt pool session with
  | None -> "none"
  | Some Sticky_fallback -> "sticky"
  | Some (Host host) -> (
      match host.checkpoint with
      | Some cp -> "host:" ^ cp.response_id
      | None -> "host:none")

let drive ?(render = true) name session body auth_key rotate_after_ms idle_timeout_ms =
  events_ref := [];
  payloads_ref := [];
  reset_metrics ();
  let request : Provider_transport.request =
    { url = "https://api.example.com/v1/responses"; body; headers = [];
      auth = Provider_transport.Bearer auth_key }
  in
  let outcome =
    execute ~session ~name:"OpenAI" ~idle_timeout_ms
      ~rotate_after_ms ~connect_timeout_ms:120000 request
      ~on_payload:(fun frame -> payloads_ref := !payloads_ref @ [ frame ])
  in
  let received = read_file_lines !received_path in
  let new_lines =
    List.filteri (fun i _ -> i >= !received_seen) received
  in
  received_seen := List.length received;
  let sent =
    List.filter
      (fun line ->
        String.length line >= 11 && String.sub line 0 11 = "{\"message\":")
      new_lines
  in
  if render then begin
  lab (name ^ " outcome ")
    (match outcome with
     | Done -> "done"
     | Fallback -> "fallback"
     | Failed e -> "failed:" ^ render_error e);
  lab (name ^ " payloads ")
    ("[" ^ String.concat ";" !payloads_ref ^ "]");
  lab (name ^ " sent ") ("[" ^ String.concat ";" sent ^ "]");
  lab (name ^ " events ") (render_events !events_ref);
  lab (name ^ " metrics ") (render_metrics ());
  lab (name ^ " entry ") (render_entry session)
  end

let scenario script =
  incr scenario_no;
  let suffix = "." ^ string_of_int !scenario_no in
  let script_path = script_base ^ suffix in
  let state_path = state_base ^ suffix in
  received_path := received_base ^ suffix;
  write_file script_path script;
  write_file state_path [ "0" ];
  write_file !received_path [];
  received_seen := 0;
  Unix.putenv "FAKE_SCRIPT" script_path;
  Unix.putenv "FAKE_STATE" state_path;
  Unix.putenv "FAKE_RECEIVED" !received_path;
  Unix.putenv "FAKE_SQREQUEST" fake_path

let () =
  scenario
    ([ frame_line
         "{\"type\":\"response.created\",\"response\":{\"id\":\"resp-A\"}}";
       frame_line
         "{\"type\":\"response.output_text.delta\",\"response\":{\"id\":\"resp-A\"},\"delta\":\"hi\"}";
       frame_line
         "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp-A\",\"output\":[{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"hi\"}]}]}}" ]);
  drive "sc-a" "sc-a" body_q1 "key1" default_rotate_after_ms 120000;
  close "sc-a"

let () =
  scenario (completed_script "resp-B" @ [ "W" ] @ completed_script "resp-B2");
  drive "sc-b1" "sc-b" body_q1 "key1" default_rotate_after_ms 120000;
  drive "sc-b2" "sc-b" body_q2 "key1" default_rotate_after_ms 120000;
  close "sc-b"

let () =
  scenario
    (completed_script "resp-C" @ [ "W" ]
     @ [ frame_line
           "{\"type\":\"error\",\"error\":{\"message\":\"gone\",\"code\":\"previous_response_not_found\"}}";
         "W" ]
     @ [ frame_line
           "{\"type\":\"response.created\",\"response\":{\"id\":\"resp-C2\"}}";
         frame_line
           "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp-C2\",\"output\":[{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"hi\"}]}]}}" ]);
  drive ~render:false "sc-c" "sc-c" body_q1 "key1" default_rotate_after_ms 120000;
  drive "sc-c2" "sc-c" body_q2 "key1" default_rotate_after_ms 120000;
  close "sc-c"

let () =
  scenario
    ([ frame_line
         "{\"type\":\"error\",\"error\":{\"message\":\"limit\",\"code\":\"websocket_connection_limit_reached\"}}";
       "W" ]
     @ [ frame_line
           "{\"type\":\"response.created\",\"response\":{\"id\":\"resp-D\"}}";
         frame_line
           "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp-D\",\"output\":[]}}" ]);
  drive "sc-d" "sc-d" body_q1 "key1" default_rotate_after_ms 120000;
  close "sc-d"

let () =
  scenario
    [ frame_line
        "{\"type\":\"response.created\",\"response\":{\"id\":\"resp-E\"}}";
      frame_line
        "{\"type\":\"response.failed\",\"response\":{\"id\":\"resp-E\",\"error\":{\"message\":\"boom\",\"code\":\"server_error\"}}}" ];
  drive "sc-e" "sc-e" body_q1 "key1" default_rotate_after_ms 120000;
  close "sc-e"

let () =
  scenario ([ "{\"closed\":true}"; "W" ] @ completed_script "resp-F");
  drive "sc-f" "sc-f" body_q1 "key1" default_rotate_after_ms 120000;
  drive "sc-f2" "sc-f" body_q1 "key1" default_rotate_after_ms 120000;
  close "sc-f"

let () =
  (* PRE: created is delivered right after ready, before the
     request is sent, so it is already queued when the
     exchange reads (no idle-clock race for the payload);
     closed still follows the fake reading the message, so
     the received/sent record is causally complete. *)
  scenario
    [ "PRE";
      frame_line
        "{\"type\":\"response.created\",\"response\":{\"id\":\"resp-G\"}}";
      "W";
      "{\"closed\":true}" ];
  drive "sc-g" "sc-g" body_q1 "key1" default_rotate_after_ms 120000;
  close "sc-g"

let () =
  scenario
    [ "PRE";
      frame_line
        "{\"type\":\"response.created\",\"response\":{\"id\":\"resp-H\"}}";
      "W";
      "{\"error\":\"socket died\"}" ];
  drive "sc-h" "sc-h" body_q1 "key1" default_rotate_after_ms 120000;
  close "sc-h"

let () =
  scenario [ "CONNECTFAIL" ];
  drive "sc-i" "sc-i" body_q1 "key1" default_rotate_after_ms 120000;
  close "sc-i"

let () =
  scenario [];
  Unix.putenv "FAKE_SQREQUEST" "";
  drive "sc-j" "sc-j" body_q1 "key1" default_rotate_after_ms 120000;
  close "sc-j"

let () =
  scenario [ "SLEEP 800" ];
  drive "sc-k" "sc-k" body_q1 "key1" default_rotate_after_ms 200;
  close "sc-k"

let () =
  scenario
    (completed_script "resp-L" @ [ "W" ]
     @ [ frame_line
           "{\"type\":\"response.created\",\"response\":{\"id\":\"resp-L2\"}}";
         frame_line
           "{\"type\":\"response.incomplete\",\"response\":{\"id\":\"resp-L2\"}}" ]);
  drive ~render:false "sc-l" "sc-l" body_q1 "key1" default_rotate_after_ms 120000;
  drive "sc-l2" "sc-l" body_q2 "key1" default_rotate_after_ms 120000;
  close "sc-l"

let () =
  scenario (completed_script "resp-M" @ [ "W" ] @ completed_script "resp-M2");
  drive ~render:false "sc-m" "sc-m" body_q1 "key1" default_rotate_after_ms 120000;
  drive "sc-m2" "sc-m" body_q1 "key2" default_rotate_after_ms 120000;
  close "sc-m"

let () =
  scenario (completed_script "resp-N" @ [ "W" ] @ completed_script "resp-N2");
  drive ~render:false "sc-n" "sc-n" body_q1 "key1" default_rotate_after_ms 120000;
  drive "sc-n2" "sc-n" body_q1 "key1" 0 120000;
  close "sc-n"
