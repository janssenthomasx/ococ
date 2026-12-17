open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("sqhost: " ^ name)

let write_script path body =
  let oc = open_out path in
  output_string oc body;
  close_out oc;
  Unix.chmod path 0o755

(* Fake sqrequest speaking both modes: resident host frames
   (thread per request, chunks interleaved with delays) and
   --curl-compat one-shot. Echoes the request body back so a
   demux mix-up shows as another request's payload. *)
let fake_host =
  {|#!/usr/bin/env python3
import sys, json, threading, time
out_lock = threading.Lock()
def send(obj, payload=b""):
    with out_lock:
        sys.stdout.buffer.write((json.dumps(obj) + "\n").encode() + payload)
        sys.stdout.buffer.flush()
if "--curl-compat" in sys.argv:
    data = sys.stdin.buffer.read()
    body = data.split(b"\n", 1)[1] if b"\n" in data else b""
    sys.stdout.buffer.write(b"HTTP/1.1 200 OK\r\ncontent-type: text/plain\r\n\r\noneshot:" + body)
    sys.exit(0)
def handle(meta, body):
    rid = meta["id"]
    if "slow" in meta["url"]:
        time.sleep(5)
    send({"id": rid, "type": "head", "status": 200, "statusText": "OK",
          "headers": [["content-type", "text/plain"]]})
    # split echo into pieces with delays so frames interleave
    text = b"echo:" + body
    for i in range(0, len(text), 3):
        send({"id": rid, "type": "chunk", "len": len(text[i:i+3])}, text[i:i+3])
        time.sleep(0.01)
    send({"id": rid, "type": "end"})
while True:
    line = sys.stdin.buffer.readline()
    if not line:
        break
    meta = json.loads(line)
    if meta.get("cancel"):
        continue
    body = sys.stdin.buffer.read(meta.get("body_len", 0))
    threading.Thread(target=handle, args=(meta, body), daemon=True).start()
|}

(* Host mode dies instantly; one-shot works: pre-head death must
   replay through one-off spawn. *)
let crash_host =
  {|#!/usr/bin/env python3
import sys
if "--curl-compat" in sys.argv:
    data = sys.stdin.buffer.read()
    body = data.split(b"\n", 1)[1] if b"\n" in data else b""
    sys.stdout.buffer.write(b"HTTP/1.1 200 OK\r\ncontent-type: text/plain\r\n\r\noneshot:" + body)
    sys.exit(0)
sys.stderr.write("host boom\n")
sys.exit(3)
|}

let request ?timeouts tag =
  Provider_transport.make_request
    ~url:("http://127.0.0.1:9/" ^ tag)
    ~body:("payload-" ^ tag) ?timeouts ()

let () =
  let dir = Filename.temp_file "sqhost-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  let fake = Filename.concat dir "sqrequest-fake" in
  write_script fake fake_host;
  Unix.putenv "OPENCODE_SQREQUEST" fake;
  Unix.putenv "OPENCODE_TRANSPORT" "sqrequest";
  Unix.putenv "OPENCODE_SQREQUEST_HOST" "1";
  (* single pooled request *)
  (match Provider_transport.send_collect (request "one") with
   | Ok (_, body) -> check "pooled echo" (body = "echo:payload-one")
   | Error e -> check ("pooled send: " ^ e.message) false);
  let pid1 = Provider_transport.pool_pid_for_test () in
  check "host resident" (pid1 <> None);
  (* second request reuses the same host process *)
  (match Provider_transport.send_collect (request "two") with
   | Ok (_, body) -> check "pooled echo 2" (body = "echo:payload-two")
   | Error e -> check ("pooled send 2: " ^ e.message) false);
  check "same host pid" (Provider_transport.pool_pid_for_test () = pid1);
  (* concurrent requests: frames interleave, payloads must not mix.
     10 > pool_max_active 8, so overflow also exercises the
     one-shot fallback path. *)
  let results = Array.make 10 "" in
  let threads =
    Array.init 10 (fun i ->
        Thread.create
          (fun () ->
            let tag = Printf.sprintf "c%d" i in
            results.(i) <-
              (match Provider_transport.send_collect (request tag) with
               | Ok (_, body) -> body
               | Error e -> "ERROR:" ^ e.message))
          ())
  in
  Array.iter Thread.join threads;
  Array.iteri
    (fun i body ->
      let tag = Printf.sprintf "c%d" i in
      check
        ("concurrent " ^ tag ^ " got " ^ body)
        (body = "echo:payload-" ^ tag
        || body = "oneshot:payload-" ^ tag))
    results;
  (* headers timeout cancels on the host; host stays alive *)
  let slow_timeouts =
    {
      Provider_transport.total_ms = None;
      headers_ms = Some 300;
      chunk_ms = Some 900_000;
    }
  in
  (match
     Provider_transport.send_collect
       (request ~timeouts:slow_timeouts "slow")
   with
   | Error e -> check "slow timeout problem" (e.problem = "timeout")
   | Ok _ -> check "slow must time out" false);
  (match Provider_transport.send_collect (request "after-cancel") with
   | Ok (_, body) ->
       check "host alive after cancel" (body = "echo:payload-after-cancel")
   | Error e -> check ("after cancel: " ^ e.message) false);
  (* kill the host: next request starts a fresh one *)
  Provider_transport.pool_kill_for_test ();
  Unix.sleepf 0.3;
  (match Provider_transport.send_collect (request "restart") with
   | Ok (_, body) ->
       check "restart echo"
         (body = "echo:payload-restart"
         || body = "oneshot:payload-restart")
   | Error e -> check ("restart: " ^ e.message) false);
  (match Provider_transport.send_collect (request "restart2") with
   | Ok (_, body) -> check "restart pooled" (body = "echo:payload-restart2")
   | Error e -> check ("restart2: " ^ e.message) false);
  (* host that dies pre-head: transparent one-shot replay *)
  let crash = Filename.concat dir "sqrequest-crash" in
  write_script crash crash_host;
  Unix.putenv "OPENCODE_SQREQUEST" crash;
  (match Provider_transport.send_collect (request "fallback") with
   | Ok (_, body) ->
       check "pre-head fallback" (body = "oneshot:payload-fallback")
   | Error e -> check ("fallback: " ^ e.message) false);
  (* host disabled: straight one-shot *)
  Unix.putenv "OPENCODE_SQREQUEST" fake;
  Unix.putenv "OPENCODE_SQREQUEST_HOST" "0";
  (match Provider_transport.send_collect (request "disabled") with
   | Ok (_, body) -> check "host disabled" (body = "oneshot:payload-disabled")
   | Error e -> check ("disabled: " ^ e.message) false);
  print_endline "test_sqhost ok"
