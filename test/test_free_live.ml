open Ocaml_opencode_lib

(* Official free-model path end to end against a mock catalog +
   inference gateway (no real network, no real key): signed out
   with no config, [models] lists the free models from the fetched
   catalog, [run] defaults to the preferred free model with the
   public placeholder key and the full companion headers, the
   anthropic-package free model routes to Messages, the
   @ai-sdk/openai free model (muse-ember-1.1-free) routes to
   Responses with the same public key and companion headers, a
   FreeUsageLimitError refusal maps to the original wording, and
   the KV cache serves the catalog offline afterwards. *)

let check name condition =
  if not condition then failwith ("free_live: " ^ name)

let contains = Provider_openai.contains_ci

let count_occurrences haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i acc =
    if i + n > h then acc
    else if String.sub haystack i n = needle then go (i + n) (acc + 1)
    else go (i + 1) acc
  in
  go 0 0

(* The captured request whose head contains [needle], so header
   assertions bind to that request and not an earlier one. *)
let request_segment log needle =
  let marker = "\n---request---\n" in
  let rec split start acc =
    let rec find i =
      if i + String.length marker > String.length log then None
      else if String.sub log i (String.length marker) = marker then Some i
      else find (i + 1)
    in
    match find start with
    | None -> List.rev (String.sub log start (String.length log - start) :: acc)
    | Some i ->
        split (i + String.length marker)
          (String.sub log start (i - start) :: acc)
  in
  split 0 [] |> List.find_opt (fun segment -> contains segment needle)
  |> Option.value ~default:""

let catalog_json port =
  Printf.sprintf
    {|{"opencode":{"id":"opencode","env":["OPENCODE_API_KEY"],"npm":"@ai-sdk/openai-compatible","api":"http://127.0.0.1:%d/inference/openai/v1","name":"OpenCode","models":{"big-pickle":{"id":"big-pickle","name":"Big Pickle","release_date":"2026-01-02","modalities":{"input":["text"],"output":["text"]},"cost":{"input":0,"output":0},"limit":{"context":200000,"output":32000}},"paid-1":{"id":"paid-1","name":"Paid One","release_date":"2026-02-01","modalities":{"input":["text"],"output":["text"]},"cost":{"input":1,"output":2},"limit":{"context":200000,"output":32000}},"claude-free":{"id":"claude-free","name":"Claude Free","release_date":"2026-01-03","modalities":{"input":["text"],"output":["text"]},"cost":{"input":0,"output":0},"limit":{"context":200000,"output":32000},"provider":{"npm":"@ai-sdk/anthropic","api":"http://127.0.0.1:%d/inference/anthropic/v1"}},"muse-ember-1.1-free":{"id":"muse-ember-1.1-free","name":"Muse Ember 1.1 Free","release_date":"2026-01-04","modalities":{"input":["text"],"output":["text"]},"cost":{"input":0,"output":0},"limit":{"context":1048576,"output":270000},"provider":{"npm":"@ai-sdk/openai","api":"http://127.0.0.1:%d/inference/openai/v1"}}}}}|}
    port port port

let start_server capture_path =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 8;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> failwith "getsockname"
  in
  match Unix.fork () with
  | 0 ->
      let respond fd text =
        let rec go pos =
          if pos < String.length text then
            go
              (pos
              + Unix.write_substring fd text pos (String.length text - pos))
        in
        go 0
      in
      let read_request fd =
        let buf = Buffer.create 1024 in
        let chunk = Bytes.create 4096 in
        let rec go () =
          let text = Buffer.contents buf in
          let header_end =
            let rec find i =
              if i + 4 <= String.length text
                 && String.sub text i 4 = "\r\n\r\n"
              then Some (i + 4)
              else if i < String.length text then find (i + 1)
              else None
            in
            find 0
          in
          match header_end with
          | Some body_start ->
              let head = String.sub text 0 body_start in
              let length =
                String.split_on_char '\n' head
                |> List.find_map (fun line ->
                       let line =
                         String.lowercase_ascii (String.trim line)
                       in
                       if
                         String.length line > 15
                         && String.sub line 0 15 = "content-length:"
                       then
                         int_of_string_opt
                           (String.trim
                              (String.sub line 15
                                 (String.length line - 15)))
                       else None)
                |> Option.value ~default:0
              in
              if String.length text - body_start >= length then text
              else begin
                let n = Unix.read fd chunk 0 (Bytes.length chunk) in
                if n = 0 then text
                else begin
                  Buffer.add_subbytes buf chunk 0 n;
                  go ()
                end
              end
          | None ->
              let n = Unix.read fd chunk 0 (Bytes.length chunk) in
              if n = 0 then Buffer.contents buf
              else begin
                Buffer.add_subbytes buf chunk 0 n;
                go ()
              end
        in
        go ()
      in
      (try
         while true do
           let fd, _ = Unix.accept sock in
           (try
              let request = read_request fd in
              let oc =
                open_out_gen [ Open_append; Open_creat ] 0o600 capture_path
              in
              output_string oc request;
              output_string oc "\n---request---\n";
              close_out oc;
              if contains request "GET /experimental/v2.0/api.json" then
                let body = catalog_json port in
                respond fd
                  (Printf.sprintf
                     "HTTP/1.1 200 OK\r\ncontent-type: application/json\r\n\
                      etag: \"free-v1\"\r\ncontent-length: %d\r\n\r\n%s"
                     (String.length body) body)
              else if
                contains request "POST /inference/openai/v1/responses"
              then
                respond fd
                  ("HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
                  ^ "data: {\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"content\":[]}}\n\n"
                  ^ "data: {\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"ember 42\"}\n\n"
                  ^ "data: {\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"ember 42\"}]}}\n\n"
                  ^ "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"output\":[],\"usage\":{\"input_tokens\":3,\"output_tokens\":2,\"total_tokens\":5}}}\n\n")
              else if
                contains request "POST /inference/openai/v1/chat/completions"
              then
                if contains request "limit please" then
                  respond fd
                    ("HTTP/1.1 429 Too Many Requests\r\n"
                    ^ "content-type: application/json\r\n"
                    ^ "retry-after: 3600\r\n\r\n"
                    ^ {|{"type":"error","error":{"type":"FreeUsageLimitError","message":"Rate limit exceeded. Please try again later."}}|})
                else
                  respond fd
                    ("HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
                    ^ "data: {\"choices\":[{\"delta\":{\"content\":\"42\"},\"finish_reason\":\"stop\"}]}\n\n"
                    ^ "data: [DONE]\n\n")
              else if
                contains request "POST /inference/anthropic/v1/messages"
              then
                respond fd
                  ("HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
                  ^ "event: message_start\n"
                  ^ "data: {\"type\":\"message_start\",\"message\":{\"usage\":{\"input_tokens\":3,\"output_tokens\":0}}}\n\n"
                  ^ "event: content_block_start\n"
                  ^ "data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}\n\n"
                  ^ "event: content_block_delta\n"
                  ^ "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"claude free\"}}\n\n"
                  ^ "event: content_block_stop\n"
                  ^ "data: {\"type\":\"content_block_stop\",\"index\":0}\n\n"
                  ^ "event: message_delta\n"
                  ^ "data: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":2}}\n\n"
                  ^ "event: message_stop\n"
                  ^ "data: {\"type\":\"message_stop\"}\n\n")
              else
                respond fd
                  "HTTP/1.1 404 Not Found\r\ncontent-length: 0\r\n\r\n"
            with _ -> ());
           (try Unix.close fd with _ -> ())
         done
       with _ -> ());
      exit 0
  | pid ->
      Unix.close sock;
      (pid, port)

let read_file path =
  if not (Sys.file_exists path) then ""
  else
    let ic = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () -> really_input_string ic (in_channel_length ic))

(* Run a CLI command with stdout+stderr captured to files. *)
let capture argv =
  let out_path = Filename.temp_file "free-live-out" ".txt" in
  let err_path = Filename.temp_file "free-live-err" ".txt" in
  flush stdout;
  flush stderr;
  let saved_out = Unix.dup Unix.stdout in
  let saved_err = Unix.dup Unix.stderr in
  let out_fd =
    Unix.openfile out_path [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600
  in
  let err_fd =
    Unix.openfile err_path [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600
  in
  Unix.dup2 out_fd Unix.stdout;
  Unix.dup2 err_fd Unix.stderr;
  Unix.close out_fd;
  Unix.close err_fd;
  let code =
    Fun.protect
      ~finally:(fun () ->
        flush stdout;
        flush stderr;
        Unix.dup2 saved_out Unix.stdout;
        Unix.dup2 saved_err Unix.stderr;
        Unix.close saved_out;
        Unix.close saved_err)
      (fun () -> Cli.run argv)
  in
  (code, read_file out_path, read_file err_path)

let () =
  (* Error mapping unit checks. *)
  let mapped =
    Runner_provider.error_of_transport
      (Provider_transport.make_error
         ~message:"Rate limit exceeded. Please try again later."
         ~problem:"rate-limit" ~status:429 ~code:"FreeUsageLimitError"
         ~retry_after_ms:3_600_000 ~retryable:true ())
  in
  check "free-limit type" (mapped.error.type_ = "provider.free-limit");
  check "free-limit session type"
    (Runner_provider.session_error_type mapped.error.type_
    = "provider.free-limit");
  check "free-limit message"
    (mapped.error.message
    = "Free usage limit reached. Connect a provider or subscribe to \
       OpenCode Go to keep going, or switch models.");
  check "free-limit not retryable" (not mapped.retryable);
  check "free-limit status/retryAfter preserved"
    (mapped.error.status = Some 429
    && mapped.error.retryAfterMs = Some 3_600_000);
  (* Isolated home/cache/config/db; catalog source is the mock. *)
  let dir = Filename.temp_file "lion-free-live" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let capture_path = Filename.concat dir "requests.log" in
  let pid, port = start_server capture_path in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ());
      try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.putenv "HOME" dir;
      Unix.putenv "XDG_CACHE_HOME" (Filename.concat dir "cache");
      Unix.putenv "XDG_DATA_HOME" (Filename.concat dir "data");
      Unix.putenv "XDG_STATE_HOME" (Filename.concat dir "state");
      Unix.putenv "OPENCODE_DB" (Filename.concat dir "opencode.db");
      Unix.putenv "OPENCODE_CONFIG_DIR" (Filename.concat dir "config");
      Unix.putenv "OPENCODE_MODELS_URL"
        (Printf.sprintf "http://127.0.0.1:%d" port);
      Unix.putenv "OPENCODE_MODELS_PATH" "";
      Unix.putenv "OPENCODE_DISABLE_MODELS_FETCH" "";
      Unix.putenv "OPENCODE_DISABLE_FREE_MODELS" "";
      Unix.putenv "OPENCODE_API_KEY" "";
      Unix.putenv "OPENCODE_CLIENT" "cli";
      (* No config at all: models lists free, paid stays disabled.
         First call serves the bundled snapshot while the custom
         source refreshes in the background (models-dev.ts
         populate/refresh); poll until the refreshed catalog lands
         in cache, as a second original invocation would see it. *)
      let code, out, _ =
        let rec poll attempts =
          let code, out, err = capture [| "opencode"; "models" |] in
          if contains out "opencode/claude-free" || attempts <= 0 then
            (code, out, err)
          else begin
            Thread.delay 0.1;
            poll (attempts - 1)
          end
        in
        poll 50
      in
      check "models exit 0" (code = 0);
      check "models lists big-pickle" (contains out "opencode/big-pickle");
      check "models lists anthropic free"
        (contains out "opencode/claude-free");
      check "models lists responses free"
        (contains out "opencode/muse-ember-1.1-free");
      check "models hides paid" (not (contains out "opencode/paid-1"));
      (* Default run picks the preferred free model and sends the
         public key plus every companion header. *)
      let code, out, err =
        capture [| "opencode"; "run"; "17+25" |]
      in
      check ("run exit 0: " ^ err) (code = 0);
      check "run output" (contains out "42");
      let log = read_file capture_path in
      check "catalog fetched once"
        (count_occurrences log "GET /experimental/v2.0/api.json" = 1);
      check "inference path"
        (contains log "POST /inference/openai/v1/chat/completions");
      check "bearer public" (contains log "authorization: bearer public");
      check "user agent"
        (contains log "user-agent: opencode/latest/2.5.1/cli");
      List.iter
        (fun header ->
          check ("header " ^ header) (contains log header))
        [
          "x-opencode-session-id: ses_";
          "x-session-affinity: ses_";
          "x-session-id: ses_";
          "x-opencode-project:";
          "x-opencode-session: ses_";
          "x-opencode-client: cli";
        ];
      check "wire model big-pickle"
        (contains log "\"model\":\"big-pickle\"");
      (* Anthropic-package free model routes to Messages with the
         public key as x-api-key. *)
      let code, out, err =
        capture
          [| "opencode"; "run"; "-m"; "opencode/claude-free"; "hello" |]
      in
      check ("anthropic run exit 0: " ^ err) (code = 0);
      check "anthropic output" (contains out "claude free");
      let log = read_file capture_path in
      check "anthropic path"
        (contains log "POST /inference/anthropic/v1/messages");
      check "anthropic x-api-key public"
        (contains log "x-api-key: public");
      check "anthropic version header"
        (contains log "anthropic-version:");
      check "catalog still fetched once"
        (count_occurrences log "GET /experimental/v2.0/api.json" = 1);
      (* @ai-sdk/openai free model routes to Responses through
         Runner_routing, still signed out: Bearer public plus the
         full companion headers on that very request. *)
      let code, out, err =
        capture
          [|
            "opencode";
            "run";
            "-m";
            "opencode/muse-ember-1.1-free";
            "17+25";
          |]
      in
      check ("responses run exit 0: " ^ err) (code = 0);
      check "responses output" (contains out "ember 42");
      let log = read_file capture_path in
      let segment =
        request_segment log "POST /inference/openai/v1/responses"
      in
      check "responses path captured" (segment <> "");
      check "responses bearer public"
        (contains segment "authorization: bearer public");
      check "responses user agent"
        (contains segment "user-agent: opencode/latest/2.5.1/cli");
      List.iter
        (fun header ->
          check ("responses header " ^ header) (contains segment header))
        [
          "x-opencode-session-id: ses_";
          "x-session-affinity: ses_";
          "x-session-id: ses_";
          "x-opencode-project:";
          "x-opencode-session: ses_";
          "x-opencode-client: cli";
        ];
      check "responses wire model"
        (contains segment "\"model\":\"muse-ember-1.1-free\"");
      check "responses input shape" (contains segment "\"input\":");
      check "catalog still fetched once after responses"
        (count_occurrences log "GET /experimental/v2.0/api.json" = 1);
      (* Free-usage refusal maps to the original wording. *)
      let code, out, err =
        capture
          [|
            "opencode"; "run"; "-m"; "opencode/big-pickle"; "limit please";
          |]
      in
      check "limit exit 1" (code = 1);
      check "limit wording"
        (contains (out ^ err)
           "Free usage limit reached. Connect a provider or subscribe \
            to OpenCode Go to keep going, or switch models.");
      (* Offline: fetch disabled, KV cache still serves free models. *)
      Unix.putenv "OPENCODE_DISABLE_MODELS_FETCH" "1";
      let code, out, _ = capture [| "opencode"; "models" |] in
      check "offline models exit 0" (code = 0);
      check "offline models from cache"
        (contains out "opencode/big-pickle");
      let log = read_file capture_path in
      check "offline no catalog fetch"
        (count_occurrences log "GET /experimental/v2.0/api.json" = 1));
  print_endline "test_free_live ok"
