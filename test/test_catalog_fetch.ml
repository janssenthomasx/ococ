open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let catalog_json provider model =
  Printf.sprintf
    {|{"%s":{"id":"%s","name":"%s","env":["%s_API_KEY"],"models":{"%s":{"id":"%s","type":"chat","name":"%s","release_date":"2026-01-01","modalities":{"input":["text"],"output":["text"]},"capabilities":{"tools":{"supported":true},"reasoning":{"supported":false}},"limit":{"context":1000,"output":100},"api":{"chat":{"base_url":"https://example.invalid/v1","sdk":{"opencodeai":"@opencode/ai/providers/openai/chat"}}}}}}}|}
    provider provider provider
    (String.uppercase_ascii provider)
    model model model

(* Mock HTTP server: forked child answers scripted responses in
   order and appends each request head to a log file. *)
let start_server responses =
  let log_path = Filename.temp_file "catalog-fetch-requests" ".log" in
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 8;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> failwith "sockname"
  in
  match Unix.fork () with
  | 0 ->
      (try
         List.iter
           (fun (status, headers, body) ->
             let client, _ = Unix.accept sock in
             let buf = Bytes.create 8192 in
             let rec read_head acc =
               let n = Unix.read client buf 0 (Bytes.length buf) in
               let acc = acc ^ Bytes.sub_string buf 0 n in
               if
                 n = 0
                 || (String.length acc >= 4
                    && String.sub acc (String.length acc - 4) 4 = "\r\n\r\n")
               then acc
               else read_head acc
             in
             let head = read_head "" in
             let channel =
               open_out_gen [ Open_append; Open_creat ] 0o600 log_path
             in
             output_string channel head;
             output_string channel "\n--request--\n";
             close_out channel;
             let reason =
               match status with
               | 200 -> "OK"
               | 304 -> "Not Modified"
               | 404 -> "Not Found"
               | 500 -> "Internal Server Error"
               | _ -> "Status"
             in
             let response =
               Printf.sprintf "HTTP/1.1 %d %s\r\nContent-Length: %d\r\n%s\r\n%s"
                 status reason (String.length body)
                 (String.concat ""
                    (List.map
                       (fun (k, v) -> Printf.sprintf "%s: %s\r\n" k v)
                       headers))
                 body
             in
             let bytes = Bytes.of_string response in
             let rec write offset =
               if offset < Bytes.length bytes then
                 write
                   (offset
                   + Unix.write client bytes offset
                       (Bytes.length bytes - offset))
             in
             write 0;
             Unix.close client)
           responses
       with _ -> ());
      exit 0
  | pid ->
      Unix.close sock;
      (port, pid, log_path)

let read_log path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  with Sys_error _ -> ""

let request_count path =
  let log = read_log path in
  let marker = "--request--" in
  let rec count from acc =
    if from + String.length marker > String.length log then acc
    else if String.sub log from (String.length marker) = marker then
      count (from + String.length marker) (acc + 1)
    else count (from + 1) acc
  in
  count 0 0

let temp_dir () =
  let path = Filename.temp_file "catalog-fetch-cache" "" in
  Sys.remove path;
  Unix.mkdir path 0o700;
  path

let options ~port ~cache_dir =
  {
    (Catalog_fetch.default_options ~app_version:"2.5.1"
       ~user_agent:"opencode/2.5.1" ~cache_dir) with
    Catalog_fetch.source = Printf.sprintf "http://127.0.0.1:%d" port;
    retry_base_ms = 1;
    snapshot_enabled = false;
  }

let provider_ids catalog =
  List.map
    (fun (s : Models_catalog.snapshot) -> s.provider.id)
    catalog

let () =
  let body1 = catalog_json "anthropic" "claude-x" in
  let body2 = catalog_json "openai" "gpt-x" in
  (* populate fetches, writes KV entry+meta with gzipped base *)
  let port, pid, log =
    start_server
      [
        (200, [ ("ETag", "\"v1\"") ], body1);
        (304, [], "");
        (200, [ ("ETag", "\"v2\"") ], body2);
        (200, [], "{}");
      ]
  in
  let cache_dir = temp_dir () in
  let opts = options ~port ~cache_dir in
  let t = Catalog_fetch.create opts in
  let t0 = 1_000_000_000_000. in
  (match Catalog_fetch.get ~now_ms:t0 t with
   | Ok catalog -> check ("populate provider: " ^ String.concat "," (provider_ids catalog)) (provider_ids catalog = [ "anthropic" ])
   | Error e -> failwith ("populate: " ^ e.Catalog_fetch.message));
  check "one request" (request_count log = 1);
  check "accept sent"
    (let log = read_log log in
     let needle = "Accept: */*" in
     let rec find i =
       i + String.length needle <= String.length log
       && (String.sub log i (String.length needle) = needle || find (i + 1))
     in
     find 0);
  check "user agent sent"
    (let log = read_log log in
     let rec find i =
       i + 10 <= String.length log
       && (String.sub log i 10 = "User-Agent" || find (i + 1))
     in
     find 0);
  let entry_path =
    Catalog_fetch.kv_path opts (Models_catalog.cache_key opts.source)
  in
  check "kv entry exists" (Sys.file_exists entry_path);
  (match Catalog_fetch.read_entry t with
   | Some entry ->
       check "etag stored" (entry.meta.etag = Some "\"v1\"");
       check "digest stored"
         (entry.meta.digest = Some (Free_models.body_digest body1));
       check "base is base64 gzip, decodes"
         (match Catalog_fetch.decode_base entry.base with
          | Some catalog -> provider_ids catalog = [ "anthropic" ]
          | None -> false);
       check "base not plain json"
         (String.length entry.base > 0 && entry.base.[0] <> '[')
   | None -> failwith "entry missing");
  (* second get served from memory, no fetch *)
  ignore (Catalog_fetch.get ~now_ms:t0 t);
  check "cached get no fetch" (request_count log = 1);
  (* refresh within TTL skipped *)
  let events = ref 0 in
  (match
     Catalog_fetch.refresh ~now_ms:(t0 +. 60_000.)
       ~on_event:(fun Catalog_fetch.Refreshed -> incr events)
       t
   with
   | Catalog_fetch.Skipped_fresh -> ()
   | _ -> failwith "expected Skipped_fresh");
  check "ttl skip no fetch" (request_count log = 1);
  (* refresh after TTL revalidates with ETag, 304 unchanged, no event *)
  (match
     Catalog_fetch.refresh ~now_ms:(t0 +. 400_000.)
       ~on_event:(fun Catalog_fetch.Refreshed -> incr events)
       t
   with
   | Catalog_fetch.Unchanged -> ()
   | _ -> failwith "expected Unchanged on 304");
  check "304 no event" (!events = 0);
  check "if-none-match sent"
    (let log = read_log log in
     let needle = "If-None-Match: \"v1\"" in
     let rec find i =
       i + String.length needle <= String.length log
       && (String.sub log i (String.length needle) = needle || find (i + 1))
     in
     find 0);
  (* changed body refreshes, publishes event, updates cache *)
  (match
     Catalog_fetch.refresh ~now_ms:(t0 +. 900_000.)
       ~on_event:(fun Catalog_fetch.Refreshed -> incr events)
       t
   with
   | Catalog_fetch.Refreshed_catalog catalog ->
       check "refreshed provider" (provider_ids catalog = [ "openai" ])
   | _ -> failwith "expected Refreshed_catalog");
  check "event published" (!events = 1);
  check "event type" (Catalog_fetch.event_type = "models-dev.refreshed");
  (* pending catalog served by next get without fetch *)
  let before = request_count log in
  (match Catalog_fetch.get ~now_ms:(t0 +. 900_000.) t with
   | Ok catalog -> check "pending provider" (provider_ids catalog = [ "openai" ])
   | Error e -> failwith e.message);
  check "pending no fetch" (request_count log = before);
  (* empty catalog ignored *)
  (match Catalog_fetch.refresh ~force:true ~now_ms:(t0 +. 1_000_000.) t with
   | Catalog_fetch.Ignored_empty -> ()
   | _ -> failwith "expected Ignored_empty");
  Unix.kill pid Sys.sigterm;
  ignore (Unix.waitpid [] pid);

  (* fresh instance populates from KV cache without fetching *)
  let t2 = Catalog_fetch.create opts in
  (match Catalog_fetch.get ~now_ms:(t0 +. 1_100_000.) t2 with
   | Ok catalog -> check "kv cache provider" (provider_ids catalog = [ "openai" ])
   | Error e -> failwith e.message);

  (* version mismatch evicts cache *)
  let opts_v2 = { opts with Catalog_fetch.app_version = "9.9.9" } in
  let t3 = Catalog_fetch.create opts_v2 in
  check "version mismatch load none" (Catalog_fetch.load_from_cache t3 = None);
  check "version mismatch evicted" (not (Sys.file_exists entry_path));

  (* bundled precedence over fetch; cache precedence over bundled *)
  let bundled = Catalog_fetch.Raw_text body1 in
  let cache_dir2 = temp_dir () in
  let opts_b =
    {
      (options ~port:1 ~cache_dir:cache_dir2) with
      Catalog_fetch.bundled = Some bundled;
      snapshot_enabled = true;
    }
  in
  let tb = Catalog_fetch.create opts_b in
  (match Catalog_fetch.get ~now_ms:t0 tb with
   | Ok catalog -> check "bundled provider" (provider_ids catalog = [ "anthropic" ])
   | Error e -> failwith e.message);
  (* compiled bundled shape round-trips *)
  let compiled =
    Catalog_fetch.Compiled
      {
        base =
          Catalog_fetch.encode_base
            (Models_catalog.decode_catalog
               (Result.get_ok (Json.parse body2)));
        date_costs = Json.Array [];
      }
  in
  (match Catalog_fetch.decode_bundled compiled with
   | Some catalog -> check "compiled bundled" (provider_ids catalog = [ "openai" ])
   | None -> failwith "compiled bundled decode");
  (match
     Catalog_fetch.bundled_of_json (Catalog_fetch.bundled_to_json compiled)
   with
   | Some (Catalog_fetch.Compiled _) -> ()
   | _ -> failwith "bundled json shape");
  (* snapshot disabled skips bundled, fetch disabled gives empty *)
  let opts_off =
    {
      opts_b with
      Catalog_fetch.snapshot_enabled = false;
      fetch_enabled = false;
    }
  in
  (match Catalog_fetch.get ~now_ms:t0 (Catalog_fetch.create opts_off) with
   | Ok [] -> ()
   | _ -> failwith "expected empty when snapshot+fetch disabled");

  (* 404 from custom source falls back to /api.json; 500 retried *)
  let port2, pid2, log2 =
    start_server
      [
        (500, [], "boom");
        (404, [], "nope");
        (200, [ ("ETag", "\"v3\"") ], body1);
      ]
  in
  let opts_f = options ~port:port2 ~cache_dir:(temp_dir ()) in
  (match Catalog_fetch.get ~now_ms:t0 (Catalog_fetch.create opts_f) with
   | Ok catalog -> check "fallback provider" (provider_ids catalog = [ "anthropic" ])
   | Error e -> failwith ("fallback: " ^ e.message));
  check "retry+fallback requests" (request_count log2 = 3);
  check "fallback path requested"
    (let log = read_log log2 in
     let needle = "GET /api.json" in
     let rec find i =
       i + String.length needle <= String.length log
       && (String.sub log i (String.length needle) = needle || find (i + 1))
     in
     find 0);
  Unix.kill pid2 Sys.sigterm;
  ignore (Unix.waitpid [] pid2);

  (* old-version keys evicted on create *)
  let cache_dir3 = temp_dir () in
  let opts_old = options ~port:1 ~cache_dir:cache_dir3 in
  let old_key =
    let key = Models_catalog.cache_key opts_old.source in
    "models-dev:v7:"
    ^ String.sub key
        (String.length "models-dev:v8:")
        (String.length key - String.length "models-dev:v8:")
  in
  ignore (Catalog_fetch.kv_set opts_old old_key "{}");
  ignore (Catalog_fetch.kv_set opts_old (old_key ^ ":meta") "{}");
  ignore (Catalog_fetch.create opts_old);
  check "old key evicted"
    (Catalog_fetch.kv_get opts_old old_key = None
    && Catalog_fetch.kv_get opts_old (old_key ^ ":meta") = None);

  (* base64 round-trip *)
  check "base64 round-trip"
    (Catalog_fetch.base64_decode (Catalog_fetch.base64_encode "hello?")
     = Some "hello?");
  print_endline "test_catalog_fetch ok"
