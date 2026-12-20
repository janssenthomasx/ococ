(* Differential oracle for sla/crates/catalog_fetch: drives the
   real lib/catalog_fetch.ml. Unported dependencies are stubbed
   with verbatim closure extractions / host injection mirrored
   by the SLA CfHost:
   - Models_catalog: models_catalog_stub.ml (free_models closure
     + catalog_of_json_text verbatim)
   - Service.sha1_hex: service_stub.ml; Free_models/Json/
     Variant/Provider_packages/Aisdk_native/Provider_env/
     Model_ref/Which_util: real modules
   - Http_engine: http_engine_stub.ml scripted queue/log
   - Global_paths: global_paths_stub.ml (bin via CF_BIN)
   - Catalog_snapshot: catalog_snapshot_stub.ml (small snapshot)
   The file-backed KV / decoded cache run against a real temp
   tree (cfwork/, relative paths identical to the SLA virtual
   FS); gzip is a fake script implementing the "GZ1:" transform
   the SLA host models. Clock: dated cases agree for any today
   in 2020..2998; decoded-cache digests are normalized in FS
   listings (MD5 diffed separately on known inputs). *)

module CF = Catalog_fetch
module MC = Models_catalog

let cat1 = "{\"p1\":{\"id\":\"p1\",\"name\":\"P1\",\"env\":[],\"models\":{\"m1\":{\"id\":\"m1\",\"type\":\"chat\",\"name\":\"m1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":2},\"output\":{\"price\":4}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":\"2999-01-01\"}},\"factor\":0.5}]}}}},\"p2\":{\"id\":\"p2\",\"name\":\"P2\",\"env\":[\"P2_KEY\"],\"models\":{\"m2\":{\"id\":\"m2\",\"type\":\"chat\",\"name\":\"m2\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}}}}}"
let cat2 = "{\"p1\":{\"id\":\"p1\",\"name\":\"P1\",\"env\":[],\"models\":{\"m1\":{\"id\":\"m1\",\"type\":\"chat\",\"name\":\"m1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":3},\"output\":{\"price\":6}}}}}},\"p3\":{\"id\":\"p3\",\"name\":\"P3\",\"env\":[],\"models\":{\"m3\":{\"id\":\"m3\",\"type\":\"chat\",\"name\":\"m3\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":1},\"output\":{\"price\":1}}}}}}}"
let cat1_b64gz = "R1oxOnsicDEiOnsiaWQiOiJwMSIsIm5hbWUiOiJQMSIsImVudiI6W10sIm1vZGVscyI6eyJtMSI6eyJpZCI6Im0xIiwidHlwZSI6ImNoYXQiLCJuYW1lIjoibTEiLCJyZWxlYXNlX2RhdGUiOiIyMDI1LTAxLTAxIiwibW9kYWxpdGllcyI6eyJpbnB1dCI6WyJ0ZXh0Il0sIm91dHB1dCI6WyJ0ZXh0Il19LCJjYXBhYmlsaXRpZXMiOnsidG9vbHMiOnsic3VwcG9ydGVkIjp0cnVlfSwicmVhc29uaW5nIjp7InN1cHBvcnRlZCI6ZmFsc2V9fSwiYXBpIjp7ImNoYXQtY29tcGxldGlvbnMiOnsic2RrIjp7Im9wZW5jb2RlYWkiOiJAb3BlbmNvZGUvYWkvcHJvdmlkZXJzL29wZW5haS1jb21wYXRpYmxlIn19fSwiY29zdCI6eyJ0ZXh0Ijp7ImlucHV0Ijp7InByaWNlIjoyfSwib3V0cHV0Ijp7InByaWNlIjo0fX0sIm11bHRpcGxpZXJzIjpbeyJ3aGVuIjp7ImRhdGUiOnsibHQiOiIyOTk5LTAxLTAxIn19LCJmYWN0b3IiOjAuNX1dfX19fSwicDIiOnsiaWQiOiJwMiIsIm5hbWUiOiJQMiIsImVudiI6WyJQMl9LRVkiXSwibW9kZWxzIjp7Im0yIjp7ImlkIjoibTIiLCJ0eXBlIjoiY2hhdCIsIm5hbWUiOiJtMiIsInJlbGVhc2VfZGF0ZSI6IjIwMjUtMDEtMDEiLCJtb2RhbGl0aWVzIjp7ImlucHV0IjpbInRleHQiXSwib3V0cHV0IjpbInRleHQiXX0sImNhcGFiaWxpdGllcyI6eyJ0b29scyI6eyJzdXBwb3J0ZWQiOnRydWV9LCJyZWFzb25pbmciOnsic3VwcG9ydGVkIjpmYWxzZX19LCJhcGkiOnsiY2hhdC1jb21wbGV0aW9ucyI6eyJzZGsiOnsib3BlbmNvZGVhaSI6IkBvcGVuY29kZS9haS9wcm92aWRlcnMvb3BlbmFpLWNvbXBhdGlibGUifX19LCJjb3N0Ijp7InRleHQiOnsiaW5wdXQiOnsicHJpY2UiOjB9LCJvdXRwdXQiOnsicHJpY2UiOjB9fX19fX19"

let esc s = Printf.sprintf "%S" s
let b01 b = if b then "1" else "0"
let opt_s = function Some s -> s | None -> "-"
let opt_i = function Some i -> string_of_int i | None -> "-"

let catalog_ids catalog =
  String.concat ","
    (List.concat_map
       (fun (s : MC.snapshot) ->
         List.map (fun (m : MC.model_info) -> s.provider.id ^ "/" ^ m.id) s.models)
       catalog)

let print_catalog label catalog =
  Printf.printf "CAT %s %d %s %s\n" label (List.length catalog)
    (catalog_ids catalog)
    (Json.to_string (MC.catalog_to_json catalog))

let print_opt_catalog label = function
  | Some catalog -> print_catalog label catalog
  | None -> Printf.printf "CAT %s none\n" label

let mkdir_p dir =
  let rec go path =
    if path <> "" && path <> "." && not (Sys.file_exists path) then begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error _ -> ()
    end
  in
  go dir

let write_file path content =
  mkdir_p (Filename.dirname path);
  let ch = open_out_bin path in
  output_string ch content;
  close_out ch

let read_file path =
  let ch = open_in_bin path in
  let text = really_input_string ch (in_channel_length ch) in
  close_in ch;
  text

let normalize_name name =
  let prefix = "catalog-decoded-" in
  if
    String.length name = String.length prefix + 32 + 8
    && String.sub name 0 (String.length prefix) = prefix
    && Filename.check_suffix name ".marshal"
  then prefix ^ "<digest>.marshal"
  else name

let rec walk dir acc =
  if Sys.file_exists dir then
    Array.fold_left
      (fun acc name ->
        let path = Filename.concat dir name in
        if Sys.is_directory path then walk path (("DIR " ^ path) :: acc)
        else
          let content = read_file path in
          let shown =
            if Filename.check_suffix name ".marshal" then
              match String.index_opt content '\n' with
              | Some at -> String.sub content 0 at ^ "<marshal>"
              | None -> "<marshal-no-magic>"
            else content
          in
          ("FS " ^ Filename.concat dir (normalize_name name) ^ " " ^ esc shown)
          :: acc)
      acc (Sys.readdir dir)
  else acc

let print_fs dir =
  List.iter print_endline (List.sort String.compare (walk dir []))

let print_http_log () =
  List.iter
    (fun (e : Http_engine.log_entry) ->
      Printf.printf "HTTP %s %s %s headers=%s body=%s redirects=%d argv=%s deadline_ms=%d\n"
        e.curl_path e.method_ e.url
        (String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) e.headers))
        (b01 e.has_body) e.redirects (String.concat " " e.argv)
        (((e.deadline_delta_ms + 500) / 1000) * 1000))
    !Http_engine.log;
  Http_engine.log := []

let print_gzip_log () =
  let path = "cfwork/gzip.log" in
  let lines =
    if Sys.file_exists path then
      String.split_on_char '\n' (read_file path)
      |> List.filter (fun s -> s <> "")
    else []
  in
  Printf.printf "GZIPLOG %d %s\n" (List.length lines)
    (String.concat ";" lines);
  write_file path ""

let set_gzip_present present =
  Unix.putenv "PATH"
    (if present then "cfwork/fakebin:/usr/bin:/bin" else "cfwork/emptybin")

let set_gzip_mode mode =
  Unix.putenv "CF_GZIP_MODE" (string_of_int mode)

let fresh_case name =
  Http_engine.reset ();
  set_gzip_present true;
  set_gzip_mode 0;
  mkdir_p ("cfwork/" ^ name);
  write_file "cfwork/gzip.log" "";
  "cfwork/" ^ name ^ "/cache"

let base_options cache_dir =
  {
    CF.source = MC.default_source;
    file = None;
    fetch_enabled = true;
    snapshot_enabled = true;
    app_version = "1.0";
    user_agent = "ua-test";
    cache_dir;
    bundled = None;
    curl_path = "curl";
    timeout_seconds = 10;
    retries = 2;
    retry_base_ms = 1;
  }

let raw_response status headers body =
  let head =
    Printf.sprintf "HTTP/1.1 %d X\r\n" status
    ^ String.concat ""
        (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers)
    ^ "\r\n"
  in
  head ^ body

let push_http status headers body =
  Http_engine.push_ok ~raw:(raw_response status headers body) ~stderr:""
    ~status:(Unix.WEXITED 0)

let print_fetch_error label (e : CF.fetch_error) =
  Printf.printf "FERR %s %s %s\n" label (esc e.message) (opt_i e.status)

let print_populate label result =
  match result with
  | Ok catalog -> print_catalog label catalog
  | Error e -> print_fetch_error label e

let print_refresh label = function
  | CF.Skipped_fresh -> Printf.printf "REFRESH %s skipped\n" label
  | CF.Unchanged -> Printf.printf "REFRESH %s unchanged\n" label
  | CF.Refreshed_catalog catalog ->
      Printf.printf "REFRESH %s refreshed\n" label;
      print_catalog (label ^ "-cat") catalog
  | CF.Ignored_empty -> Printf.printf "REFRESH %s ignored\n" label
  | CF.Failed e ->
      Printf.printf "REFRESH %s failed\n" label;
      print_fetch_error label e

let setup () =
  mkdir_p "cfwork/fakebin";
  mkdir_p "cfwork/bin";
  mkdir_p "cfwork/emptybin";
  Unix.putenv "CF_BIN" "cfwork/bin";
  write_file "cfwork/fakebin/gzip"
    "#!/usr/bin/python3\nimport os,sys\nopen('cfwork/gzip.log','a').write(' '.join(sys.argv[1:])+'\\n')\ndata=sys.stdin.buffer.read()\nif os.environ.get('CF_GZIP_MODE')=='1':\n    sys.stderr.write('gzip boom\\n'); sys.exit(3)\nif sys.argv[1:]==['-cn']:\n    sys.stdout.buffer.write(b'GZ1:'+data)\nelif sys.argv[1:]==['-dc']:\n    if data.startswith(b'GZ1:'):\n        sys.stdout.buffer.write(data[4:])\n    else:\n        sys.stderr.write('not gz\\n'); sys.exit(1)\nelse:\n    sys.stderr.write('bad args\\n'); sys.exit(2)\n";
  Unix.chmod "cfwork/fakebin/gzip" 0o755;
  write_file "cfwork/prog_echo.sh" "#!/bin/sh\n/bin/cat\n";
  Unix.chmod "cfwork/prog_echo.sh" 0o755;
  write_file "cfwork/prog_exit.sh"
    "#!/bin/sh\nprintf 'out-text'\nprintf 'err-text' >&2\nexit 3\n";
  Unix.chmod "cfwork/prog_exit.sh" 0o755;
  write_file "cfwork/prog_signal.sh" "#!/bin/sh\nkill -TERM $$\n";
  Unix.chmod "cfwork/prog_signal.sh" 0o755;
  write_file "cfwork/gzip.log" ""

let () =
  setup ();
  (* ---- constants / event / default options / bundled json ---- *)
  Printf.printf "EVENT %s %s\n" CF.event_type
    (Json.to_string (CF.event_to_json CF.Refreshed));
  let cache_dir = fresh_case "c01" in
  let defaults =
    CF.default_options ~app_version:"2.5.1" ~user_agent:"ua-def"
      ~cache_dir
  in
  Printf.printf
    "DEFAULTS %s file=%s fetch=%s snap=%s ver=%s ua=%s cache=%s curl=%s timeout=%d retries=%d base_ms=%d bundled=%s\n"
    defaults.source (opt_s defaults.file) (b01 defaults.fetch_enabled)
    (b01 defaults.snapshot_enabled) defaults.app_version defaults.user_agent
    defaults.cache_dir defaults.curl_path defaults.timeout_seconds
    defaults.retries defaults.retry_base_ms
    (match defaults.bundled with
     | Some (CF.Raw_gzip_base64 s) -> "rawgz:" ^ string_of_int (String.length s)
     | Some (CF.Raw_text _) -> "raw"
     | Some (CF.Compiled _) -> "compiled"
     | None -> "none");
  let bundled_cases =
    [
      CF.Raw_text "hello";
      CF.Raw_gzip_base64 "QUJD";
      CF.Compiled { base = "BASE"; date_costs = Json.Array [] };
    ]
  in
  List.iter
    (fun b ->
      Printf.printf "BUNDLED_JSON %s\n" (Json.to_string (CF.bundled_to_json b)))
    bundled_cases;
  let bundled_of_cases =
    [
      {|{"base":"B","dateCosts":[]}|};
      {|{"base":"B"}|};
      {|{"dateCosts":[]}|};
      {|{"base":5,"dateCosts":[]}|};
      {|{"raw":"x"}|};
      {|[]|};
      {|"x"|};
    ]
  in
  List.iter
    (fun text ->
      match Json.parse text with
      | Ok value ->
          Printf.printf "BUNDLED_OF %s %s\n" text
            (match CF.bundled_of_json value with
             | Some b -> Json.to_string (CF.bundled_to_json b)
             | None -> "none")
      | Error _ -> Printf.printf "BUNDLED_OF %s parse-error\n" text)
    bundled_of_cases;
  (* ---- base64 ---- *)
  let b64_inputs =
    [ ""; "f"; "fo"; "foo"; "foob"; "fooba"; "foobar"; "\x00\xff\xfe\x01";
      String.make 100 'a'; "hello world" ]
  in
  List.iter
    (fun s ->
      Printf.printf "B64ENC %s %s\n" (esc s) (CF.base64_encode s);
      Printf.printf "B64RT %s\n"
        (match CF.base64_decode (CF.base64_encode s) with
         | Some back -> esc back
         | None -> "none"))
    b64_inputs;
  let b64_decode_cases =
    [ ""; "Zg=="; "Zm8="; "Zm9v"; "Zm9vYg=="; "Zg"; "Zg="; "Z==="; "====";
      "A==="; "AB=C"; "AB==CD=="; "Zm9v!A=="; " Zm9v "; "Zm9v\nZm9v";
      "  Zm9v  \n  Zm9v  "; "Zm 9v"; "Zm\t9v"; "Zm\r9v"; "Zm\0129v";
      "\n\nZm9v\n"; "Zm9v\n\n"; "####"; "Zm9"; "Zm9vYg"; "Zm9vYg==\n" ]
  in
  List.iter
    (fun s ->
      Printf.printf "B64DEC %s %s\n" (esc s)
        (match CF.base64_decode s with
         | Some back -> esc back
         | None -> "none"))
    b64_decode_cases;
  (* ---- MD5 / kv filename / keys / decoded path ---- *)
  List.iter
    (fun s ->
      Printf.printf "MD5 %s %s\n" (esc s)
        (Digest.to_hex (Digest.string s)))
    [ ""; "a"; "abc"; "message digest";
      "abcdefghijklmnopqrstuvwxyz";
      "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789";
      String.make 1000 'x' ];
  List.iter
    (fun key -> Printf.printf "KVFN %s %s\n" (esc key) (CF.kv_filename key))
    [ "models-dev:v8:catalog"; "a/b c:d"; ""; "..."; "a_b-c.d"; "caf\xc3\xa9" ];
  let opts1 = base_options cache_dir in
  Printf.printf "KEYS %s %s %s\n" (CF.cache_key opts1) (CF.meta_key opts1)
    (CF.kv_path opts1 (CF.cache_key opts1));
  let opts_custom =
    { opts1 with source = "https://mirror.example.com" }
  in
  Printf.printf "KEYS_CUSTOM %s %s\n" (CF.cache_key opts_custom)
    (CF.meta_key opts_custom);
  Printf.printf "DECODED_SCHEMA %s\n" CF.decoded_cache_schema;
  Printf.printf "DECODED_PATH %s\n"
    (normalize_name (Filename.basename (CF.decoded_cache_path opts1 "payload")));
  (* ---- ensure_dir ---- *)
  let cache_dir = fresh_case "c02" in
  CF.ensure_dir (cache_dir ^ "/a/b/c");
  CF.ensure_dir "";
  CF.ensure_dir ".";
  write_file "cfwork/c02/blocker" "x";
  CF.ensure_dir "cfwork/c02/blocker/sub";
  print_fs "cfwork/c02";
  (* ---- run_capture ---- *)
  let _ = fresh_case "c03" in
  let run label prog args input =
    match CF.run_capture prog args input with
    | code, out, err ->
        Printf.printf "RUN %s %d %s %s\n" label code (esc out) (esc err)
    | exception Failure msg ->
        Printf.printf "RUN %s failure %s\n" label (esc msg)
  in
  run "echo" "cfwork/prog_echo.sh" [ "a"; "b" ] (Some "hello-input");
  run "echo-none" "cfwork/prog_echo.sh" [] None;
  run "exit" "cfwork/prog_exit.sh" [] None;
  run "signal" "cfwork/prog_signal.sh" [] None;
  run "missing" "cfwork/no-such-prog" [] None;
  run "gzip-cn" "cfwork/fakebin/gzip" [ "-cn" ] (Some "abc");
  run "gzip-dc-bad" "cfwork/fakebin/gzip" [ "-dc" ] (Some "xyz");
  run "gzip-badargs" "cfwork/fakebin/gzip" [ "-zz" ] (Some "xyz");
  print_gzip_log ();
  (* ---- gzip / encode_base / decode_base ---- *)
  let cache_dir = fresh_case "c04" in
  let opts = base_options cache_dir in
  Printf.printf "GZIP_PROG %s\n" (opt_s (CF.gzip_program ()));
  Printf.printf "GZIP_TEXT %s\n" (esc (opt_s (CF.gzip_text "abc")));
  Printf.printf "GUNZIP_TEXT %s\n" (esc (opt_s (CF.gunzip_text "GZ1:abc")));
  Printf.printf "GUNZIP_BAD %s\n" (opt_s (CF.gunzip_text "xyz"));
  set_gzip_mode 1;
  let gzip_fail = CF.gzip_text "abc" in
  let gunzip_fail = CF.gunzip_text "GZ1:abc" in
  Printf.printf "GZIP_FAIL %s %s\n" (opt_s gzip_fail) (opt_s gunzip_fail);
  set_gzip_mode 0;
  set_gzip_present false;
  let gzip_prog_none = CF.gzip_program () in
  let gzip_text_none = CF.gzip_text "abc" in
  let gunzip_text_none = CF.gunzip_text "GZ1:abc" in
  Printf.printf "GZIP_PROG_NONE %s %s %s\n" (opt_s gzip_prog_none)
    (opt_s gzip_text_none) (opt_s gunzip_text_none);
  set_gzip_present true;
  (* catalog from cat1 via decode_bundled raw *)
  let catalog1 =
    match CF.decode_bundled (CF.Raw_text cat1) with
    | Some c -> c
    | None -> failwith "cat1 decode"
  in
  print_catalog "cat1-raw" catalog1;
  let base_gz = CF.encode_base catalog1 in
  Printf.printf "ENCODE_BASE_GZ %s\n" base_gz;
  print_opt_catalog "decode-base-gz" (CF.decode_base base_gz);
  set_gzip_present false;
  let base_plain = CF.encode_base catalog1 in
  Printf.printf "ENCODE_BASE_PLAIN %s\n" base_plain;
  print_opt_catalog "decode-base-plain" (CF.decode_base base_plain);
  set_gzip_present true;
  print_opt_catalog "decode-base-plain-gz-present" (CF.decode_base base_plain);
  List.iter
    (fun (label, base) -> print_opt_catalog label (CF.decode_base base))
    [
      ("db-empty", "");
      ("db-empty-arr", "[]");
      ("db-garbage", "not json");
      ("db-obj", "{}");
      ("db-arr-num", "[1]");
      ("db-arr-noid", {|[{"info":{},"models":[]}]|});
      ("db-arr-nomodels", {|[{"info":{"id":"p"}}]|});
      ("db-arr-models-obj", {|[{"info":{"id":"p"},"models":{}}]|});
      ("db-arr-min", {|[{"info":{"id":"p"},"models":[]}]|});
      ("db-arr-trailing", {|[{"info":{"id":"p"},"models":[]},]|});
      ("db-arr-comment", "[/*c*/{\"info\":{\"id\":\"p\"},\"models\":[]}]");
      ("db-b64-nogz", CF.base64_encode "hello");
      ("db-b64-gz-badjson", CF.base64_encode "GZ1:not json");
      ("db-b64-gz-arr", CF.base64_encode "GZ1:[]");
    ];
  print_gzip_log ();
  ignore opts;
  (* ---- kv get/set/remove ---- *)
  let cache_dir = fresh_case "c05" in
  let opts = base_options cache_dir in
  Printf.printf "KV_GET_MISSING %s\n" (opt_s (CF.kv_get opts "k1"));
  Printf.printf "KV_SET %s\n" (b01 (CF.kv_set opts "k1" "value-1"));
  Printf.printf "KV_GET %s\n" (opt_s (CF.kv_get opts "k1"));
  let kv_set2 = CF.kv_set opts "k1" "value-2" in
  Printf.printf "KV_SET2 %s %s\n" (b01 kv_set2)
    (opt_s (CF.kv_get opts "k1"));
  CF.kv_remove opts "k1";
  Printf.printf "KV_GET_REMOVED %s\n" (opt_s (CF.kv_get opts "k1"));
  CF.kv_remove opts "k1";
  let opts_blocked = { opts with cache_dir = "cfwork/c05/blocker/cache" } in
  write_file "cfwork/c05/blocker" "x";
  let kv_blocked = CF.kv_set opts_blocked "k" "v" in
  Printf.printf "KV_SET_BLOCKED %s %s\n" (b01 kv_blocked)
    (opt_s (CF.kv_get opts_blocked "k"));
  print_fs "cfwork/c05";
  (* ---- evict_old_keys / create / evict_cache ---- *)
  let cache_dir = fresh_case "c06" in
  let opts = base_options cache_dir in
  let seed_old opts =
    List.iter
      (fun version ->
        let old = "models-dev:" ^ version ^ "catalog" in
        ignore (CF.kv_set opts old "old");
        ignore (CF.kv_set opts (old ^ ":meta") "oldmeta"))
      [ ""; "v2:"; "v3:"; "v4:"; "v5:"; "v6:"; "v7:"; "v8:"; "v9:" ];
    ignore (CF.kv_set opts (CF.cache_key opts) "current");
    ignore (CF.kv_set opts (CF.meta_key opts) "currentmeta")
  in
  seed_old opts;
  let t = CF.create opts in
  print_fs "cfwork/c06";
  CF.evict_cache t;
  print_fs "cfwork/c06";
  let cache_dir = fresh_case "c06b" in
  let opts_custom =
    { (base_options cache_dir) with source = "https://mirror.example.com" }
  in
  let suffix =
    String.sub (CF.cache_key opts_custom)
      (String.length "models-dev:v8:")
      (String.length (CF.cache_key opts_custom)
       - String.length "models-dev:v8:")
  in
  List.iter
    (fun version ->
      ignore
        (CF.kv_set opts_custom ("models-dev:" ^ version ^ suffix) "old"))
    [ ""; "v7:"; "v8:" ];
  let _t = CF.create opts_custom in
  print_fs "cfwork/c06b";
  (* ---- write_cache / read_meta / read_entry / load_from_cache ---- *)
  let cache_dir = fresh_case "c07" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  let date_costs =
    match
      MC.date_costs_of_json
        (match
           Json.parse
             {|[{"providerID":"p1","modelID":"m1","cases":[{"date":{"lt":"2999-01-01"},"cost":[{"input":9,"output":9}]}]}]|}
         with
        | Ok v -> v
        | Error _ -> Json.Array [])
    with
    | Some dcs -> dcs
    | None -> []
  in
  Printf.printf "WRITE_CACHE %s\n"
    (b01
       (CF.write_cache ~date_costs t ~now_ms:1000000. catalog1
          ~etag:(Some "etag-1") ~digest:"digest-1"));
  print_fs "cfwork/c07";
  Printf.printf "READ_META %s\n"
    (match CF.read_meta t with
     | Some m ->
         Json.to_string (MC.cache_meta_to_json m)
     | None -> "none");
  Printf.printf "READ_ENTRY %s\n"
    (match CF.read_entry t with
     | Some e -> Json.to_string (MC.cache_entry_to_json e)
     | None -> "none");
  print_opt_catalog "load-cache" (CF.load_from_cache t);
  print_gzip_log ();
  (* second load: decoded cache hit, no new gzip *)
  print_opt_catalog "load-cache-2" (CF.load_from_cache t);
  print_gzip_log ();
  (* version mismatch evicts *)
  let t_old = CF.create { opts with app_version = "0.9" } in
  print_opt_catalog "load-version-mismatch" (CF.load_from_cache t_old);
  print_fs "cfwork/c07";
  (* corrupt entry evicts *)
  let cache_dir = fresh_case "c08" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  ignore (CF.kv_set opts (CF.cache_key opts) "not json");
  ignore (CF.kv_set opts (CF.meta_key opts) {|{"updatedAt":5}|});
  Printf.printf "READ_META_CORRUPT_ENTRY %s\n"
    (match CF.read_meta t with
     | Some m -> Json.to_string (MC.cache_meta_to_json m)
     | None -> "none");
  print_opt_catalog "load-corrupt" (CF.load_from_cache t);
  print_fs "cfwork/c08";
  (* meta fallback to entry text; entry with bad base evicts *)
  let cache_dir = fresh_case "c09" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  ignore
    (CF.kv_set opts (CF.cache_key opts)
       {|{"updatedAt":42,"version":"1.0","base":"garbage","dateCosts":[],"digest":"d9","etag":"e9"}|});
  Printf.printf "READ_META_FALLBACK %s\n"
    (match CF.read_meta t with
     | Some m -> Json.to_string (MC.cache_meta_to_json m)
     | None -> "none");
  print_opt_catalog "load-bad-base" (CF.load_from_cache t);
  print_fs "cfwork/c09";
  (* load with file option: None, no eviction *)
  let cache_dir = fresh_case "c10" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  ignore
    (CF.write_cache t ~now_ms:1000000. catalog1 ~etag:None ~digest:"d10");
  let t_file = CF.create { opts with file = Some "cfwork/c10/cat.json" } in
  print_opt_catalog "load-with-file" (CF.load_from_cache t_file);
  print_fs "cfwork/c10";
  (* write_cache failure keeps memory_meta; write_meta memory path *)
  let cache_dir = fresh_case "c11" in
  write_file "cfwork/c11/blocker" "x";
  let opts =
    { (base_options cache_dir) with cache_dir = "cfwork/c11/blocker/cache" }
  in
  let t = CF.create opts in
  Printf.printf "WRITE_CACHE_FAIL %s\n"
    (b01
       (CF.write_cache t ~now_ms:2000000. catalog1 ~etag:(Some "e11")
          ~digest:"d11"));
  Printf.printf "MEMORY_META %s\n"
    (match t.memory_meta with
     | Some m -> Json.to_string (MC.cache_meta_to_json m)
     | None -> "none");
  let meta2 : MC.cache_meta =
    { updated_at = 3000000.; digest = Some "d11b"; etag = None;
      version = Some "1.0" }
  in
  let write_meta_memory = CF.write_meta t meta2 in
  Printf.printf "WRITE_META_MEMORY %s %s\n" (b01 write_meta_memory)
    (match t.memory_meta with
     | Some m -> Json.to_string (MC.cache_meta_to_json m)
     | None -> "none");
  (* write_meta kv path *)
  let cache_dir = fresh_case "c12" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  Printf.printf "WRITE_META_KV %s\n" (b01 (CF.write_meta t meta2));
  print_fs "cfwork/c12";
  (* ---- decoded cache corruption / retention ---- *)
  let cache_dir = fresh_case "c13" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  ignore
    (CF.write_cache t ~now_ms:1000000. catalog1 ~etag:None ~digest:"d13");
  let entry =
    match CF.read_entry t with Some e -> e | None -> failwith "entry"
  in
  let decoded_path = CF.decoded_cache_path opts entry.base in
  let corrupt label content =
    write_file decoded_path content;
    print_opt_catalog label (CF.load_from_cache t);
    print_gzip_log ()
  in
  corrupt "decoded-wrong-magic" "wrong\nxyz";
  corrupt "decoded-garbage" (CF.decoded_cache_schema ^ "\nxyz-not-marshal");
  corrupt "decoded-empty"
    (CF.decoded_cache_schema ^ "\n"
     ^ (let path = decoded_path ^ ".tmp" in
        let ch = open_out_bin path in
        Marshal.to_channel ch ([] : MC.catalog) [];
        close_out ch;
        let data = read_file path in
        Sys.remove path;
        data));
  corrupt "decoded-shape"
    (CF.decoded_cache_schema ^ "\n"
     ^ (let path = decoded_path ^ ".tmp" in
        let ch = open_out_bin path in
        Marshal.to_channel ch [ (1, 2, 3) ] [];
        close_out ch;
        let data = read_file path in
        Sys.remove path;
        data));
  (* retention: older decoded files removed on write *)
  write_file
    (Filename.concat cache_dir "catalog-decoded-00000000000000000000000000000000.marshal")
    "old";
  write_file (Filename.concat cache_dir "catalog-decoded-short.marshal") "old";
  write_file (Filename.concat cache_dir "other.marshal") "keep";
  CF.decoded_cache_write opts entry.base catalog1;
  print_fs "cfwork/c13";
  Printf.printf "DECODED_READ %s\n"
    (match CF.decoded_cache_read opts entry.base with
     | Some c -> catalog_ids c
     | None -> "none");
  print_opt_catalog "decode-base-cached"
    (CF.decode_base_cached opts entry.base);
  print_gzip_log ();
  (* ---- parse_http_response ---- *)
  let parse_cases =
    [
      ("simple", "HTTP/1.1 200 OK\r\nETag: \"abc\"\r\nContent-Type: application/json\r\n\r\nBODY");
      ("redirect", "HTTP/1.1 301 Moved\r\nLocation: /x\r\n\r\nHTTP/1.1 200 OK\r\nETag: e2\r\n\r\nB2");
      ("redirect3", "HTTP/1.1 301 A\r\n\r\nHTTP/1.1 302 B\r\n\r\nHTTP/1.1 404 C\r\nX: y\r\n\r\nB3");
      ("no-term", "HTTP/1.1 200 OK\r\nETag: e");
      ("empty", "");
      ("no-newline", "hello");
      ("lf-only", "HTTP/1.1 200 OK\nETag: e\n\nBODY");
      ("bad-status", "GARBAGE\r\nETag: e\r\n\r\nBODY");
      ("status-nocode", "HTTP/1.1\r\n\r\nBODY");
      ("status-alpha", "HTTP/1.1 abc OK\r\n\r\nBODY");
      ("status-neg", "HTTP/1.1 -5 X\r\n\r\nBODY");
      ("status-plus", "HTTP/1.1 +200 X\r\n\r\nBODY");
      ("status-extra", "HTTP/2 200\r\n\r\nBODY");
      ("headers-messy", "HTTP/1.1 200 OK\r\n  X-Custom :  spaced value  \r\nno-colon-line\r\n: empty-name\r\nETAG: upper\r\netag: lower\r\n\r\nB");
      ("body-http", "HTTP/1.1 200 OK\r\n\r\nHTTP/1.1 500 No\r\n\r\ninner");
      ("empty-body", "HTTP/1.1 304 Not Modified\r\nETag: e\r\n\r\n");
      ("crlf-in-body", "HTTP/1.1 200 OK\r\n\r\nline1\r\n\r\nline2");
    ]
  in
  List.iter
    (fun (label, raw) ->
      match CF.parse_http_response raw with
      | Some (status, headers, body) ->
          Printf.printf "PARSE %s %d %s %s\n" label status
            (String.concat ";"
               (List.map (fun (k, v) -> k ^ "=" ^ v) headers))
            (esc body)
      | None -> Printf.printf "PARSE %s none\n" label)
    parse_cases;
  (* ---- curl_once / curl_fetch / fetch_api ---- *)
  let cache_dir = fresh_case "c14" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  let print_curl label result =
    match result with
    | Ok (r : Free_models.fetch_response) ->
        Printf.printf "CURL %s ok %d etag=%s body=%s\n" label r.status
          (opt_s r.etag) (esc r.body)
    | Error e -> print_fetch_error label e
  in
  push_http 200 [ ("ETag", "e14") ] cat1;
  print_curl "once-ok" (CF.curl_once t ~url:"https://x.test/api" ~etag:None);
  print_http_log ();
  push_http 304 [ ("ETag", "e14") ] "";
  print_curl "once-304"
    (CF.curl_once t ~url:"https://x.test/api" ~etag:(Some "e14"));
  print_http_log ();
  Http_engine.push_error "boom-net";
  print_curl "once-error" (CF.curl_once t ~url:"https://x.test/api" ~etag:None);
  Http_engine.push_ok ~raw:"garbage" ~stderr:"  curl: (6) Could not resolve  \n"
    ~status:(Unix.WEXITED 6);
  print_curl "once-parse-stderr"
    (CF.curl_once t ~url:"https://x.test/api" ~etag:None);
  Http_engine.push_ok ~raw:"garbage" ~stderr:"" ~status:(Unix.WEXITED 7);
  print_curl "once-parse-code"
    (CF.curl_once t ~url:"https://x.test/api" ~etag:None);
  Http_engine.push_ok ~raw:"garbage" ~stderr:" " ~status:(Unix.WSIGNALED 9);
  print_curl "once-parse-signal"
    (CF.curl_once t ~url:"https://x.test/api" ~etag:None);
  print_http_log ();
  (* retry: 500 then 200; 429 exhaust; error then ok; retries=0 *)
  push_http 500 [] "err";
  push_http 200 [ ("ETag", "e15") ] cat2;
  print_curl "fetch-retry-500"
    (CF.curl_fetch t ~url:"https://x.test/api" ~etag:None);
  print_http_log ();
  push_http 429 [] "";
  push_http 429 [] "";
  push_http 429 [] "";
  print_curl "fetch-429-exhaust"
    (CF.curl_fetch t ~url:"https://x.test/api" ~etag:None);
  print_http_log ();
  Http_engine.push_error "net-1";
  Http_engine.push_error "net-2";
  push_http 200 [] cat1;
  print_curl "fetch-error-retry"
    (CF.curl_fetch t ~url:"https://x.test/api" ~etag:None);
  print_http_log ();
  let t_noretry = CF.create { opts with retries = 0 } in
  push_http 500 [] "";
  print_curl "fetch-noretry"
    (CF.curl_fetch t_noretry ~url:"https://x.test/api" ~etag:None);
  print_http_log ();
  (* fetch_api matrix *)
  let print_fetch_api label result =
    match result with
    | Ok None -> Printf.printf "FETCHAPI %s none\n" label
    | Ok (Some (r : Free_models.fetch_response)) ->
        Printf.printf "FETCHAPI %s some %d etag=%s bodylen=%d\n" label
          r.status (opt_s r.etag) (String.length r.body)
    | Error e -> print_fetch_error label e
  in
  push_http 200 [ ("ETag", "ea") ] cat1;
  print_fetch_api "api-ok" (CF.fetch_api t ~etag:None);
  push_http 304 [] "";
  print_fetch_api "api-304-etag" (CF.fetch_api t ~etag:(Some "ea"));
  push_http 304 [] "";
  print_fetch_api "api-304-noetag" (CF.fetch_api t ~etag:None);
  push_http 404 [] "";
  print_fetch_api "api-404-default" (CF.fetch_api t ~etag:None);
  push_http 500 [] "";
  push_http 500 [] "";
  push_http 500 [] "";
  print_fetch_api "api-500" (CF.fetch_api t ~etag:None);
  Http_engine.push_error "down";
  Http_engine.push_error "down";
  Http_engine.push_error "down";
  print_fetch_api "api-error" (CF.fetch_api t ~etag:None);
  print_http_log ();
  let t_custom =
    CF.create { opts with source = "https://mirror.example.com" }
  in
  push_http 404 [] "";
  push_http 200 [ ("ETag", "ef") ] cat2;
  print_fetch_api "api-404-fallback-ok" (CF.fetch_api t_custom ~etag:None);
  push_http 404 [] "";
  push_http 304 [] "";
  print_fetch_api "api-404-fallback-304"
    (CF.fetch_api t_custom ~etag:(Some "ef"));
  push_http 404 [] "";
  push_http 403 [] "";
  print_fetch_api "api-404-fallback-403" (CF.fetch_api t_custom ~etag:None);
  push_http 404 [] "";
  Http_engine.push_error "fb-down";
  Http_engine.push_error "fb-down";
  Http_engine.push_error "fb-down";
  print_fetch_api "api-404-fallback-error" (CF.fetch_api t_custom ~etag:None);
  print_http_log ();
  (* ---- decode_bundled / bundled_snapshot ---- *)
  let cache_dir = fresh_case "c15" in
  let opts = base_options cache_dir in
  print_opt_catalog "bundled-raw" (CF.decode_bundled (CF.Raw_text cat1));
  print_opt_catalog "bundled-raw-bad" (CF.decode_bundled (CF.Raw_text "{"));
  print_opt_catalog "bundled-raw-arr" (CF.decode_bundled (CF.Raw_text "[]"));
  print_opt_catalog "bundled-gz" (CF.decode_bundled (CF.Raw_gzip_base64 cat1_b64gz));
  print_opt_catalog "bundled-gz-bad" (CF.decode_bundled (CF.Raw_gzip_base64 "####"));
  print_opt_catalog "bundled-gz-nogz"
    (CF.decode_bundled (CF.Raw_gzip_base64 (CF.base64_encode "hello")));
  let compiled_base = CF.encode_base catalog1 in
  let dc_json =
    match
      Json.parse
        {|[{"providerID":"p1","modelID":"m1","cases":[{"date":{"lt":"2999-01-01"},"cost":[{"input":9,"output":9}]}]}]|}
    with
    | Ok v -> v
    | Error _ -> Json.Array []
  in
  print_opt_catalog "bundled-compiled"
    (CF.decode_bundled
       (CF.Compiled { base = compiled_base; date_costs = dc_json }));
  print_opt_catalog "bundled-compiled-baddc"
    (CF.decode_bundled
       (CF.Compiled { base = compiled_base; date_costs = Json.Object [] }));
  print_opt_catalog "bundled-compiled-badbase"
    (CF.decode_bundled
       (CF.Compiled { base = "garbage"; date_costs = dc_json }));
  print_gzip_log ();
  let t_snap =
    CF.create { opts with bundled = Some (CF.Raw_gzip_base64 cat1_b64gz) }
  in
  print_opt_catalog "snapshot-1" (CF.bundled_snapshot t_snap);
  print_gzip_log ();
  print_opt_catalog "snapshot-2-cached" (CF.bundled_snapshot t_snap);
  print_gzip_log ();
  let t_snap2 =
    CF.create { opts with bundled = Some (CF.Raw_gzip_base64 cat1_b64gz) }
  in
  print_opt_catalog "snapshot-decoded-hit" (CF.bundled_snapshot t_snap2);
  print_gzip_log ();
  print_fs "cfwork/c15";
  let t_snap_off =
    CF.create
      { opts with
        snapshot_enabled = false;
        bundled = Some (CF.Raw_text cat1) }
  in
  print_opt_catalog "snapshot-disabled" (CF.bundled_snapshot t_snap_off);
  let t_snap_none = CF.create opts in
  print_opt_catalog "snapshot-none" (CF.bundled_snapshot t_snap_none);
  let t_snap_bad =
    CF.create { opts with bundled = Some (CF.Raw_text "{") }
  in
  print_opt_catalog "snapshot-bad-1" (CF.bundled_snapshot t_snap_bad);
  print_opt_catalog "snapshot-bad-2" (CF.bundled_snapshot t_snap_bad);
  (* ---- read_file_catalog / consume_pending / compile ---- *)
  let cache_dir = fresh_case "c16" in
  let opts = base_options cache_dir in
  write_file "cfwork/c16/cat.json" cat2;
  write_file "cfwork/c16/bad.json" "{";
  print_opt_catalog "read-file" (CF.read_file_catalog "cfwork/c16/cat.json");
  print_opt_catalog "read-file-bad" (CF.read_file_catalog "cfwork/c16/bad.json");
  print_opt_catalog "read-file-missing"
    (CF.read_file_catalog "cfwork/c16/nope.json");
  let t = CF.create opts in
  t.pending <- Some (catalog1, date_costs);
  print_opt_catalog "consume-pending" (CF.consume_pending t);
  print_opt_catalog "consume-pending-again" (CF.consume_pending t);
  let print_compiled label text =
    match CF.compile_snapshot text with
    | Some (CF.Compiled { base; date_costs }) ->
        Printf.printf "COMPILE %s base=%s dc=%s\n" label base
          (Json.to_string date_costs)
    | Some _ -> Printf.printf "COMPILE %s other\n" label
    | None -> Printf.printf "COMPILE %s none\n" label
  in
  print_compiled "cat1" cat1;
  print_compiled "empty-obj" "{}";
  print_compiled "arr" "[]";
  print_compiled "bad" "{";
  print_gzip_log ();
  let compiled_snapshot : MC.compiled_snapshot =
    { base = compiled_base; date_costs }
  in
  print_opt_catalog "decode-compiled"
    (CF.decode_compiled_snapshot compiled_snapshot);
  print_opt_catalog "decode-compiled-today-past"
    (CF.decode_compiled_snapshot ~today:"2000-01-01" compiled_snapshot);
  print_opt_catalog "decode-compiled-badbase"
    (CF.decode_compiled_snapshot
       { MC.base = "garbage"; date_costs });
  (* ---- populate precedence ---- *)
  let cache_dir = fresh_case "c17" in
  write_file "cfwork/c17/file.json" cat2;
  let opts =
    { (base_options cache_dir) with
      file = Some "cfwork/c17/file.json";
      bundled = Some (CF.Raw_text cat1) }
  in
  let t = CF.create opts in
  t.pending <- Some (catalog1, []);
  print_populate "pop-file" (CF.populate ~now_ms:1000000. t);
  Printf.printf "POP_FILE_PENDING_KEPT %s\n"
    (b01 (t.pending <> None));
  (* file bad: pending skipped, cache skipped, bundled used *)
  let cache_dir = fresh_case "c18" in
  write_file "cfwork/c18/file.json" "{";
  let opts =
    { (base_options cache_dir) with
      file = Some "cfwork/c18/file.json";
      bundled = Some (CF.Raw_text cat1) }
  in
  let t = CF.create opts in
  ignore
    (CF.write_cache t ~now_ms:1000000. catalog1 ~etag:None ~digest:"d18");
  t.pending <- Some (catalog1, date_costs);
  print_populate "pop-file-bad-bundled" (CF.populate ~now_ms:1000000. t);
  (* pending before cache *)
  let cache_dir = fresh_case "c19" in
  let opts =
    { (base_options cache_dir) with bundled = Some (CF.Raw_text cat2) }
  in
  let t = CF.create opts in
  ignore
    (CF.write_cache t ~now_ms:1000000. catalog1 ~etag:None ~digest:"d19");
  t.pending <- Some (catalog1, date_costs);
  print_populate "pop-pending" (CF.populate ~now_ms:1000000. t);
  print_populate "pop-cache" (CF.populate ~now_ms:1000000. t);
  (* bundled before fetch *)
  let cache_dir = fresh_case "c20" in
  let opts =
    { (base_options cache_dir) with bundled = Some (CF.Raw_text cat1) }
  in
  let t = CF.create opts in
  print_populate "pop-bundled" (CF.populate ~now_ms:1000000. t);
  print_http_log ();
  (* fetch disabled *)
  let cache_dir = fresh_case "c21" in
  let opts = { (base_options cache_dir) with fetch_enabled = false } in
  let t = CF.create opts in
  print_populate "pop-fetch-disabled" (CF.populate ~now_ms:1000000. t);
  (* fetch paths *)
  let cache_dir = fresh_case "c22" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  push_http 200 [ ("ETag", "e22") ] cat1;
  print_populate "pop-fetch" (CF.populate ~now_ms:1000000. t);
  print_http_log ();
  print_fs "cfwork/c22";
  print_populate "pop-after-fetch-cache" (CF.populate ~now_ms:1000000. t);
  print_http_log ();
  let cache_dir = fresh_case "c23" in
  let t = CF.create (base_options cache_dir) in
  push_http 304 [] "";
  print_populate "pop-fetch-304" (CF.populate ~now_ms:1000000. t);
  let cache_dir = fresh_case "c24" in
  let t = CF.create (base_options cache_dir) in
  push_http 200 [] "{}";
  print_populate "pop-fetch-empty" (CF.populate ~now_ms:1000000. t);
  let cache_dir = fresh_case "c25" in
  let t = CF.create (base_options cache_dir) in
  push_http 200 [] "{bad";
  print_populate "pop-fetch-badjson" (CF.populate ~now_ms:1000000. t);
  let cache_dir = fresh_case "c26" in
  let t = CF.create (base_options cache_dir) in
  Http_engine.push_error "down";
  Http_engine.push_error "down";
  Http_engine.push_error "down";
  print_populate "pop-fetch-error" (CF.populate ~now_ms:1000000. t);
  print_http_log ();
  (* ---- get / invalidate / release_transient ---- *)
  let cache_dir = fresh_case "c27" in
  let opts =
    { (base_options cache_dir) with
      bundled = Some (CF.Raw_gzip_base64 cat1_b64gz) }
  in
  let t = CF.create opts in
  print_populate "get-1" (CF.get ~now_ms:1000000. t);
  print_gzip_log ();
  print_populate "get-2-cached" (CF.get ~now_ms:1000000. t);
  print_gzip_log ();
  CF.invalidate t;
  print_populate "get-3-after-invalidate" (CF.get ~now_ms:1000000. t);
  print_gzip_log ();
  CF.release_transient t;
  CF.invalidate t;
  print_populate "get-4-after-release" (CF.get ~now_ms:1000000. t);
  print_gzip_log ();
  let cache_dir = fresh_case "c28" in
  let t = CF.create (base_options cache_dir) in
  Http_engine.push_error "down";
  Http_engine.push_error "down";
  Http_engine.push_error "down";
  print_populate "get-error" (CF.get ~now_ms:1000000. t);
  push_http 200 [] cat2;
  print_populate "get-after-error" (CF.get ~now_ms:1000000. t);
  print_http_log ();
  (* ---- refresh ---- *)
  let events = ref 0 in
  let on_event = function CF.Refreshed -> incr events in
  (* skipped fresh *)
  let cache_dir = fresh_case "c29" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  ignore
    (CF.write_cache t ~now_ms:1000000. catalog1 ~etag:(Some "e29")
       ~digest:(Free_models.body_digest cat1));
  print_refresh "refresh-fresh"
    (CF.refresh ~now_ms:1100000. ~on_event t);
  print_http_log ();
  (* unchanged via 304 etag revalidation *)
  push_http 304 [] "";
  print_refresh "refresh-304" (CF.refresh ~now_ms:2000000. ~on_event t);
  print_http_log ();
  print_fs "cfwork/c29";
  (* unchanged via same digest, new etag adopted *)
  push_http 200 [ ("ETag", "e29b") ] cat1;
  print_refresh "refresh-same-digest"
    (CF.refresh ~now_ms:3000000. ~on_event t);
  print_http_log ();
  Printf.printf "META_AFTER_SAME %s\n"
    (match CF.read_meta t with
     | Some m -> Json.to_string (MC.cache_meta_to_json m)
     | None -> "none");
  (* changed catalog *)
  push_http 200 [ ("ETag", "e29c") ] cat2;
  print_refresh "refresh-changed" (CF.refresh ~now_ms:4000000. ~on_event t);
  print_http_log ();
  Printf.printf "EVENTS %d PENDING %s CACHED %s\n" !events
    (b01 (t.pending <> None)) (b01 (t.cached <> None));
  print_fs "cfwork/c29";
  print_populate "pop-after-refresh-pending"
    (CF.populate ~now_ms:4000000. t);
  (* force bypasses TTL and etag *)
  push_http 200 [ ("ETag", "e29d") ] cat1;
  print_refresh "refresh-force"
    (CF.refresh ~force:true ~now_ms:4100000. ~on_event t);
  print_http_log ();
  Printf.printf "EVENTS2 %d\n" !events;
  (* empty ignored *)
  let cache_dir = fresh_case "c30" in
  let t = CF.create (base_options cache_dir) in
  push_http 200 [] "{}";
  print_refresh "refresh-empty" (CF.refresh ~now_ms:1000000. ~on_event t);
  (* decode error failed *)
  push_http 200 [] "{bad";
  print_refresh "refresh-badjson" (CF.refresh ~now_ms:1000000. ~on_event t);
  (* fetch error failed *)
  Http_engine.push_error "down";
  Http_engine.push_error "down";
  Http_engine.push_error "down";
  print_refresh "refresh-error" (CF.refresh ~now_ms:1000000. ~on_event t);
  print_http_log ();
  (* no stored, 304 without etag -> fetch_api error status *)
  push_http 304 [] "";
  print_refresh "refresh-304-nostored"
    (CF.refresh ~now_ms:1000000. ~on_event t);
  (* stored version mismatch: treated as no stored, no etag sent *)
  let cache_dir = fresh_case "c31" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  ignore
    (CF.write_cache t ~now_ms:1000000. catalog1 ~etag:(Some "e31")
       ~digest:"d31");
  let t_v2 = CF.create { opts with app_version = "2.0" } in
  push_http 200 [ ("ETag", "e31b") ] cat2;
  print_refresh "refresh-version-mismatch"
    (CF.refresh ~now_ms:1100000. ~on_event t_v2);
  print_http_log ();
  (* stored digest None: no etag revalidation *)
  let cache_dir = fresh_case "c32" in
  let opts = base_options cache_dir in
  let t = CF.create opts in
  ignore
    (CF.write_meta t
       { MC.updated_at = 1000000.; digest = None; etag = Some "e32";
         version = Some "1.0" });
  push_http 200 [ ("ETag", "e32b") ] cat1;
  print_refresh "refresh-no-digest" (CF.refresh ~now_ms:2000000. ~on_event t);
  print_http_log ();
  (* memory_meta stored path *)
  let cache_dir = fresh_case "c33" in
  write_file "cfwork/c33/blocker" "x";
  let opts =
    { (base_options cache_dir) with cache_dir = "cfwork/c33/blocker/cache" }
  in
  let t = CF.create opts in
  ignore
    (CF.write_cache t ~now_ms:1000000. catalog1 ~etag:(Some "e33")
       ~digest:(Free_models.body_digest cat1));
  print_refresh "refresh-memory-fresh"
    (CF.refresh ~now_ms:1100000. ~on_event t);
  push_http 304 [] "";
  print_refresh "refresh-memory-304"
    (CF.refresh ~now_ms:2000000. ~on_event t);
  print_http_log ();
  Printf.printf "MEMORY_META_AFTER %s\n"
    (match t.memory_meta with
     | Some m -> Json.to_string (MC.cache_meta_to_json m)
     | None -> "none");
  (* refresh without on_event *)
  let cache_dir = fresh_case "c34" in
  let t = CF.create (base_options cache_dir) in
  push_http 200 [] cat1;
  print_refresh "refresh-no-event" (CF.refresh ~now_ms:1000000. t);
  Printf.printf "EVENTS_FINAL %d\n" !events;
  print_endline "DONE"
