(* models.dev catalog fetch / KV cache / bundled snapshot.

   Alignment source (read as plain text only):
   packages/core/src/models-dev.ts (layer: populate, refresh,
   fetchApi, loadFromCache, writeCache, bundledSnapshot, cacheKey),
   packages/core/src/models-dev/bundled.ts (raw snapshot.txt in dev,
   pre-normalized gzipped CompiledSnapshot in production builds),
   packages/schema/src/models-dev.ts (Refreshed event).

   The pure request/response/refresh-decision shapes live in
   Free_models; this module is the effectful shell around them:
   sqrequest/curl subprocess fetch via Http_engine (10s timeout,
   transient retry), a
   file-backed KV store keyed exactly like the original
   (models-dev:v8:catalog[:meta]), base64-gzipped cache base, and
   the populate precedence file > pending > cache > bundled > fetch. *)

let event_type = "models-dev.refreshed"

type event = Refreshed

let event_to_json = function Refreshed -> Json.Object []

(* Bundled snapshot shapes from bundled.ts: a raw catalog JSON text
   (snapshot.txt) or a compiled {base, dateCosts} payload where base
   is base64-encoded gzipped JSON of normalized snapshots. *)
type bundled =
  | Raw_text of string
  | Raw_gzip_base64 of string
  | Compiled of { base : string; date_costs : Json.t }

type options = {
  source : string;
  file : string option;
  fetch_enabled : bool;
  snapshot_enabled : bool;
  app_version : string;
  user_agent : string;
  cache_dir : string;
  bundled : bundled option;
  curl_path : string;
  timeout_seconds : int;
  retries : int;
  retry_base_ms : int;
}

let default_options ~app_version ~user_agent ~cache_dir =
  {
    source = Models_catalog.default_source;
    file = None;
    fetch_enabled = true;
    snapshot_enabled = true;
    app_version;
    user_agent;
    cache_dir;
    bundled = Some (Raw_gzip_base64 Catalog_snapshot.gzip_base64);
    curl_path = "curl";
    timeout_seconds = 10;
    retries = 2;
    retry_base_ms = 200;
  }

type t = {
  options : options;
  mutable pending : (Models_catalog.catalog * Models_catalog.date_cost list) option;
  mutable memory_meta : Models_catalog.cache_meta option;
  mutable cached : Models_catalog.catalog option;
  mutable bundled_cache : (string * Models_catalog.catalog) option;
  (* Single-flight: TUI startup calls get from the main thread,
     build_data and discovery threads concurrently; without the
     lock every caller that misses [cached] re-decodes the 11MB
     bundled catalog in parallel (cold-start CPU burst). *)
  get_mutex : Mutex.t;
}

let now_ms () = Unix.gettimeofday () *. 1000.

let utc_day () =
  let tm = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d-%02d-%02d" (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1)
    tm.Unix.tm_mday

(* --- subprocess capture (temp files, no pipe deadlock) --- *)

let rec run_capture prog args input =
  run_capture_with prog args
    (Option.map (fun text channel -> output_string channel text) input)

and run_capture_with prog args write_input =
  let in_path = Filename.temp_file "catalog-fetch-in" ".tmp" in
  let out_path = Filename.temp_file "catalog-fetch-out" ".tmp" in
  let err_path = Filename.temp_file "catalog-fetch-err" ".tmp" in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun path -> try Sys.remove path with Sys_error _ -> ())
        [ in_path; out_path; err_path ])
    (fun () ->
      (match write_input with
       | Some write ->
           let channel = open_out_bin in_path in
           Fun.protect
             ~finally:(fun () -> close_out_noerr channel)
             (fun () -> write channel)
       | None -> ());
      let in_fd = Unix.openfile in_path [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0 in
      let out_fd = Unix.openfile out_path [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
      let err_fd = Unix.openfile err_path [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
      let pid =
        try
          Unix.create_process prog (Array.of_list (prog :: args)) in_fd out_fd
            err_fd
        with Unix.Unix_error (err, _, _) ->
          Unix.close in_fd;
          Unix.close out_fd;
          Unix.close err_fd;
          raise (Failure (Unix.error_message err))
      in
      Unix.close in_fd;
      Unix.close out_fd;
      Unix.close err_fd;
      let _, status = Unix.waitpid [] pid in
      let read path =
        let channel = open_in_bin path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      let code =
        match status with
        | Unix.WEXITED code -> code
        | Unix.WSIGNALED signal -> 128 + signal
        | Unix.WSTOPPED signal -> 128 + signal
      in
      (code, read out_path, read err_path))

(* --- base64 (pure) + gzip (system gzip, as sqlite3/curl engines) --- *)

let base64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode text =
  let length = String.length text in
  let buf = Buffer.create ((length + 2) / 3 * 4) in
  let rec loop i =
    if i < length then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < length then Char.code text.[i + 1] else 0 in
      let c = if i + 2 < length then Char.code text.[i + 2] else 0 in
      Buffer.add_char buf base64_alphabet.[a lsr 2];
      Buffer.add_char buf base64_alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < length then
           base64_alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < length then base64_alphabet.[c land 63] else '=');
      loop (i + 3)
    end
  in
  loop 0;
  Buffer.contents buf

let base64_decode text =
  let value = function
    | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
    | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
    | '+' -> 62
    | '/' -> 63
    | '=' -> -1
    | _ -> -2
  in
  (* Line-wise trim (split '\n' + String.trim + concat) without
     materializing a list of trimmed copies of the multi-MB text:
     filter in place into one Bytes, holding each line's pending
     whitespace run until a non-whitespace byte proves it internal. *)
  let clean =
    let out = Bytes.create (String.length text) in
    let n = String.length text in
    let written = ref 0 in
    let pending_start = ref (-1) in
    let pending_len = ref 0 in
    let at_line_start = ref true in
    for i = 0 to n - 1 do
      let c = text.[i] in
      if c = '\n' then begin
        pending_start := -1;
        pending_len := 0;
        at_line_start := true
      end
      else if c = ' ' || c = '\t' || c = '\r' || c = '\012' then begin
        if not !at_line_start then begin
          if !pending_len = 0 then pending_start := i;
          incr pending_len
        end
      end
      else begin
        if !pending_len > 0 then begin
          Bytes.blit_string text !pending_start out !written !pending_len;
          written := !written + !pending_len;
          pending_len := 0
        end;
        Bytes.set out !written c;
        incr written;
        at_line_start := false
      end
    done;
    Bytes.sub_string out 0 !written
  in
  let length = String.length clean in
  if length mod 4 <> 0 then None
  else
    let buf = Buffer.create (length / 4 * 3) in
    let ok = ref true in
    let rec loop i =
      if i < length && !ok then begin
        let v j = value clean.[i + j] in
        let a, b, c, d = (v 0, v 1, v 2, v 3) in
        if a < 0 || b < 0 || c = -2 || d = -2 then ok := false
        else begin
          Buffer.add_char buf (Char.chr ((a lsl 2) lor (b lsr 4)));
          if c >= 0 then
            Buffer.add_char buf (Char.chr (((b land 15) lsl 4) lor (c lsr 2)));
          if d >= 0 && c >= 0 then
            Buffer.add_char buf (Char.chr (((c land 3) lsl 6) lor d))
        end;
        loop (i + 4)
      end
    in
    loop 0;
    if !ok then Some (Buffer.contents buf) else None

let gzip_program () =
  Which_util.which ~bin:(Global_paths.current ()).bin "gzip"

let gzip_text text =
  match gzip_program () with
  | None -> None
  | Some gzip -> (
      match run_capture gzip [ "-cn" ] (Some text) with
      | 0, out, _ -> Some out
      | _ -> None
      | exception Failure _ -> None)

let gunzip_text text =
  match gzip_program () with
  | None -> None
  | Some gzip -> (
      match run_capture gzip [ "-dc" ] (Some text) with
      | 0, out, _ -> Some out
      | _ -> None
      | exception Failure _ -> None)

(* gzip -dc of [gz] as a channel for [f] (a streamed decode,
   Models_catalog.stream_members): the gunzipped text, 11 MB for
   the bundled catalog, is never one string. [None] when gzip is
   missing, exits non-zero or [f] gives up. *)
let gunzip_stream gz (f : in_channel -> 'a option) : 'a option =
  match gzip_program () with
  | None -> None
  | Some gzip -> (
      let tmp = Filename.temp_file "occ-cat" ".gz" in
      Fun.protect
        ~finally:(fun () -> try Sys.remove tmp with _ -> ())
        (fun () ->
          try
            let oc = open_out_bin tmp in
            output_string oc gz;
            close_out oc;
            let rd, wr = Unix.pipe ~cloexec:true () in
            let null = Unix.openfile "/dev/null" [ Unix.O_RDWR; Unix.O_CLOEXEC ] 0 in
            let pid =
              Fun.protect
                ~finally:(fun () -> Unix.close wr; Unix.close null)
                (fun () ->
                  Unix.create_process gzip [| gzip; "-dc"; tmp |] null wr null)
            in
            let ic = Unix.in_channel_of_descr rd in
            let result =
              Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
                  let r = f ic in
                  (* drain on early stop so gzip is not left blocked *)
                  (try
                     let b = Bytes.create 65536 in
                     while input ic b 0 65536 > 0 do () done
                   with _ -> ());
                  r)
            in
            match snd (Unix.waitpid [] pid) with
            | Unix.WEXITED 0 -> result
            | _ -> None
          with Unix.Unix_error _ | Sys_error _ -> None))

(* Cache base exactly as the original KV value: base64 gzipped JSON
   of the normalized snapshot array. Falls back to plain JSON text
   when gzip is unavailable so population never dies on cache write. *)
let encode_base catalog =
  (* the JSON goes straight to gzip's input file, one provider at
     a time: neither the whole-catalog Json tree nor the ~9 MB JSON
     string is ever resident (catalog refresh transient) *)
  let gz =
    match gzip_program () with
    | None -> None
    | Some gzip -> (
        match
          run_capture_with gzip [ "-cn" ]
            (Some
               (fun channel ->
                 Models_catalog.output_catalog_json channel catalog))
        with
        | 0, out, _ -> Some out
        | _ -> None
        | exception Failure _ -> None)
  in
  match gz with
  | Some gz -> base64_encode gz
  | None -> Models_catalog.catalog_to_json_string catalog

let decode_base base =
  match
    Option.bind (base64_decode base) (fun gz ->
        gunzip_stream gz Models_catalog.catalog_of_json_channel)
  with
  | Some _ as streamed -> streamed
  | None ->
  let text =
    match base64_decode base with
    | Some gz -> gunzip_text gz
    | None -> None
  in
  let text = match text with Some _ -> text | None -> Some base in
  match text with
  | None -> None
  | Some text ->
      Option.map Hashcons_obj.share
        (Models_catalog.catalog_of_json_text text)

(* --- file-backed KV --- *)

let kv_filename key =
  String.map
    (fun c ->
      if
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '-' || c = '.' || c = '_'
      then c
      else '_')
    key
  ^ ".json"

let kv_path options key = Filename.concat options.cache_dir (kv_filename key)

let ensure_dir dir =
  let rec make path =
    if path <> "" && path <> "." && not (Sys.file_exists path) then begin
      make (Filename.dirname path);
      try Unix.mkdir path 0o700 with Unix.Unix_error _ -> ()
    end
  in
  make dir

(* Decoded-catalog disk cache (replica-internal, not observable):
   the bundled snapshot / KV base is multi-MB JSON whose parse +
   decode dominated TUI first-frame time on every start. The
   decoded catalog is plain data, so cache it marshaled keyed by
   app version + UTC day (date-cost rollover) + payload digest;
   any mismatch/corruption falls back to the JSON decode.

   Marshal is NOT type-safe across builds: app_version stays
   "2.5.1" across internal 0.1.x releases, so a cache written by
   an older build whose Models_catalog record shapes differ
   (par66 added capabilities.tools_updates/system_updates in
   0.1.26) unmarshals into shifted fields and segfaults on first
   use (List.mem over a small-int "list"). The schema tag below
   MUST be bumped whenever any type reachable from
   Models_catalog.catalog changes shape; the Obj.size walk is a
   second line of defence if it is ever forgotten. *)
(* v3: same shapes as v2; bumped so caches written before the
   catalog was hash-consed (Hashcons_obj, ~4x smaller resident)
   are re-made once instead of staying unshared. *)
let decoded_cache_schema = "ocaml-opencode-catalog-v3"

let decoded_cache_path options payload =
  let digest =
    Digest.to_hex
      (Digest.string
         (decoded_cache_schema ^ "\n" ^ options.app_version ^ "\n"
        ^ utc_day () ^ "\n" ^ payload))
  in
  Filename.concat options.cache_dir
    ("catalog-decoded-" ^ digest ^ ".marshal")

(* Structural shape check on the unmarshaled value before any
   typed field access: snapshot/provider/model/capabilities block
   sizes must match this build's record definitions. *)
let decoded_cache_shape_ok (catalog : Models_catalog.catalog) =
  let block size value =
    Obj.is_block value && Obj.tag value = 0 && Obj.size value = size
  in
  let rec list_ok item_ok value =
    if Obj.is_int value then Obj.obj value = 0
    else
      block 2 value
      && item_ok (Obj.field value 0)
      && list_ok item_ok (Obj.field value 1)
  in
  let model_ok value =
    block 22 value
    (* capabilities is field 11; its block must have 10 fields *)
    && block 10 (Obj.field value 11)
  in
  let snapshot_ok value =
    block 3 value
    && block 10 (Obj.field value 0)
    && list_ok model_ok (Obj.field value 1)
  in
  list_ok snapshot_ok (Obj.repr catalog)

let decoded_cache_read options payload =
  try
    let channel = open_in_bin (decoded_cache_path options payload) in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () ->
        let magic = input_line channel in
        if magic <> decoded_cache_schema then None
        else
          let catalog : Models_catalog.catalog =
            Marshal.from_channel channel
          in
          if catalog = [] || not (decoded_cache_shape_ok catalog) then None
          else if !Models_catalog.snapshot_filter <> None then
            Some (List.filter Models_catalog.keep_snapshot catalog)
          else Some catalog)
  with _ -> None

let decoded_cache_write options payload catalog =
  if !Models_catalog.snapshot_filter <> None then ()
  else
  try
    ensure_dir options.cache_dir;
    let path = decoded_cache_path options payload in
    let tmp = Printf.sprintf "%s.%d.tmp" path (Unix.getpid ()) in
    let fd =
      Unix.openfile tmp [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
    in
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
        let channel = Unix.out_channel_of_descr fd in
        output_string channel (decoded_cache_schema ^ "\n");
        Marshal.to_channel channel catalog [];
        flush channel);
    Unix.rename tmp path;
    (* Retention: only the current payload's decoded cache is
       useful; older digests/days/versions otherwise accumulate
       multi-MB marshal files forever. *)
    (try
       Array.iter
         (fun name ->
           if
             name <> Filename.basename path
             && String.length name > 16
             && String.sub name 0 16 = "catalog-decoded-"
             && Filename.check_suffix name ".marshal"
           then
             try Sys.remove (Filename.concat options.cache_dir name)
             with _ -> ())
         (Sys.readdir options.cache_dir)
     with _ -> ())
  with _ -> ()

(* decode_base through the decoded cache: warm starts skip
   base64 + gunzip subprocess + JSON parse + decode entirely. *)
let decode_base_cached options base =
  match decoded_cache_read options base with
  | Some _ as hit -> hit
  | None ->
      let decoded = decode_base base in
      (match decoded with
       | Some catalog -> decoded_cache_write options base catalog
       | None -> ());
      decoded

let kv_get options key =
  try
    let channel = open_in_bin (kv_path options key) in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () ->
        Some (really_input_string channel (in_channel_length channel)))
  with Sys_error _ -> None

let kv_set options key text =
  try
    ensure_dir options.cache_dir;
    let path = kv_path options key in
    let tmp = Printf.sprintf "%s.%d.tmp" path (Unix.getpid ()) in
    let fd =
      Unix.openfile tmp [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
    in
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
        let bytes = Bytes.of_string text in
        let rec write offset =
          if offset < Bytes.length bytes then
            write
              (offset + Unix.write fd bytes offset (Bytes.length bytes - offset))
        in
        write 0);
    Unix.rename tmp path;
    true
  with Unix.Unix_error _ | Sys_error _ -> false

let kv_remove options key =
  try Sys.remove (kv_path options key) with Sys_error _ -> ()

let cache_key options = Models_catalog.cache_key options.source
let meta_key options = Models_catalog.cache_meta_key options.source

(* Free the multi-MB rows cached under earlier keys, as layer() does
   on startup: "", v2: .. v7: variants of the v8 key. *)
let evict_old_keys options =
  let key = cache_key options in
  let prefix = "models-dev:v8:" in
  if String.length key >= String.length prefix then
    List.iter
      (fun version ->
        let old =
          "models-dev:" ^ version
          ^ String.sub key (String.length prefix)
              (String.length key - String.length prefix)
        in
        kv_remove options old;
        kv_remove options (old ^ ":meta"))
      [ ""; "v2:"; "v3:"; "v4:"; "v5:"; "v6:"; "v7:" ]

let create options =
  evict_old_keys options;
  {
    options;
    pending = None;
    memory_meta = None;
    cached = None;
    bundled_cache = None;
    get_mutex = Mutex.create ();
  }

let evict_cache t =
  kv_remove t.options (cache_key t.options);
  kv_remove t.options (meta_key t.options)

let read_meta t =
  let parse text =
    Option.bind (Result.to_option (Json.parse text))
      Models_catalog.cache_meta_of_json
  in
  match kv_get t.options (meta_key t.options) with
  | Some text -> parse text
  | None -> Option.bind (kv_get t.options (cache_key t.options)) parse

let read_entry t =
  Option.bind (kv_get t.options (cache_key t.options)) (fun text ->
      Option.bind (Result.to_option (Json.parse text))
        Models_catalog.cache_entry_of_json)

(* loadFromCache: invalid entry or version mismatch evicts; a base
   that does not gunzip to a snapshot array evicts. *)
let load_from_cache t =
  if t.options.file <> None then None
  else
    match read_entry t with
    | None ->
        let value = kv_get t.options (cache_key t.options) in
        let meta = kv_get t.options (meta_key t.options) in
        if value <> None || meta <> None then evict_cache t;
        None
    | Some entry ->
        if entry.Models_catalog.version <> t.options.app_version then begin
          evict_cache t;
          None
        end
        else
          match decode_base_cached t.options entry.base with
          | Some catalog ->
              Some
                (match Models_catalog.date_costs_of_json entry.date_costs with
                 | Some overrides ->
                     Models_catalog.apply_date_costs catalog overrides
                 | None -> catalog)
          | None ->
              evict_cache t;
              None

(* writeCache is best-effort: failure keeps metadata in memory so
   refresh TTL/ETag logic still works, and never kills population. *)
let write_cache ?(date_costs = []) t ~now_ms catalog ~etag ~digest =
  let meta : Models_catalog.cache_meta =
    {
      updated_at = now_ms;
      digest = Some digest;
      etag;
      version = Some t.options.app_version;
    }
  in
  let entry : Models_catalog.cache_entry =
    {
      meta;
      version = t.options.app_version;
      base = encode_base catalog;
      date_costs = Models_catalog.date_costs_to_json date_costs;
    }
  in
  let ok =
    kv_set t.options (cache_key t.options)
      (Json.to_string (Models_catalog.cache_entry_to_json entry))
    && kv_set t.options (meta_key t.options)
         (Json.to_string (Models_catalog.cache_meta_to_json meta))
  in
  (* Next start loads from KV before bundled; without this it
     gunzips + re-decodes the whole catalog once more before the
     decoded marshal cache exists. *)
  if ok then decoded_cache_write t.options entry.base catalog;
  t.memory_meta <- (if ok then None else Some meta);
  ok

let write_meta t (meta : Models_catalog.cache_meta) =
  match t.memory_meta with
  | Some _ ->
      t.memory_meta <- Some meta;
      true
  | None ->
      kv_set t.options (meta_key t.options)
        (Json.to_string (Models_catalog.cache_meta_to_json meta))

(* --- fetch via Http_engine (sqrequest, curl fallback) --- *)

type fetch_error = { message : string; status : int option }

let parse_http_response raw =
  (* curl -i -L: one header block per response (proxy CONNECT,
     redirects, the final response); the last one wins. Works on
     offsets and copies only the final head and the body once: the
     previous version copied the whole remaining text per header
     block (3 x 7 MB for the models.dev catalog behind a proxy). *)
  let length = String.length raw in
  let rec find_blank from =
    if from + 4 > length then None
    else if
      String.unsafe_get raw from = '\r'
      && String.unsafe_get raw (from + 1) = '\n'
      && String.unsafe_get raw (from + 2) = '\r'
      && String.unsafe_get raw (from + 3) = '\n'
    then Some from
    else find_blank (from + 1)
  in
  let rec last_block start =
    if not (String.contains_from raw start '\n') then None
    else
      match find_blank start with
      | None -> None
      | Some at ->
          let body = at + 4 in
          if body + 5 <= length && String.sub raw body 5 = "HTTP/" then
            last_block body
          else Some (start, at, body)
  in
  match (if length = 0 then None else last_block 0) with
  | None -> None
  | Some (start, at, body_start) ->
      let head = String.sub raw start (at - start) in
      let body =
        if body_start = 0 then raw
        else String.sub raw body_start (length - body_start)
      in
      let lines =
        String.split_on_char '\n' head |> List.map String.trim
      in
      (match lines with
       | [] -> None
       | status_line :: header_lines ->
           let status =
             try
               Scanf.sscanf status_line "HTTP/%s %d" (fun _ code -> code)
             with Scanf.Scan_failure _ | End_of_file -> 0
           in
           let headers =
             List.filter_map
               (fun line ->
                 match String.index_opt line ':' with
                 | Some at ->
                     Some
                       ( String.lowercase_ascii
                           (String.trim (String.sub line 0 at)),
                         String.trim
                           (String.sub line (at + 1)
                              (String.length line - at - 1)) )
                 | None -> None)
               header_lines
           in
           Some (status, headers, body))

let curl_once t ~url ~etag =
  let headers =
    [ ("Accept", "*/*"); ("User-Agent", t.options.user_agent) ]
    @ (match etag with
       | Some etag -> [ ("If-None-Match", etag) ]
       | None -> [])
  in
  let curl_argv _config =
    t.options.curl_path
    :: [
         "-sS";
         "-i";
         "-L";
         "--max-redirs";
         "20";
         "--compressed";
         "--max-time";
         string_of_int t.options.timeout_seconds;
       ]
    @ List.concat_map (fun (name, value) -> [ "-H"; name ^ ": " ^ value ]) headers
    @ [ url ]
  in
  match
    Http_engine.request ~curl_path:t.options.curl_path ~method_:"GET" ~url
      ~headers ~body:None ~redirects:20 ~curl_argv
      ~deadline:
        (Unix.gettimeofday () +. float_of_int t.options.timeout_seconds)
      ~split_head:true ()
  with
  | Error message -> Error { message; status = None }
  | Ok collected ->
      let code = Http_engine.exit_code collected.status in
      let err = collected.stderr in
      (* split_head: the ~7 MB catalog body arrives as its own
         string instead of being cut out of a head+body copy *)
      let parsed =
        match collected.head with
        | Some head -> (
            match parse_http_response (head ^ "\r\n\r\n") with
            | Some (status, headers, _) ->
                Some (status, headers, collected.raw)
            | None -> None)
        | None -> parse_http_response collected.raw
      in
      (
      match parsed with
      | Some (status, headers, body) ->
          Ok
            {
              Free_models.status;
              etag = List.assoc_opt "etag" headers;
              body;
            }
      | None ->
          Error
            {
              message =
                (if String.trim err <> "" then String.trim err
                 else Printf.sprintf "curl exited with code %d" code);
              status = None;
            })

(* HttpClient.retryTransient: errors and transient responses, 2
   retries, exponential 200ms jittered. Jitter is deterministic
   here (factor 1) so tests stay reproducible. *)
let curl_fetch t ~url ~etag =
  let rec attempt n =
    match curl_once t ~url ~etag with
    | Ok response
      when (response.Free_models.status >= 500
           || response.status = 429)
           && n < t.options.retries ->
        Unix.sleepf
          (float_of_int (t.options.retry_base_ms * (1 lsl n)) /. 1000.);
        attempt (n + 1)
    | Error _ when n < t.options.retries ->
        Unix.sleepf
          (float_of_int (t.options.retry_base_ms * (1 lsl n)) /. 1000.);
        attempt (n + 1)
    | result -> result
  in
  attempt 0

(* fetchApi: 304 (only when an ETag was sent) is None; non-2xx is an
   error; a 404 from a non-default source falls back to /api.json. *)
let fetch_api t ~etag =
  let url = Free_models.catalog_url ~source:t.options.source () in
  match curl_fetch t ~url ~etag with
  | Error _ as error -> error
  | Ok response ->
      if etag <> None && response.Free_models.status = 304 then Ok None
      else if response.status = 404 then
        match Free_models.fallback_url ~source:t.options.source () with
        | Some fallback -> (
            match curl_fetch t ~url:fallback ~etag with
            | Ok response
              when etag <> None && response.Free_models.status = 304 ->
                Ok None
            | Ok response when response.status >= 200 && response.status < 300 ->
                Ok (Some response)
            | Ok response ->
                Error
                  {
                    message =
                      Printf.sprintf "models.dev fetch failed with status %d"
                        response.status;
                    status = Some response.status;
                  }
            | Error _ as error -> error)
        | None ->
            Error
              {
                message = "models.dev fetch failed with status 404";
                status = Some 404;
              }
      else if response.status < 200 || response.status >= 300 then
        Error
          {
            message =
              Printf.sprintf "models.dev fetch failed with status %d"
                response.status;
            status = Some response.status;
          }
      else Ok (Some response)

(* --- bundled snapshot --- *)

let decode_bundled = function
  | Raw_gzip_base64 encoded -> (
      match
        Option.bind (base64_decode encoded) (fun gz ->
            gunzip_stream gz (fun ic -> Models_catalog.decode_catalog_channel ic))
      with
      | Some _ as streamed -> streamed
      | None ->
      match Option.bind (base64_decode encoded) gunzip_text with
      | Some text -> (
          match Models_catalog.decode_catalog_text text with
          | Ok catalog -> Some catalog
          | Error _ -> None)
      | None -> None)
  | Raw_text text -> (
      match Models_catalog.decode_catalog_text text with
      | Ok catalog -> Some catalog
      | Error _ -> None)
  | Compiled { base; date_costs } ->
      Option.map
        (fun catalog ->
          match Models_catalog.date_costs_of_json date_costs with
          | Some overrides ->
              Models_catalog.apply_date_costs catalog overrides
          | None -> catalog)
        (decode_base base)

let bundled_of_json value =
  match
    ( Option.bind (Json.find "base" value) Json.as_string,
      Json.find "dateCosts" value )
  with
  | Some base, Some date_costs -> Some (Compiled { base; date_costs })
  | _ -> None

let bundled_to_json = function
  | Raw_text text -> Json.Object [ ("raw", Json.String text) ]
  | Raw_gzip_base64 encoded ->
      Json.Object [ ("rawGzipBase64", Json.String encoded) ]
  | Compiled { base; date_costs } ->
      Json.Object [ ("base", Json.String base); ("dateCosts", date_costs) ]

(* Cached once per isolate, invalidated on UTC day rollover. *)
let bundled_snapshot t =
  if not t.options.snapshot_enabled then None
  else
    match t.options.bundled with
    | None -> None
    | Some bundled ->
        let day = utc_day () in
        (match t.bundled_cache with
         | Some (cached_day, catalog) when cached_day = day -> Some catalog
         | _ ->
             let catalog =
               match bundled with
               | Raw_gzip_base64 encoded -> (
                   match decoded_cache_read t.options encoded with
                   | Some _ as hit -> hit
                   | None ->
                       let decoded = decode_bundled bundled in
                       (match decoded with
                        | Some catalog ->
                            decoded_cache_write t.options encoded catalog
                        | None -> ());
                       decoded)
               | _ -> decode_bundled bundled
             in
             (match catalog with
              | Some catalog -> t.bundled_cache <- Some (day, catalog)
              | None -> ());
             catalog)

(* --- populate / get --- *)

let read_file_catalog path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () ->
        match Models_catalog.decode_catalog_channel channel with
        | Some _ as streamed -> streamed
        | None ->
        seek_in channel 0;
        let text = really_input_string channel (in_channel_length channel) in
        match Models_catalog.decode_catalog_text text with
        | Ok catalog -> Some catalog
        | Error _ -> None)
  with Sys_error _ -> None

(* consumePending: apply the pending date costs for today. *)
let consume_pending t =
  let pending = t.pending in
  t.pending <- None;
  Option.map
    (fun (catalog, date_costs) ->
      Models_catalog.apply_date_costs catalog date_costs)
    pending

(* decodeSnapshotForCompile + gzipJson: the production bundled
   payload. [None] when the raw text is not a catalog object. *)
let compile_snapshot text =
  match
    Models_catalog.decode_catalog_text_collect ~collect:true text
  with
  | Ok (catalog, date_costs, providers) when providers >= 0 ->
      Some
        (Compiled
           {
             base = encode_base catalog;
             date_costs = Models_catalog.date_costs_to_json date_costs;
           })
  | _ -> None

let decode_compiled_snapshot ?today (compiled : Models_catalog.compiled_snapshot) =
  Option.map
    (fun catalog ->
      Models_catalog.apply_date_costs ?today catalog compiled.date_costs)
    (decode_base compiled.base)

let populate ?(now_ms = now_ms ()) t =
  let first_some options =
    List.fold_left
      (fun acc f -> match acc with Some _ -> acc | None -> f ())
      None options
  in
  let local =
    first_some
      [
        (fun () -> Option.bind t.options.file read_file_catalog);
        (fun () ->
          if t.options.file = None then consume_pending t else None);
        (fun () -> load_from_cache t);
        (fun () -> bundled_snapshot t);
      ]
  in
  match local with
  | Some catalog -> Ok catalog
  | None ->
      if not t.options.fetch_enabled then Ok []
      else
        (* Recheck under the lock in the original; this shell is
           single-threaded, so recheck pending and cache first. *)
        let stored =
          match consume_pending t with
          | Some catalog -> Some catalog
          | None -> load_from_cache t
        in
        (match stored with
         | Some catalog -> Ok catalog
         | None -> (
             match fetch_api t ~etag:None with
             | Error error -> Error error
             | Ok None -> Ok []
             | Ok (Some response) -> (
                 match Free_models.decode_fetch_response response with
                 | Error message -> Error { message; status = None }
                 | Ok Free_models.Empty_catalog -> Ok []
                 | Ok Free_models.Not_modified -> Ok []
                 | Ok
                     (Free_models.Updated
                        { catalog; date_costs; etag; digest }) ->
                     ignore
                       (write_cache ~date_costs t ~now_ms catalog ~etag
                          ~digest);
                     Ok
                       (Models_catalog.apply_date_costs catalog date_costs))))

let get ?now_ms t =
  Mutex.lock t.get_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock t.get_mutex)
    (fun () ->
      match t.cached with
      | Some catalog -> Ok catalog
      | None -> (
          match populate ?now_ms t with
          | Ok catalog ->
              t.cached <- Some catalog;
              (* Catalog decode churn (11MB JSON text + Json tree)
                 expands the major heap far past the ~13MiB live
                 catalog; without compaction those pages stay in
                 RSS for the process lifetime (TUI idle ~71MiB).
                 One compaction on first load returns them; ~50ms
                 on the catalog thread, before steady state. *)
              Gc_policy.compact_if_heap_over ~mb:24;
              Ok catalog
          | Error _ as error -> error))

(* State mutations take [get_mutex]: refresh runs on its own
   thread while TUI/turn threads call [get]; unsynchronized
   pending/cached writes raced populate's consume_pending. The
   lock is only held for the field writes, never across fetch
   or callbacks (callbacks may re-enter [get]). *)
let with_state_lock t f =
  Mutex.lock t.get_mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.get_mutex) f

let invalidate t = with_state_lock t (fun () -> t.cached <- None)

(* After a refreshed catalog has been applied by the caller, the
   raw pending copy and the bundled decode are duplicate full
   catalogs held only by this fetch object (the refresh thread
   closure keeps it alive for the process lifetime). Dropping
   them keeps steady-state at one raw catalog (cached). *)
let release_transient t =
  with_state_lock t (fun () ->
      t.pending <- None;
      t.bundled_cache <- None)

(* --- refresh --- *)

type refresh_outcome =
  | Skipped_fresh
  | Unchanged
  | Refreshed_catalog of Models_catalog.catalog
  | Ignored_empty
  | Failed of fetch_error

(* refresh(): TTL skip, ETag revalidation only when a digest backs
   the cache, byte-identical/304 updates metadata only, empty
   catalog ignored, changed catalog writes cache, sets pending,
   invalidates, and publishes models-dev.refreshed. Errors are
   logged and swallowed in the original; here they are returned. *)
let refresh ?(force = false) ?(now_ms = now_ms ()) ?on_event t =
  let stored =
    match t.memory_meta with
    | Some meta -> Some meta
    | None -> (
        match read_meta t with
        | Some meta when meta.Models_catalog.version = Some t.options.app_version ->
            Some meta
        | _ -> None)
  in
  if
    (not force)
    && match stored with
       | Some meta ->
           now_ms -. meta.Models_catalog.updated_at
           < float_of_int Models_catalog.cache_ttl_ms
       | None -> false
  then Skipped_fresh
  else
    let etag =
      if (not force) then
        match stored with
        | Some meta when meta.Models_catalog.digest <> None -> meta.etag
        | _ -> None
      else None
    in
    Gc_policy.trace "refresh.fetch_start";
    match fetch_api t ~etag with
    | Error error -> Failed error
    | Ok response ->
        Gc_policy.trace "refresh.fetched";
        (* the read chunks are garbage now; let the decode reuse
           their pages instead of growing the heap past them *)
        if Option.is_some response then begin
          Gc_policy.reclaim_gently ();
          Gc_policy.trace "refresh.reclaimed"
        end;
        let digest =
          Option.map
            (fun (r : Free_models.fetch_response) ->
              Free_models.body_digest r.body)
            response
        in
        if
          (not force)
          && match stored with
             | Some meta -> response = None || meta.digest = digest
             | None -> false
        then begin
          with_state_lock t (fun () -> t.pending <- None);
          let meta = Option.get stored in
          ignore
            (write_meta t
               {
                 meta with
                 Models_catalog.updated_at = now_ms;
                 version = Some t.options.app_version;
                 etag =
                   (match response with
                    | Some r when r.Free_models.etag <> None -> r.etag
                    | _ -> meta.etag);
               });
          Unchanged
        end
        else
          match (response, digest) with
          | None, _ | _, None -> Unchanged
          | Some response, Some digest -> (
              match Free_models.decode_fetch_response response with
              | Error message -> Failed { message; status = None }
              | Ok Free_models.Empty_catalog -> Ignored_empty
              | Ok Free_models.Not_modified -> Unchanged
              | Ok
                  (Free_models.Updated
                     { catalog; date_costs; etag; digest = _ }) ->
                  (* stays resident (pending, callbacks): share it
                     like the startup decode *)
                  Gc_policy.trace "refresh.decoded";
                  let catalog = Hashcons_obj.share catalog in
                  Gc_policy.trace "refresh.shared";
                  ignore
                    (write_cache ~date_costs t ~now_ms catalog ~etag ~digest);
                  Gc_policy.trace "refresh.cache_written";
                  with_state_lock t (fun () ->
                      t.pending <- Some (catalog, date_costs);
                      (* The refreshed catalog supersedes the
                         bundled decode; do not keep both raw
                         copies resident. *)
                      t.bundled_cache <- None;
                      t.cached <- None);
                  (match on_event with
                   | Some publish -> publish Refreshed
                   | None -> ());
                  Refreshed_catalog catalog)
