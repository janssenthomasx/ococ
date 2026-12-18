(* server batch 9: asset unchecked retry/backoff (asset.ts
   RETRY_AFTER 30s), automation race guard, stats main
   aggregation SQL (session/stats.ts), web assets routing. *)

let retry_after_ms = 30_000

(* asset.ts Follow: per-session pending queue + draining flag;
   events are handled in order by one worker per session, so a
   slow check holds up only its own session. *)
type follow_event = { ev_type : string; ev_data : Json.t; ev_seq : int }

type follow = {
  mutable unchecked : string list;
  mutable retry_at : int;
  mutable seq : int option;
  pending : follow_event Queue.t;
  mutable draining : bool;
  queue_mutex : Mutex.t;
  queue_cond : Condition.t;
}

let make_follow () =
  {
    unchecked = [];
    retry_at = 0;
    seq = None;
    pending = Queue.create ();
    draining = false;
    queue_mutex = Mutex.create ();
    queue_cond = Condition.create ();
  }

(* Enqueue; returns true when the caller must start the drain
   worker (original: push, fork drain unless already draining). *)
let follow_enqueue follow event =
  Mutex.lock follow.queue_mutex;
  Queue.add event follow.pending;
  let start = not follow.draining in
  if start then follow.draining <- true;
  Mutex.unlock follow.queue_mutex;
  start

(* Worker step: next event, or None with draining cleared. *)
let follow_dequeue follow =
  Mutex.lock follow.queue_mutex;
  let event =
    if Queue.is_empty follow.pending then begin
      follow.draining <- false;
      Condition.broadcast follow.queue_cond;
      None
    end
    else Some (Queue.take follow.pending)
  in
  Mutex.unlock follow.queue_mutex;
  event

let follow_pending_length follow =
  Mutex.lock follow.queue_mutex;
  let n = Queue.length follow.pending in
  Mutex.unlock follow.queue_mutex;
  n

let follow_peek follow =
  Mutex.lock follow.queue_mutex;
  let event =
    if Queue.is_empty follow.pending then None
    else Some (Queue.peek follow.pending)
  in
  Mutex.unlock follow.queue_mutex;
  event

(* Drop the head only if it is still [event] (sync reader). *)
let follow_drop_head follow event =
  Mutex.lock follow.queue_mutex;
  (if
     (not (Queue.is_empty follow.pending))
     && Queue.peek follow.pending == event
   then ignore (Queue.take follow.pending));
  Condition.broadcast follow.queue_cond;
  Mutex.unlock follow.queue_mutex

let follow_clear follow =
  Mutex.lock follow.queue_mutex;
  Queue.clear follow.pending;
  Condition.broadcast follow.queue_cond;
  Mutex.unlock follow.queue_mutex

(* Wait until the queue is empty and no worker is draining. *)
let follow_wait_idle follow =
  Mutex.lock follow.queue_mutex;
  while follow.draining || not (Queue.is_empty follow.pending) do
    Condition.wait follow.queue_cond follow.queue_mutex
  done;
  Mutex.unlock follow.queue_mutex

(* backOff: environment answering + unchecked remain -> retry
   after RETRY_AFTER; cold environment -> retry right away. *)
let back_off follow ~environment_ready ~unchecked_count ~now_ms =
  if environment_ready && unchecked_count > 0 then
    follow.retry_at <- now_ms + retry_after_ms

let retry_due follow ~now_ms =
  follow.unchecked <> [] && now_ms >= follow.retry_at

let reindex_result follow ~message_ids ~unchecked =
  List.iter
    (fun id ->
      if List.mem id unchecked then begin
        if not (List.mem id follow.unchecked) then
          follow.unchecked <- id :: follow.unchecked
      end
      else follow.unchecked <- List.filter (fun x -> x <> id) follow.unchecked)
    message_ids

(* catchUp current check *)
let catch_up_needed follow ~latest =
  match follow.seq with
  | Some seq when seq >= latest -> follow.unchecked <> []
  | _ -> true

let follow_seq follow = follow.seq
let set_follow_seq follow seq = follow.seq <- Some seq
let unchecked_ids follow = follow.unchecked

(* automation race: demote during in-flight run must not start
   new runs; tick generation guard. *)
type race_guard = { mutable generation : int; mutable leading : bool }

let make_guard () = { generation = 0; leading = false }
let promote g = g.leading <- true; g.generation <- g.generation + 1; g.generation
let demote g = g.leading <- false; g.generation <- g.generation + 1
let may_run g gen = g.leading && gen = g.generation
let guard_generation g = g.generation
let guard_leading g = g.leading

(* stats main aggregation SQL: sessions/prompts/steps/tokens/cost
   in one query over session_v2 + message_v2 (stats.ts). *)
let stats_main_sql ~from_ms ~to_ms =
  Printf.sprintf
    "SELECT COUNT(DISTINCT s.id), \
     SUM(CASE WHEN m.type='user' THEN 1 ELSE 0 END), \
     SUM(CASE WHEN m.type='assistant' THEN 1 ELSE 0 END) \
     FROM session_v2 s LEFT JOIN message_v2 m ON m.session_id=s.id \
     WHERE s.time_created >= %Ld AND s.time_created < %Ld"
    from_ms to_ms

(* web assets (cli services/web-ui.ts serveUI): static prefixes
   and files 404 no-store when missing instead of the SPA shell;
   everything else falls back to index.html. *)
let static_asset_prefixes =
  [
    "_assets/"; "assets/"; "fonts/"; "i18n/"; "icons/"; "math/";
    "snippets/"; "sounds/"; "spell/";
  ]

let static_asset_files =
  [
    "LICENSE"; "THIRD_PARTY_NOTICES.md"; "app.js"; "app_bg.wasm";
    "boot.js"; "highlights.wasm"; "manifest.webmanifest";
    "mermaid.wasm"; "spell.wasm"; "sw.js"; "themes.json"; "warm.js"; "favicon.ico";
  ]

let is_static_asset_path key =
  List.mem key static_asset_files
  || List.exists
       (fun prefix ->
         String.length key >= String.length prefix
         && String.sub key 0 (String.length prefix) = prefix)
       static_asset_prefixes

let is_web_asset path =
  let key =
    if String.length path > 0 && path.[0] = '/' then
      String.sub path 1 (String.length path - 1)
    else path
  in
  is_static_asset_path key

(* FSUtil.mimeType subset + web-ui contentType overrides. *)
let asset_content_type path =
  let ends ext =
    let n = String.length path and m = String.length ext in
    n >= m && String.sub path (n - m) m = ext
  in
  if ends ".svg.body" then "image/svg+xml; charset=utf-8"
  else if ends ".dic" || ends ".aff" then "text/plain; charset=utf-8"
  else if ends ".html" then "text/html; charset=utf-8"
  else if ends ".js" || ends ".mjs" then "text/javascript; charset=utf-8"
  else if ends ".css" then "text/css; charset=utf-8"
  else if ends ".json" || ends ".map" then "application/json; charset=utf-8"
  else if ends ".webmanifest" then "application/manifest+json"
  else if ends ".wasm" then "application/wasm"
  else if ends ".svg" then "image/svg+xml"
  else if ends ".png" then "image/png"
  else if ends ".jpg" || ends ".jpeg" then "image/jpeg"
  else if ends ".gif" then "image/gif"
  else if ends ".webp" then "image/webp"
  else if ends ".ico" then "image/vnd.microsoft.icon"
  else if ends ".woff2" then "font/woff2"
  else if ends ".woff" then "font/woff"
  else if ends ".ttf" then "font/ttf"
  else if ends ".md" then "text/markdown; charset=utf-8"
  else if ends ".txt" then "text/plain; charset=utf-8"
  else if ends ".mp3" then "audio/mpeg"
  else if ends ".wav" then "audio/wav"
  else if ends ".mp4" then "video/mp4"
  else if ends ".webm" then "video/webm"
  else if ends ".opus" then "audio/opus"
  else if ends ".ogg" then "audio/ogg"
  else if ends ".flac" then "audio/flac"
  else if ends ".pdf" then "application/pdf"
  else if ends ".avif" then "image/avif"
  else if ends ".bmp" then "image/bmp"
  else if ends ".csv" then "text/csv; charset=utf-8"
  else if ends ".xml" then "application/xml"
  else if ends ".otf" then "font/otf"
  else if ends ".eot" then "application/vnd.ms-fontobject"
  else "application/octet-stream"

(* web-ui csp()/cspForHtml: hash is the base64 sha256 of the
   oc-theme-preload-script inline script, when present. *)
let web_csp ?(hash = "") () =
  "default-src 'self'; script-src 'self' 'wasm-unsafe-eval'"
  ^ (if hash = "" then "" else " 'sha256-" ^ hash ^ "'")
  ^ "; style-src 'self' 'unsafe-inline'; img-src 'self' data: https:      blob:; font-src 'self' data:; media-src 'self' data: blob:;      connect-src * data: blob:; worker-src 'self' blob:; frame-src      'self' blob:; object-src 'self' blob:"

let theme_preload_script html =
  let lower = String.lowercase_ascii html in
  let needle = "oc-theme-preload-script" in
  let rec find i =
    if i + String.length needle > String.length lower then None
    else if String.sub lower i (String.length needle) = needle then Some i
    else find (i + 1)
  in
  match find 0 with
  | None -> None
  | Some at -> (
      (* inline script: no src= before the id, body after '>'. *)
      let tag_start =
        let rec back i =
          if i <= 0 then 0
          else if lower.[i] = '<' then i
          else back (i - 1)
        in
        back at
      in
      let tag = String.sub lower tag_start (at - tag_start) in
      let has_src =
        let rec scan i =
          i + 4 <= String.length tag
          && (String.sub tag i 4 = "src=" || scan (i + 1))
        in
        scan 0
      in
      if has_src then None
      else
        match String.index_from_opt html at '>' with
        | None -> None
        | Some gt -> (
            let close = "</script" in
            let rec find_close i =
              if i + String.length close > String.length lower then None
              else if String.sub lower i (String.length close) = close
              then Some i
              else find_close (i + 1)
            in
            match find_close (gt + 1) with
            | None -> None
            | Some stop -> Some (String.sub html (gt + 1) (stop - gt - 1))))

(* etagFor: quoted first 16 chars of base64url(sha256(file)),
   "-br" suffix for the brotli variant. [digest_hex] is the
   sha256 hex of the served bytes. *)
let web_etag ~digest_hex ~brotli =
  let byte i =
    int_of_string ("0x" ^ String.sub digest_hex (i * 2) 2)
  in
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  in
  let buf = Buffer.create 44 in
  let groups = String.length digest_hex / 6 in
  for g = 0 to groups - 1 do
    let a = byte (g * 3) and b = byte ((g * 3) + 1) and c = byte ((g * 3) + 2) in
    Buffer.add_char buf alphabet.[a lsr 2];
    Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
    Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
    Buffer.add_char buf alphabet.[c land 63]
  done;
  let digest = Buffer.contents buf in
  "\""
  ^ String.sub digest 0 (min 16 (String.length digest))
  ^ (if brotli then "-br" else "")
  ^ "\""

(* matchesIfNoneMatch: * or any quoted tag, weak prefix ignored. *)
let if_none_match_matches header etag =
  match header with
  | None -> false
  | Some header ->
      let trimmed = String.trim header in
      if trimmed = "*" then true
      else
        let strip_weak tag =
          if String.length tag >= 2 && String.sub tag 0 2 = "W/" then
            String.sub tag 2 (String.length tag - 2)
          else tag
        in
        let target = strip_weak etag in
        let rec scan i =
          if i >= String.length trimmed then false
          else if trimmed.[i] = '"' then
            match String.index_from_opt trimmed (i + 1) '"' with
            | None -> false
            | Some stop ->
                let tag = String.sub trimmed i (stop - i + 1) in
                strip_weak tag = target || scan (stop + 1)
          else scan (i + 1)
        in
        scan 0

(* acceptsBrotli: a br entry whose q is not zero. *)
let accepts_brotli header =
  match header with
  | None -> false
  | Some header ->
      List.exists
        (fun entry ->
          match
            List.map
              (fun part -> String.lowercase_ascii (String.trim part))
              (String.split_on_char ';' entry)
          with
          | "br" :: params ->
              not
                (List.exists
                   (fun param ->
                     String.length param >= 3
                     && String.sub param 0 2 = "q="
                     && (let q =
                           String.sub param 2 (String.length param - 2)
                         in
                         q = "0"
                         || (String.length q > 2
                            && String.sub q 0 2 = "0."
                            && String.for_all (fun c -> c = '0')
                                 (String.sub q 2 (String.length q - 2)))))
                   params)
          | _ -> false)
        (String.split_on_char ',' header)
