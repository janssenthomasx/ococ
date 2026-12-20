(* Fake resident sqrequest host for the pool differential.
   Behavior keyed by URL markers; logs received frames to
   $PT_HOST_LOG. *)
let log_path = Sys.getenv_opt "PT_HOST_LOG"

let log_frame text =
  match log_path with
  | Some path ->
      let oc = open_out_gen [ Open_append; Open_creat ] 0o600 path in
      output_string oc text;
      output_char oc '\n';
      close_out oc
  | None -> ()

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let write_all text =
  let rec go pos =
    if pos < String.length text then
      go (pos + Unix.write_substring Unix.stdout text pos (String.length text - pos))
  in
  go 0

let field_int line name =
  let needle = "\"" ^ name ^ "\":" in
  let n = String.length needle in
  let rec find i =
    if i + n > String.length line then 0
    else if String.sub line i n = needle then begin
      let j = ref (i + n) in
      while !j < String.length line && line.[!j] = ' ' do incr j done;
      let start = !j in
      while !j < String.length line && line.[!j] >= '0' && line.[!j] <= '9' do incr j done;
      int_of_string_opt (String.sub line start (!j - start)) |> Option.value ~default:0
    end
    else find (i + 1)
  in
  find 0

let inbuf = ref ""
let inpos = ref 0

let refill () =
  let chunk = Bytes.create 4096 in
  match Unix.read Unix.stdin chunk 0 (Bytes.length chunk) with
  | 0 -> false
  | n ->
      inbuf :=
        String.sub !inbuf !inpos (String.length !inbuf - !inpos)
        ^ Bytes.sub_string chunk 0 n;
      inpos := 0;
      true

let read_line () =
  let rec go () =
    match String.index_from_opt !inbuf !inpos '\n' with
    | Some i ->
        let line = String.sub !inbuf !inpos (i - !inpos) in
        inpos := i + 1;
        line
    | None -> if refill () then go () else raise End_of_file
  in
  go ()

let read_exact n =
  let out = Buffer.create n in
  let rec go () =
    if Buffer.length out >= n then Buffer.contents out
    else
      let available = String.length !inbuf - !inpos in
      if available > 0 then begin
        let take = min available (n - Buffer.length out) in
        Buffer.add_substring out !inbuf !inpos take;
        inpos := !inpos + take;
        go ()
      end
      else if refill () then go ()
      else raise End_of_file
  in
  go ()

let emit_head id status headers =
  write_all
    (Printf.sprintf "{\"id\":%d,\"type\":\"head\",\"status\":%d,\"headers\":[%s]}\n"
       id status headers)

let emit_chunk id payload =
  write_all (Printf.sprintf "{\"id\":%d,\"type\":\"chunk\",\"len\":%d}\n" id (String.length payload));
  write_all payload

let emit_end id = write_all (Printf.sprintf "{\"id\":%d,\"type\":\"end\"}\n" id)

let rec loop () =
  match read_line () with
  | exception End_of_file -> ()
  | line ->
      log_frame line;
      if contains line "\"cancel\":true" then begin
        let id = field_int line "id" in
        emit_end id;
        loop ()
      end
      else begin
        let id = field_int line "id" in
        let body_len = field_int line "body_len" in
        let body = if body_len > 0 then read_exact body_len else "" in
        log_frame ("body:" ^ body);
        if contains line "die-pre-head" then begin
          output_string stderr "boom-tail";
          flush stderr;
          exit 3
        end
        else if contains line "bad-frame" then begin
          write_all "not json\n";
          exit 3
        end
        else if contains line "fetch-error" then begin
          write_all
            (Printf.sprintf
               "{\"id\":%d,\"type\":\"error\",\"message\":\"fetch boom\",\"code\":\"E_FETCH\"}\n"
               id);
          loop ()
        end
        else if contains line "die-after-head" then begin
          emit_head id 200 "[\"content-type\",\"text/event-stream\"]";
          emit_chunk id "data: x\n\n";
          output_string stderr "after-head-tail";
          flush stderr;
          exit 3
        end
        else if contains line "hold" then begin
          emit_head id 200 "[\"content-type\",\"text/event-stream\"]";
          emit_chunk id "data: hold\n\n";
          loop ()
        end
        else if contains line "big" then begin
          emit_head id 200 "[\"content-type\",\"text/plain\"]";
          emit_chunk id (String.make (3 * 1024 * 1024) 'a');
          emit_chunk id (String.make (3 * 1024 * 1024) 'b');
          emit_chunk id (String.make (3 * 1024 * 1024) 'c');
          emit_end id;
          loop ()
        end
        else if contains line "status429" then begin
          emit_head id 429 "[\"content-type\",\"application/json\"],[\"retry-after\",\"2\"]";
          emit_chunk id "{\"error\":{\"message\":\"slow down\",\"code\":\"rate_limit_exceeded\"}}";
          emit_end id;
          loop ()
        end
        else begin
          emit_head id 200 "[\"content-type\",\"text/event-stream\"],[\"x-test\",\"1\"]";
          emit_chunk id "data: hello\n\n";
          emit_chunk id "data: [DONE]\n\n";
          emit_end id;
          loop ()
        end
      end

let compat () =
  let meta = read_line () in
  log_frame ("compat-meta:" ^ meta);
  let buf = Buffer.create 256 in
  (try
     while true do
       Buffer.add_string buf (read_line ());
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  let body = Buffer.contents buf in
  let body =
    if String.length body > 0 && body.[String.length body - 1] = '\n' then
      String.sub body 0 (String.length body - 1)
    else body
  in
  log_frame ("compat-body:" ^ body);
  (match Sys.getenv_opt "PT_RESP_FILE" with
   | Some path ->
       let ic = open_in_bin path in
       let len = in_channel_length ic in
       write_all (really_input_string ic len);
       close_in ic
   | None -> ());
  exit (int_of_string_opt (Sys.getenv_opt "PT_EXIT" |> Option.value ~default:"0") |> Option.value ~default:0)

let () =
  if Array.length Sys.argv > 1 && Sys.argv.(1) = "--curl-compat" then compat ()
  else loop ()
