(* SSE framing aligned with opencode packages/ai/src/route/framing.ts
   (Framing.sse / sseWithDone / sseEvents over Effect's
   effect/encoding/Sse makeParser, i.e. the WHATWG event-stream
   parsing algorithm) plus the route/client.ts takeUntil terminal
   stop. UTF-8 text in, [data:] payload of each non-empty event out.
   Empty events, [data: null] proxy flushes and [data: : keepalive]
   are dropped. [[DONE]] is dropped by default, retained with
   [include_done], and retained for named events other than
   [message] when an event filter is set. Retry control events are
   ignored.

   Line splitting recognizes CR, LF and CRLF; a CR at the very end
   of a chunk is held back because the next chunk may start with
   the LF half of a CRLF. At EOF an incomplete event (no final
   blank line) is discarded, never flushed: the original framing
   only feeds the decoder and never ends it, so a trailing event
   without its blank line is not dispatched.

   Terminal stop: after an emitted payload satisfies the parser's
   terminal predicate, the parser is [stopped] and emits nothing
   further, including frames later in the same chunk. Callers that
   know their protocol pass [~terminal] (the original predicates
   live in the protocol modules; route/client.ts applies them with
   Stream.takeUntil). Without one, [default_terminal] sniffs the
   payload for the terminal shapes of the protocols that define
   one, so the whole-body [parse_sse] helpers built on [parse_all]
   truncate after the terminal frame exactly like the live
   takeUntil pipeline. That sniffing is a layering deviation from
   the original (framing there is protocol-blind); the predicates
   themselves are copied 1:1.

   Deviation for RSS (the original has no cap): a single line, and
   the accumulated [data:] bytes of one event, are capped at
   [max_line_bytes]; exceeding either raises [Framing_error]
   instead of buffering without bound. *)
(* Minimal JSON decoder producing Message.json, for decoding one SSE
   data payload into a stream event. Numbers keep int when integral. *)
module Json = struct
  exception Error of string

  let parse input =
    let pos = ref 0 in
    let len = String.length input in
    let peek () = if !pos < len then Some input.[!pos] else None in
    let bump () = incr pos in
    let skip_ws () =
      while
        !pos < len
        && (input.[!pos] = ' ' || input.[!pos] = '\t'
            || input.[!pos] = '\n' || input.[!pos] = '\r')
      do
        bump ()
      done
    in
    let expect c =
      skip_ws ();
      match peek () with
      | Some x when x = c -> bump ()
      | _ -> raise (Error (Printf.sprintf "expected %c" c))
    in
    let rec value () : Message.json =
      skip_ws ();
      match peek () with
      | Some '{' ->
          bump ();
          skip_ws ();
          if peek () = Some '}' then begin
            bump ();
            Message.Object []
          end
          else begin
            let rec members acc =
              let key =
                match value () with
                | Message.String s -> s
                | _ -> raise (Error "object key must be a string")
              in
              expect ':';
              let v = value () in
              skip_ws ();
              match peek () with
              | Some ',' ->
                  bump ();
                  members ((key, v) :: acc)
              | Some '}' ->
                  bump ();
                  Message.Object (List.rev ((key, v) :: acc))
              | _ -> raise (Error "expected , or } in object")
            in
            members []
          end
      | Some '[' ->
          bump ();
          skip_ws ();
          if peek () = Some ']' then begin
            bump ();
            Message.Array []
          end
          else begin
            let rec items acc =
              let v = value () in
              skip_ws ();
              match peek () with
              | Some ',' ->
                  bump ();
                  items (v :: acc)
              | Some ']' ->
                  bump ();
                  Message.Array (List.rev (v :: acc))
              | _ -> raise (Error "expected , or ] in array")
            in
            items []
          end
      | Some '"' -> Message.String (string ())
      | Some 't' -> literal "true" (Message.Bool true)
      | Some 'f' -> literal "false" (Message.Bool false)
      | Some 'n' -> literal "null" Message.Null
      | Some ('-' | '0' .. '9') -> number ()
      | _ -> raise (Error "unexpected character")
    and literal word result =
      let n = String.length word in
      if !pos + n <= len && String.sub input !pos n = word then begin
        pos := !pos + n;
        result
      end
      else raise (Error ("expected " ^ word))
    and string () =
      bump ();
      let buf = Buffer.create 32 in
      let rec go () =
        match peek () with
        | None -> raise (Error "unterminated string")
        | Some '"' ->
            bump ();
            Buffer.contents buf
        | Some '\\' ->
            bump ();
            (match peek () with
             | Some '"' -> Buffer.add_char buf '"'
             | Some '\\' -> Buffer.add_char buf '\\'
             | Some '/' -> Buffer.add_char buf '/'
             | Some 'b' -> Buffer.add_char buf '\b'
             | Some 'f' -> Buffer.add_char buf '\012'
             | Some 'n' -> Buffer.add_char buf '\n'
             | Some 'r' -> Buffer.add_char buf '\r'
             | Some 't' -> Buffer.add_char buf '\t'
             | Some 'u' ->
                 if !pos + 4 < len then begin
                   let hex = String.sub input (!pos + 1) 4 in
                   let code = int_of_string ("0x" ^ hex) in
                   pos := !pos + 4;
                   (* Surrogate pairs combine into one code point;
                      a lone surrogate is U+FFFD. Encoding each
                      half as 3-byte CESU is malformed UTF-8 and
                      crashed the TUI renderer. *)
                   let code =
                     if code >= 0xd800 && code <= 0xdbff then
                       if
                         !pos + 6 < len
                         && input.[!pos + 1] = '\\'
                         && input.[!pos + 2] = 'u'
                       then begin
                         let low =
                           int_of_string
                             ("0x" ^ String.sub input (!pos + 3) 4)
                         in
                         if low >= 0xdc00 && low <= 0xdfff then begin
                           pos := !pos + 6;
                           0x10000 + ((code - 0xd800) lsl 10)
                           + (low - 0xdc00)
                         end
                         else 0xfffd
                       end
                       else 0xfffd
                     else if code >= 0xdc00 && code <= 0xdfff then 0xfffd
                     else code
                   in
                   if code < 0x80 then Buffer.add_char buf (Char.chr code)
                   else if code < 0x800 then begin
                     Buffer.add_char buf
                       (Char.chr (0xc0 lor (code lsr 6)));
                     Buffer.add_char buf
                       (Char.chr (0x80 lor (code land 0x3f)))
                   end
                   else if code < 0x10000 then begin
                     Buffer.add_char buf
                       (Char.chr (0xe0 lor (code lsr 12)));
                     Buffer.add_char buf
                       (Char.chr (0x80 lor ((code lsr 6) land 0x3f)));
                     Buffer.add_char buf
                       (Char.chr (0x80 lor (code land 0x3f)))
                   end
                   else begin
                     Buffer.add_char buf
                       (Char.chr (0xf0 lor (code lsr 18)));
                     Buffer.add_char buf
                       (Char.chr (0x80 lor ((code lsr 12) land 0x3f)));
                     Buffer.add_char buf
                       (Char.chr (0x80 lor ((code lsr 6) land 0x3f)));
                     Buffer.add_char buf
                       (Char.chr (0x80 lor (code land 0x3f)))
                   end
                 end
                 else raise (Error "bad unicode escape")
             | _ -> raise (Error "bad escape"));
            bump ();
            go ()
        | Some c ->
            Buffer.add_char buf c;
            bump ();
            go ()
      in
      go ()
    and number () =
      let start = !pos in
      while
        !pos < len
        &&
        (match input.[!pos] with
         | '0' .. '9' | '-' | '+' | '.' | 'e' | 'E' -> true
         | _ -> false)
      do
        bump ()
      done;
      let text = String.sub input start (!pos - start) in
      match int_of_string_opt text with
      | Some i -> Message.Int i
      | None -> (
          match float_of_string_opt text with
          | Some f -> Message.Float f
          | None -> raise (Error ("bad number " ^ text)))
    in
    let result = value () in
    skip_ws ();
    if !pos <> len then raise (Error "trailing characters");
    result

  (* int_of_string on a bad \u escape raises Failure, Char.chr /
   String.sub bounds raise Invalid_argument: a malformed payload
   is a parse failure, never an escaping exception (terminal
   predicates and error-body sniffing call this on raw frames). *)
  let parse_opt input =
    try Some (parse input)
    with Error _ | Failure _ | Invalid_argument _ -> None
end

(* --- terminal predicates (protocol stream.terminal in the
   original; payloads here are still raw [data:] strings, so the
   JSON ones decode the payload the way route/client.ts decodes
   the frame before takeUntil tests it) --- *)

let done_terminal payload = payload = "[DONE]"

(* Cheap pre-filter so the JSON decode only runs on payloads that
   mention a terminal literal at all; most delta frames do not.
   One scan: every candidate literal starts with a quote. *)
let mentions_quoted payload literals =
  let n = String.length payload in
  let matches_at i literal =
    let m = String.length literal in
    i + m <= n
    &&
    let rec go j = j = m || (payload.[i + j] = literal.[j] && go (j + 1)) in
    go 0
  in
  let rec scan i =
    match String.index_from_opt payload i '"' with
    | None -> false
    | Some i -> List.exists (matches_at i) literals || scan (i + 1)
  in
  scan 0

let json_string_field name json =
  match json with
  | Message.Object fields -> (
      match List.assoc_opt name fields with
      | Some (Message.String value) -> Some value
      | _ -> None)
  | _ -> None

(* open-responses.ts TERMINAL_TYPES; meta-responses and the
   responses checkpoint/hosted-tools routes reuse it. *)
let responses_terminal_types =
  [ "error"; "response.completed"; "response.incomplete"; "response.failed" ]

let responses_terminal payload =
  mentions_quoted payload
    [
      "\"error\"";
      "\"response.completed\"";
      "\"response.incomplete\"";
      "\"response.failed\"";
    ]
  &&
  match Json.parse_opt payload with
  | Some json -> (
      match json_string_field "type" json with
      | Some type_ -> List.mem type_ responses_terminal_types
      | None -> false)
  | None -> false

(* cohere-chat.ts: terminal is the message-end event. *)
let cohere_terminal payload =
  mentions_quoted payload [ "\"message-end\"" ]
  &&
  match Json.parse_opt payload with
  | Some json -> json_string_field "type" json = Some "message-end"
  | None -> false

(* google-interactions.ts: interaction.completed is terminal
   unless the interaction asks for a continuation hop, in which
   case the transport resends and later frames still count. *)
let google_interactions_terminal payload =
  mentions_quoted payload [ "\"interaction.completed\"" ]
  &&
  match Json.parse_opt payload with
  | Some json ->
      json_string_field "event_type" json = Some "interaction.completed"
      &&
      let status =
        match json with
        | Message.Object fields -> (
            match List.assoc_opt "interaction" fields with
            | Some interaction -> json_string_field "status" interaction
            | None -> None)
        | _ -> None
      in
      status <> Some "requires_continuation"
  | None -> false

(* openai-chat.ts / venice-chat.ts / mistral-chat.ts terminate on
   the [DONE] sentinel (retained by sseWithDone framing). The
   union below is what an unconfigured parser applies; see the
   layering note at the top of the file. *)
let default_terminal payload =
  done_terminal payload
  || (mentions_quoted payload
        [
          "\"error\"";
          "\"response.completed\"";
          "\"response.incomplete\"";
          "\"response.failed\"";
          "\"message-end\"";
          "\"interaction.completed\"";
        ]
      &&
      match Json.parse_opt payload with
      | Some json ->
          (match json_string_field "type" json with
           | Some type_ ->
               List.mem type_ responses_terminal_types
               || type_ = "message-end"
           | None -> false)
          || (json_string_field "event_type" json
              = Some "interaction.completed"
              &&
              let status =
                match json with
                | Message.Object fields -> (
                    match List.assoc_opt "interaction" fields with
                    | Some interaction ->
                        json_string_field "status" interaction
                    | None -> None)
                | _ -> None
              in
              status <> Some "requires_continuation")
      | None -> false)

(* Protocols with no terminal predicate in the original
   (anthropic-messages, gemini): pass this to disable the default
   sniffing and consume until EOF like the original. *)
let never_terminal _payload = false

(* --- SSE parser --- *)

exception Framing_error of string

(* Deviation (RSS): see the header note. 64MiB is far above any
   legitimate single SSE line (a response.completed snapshot with
   large tool output included) and far below the 1G RSS ceiling. *)
let max_line_bytes = 64 * 1024 * 1024

type parser = {
  include_done : bool;
  events : string list option;
  terminal : (string -> bool) option;
  (* Unprocessed bytes live in [buf] from [offset]; [scan] is where
     the terminator search resumes, so a partial line fed byte by
     byte is scanned once overall, not once per chunk. Consumed
     prefix is dropped by compaction in [feed], keeping the whole
     framing linear instead of the old string-concat O(n^2). *)
  buf : Buffer.t;
  mutable offset : int;
  mutable scan : int;
  mutable data_lines : string list;
  mutable data_bytes : int;
  mutable event_name : string;
  mutable stopped : bool;
  (* A leading UTF-8 BOM is stripped by the original's
     Stream.decodeText (TextDecoder); it may split across chunks,
     so undecided prefix bytes are held in [held]. *)
  mutable bom_checked : bool;
  mutable held : string;
}

let create ?(include_done = false) ?events ?terminal () =
  {
    include_done;
    events;
    terminal;
    buf = Buffer.create 4096;
    offset = 0;
    scan = 0;
    data_lines = [];
    data_bytes = 0;
    event_name = "message";
    stopped = false;
    bom_checked = false;
    held = "";
  }

(* True once a terminal payload has been emitted; the caller
   should stop pulling the upstream (takeUntil). *)
let stopped parser = parser.stopped

let dispatch parser out =
  let lines = parser.data_lines in
  let name = parser.event_name in
  parser.data_lines <- [];
  parser.data_bytes <- 0;
  parser.event_name <- "message";
  (* WHATWG dispatch: an empty data buffer dispatches nothing
     (but still resets the event type buffer, above). *)
  if lines <> [] then begin
    let data = String.concat "\n" (List.rev lines) in
    let name_ok =
      match parser.events with
      | None -> true
      | Some names -> List.mem name names
    in
    if
      name_ok && data <> "" && data <> "null" && data <> ": keepalive"
      && (data <> "[DONE]" || parser.include_done
          || (parser.events <> None && name <> "message"))
    then begin
      out := data :: !out;
      let terminal =
        match parser.terminal with
        | Some predicate -> predicate data
        | None -> default_terminal data
      in
      if terminal then parser.stopped <- true
    end
  end

let add_data parser value =
  parser.data_bytes <- parser.data_bytes + String.length value + 1;
  if parser.data_bytes > max_line_bytes then
    raise
      (Framing_error
         (Printf.sprintf "SSE event exceeds %d bytes" max_line_bytes));
  parser.data_lines <- value :: parser.data_lines

let handle_line parser out line =
  if line = "" then dispatch parser out
  else if line.[0] = ':' then () (* comment / keepalive *)
  else
    match String.index_opt line ':' with
    | None ->
        (* Field name only, empty value (WHATWG). *)
        if line = "data" then add_data parser ""
        else if line = "event" then parser.event_name <- ""
    | Some i ->
        let field = String.sub line 0 i in
        let value =
          let rest = String.sub line (i + 1) (String.length line - i - 1) in
          if String.length rest > 0 && rest.[0] = ' ' then
            String.sub rest 1 (String.length rest - 1)
          else rest
        in
        (match field with
         | "data" -> add_data parser value
         | "event" -> parser.event_name <- value
         | _ -> ())

let bom = "\xef\xbb\xbf"

let strip_bom parser chunk =
  if parser.bom_checked then chunk
  else begin
    let text = parser.held ^ chunk in
    parser.held <- "";
    let n = String.length text in
    if n < 3 && String.sub bom 0 n = text then begin
      (* Possible BOM prefix; wait for the rest before deciding. *)
      parser.held <- text;
      ""
    end
    else begin
      parser.bom_checked <- true;
      if n >= 3 && String.sub text 0 3 = bom then
        String.sub text 3 (n - 3)
      else text
    end
  end

(* Feed one chunk of the response body; returns completed [data:]
   payloads in order. Chunks may split anywhere, including inside
   a line, between CR and LF, or between the two newlines that
   end an event. Once [stopped], later chunks are discarded
   without buffering. Raises [Framing_error] past the size cap. *)
let feed parser chunk =
  if parser.stopped then []
  else
    let chunk = strip_bom parser chunk in
    if chunk = "" then []
    else begin
      Buffer.add_string parser.buf chunk;
      let out = ref [] in
      let length = Buffer.length parser.buf in
      let check_line line_length =
        if line_length > max_line_bytes then
          raise
            (Framing_error
               (Printf.sprintf "SSE line exceeds %d bytes" max_line_bytes))
      in
      (* Terminator search runs over a copy of the unscanned tail
         (the new chunk, plus a held CR) so it can use the C-speed
         String.index_from_opt instead of per-byte Buffer.nth;
         positions in [tail] are buffer positions minus [base].
         The partial line before [base] was already scanned by
         earlier feeds and is never rescanned. *)
      let base = parser.scan in
      let tail = Buffer.sub parser.buf base (length - base) in
      let tail_length = String.length tail in
      (* Cached next CR/LF positions, refreshed only once [pos]
         passes them, so each search scans the tail once overall
         instead of once per line. *)
      let next_cr = ref (String.index_from_opt tail 0 '\r') in
      let next_lf = ref (String.index_from_opt tail 0 '\n') in
      let rec loop pos =
        if parser.stopped then begin
          (* Terminal frame reached: ignore the rest of this chunk
             and drop the buffered remainder. *)
          Buffer.clear parser.buf;
          parser.offset <- 0;
          parser.scan <- 0
        end
        else begin
          (match !next_cr with
           | Some i when i < pos ->
               next_cr := String.index_from_opt tail pos '\r'
           | _ -> ());
          (match !next_lf with
           | Some i when i < pos ->
               next_lf := String.index_from_opt tail pos '\n'
           | _ -> ());
          let terminator =
            match (!next_cr, !next_lf) with
            | None, None -> None
            | Some i, None -> Some i
            | None, Some i -> Some i
            | Some i, Some j -> Some (min i j)
          in
          match terminator with
          | Some i when tail.[i] = '\r' && i + 1 = tail_length ->
              (* Held trailing CR: the next chunk may start with
                 the LF half of a CRLF. Resume at the CR. *)
              parser.scan <- base + i;
              check_line (base + i - parser.offset)
          | Some i ->
              let terminator_length =
                if tail.[i] = '\r' && tail.[i + 1] = '\n' then 2 else 1
              in
              let line_end = base + i in
              check_line (line_end - parser.offset);
              let line =
                Buffer.sub parser.buf parser.offset
                  (line_end - parser.offset)
              in
              parser.offset <- line_end + terminator_length;
              parser.scan <- parser.offset;
              handle_line parser out line;
              loop (i + terminator_length)
          | None ->
              (* Partial line: resume the search at the next chunk. *)
              parser.scan <- length;
              check_line (length - parser.offset)
        end
      in
      loop 0;
      (* Compaction: drop the consumed prefix once it is at least
         half the buffer, so total copying stays linear. *)
      let remaining = Buffer.length parser.buf - parser.offset in
      if remaining = 0 then begin
        Buffer.clear parser.buf;
        parser.offset <- 0;
        parser.scan <- 0
      end
      else if parser.offset >= 65536 && parser.offset >= remaining then begin
        let rest = Buffer.sub parser.buf parser.offset remaining in
        Buffer.clear parser.buf;
        Buffer.add_string parser.buf rest;
        parser.scan <- parser.scan - parser.offset;
        parser.offset <- 0
      end;
      List.rev !out
    end

(* End of body: WHATWG discards any pending data. An event whose
   final blank line never arrived (or whose last line ends in a
   held CR) is not dispatched, matching the original framing,
   which feeds the decoder and never flushes it. Always returns
   []; the parser is left clean rather than poisoned, so the
   [feed parser body @ finish parser] idiom stays correct under
   either evaluation order. *)
let finish parser =
  parser.held <- "";
  parser.bom_checked <- false;
  Buffer.clear parser.buf;
  parser.offset <- 0;
  parser.scan <- 0;
  parser.data_lines <- [];
  parser.data_bytes <- 0;
  parser.event_name <- "message";
  []

let parse_all ?include_done ?events ?terminal body =
  let parser = create ?include_done ?events ?terminal () in
  let payloads = feed parser body in
  ignore (finish parser);
  payloads

(* Whole-body callers settle a framing failure as their
   invalid-output error instead of letting Framing_error escape
   the result channel (the streaming send_sse path already does). *)
let parse_all_result ?include_done ?events ?terminal body =
  try Ok (parse_all ?include_done ?events ?terminal body)
  with Framing_error message -> Error message
