(* SSE framing aligned with opencode packages/ai/src/route/framing.ts:
   Framing.sse / sseWithDone / sseEvents. UTF-8 text in, [data:] payload
   of each non-empty event out. Empty events, [data: null] proxy flushes
   and [data: : keepalive] are dropped. [[DONE]] is dropped by default,
   retained with [include_done], and retained for named events other
   than [message] when an event filter is set. Retry control events are
   ignored. *)

type parser = {
  include_done : bool;
  events : string list option;
  mutable buffer : string;
  mutable data_lines : string list;
  mutable event_name : string;
}

let create ?(include_done = false) ?events () =
  { include_done; events; buffer = ""; data_lines = []; event_name = "message" }

let dispatch parser out =
  let data = String.concat "\n" (List.rev parser.data_lines) in
  let name = parser.event_name in
  parser.data_lines <- [];
  parser.event_name <- "message";
  let name_ok =
    match parser.events with
    | None -> true
    | Some names -> List.mem name names
  in
  if
    name_ok && data <> "" && data <> "null" && data <> ": keepalive"
    && (data <> "[DONE]" || parser.include_done
        || (parser.events <> None && name <> "message"))
  then out := data :: !out

let handle_line parser out line =
  let line =
    if String.length line > 0 && line.[String.length line - 1] = '\r' then
      String.sub line 0 (String.length line - 1)
    else line
  in
  if line = "" then dispatch parser out
  else if line.[0] = ':' then () (* comment / keepalive *)
  else
    match String.index_opt line ':' with
    | None ->
        (* field name only, empty value *)
        if line = "data" then parser.data_lines <- "" :: parser.data_lines
    | Some i ->
        let field = String.sub line 0 i in
        let value =
          let rest =
            String.sub line (i + 1) (String.length line - i - 1)
          in
          if String.length rest > 0 && rest.[0] = ' ' then
            String.sub rest 1 (String.length rest - 1)
          else rest
        in
        (match field with
         | "data" -> parser.data_lines <- value :: parser.data_lines
         | "event" -> parser.event_name <- value
         | _ -> ())

(* Feed one chunk of the response body; returns completed [data:]
   payloads in order. Chunks may split anywhere, including inside a
   line or between the two newlines that end an event. *)
let feed parser chunk =
  parser.buffer <- parser.buffer ^ chunk;
  let out = ref [] in
  let rec lines () =
    match String.index_opt parser.buffer '\n' with
    | None -> ()
    | Some i ->
        let line = String.sub parser.buffer 0 i in
        parser.buffer <-
          String.sub parser.buffer (i + 1)
            (String.length parser.buffer - i - 1);
        handle_line parser out line;
        lines ()
  in
  lines ();
  List.rev !out

(* End of body: a trailing event without the final blank line is still
   dispatched, matching the SSE decoder flushing on close. *)
let finish parser =
  let out = ref [] in
  if parser.buffer <> "" then begin
    let line = parser.buffer in
    parser.buffer <- "";
    handle_line parser out line
  end;
  dispatch parser out;
  List.rev !out

let parse_all ?include_done ?events body =
  let parser = create ?include_done ?events () in
  feed parser body @ finish parser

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

  let parse_opt input = try Some (parse input) with Error _ -> None
end
