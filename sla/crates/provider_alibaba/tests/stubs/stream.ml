(* Mirror stub for lib/stream.ml: SSE framing (parse_all) and
   the payload JSON decoder (Json.parse_opt), reduced to the
   surface provider_alibaba reaches. Framing rules mirrored
   from the real module header: data: payload of each
   non-empty event, [data: null] and keepalive dropped,
   [DONE] dropped unless include_done, an incomplete final
   event (no blank line) discarded. Not mirrored: terminal
   truncation sniffing, retry/event-name filtering, the
   max_line_bytes cap (a literal FRAME-ERROR line raises
   Framing_error so Alibaba's catch arm is exercised).
   Json.parse_opt is a strict recursive-descent decoder:
   int when integral and in range, float otherwise; string
   escapes incl. \uXXXX with surrogate pairing / U+FFFD for
   lone surrogates, as in the real decoder. The SLA side
   mirrors both in provider_alibaba.sla (pa_stream_ helpers). *)

exception Framing_error of string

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
      | _ -> raise (Error "expected")
    in
    let hex4 () =
      if !pos + 4 >= len then raise (Error "bad unicode escape");
      let code = ref 0 in
      for i = 1 to 4 do
        let c = input.[!pos + i] in
        let d =
          match c with
          | '0' .. '9' -> Char.code c - Char.code '0'
          | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
          | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
          | _ -> raise (Error "bad unicode escape")
        in
        code := (!code lsl 4) lor d
      done;
      pos := !pos + 4;
      !code
    in
    let add_utf8 buf code =
      if code < 0x80 then Buffer.add_char buf (Char.chr code)
      else if code < 0x800 then begin
        Buffer.add_char buf (Char.chr (0xc0 lor (code lsr 6)));
        Buffer.add_char buf (Char.chr (0x80 lor (code land 0x3f)))
      end
      else if code < 0x10000 then begin
        Buffer.add_char buf (Char.chr (0xe0 lor (code lsr 12)));
        Buffer.add_char buf (Char.chr (0x80 lor ((code lsr 6) land 0x3f)));
        Buffer.add_char buf (Char.chr (0x80 lor (code land 0x3f)))
      end
      else begin
        Buffer.add_char buf (Char.chr (0xf0 lor (code lsr 18)));
        Buffer.add_char buf (Char.chr (0x80 lor ((code lsr 12) land 0x3f)));
        Buffer.add_char buf (Char.chr (0x80 lor ((code lsr 6) land 0x3f)));
        Buffer.add_char buf (Char.chr (0x80 lor (code land 0x3f)))
      end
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
                | _ -> raise (Error "object key")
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
              | _ -> raise (Error "object sep")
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
              | _ -> raise (Error "array sep")
            in
            items []
          end
      | Some '"' -> Message.String (string ())
      | Some 't' -> literal "true" (Message.Bool true)
      | Some 'f' -> literal "false" (Message.Bool false)
      | Some 'n' -> literal "null" Message.Null
      | Some ('-' | '0' .. '9') -> number ()
      | _ -> raise (Error "unexpected")
    and literal word result =
      let n = String.length word in
      if !pos + n <= len && String.sub input !pos n = word then begin
        pos := !pos + n;
        result
      end
      else raise (Error "literal")
    and string () =
      bump ();
      let buf = Buffer.create 32 in
      let rec go () =
        match peek () with
        | None -> raise (Error "unterminated")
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
                 let code = hex4 () in
                 let code =
                   if code >= 0xd800 && code <= 0xdbff then
                     if
                       !pos + 6 < len
                       && input.[!pos + 1] = '\\'
                       && input.[!pos + 2] = 'u'
                     then begin
                       bump ();
                       bump ();
                       let low = hex4 () in
                       if low >= 0xdc00 && low <= 0xdfff then
                         0x10000 + ((code - 0xd800) lsl 10) + (low - 0xdc00)
                       else 0xfffd
                     end
                     else 0xfffd
                   else if code >= 0xdc00 && code <= 0xdfff then 0xfffd
                   else code
                 in
                 add_utf8 buf code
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
          | None -> raise (Error "bad number"))
    in
    let result = value () in
    skip_ws ();
    if !pos <> len then raise (Error "trailing");
    result

  let parse_opt input = try Some (parse input) with Error _ -> None
end

let parse_all ?(include_done = false) body =
  let payloads = ref [] in
  let data = ref [] in
  let flush () =
    if !data <> [] then begin
      let payload = String.concat "\n" (List.rev !data) in
      if
        payload <> "null" && payload <> ": keepalive"
        && (include_done || payload <> "[DONE]")
      then payloads := payload :: !payloads
    end;
    data := []
  in
  List.iter
    (fun raw_line ->
      let line =
        let n = String.length raw_line in
        if n > 0 && raw_line.[n - 1] = '\r' then String.sub raw_line 0 (n - 1)
        else raw_line
      in
      if line = "FRAME-ERROR" then
        raise (Framing_error "stub framing error")
      else if line = "" then flush ()
      else if String.length line >= 5 && String.sub line 0 5 = "data:" then begin
        let rest = String.sub line 5 (String.length line - 5) in
        let rest =
          if String.length rest > 0 && rest.[0] = ' ' then
            String.sub rest 1 (String.length rest - 1)
          else rest
        in
        data := rest :: !data
      end)
    (String.split_on_char '\n' body);
  (* Incomplete final event discarded: no flush at EOF. *)
  List.rev !payloads
