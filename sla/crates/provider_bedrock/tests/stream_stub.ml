(* Mirror stub for lib/stream.ml: the Json module verbatim
   (provider_mistral uses Stream.Json.parse_opt only). *)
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
