(* Oracle dependency copy: lib/ai_core.ml is 3060 lines with
   heavy module dependencies; media_lowering.ml uses only
   Ai_core.Media (source/asset, bytes/base64/url/ref_,
   parse_data_url/from_tool_file, base64_encode, inline) and
   Ai_core.Content_part. Those are copied verbatim from
   lib/ai_core.ml lines 1542-1836 (Media, through [inline];
   the JSON source codecs and kind/expires helpers after it
   are not exercised) and 1940-1950 (Content_part), with the
   module [end] restored. *)

module Media = struct
  type source =
    | Bytes of { data : string; media_type : string }
    | Base64 of { data : string; media_type : string }
    | Url of { url : string; media_type : string option; expires_at : float option }
    | Ref of { provider : string; id : string; media_type : string option }

  type asset = { source : source; media_type : string }

  exception Invalid of string

  let invalid message = raise (Invalid message)

  let starts_with bytes prefix =
    let n = String.length prefix in
    String.length bytes >= n && String.sub bytes 0 n = prefix

  let ascii bytes start len =
    if String.length bytes >= start + len then Some (String.sub bytes start len)
    else None

  (* ai/src/utils/media-type.ts, shared with core Mime. *)
  let detect_media_type bytes = Mime.detect_media_type bytes

  let file_media_type bytes path = Mime.file_media_type bytes path

  let media_type_extension media_type = Mime.media_type_extension media_type

  let kind_of media_type =
    let lower = String.lowercase_ascii media_type in
    let has prefix = starts_with lower prefix in
    if has "image/" then "image"
    else if has "video/" then "video"
    else if has "audio/" then "audio"
    else if lower = "application/pdf" || has "text/" then "document"
    else "other"

  let octet_stream = "application/octet-stream"

  let of_source source =
    let declared =
      match source with
      | Bytes r -> Some r.media_type
      | Base64 r -> Some r.media_type
      | Url r -> r.media_type
      | Ref r -> r.media_type
    in
    let media_type =
      match declared with
      | Some t -> t
      | None -> (
          match source with
          | Bytes r ->
              Option.value (detect_media_type r.data) ~default:octet_stream
          | _ -> octet_stream)
    in
    { source; media_type }

  let bytes ?media_type data =
    of_source
      (Bytes
         {
           data;
           media_type =
             (match media_type with
              | Some t -> t
              | None ->
                  Option.value (detect_media_type data) ~default:octet_stream);
         })

  let base64 data media_type = of_source (Base64 { data; media_type })

  let url ?media_type ?expires_at value =
    of_source (Url { url = value; media_type; expires_at })

  let ref_ ?media_type provider id =
    of_source (Ref { provider; id; media_type })

  (* data:<mime>(;params)*;base64,<data>, scheme case-insensitive *)
  let parse_data_url value =
    let n = String.length value in
    if n < 5 || String.lowercase_ascii (String.sub value 0 5) <> "data:" then
      None
    else
      match String.index_opt value ',' with
      | None -> None
      | Some comma ->
          let header = String.sub value 5 (comma - 5) in
          let parts = String.split_on_char ';' header in
          (match parts with
           | mime :: params
             when mime <> ""
                  && List.exists
                       (fun p -> String.lowercase_ascii p = "base64")
                       params
                  && List.for_all (fun p -> p <> "") (mime :: params) ->
               Some
                 (base64
                    (String.sub value (comma + 1) (n - comma - 1))
                    mime)
           | _ -> None)

  let from_data_url value =
    match parse_data_url value with
    | Some asset -> asset
    | None -> invalid "Media data URLs must contain a MIME type and base64 data"

  let from_tool_file ~uri ~mime =
    match parse_data_url uri with
    | Some asset -> (
        match asset.source with
        | Base64 r -> base64 r.data mime
        | _ -> asset)
    | None ->
        let contains_scheme =
          let rec go i =
            i + 3 <= String.length uri
            && (String.sub uri i 3 = "://" || go (i + 1))
          in
          go 0
        in
        if contains_scheme then url ~media_type:mime uri else base64 uri mime

  let is_base64 value =
    let n = String.length value in
    let rec go i padding =
      if i >= n then true
      else
        let c = value.[i] in
        if c = '=' then padding < 2 && go (i + 1) (padding + 1)
        else if padding > 0 then
          (* only whitespace may follow padding *)
          (c = ' ' || c = '\t' || c = '\n' || c = '\r') && go (i + 1) padding
        else if
          (c >= 'A' && c <= 'Z')
          || (c >= 'a' && c <= 'z')
          || (c >= '0' && c <= '9')
          || c = '+' || c = '/' || c = '-' || c = '_'
          || c = ' ' || c = '\t' || c = '\n' || c = '\r'
        then go (i + 1) padding
        else false
    in
    go 0 0

  let base64_decode_head value =
    (* decode at most the first 64 chars, like sniffBase64 *)
    let head = String.sub value 0 (min 64 (String.length value)) in
    let value_of c =
      if c >= 'A' && c <= 'Z' then Char.code c - Char.code 'A'
      else if c >= 'a' && c <= 'z' then Char.code c - Char.code 'a' + 26
      else if c >= '0' && c <= '9' then Char.code c - Char.code '0' + 52
      else if c = '+' || c = '-' then 62
      else if c = '/' || c = '_' then 63
      else -1
    in
    let chars =
      List.filter_map
        (fun c ->
          if c = '=' || c = ' ' || c = '\t' || c = '\n' || c = '\r' then None
          else
            let v = value_of c in
            if v < 0 then None else Some v)
        (List.init (String.length head) (String.get head))
    in
    let buf = Buffer.create 48 in
    let rec go = function
      | a :: b :: c :: d :: rest ->
          let n = (a lsl 18) lor (b lsl 12) lor (c lsl 6) lor d in
          Buffer.add_char buf (Char.chr ((n lsr 16) land 0xff));
          Buffer.add_char buf (Char.chr ((n lsr 8) land 0xff));
          Buffer.add_char buf (Char.chr (n land 0xff));
          go rest
      | [ a; b; c ] ->
          let n = (a lsl 18) lor (b lsl 12) lor (c lsl 6) in
          Buffer.add_char buf (Char.chr ((n lsr 16) land 0xff));
          Buffer.add_char buf (Char.chr ((n lsr 8) land 0xff))
      | [ a; b ] ->
          let n = (a lsl 18) lor (b lsl 12) in
          Buffer.add_char buf (Char.chr ((n lsr 16) land 0xff))
      | _ -> ()
    in
    go chars;
    Buffer.contents buf

  let require_media_type detected =
    match detected with
    | Some t -> t
    | None ->
        invalid "Media data needs a mediaType because its type cannot be detected"

  type input = Asset of asset | Bytes_input of string | Url_input of string | String_input of string

  let make ?media_type input =
    match input with
    | Asset asset -> asset
    | Bytes_input data ->
        bytes
          ~media_type:
            (match media_type with
             | Some t -> t
             | None -> require_media_type (detect_media_type data))
          data
    | Url_input value -> (
        if String.length value >= 5
           && String.lowercase_ascii (String.sub value 0 5) = "data:"
        then
          match parse_data_url value with
          | Some asset -> (
              match (asset.source, media_type) with
              | Base64 r, Some t -> base64 r.data t
              | _ -> asset)
          | None ->
              invalid "Media data URLs must contain a MIME type and base64 data"
        else url ?media_type value)
    | String_input value ->
        if String.length value >= 5
           && String.lowercase_ascii (String.sub value 0 5) = "data:"
        then
          match parse_data_url value with
          | Some asset -> (
              match (asset.source, media_type) with
              | Base64 r, Some t -> base64 r.data t
              | _ -> asset)
          | None ->
              invalid "Media data URLs must contain a MIME type and base64 data"
        else if
          let lower = String.lowercase_ascii value in
          starts_with lower "http://" || starts_with lower "https://"
        then url ?media_type value
        else if not (is_base64 value) then
          invalid
            "Media strings must be base64, a data URL or an http(s) URL; \
             read files with ai.file"
        else
          base64 value
            (match media_type with
             | Some t -> t
             | None ->
                 require_media_type
                   (detect_media_type (base64_decode_head value)))

  let is_image_asset asset =
    kind_of asset.media_type = "image"
    ||
    match asset.source with
    | Url r -> r.media_type = None
    | Ref r -> r.media_type = None
    | _ -> false

  let image ?media_type input =
    let asset = make ?media_type input in
    if not (is_image_asset asset) then
      invalid (Printf.sprintf "expected an image, got %s" asset.media_type);
    asset

  let base64_encode data =
    let alphabet =
      "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
    in
    let n = String.length data in
    let buf = Buffer.create ((n + 2) / 3 * 4) in
    let rec go i =
      if i < n then begin
        let a = Char.code data.[i] in
        let b = if i + 1 < n then Char.code data.[i + 1] else 0 in
        let c = if i + 2 < n then Char.code data.[i + 2] else 0 in
        Buffer.add_char buf alphabet.[a lsr 2];
        Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
        Buffer.add_char buf
          (if i + 1 < n then alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
           else '=');
        Buffer.add_char buf (if i + 2 < n then alphabet.[c land 63] else '=');
        go (i + 3)
      end
    in
    go 0;
    Buffer.contents buf

  let inline asset =
    match asset.source with
    | Bytes r ->
        let media_type = String.lowercase_ascii asset.media_type in
        let encoded = base64_encode r.data in
        Some
          ( media_type,
            encoded,
            Printf.sprintf "data:%s;base64,%s" media_type encoded )
    | Base64 r ->
        let media_type = String.lowercase_ascii asset.media_type in
        Some
          ( media_type,
            r.data,
            Printf.sprintf "data:%s;base64,%s" media_type r.data )
    | Url _ | Ref _ -> None

end

module Content_part = struct
  type t =
    | Text of string
    | Media of {
        asset : Media.asset;
        filename : string option;
        (* MediaPart.native: per-provider metadata records
           (schema/messages.ts), e.g. {openai:{detail:"low"}}. *)
        native : Message.json option;
      }
end
