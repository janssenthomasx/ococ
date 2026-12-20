(* Verbatim extraction from lib/ai_core.ml: Allow + repair_json +
   parse_partial (lines 164-500, the Ai_tool_stream face), Media
   (1542-1936), Content_part + Cache_policy (1940-2350). The rest
   of ai_core is not reached by lib/provider_openai.ml. *)
module Allow = struct
  let str = 0b000000001
  let num = 0b000000010
  let arr = 0b000000100
  let obj = 0b000001000
  let null = 0b000010000
  let bool = 0b000100000
  let nan = 0b001000000
  let infinity = 0b010000000
  let neg_infinity = 0b100000000
  let inf = infinity lor neg_infinity
  let special = null lor bool lor inf lor nan
  let atom = str lor num lor special
  let collection = arr lor obj
  let all = atom lor collection
end

exception Partial_json of string
exception Malformed_json of string

let repair_json input =
  let buf = Buffer.create (String.length input + 8) in
  let len = String.length input in
  let quoted = ref false in
  let i = ref 0 in
  while !i < len do
    let c = input.[!i] in
    if not !quoted then begin
      Buffer.add_char buf c;
      if c = '"' then quoted := true;
      incr i
    end
    else if c = '"' then begin
      Buffer.add_char buf c;
      quoted := false;
      incr i
    end
    else if c = '\\' then begin
      let next = if !i + 1 < len then Some input.[!i + 1] else None in
      match next with
      | Some 'u'
        when !i + 5 < len
             && (let hex = String.sub input (!i + 2) 4 in
                 String.for_all
                   (fun h ->
                     (h >= '0' && h <= '9')
                     || (h >= 'a' && h <= 'f')
                     || (h >= 'A' && h <= 'F'))
                   hex) ->
          Buffer.add_substring buf input !i 6;
          i := !i + 6
      | Some n when String.contains "\"\\/bfnrtu" n ->
          Buffer.add_char buf '\\';
          Buffer.add_char buf n;
          i := !i + 2
      | _ ->
          Buffer.add_string buf "\\\\";
          incr i
    end
    else begin
      let code = Char.code c in
      if code <= 0x1f then
        Buffer.add_string buf (Printf.sprintf "\\u%04x" code)
      else Buffer.add_char buf c;
      incr i
    end
  done;
  Buffer.contents buf

let parse_partial ?(allow = Allow.all) json_string =
  let input =
    let s = json_string in
    let a = ref 0 and b = ref (String.length s) in
    while !a < !b && String.contains " \t\n\r" s.[!a] do incr a done;
    while !b > !a && String.contains " \t\n\r" s.[!b - 1] do decr b done;
    String.sub s !a (!b - !a)
  in
  if input = "" then raise (Failure (json_string ^ " is empty"));
  let try_complete s =
    Result.to_option (Json.parse s)
  in
  match try_complete input with
  | Some value -> value
  | None -> (
      let repaired = repair_json input in
      let repaired_value =
        if repaired <> input then try_complete repaired else None
      in
      match repaired_value with
      | Some value -> value
      | None ->
          let parse_fallback s =
            let length = String.length s in
            let index = ref 0 in
            let partial msg =
              raise
                (Partial_json
                   (Printf.sprintf "%s at position %d" msg !index))
            in
            let malformed msg =
              raise
                (Malformed_json
                   (Printf.sprintf "%s at position %d" msg !index))
            in
            let skip_blank () =
              while !index < length && String.contains " \n\r\t" s.[!index] do
                incr index
              done
            in
            let starts_with_at prefix =
              let plen = String.length prefix in
              !index + plen <= length
              && String.sub s !index plen = prefix
            in
            let rest_is_prefix_of word =
              let rest = String.sub s !index (length - !index) in
              String.length rest < String.length word
              && String.sub word 0 (String.length rest) = rest
            in
            let rec parse_any () =
              skip_blank ();
              if !index >= length then partial "Unexpected end of input";
              match s.[!index] with
              | '"' -> Json.String (parse_str ())
              | '{' -> parse_obj ()
              | '[' -> parse_arr ()
              | _ ->
                  if starts_with_at "null"
                     || (allow land Allow.null <> 0 && rest_is_prefix_of "null")
                  then begin
                    index := !index + 4;
                    Json.Null
                  end
                  else if starts_with_at "true"
                          || (allow land Allow.bool <> 0
                              && rest_is_prefix_of "true")
                  then begin
                    index := !index + 4;
                    Json.Bool true
                  end
                  else if starts_with_at "false"
                          || (allow land Allow.bool <> 0
                              && rest_is_prefix_of "false")
                  then begin
                    index := !index + 5;
                    Json.Bool false
                  end
                  else if starts_with_at "Infinity"
                          || (allow land Allow.infinity <> 0
                              && rest_is_prefix_of "Infinity")
                  then begin
                    index := !index + 8;
                    Json.Number "Infinity"
                  end
                  else if starts_with_at "-Infinity"
                          || (allow land Allow.neg_infinity <> 0
                              && length - !index > 1
                              && rest_is_prefix_of "-Infinity")
                  then begin
                    index := !index + 9;
                    Json.Number "-Infinity"
                  end
                  else if starts_with_at "NaN"
                          || (allow land Allow.nan <> 0
                              && rest_is_prefix_of "NaN")
                  then begin
                    index := !index + 3;
                    Json.Number "NaN"
                  end
                  else parse_num ()
            and parse_str () =
              let start = !index in
              let escape = ref false in
              incr index;
              while
                !index < length
                && (s.[!index] <> '"'
                   || (!escape && s.[!index - 1] = '\\'))
              do
                escape := if s.[!index] = '\\' then not !escape else false;
                incr index
              done;
              let decode text =
                match try_complete text with
                | Some (Json.String value) -> value
                | _ -> malformed "invalid string"
              in
              if !index < length && s.[!index] = '"' then begin
                let text =
                  String.sub s start
                    (!index + 1 - start - if !escape then 1 else 0)
                in
                incr index;
                decode text
              end
              else if allow land Allow.str <> 0 then
                let upto = !index - if !escape then 1 else 0 in
                try decode (String.sub s start (upto - start) ^ "\"")
                with Malformed_json _ ->
                  let last =
                    match String.rindex_opt s '\\' with
                    | Some i -> i
                    | None -> start
                  in
                  decode (String.sub s start (last - start) ^ "\"")
              else partial "Unterminated string literal"
            and parse_obj () =
              incr index;
              skip_blank ();
              let fields = ref [] in
              let rec loop () =
                if !index < length && s.[!index] = '}' then begin
                  incr index;
                  Json.Object (List.rev !fields)
                end
                else begin
                  skip_blank ();
                  if !index >= length && allow land Allow.obj <> 0 then
                    Json.Object (List.rev !fields)
                  else begin
                    let key = parse_str () in
                    skip_blank ();
                    incr index;
                    let value =
                      try parse_any ()
                      with Partial_json _ | Malformed_json _ as e ->
                        if allow land Allow.obj <> 0 then
                          raise (Partial_json "object-tail")
                        else raise e
                    in
                    fields :=
                      (key, value)
                      :: List.remove_assoc key !fields;
                    skip_blank ();
                    if !index < length && s.[!index] = ',' then incr index;
                    loop ()
                  end
                end
              in
              try loop ()
              with Partial_json _ | Malformed_json _ as e ->
                if allow land Allow.obj <> 0 then
                  Json.Object (List.rev !fields)
                else
                  match e with
                  | Partial_json _ ->
                      partial "Expected '}' at end of object"
                  | _ -> raise e
            and parse_arr () =
              incr index;
              let items = ref [] in
              let rec loop () =
                if !index < length && s.[!index] = ']' then begin
                  incr index;
                  Json.Array (List.rev !items)
                end
                else begin
                  let value = parse_any () in
                  items := value :: !items;
                  skip_blank ();
                  if !index < length && s.[!index] = ',' then incr index;
                  loop ()
                end
              in
              try loop ()
              with Partial_json _ | Malformed_json _ as e ->
                if allow land Allow.arr <> 0 then
                  Json.Array (List.rev !items)
                else
                  match e with
                  | Partial_json _ ->
                      partial "Expected ']' at end of array"
                  | _ -> raise e
            and parse_num () =
              if !index = 0 then begin
                if s = "-" then malformed "Not sure what '-' is";
                match try_complete s with
                | Some value -> value
                | None ->
                    if allow land Allow.num <> 0 then
                      match String.rindex_opt s 'e' with
                      | Some e -> (
                          match try_complete (String.sub s 0 e) with
                          | Some value -> value
                          | None -> malformed "invalid number")
                      | None -> malformed "invalid number"
                    else malformed "invalid number"
              end
              else begin
                let start = !index in
                if s.[!index] = '-' then incr index;
                while
                  !index < length
                  && not (String.contains ",]}" s.[!index])
                do
                  incr index
                done;
                if !index = length && allow land Allow.num = 0 then
                  partial "Unterminated number literal";
                let text = String.sub s start (!index - start) in
                match try_complete text with
                | Some value -> value
                | None ->
                    if text = "-" then partial "Not sure what '-' is";
                    (match String.rindex_opt s 'e' with
                     | Some e when e > start -> (
                         match
                           try_complete (String.sub s start (e - start))
                         with
                         | Some value -> value
                         | None -> malformed "invalid number")
                     | _ -> malformed "invalid number")
              end
            in
            parse_any ()
          in
          try parse_fallback input
          with (Partial_json _ | Malformed_json _) as e ->
            if repaired <> input then parse_fallback repaired else raise e)

(* --- estimateCost (cost.ts) --- *)

type fact = Fact_string of string | Fact_number of float | Fact_bool of bool

type cost_usage = {
  input_tokens : float option;
  output_tokens : float option;
  non_cached_input_tokens : float option;
  cache_read_input_tokens : float option;
  cache_write_input_tokens : float option;
  reasoning_tokens : float option;
  web_searches : float option;
  input_characters : float option;
  (* (modality, side) -> meter object fields *)
  media : (string * string * (string * float) list) list;
}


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

  (* media.test.ts: source round-trip through Media.from(asset.source)
     and AssetSchema encoding. Transient url download headers never
     enter the JSON form. *)
  let source_to_json = function
    | Bytes r ->
        Json.Object
          [
            ("type", Json.String "bytes");
            ("data", Json.String (base64_encode r.data));
            ("mediaType", Json.String r.media_type);
          ]
    | Base64 r ->
        Json.Object
          [
            ("type", Json.String "base64");
            ("data", Json.String r.data);
            ("mediaType", Json.String r.media_type);
          ]
    | Url r ->
        Json.Object
          ([
             ("type", Json.String "url");
             ("url", Json.String r.url);
           ]
          @ (match r.media_type with
             | Some t -> [ ("mediaType", Json.String t) ]
             | None -> [])
          @
          match r.expires_at with
          | Some e -> [ ("expiresAt", Json.Number (Printf.sprintf "%g" e)) ]
          | None -> [])
    | Ref r ->
        Json.Object
          ([
             ("type", Json.String "ref");
             ("provider", Json.String r.provider);
             ("id", Json.String r.id);
           ]
          @
          match r.media_type with
          | Some t -> [ ("mediaType", Json.String t) ]
          | None -> [])

  let source_of_json json =
    let str k =
      match Json.find k json with Some (Json.String s) -> Some s | _ -> None
    in
    match str "type" with
    | Some "base64" -> (
        match (str "data", str "mediaType") with
        | Some data, Some media_type -> Some (Base64 { data; media_type })
        | _ -> None)
    | Some "bytes" -> (
        match (str "data", str "mediaType") with
        | Some data, Some media_type ->
            Some (Bytes { data = Mime.base64_decode data; media_type })
        | _ -> None)
    | Some "url" -> (
        match str "url" with
        | Some url ->
            Some
              (Url
                 {
                   url = String.trim url;
                   media_type = str "mediaType";
                   expires_at =
                     Option.bind (Json.find "expiresAt" json) Json.as_float;
                 })
        | None -> None)
    | Some "ref" -> (
        match (str "provider", str "id") with
        | Some provider, Some id ->
            Some (Ref { provider; id; media_type = str "mediaType" })
        | _ -> None)
    | _ -> None

  let asset_to_json ?info asset =
    Json.Object
      ([ ("source", source_to_json asset.source) ]
      @ match info with Some info -> [ ("info", info) ] | None -> [])

  let kind asset = kind_of asset.media_type

  let expires_at asset =
    match asset.source with Url r -> r.expires_at | _ -> None

  (* Local file references are request errors (construction and
     decoding still succeed); read files with ai.file(path). *)
  let local_file_rejection asset =
    let is_file_uri value =
      let lower = String.lowercase_ascii (String.trim value) in
      starts_with lower "file:"
    in
    match asset.source with
    | Url r when is_file_uri r.url ->
        Some "local files cannot be sent by reference; read them with ai.file(path)"
    | Ref r when is_file_uri r.id ->
        Some "local files cannot be sent by reference; read them with ai.file(path)"
    | _ -> None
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

(* --- Cache policy (cache-policy.ts) ---
   Pure placement over a provider-neutral request shape: tools
   (with namespaces), system parts, messages of typed parts.
   Manual hints are preserved and count against the breakpoint
   budget (cap 4 unless the model declares otherwise). *)

module Cache_policy = struct
  type hint = { ttl : string option }

  type messages_strategy =
    | Latest_user_message
    | Latest_assistant
    | Tail of int

  type policy =
    | Auto
    | None_policy
    | Object of {
        tools : bool option;
        system : bool option;
        messages : messages_strategy option option;
        ttl : string option;
      }

  type explicit =
    | No_explicit
    | Explicit_all
    | Explicit_targets of {
        targets : string list;
        max_breakpoints : int option;
      }

  type part = { kind : string; cache : hint option }
  type message = { role : string; content : part list; marker : bool }

  type tool_entry =
    | Tool of { name : string; cache : hint option }
    | Namespace of { name : string; tools : tool_entry list }

  type request = {
    tools : tool_entry list;
    system : part list;
    messages : message list;
    cache : policy option;
    explicit : explicit;
  }

  let qwen = Explicit_targets { targets = [ "system"; "messages" ]; max_breakpoints = None }

  let gateway_cache model_id =
    let id =
      if String.length model_id > 0 && model_id.[0] = '~' then
        String.sub model_id 1 (String.length model_id - 1)
      else model_id
    in
    let has prefix =
      String.length id >= String.length prefix
      && String.sub id 0 (String.length prefix) = prefix
    in
    if has "anthropic/" then Explicit_all
    else if has "qwen/" || has "alibaba/qwen" then qwen
    else No_explicit

  let request_ttl (request : request) =
    match request.cache with
    | Some (Object o) -> o.ttl
    | _ -> None

  type resolved = {
    r_tools : bool;
    r_system : bool;
    r_messages : messages_strategy option;
  }

  let auto = { r_tools = true; r_system = true; r_messages = Some (Tail 1) }
  let none_resolved = { r_tools = false; r_system = false; r_messages = None }

  let resolve policy =
    match policy with
    | Some None_policy -> none_resolved
    | Some (Object o) ->
        {
          r_tools = Option.value o.tools ~default:auto.r_tools;
          r_system = Option.value o.system ~default:auto.r_system;
          r_messages =
            (match o.messages with
             | Some m -> m
             | None -> auto.r_messages);
        }
    | Some Auto | None -> auto

  let select_policy explicit policy =
    match explicit with
    | No_explicit -> none_resolved
    | Explicit_all -> resolve policy
    | Explicit_targets { targets; _ } ->
        let placed = resolve policy in
        {
          r_tools = List.mem "tools" targets && placed.r_tools;
          r_system = List.mem "system" targets && placed.r_system;
          r_messages =
            (if List.mem "messages" targets then placed.r_messages else None);
        }

  let places_markers (request : request) =
    let policy = select_policy request.explicit request.cache in
    policy.r_tools || policy.r_system || policy.r_messages <> None

  let is_cacheable part = part.kind <> "compaction" && part.kind <> "effort"

  let rec count_tool_hints tools =
    List.fold_left
      (fun count -> function
        | Tool t -> count + if t.cache = None then 0 else 1
        | Namespace ns -> count + count_tool_hints ns.tools)
      0 tools

  let count_hints (request : request) =
    count_tool_hints request.tools
    + List.fold_left
        (fun c (p : part) -> c + if p.cache = None then 0 else 1)
        0 request.system
    + List.fold_left
        (fun c m ->
          c
          + List.fold_left
              (fun c (p : part) ->
                c + if is_cacheable p && p.cache <> None then 1 else 0)
              0 m.content)
        0 request.messages

  let rec mark_last_tool tools hint budget =
    match List.rev tools with
    | [] -> tools
    | Namespace ns :: rest ->
        let nested = mark_last_tool ns.tools hint budget in
        if nested = ns.tools then tools
        else List.rev (Namespace { ns with tools = nested } :: rest)
    | Tool t :: rest ->
        if t.cache <> None || !budget = 0 then tools
        else begin
          budget := !budget - 1;
          List.rev (Tool { t with cache = Some hint } :: rest)
        end

  let mark_system (system : part list) hint budget =
    let n = List.length system in
    List.mapi
      (fun i (part : part) ->
        if (i <> 0 && i <> n - 1) || part.cache <> None || !budget = 0 then part
        else begin
          budget := !budget - 1;
          { part with cache = Some hint }
        end)
      system

  let mark_message_at (messages : message list) index hint budget =
    if index < 0 || index >= List.length messages then messages
    else
      let target = List.nth messages index in
      if target.content = [] then messages
      else
        let last_index_where pred =
          List.fold_left
            (fun acc (i, p) -> if pred p then i else acc)
            (-1)
            (List.mapi (fun i p -> (i, p)) target.content)
        in
        let last_text = last_index_where (fun p -> p.kind = "text") in
        let mark_at =
          if last_text >= 0 then last_text else last_index_where is_cacheable
        in
        if mark_at < 0 then messages
        else
          let existing = List.nth target.content mark_at in
          if
            (not (is_cacheable existing)) || existing.cache <> None
            || !budget = 0
          then messages
          else begin
            budget := !budget - 1;
            List.mapi
              (fun i (m : message) ->
                if i <> index then m
                else
                  {
                    m with
                    content =
                      List.mapi
                        (fun j (p : part) ->
                          if j = mark_at then { p with cache = Some hint }
                          else p)
                        m.content;
                  })
              messages
          end

  let last_index_of_role (messages : message list) role =
    List.fold_left
      (fun acc (i, m) -> if m.role = role then i else acc)
      (-1)
      (List.mapi (fun i m -> (i, m)) messages)

  let mark_messages (messages : message list) strategy hint budget =
    if messages = [] then messages
    else
      match strategy with
      | Latest_user_message ->
          mark_message_at messages (last_index_of_role messages "user") hint
            budget
      | Latest_assistant ->
          mark_message_at messages
            (last_index_of_role messages "assistant")
            hint budget
      | Tail tail ->
          let n = List.length messages in
          let start = ref n and remaining = ref tail in
          while !remaining > 0 && !start > 0 do
            start := !start - 1;
            if not (List.nth messages !start).marker then
              remaining := !remaining - 1
          done;
          List.fold_left
            (fun msgs (i, m) ->
              if i >= !start && not m.marker then
                mark_message_at msgs i hint budget
              else msgs)
            messages
            (List.mapi (fun i m -> (i, m)) messages)

  let apply (request : request) =
    let policy = select_policy request.explicit request.cache in
    if (not policy.r_tools) && (not policy.r_system)
       && policy.r_messages = None
    then request
    else
      let hint = { ttl = request_ttl request } in
      let cap =
        match request.explicit with
        | Explicit_targets { max_breakpoints = Some cap; _ } -> cap
        | _ -> 4
      in
      let budget = ref (max 0 (cap - count_hints request)) in
      let tools =
        if policy.r_tools then mark_last_tool request.tools hint budget
        else request.tools
      in
      let system =
        if policy.r_system then mark_system request.system hint budget
        else request.system
      in
      let messages =
        match policy.r_messages with
        | Some strategy -> mark_messages request.messages strategy hint budget
        | None -> request.messages
      in
      { request with tools; system; messages }

  (* Manual CacheHint placements, addressed by tool / system-part /
     (message, part) index in the provider's simplified request.
     [apply] preserves them and counts them against the cap; the
     per-protocol lowering then spends its own 4-breakpoint budget
     in protocol order (utils/cache.ts). *)
  type manual = {
    tool_hints : (int * hint) list;
    system_hints : (int * hint) list;
    message_hints : ((int * int) * hint) list;
  }

  let empty_manual = { tool_hints = []; system_hints = []; message_hints = [] }

  let with_manual (request : request) manual =
    let hint_at index hints = List.assoc_opt index hints in
    let rec mark_tools index = function
      | [] -> []
      | Tool t :: rest ->
          Tool
            {
              t with
              cache =
                (match hint_at index manual.tool_hints with
                 | Some _ as hint -> hint
                 | None -> t.cache);
            }
          :: mark_tools (index + 1) rest
      | Namespace ns :: rest ->
          Namespace { ns with tools = mark_tools index ns.tools }
          :: mark_tools (index + List.length ns.tools) rest
    in
    {
      request with
      tools = mark_tools 0 request.tools;
      system =
        List.mapi
          (fun index (part : part) ->
            match hint_at index manual.system_hints with
            | Some hint -> { part with cache = Some hint }
            | None -> part)
          request.system;
      messages =
        List.mapi
          (fun message_index (message : message) ->
            {
              message with
              content =
                List.mapi
                  (fun part_index (part : part) ->
                    match
                      List.assoc_opt (message_index, part_index)
                        manual.message_hints
                    with
                    | Some hint -> { part with cache = Some hint }
                    | None -> part)
                  message.content;
            })
          request.messages;
    }

  let manual_of_applied (request : request) : manual =
    let rec tool_hints index = function
      | [] -> []
      | Tool t :: rest ->
          (match t.cache with
           | Some hint -> [ (index, hint) ]
           | None -> [])
          @ tool_hints (index + 1) rest
      | Namespace ns :: rest ->
          tool_hints index ns.tools
          @ tool_hints (index + List.length ns.tools) rest
    in
    {
      tool_hints = tool_hints 0 request.tools;
      system_hints =
        List.filter_map
          (fun (index, (part : part)) ->
            Option.map (fun hint -> (index, hint)) part.cache)
          (List.mapi (fun index part -> (index, part)) request.system);
      message_hints =
        List.concat_map
          (fun (message_index, (message : message)) ->
            List.filter_map
              (fun (part_index, (part : part)) ->
                Option.map
                  (fun hint -> ((message_index, part_index), hint))
                  part.cache)
              (List.mapi (fun index part -> (index, part)) message.content))
          (List.mapi (fun index message -> (index, message)) request.messages);
    }

  (* utils/cache.ts Breakpoints: shared counter, dropped past cap. *)
  type breakpoints = { mutable remaining : int; mutable dropped : int }

  let max_breakpoints = 4
  let new_breakpoints ?(cap = max_breakpoints) () = { remaining = cap; dropped = 0 }

  let take breakpoints =
    if breakpoints.remaining <= 0 then begin
      breakpoints.dropped <- breakpoints.dropped + 1;
      false
    end
    else begin
      breakpoints.remaining <- breakpoints.remaining - 1;
      true
    end

  (* cacheControl(): {type:"ephemeral", ttl?} once a breakpoint is
     spent; undefined for no hint or an exhausted budget. *)
  let cache_control breakpoints = function
    | None -> None
    | Some hint ->
        if not (take breakpoints) then None
        else
          Some
            (Message.Object
               ([ ("type", Message.String "ephemeral") ]
               @
               match hint.ttl with
               | Some ttl -> [ ("ttl", Message.String ttl) ]
               | None -> []))

  let places_markers_for explicit policy =
    let placed = select_policy explicit policy in
    placed.r_tools || placed.r_system || placed.r_messages <> None

  (* openAIRequestTTL: request-level lifetime for routes that place
     no inline markers (openai-chat lowerOptions). *)
  let openai_ttl_fields explicit policy =
    if places_markers_for explicit policy then []
    else
      match policy with
      | Some (Object { ttl = Some "24h"; _ }) ->
          [ ("prompt_cache_retention", Message.String "24h") ]
      | Some (Object { ttl = Some ttl; _ }) ->
          [
            ( "prompt_cache_options",
              Message.Object [ ("ttl", Message.String ttl) ] );
          ]
      | _ -> []
end
