(* Amazon Bedrock Converse and Google Vertex protocol adapter, aligned
   with opencode packages/ai/src/protocols/bedrock-converse.ts,
   bedrock-event-stream.ts, protocols/utils/bedrock-auth.ts,
   providers/amazon-bedrock.ts and providers/google-vertex.ts.
   SigV4 signing and the AWS event-stream framing (including CRC32)
   are pure OCaml; no AWS SDK. Vertex reuses the Anthropic Messages
   body shape with the vertex anthropic_version transform. *)

let adapter = "bedrock-converse"
let provider_id = "amazon-bedrock"
let metadata_key = "bedrock"
let mantle_metadata_key = "mantle"
let min_thinking_budget = 1_024

let base_url region =
  Printf.sprintf "https://bedrock-runtime.%s.amazonaws.com" region

let mantle_base_url region path =
  Printf.sprintf "https://bedrock-mantle.%s.api.aws%s" region path

let encode_uri_component s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' | '!'
      | '\'' | '(' | ')' | '*' ->
          Buffer.add_char buf c
      | _ -> Printf.bprintf buf "%%%02X" (Char.code c))
    s;
  Buffer.contents buf

let path model_id =
  "/model/" ^ encode_uri_component model_id ^ "/converse-stream"

type error = Provider_openai.error

let obj = Provider_openai.obj
let str = Provider_openai.str
let field = Provider_openai.field
let string_field = Provider_openai.string_field
let float_field = Provider_openai.float_field
let int_field = Provider_openai.int_field

(* --- SHA-256 / HMAC-SHA256 (pure OCaml, for SigV4) --- *)

let sha256_raw text =
  let k =
    [|
      0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl;
      0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l; 0xd807aa98l; 0x12835b01l;
      0x243185bel; 0x550c7dc3l; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l;
      0xc19bf174l; 0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl;
      0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal; 0x983e5152l;
      0xa831c66dl; 0xb00327c8l; 0xbf597fc7l; 0xc6e00bf3l; 0xd5a79147l;
      0x06ca6351l; 0x14292967l; 0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl;
      0x53380d13l; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
      0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l; 0xd192e819l;
      0xd6990624l; 0xf40e3585l; 0x106aa070l; 0x19a4c116l; 0x1e376c08l;
      0x2748774cl; 0x34b0bcb5l; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl;
      0x682e6ff3l; 0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l;
      0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l;
    |]
  in
  let h =
    [|
      0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al; 0x510e527fl;
      0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l;
    |]
  in
  let rotr x n =
    Int32.logor (Int32.shift_right_logical x n) (Int32.shift_left x (32 - n))
  in
  let length = String.length text in
  let padded_length = ((length + 9 + 63) / 64) * 64 in
  let padded = Bytes.make padded_length '\000' in
  Bytes.blit_string text 0 padded 0 length;
  Bytes.set padded length '\128';
  let bit_length = Int64.mul (Int64.of_int length) 8L in
  for i = 0 to 7 do
    Bytes.set padded
      (padded_length - 1 - i)
      (Char.chr
         (Int64.to_int
            (Int64.logand (Int64.shift_right_logical bit_length (i * 8)) 0xffL)))
  done;
  let w = Array.make 64 0l in
  for block = 0 to padded_length / 64 - 1 do
    for i = 0 to 15 do
      let o = (block * 64) + (i * 4) in
      w.(i) <-
        Int32.logor
          (Int32.shift_left (Int32.of_int (Char.code (Bytes.get padded o))) 24)
          (Int32.logor
             (Int32.shift_left
                (Int32.of_int (Char.code (Bytes.get padded (o + 1))))
                16)
             (Int32.logor
                (Int32.shift_left
                   (Int32.of_int (Char.code (Bytes.get padded (o + 2))))
                   8)
                (Int32.of_int (Char.code (Bytes.get padded (o + 3))))))
    done;
    for i = 16 to 63 do
      let s0 =
        Int32.logxor (rotr w.(i - 15) 7)
          (Int32.logxor (rotr w.(i - 15) 18)
             (Int32.shift_right_logical w.(i - 15) 3))
      in
      let s1 =
        Int32.logxor (rotr w.(i - 2) 17)
          (Int32.logxor (rotr w.(i - 2) 19)
             (Int32.shift_right_logical w.(i - 2) 10))
      in
      w.(i) <-
        Int32.add
          (Int32.add w.(i - 16) s0)
          (Int32.add w.(i - 7) s1)
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) in
    let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for i = 0 to 63 do
      let s1 = Int32.logxor (rotr !e 6) (Int32.logxor (rotr !e 11) (rotr !e 25)) in
      let ch =
        Int32.logxor (Int32.logand !e !f)
          (Int32.logand (Int32.lognot !e) !g)
      in
      let t1 =
        Int32.add !hh
          (Int32.add s1 (Int32.add ch (Int32.add k.(i) w.(i))))
      in
      let s0 = Int32.logxor (rotr !a 2) (Int32.logxor (rotr !a 13) (rotr !a 22)) in
      let maj =
        Int32.logxor (Int32.logand !a !b)
          (Int32.logxor (Int32.logand !a !c) (Int32.logand !b !c))
      in
      let t2 = Int32.add s0 maj in
      hh := !g;
      g := !f;
      f := !e;
      e := Int32.add !d t1;
      d := !c;
      c := !b;
      b := !a;
      a := Int32.add t1 t2
    done;
    h.(0) <- Int32.add h.(0) !a;
    h.(1) <- Int32.add h.(1) !b;
    h.(2) <- Int32.add h.(2) !c;
    h.(3) <- Int32.add h.(3) !d;
    h.(4) <- Int32.add h.(4) !e;
    h.(5) <- Int32.add h.(5) !f;
    h.(6) <- Int32.add h.(6) !g;
    h.(7) <- Int32.add h.(7) !hh
  done;
  let out = Bytes.create 32 in
  Array.iteri
    (fun i word ->
      for j = 0 to 3 do
        Bytes.set out
          ((i * 4) + j)
          (Char.chr
             (Int32.to_int
                (Int32.logand
                   (Int32.shift_right_logical word ((3 - j) * 8))
                   0xffl)))
      done)
    h;
  Bytes.to_string out

let hex_of_raw raw =
  let buf = Buffer.create (String.length raw * 2) in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) raw;
  Buffer.contents buf

let sha256_hex text = hex_of_raw (sha256_raw text)

let hmac_sha256 ~key message =
  let key = if String.length key > 64 then sha256_raw key else key in
  let key =
    key ^ String.make (64 - String.length key) '\000'
  in
  let xor_with byte =
    String.map (fun c -> Char.chr (Char.code c lxor byte)) key
  in
  sha256_raw (xor_with 0x5c ^ sha256_raw (xor_with 0x36 ^ message))

(* --- credentials and auth resolution (bedrock-auth.ts) --- *)

type credentials = {
  region : string;
  access_key_id : string;
  secret_access_key : string;
  session_token : string option;
}

type auth_mode = Bearer | Sigv4

(* settings region, else credentials.region, AWS_REGION,
   AWS_DEFAULT_REGION, then us-east-1. [env] is an association list so
   resolution stays pure and testable. *)
let resolve_region ?region ?credentials ~env () =
  match region with
  | Some r -> r
  | None -> (
      match credentials with
      | Some (c : credentials) -> c.region
      | None -> (
          match List.assoc_opt "AWS_REGION" env with
          | Some r -> r
          | None -> (
              match List.assoc_opt "AWS_DEFAULT_REGION" env with
              | Some r -> r
              | None -> "us-east-1")))

(* Bearer wins over SigV4; sigv4 mode ignores the ambient token. *)
let bearer_token ?api_key ?mode ~env () =
  match mode with
  | Some Sigv4 -> None
  | _ -> (
      match api_key with
      | Some _ as k -> k
      | None -> List.assoc_opt "AWS_BEARER_TOKEN_BEDROCK" env)

type auth_plan =
  | Bearer_auth of string
  | Sigv4_auth of credentials
  | Default_chain of { region : string; profile : string option }

let resolve_auth ?(name = "Amazon Bedrock") ?api_key ?credentials ?profile
    ?region ?mode ~env () : (auth_plan, error) result =
  match (mode, api_key) with
  | Some Sigv4, Some _ ->
      Error
        (Provider_openai.classify
           ~message:(name ^ " SigV4 auth does not accept apiKey") ())
  | _ -> (
      match bearer_token ?api_key ?mode ~env () with
      | Some token -> Ok (Bearer_auth token)
      | None ->
          if mode = Some Bearer then
            Error
              (Provider_openai.classify
                 ~message:(name ^ " bearer auth requires apiKey") ())
          else
            let resolved = resolve_region ?region ?credentials ~env () in
            (match credentials with
             | Some c -> Ok (Sigv4_auth { c with region = resolved })
             | None -> Ok (Default_chain { region = resolved; profile })))

(* --- SigV4 signing (aws4fetch shape) --- *)

let split_url url =
  let strip_scheme =
    match String.index_opt url ':' with
    | Some i
      when i + 2 < String.length url
           && String.sub url (i + 1) 2 = "//" ->
        String.sub url (i + 3) (String.length url - i - 3)
    | _ -> url
  in
  let host, rest =
    match String.index_opt strip_scheme '/' with
    | Some i ->
        ( String.sub strip_scheme 0 i,
          String.sub strip_scheme i (String.length strip_scheme - i) )
    | None -> (strip_scheme, "/")
  in
  match String.index_opt rest '?' with
  | Some i ->
      ( host,
        String.sub rest 0 i,
        String.sub rest (i + 1) (String.length rest - i - 1) )
  | None -> (host, rest, "")

let uri_encode ~keep_slash s =
  let buf = Buffer.create (String.length s) in
  let is_hex c =
    (c >= '0' && c <= '9') || (c >= 'A' && c <= 'F') || (c >= 'a' && c <= 'f')
  in
  let rec loop i =
    if i < String.length s then begin
      let c = s.[i] in
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
          Buffer.add_char buf c;
          loop (i + 1)
      | '/' when keep_slash ->
          Buffer.add_char buf c;
          loop (i + 1)
      (* Already percent-encoded sequences (encodeURIComponent modelId)
         stay as written in the canonical URI. *)
      | '%'
        when i + 2 < String.length s && is_hex s.[i + 1] && is_hex s.[i + 2] ->
          Buffer.add_string buf (String.sub s i 3);
          loop (i + 3)
      | _ ->
          Printf.bprintf buf "%%%02X" (Char.code c);
          loop (i + 1)
    end
  in
  loop 0;
  Buffer.contents buf

let canonical_query query =
  if query = "" then ""
  else
    query |> String.split_on_char '&'
    |> List.map (fun pair ->
           match String.index_opt pair '=' with
           | Some i ->
               ( String.sub pair 0 i,
                 String.sub pair (i + 1) (String.length pair - i - 1) )
           | None -> (pair, ""))
    |> List.map (fun (k, v) ->
           (uri_encode ~keep_slash:false k, uri_encode ~keep_slash:false v))
    |> List.sort compare
    |> List.map (fun (k, v) -> k ^ "=" ^ v)
    |> String.concat "&"

(* Sign the exact body bytes. [datetime] is YYYYMMDDTHHMMSSZ.
   Returns the full header list including authorization, host,
   x-amz-date and x-amz-security-token when present. *)
let sign_request ?(meth = "POST") ?(service = "bedrock") ~url ~headers ~body
    ~credentials ~datetime () =
  let host, uri, query = split_url url in
  let date = String.sub datetime 0 8 in
  let headers =
    List.map
      (fun (k, v) -> (String.lowercase_ascii k, String.trim v))
      headers
  in
  let ensure name value headers =
    if List.mem_assoc name headers then headers else (name, value) :: headers
  in
  let headers = ensure "host" host headers in
  let headers = ensure "x-amz-date" datetime headers in
  let headers =
    match credentials.session_token with
    | Some token -> ensure "x-amz-security-token" token headers
    | None -> headers
  in
  let sorted = List.sort (fun (a, _) (b, _) -> compare a b) headers in
  let canonical_headers =
    sorted |> List.map (fun (k, v) -> k ^ ":" ^ v ^ "\n") |> String.concat ""
  in
  let signed_headers = sorted |> List.map fst |> String.concat ";" in
  let canonical_request =
    String.concat "\n"
      [
        meth;
        uri_encode ~keep_slash:true uri;
        canonical_query query;
        canonical_headers;
        signed_headers;
        sha256_hex body;
      ]
  in
  let scope =
    Printf.sprintf "%s/%s/%s/aws4_request" date credentials.region service
  in
  let string_to_sign =
    String.concat "\n"
      [ "AWS4-HMAC-SHA256"; datetime; scope; sha256_hex canonical_request ]
  in
  let k_date = hmac_sha256 ~key:("AWS4" ^ credentials.secret_access_key) date in
  let k_region = hmac_sha256 ~key:k_date credentials.region in
  let k_service = hmac_sha256 ~key:k_region service in
  let k_signing = hmac_sha256 ~key:k_service "aws4_request" in
  let signature = hex_of_raw (hmac_sha256 ~key:k_signing string_to_sign) in
  let authorization =
    Printf.sprintf
      "AWS4-HMAC-SHA256 Credential=%s/%s, SignedHeaders=%s, Signature=%s"
      credentials.access_key_id scope signed_headers signature
  in
  ("authorization", authorization) :: sorted

let sigv4_headers ?(service = "bedrock") ?(name = "Bedrock Converse") ~url
    ~body ~credentials ~datetime () =
  ignore name;
  sign_request ~service ~url
    ~headers:[ ("content-type", "application/json") ]
    ~body ~credentials ~datetime ()

(* --- request body lowering (bedrock-converse.ts fromRequest) --- *)

type tool = Provider_openai.tool

type part = Ai_core.Content_part.t

type message =
  | System of string
  | User of string
  | User_content of part list
  | Assistant of {
      text : string;
      reasoning : string option;
      signature : string option;
      redacted : string option;
      tool_calls : Provider_openai.tool_call list;
    }
  | Tool_result of {
      id : string;
      content : string;
      json : Message.json option;
      is_error : bool;
    }
  | Tool_result_content of {
      id : string;
      content : part list;
      is_error : bool;
    }
  | Assistant_content of part list

type tool_choice = Auto | None_choice | Required | Tool of string

type thinking =
  | Thinking_enabled of int (* budgetTokens *)
  | Thinking_adaptive of string option (* display *)
  | Thinking_disabled

type options = {
  thinking : thinking option;
  (* capabilities.reasoning.blockBinding override *)
  block_binding_capability : bool option;
  (* http.body additionalModelRequestFields.thinking type, for the
     isThinkingDisabled overlay check *)
  body_thinking_type : string option;
  effort : string option;
  service_tier : string option;
  output_format :
    (string * Message.json * string option * string option) option;
  guardrail : (string * string * string option * string option) option;
  request_metadata : (string * string) list option;
}

let default_options =
  {
    thinking = None;
    block_binding_capability = None;
    body_thinking_type = None;
    effort = None;
    service_tier = None;
    output_format = None;
    guardrail = None;
    request_metadata = None;
  }

type request = {
  model : string;
  system : string list;
  messages : message list;
  tools : tool list;
  tool_choice : tool_choice option;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  top_k : int option;
  stop_sequences : string list option;
  options : options;
  cache : Ai_core.Cache_policy.policy option;
  cache_explicit : Ai_core.Cache_policy.explicit option;
  cache_manual : Ai_core.Cache_policy.manual;
}

let default_request ~model messages =
  {
    model;
    system = [];
    messages;
    tools = [];
    tool_choice = None;
    max_tokens = None;
    temperature = None;
    top_p = None;
    top_k = None;
    stop_sequences = None;
    options = default_options;
    cache = None;
    cache_explicit = None;
    cache_manual = Ai_core.Cache_policy.empty_manual;
  }

let contains = Provider_openai.contains_ci

let rec remove_empty_tool_input_keys = function
  | Message.Array items ->
      Message.Array (List.map remove_empty_tool_input_keys items)
  | Message.Object fields ->
      Message.Object
        (fields
        |> List.filter (fun (k, _) -> k <> "")
        |> List.map (fun (k, v) -> (k, remove_empty_tool_input_keys v)))
  | other -> other

let truncate_name name =
  if String.length name > 64 then String.sub name 0 64 else name

let text_block text = obj [ ("text", str text) ]


(* BedrockMedia.lower (protocols/utils/bedrock-media.ts). *)
type media_state = {
  document_names : (string, unit) Hashtbl.t;
  mutable pending_media : Message.json list;
  hoist_images : bool;
}

let make_media_state model =
  {
    document_names = Hashtbl.create 8;
    pending_media = [];
    hoist_images =
      not
        (contains model "anthropic.claude-"
         || contains model "amazon.nova-");
  }

let image_formats =
  [
    ("image/png", "png");
    ("image/jpeg", "jpeg");
    ("image/jpg", "jpeg");
    ("image/gif", "gif");
    ("image/webp", "webp");
  ]

let audio_formats =
  [
    ("audio/mpeg", "mp3");
    ("audio/mp3", "mp3");
    ("audio/wav", "wav");
    ("audio/x-wav", "wav");
    ("audio/wave", "wav");
    ("audio/vnd.wave", "wav");
    ("audio/opus", "opus");
    ("audio/aac", "aac");
    ("audio/x-aac", "x-aac");
    ("audio/flac", "flac");
    ("audio/x-flac", "flac");
    ("audio/mp4", "mp4");
    ("audio/ogg", "ogg");
    ("audio/mkv", "mkv");
    ("audio/mka", "mka");
    ("audio/x-matroska", "mka");
    ("audio/m4a", "m4a");
    ("audio/x-m4a", "m4a");
    ("audio/mpga", "mpga");
    ("audio/pcm", "pcm");
    ("audio/webm", "webm");
  ]

let video_formats =
  [
    ("video/x-matroska", "mkv");
    ("video/quicktime", "mov");
    ("video/mp4", "mp4");
    ("video/webm", "webm");
    ("video/x-flv", "flv");
    ("video/mpeg", "mpeg");
    ("video/mpg", "mpg");
    ("video/x-ms-wmv", "wmv");
    ("video/3gpp", "three_gp");
  ]

let document_formats =
  [
    ("application/pdf", "pdf");
    ("text/csv", "csv");
    ("application/msword", "doc");
    ( "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
      "docx" );
    ("application/vnd.ms-excel", "xls");
    ( "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
      "xlsx" );
    ("text/html", "html");
    ("text/plain", "txt");
    ("text/markdown", "md");
  ]

let trim_end s =
  let rec go i =
    if i > 0 && (s.[i - 1] = ' ' || s.[i - 1] = '\t') then go (i - 1)
    else i
  in
  String.sub s 0 (go (String.length s))

let document_name state filename =
  let base =
    let name = Option.value filename ~default:"" in
    let name =
      (* replace(/\.[^.]*$/, "") *)
      match String.rindex_opt name '.' with
      | Some i
        when not
               (String.contains_from name (i + 1) '/') ->
          String.sub name 0 i
      | _ -> name
    in
    let mapped =
      String.map
        (fun c ->
          if
            (c >= 'a' && c <= 'z')
            || (c >= 'A' && c <= 'Z')
            || (c >= '0' && c <= '9')
            || c = ' ' || c = '(' || c = ')' || c = '[' || c = ']'
            || c = '-'
          then c
          else ' ')
        name
    in
    let collapsed =
      let buf = Buffer.create (String.length mapped) in
      let space = ref false in
      String.iter
        (fun c ->
          if c = ' ' || c = '\t' || c = '\n' || c = '\r' then begin
            if not !space then Buffer.add_char buf ' ';
            space := true
          end
          else begin
            Buffer.add_char buf c;
            space := false
          end)
        mapped;
      Buffer.contents buf
    in
    let trimmed = String.trim collapsed in
    let sliced =
      if String.length trimmed > 200 then String.sub trimmed 0 200
      else trimmed
    in
    let trimmed = String.trim sliced in
    if trimmed = "" then "document" else trimmed
  in
  let rec unique index =
    if index = 1 then
      if Hashtbl.mem state.document_names base then unique 2 else base
    else
      let suffix = Printf.sprintf " %d" index in
      let head =
        let limit = 200 - String.length suffix in
        if String.length base > limit then
          trim_end (String.sub base 0 limit)
        else base
      in
      let name = head ^ suffix in
      if Hashtbl.mem state.document_names name then unique (index + 1)
      else name
  in
  let name = unique 1 in
  Hashtbl.replace state.document_names name ();
  name

let media_base64 (asset : Ai_core.Media.asset) =
  match Ai_core.Media.inline asset with
  | Some (_, data, _) ->
      if Mime.is_valid_base64 data then
        (* decode + re-encode normalizes, as Base64.decode/encode *)
        Ai_core.Media.base64_encode (Mime.base64_decode data)
      else
        failwith "Bedrock Converse media data must be valid base64"
  | None ->
      let source =
        match asset.source with
        | Ai_core.Media.Url _ -> "url"
        | Ai_core.Media.Ref _ -> "ref"
        | _ -> "url"
      in
      failwith
        (Printf.sprintf
           "Bedrock Converse requires inline media (bytes or base64); %s             sources must be materialized first"
           source)

let media_source (asset : Ai_core.Media.asset) =
  match asset.source with
  | Ai_core.Media.Url { url; _ }
    when String.length url >= 5 && String.sub url 0 5 = "s3://" ->
      obj [ ("s3Location", obj [ ("uri", str url) ]) ]
  | _ -> obj [ ("bytes", str (media_base64 asset)) ]

let lower_media_part state (asset : Ai_core.Media.asset) filename =
  let mime = String.lowercase_ascii asset.media_type in
  let essence = Mime.essence mime in
  match List.assoc_opt mime image_formats with
  | Some format ->
      [
        obj
          [
            ( "image",
              obj
                [
                  ("format", str format);
                  ("source", obj [ ("bytes", str (media_base64 asset)) ]);
                ] );
          ];
      ]
  | None ->
      if
        String.length mime >= 6 && String.sub mime 0 6 = "image/"
      then
        failwith
          ("Bedrock Converse does not support image media type "
           ^ asset.media_type)
      else
        match List.assoc_opt essence audio_formats with
        | Some format ->
            [
              obj
                [
                  ( "audio",
                    obj
                      [
                        ("format", str format);
                        ("source", media_source asset);
                      ] );
                ];
            ]
        | None -> (
            match List.assoc_opt mime video_formats with
            | Some format ->
                [
                  obj
                    [
                      ( "video",
                        obj
                          [
                            ("format", str format);
                            ("source", media_source asset);
                          ] );
                    ];
                ]
            | None -> (
                match List.assoc_opt mime document_formats with
                | Some format ->
                    let name = document_name state filename in
                    let block =
                      obj
                        [
                          ( "document",
                            obj
                              [
                                ("format", str format);
                                ("name", str name);
                                ( "source",
                                  obj
                                    [
                                      ( "bytes",
                                        str (media_base64 asset) );
                                    ] );
                              ] );
                        ]
                    in
                    (match filename with
                     | Some filename when filename <> name ->
                         [
                           text_block
                             (Printf.sprintf
                                "Attached file %s has document label %s."
                                (Json.to_string (Json.String filename))
                                (Json.to_string (Json.String name)));
                           block;
                         ]
                     | _ -> [ block ])
                | None ->
                    failwith
                      ("Bedrock Converse does not support media type "
                       ^ asset.media_type)))

let lower_content_blocks state parts =
  List.concat_map
    (function
      | Ai_core.Content_part.Text text ->
          if String.trim text = "" then [] else [ text_block text ]
      | Ai_core.Content_part.Media { asset; filename; _ } ->
          lower_media_part state asset filename)
    parts

let lower_message_with state = function
  | System text ->
      if String.trim text = "" then None
      else
        Some
          (obj
             [
               ("role", str "user");
               ( "content",
                 Message.Array
                   [ text_block (Provider_openai.wrap_system_update text) ] );
             ])
  | User text ->
      if String.trim text = "" then None
      else
        Some
          (obj
             [
               ("role", str "user");
               ("content", Message.Array [ text_block text ]);
             ])
  | User_content parts ->
      let blocks = lower_content_blocks state parts in
      if blocks = [] then None
      else
        Some
          (obj
             [ ("role", str "user"); ("content", Message.Array blocks) ])
  | Assistant_content parts ->
      if
        List.exists
          (function Ai_core.Content_part.Media _ -> true | _ -> false)
          parts
      then
        failwith
          "Bedrock Converse assistant messages only support text, \
           reasoning, and tool-call content for now"
      else
        let blocks =
          List.filter_map
            (function
              | Ai_core.Content_part.Text text
                when String.trim text <> "" ->
                  Some (text_block text)
              | _ -> None)
            parts
        in
        if blocks = [] then None
        else
          Some
            (obj
               [
                 ("role", str "assistant");
                 ("content", Message.Array blocks);
               ])
  | Assistant { text; reasoning; signature; redacted; tool_calls } ->
      let blocks = ref [] in
      (match (signature, redacted) with
       | None, Some data ->
           blocks :=
             obj
               [
                 ( "reasoningContent",
                   obj [ ("redactedContent", str data) ] );
               ]
             :: !blocks
       | Some sig_, _ when String.trim sig_ <> "" ->
           blocks :=
             obj
               [
                 ( "reasoningContent",
                   obj
                     [
                       ( "reasoningText",
                         obj
                           [
                             ("text", str (Option.value reasoning ~default:""));
                             ("signature", str sig_);
                           ] );
                     ] );
               ]
             :: !blocks
       | _ -> ());
      if String.trim text <> "" then blocks := text_block text :: !blocks;
      List.iter
        (fun (call : Provider_openai.tool_call) ->
          blocks :=
            obj
              [
                ( "toolUse",
                  obj
                    [
                      ("toolUseId", str call.id);
                      ("name", str (truncate_name call.name));
                      ("input", remove_empty_tool_input_keys call.input);
                    ] );
              ]
            :: !blocks)
        tool_calls;
      if !blocks = [] then None
      else
        Some
          (obj
             [
               ("role", str "assistant");
               ("content", Message.Array (List.rev !blocks));
             ])
  | Tool_result { id; content; json; is_error } ->
      let items =
        match json with
        | Some value -> [ obj [ ("json", value) ] ]
        | None -> [ text_block content ]
      in
      Some
        (obj
           [
             ("role", str "user");
             ( "content",
               Message.Array
                 [
                   obj
                     [
                       ( "toolResult",
                         obj
                           [
                             ("toolUseId", str id);
                             ("content", Message.Array items);
                             ( "status",
                               str (if is_error then "error" else "success") );
                           ] );
                     ];
                 ] );
           ])

  | Tool_result_content { id; content; is_error } ->
      let items =
        List.concat_map
          (function
            | Ai_core.Content_part.Text text -> [ text_block text ]
            | Ai_core.Content_part.Media { asset; filename; _ } ->
                lower_media_part state asset filename)
          content
      in
      let kind item =
        match item with
        | Message.Object ((key, _) :: _) -> key
        | _ -> ""
      in
      let kept, hoisted =
        List.partition
          (fun item ->
            let k = kind item in
            not
              (k = "audio" || k = "video"
               || (state.hoist_images && k = "image")))
          items
      in
      state.pending_media <- state.pending_media @ hoisted;
      let kept =
        if kept = [] && items <> [] then
          [
            text_block
              (if List.exists (fun i -> kind i = "audio") items then
                 "Audio retrieved."
               else if List.exists (fun i -> kind i = "video") items then
                 "Video retrieved."
               else "See attached image.");
          ]
        else kept
      in
      Some
        (obj
           [
             ("role", str "user");
             ( "content",
               Message.Array
                 [
                   obj
                     [
                       ( "toolResult",
                         obj
                           [
                             ("toolUseId", str id);
                             ("content", Message.Array kept);
                             ( "status",
                               str (if is_error then "error" else "success") );
                           ] );
                     ];
                 ] );
           ])

let lower_message message = lower_message_with (make_media_state "") message

module Cache = Ai_core.Cache_policy

(* bedrock-cache.ts: positional cachePoint blocks, Claude support
   gate, five-minute-only legacy releases. *)
let legacy_claude =
  [
    "anthropic.claude-instant";
    "anthropic.claude-v1";
    "anthropic.claude-v2";
    "anthropic.claude-3-";
  ]

let claude_5m =
  [
    "anthropic.claude-3-5-sonnet-20241022-v2:0";
    "anthropic.claude-3-5-haiku-20241022-v1:0";
    "anthropic.claude-3-7-sonnet-20250219-v1:0";
    "anthropic.claude-sonnet-4-20250514-v1:0";
    "anthropic.claude-opus-4-20250514-v1:0";
    "anthropic.claude-opus-4-1-20250805-v1:0";
  ]

let explicit_of_request request =
  Option.value request.cache_explicit ~default:Cache.Explicit_all

let cache_supported request =
  let declared_tools =
    match request.cache_explicit with
    | Some (Cache.Explicit_targets { targets; _ }) -> List.mem "tools" targets
    | _ -> false
  in
  let short = List.exists (contains request.model) claude_5m in
  declared_tools
  || (contains request.model "anthropic.claude-"
      && (short || not (List.exists (contains request.model) legacy_claude)))

let cache_ttl_1h request =
  not (List.exists (contains request.model) claude_5m)

let cache_point_block request breakpoints hint =
  match hint with
  | None -> None
  | Some hint ->
      if not (cache_supported request) then None
      else if not (Cache.take breakpoints) then None
      else
        let ttl =
          if hint.Cache.ttl = Some "1h" && not (cache_ttl_1h request) then None
          else hint.Cache.ttl
        in
        Some
          (obj
             [
               ( "cachePoint",
                 obj
                   ([ ("type", str "default") ]
                   @
                   match ttl with
                   | Some ttl -> [ ("ttl", str ttl) ]
                   | None -> []) );
             ])

let abstract_part kind : Cache.part = { kind; cache = None }

let abstract_message = function
  | System _ ->
      { Cache.role = "system"; content = [ abstract_part "text" ]; marker = false }
  | User _ ->
      { Cache.role = "user"; content = [ abstract_part "text" ]; marker = false }
  | User_content parts ->
      {
        Cache.role = "user";
        content =
          List.map
            (function
              | Ai_core.Content_part.Text _ -> abstract_part "text"
              | Ai_core.Content_part.Media _ -> abstract_part "media")
            parts;
        marker = false;
      }
  | Assistant { text; reasoning; signature; redacted; tool_calls } ->
      {
        Cache.role = "assistant";
        content =
          (if reasoning <> None || signature <> None || redacted <> None then
             [ abstract_part "reasoning" ]
           else [])
          @ (if String.trim text <> "" then [ abstract_part "text" ] else [])
          @ List.map (fun _ -> abstract_part "tool-call") tool_calls;
        marker = false;
      }
  | Assistant_content parts ->
      {
        Cache.role = "assistant";
        content =
          List.map
            (function
              | Ai_core.Content_part.Text _ -> abstract_part "text"
              | Ai_core.Content_part.Media _ -> abstract_part "media")
            parts;
        marker = false;
      }
  | Tool_result _ | Tool_result_content _ ->
      {
        Cache.role = "tool";
        content = [ abstract_part "tool-result" ];
        marker = false;
      }

let cache_placement request : Cache.manual =
  let system =
    List.filter (fun s -> String.trim s <> "") request.system
  in
  Cache.manual_of_applied
    (Cache.apply
       (Cache.with_manual
          {
            Cache.tools =
              List.map
                (fun (tool : tool) ->
                  Cache.Tool { name = tool.name; cache = None })
                request.tools;
            system = List.map (fun _ -> abstract_part "text") system;
            messages = List.map abstract_message request.messages;
            cache = request.cache;
            explicit = explicit_of_request request;
          }
          request.cache_manual))

(* Budget order tools -> system -> messages; reasoning parts never
   emit a cachePoint. *)
let cache_markers request =
  let placed = cache_placement request in
  let breakpoints = Cache.new_breakpoints () in
  let tool_markers =
    List.mapi
      (fun index _ ->
        cache_point_block request breakpoints
          (List.assoc_opt index placed.tool_hints))
      request.tools
  in
  let system =
    List.filter (fun s -> String.trim s <> "") request.system
  in
  let system_markers =
    List.mapi
      (fun index _ ->
        cache_point_block request breakpoints
          (List.assoc_opt index placed.system_hints))
      system
  in
  let message_markers =
    List.mapi
      (fun message_index message ->
        (abstract_message message).Cache.content
        |> List.mapi (fun part_index (part : Cache.part) ->
               if part.kind = "reasoning" then None
               else
                 cache_point_block request breakpoints
                   (List.assoc_opt (message_index, part_index) placed.message_hints)))
      request.messages
  in
  (tool_markers, system_markers, message_markers)

let with_cache_point marker blocks =
  match marker with Some block -> blocks @ [ block ] | None -> blocks

let lower_message_cached state marker_of = function
  | System text ->
      if String.trim text = "" then None
      else
        Some
          (obj
             [
               ("role", str "user");
               ( "content",
                 Message.Array
                   (with_cache_point (marker_of 0)
                      [ text_block (Provider_openai.wrap_system_update text) ]) );
             ])
  | User text ->
      if String.trim text = "" then None
      else
        Some
          (obj
             [
               ("role", str "user");
               ( "content",
                 Message.Array (with_cache_point (marker_of 0) [ text_block text ]) );
             ])
  | User_content parts ->
      let blocks =
        List.concat
          (List.mapi
             (fun index part ->
               let blocks =
                 match part with
                 | Ai_core.Content_part.Text text ->
                     if String.trim text = "" then []
                     else [ text_block text ]
                 | Ai_core.Content_part.Media { asset; filename; _ } ->
                     lower_media_part state asset filename
               in
               with_cache_point (marker_of index) blocks)
             parts)
      in
      if blocks = [] then None
      else
        Some
          (obj
             [ ("role", str "user"); ("content", Message.Array blocks) ])
  | Assistant_content _ as message -> lower_message_with state message
  | Assistant { text; reasoning; signature; redacted; tool_calls } ->
      let blocks = ref [] in
      let part = ref 0 in
      let has_reasoning =
        reasoning <> None || signature <> None || redacted <> None
      in
      (match (signature, redacted) with
       | None, Some data ->
           blocks :=
             obj
               [ ("reasoningContent", obj [ ("redactedContent", str data) ]) ]
             :: !blocks
       | Some sig_, _ when String.trim sig_ <> "" ->
           blocks :=
             obj
               [
                 ( "reasoningContent",
                   obj
                     [
                       ( "reasoningText",
                         obj
                           [
                             ("text", str (Option.value reasoning ~default:""));
                             ("signature", str sig_);
                           ] );
                     ] );
               ]
             :: !blocks
       | _ -> ());
      if has_reasoning then incr part;
      if String.trim text <> "" then begin
        blocks := text_block text :: !blocks;
        (match marker_of !part with
         | Some marker -> blocks := marker :: !blocks
         | None -> ());
        incr part
      end;
      List.iter
        (fun (call : Provider_openai.tool_call) ->
          blocks :=
            obj
              [
                ( "toolUse",
                  obj
                    [
                      ("toolUseId", str call.id);
                      ("name", str (truncate_name call.name));
                      ("input", remove_empty_tool_input_keys call.input);
                    ] );
              ]
            :: !blocks;
          (match marker_of !part with
           | Some marker -> blocks := marker :: !blocks
           | None -> ());
          incr part)
        tool_calls;
      if !blocks = [] then None
      else
        Some
          (obj
             [
               ("role", str "assistant");
               ("content", Message.Array (List.rev !blocks));
             ])
  | Tool_result { id; content; json; is_error } ->
      let items =
        match json with
        | Some value -> [ obj [ ("json", value) ] ]
        | None -> [ text_block content ]
      in
      let block =
        obj
          [
            ( "toolResult",
              obj
                [
                  ("toolUseId", str id);
                  ("content", Message.Array items);
                  ( "status",
                    str (if is_error then "error" else "success") );
                ] );
          ]
      in
      Some
        (obj
           [
             ("role", str "user");
             ( "content",
               Message.Array (with_cache_point (marker_of 0) [ block ]) );
           ])
  | Tool_result_content _ as message -> (
      match lower_message_with state message with
      | None -> None
      | Some (Message.Object fields) ->
          Some
            (obj
               (List.map
                  (fun (key, value) ->
                    if key = "content" then
                      match value with
                      | Message.Array items ->
                          (key, Message.Array (with_cache_point (marker_of 0) items))
                      | other -> (key, other)
                    else (key, value))
                  fields))
      | Some other -> Some other)

(* Consecutive user turns merge, as in lowerMessages. Hoisted tool
   media flushes into the previous user turn before the next
   non-tool message and at the end. *)
let lower_messages_gen ?(model = "") lower messages =
  let state = make_media_state model in
  let role_of = function
    | Message.Object fields -> (
        match List.assoc_opt "role" fields with
        | Some (Message.String r) -> r
        | _ -> "")
    | _ -> ""
  in
  let content_of = function
    | Message.Object fields -> (
        match List.assoc_opt "content" fields with
        | Some (Message.Array items) -> items
        | _ -> [])
    | _ -> []
  in
  let merge acc lowered =
    match acc with
    | previous :: rest
      when role_of previous = "user" && role_of lowered = "user" ->
        obj
          [
            ("role", str "user");
            ( "content",
              Message.Array (content_of previous @ content_of lowered) );
          ]
        :: rest
    | _ -> lowered :: acc
  in
  let flush acc =
    if state.pending_media = [] then acc
    else
      let pending = state.pending_media in
      state.pending_media <- [];
      match acc with
      | previous :: rest when role_of previous = "user" ->
          obj
            [
              ("role", str "user");
              ("content", Message.Array (content_of previous @ pending));
            ]
          :: rest
      | _ -> acc
  in
  let acc =
    List.fold_left
      (fun acc (index, message) ->
        let acc =
          match message with
          | Tool_result _ | Tool_result_content _ -> acc
          | _ -> flush acc
        in
        match lower state index message with
        | None -> acc
        | Some lowered -> merge acc lowered)
      []
      (List.mapi (fun index message -> (index, message)) messages)
  in
  flush acc |> List.rev

let lower_messages ?model messages =
  lower_messages_gen ?model
    (fun state _index message -> lower_message_with state message)
    messages

let lower_messages_cached ?model message_markers messages =
  lower_messages_gen ?model
    (fun state index message ->
      let marker_of part =
        match List.nth_opt message_markers index with
        | Some markers -> Option.join (List.nth_opt markers part)
        | None -> None
      in
      lower_message_cached state marker_of message)
    messages

let lower_tool_spec (tool : tool) =
  let fields = [ ("name", str tool.name) ] in
  let fields =
    if String.trim tool.description <> "" then
      fields @ [ ("description", str tool.description) ]
    else fields
  in
  obj
    [
      ( "toolSpec",
        obj
          (fields
          @ [
              ( "inputSchema",
                obj [ ("json", tool.input_schema) ] );
            ]) );
    ]

let lower_tool_choice = function
  | Auto -> Some (obj [ ("auto", obj []) ])
  | None_choice -> None
  | Required -> Some (obj [ ("any", obj []) ])
  | Tool name -> Some (obj [ ("tool", obj [ ("name", str name) ]) ])

let is_nova2 model = contains model "amazon.nova-2-"

let claude_at_least model major minor =
  (* anthropic.claude-<family>-<major>-<minor> style ids *)
  let rec find i =
    if i + 7 > String.length model then None
    else if String.sub model i 7 = "claude-" then Some (i + 7)
    else find (i + 1)
  in
  match find 0 with
  | None -> false
  | Some start ->
      let rest = String.sub model start (String.length model - start) in
      let digits =
        rest |> String.split_on_char '-'
        |> List.filter_map (fun part ->
               if part <> "" && String.for_all (fun c -> c >= '0' && c <= '9') part
               then int_of_string_opt part
               else None)
      in
      (match digits with
       | m :: n :: _ -> m > major || (m = major && n >= minor)
       | [ m ] -> m > major
       | [] -> false)

let supports_adaptive_thinking model = claude_at_least model 4 6

let effort_fields model effort =
  if contains model "anthropic" then
    [ ("output_config", obj [ ("effort", str effort) ]) ]
  else if contains model "openai.gpt-oss" then
    [ ("reasoning_effort", str effort) ]
  else if contains model "openai." || contains model "xai." then
    [ ("reasoning", obj [ ("effort", str effort) ]) ]
  else
    [
      ( "reasoningConfig",
        obj
          [
            ("type", str "enabled");
            ("maxReasoningEffort", str effort);
          ] );
    ]

let fit_thinking_budget budget max_tokens =
  match max_tokens with
  | None -> budget
  | Some limit -> Provider_anthropic.fit_thinking_budget budget limit

let opt_field name value fields =
  match value with None -> fields | Some v -> fields @ [ (name, v) ]

(* bedrock-mistral-ids: Mistral models on Converse require 9-char
   alphanumeric toolUseIds (mistral-tool-id.ts projection, shared
   with Mistral Chat); other models keep ids verbatim. Valid ids
   are reserved first so hashed projections never collide. *)
let is_mistral_model model =
  let model = String.lowercase_ascii model in
  let needle = "mistral." in
  let rec go i =
    i + String.length needle <= String.length model
    && (String.sub model i (String.length needle) = needle || go (i + 1))
  in
  go 0

let project_mistral_tool_ids model messages =
  if not (is_mistral_model model) then messages
  else
    let ids =
      List.concat_map
        (function
          | Assistant { tool_calls; _ } ->
              List.map (fun (call : Provider_openai.tool_call) -> call.id) tool_calls
          | Tool_result { id; _ } -> [ id ]
          | Tool_result_content { id; _ } -> [ id ]
          | Assistant_content _ | System _ | User _ | User_content _ -> [])
        messages
    in
    let normalize = Provider_mistral.tool_id_normalizer ids in
    List.map
      (function
        | Assistant ({ tool_calls; _ } as assistant) ->
            Assistant
              {
                assistant with
                tool_calls =
                  List.map
                    (fun (call : Provider_openai.tool_call) ->
                      { call with id = normalize call.id })
                    tool_calls;
              }
        | Tool_result ({ id; _ } as result) ->
            Tool_result { result with id = normalize id }
        | Tool_result_content ({ id; _ } as result) ->
            Tool_result_content { result with id = normalize id }
        | other -> other)
      messages

let body (request : request) =
  let options = request.options in
  let max_tokens =
    if is_nova2 request.model && options.effort = Some "high" then None
    else request.max_tokens
  in
  let thinking_json =
    match options.thinking with
    | Some (Thinking_enabled budget) ->
        Some
          (obj
             [
               ("type", str "enabled");
               ( "budget_tokens",
                 Message.Int (fit_thinking_budget budget max_tokens) );
             ])
    | Some (Thinking_adaptive display) ->
        Some
          (obj
             ([ ("type", str "adaptive") ]
             |> opt_field "display" (Option.map str display)))
    | Some Thinking_disabled -> Some (obj [ ("type", str "disabled") ])
    | None ->
        if
          options.effort <> None && supports_adaptive_thinking request.model
        then Some (obj [ ("type", str "adaptive") ])
        else None
  in
  (* applyThinkingBindingDefault (bedrock-converse.ts): Claude 5.1+
     (or capability override) gains drop_block binding unless
     thinking is disabled in options or the http body overlay;
     the beta rides in the body. *)
  let thinking_json =
    let disabled =
      (match options.thinking with
       | Some Thinking_disabled -> true
       | _ -> false)
      || List.mem options.body_thinking_type
           [ Some "disabled"; Some "between_tools" ]
    in
    if
      disabled
      || not
           (Provider_anthropic.supports_thinking_block_binding
              ?capability:options.block_binding_capability request.model)
    then thinking_json
    else
      let fields =
        match thinking_json with
        | Some (Message.Object fields) -> fields
        | _ -> [ ("type", str "adaptive") ]
      in
      Some
        (obj
           (List.filter (fun (name, _) -> name <> "block_binding") fields
           @ [
               ( "block_binding",
                 obj [ ("prefix_mismatch_behavior", str "drop_block") ] );
             ]))
  in
  let has_binding =
    match thinking_json with
    | Some json -> Provider_openai.field "block_binding" json <> None
    | None -> false
  in
  let additional =
    []
    |> opt_field "top_k" (Option.map (fun v -> Message.Int v) request.top_k)
    |> opt_field "thinking" thinking_json
    |> fun fields ->
    (match options.effort with
     | None -> fields
     | Some effort -> fields @ effort_fields request.model effort)
    |> opt_field "anthropic_beta"
         (if has_binding then
            Some
              (Message.Array
                 [ str Provider_anthropic.thinking_binding_beta ])
          else None)
  in
  let inference =
    if
      max_tokens = None && request.temperature = None && request.top_p = None
      && (request.stop_sequences = None || request.stop_sequences = Some [])
    then None
    else
      Some
        (obj
           ([]
           |> opt_field "maxTokens"
                (Option.map (fun v -> Message.Int v) max_tokens)
           |> opt_field "temperature"
                (Option.map (fun v -> Message.Float v) request.temperature)
           |> opt_field "topP"
                (Option.map (fun v -> Message.Float v) request.top_p)
           |> opt_field "stopSequences"
                (Option.map
                   (fun ss -> Message.Array (List.map str ss))
                   request.stop_sequences)))
  in
  let tool_markers, system_markers, message_markers = cache_markers request in
  let tool_config =
    match request.tools with
    | [] -> None
    | tools ->
        Some
          (obj
             ([ ( "tools",
                  Message.Array
                    (List.concat_map
                       (fun (index, tool) ->
                         lower_tool_spec tool
                         ::
                         (match List.nth_opt tool_markers index with
                          | Some (Some marker) -> [ marker ]
                          | _ -> []))
                       (List.mapi (fun index tool -> (index, tool)) tools)) ) ]
             |> opt_field "toolChoice"
                  (Option.bind request.tool_choice lower_tool_choice)))
  in
  let system =
    request.system
    |> List.filter (fun s -> String.trim s <> "")
    |> List.mapi (fun index text ->
           text_block text
           ::
           (match List.nth_opt system_markers index with
            | Some (Some marker) -> [ marker ]
            | _ -> []))
    |> List.concat
  in
  obj
    ([ ("modelId", str request.model);
       ( "messages",
         Message.Array
           (lower_messages_cached ~model:request.model message_markers
              (project_mistral_tool_ids request.model request.messages)) ) ]
    |> opt_field "system"
         (if system = [] then None else Some (Message.Array system))
    |> opt_field "inferenceConfig" inference
    |> opt_field "toolConfig" tool_config
    |> opt_field "additionalModelRequestFields"
         (if additional = [] then None else Some (obj additional))
    |> opt_field "serviceTier"
         (Option.map
            (fun tier -> obj [ ("type", str tier) ])
            options.service_tier)
    |> opt_field "guardrailConfig"
         (Option.map
            (fun (identifier, version, trace, mode) ->
              obj
                ([ ("guardrailIdentifier", str identifier);
                   ("guardrailVersion", str version) ]
                |> opt_field "trace" (Option.map str trace)
                |> opt_field "streamProcessingMode" (Option.map str mode)))
            options.guardrail)
    |> opt_field "outputConfig"
         (Option.map
            (fun (type_, schema, name, description) ->
              obj
                [
                  ( "textFormat",
                    obj
                      [
                        ("type", str type_);
                        ( "structure",
                          obj
                            [
                              ( "jsonSchema",
                                obj
                                  ([]
                                  |> opt_field "name" (Option.map str name)
                                  |> opt_field "description"
                                       (Option.map str description)
                                  |> opt_field "schema"
                                       (Some
                                          (str
                                             (Provider_openai.json_to_string
                                                schema)))) );
                            ] );
                      ] );
                ])
            options.output_format)
    |> opt_field "requestMetadata"
         (Option.map
            (fun pairs -> obj (List.map (fun (k, v) -> (k, str v)) pairs))
            options.request_metadata))

(* --- error classification (provider-error.ts bedrock cases) --- *)

let classify ~message ?status ?code:_ ?raw_body () =
  (* bedrock-converse.ts: only message/status/rawBody reach
     classifyProviderFailure; the exception type enters codes via
     the raw body's exception.type, never as an injected code. *)
  Provider_openai.classify ~message ?status ?raw_body ()

(* --- AWS event-stream framing (bedrock-event-stream.ts) --- *)

let crc32 text =
  let table =
    Array.init 256 (fun i ->
        let c = ref (Int32.of_int i) in
        for _ = 1 to 8 do
          c :=
            if Int32.logand !c 1l <> 0l then
              Int32.logxor 0xedb88320l (Int32.shift_right_logical !c 1)
            else Int32.shift_right_logical !c 1
        done;
        !c)
  in
  let crc = ref 0xffffffffl in
  String.iter
    (fun ch ->
      let index =
        Int32.to_int
          (Int32.logand (Int32.logxor !crc (Int32.of_int (Char.code ch))) 0xffl)
      in
      crc := Int32.logxor table.(index) (Int32.shift_right_logical !crc 8))
    text;
  Int32.logxor !crc 0xffffffffl

let be32 text offset =
  let byte i = Char.code text.[offset + i] in
  Int32.logor
    (Int32.shift_left (Int32.of_int (byte 0)) 24)
    (Int32.logor
       (Int32.shift_left (Int32.of_int (byte 1)) 16)
       (Int32.logor
          (Int32.shift_left (Int32.of_int (byte 2)) 8)
          (Int32.of_int (byte 3))))

let put_be32 buf value =
  for i = 3 downto 0 do
    Buffer.add_char buf
      (Char.chr
         (Int32.to_int
            (Int32.logand
               (Int32.shift_right_logical value (i * 8))
               0xffl)))
  done

(* Encode one frame; used for mock fixtures and round-trip tests. *)
let encode_frame ~headers payload =
  let headers_buf = Buffer.create 64 in
  List.iter
    (fun (name, value) ->
      Buffer.add_char headers_buf (Char.chr (String.length name));
      Buffer.add_string headers_buf name;
      Buffer.add_char headers_buf '\007';
      (* string header type *)
      Buffer.add_char headers_buf (Char.chr (String.length value lsr 8));
      Buffer.add_char headers_buf (Char.chr (String.length value land 0xff));
      Buffer.add_string headers_buf value)
    headers;
  let headers_bytes = Buffer.contents headers_buf in
  let total = 12 + String.length headers_bytes + String.length payload + 4 in
  let prelude = Buffer.create 12 in
  put_be32 prelude (Int32.of_int total);
  put_be32 prelude (Int32.of_int (String.length headers_bytes));
  let prelude_bytes = Buffer.contents prelude in
  let frame = Buffer.create total in
  Buffer.add_string frame prelude_bytes;
  put_be32 frame (crc32 prelude_bytes);
  Buffer.add_string frame headers_bytes;
  Buffer.add_string frame payload;
  let without_crc = Buffer.contents frame in
  put_be32 frame (crc32 without_crc);
  Buffer.contents frame

type frame = {
  message_type : string option;
  event_type : string option;
  headers : (string * string) list;
  payload : string;
}

let decode_headers bytes =
  let len = String.length bytes in
  let rec loop offset acc =
    if offset >= len then Ok (List.rev acc)
    else
      let name_len = Char.code bytes.[offset] in
      if offset + 1 + name_len >= len then
        Error "truncated event-stream header"
      else
        let name = String.sub bytes (offset + 1) name_len in
        let type_offset = offset + 1 + name_len in
        let header_type = Char.code bytes.[type_offset] in
        let value_offset = type_offset + 1 in
        match header_type with
        | 0 -> loop value_offset ((name, "true") :: acc)
        | 1 -> loop value_offset ((name, "false") :: acc)
        | 2 ->
            if value_offset + 1 > len then Error "truncated header"
            else
              loop (value_offset + 1)
                ((name, string_of_int (Char.code bytes.[value_offset])) :: acc)
        | 3 ->
            if value_offset + 2 > len then Error "truncated header"
            else
              loop (value_offset + 2)
                ( ( name,
                    string_of_int
                      ((Char.code bytes.[value_offset] lsl 8)
                      lor Char.code bytes.[value_offset + 1]) )
                  :: acc )
        | 4 ->
            if value_offset + 4 > len then Error "truncated header"
            else
              loop (value_offset + 4)
                ((name, Int32.to_string (be32 bytes value_offset)) :: acc)
        | 5 | 8 ->
            if value_offset + 8 > len then Error "truncated header"
            else loop (value_offset + 8) ((name, "") :: acc)
        | 6 ->
            if value_offset + 2 > len then Error "truncated header"
            else
              let vlen =
                (Char.code bytes.[value_offset] lsl 8)
                lor Char.code bytes.[value_offset + 1]
              in
              if value_offset + 2 + vlen > len then Error "truncated header"
              else
                loop
                  (value_offset + 2 + vlen)
                  ((name, String.sub bytes (value_offset + 2) vlen) :: acc)
        | 7 ->
            if value_offset + 2 > len then Error "truncated header"
            else
              let vlen =
                (Char.code bytes.[value_offset] lsl 8)
                lor Char.code bytes.[value_offset + 1]
              in
              if value_offset + 2 + vlen > len then Error "truncated header"
              else
                loop
                  (value_offset + 2 + vlen)
                  ((name, String.sub bytes (value_offset + 2) vlen) :: acc)
        | 9 ->
            if value_offset + 16 > len then Error "truncated header"
            else loop (value_offset + 16) ((name, "") :: acc)
        | _ -> Error (Printf.sprintf "unknown header type %d" header_type)
  in
  loop 0 []

type frame_decoder = { mutable buffer : string }

let create_frame_decoder () = { buffer = "" }

let frame_error message =
  {
    Provider_openai.message =
      "Failed to decode Bedrock Converse event-stream frame: " ^ message;
    problem = "unknown";
    status = None;
    code = None; retry_after_ms = None; body = None; http = None; cause = None;
  }

let feed_frames decoder chunk =
  decoder.buffer <- decoder.buffer ^ chunk;
  let frames = ref [] in
  let rec loop () =
    let buf = decoder.buffer in
    if String.length buf < 4 then Ok (List.rev !frames)
    else
      let total = Int32.to_int (be32 buf 0) in
      if total < 16 then Error (frame_error "frame length too small")
      else if String.length buf < total then Ok (List.rev !frames)
      else
        let frame_bytes = String.sub buf 0 total in
        decoder.buffer <-
          String.sub buf total (String.length buf - total);
        let headers_len = Int32.to_int (be32 frame_bytes 4) in
        if crc32 (String.sub frame_bytes 0 8) <> be32 frame_bytes 8 then
          Error (frame_error "prelude CRC mismatch")
        else if
          crc32 (String.sub frame_bytes 0 (total - 4))
          <> be32 frame_bytes (total - 4)
        then Error (frame_error "message CRC mismatch")
        else if 12 + headers_len > total - 4 then
          Error (frame_error "headers exceed frame")
        else
          match
            decode_headers (String.sub frame_bytes 12 headers_len)
          with
          | Error message -> Error (frame_error message)
          | Ok headers ->
              let payload =
                String.sub frame_bytes (12 + headers_len)
                  (total - 4 - 12 - headers_len)
              in
              let message_type = List.assoc_opt ":message-type" headers in
              (match message_type with
               | Some "error" ->
                   let code = List.assoc_opt ":error-code" headers in
                   let message = List.assoc_opt ":error-message" headers in
                   let text =
                     match (code, message) with
                     | Some c, Some m -> c ^ ": " ^ m
                     | Some c, None -> c
                     | None, Some m -> m
                     | None, None -> "Bedrock Converse event-stream error"
                   in
                   (* bedrock-event-stream.ts: framing errors are
                      InvalidOutput (eventError), body retained. *)
                   Error
                     {
                       Provider_openai.message = text;
                       problem = "invalid-output";
                       status = None;
                       code;
                       retry_after_ms = None;
                       body = Some payload;
                       http = None;
                       cause = None;
                     }
               | _ ->
                   let event_type =
                     match message_type with
                     | Some "event" -> List.assoc_opt ":event-type" headers
                     | Some "exception" ->
                         List.assoc_opt ":exception-type" headers
                     | _ -> None
                   in
                   frames :=
                     { message_type; event_type; headers; payload }
                     :: !frames;
                   loop ())
  in
  loop ()

let finish_frames decoder =
  if decoder.buffer = "" then Ok []
  else
    Error
      {
        Provider_openai.message =
          Printf.sprintf
            "Incomplete Bedrock Converse event-stream frame: %d buffered \
             bytes remain at end of stream"
            (String.length decoder.buffer);
        problem = "incomplete-stream";
        status = None;
        code = None; retry_after_ms = None; body = None; http = None; cause = None;
      }

(* Wrap a frame payload under its event type, dropping the padding
   [p] field, as decodeFrames does in the original. *)
let frame_to_json (frame : frame) =
  match frame.event_type with
  | None -> Ok None
  | Some _ when frame.payload = "" -> Ok None
  | Some event_type -> (
      match Stream.Json.parse_opt frame.payload with
      | Some (Message.Object fields) ->
          let fields = List.filter (fun (k, _) -> k <> "p") fields in
          if frame.message_type = Some "exception" then
            Ok
              (Some
                 (obj
                    [
                      ( "exception",
                        obj
                          [
                            ("type", str event_type);
                            ("details", obj fields);
                          ] );
                    ]))
          else Ok (Some (obj [ (event_type, obj fields) ]))
      | _ ->
          Error
            {
              Provider_openai.message =
                "Failed to parse Bedrock Converse event-stream payload";
              problem = "invalid-output";
              status = None;
              code = None; retry_after_ms = None; body = Some frame.payload; http = None; cause = None;
            })

(* --- base64 (redacted reasoning content) --- *)

let base64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode text =
  let buf = Buffer.create ((String.length text + 2) / 3 * 4) in
  let n = String.length text in
  let rec loop i =
    if i < n then begin
      let b0 = Char.code text.[i] in
      let b1 = if i + 1 < n then Char.code text.[i + 1] else 0 in
      let b2 = if i + 2 < n then Char.code text.[i + 2] else 0 in
      Buffer.add_char buf base64_alphabet.[b0 lsr 2];
      Buffer.add_char buf base64_alphabet.[((b0 land 3) lsl 4) lor (b1 lsr 4)];
      Buffer.add_char buf
        (if i + 1 < n then
           base64_alphabet.[((b1 land 15) lsl 2) lor (b2 lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < n then base64_alphabet.[b2 land 63] else '=');
      loop (i + 3)
    end
  in
  loop 0;
  Buffer.contents buf

let base64_decode text =
  let value c =
    match String.index_opt base64_alphabet c with
    | Some i -> i
    | None -> -1
  in
  let clean =
    String.to_seq text
    |> Seq.filter (fun c -> c <> '=' && c <> '\n' && c <> '\r' && c <> ' ')
    |> String.of_seq
  in
  let n = String.length clean in
  if String.exists (fun c -> value c < 0) clean then None
  else
    let buf = Buffer.create (n * 3 / 4) in
    let rec loop i =
      if i < n then begin
        let v j = if j < n then value clean.[j] else 0 in
        Buffer.add_char buf (Char.chr ((v i lsl 2) lor (v (i + 1) lsr 4)));
        if i + 2 < n then
          Buffer.add_char buf
            (Char.chr (((v (i + 1) land 15) lsl 4) lor (v (i + 2) lsr 2)));
        if i + 3 < n then
          Buffer.add_char buf
            (Char.chr (((v (i + 2) land 3) lsl 6) lor v (i + 3)));
        loop (i + 4)
      end
    in
    loop 0;
    Some (Buffer.contents buf)

(* --- stream event mapping (bedrock-converse.ts step/onHalt) --- *)

let map_finish_reason = function
  | "end_turn" | "stop_sequence" -> Turn.Stop
  | "max_tokens" | "model_context_window_exceeded" -> Turn.Length
  | "tool_use" -> Turn.Tool_calls
  | "content_filtered" | "guardrail_intervened" -> Turn.Content_filter
  | _ -> Turn.Unknown

let map_usage usage_json =
  match usage_json with
  | None | Some Message.Null -> None
  | Some usage ->
      let non_cached = float_field "inputTokens" usage in
      let cache_read = float_field "cacheReadInputTokens" usage in
      let cache_write = float_field "cacheWriteInputTokens" usage in
      let input =
        Provider_openai.sum_tokens [ non_cached; cache_read; cache_write ]
      in
      let output = float_field "outputTokens" usage in
      let total =
        match float_field "totalTokens" usage with
        | Some _ as t -> t
        | None -> Provider_openai.sum_tokens [ input; output ]
      in
      Some
        {
          Turn.empty_usage with
          inputTokens = input;
          outputTokens = output;
          nonCachedInputTokens = non_cached;
          cacheReadInputTokens = cache_read;
          cacheWriteInputTokens = cache_write;
          totalTokens = total;
        }

type tool_state = { id : string; name : string; input : Buffer.t }

type parser = {
  metadata_key : string;
  include_raw : bool;
  tools : (int, tool_state) Hashtbl.t;
  open_text : (int, unit) Hashtbl.t;
  open_reasoning : (int, unit) Hashtbl.t;
  signatures : (int, string) Hashtbl.t;
  redacted : (int, string list) Hashtbl.t;
  mutable finish : Turn.finish_details option;
  mutable usage : Turn.usage option;
  mutable has_tool_calls : bool;
  mutable finished : bool;
}

let create_parser ?(metadata_key = metadata_key) ?(include_raw = false) () =
  {
    metadata_key;
    include_raw;
    tools = Hashtbl.create 8;
    open_text = Hashtbl.create 8;
    open_reasoning = Hashtbl.create 8;
    signatures = Hashtbl.create 8;
    redacted = Hashtbl.create 8;
    finish = None;
    usage = None;
    has_tool_calls = false;
    finished = false;
  }

let native parser fields = Some [ (parser.metadata_key, obj fields) ]

let finish_tool_events parser index tool =
  Hashtbl.remove parser.tools index;
  let raw = Buffer.contents tool.input in
  let parsed =
    if String.trim raw = "" then Some (Message.Object [])
    else Stream.Json.parse_opt raw
  in
  parser.has_tool_calls <- true;
  let call =
    match parsed with
    | Some input ->
        Turn.Tool_call
          {
            id = tool.id;
            name = tool.name;
            namespace = None;
            input;
            providerExecuted = None;
            native = None;
          }
    | None ->
        Turn.Tool_input_error
          { id = tool.id; name = tool.name; namespace = None; raw }
  in
  [
    Turn.Tool_input_end
      { id = tool.id; name = tool.name; namespace = None; native = None };
    call;
  ]

let step_inner parser json =
  let sub name = field name json in
  match sub "exception" with
  | Some exception_ ->
      let details =
        Option.value (field "details" exception_) ~default:(Message.Object [])
      in
      let message =
        match string_field "message" details with
        | Some m -> m
        | None -> (
            match string_field "originalMessage" details with
            | Some m -> m
            | None -> "Bedrock Converse stream error")
      in
      let status =
        Option.map int_of_float (float_field "originalStatusCode" details)
      in
      Error
        (classify ~message ?status
           ?code:(string_field "type" exception_)
           ~raw_body:(Provider_openai.json_to_string json) ())
  | None -> (
      match sub "contentBlockStart" with
      | Some start -> (
          let index =
            Option.value (int_field "contentBlockIndex" start) ~default:0
          in
          match
            Option.bind (field "start" start) (field "toolUse")
          with
          | Some tool_use ->
              let id =
                Option.value (string_field "toolUseId" tool_use) ~default:""
              in
              let name =
                Option.value (string_field "name" tool_use) ~default:""
              in
              Hashtbl.replace parser.tools index
                { id; name; input = Buffer.create 64 };
              Ok
                [
                  Turn.Tool_input_start
                    {
                      id;
                      name;
                      namespace = None;
                      providerExecuted = None;
                      native = None;
                    };
                ]
          | None -> Ok [])
      | None -> (
          match sub "contentBlockDelta" with
          | Some delta_json -> (
              let index =
                Option.value
                  (int_field "contentBlockIndex" delta_json)
                  ~default:0
              in
              let delta =
                Option.value (field "delta" delta_json)
                  ~default:(Message.Object [])
              in
              match string_field "text" delta with
              | Some text when text <> "" ->
                  let id = Printf.sprintf "text-%d" index in
                  let events =
                    if Hashtbl.mem parser.open_text index then []
                    else begin
                      Hashtbl.replace parser.open_text index ();
                      [ Turn.Text_start { id; native = None } ]
                    end
                  in
                  Ok (events @ [ Turn.Text_delta { id; text; native = None } ])
              | _ -> (
                  match field "reasoningContent" delta with
                  | Some reasoning -> (
                      let id = Printf.sprintf "reasoning-%d" index in
                      let signature = string_field "signature" reasoning in
                      (match signature with
                       | Some s -> Hashtbl.replace parser.signatures index s
                       | None -> ());
                      let redacted_chunk =
                        match string_field "redactedContent" reasoning with
                        | None -> Ok None
                        | Some encoded -> (
                            match base64_decode encoded with
                            | Some bytes -> Ok (Some bytes)
                            | None ->
                                Error
                                  {
                                    Provider_openai.message =
                                      "Bedrock Converse \
                                       reasoningContent.redactedContent \
                                       contains invalid base64 data";
                                    problem = "unknown";
                                    status = None;
                                    code = None; retry_after_ms = None; body = None; http = None; cause = None;
                                  })
                      in
                      match redacted_chunk with
                      | Error e -> Error e
                      | Ok chunk ->
                          (match chunk with
                           | Some bytes ->
                               let existing =
                                 Option.value
                                   (Hashtbl.find_opt parser.redacted index)
                                   ~default:[]
                               in
                               Hashtbl.replace parser.redacted index
                                 (existing @ [ bytes ])
                           | None -> ());
                          let text = string_field "text" reasoning in
                          let data = string_field "data" reasoning in
                          let events =
                            if Hashtbl.mem parser.open_reasoning index then []
                            else if text <> None || signature <> None
                                    || chunk <> None || data <> None
                            then begin
                              Hashtbl.replace parser.open_reasoning index ();
                              [ Turn.Reasoning_start { id; native = None } ]
                            end
                            else []
                          in
                          let events =
                            match text with
                            | Some t when t <> "" ->
                                events
                                @ [
                                    Turn.Reasoning_delta
                                      { id; text = t; native = None };
                                  ]
                            | _ -> events
                          in
                          Ok events)
                  | None -> (
                      match
                        Option.bind (field "toolUse" delta)
                          (string_field "input")
                      with
                      | Some input -> (
                          match Hashtbl.find_opt parser.tools index with
                          | None -> Ok []
                          | Some tool ->
                              Buffer.add_string tool.input input;
                              Ok
                                [
                                  Turn.Tool_input_delta
                                    {
                                      id = tool.id;
                                      name = tool.name;
                                      namespace = None;
                                      text = input;
                                    };
                                ])
                      | None -> Ok [])))
          | None -> (
              match sub "contentBlockStop" with
              | Some stop ->
                  let index =
                    Option.value (int_field "contentBlockIndex" stop)
                      ~default:0
                  in
                  (match Hashtbl.find_opt parser.tools index with
                   | Some tool -> Ok (finish_tool_events parser index tool)
                   | None ->
                       let events = ref [] in
                       if Hashtbl.mem parser.open_text index then begin
                         Hashtbl.remove parser.open_text index;
                         events :=
                           Turn.Text_end
                             {
                               id = Printf.sprintf "text-%d" index;
                               text = None;
                               native = None;
                             }
                           :: !events
                       end;
                       if Hashtbl.mem parser.open_reasoning index then begin
                         Hashtbl.remove parser.open_reasoning index;
                         let native_ =
                           match Hashtbl.find_opt parser.signatures index with
                           | Some signature ->
                               Hashtbl.remove parser.signatures index;
                               native parser [ ("signature", str signature) ]
                           | None -> (
                               match Hashtbl.find_opt parser.redacted index with
                               | Some chunks ->
                                   Hashtbl.remove parser.redacted index;
                                   native parser
                                     [
                                       ( "redactedData",
                                         str
                                           (base64_encode
                                              (String.concat "" chunks)) );
                                     ]
                               | None -> None)
                         in
                         events :=
                           Turn.Reasoning_end
                             {
                               id = Printf.sprintf "reasoning-%d" index;
                               text = None;
                               native = native_;
                             }
                           :: !events
                       end;
                       Ok (List.rev !events))
              | None -> (
                  match sub "messageStop" with
                  | Some stop ->
                      let reason =
                        Option.value (string_field "stopReason" stop)
                          ~default:""
                      in
                      if
                        reason = "malformed_model_output"
                        || reason = "malformed_tool_use"
                      then
                        Error
                          {
                            Provider_openai.message =
                              "Bedrock Converse stopped with " ^ reason;
                            problem = "unknown";
                            status = None;
                            code = None; retry_after_ms = None; body = None; http = None; cause = None;
                          }
                      else begin
                        parser.finish <-
                          Some
                            {
                              Turn.reason = map_finish_reason reason;
                              detail = None;
                              raw = Some reason;
                            };
                        Ok []
                      end
                  | None -> (
                      match sub "metadata" with
                      | Some metadata ->
                          (match map_usage (field "usage" metadata) with
                           | Some usage -> parser.usage <- Some usage
                           | None -> ());
                          Ok []
                      | None -> Ok [])))))

(* onHalt: exactly one finish once messageStop arrived; stop with
   tool calls becomes tool-calls. *)
let finish_events parser =
  match parser.finish with
  | None -> []
  | Some finish ->
      if parser.finished then []
      else begin
        parser.finished <- true;
        let reason =
          if finish.reason = Turn.Stop && parser.has_tool_calls then
            Turn.Tool_calls
          else finish.reason
        in
        [
          Turn.Finish
            {
              finish = { finish with reason };
              usage = parser.usage;
              native = None;
            };
        ]
      end

(* Bedrock frames arrive as decoded event-stream JSON objects;
   includeRaw emits that object before its events. *)
let step parser json =
  match step_inner parser json with
  | Ok events when parser.include_raw -> Ok (Turn.Raw json :: events)
  | result -> result

let parse_event_stream ?metadata_key ?include_raw bytes =
  let parser = create_parser ?metadata_key ?include_raw () in
  let decoder = create_frame_decoder () in
  match feed_frames decoder bytes with
  | Error e -> Error e
  | Ok frames -> (
      match finish_frames decoder with
      | Error e -> Error e
      | Ok _ ->
          let rec loop acc = function
            | [] -> Ok (List.concat (List.rev acc) @ finish_events parser)
            | frame :: rest -> (
                match frame_to_json frame with
                | Error e -> Error e
                | Ok None -> loop acc rest
                | Ok (Some json) -> (
                    match step parser json with
                    | Error e -> Error e
                    | Ok events -> loop (events :: acc) rest))
          in
          loop [] frames)

(* --- Google Vertex (providers/google-vertex.ts) --- *)

module Vertex = struct
  let provider_id = "google-vertex"
  let metadata_key = "vertex"
  let express_base_url = "https://aiplatform.googleapis.com/v1/publishers/google"
  let anthropic_version = "vertex-2023-10-16"

  let host location =
    if location = "global" then "aiplatform.googleapis.com"
    else if location = "eu" || location = "us" then
      Printf.sprintf "aiplatform.%s.rep.googleapis.com" location
    else Printf.sprintf "%s-aiplatform.googleapis.com" location

  let resolve_location ?location ~env () =
    match location with
    | Some l -> l
    | None ->
        [ "GOOGLE_VERTEX_LOCATION"; "GOOGLE_CLOUD_LOCATION"; "VERTEX_LOCATION" ]
        |> List.find_map (fun name -> List.assoc_opt name env)
        |> Option.value ~default:"global"

  let resolve_project ?project ~env () =
    match project with
    | Some _ as p -> p
    | None ->
        [
          "GOOGLE_VERTEX_PROJECT"; "GOOGLE_CLOUD_PROJECT"; "GCP_PROJECT";
          "GCLOUD_PROJECT";
        ]
        |> List.find_map (fun name -> List.assoc_opt name env)

  let tuned model_id =
    String.length model_id >= 10
    && String.sub model_id 0 10 = "endpoints/"

  let publisher_base_url ?base_url ?api_key ~project ~location ~model_id () =
    if Option.is_some api_key && tuned model_id then
      Error
        (Provider_openai.classify
           ~message:
             "Google Vertex tuned models do not support Express Mode API keys"
           ())
    else
      match base_url with
      | Some url -> Ok url
      | None -> (
          match api_key with
          | Some key when key <> "" -> Ok express_base_url
          | _ -> (
              match project with
              | None ->
                  Error
                    (Provider_openai.classify
                       ~message:
                         "Google Vertex requires a project when baseURL is \
                          not configured"
                       ())
              | Some project ->
                  Ok
                    (Printf.sprintf
                       "https://%s/v1beta1/projects/%s/locations/%s%s"
                       (host location) project location
                       (if tuned model_id then "" else "/publishers/google"))))

  let gemini_path model_id =
    Printf.sprintf "/%s:streamGenerateContent?alt=sse"
      (if tuned model_id then model_id else "models/" ^ model_id)

  let messages_base_url ?base_url ~project ~location () =
    match base_url with
    | Some url -> Ok url
    | None -> (
        match project with
        | None ->
            Error
              (Provider_openai.classify
                 ~message:
                   "Google Vertex requires a project when baseURL is not \
                    configured"
                 ())
        | Some project ->
            Ok
              (Printf.sprintf
                 "https://%s/v1/projects/%s/locations/%s/publishers/anthropic/models"
                 (host location) project location))

  let messages_path model_id =
    Printf.sprintf "/%s:streamRawPredict" model_id

  (* Mistral on Vertex (google-vertex.ts): Mistral chat body, model
     included, through publishers/mistralai streamRawPredict;
     Vertex rejects prompt_cache_key, so it is omitted. *)
  let mistral_base_url ?base_url ~project ~location () =
    match base_url with
    | Some url -> Ok url
    | None -> (
        match project with
        | None ->
            Error
              (Provider_openai.classify
                 ~message:
                   "Google Vertex requires a project when baseURL is not \
                    configured"
                 ())
        | Some project ->
            Ok
              (Printf.sprintf
                 "https://%s/v1/projects/%s/locations/%s/publishers/mistralai/models"
                 (host location) project location))

  let mistral_path model_id =
    Printf.sprintf "/%s:streamRawPredict" model_id

  let mistral_body (request : Provider_mistral.request) =
    match Provider_mistral.body request with
    | Ok (Message.Object fields) ->
        Ok
          (obj
             (List.filter (fun (k, _) -> k <> "prompt_cache_key") fields))
    | other -> other

  let openapi_base_url ~project ~location =
    Printf.sprintf
      "https://aiplatform.googleapis.com/v1/projects/%s/locations/%s/endpoints/openapi"
      project location

  (* Interactions (google-vertex.ts): Express Mode keys address the
     location alone; project credentials address the project. The
     caller appends /interactions?alt=sse. *)
  let interactions_base_url ?base_url ?api_key ~project ~location () =
    match base_url with
    | Some url -> Ok url
    | None -> (
        match api_key with
        | Some _ ->
            Ok
              (Printf.sprintf "https://%s/v1beta1/locations/%s" (host location)
                 location)
        | None -> (
            match project with
            | None ->
                Error
                  (Provider_openai.classify
                     ~message:
                       "Google Vertex requires a project when baseURL is \
                        not configured"
                     ())
            | Some project ->
                Ok
                  (Printf.sprintf
                     "https://%s/v1beta1/projects/%s/locations/%s"
                     (host location) project location)))

  (* Anthropic Messages body without [model], plus anthropic_version. *)
  let messages_body (request : Provider_anthropic.request) =
    match Provider_anthropic.body request with
    | Message.Object fields ->
        obj
          (List.filter (fun (k, _) -> k <> "model") fields
          @ [ ("anthropic_version", str anthropic_version) ])
    | other -> other

  type auth_plan =
    | Express_api_key of string
    | OAuth_bearer of string
    | Application_default_credentials
    | No_auth

  (* apiKey and accessToken cannot combine; an explicit project or
     location selects Google credentials over an ambient API key. *)
  let resolve_auth ?access_token ?api_key ?project ?location ~env () =
    match (api_key, access_token) with
    | Some _, Some _ ->
        Error
          (Provider_openai.classify
             ~message:
               "Google Vertex apiKey cannot be combined with accessToken or \
                auth"
             ())
    | _ -> (
        match access_token with
        | Some token -> Ok (OAuth_bearer token)
        | None -> (
            match api_key with
            | Some key -> Ok (Express_api_key key)
            | None ->
                if project <> None || location <> None then
                  Ok Application_default_credentials
                else
                  match List.assoc_opt "GOOGLE_VERTEX_API_KEY" env with
                  | Some key -> Ok (Express_api_key key)
                  | None -> Ok Application_default_credentials))

  let auth_headers = function
    | Express_api_key key -> [ ("x-goog-api-key", key) ]
    | OAuth_bearer token -> [ ("authorization", "Bearer " ^ token) ]
    | Application_default_credentials -> []
    | No_auth -> []

  let oauth_only_error label =
    Provider_openai.classify
      ~message:(Printf.sprintf "Google Vertex %s does not support API keys" label)
      ()
end
