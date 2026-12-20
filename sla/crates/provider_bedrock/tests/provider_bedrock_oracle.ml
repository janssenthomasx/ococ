(* Differential oracle for provider_bedrock: runs the real
   lib/provider_bedrock.ml (with mirror stubs for its unported
   dependencies) and prints the same canonical lines as
   provider_bedrock_harness.sla. *)

module M = Provider_bedrock
module V = M.Vertex

let line s = print_endline s
let case label = line ("== " ^ label)

let esc s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      let b = Char.code c in
      if b = 34 then Buffer.add_string buf "\\\""
      else if b = 92 then Buffer.add_string buf "\\\\"
      else if b = 10 then Buffer.add_string buf "\\n"
      else if b = 13 then Buffer.add_string buf "\\r"
      else if b = 9 then Buffer.add_string buf "\\t"
      else if b < 32 || b >= 127 then
        Buffer.add_string buf (Printf.sprintf "\\%03d" b)
      else Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let hex16 f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let hex_of_string s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let rec show_json = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> string_of_int i
  | Message.Float f -> "F" ^ hex16 f
  | Message.String s -> esc s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map show_json items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ show_json v) fields)
      ^ "}"

let opt_str = function Some s -> esc s | None -> "-"
let opt_i64 = function Some i -> string_of_int i | None -> "-"
let opt_f64 = function Some f -> "F" ^ hex16 f | None -> "-"
let bool_s b = if b then "true" else "false"
let opt_json = function Some j -> show_json j | None -> "-"

let show_http = function
  | None -> "-"
  | Some (h : Provider_error.http_context) ->
      "http(" ^ esc h.url ^ "," ^ string_of_int h.status ^ ",["
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) h.headers)
      ^ "])"

let show_error (e : Provider_openai.error) =
  "ERR(msg=" ^ esc e.message ^ ",problem=" ^ esc e.problem ^ ",status="
  ^ opt_i64 e.status ^ ",code=" ^ opt_str e.code ^ ",retry="
  ^ opt_i64 e.retry_after_ms ^ ",body=" ^ opt_str e.body ^ ",http="
  ^ show_http e.http ^ ",cause=" ^ opt_str e.cause ^ ")"

let show_res_json = function
  | Ok j -> "OK " ^ show_json j
  | Error e -> show_error e

let show_res_str = function
  | Ok s -> "OK " ^ esc s
  | Error e -> show_error e

let show_res_list = function
  | Ok js -> "OK [" ^ String.concat "," (List.map show_json js) ^ "]"
  | Error e -> show_error e

let show_usage = function
  | None -> "-"
  | Some (u : Turn.usage) ->
      "usage(ctx=" ^ opt_f64 u.contextTokens ^ ",in=" ^ opt_f64 u.inputTokens
      ^ ",out=" ^ opt_f64 u.outputTokens ^ ",nc="
      ^ opt_f64 u.nonCachedInputTokens ^ ",cr="
      ^ opt_f64 u.cacheReadInputTokens ^ ",cw="
      ^ opt_f64 u.cacheWriteInputTokens ^ ",rsn=" ^ opt_f64 u.reasoningTokens
      ^ ",tot=" ^ opt_f64 u.totalTokens ^ ",cost=" ^ opt_f64 u.cost_usd
      ^ ",src=" ^ opt_str u.cost_source ^ ")"

let show_event = function
  | Turn.Text_start r -> "text-start(" ^ esc r.id ^ ")"
  | Turn.Text_delta r -> "text-delta(" ^ esc r.id ^ "," ^ esc r.text ^ ")"
  | Turn.Text_end r -> "text-end(" ^ esc r.id ^ "," ^ opt_str r.text ^ ")"
  | Turn.Reasoning_start r -> "reasoning-start(" ^ esc r.id ^ ")"
  | Turn.Reasoning_delta r ->
      "reasoning-delta(" ^ esc r.id ^ "," ^ esc r.text ^ ")"
  | Turn.Reasoning_end r ->
      let native =
        match r.native with
        | None -> "-"
        | Some fields -> show_json (Message.Object fields)
      in
      "reasoning-end(" ^ esc r.id ^ "," ^ opt_str r.text ^ "," ^ native ^ ")"
  | Turn.Tool_input_start r ->
      "tool-input-start(" ^ esc r.id ^ "," ^ esc r.name ^ ")"
  | Turn.Tool_input_delta r ->
      "tool-input-delta(" ^ esc r.id ^ "," ^ esc r.name ^ "," ^ esc r.text
      ^ ")"
  | Turn.Tool_input_end r ->
      "tool-input-end(" ^ esc r.id ^ "," ^ esc r.name ^ ")"
  | Turn.Tool_input_error r ->
      "tool-input-error(" ^ esc r.id ^ "," ^ esc r.name ^ "," ^ esc r.raw
      ^ ")"
  | Turn.Tool_call r ->
      "tool-call(" ^ esc r.id ^ "," ^ esc r.name ^ "," ^ show_json r.input
      ^ ")"
  | Turn.Finish r ->
      "finish("
      ^ Turn.finish_reason_to_string r.finish.reason
      ^ "," ^ opt_str r.finish.raw ^ "," ^ opt_str r.finish.detail ^ ","
      ^ show_usage r.usage ^ ")"
  | Turn.Raw j -> "raw(" ^ show_json j ^ ")"
  | _ -> "?"

let show_events evs =
  "[" ^ String.concat "; " (List.map show_event evs) ^ "]"

let show_res_events = function
  | Ok evs -> "OK " ^ show_events evs
  | Error e -> show_error e

let raised f =
  try f ()
  with
  | Failure m -> line ("RAISED Failure(" ^ esc m ^ ")")
  | Invalid_argument m -> line ("RAISED Invalid_argument(" ^ esc m ^ ")")

let j text =
  match Stream.Json.parse_opt text with Some v -> v | None -> Message.Null

let f bits = Message.Float (Int64.float_of_bits bits)

let catb s b = s ^ String.make 1 (Char.chr b)

let show_headers hs =
  "["
  ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) hs)
  ^ "]"

let show_credentials (c : M.credentials) =
  "cred(" ^ esc c.region ^ "," ^ esc c.access_key_id ^ ","
  ^ esc c.secret_access_key ^ "," ^ opt_str c.session_token ^ ")"

let show_auth_plan = function
  | M.Bearer_auth t -> "bearer(" ^ esc t ^ ")"
  | M.Sigv4_auth c -> "sigv4(" ^ show_credentials c ^ ")"
  | M.Default_chain r ->
      "default(" ^ esc r.region ^ "," ^ opt_str r.profile ^ ")"

let creds ?(region = "us-east-1") ?session_token () : M.credentials =
  {
    region;
    access_key_id = "AKIDEXAMPLE";
    secret_access_key = "wJalrXUtnFEMI/K7MDENG+bPxRfiCYEXAMPLEKEY";
    session_token;
  }

let tool name description schema =
  Provider_openai.make_tool ~name ~description ~input_schema:schema ()

let call id name input : Provider_openai.tool_call =
  { id; name; input; native = None }

let req messages = M.default_request ~model:"anthropic.claude-sonnet-4-20250514-v1:0" messages

let req_model model messages = M.default_request ~model messages

let asset_bytes data media_type : Ai_core.Media.asset =
  { source = Ai_core.Media.Bytes { data; media_type }; media_type }

let asset_b64 data media_type : Ai_core.Media.asset =
  { source = Ai_core.Media.Base64 { data; media_type }; media_type }

let asset_url url media_type : Ai_core.Media.asset =
  {
    source =
      Ai_core.Media.Url { url; media_type = Some media_type; expires_at = None };
    media_type;
  }

let asset_ref id media_type : Ai_core.Media.asset =
  {
    source = Ai_core.Media.Ref { provider = "p"; id; media_type = Some media_type };
    media_type;
  }

let media_part asset filename : M.part =
  Ai_core.Content_part.Media { asset; filename; native = None }

let text_part t : M.part = Ai_core.Content_part.Text t

let asst ?(text = "") ?reasoning ?signature ?redacted ?(tool_calls = []) () :
    M.message =
  M.Assistant { text; reasoning; signature; redacted; tool_calls }

let body_line r = raised (fun () -> line (show_json (M.body r)))

let lower_line msgs =
  raised (fun () -> line (show_res_list (Ok (M.lower_messages msgs))))

let lower_model_line model msgs =
  raised (fun () ->
      line (show_res_list (Ok (M.lower_messages ~model msgs))))

let c_consts () =
  case "consts";
  line (esc M.adapter);
  line (esc M.provider_id);
  line (esc M.metadata_key);
  line (esc M.mantle_metadata_key);
  line (string_of_int M.min_thinking_budget)

let c_urls () =
  case "urls";
  line (esc (M.base_url "us-east-1"));
  line (esc (M.base_url "eu-west-1"));
  line (esc (M.mantle_base_url "us-east-1" "/model/x/invoke"));
  line (esc (M.mantle_base_url "ap-south-1" ""));
  line (esc (M.path "anthropic.claude-3-5-sonnet-20241022-v2:0"));
  line (esc (M.path "amazon.nova-pro-v1:0"));
  line (esc (M.path "a/b c+d"));
  line (esc (M.encode_uri_component "abcXYZ019-_.~!'()*"));
  line (esc (M.encode_uri_component "a b/c%+"));
  line (esc (M.encode_uri_component "caf\xc3\xa9"));
  line (esc (M.encode_uri_component ""));
  line (esc (M.encode_uri_component "\x00\xff\x7f"))

let c_sha () =
  case "sha";
  line (M.sha256_hex "");
  line (M.sha256_hex "abc");
  line (M.sha256_hex (String.make 55 'a'));
  line (M.sha256_hex (String.make 56 'a'));
  line (M.sha256_hex (String.make 64 'a'));
  line (M.sha256_hex (String.make 1000 'a'));
  line (M.sha256_hex "\x00\xff\x80abc");
  line (M.hex_of_raw (M.hmac_sha256 ~key:(String.make 20 '\x0b') "Hi There"));
  line (M.hex_of_raw (M.hmac_sha256 ~key:"Jefe" "what do ya want for nothing?"));
  line (M.hex_of_raw (M.hmac_sha256 ~key:(String.make 100 '\xaa') "long key"));
  line (M.hex_of_raw (M.hmac_sha256 ~key:"" ""));
  line (M.hex_of_raw (M.hmac_sha256 ~key:"key" "The quick brown fox jumps over the lazy dog"))

let c_auth () =
  case "auth";
  line (esc (M.resolve_region ~env:[] ()));
  line (esc (M.resolve_region ~region:"r1" ~env:[ ("AWS_REGION", "r2") ] ()));
  line
    (esc
       (M.resolve_region ~credentials:(creds ~region:"rc" ())
          ~env:[ ("AWS_REGION", "r2") ] ()));
  line (esc (M.resolve_region ~env:[ ("AWS_REGION", "r2") ] ()));
  line (esc (M.resolve_region ~env:[ ("AWS_DEFAULT_REGION", "r3") ] ()));
  line
    (esc
       (M.resolve_region
          ~env:[ ("AWS_DEFAULT_REGION", "r3"); ("AWS_REGION", "r2") ] ()));
  line (opt_str (M.bearer_token ~env:[] ()));
  line (opt_str (M.bearer_token ~api_key:"k1" ~env:[] ()));
  line (opt_str (M.bearer_token ~env:[ ("AWS_BEARER_TOKEN_BEDROCK", "t1") ] ()));
  line
    (opt_str
       (M.bearer_token ~api_key:"k1" ~env:[ ("AWS_BEARER_TOKEN_BEDROCK", "t1") ]
          ()));
  line
    (opt_str
       (M.bearer_token ~api_key:"k1" ~mode:M.Sigv4
          ~env:[ ("AWS_BEARER_TOKEN_BEDROCK", "t1") ] ()));
  line (opt_str (M.bearer_token ~mode:M.Bearer ~env:[] ()));
  let auth_line r =
    line
      (match r with Ok p -> "OK " ^ show_auth_plan p | Error e -> show_error e)
  in
  auth_line (M.resolve_auth ~env:[] ());
  auth_line (M.resolve_auth ~api_key:"k1" ~env:[] ());
  auth_line (M.resolve_auth ~env:[ ("AWS_BEARER_TOKEN_BEDROCK", "t1") ] ());
  auth_line (M.resolve_auth ~mode:M.Sigv4 ~api_key:"k1" ~env:[] ());
  auth_line (M.resolve_auth ~mode:M.Bearer ~env:[] ());
  auth_line (M.resolve_auth ~mode:M.Bearer ~api_key:"k1" ~env:[] ());
  auth_line
    (M.resolve_auth ~mode:M.Sigv4 ~credentials:(creds ~region:"rc" ()) ~env:[] ());
  auth_line
    (M.resolve_auth ~credentials:(creds ~region:"rc" ()) ~region:"rr" ~env:[] ());
  auth_line (M.resolve_auth ~profile:"prof" ~env:[ ("AWS_REGION", "r9") ] ());
  auth_line (M.resolve_auth ~name:"Custom Name" ~mode:M.Bearer ~env:[] ())

let c_sigv4 () =
  case "sigv4";
  let split_line u =
    let host, uri, query = M.split_url u in
    line (esc host ^ "," ^ esc uri ^ "," ^ esc query)
  in
  split_line "https://bedrock-runtime.us-east-1.amazonaws.com/model/x/converse";
  split_line "https://example.com/a/b?x=1&y=2";
  split_line "example.com/a/b";
  split_line "https://example.com";
  split_line "https://example.com/";
  split_line "https://example.com?x=1";
  split_line "example.com:8080/x";
  split_line "a:b";
  split_line "";
  let enc_line keep s = line (esc (M.uri_encode ~keep_slash:keep s)) in
  enc_line true "/model/a b/c";
  enc_line false "/model/a b/c";
  enc_line false "a%2fb%2F%zz%";
  enc_line false "%41%4a%4A";
  enc_line true "a+b&c=d";
  enc_line false "~!'()*";
  enc_line false "\xc3\xa9";
  line (esc (M.canonical_query ""));
  line (esc (M.canonical_query "b=2&a=1"));
  line (esc (M.canonical_query "a=1&a=0&b"));
  line (esc (M.canonical_query "a=x y&c=%2f"));
  line (esc (M.canonical_query "z=1&&a=2"));
  let sign_line ?meth ?service ~url ~headers ~body credentials datetime =
    raised (fun () ->
        line
          (show_headers
             (M.sign_request ?meth ?service ~url ~headers ~body ~credentials
                ~datetime ())))
  in
  sign_line
    ~url:"https://bedrock-runtime.us-east-1.amazonaws.com/model/x/converse"
    ~headers:[ ("content-type", "application/json") ] ~body:"{}" (creds ())
    "20260101T000000Z";
  sign_line ~url:"https://example.com/a?b=2&a=1"
    ~headers:[ ("X-Custom", "  v1  "); ("content-type", "text/plain") ]
    ~body:"hello" (creds ~session_token:"tok123" ()) "20261231T235959Z";
  sign_line ~meth:"GET" ~url:"https://example.com/"
    ~headers:[ ("host", "override.example") ] ~body:"" (creds ())
    "20260101T120000Z";
  sign_line ~service:"sts" ~url:"https://example.com/x"
    ~headers:[ ("x-amz-date", "19990101T000000Z") ] ~body:"{}" (creds ())
    "20260101T000000Z";
  sign_line ~url:"https://example.com/x" ~headers:[] ~body:"{}" (creds ())
    "2026";
  raised (fun () ->
      line
        (show_headers
           (M.sigv4_headers ~url:"https://example.com/x" ~body:"{}"
              ~credentials:(creds ()) ~datetime:"20260101T000000Z" ())));
  raised (fun () ->
      line
        (show_headers
           (M.sigv4_headers ~service:"bedrock-runtime" ~url:"https://example.com/x"
              ~body:"abc" ~credentials:(creds ~region:"eu-west-1" ())
              ~datetime:"20260202T030405Z" ())))

let c_keys () =
  case "keys";
  let k_line text = line (show_json (M.remove_empty_tool_input_keys (j text))) in
  k_line {|{"a":1,"":2,"b":{"":3,"c":[1,{"":4,"d":5}]}}|};
  k_line {|{"":null}|};
  k_line {|[1,"",{}]|};
  k_line {|"plain"|};
  k_line {|42|};
  line (esc (M.truncate_name (String.make 64 'x')));
  line (esc (M.truncate_name (String.make 65 'x')));
  line (esc (M.truncate_name "short"));
  line (esc (M.truncate_name ""))

let c_document_name () =
  case "document-name";
  let st = M.make_media_state "anthropic.claude-sonnet-4-20250514-v1:0" in
  let dn f = line (esc (M.document_name st f)) in
  dn None;
  dn (Some "report.PDF");
  dn (Some "report.pdf");
  dn (Some "a/b.txt");
  dn (Some "...");
  dn (Some "my file (final) [v2].docx");
  dn (Some "a---b___c.txt");
  dn (Some "report.pdf");
  dn (Some (String.make 210 'n' ^ ".txt"));
  dn (Some (String.make 210 'n' ^ ".txt"));
  dn (Some "  spaced  name  .txt");
  dn (Some "noext");
  dn (Some ".hidden")

let media_line model asset filename =
  raised (fun () ->
      let st = M.make_media_state model in
      line (show_res_list (Ok (M.lower_media_part st asset filename))))

let c_media () =
  case "media";
  let model = "anthropic.claude-sonnet-4-20250514-v1:0" in
  media_line model (asset_bytes "\x89PNGdata" "image/png") None;
  media_line model (asset_b64 "aGVsbG8=" "image/jpeg") None;
  media_line model (asset_b64 "aGVs bG8=" "image/jpeg") None;
  media_line model (asset_b64 "!!!" "image/jpeg") None;
  media_line model (asset_url "https://x/y.png" "image/png") None;
  media_line model (asset_ref "r1" "image/png") None;
  media_line model (asset_bytes "gifdata" "image/gif") None;
  media_line model (asset_bytes "webp" "image/webp") None;
  media_line model (asset_bytes "tiff" "image/tiff") None;
  media_line model (asset_bytes "x" "IMAGE/PNG") None;
  media_line model (asset_bytes "snd" "audio/mpeg; codecs=x") None;
  media_line model (asset_bytes "snd" "audio/wav") None;
  media_line model (asset_url "s3://bucket/key.mp3" "audio/mpeg") None;
  media_line model (asset_bytes "vid" "video/mp4") None;
  media_line model (asset_bytes "vid" "video/quicktime") None;
  media_line model (asset_bytes "vid" "video/mp4; x=1") None;
  media_line model (asset_bytes "%PDF" "application/pdf") (Some "doc.pdf");
  media_line model (asset_bytes "%PDF" "application/pdf") None;
  media_line model (asset_bytes "txt" "text/plain") (Some "notes.txt");
  media_line model (asset_bytes "csv" "text/csv") (Some "data.csv");
  media_line model (asset_bytes "zip" "application/zip") None;
  media_line model (asset_bytes "bin" "application/octet-stream") None;
  raised (fun () ->
      line (esc (M.media_base64 (asset_b64 "aGVsbG8=" "image/png"))));
  raised (fun () -> line (show_json (M.media_source (asset_url "s3://b/k" "audio/mpeg"))));
  raised (fun () -> line (show_json (M.media_source (asset_url "https://x" "audio/mpeg"))))

let c_lower () =
  case "lower";
  lower_line [ M.System "be helpful" ];
  lower_line [ M.System "a & b <c>" ];
  lower_line [ M.System "   " ];
  lower_line [ M.User "hello" ];
  lower_line [ M.User "  " ];
  lower_line [ M.User "one"; M.User "two" ];
  lower_line [ M.System "sys"; M.User "hi" ];
  lower_line [ asst ~text:"answer" () ];
  lower_line [ asst ~text:"" () ];
  lower_line [ asst ~text:"t" ~reasoning:"think" ~signature:"sig1" () ];
  lower_line [ asst ~text:"t" ~signature:"sig1" () ];
  lower_line [ asst ~text:"t" ~redacted:"cmVk" () ];
  lower_line [ asst ~text:"t" ~signature:"  " ~redacted:"cmVk" () ];
  lower_line [ asst ~text:"t" ~reasoning:"think" () ];
  lower_line
    [
      asst ~text:"t"
        ~tool_calls:
          [ call "id1" "lookup" (j {|{"q":"x","":1,"n":{"":2,"y":3}}|}) ]
        ();
    ];
  lower_line
    [ asst ~tool_calls:[ call "id2" (String.make 70 'n') (j {|{}|}) ] () ];
  lower_line
    [ M.Tool_result { id = "id1"; content = "done"; json = None; is_error = false } ];
  lower_line
    [
      M.Tool_result
        { id = "id1"; content = "done"; json = Some (j {|{"r":1}|}); is_error = true };
    ];
  lower_line
    [
      M.Tool_result_content
        {
          id = "id1";
          content = [ text_part "result text" ];
          is_error = false;
        };
    ];
  lower_line
    [
      M.Tool_result_content
        {
          id = "id1";
          content = [ media_part (asset_bytes "snd" "audio/mpeg") None ];
          is_error = false;
        };
    ];
  lower_line
    [
      M.Tool_result_content
        {
          id = "id1";
          content = [ media_part (asset_bytes "vid" "video/mp4") None ];
          is_error = true;
        };
    ];
  lower_line
    [
      M.Tool_result_content
        {
          id = "id1";
          content = [ media_part (asset_bytes "png" "image/png") None ];
          is_error = false;
        };
    ];
  lower_line
    [
      M.Tool_result_content
        {
          id = "id1";
          content =
            [
              text_part "see";
              media_part (asset_bytes "snd" "audio/wav") None;
            ];
          is_error = false;
        };
    ];
  lower_line [ M.User "before"; M.Tool_result_content { id = "i"; content = [ media_part (asset_bytes "snd" "audio/mpeg") None ]; is_error = false }; M.User "after" ];
  lower_model_line "anthropic.claude-sonnet-4-20250514-v1:0"
    [
      M.User "before";
      M.Tool_result_content
        {
          id = "i";
          content = [ media_part (asset_bytes "png" "image/png") None ];
          is_error = false;
        };
    ];
  lower_model_line "amazon.nova-pro-v1:0"
    [
      M.Tool_result_content
        {
          id = "i";
          content = [ media_part (asset_bytes "png" "image/png") None ];
          is_error = false;
        };
    ];
  lower_line
    [
      M.Tool_result_content
        {
          id = "i";
          content = [ media_part (asset_bytes "snd" "audio/mpeg") None ];
          is_error = false;
        };
      asst ~text:"next" ();
    ];
  lower_line [ M.User_content [ text_part "hi"; text_part "  " ] ];
  lower_line [ M.User_content [] ];
  lower_line
    [ M.User_content [ media_part (asset_bytes "png" "image/png") None ] ];
  lower_line [ M.Assistant_content [ text_part "hi" ] ];
  lower_line
    [ M.Assistant_content [ media_part (asset_bytes "png" "image/png") None ] ]

let c_cache () =
  case "cache";
  let supported_line model explicit =
    let r = { (req_model model []) with cache_explicit = explicit } in
    line (bool_s (M.cache_supported r) ^ "," ^ bool_s (M.cache_ttl_1h r))
  in
  supported_line "anthropic.claude-sonnet-4-20250514-v1:0" None;
  supported_line "anthropic.claude-3-5-sonnet-20241022-v2:0" None;
  supported_line "anthropic.claude-3-opus-20240229-v1:0" None;
  supported_line "anthropic.claude-instant-v1" None;
  supported_line "amazon.nova-pro-v1:0" None;
  supported_line "amazon.nova-pro-v1:0"
    (Some
       (M.Cache.Explicit_targets
          { targets = [ "tools" ]; max_breakpoints = None }));
  supported_line "amazon.nova-pro-v1:0"
    (Some
       (M.Cache.Explicit_targets
          { targets = [ "system" ]; max_breakpoints = None }));
  supported_line "ANTHROPIC.CLAUDE-SONNET-4" None;
  let point_line model hint =
    let r = req_model model [] in
    let bp = M.Cache.new_breakpoints () in
    let b = M.cache_point_block r bp hint in
    line
      (opt_json b ^ ",rem=" ^ string_of_int bp.remaining ^ ",drop="
      ^ string_of_int bp.dropped)
  in
  point_line "anthropic.claude-sonnet-4-20250514-v1:0" None;
  point_line "anthropic.claude-sonnet-4-20250514-v1:0"
    (Some { M.Cache.ttl = None });
  point_line "anthropic.claude-sonnet-4-20250514-v1:0"
    (Some { M.Cache.ttl = Some "1h" });
  point_line "anthropic.claude-3-5-sonnet-20241022-v2:0"
    (Some { M.Cache.ttl = Some "1h" });
  point_line "anthropic.claude-sonnet-4-20250514-v1:0"
    (Some { M.Cache.ttl = Some "5m" });
  point_line "amazon.nova-pro-v1:0" (Some { M.Cache.ttl = None });
  let abstract_line m =
    let a = M.abstract_message m in
    line
      (esc a.role ^ ":["
      ^ String.concat "," (List.map (fun (p : M.Cache.part) -> esc p.kind) a.content)
      ^ "]," ^ bool_s a.marker)
  in
  abstract_line (M.System "x");
  abstract_line (M.User "x");
  abstract_line (M.User_content [ text_part "a"; media_part (asset_bytes "p" "image/png") None ]);
  abstract_line (asst ~text:"t" ~reasoning:"r" ~tool_calls:[ call "i" "n" (j {|{}|}) ] ());
  abstract_line (asst ~text:"  " ());
  abstract_line (asst ~signature:"s" ());
  abstract_line (M.Assistant_content [ text_part "a" ]);
  abstract_line
    (M.Tool_result { id = "i"; content = "c"; json = None; is_error = false });
  let markers_line r =
    let tm, sm, mm = M.cache_markers r in
    let show_marks ms = "[" ^ String.concat "," (List.map opt_json ms) ^ "]" in
    line
      ("tools=" ^ show_marks tm ^ ",sys=" ^ show_marks sm ^ ",msg=["
      ^ String.concat ";" (List.map show_marks mm)
      ^ "]")
  in
  markers_line (req [ M.User "hi" ]);
  markers_line
    {
      (req [ M.User "hi"; asst ~text:"yo" () ]) with
      cache = Some M.Cache.Auto;
    };
  markers_line
    {
      (req [ M.User "hi" ]) with
      cache = Some M.Cache.None_policy;
      cache_explicit = Some M.Cache.No_explicit;
    };
  markers_line
    {
      (req [ M.User "one"; M.User "two"; asst ~text:"three" () ]) with
      cache =
        Some
          (M.Cache.Object
             {
               tools = Some false;
               system = Some true;
               messages = Some (Some (M.Cache.Tail 1));
               ttl = Some "1h";
             });
      system = [ "sys1"; "  " ];
      tools = [ tool "t1" "d" (j {|{}|}) ];
    };
  markers_line
    {
      (req
         [
           asst ~text:"t" ~reasoning:"r" ~signature:"s"
             ~tool_calls:[ call "i" "n" (j {|{}|}) ] ();
         ])
      with
      cache = Some M.Cache.Auto;
      cache_manual =
        {
          M.Cache.tool_hints = [];
          system_hints = [];
          message_hints =
            [
              ((0, 0), { M.Cache.ttl = Some "1h" });
              ((0, 1), { M.Cache.ttl = None });
              ((0, 2), { M.Cache.ttl = None });
            ];
        };
    };
  markers_line
    {
      (req [ M.User "a"; M.User "b"; M.User "c"; M.User "d"; M.User "e" ]) with
      cache = Some M.Cache.Auto;
      cache_explicit =
        Some
          (M.Cache.Explicit_targets
             { targets = [ "messages" ]; max_breakpoints = Some 1 });
    }

let c_tools () =
  case "tools";
  line (show_json (M.lower_tool_spec (tool "lookup" "find things" (j {|{"type":"object"}|}))));
  line (show_json (M.lower_tool_spec (tool "lookup" "  " (j {|{"type":"object"}|}))));
  line (opt_json (M.lower_tool_choice M.Auto));
  line (opt_json (M.lower_tool_choice M.None_choice));
  line (opt_json (M.lower_tool_choice M.Required));
  line (opt_json (M.lower_tool_choice (M.Tool "lookup")));
  line (bool_s (M.is_nova2 "amazon.nova-2-lite-v1:0"));
  line (bool_s (M.is_nova2 "amazon.nova-pro-v1:0"));
  line (bool_s (M.is_nova2 "AMAZON.NOVA-2"));
  let atleast_line model a b =
    line (bool_s (M.claude_at_least model a b))
  in
  atleast_line "anthropic.claude-sonnet-4-6" 4 6;
  atleast_line "anthropic.claude-sonnet-4-5" 4 6;
  atleast_line "anthropic.claude-opus-5-1" 4 6;
  atleast_line "claude-4" 4 6;
  atleast_line "claude-4" 4 0;
  atleast_line "claude-5" 4 6;
  atleast_line "Claude-4-6" 4 6;
  atleast_line "anthropic.claude-sonnet-4-99999999999999999999999" 4 6;
  atleast_line "no-claude-here" 4 6;
  atleast_line "anthropic.claude-3-7-sonnet" 4 6;
  line (bool_s (M.supports_adaptive_thinking "anthropic.claude-sonnet-4-6"));
  line (bool_s (M.supports_adaptive_thinking "anthropic.claude-sonnet-4-5"));
  let effort_line model effort =
    line
      ("["
      ^ String.concat ","
          (List.map
             (fun (k, v) -> esc k ^ ":" ^ show_json v)
             (M.effort_fields model effort))
      ^ "]")
  in
  effort_line "anthropic.claude-sonnet-4-6" "high";
  effort_line "openai.gpt-oss-120b" "low";
  effort_line "openai.gpt-5" "medium";
  effort_line "xai.grok-4" "high";
  effort_line "amazon.nova-pro" "high";
  line (string_of_int (M.fit_thinking_budget 10000 (Some 1000)));
  line (string_of_int (M.fit_thinking_budget 100 (Some 1000)));
  line (string_of_int (M.fit_thinking_budget 500 (Some 1000)));
  line (string_of_int (M.fit_thinking_budget 501 (Some 1000)));
  line (string_of_int (M.fit_thinking_budget 0 (Some 1000)));
  line (string_of_int (M.fit_thinking_budget (-5) (Some 100)));
  line (string_of_int (M.fit_thinking_budget 777 None));
  line (bool_s (M.is_mistral_model "mistral.mistral-large-3"));
  line (bool_s (M.is_mistral_model "MISTRAL.MISTRAL-LARGE"));
  line (bool_s (M.is_mistral_model "anthropic.claude"));
  let project_line model msgs =
    let projected = M.project_mistral_tool_ids model msgs in
    let ids =
      List.concat_map
        (function
          | M.Assistant r -> List.map (fun (c : Provider_openai.tool_call) -> c.id) r.tool_calls
          | M.Tool_result r -> [ r.id ]
          | M.Tool_result_content r -> [ r.id ]
          | _ -> [])
        projected
    in
    line ("[" ^ String.concat "," (List.map esc ids) ^ "]")
  in
  project_line "mistral.mistral-large-3"
    [
      asst ~tool_calls:[ call "short" "n" (j {|{}|}); call "valid1234" "n" (j {|{}|}) ] ();
      M.Tool_result { id = "short"; content = "c"; json = None; is_error = false };
    ];
  project_line "anthropic.claude"
    [ asst ~tool_calls:[ call "short" "n" (j {|{}|}) ] () ];
  project_line "mistral.mistral-large-3"
    [
      asst
        ~tool_calls:
          [ call "valid1234" "n" (j {|{}|}); call "valid1234" "n" (j {|{}|}) ]
        ();
    ]

let c_body () =
  case "body";
  body_line (req [ M.User "hi" ]);
  body_line { (req [ M.User "hi" ]) with system = [ "be terse"; "  " ] };
  body_line
    {
      (req [ M.User "hi" ]) with
      max_tokens = Some 100;
      temperature = Some 0.5;
      top_p = Some 0.9;
      top_k = Some 40;
      stop_sequences = Some [ "STOP" ];
    };
  body_line { (req [ M.User "hi" ]) with stop_sequences = Some [] };
  body_line
    { (req [ M.User "hi" ]) with max_tokens = Some 10; stop_sequences = Some [] };
  body_line
    {
      (req [ M.User "hi" ]) with
      options =
        { M.default_options with thinking = Some (M.Thinking_enabled 10000) };
      max_tokens = Some 1000;
    };
  body_line
    {
      (req [ M.User "hi" ]) with
      options =
        { M.default_options with thinking = Some (M.Thinking_enabled 100) };
      max_tokens = Some 1000;
    };
  body_line
    {
      (req [ M.User "hi" ]) with
      options =
        {
          M.default_options with
          thinking = Some (M.Thinking_adaptive (Some "summarized"));
        };
    };
  body_line
    {
      (req [ M.User "hi" ]) with
      options =
        { M.default_options with thinking = Some (M.Thinking_adaptive None) };
    };
  body_line
    {
      (req [ M.User "hi" ]) with
      options = { M.default_options with thinking = Some M.Thinking_disabled };
    };
  body_line
    {
      (req_model "anthropic.claude-sonnet-4-6" [ M.User "hi" ]) with
      options = { M.default_options with effort = Some "high" };
    };
  body_line
    {
      (req_model "anthropic.claude-sonnet-4-5" [ M.User "hi" ]) with
      options = { M.default_options with effort = Some "high" };
    };
  body_line
    {
      (req_model "anthropic.claude-opus-5-1" [ M.User "hi" ]) with
      options = { M.default_options with effort = Some "low" };
    };
  body_line
    {
      (req_model "anthropic.claude-opus-5-1" [ M.User "hi" ]) with
      options =
        {
          M.default_options with
          effort = Some "low";
          block_binding_capability = Some false;
        };
    };
  body_line
    {
      (req_model "anthropic.claude-sonnet-4-5" [ M.User "hi" ]) with
      options =
        {
          M.default_options with
          effort = Some "low";
          block_binding_capability = Some true;
        };
    };
  body_line
    {
      (req_model "anthropic.claude-opus-5-1" [ M.User "hi" ]) with
      options =
        {
          M.default_options with
          effort = Some "low";
          body_thinking_type = Some "between_tools";
        };
    };
  body_line
    {
      (req_model "anthropic.claude-opus-5-1" [ M.User "hi" ]) with
      options =
        {
          M.default_options with
          thinking = Some (M.Thinking_enabled 2048);
          effort = Some "low";
        };
      max_tokens = Some 8192;
    };
  body_line
    {
      (req_model "amazon.nova-2-lite-v1:0" [ M.User "hi" ]) with
      options = { M.default_options with effort = Some "high" };
      max_tokens = Some 500;
    };
  body_line
    {
      (req_model "openai.gpt-oss-120b" [ M.User "hi" ]) with
      options = { M.default_options with effort = Some "medium" };
    };
  body_line
    {
      (req [ M.User "hi" ]) with
      tools = [ tool "lookup" "find" (j {|{"type":"object","properties":{"q":{"type":"string"}}}|}) ];
      tool_choice = Some M.Auto;
    };
  body_line
    {
      (req [ M.User "hi" ]) with
      tools = [ tool "lookup" "" (j {|{}|}) ];
      tool_choice = Some (M.Tool "lookup");
    };
  body_line
    {
      (req [ M.User "hi" ]) with
      tools = [ tool "lookup" "" (j {|{}|}) ];
      tool_choice = Some M.None_choice;
    };
  body_line
    {
      (req [ M.User "hi" ]) with
      options =
        {
          M.default_options with
          service_tier = Some "priority";
          guardrail = Some ("gr1", "2", Some "enabled", Some "async");
          request_metadata = Some [ ("k1", "v1"); ("k2", "v2") ];
        };
    };
  body_line
    {
      (req [ M.User "hi" ]) with
      options =
        {
          M.default_options with
          output_format =
            Some
              ( "json_schema",
                j {|{"type":"object","x":1.5,"n":2}|},
                Some "schema-name",
                None );
        };
    };
  body_line
    {
      (req [ M.User "hi" ]) with
      cache = Some M.Cache.Auto;
      system = [ "sys" ];
      tools = [ tool "t1" "d" (j {|{}|}) ];
    };
  body_line
    {
      (req_model "mistral.mistral-large-3"
         [
           asst ~tool_calls:[ call "short" "lookup" (j {|{"q":1}|}) ] ();
           M.Tool_result
             { id = "short"; content = "ok"; json = None; is_error = false };
         ])
      with
      tools = [ tool "lookup" "d" (j {|{}|}) ];
    };
  body_line
    (req
       [
         M.User_content
           [ media_part (asset_bytes "png" "image/png") None; text_part "look" ];
       ]);
  body_line
    (req
       [
         M.Assistant_content
           [ media_part (asset_bytes "png" "image/png") None ];
       ])

let c_classify () =
  case "classify";
  let cl_line message status raw_body =
    line (show_error (M.classify ~message ?status ?raw_body ()))
  in
  cl_line "ThrottlingException: rate exceeded" (Some 429) None;
  cl_line "ValidationException: bad input" (Some 400) None;
  cl_line "internal error" (Some 500) None;
  cl_line "something odd" None None;
  cl_line "stream error" (Some 503)
    (Some {|{"exception":{"type":"throttlingException"}}|});
  cl_line "model not found" (Some 404) (Some {|{"message":"nope"}|});
  line (show_error (M.classify ~message:"x" ~code:"injected" ()))

let crc_line s =
  line (Printf.sprintf "%Ld" (Int64.logand (Int64.of_int32 (M.crc32 s)) 0xffffffffL))

let put_be32_str v =
  let buf = Buffer.create 4 in
  M.put_be32 buf v;
  Buffer.contents buf

let craft_frame headers_bytes payload =
  let total = 12 + String.length headers_bytes + String.length payload + 4 in
  let prelude =
    put_be32_str (Int32.of_int total)
    ^ put_be32_str (Int32.of_int (String.length headers_bytes))
  in
  let frame =
    prelude ^ put_be32_str (M.crc32 prelude) ^ headers_bytes ^ payload
  in
  frame ^ put_be32_str (M.crc32 frame)

let craft_frame_raw total headers_len headers_bytes payload =
  let prelude =
    put_be32_str (Int32.of_int total) ^ put_be32_str (Int32.of_int headers_len)
  in
  let frame =
    prelude ^ put_be32_str (M.crc32 prelude) ^ headers_bytes ^ payload
  in
  let frame = frame ^ String.make (total - 4 - String.length frame) '\x00' in
  frame ^ put_be32_str (M.crc32 frame)

let show_frame (fr : M.frame) =
  "frame(mt=" ^ opt_str fr.message_type ^ ",et=" ^ opt_str fr.event_type
  ^ ",h=" ^ show_headers fr.headers ^ ",p=" ^ esc fr.payload ^ ")"

let show_res_frames = function
  | Ok frames ->
      "OK [" ^ String.concat ";" (List.map show_frame frames) ^ "]"
  | Error e -> show_error e

let show_decoder (d : M.frame_decoder) =
  "buf=" ^ string_of_int (String.length d.buffer) ^ ":" ^ hex_of_string d.buffer

let c_frames () =
  case "frames";
  crc_line "";
  crc_line "123456789";
  crc_line "hello world";
  crc_line "\x00\xff\x80";
  raised (fun () ->
      line
        (hex_of_string
           (M.encode_frame
              ~headers:
                [ (":message-type", "event"); (":event-type", "messageStart") ]
              {|{"role":"assistant"}|})));
  raised (fun () -> line (hex_of_string (M.encode_frame ~headers:[] "")));
  raised (fun () ->
      line
        (hex_of_string
           (M.encode_frame ~headers:[ (String.make 256 'n', "v") ] "")));
  raised (fun () ->
      line
        (hex_of_string
           (M.encode_frame ~headers:[ ("n", String.make 65536 'v') ] "")));
  let feed_line chunks =
    let d = M.create_frame_decoder () in
    List.iter
      (fun chunk ->
        raised (fun () ->
            line (show_res_frames (M.feed_frames d chunk));
            line (show_decoder d)))
      chunks;
    raised (fun () -> line (show_res_frames (M.finish_frames d)))
  in
  let frame1 =
    M.encode_frame
      ~headers:[ (":message-type", "event"); (":event-type", "messageStart") ]
      {|{"role":"assistant","p":"pad"}|}
  in
  let frame2 =
    M.encode_frame
      ~headers:
        [ (":message-type", "event"); (":event-type", "contentBlockDelta") ]
      {|{"delta":{"text":"hi"},"contentBlockIndex":0}|}
  in
  feed_line [ frame1 ];
  feed_line [ frame1 ^ frame2 ];
  feed_line [ String.sub frame1 0 3; String.sub frame1 3 5; String.sub frame1 8 (String.length frame1 - 8) ];
  feed_line [ "" ];
  feed_line [ "\x00\x00\x00\x05" ];
  feed_line [ String.sub frame1 0 (String.length frame1 - 2) ];
  let bad_prelude =
    let b = Bytes.of_string frame1 in
    Bytes.set b 9 '\xff';
    Bytes.to_string b
  in
  feed_line [ bad_prelude ];
  let bad_msg =
    let b = Bytes.of_string frame1 in
    Bytes.set b (String.length frame1 - 1) '\xff';
    Bytes.to_string b
  in
  feed_line [ bad_msg ];
  feed_line [ craft_frame_raw 20 100 "" "1234" ];
  feed_line [ craft_frame_raw 16 (-1) "" "" ];
  let err_frame =
    M.encode_frame
      ~headers:
        [
          (":message-type", "error");
          (":error-code", "ThrottlingException");
          (":error-message", "slow down");
        ]
      "errbody"
  in
  feed_line [ err_frame ];
  let err_frame2 = M.encode_frame ~headers:[ (":message-type", "error") ] "" in
  feed_line [ err_frame2 ];
  let exc_frame =
    M.encode_frame
      ~headers:
        [
          (":message-type", "exception");
          (":exception-type", "validationException");
        ]
      {|{"message":"bad","p":1}|}
  in
  feed_line [ exc_frame ];
  let decode_line bytes =
    raised (fun () ->
        line
          (match M.decode_headers bytes with
           | Ok hs -> "OK " ^ show_headers hs
           | Error m -> "ERR " ^ esc m))
  in
  decode_line "";
  decode_line "\x00";
  decode_line "\x01a\x00";
  decode_line "\x01a\x01";
  decode_line "\x01a\x02\xff";
  decode_line "\x01a\x03\x01\x02";
  decode_line "\x01a\x04\xff\xff\xff\xff";
  decode_line "\x01a\x04\x00\x00\x00\x2a";
  decode_line "\x01a\x05\x01\x02\x03\x04\x05\x06\x07\x08";
  decode_line "\x01a\x08\x01\x02\x03\x04\x05\x06\x07\x08";
  decode_line "\x01a\x06\x00\x03abc";
  decode_line "\x01a\x07\x00\x03abc";
  decode_line "\x01a\x09\x01\x02\x03\x04\x05\x06\x07\x08\x09\x0a\x0b\x0c\x0d\x0e\x0f\x10";
  decode_line "\x01a\x2a";
  decode_line "\x01a\x02";
  decode_line "\x01a\x07\x00\x05ab";
  decode_line "\x05ab";
  decode_line "\x00\x00";
  decode_line "\x01a\x00\x01b\x01";
  let to_json_line fr =
    raised (fun () ->
        line
          (match M.frame_to_json fr with
           | Ok None -> "OK -"
           | Ok (Some jj) -> "OK " ^ show_json jj
           | Error e -> show_error e))
  in
  let mk_frame mt et payload : M.frame =
    { message_type = mt; event_type = et; headers = []; payload }
  in
  to_json_line (mk_frame None None "{}");
  to_json_line (mk_frame (Some "event") (Some "messageStart") "");
  to_json_line (mk_frame (Some "event") (Some "messageStart") {|{"a":1,"p":2}|});
  to_json_line (mk_frame (Some "event") (Some "messageStart") {|[1,2]|});
  to_json_line (mk_frame (Some "event") (Some "messageStart") {|not json|});
  to_json_line
    (mk_frame (Some "exception") (Some "throttlingException") {|{"message":"x"}|});
  to_json_line (mk_frame (Some "event") None {|{"a":1}|})

let c_base64 () =
  case "base64";
  let enc_line s = line (esc (M.base64_encode s)) in
  enc_line "";
  enc_line "f";
  enc_line "fo";
  enc_line "foo";
  enc_line "foob";
  enc_line "hello world";
  enc_line "\x00\xff\xfe";
  let dec_line s = line (opt_str (M.base64_decode s)) in
  dec_line "Zg==";
  dec_line "Zm8=";
  dec_line "Zm9v";
  dec_line "Zm9vYg==";
  dec_line "aGVsbG8=";
  dec_line "aGVs\nbG8=";
  dec_line "aGVs bG8=";
  dec_line "aGVs\tbG8=";
  dec_line "!!!";
  dec_line "Zg";
  dec_line "Z";
  dec_line "";
  dec_line "====";
  dec_line "Zm9v\r\n"

let c_usage () =
  case "usage";
  let fr_line s = line (Turn.finish_reason_to_string (M.map_finish_reason s)) in
  fr_line "end_turn";
  fr_line "stop_sequence";
  fr_line "max_tokens";
  fr_line "model_context_window_exceeded";
  fr_line "tool_use";
  fr_line "content_filtered";
  fr_line "guardrail_intervened";
  fr_line "something_else";
  fr_line "";
  let usage_line jj = line (show_usage (M.map_usage jj)) in
  usage_line None;
  usage_line (Some Message.Null);
  usage_line (Some (j {|{"inputTokens":10,"outputTokens":5,"totalTokens":15}|}));
  usage_line (Some (j {|{"inputTokens":10,"cacheReadInputTokens":3,"cacheWriteInputTokens":2,"outputTokens":5}|}));
  usage_line (Some (j {|{"inputTokens":10.5,"outputTokens":2.25}|}));
  usage_line (Some (j {|{}|}));
  usage_line (Some (j {|{"totalTokens":99}|}));
  usage_line (Some (j {|{"inputTokens":"x","outputTokens":5}|}))

let run_steps ?(metadata_key = "bedrock") ?(include_raw = false) jsons =
  let p = M.create_parser ~metadata_key ~include_raw () in
  List.iter (fun jj -> line (show_res_events (M.step p jj))) jsons;
  line (show_events (M.finish_events p));
  line (show_events (M.finish_events p))

let c_parser () =
  case "parser";
  run_steps
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"text":"Hel"}}}|};
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"text":"lo"}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":0}}|};
      j {|{"messageStop":{"stopReason":"end_turn"}}|};
    ];
  run_steps
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":1,"delta":{"text":""}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":1}}|};
      j {|{"messageStop":{"stopReason":"max_tokens"}}|};
    ];
  run_steps
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"reasoningContent":{"text":"think","signature":"sig9"}}}}|};
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"reasoningContent":{"text":"ing"}}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":0}}|};
      j {|{"messageStop":{"stopReason":"end_turn"}}|};
    ];
  run_steps
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":2,"delta":{"reasoningContent":{"redactedContent":"aGVs"}}}}|};
      j {|{"contentBlockDelta":{"contentBlockIndex":2,"delta":{"reasoningContent":{"redactedContent":"bG8="}}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":2}}|};
    ];
  run_steps
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":2,"delta":{"reasoningContent":{"redactedContent":"!!!"}}}}|};
    ];
  run_steps
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":3,"delta":{"reasoningContent":{"data":"xyz"}}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":3}}|};
    ];
  run_steps
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":3,"delta":{"reasoningContent":{}}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":3}}|};
    ];
  run_steps
    [
      j {|{"contentBlockStart":{"contentBlockIndex":0,"start":{"toolUse":{"toolUseId":"t1","name":"lookup"}}}}|};
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"toolUse":{"input":"{\"q\":"}}}}|};
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"toolUse":{"input":"\"x\"}"}}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":0}}|};
      j {|{"messageStop":{"stopReason":"tool_use"}}|};
    ];
  run_steps
    [
      j {|{"contentBlockStart":{"contentBlockIndex":0,"start":{"toolUse":{"toolUseId":"t1","name":"lookup"}}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":0}}|};
      j {|{"messageStop":{"stopReason":"end_turn"}}|};
    ];
  run_steps
    [
      j {|{"contentBlockStart":{"contentBlockIndex":0,"start":{"toolUse":{"toolUseId":"t1","name":"lookup"}}}}|};
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"toolUse":{"input":"not json"}}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":0}}|};
    ];
  run_steps
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":5,"delta":{"toolUse":{"input":"x"}}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":5}}|};
    ];
  run_steps
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"text":"t"}}}|};
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"reasoningContent":{"text":"r","signature":"s"}}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":0}}|};
    ];
  run_steps [ j {|{"messageStop":{"stopReason":"malformed_tool_use"}}|} ];
  run_steps [ j {|{"messageStop":{"stopReason":"malformed_model_output"}}|} ];
  run_steps
    [
      j {|{"metadata":{"usage":{"inputTokens":10,"outputTokens":5,"totalTokens":15}}}|};
      j {|{"messageStop":{"stopReason":"stop_sequence"}}|};
    ];
  run_steps
    [
      j {|{"metadata":{"usage":null}}|};
      j {|{"metadata":{}}|};
      j {|{"messageStop":{"stopReason":"content_filtered"}}|};
    ];
  run_steps
    [
      j {|{"exception":{"type":"throttlingException","details":{"message":"slow down","originalStatusCode":429.7}}}|};
    ];
  run_steps
    [
      j {|{"exception":{"type":"validationException","details":{"originalMessage":"bad input"}}}|};
    ];
  run_steps [ j {|{"exception":{"type":"x","details":{}}}|} ];
  run_steps [ j {|{"exception":{}}|} ];
  run_steps ~include_raw:true
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"text":"hi"}}}|};
      j {|{"messageStop":{"stopReason":"end_turn"}}|};
    ];
  run_steps ~metadata_key:"mantle"
    [
      j {|{"contentBlockDelta":{"contentBlockIndex":0,"delta":{"reasoningContent":{"signature":"s1"}}}}|};
      j {|{"contentBlockStop":{"contentBlockIndex":0}}|};
    ];
  run_steps [ j {|{"unknown":1}|}; j {|{}|}; j {|{"contentBlockStart":{"contentBlockIndex":0,"start":{}}}|} ]

let c_parse_stream () =
  case "parse-stream";
  let stream_line ?(include_raw = false) bytes =
    raised (fun () ->
        line (show_res_events (M.parse_event_stream ~include_raw bytes)))
  in
  let ev_frame et payload =
    M.encode_frame
      ~headers:[ (":message-type", "event"); (":event-type", et) ]
      payload
  in
  stream_line
    (ev_frame "messageStart" {|{"role":"assistant"}|}
    ^ ev_frame "contentBlockDelta"
        {|{"delta":{"text":"hi"},"contentBlockIndex":0}|}
    ^ ev_frame "contentBlockStop" {|{"contentBlockIndex":0}|}
    ^ ev_frame "messageStop" {|{"stopReason":"end_turn"}|}
    ^ ev_frame "metadata" {|{"usage":{"inputTokens":3,"outputTokens":2}}|});
  stream_line ~include_raw:true
    (ev_frame "contentBlockDelta" {|{"delta":{"text":"hi"},"contentBlockIndex":0}|});
  stream_line
    (ev_frame "contentBlockDelta" {|{"delta":{"text":"hi"},"contentBlockIndex":0}|}
    ^ M.encode_frame ~headers:[ (":message-type", "error"); (":error-code", "E1") ] "boom");
  stream_line (ev_frame "messageStart" {|{"role":"assistant"}|} ^ "\x00\x00");
  stream_line "";
  stream_line
    (M.encode_frame
       ~headers:
         [ (":message-type", "exception"); (":exception-type", "throttlingException") ]
       {|{"message":"slow","originalStatusCode":429}|});
  stream_line (ev_frame "contentBlockDelta" {|not json|});
  stream_line (ev_frame "contentBlockDelta" "");
  stream_line (M.encode_frame ~headers:[ (":message-type", "event") ] {|{"a":1}|})

let c_vertex () =
  case "vertex";
  line (esc V.provider_id);
  line (esc V.metadata_key);
  line (esc V.express_base_url);
  line (esc V.anthropic_version);
  line (esc (V.host "global"));
  line (esc (V.host "eu"));
  line (esc (V.host "us"));
  line (esc (V.host "us-central1"));
  line (esc (V.resolve_location ~env:[] ()));
  line (esc (V.resolve_location ~location:"eu" ~env:[] ()));
  line (esc (V.resolve_location ~env:[ ("VERTEX_LOCATION", "us") ] ()));
  line
    (esc
       (V.resolve_location
          ~env:[ ("VERTEX_LOCATION", "us"); ("GOOGLE_CLOUD_LOCATION", "eu") ] ()));
  line (opt_str (V.resolve_project ~env:[] ()));
  line (opt_str (V.resolve_project ~project:"p1" ~env:[] ()));
  line (opt_str (V.resolve_project ~env:[ ("GCLOUD_PROJECT", "p2") ] ()));
  line
    (opt_str
       (V.resolve_project
          ~env:[ ("GCLOUD_PROJECT", "p2"); ("GCP_PROJECT", "p3") ] ()));
  line (bool_s (V.tuned "endpoints/123"));
  line (bool_s (V.tuned "gemini-2.0-flash"));
  line (bool_s (V.tuned "endpoints"));
  let pub_line ?base_url ?api_key ~project ~location ~model_id () =
    line (show_res_str (V.publisher_base_url ?base_url ?api_key ~project ~location ~model_id ()))
  in
  pub_line ~project:(Some "proj") ~location:"global" ~model_id:"gemini-2.0-flash" ();
  pub_line ~project:(Some "proj") ~location:"eu" ~model_id:"endpoints/123" ();
  pub_line ~api_key:"key1" ~project:None ~location:"global" ~model_id:"gemini" ();
  pub_line ~api_key:"" ~project:(Some "proj") ~location:"global" ~model_id:"gemini" ();
  pub_line ~api_key:"key1" ~project:None ~location:"global" ~model_id:"endpoints/1" ();
  pub_line ~base_url:"https://custom.example" ~api_key:"key1" ~project:None
    ~location:"global" ~model_id:"endpoints/1" ();
  pub_line ~project:None ~location:"global" ~model_id:"gemini" ();
  line (esc (V.gemini_path "gemini-2.0-flash"));
  line (esc (V.gemini_path "endpoints/123"));
  let mb_line ?base_url ~project ~location () =
    line (show_res_str (V.messages_base_url ?base_url ~project ~location ()))
  in
  mb_line ~project:(Some "proj") ~location:"us-central1" ();
  mb_line ~project:None ~location:"global" ();
  mb_line ~base_url:"https://x.example" ~project:None ~location:"global" ();
  line (esc (V.messages_path "claude-sonnet-4"));
  let mistral_url_line ?base_url ~project ~location () =
    line (show_res_str (V.mistral_base_url ?base_url ~project ~location ()))
  in
  mistral_url_line ~project:(Some "proj") ~location:"eu" ();
  mistral_url_line ~project:None ~location:"global" ();
  line (esc (V.mistral_path "mistral-large"));
  let mistral_body_line scripted =
    let request : Provider_mistral.request = { scripted_body = scripted } in
    line (show_res_json (V.mistral_body request))
  in
  mistral_body_line (Ok (j {|{"model":"m","prompt_cache_key":"k","x":1}|}));
  mistral_body_line (Ok (j {|[1,2]|}));
  mistral_body_line
    (Error
       (Provider_openai.classify ~message:"scripted failure" ()));
  line (esc (V.openapi_base_url ~project:"proj" ~location:"eu"));
  let inter_line ?base_url ?api_key ~project ~location () =
    line (show_res_str (V.interactions_base_url ?base_url ?api_key ~project ~location ()))
  in
  inter_line ~api_key:"" ~project:None ~location:"global" ();
  inter_line ~api_key:"k" ~project:(Some "proj") ~location:"eu" ();
  inter_line ~project:(Some "proj") ~location:"us-central1" ();
  inter_line ~project:None ~location:"global" ();
  inter_line ~base_url:"https://b.example" ~project:None ~location:"global" ();
  let messages_body_line scripted =
    let request : Provider_anthropic.request = { scripted_body = scripted } in
    line (show_json (V.messages_body request))
  in
  messages_body_line (j {|{"model":"claude","max_tokens":10}|});
  messages_body_line (j {|{"max_tokens":10}|});
  messages_body_line (j {|[1]|});
  messages_body_line (j {|"str"|});
  let show_vplan = function
    | V.Express_api_key k -> "express(" ^ esc k ^ ")"
    | V.OAuth_bearer t -> "oauth(" ^ esc t ^ ")"
    | V.Application_default_credentials -> "adc"
    | V.No_auth -> "noauth"
  in
  let vauth_line ?access_token ?api_key ?project ?location ~env () =
    line
      (match V.resolve_auth ?access_token ?api_key ?project ?location ~env () with
       | Ok p -> "OK " ^ show_vplan p
       | Error e -> show_error e)
  in
  vauth_line ~api_key:"k" ~access_token:"t" ~env:[] ();
  vauth_line ~access_token:"t" ~env:[] ();
  vauth_line ~api_key:"k" ~env:[] ();
  vauth_line ~api_key:"" ~env:[] ();
  vauth_line ~project:"p" ~env:[ ("GOOGLE_VERTEX_API_KEY", "ek") ] ();
  vauth_line ~location:"eu" ~env:[] ();
  vauth_line ~env:[ ("GOOGLE_VERTEX_API_KEY", "ek") ] ();
  vauth_line ~env:[] ();
  line (show_headers (V.auth_headers (V.Express_api_key "k1")));
  line (show_headers (V.auth_headers (V.OAuth_bearer "t1")));
  line (show_headers (V.auth_headers V.Application_default_credentials));
  line (show_headers (V.auth_headers V.No_auth));
  line (show_error (V.oauth_only_error "Mistral"))

let () =
  c_consts ();
  c_urls ();
  c_sha ();
  c_auth ();
  c_sigv4 ();
  c_keys ();
  c_document_name ();
  c_media ();
  c_lower ();
  c_cache ();
  c_tools ();
  c_body ();
  c_classify ();
  c_frames ();
  c_base64 ();
  c_usage ();
  c_parser ();
  c_parse_stream ();
  c_vertex ()
