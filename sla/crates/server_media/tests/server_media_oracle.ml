(* Differential oracle for lib/server_media.ml. Mirrors
   server_media_harness.sla line for line. Http_server /
   Protocol / Message / Sqlite_store are the tests/oracle_*
   stubs: deterministic event ids, scripted DB host with a
   logged script stream. The real module's now_ms is wall
   clock, so "created" numbers are canonicalized to the
   fixed value the SLA harness injects; epochs are pinned
   after make_state / space.reset (random_uuid in the
   original, injected queue in the port). *)

open Server_media

let replacements : (string * string) list ref = ref []

let replace_all text from into =
  let lf = String.length from in
  if lf = 0 then text
  else
    let buf = Buffer.create (String.length text) in
    let rec go i =
      if i + lf <= String.length text && String.sub text i lf = from then (
        Buffer.add_string buf into;
        go (i + lf))
      else if i < String.length text then (
        Buffer.add_char buf text.[i];
        go (i + 1))
    in
    go 0;
    Buffer.contents buf

(* "created":<digits> -> "created":1700000000000 *)
let canon_created text =
  let marker = "\"created\":" in
  let lm = String.length marker in
  let buf = Buffer.create (String.length text) in
  let rec go i =
    if i + lm <= String.length text && String.sub text i lm = marker then (
      Buffer.add_string buf marker;
      Buffer.add_string buf "1700000000000";
      let j = ref (i + lm) in
      while
        !j < String.length text && text.[!j] >= '0' && text.[!j] <= '9'
      do
        incr j
      done;
      go !j)
    else if i < String.length text then (
      Buffer.add_char buf text.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents buf

let lab label value =
  let text = canon_created (label ^ value) in
  let text =
    List.fold_left
      (fun acc (from, into) -> replace_all acc from into)
      text !replacements
  in
  Printf.printf "%s\n" text;
  flush stdout

let bool_str = string_of_bool
let opt_str = function Some v -> v | None -> "-"

let hj text =
  match Json.parse text with
  | Ok value -> value
  | Error _ -> Json.String "PARSE-FAIL"

let render_response (r : Http_server.response) =
  Printf.sprintf "%d [%s] body=%S" r.status
    (String.concat ";"
       (List.map (fun (k, v) -> k ^ "=" ^ v) r.headers))
    r.body

let render_opt label = function
  | None -> lab label "none"
  | Some r -> lab label (render_response r)

let req body : Http_server.request =
  { method_ = "POST"; path = "/"; query = []; headers = []; body }

let route operation : Protocol.route =
  { group = ""; method_ = "POST"; operation; path = "/"; experimental = false }

(* --- scripted host faces (mirror the SLA queue/log seam) --- *)

let call_log : string list ref = ref []
let log_call line = call_log := !call_log @ [ line ]
let log_printed = ref 0

let drain_log () =
  let rec go i = function
    | [] -> ()
    | line :: rest ->
        if i >= !log_printed then lab "LOG " line;
        go (i + 1) rest
  in
  go 0 !call_log;
  log_printed := List.length !call_log

let outbox : (string * Json.t) list ref = ref []
let out_printed = ref 0

let drain_out () =
  let rec go i = function
    | [] -> ()
    | (target, event) :: rest ->
        if i >= !out_printed then
          lab "OUT " (target ^ " " ^ Json.to_string event);
        go (i + 1) rest
  in
  go 0 !outbox;
  out_printed := List.length !outbox

let drain_out_count label =
  let pending = List.length !outbox - !out_printed in
  lab label (string_of_int pending);
  out_printed := List.length !outbox

let send_to target event = outbox := !outbox @ [ (target, event) ]

let drain_db store printed =
  let rec go i = function
    | [] -> ()
    | script :: rest ->
        if i >= !printed then lab "DB " (Printf.sprintf "%S" script);
        go (i + 1) rest
  in
  go 0 !(store.Sqlite_store.log);
  printed := List.length !(store.Sqlite_store.log)

let gen_queue : (string, gen_error) result list ref = ref []
let gen_json_queue : (Json.t, gen_error) result list ref = ref []
let gen_speech_queue : (string * string, gen_error) result list ref = ref []

let unavailable_error =
  Unavailable
    { message = "Generation credentials are unavailable"; service = None }

let pop queue fallback =
  match !queue with
  | outcome :: rest ->
      queue := rest;
      outcome
  | [] -> fallback

let payload_op name queue payload =
  log_call ("gen." ^ name ^ " payload=" ^ Json.to_string payload);
  pop queue (Error unavailable_error)

let scripted_generate_ops : generate_ops =
  {
    text =
      (fun ~prompt ~model ->
        let model_log =
          match model with
          | None -> "-"
          | Some m ->
              m.provider ^ "/" ^ m.id
              ^ (match m.variant with Some v -> "/" ^ v | None -> "")
        in
        log_call ("gen.text prompt=" ^ prompt ^ " model=" ^ model_log);
        pop gen_queue
          (Error
             (match model with
              | None ->
                  Unavailable
                    {
                      message =
                        "No model specified and no supported model is \
                         available";
                      service = None;
                    }
              | Some _ -> unavailable_error)));
    image = payload_op "image" gen_json_queue;
    decisions = payload_op "decisions" gen_json_queue;
    transcription = payload_op "transcription" gen_json_queue;
    speech =
      (fun payload ->
        log_call ("gen.speech payload=" ^ Json.to_string payload);
        pop gen_speech_queue (Error unavailable_error));
    video_create = payload_op "video_create" gen_json_queue;
    video_get =
      (fun id ->
        log_call ("gen.video_get id=" ^ id);
        pop gen_json_queue
          (Error
             (Video_not_found
                { id; message = Printf.sprintf "Video not found: %s" id })));
  }

let voice_models_list : voice_model list ref = ref []
let voice_queue : (Json.t, gen_error) result list ref = ref []

let scripted_voice_ops : voice_ops =
  {
    models =
      (fun () ->
        log_call "voice.models";
        !voice_models_list);
    connect =
      (fun offer ~session ~transport ->
        log_call
          ("voice.connect model=" ^ offer.model ^ " session="
          ^ (match session with
             | Some value -> Json.to_string value
             | None -> "-")
          ^ " transport=" ^ Json.to_string transport);
        pop voice_queue
          (Error
             (Unavailable
                {
                  message =
                    (if offer.engine.engine_id = "openai-live" then
                       missing_live_key_message
                     else missing_key_message offer.engine.provider);
                  service = Some offer.engine.provider;
                })));
  }

let call state label operation body =
  render_opt label (handler state (req body) (route operation) [])

let call_params state label operation body params =
  render_opt label (handler state (req body) (route operation) params)

(* ================= A. pure helpers ================= *)

let () =
  List.iter
    (fun format ->
      lab "speech_mime " (opt_str format ^ "=" ^ speech_mime format))
    [
      Some "wav"; Some "pcm"; Some "opus"; Some "aac"; Some "flac";
      Some "mp3"; None; Some "ogg"; Some ""; Some "WAV";
    ];
  List.iter
    (fun aspect ->
      lab "valid_aspect " (aspect ^ "=" ^ bool_str (valid_aspect aspect)))
    [ "16:9"; "1.5:1"; ".:."; "16:"; ":9"; "16:9:1"; "abc"; ""; "16 : 9";
      "0:0"; "1..2:3" ];
  let file_cases =
    [
      ("{\"data\":\"AA\",\"mime\":\"image/png\"}", true);
      ("{\"data\":\"AA\",\"mime\":\"IMAGE/PNG\"}", true);
      ("{\"data\":\"AA\",\"mime\":\"text/plain\"}", true);
      ("{\"data\":\"AA\",\"mime\":\"text/plain\"}", false);
      ("{\"data\":\"AA\",\"mime\":\"image\"}", true);
      ("{\"mime\":\"image/png\"}", true);
      ("{\"data\":\"AA\"}", false);
      ("{\"data\":1,\"mime\":\"image/png\"}", true);
      ("\"x\"", false);
    ]
  in
  List.iteri
    (fun i (text, image) ->
      lab
        (Printf.sprintf "valid_file%d " i)
        (bool_str (valid_file ~image (hj text))))
    file_cases;
  let render_model = function
    | None -> "none"
    | Some (m : model_ref) ->
        m.provider ^ "/" ^ m.id ^ "/" ^ opt_str m.variant
  in
  List.iteri
    (fun i text ->
      lab
        (Printf.sprintf "model_ref_of_json%d " i)
        (render_model (model_ref_of_json (hj text))))
    [
      "{\"providerID\":\"p\",\"id\":\"m\",\"variant\":\"v\"}";
      "{\"providerID\":\"p\",\"id\":\"m\"}";
      "{\"providerID\":\"\",\"id\":\"m\"}";
      "{\"providerID\":\"p\"}";
      "{\"providerID\":\"p\",\"id\":\"m\",\"variant\":3}";
      "\"x\"";
      "{}";
    ];
  List.iteri
    (fun i text ->
      lab
        (Printf.sprintf "model_ref%d " i)
        (render_model (model_ref (hj text))))
    [
      "{\"model\":{\"providerID\":\"p\",\"id\":\"m\"}}";
      "{\"model\":null}";
      "{}";
    ];
  let gen_errors =
    [
      Model_not_found { provider = "p"; model = "m"; message = "no model" };
      Unsupported_model
        { provider = "p"; model = "m"; capability = "image"; message = "no" };
      Invalid_request { message = "bad"; field = Some "prompt" };
      Invalid_request { message = "bad"; field = None };
      Provider_request
        {
          provider = "p";
          reason = "rate";
          message = "slow";
          status = Some 429;
          retry_after_ms = Some 1500;
        };
      Provider_request
        {
          provider = "p";
          reason = "rate";
          message = "slow";
          status = None;
          retry_after_ms = None;
        };
      Provider_request
        {
          provider = "p";
          reason = "rate";
          message = "slow";
          status = None;
          retry_after_ms = Some 5;
        };
      Unavailable { message = "down"; service = Some "svc" };
      Unavailable { message = "down"; service = None };
      Video_not_found { id = "v1"; message = "Video not found: v1" };
    ]
  in
  List.iteri
    (fun i e ->
      lab
        (Printf.sprintf "gen_error%d " i)
        (render_response (gen_error_response e)))
    gen_errors;
  List.iter
    (fun (e : voice_engine) ->
      lab "voice_engine "
        (e.engine_id ^ "|" ^ e.provider ^ "|" ^ e.api ^ "|"
        ^ String.concat "," e.transports))
    voice_engines;
  List.iter
    (fun provider ->
      lab "missing_key " (provider ^ "=" ^ missing_key_message provider))
    [ "openai"; "xai"; "google"; "other" ];
  lab "missing_live " missing_live_key_message;
  let sample_model : voice_model =
    {
      model = "m1";
      name = "Model One";
      engine = List.hd voice_engines;
      provider = "openai";
      transports = [ "webrtc"; "websocket" ];
      available = true;
    }
  in
  lab "voice_model_json " (Json.to_string (voice_model_json sample_model));
  lab "error_unknown "
    (render_response (error "NopeError" [ ("x", Json.String "1") ] "msg"));
  lab "error_rpc "
    (render_response
       (error "RpcError"
          [ ("x", Json.String "1"); ("type", Json.String "t") ]
          "msg"));
  lab "error_invalid_kind "
    (render_response (invalid ~kind:"stream_not_found" ~field:"stream" "msg"));
  lab "payload_error " (render_response (payload_error "Expected object"));
  lab "data " (render_response (data (Json.Object [ ("a", Json.Number "1") ])));
  lab "no_content " (render_response no_content);
  List.iteri
    (fun i body ->
      lab
        (Printf.sprintf "parse_body%d " i)
        (match parse_body (req body) with
         | Ok payload -> "ok " ^ Json.to_string payload
         | Error r -> "err " ^ render_response r))
    [
      ""; "  \t\r"; "{}"; " {\"a\":1} "; "[1]"; "123"; "null"; "{bad";
      "\"text\""; "\n{\"a\":1}\n"; "{\"a\":1} extra";
    ]

(* pv helpers direct *)
let () =
  let p = hj "{\"s\":\"x\",\"n\":1.5,\"b\":true,\"o\":{},\"a\":[1],\"z\":null}" in
  render_opt "pv_req_string_ok " (pv_req_string p "s");
  render_opt "pv_req_string_missing " (pv_req_string p "missing");
  render_opt "pv_req_string_wrong " (pv_req_string p "n");
  render_opt "pv_req_string_expected "
    (pv_req_string ~expected:"Provider.ID" ~prefix:[ pv_k "model" ] p "n");
  render_opt "pv_opt_string_ok " (pv_opt_string p "s");
  render_opt "pv_opt_string_missing " (pv_opt_string p "missing");
  render_opt "pv_opt_string_null_reject " (pv_opt_string p "z");
  render_opt "pv_opt_string_null_ok " (pv_opt_string ~null_ok:true p "z");
  render_opt "pv_opt_string_wrong_null_ok "
    (pv_opt_string ~null_ok:true p "n");
  render_opt "pv_opt_string_starts_ok "
    (pv_opt_string ~starts_with:"x" p "s");
  render_opt "pv_opt_string_starts_bad "
    (pv_opt_string ~starts_with:"pre" p "s");
  render_opt "pv_req_bool_ok " (pv_req_bool p "b");
  render_opt "pv_req_bool_wrong " (pv_req_bool p "s");
  render_opt "pv_req_bool_missing " (pv_req_bool p "missing");
  render_opt "pv_opt_bool_null_ok " (pv_opt_bool ~null_ok:true p "z");
  render_opt "pv_opt_bool_wrong " (pv_opt_bool p "s");
  render_opt "pv_req_number_ok " (pv_req_number p "n");
  render_opt "pv_req_number_wrong " (pv_req_number p "s");
  render_opt "pv_opt_number_null_ok " (pv_opt_number ~null_ok:true p "z");
  render_opt "pv_opt_number_wrong " (pv_opt_number p "s");
  render_opt "pv_req_enum_ok "
    (pv_req_enum ~expected:"E" [ "x"; "y" ] p "s");
  render_opt "pv_req_enum_wrong_string "
    (pv_req_enum ~expected:"E" [ "y" ] p "s");
  render_opt "pv_req_enum_wrong_type "
    (pv_req_enum ~expected:"E" [ "x" ] p "n");
  render_opt "pv_req_enum_missing "
    (pv_req_enum ~expected:"E" [ "x" ] p "missing");
  render_opt "pv_opt_enum_null_ok "
    (pv_opt_enum ~expected:"E" ~null_ok:true [ "x" ] p "z");
  render_opt "pv_opt_enum_wrong_string_null_ok "
    (pv_opt_enum ~expected:"E" ~null_ok:true [ "y" ] p "s");
  render_opt "pv_opt_enum_wrong_type_null_ok "
    (pv_opt_enum ~expected:"E" ~null_ok:true [ "x" ] p "n");
  render_opt "pv_req_object_ok " (pv_req_object p "o");
  render_opt "pv_req_object_wrong " (pv_req_object p "a");
  render_opt "pv_opt_object_null_ok " (pv_opt_object ~null_ok:true p "z");
  render_opt "pv_opt_object_wrong " (pv_opt_object p "s");
  let arr = hj "{\"items\":[{\"uri\":\"u\"},{\"uri\":1},{\"x\":1},\"s\"]}" in
  render_opt "pv_array_file_ok "
    (pv_array ~elem:"PromptInput.FileAttachment"
       (hj "{\"items\":[{\"uri\":\"u\"}]}") "items");
  render_opt "pv_array_file_bad_uri "
    (pv_array ~elem:"PromptInput.FileAttachment" arr "items");
  render_opt "pv_array_file_missing_uri "
    (pv_array ~elem:"PromptInput.FileAttachment"
       (hj "{\"items\":[{\"x\":1}]}") "items");
  render_opt "pv_array_file_non_object "
    (pv_array ~elem:"PromptInput.FileAttachment"
       (hj "{\"items\":[\"s\"]}") "items");
  render_opt "pv_array_form_ok "
    (pv_array ~elem:"Form.Field"
       (hj "{\"items\":[{\"key\":\"k\",\"type\":\"string\"}]}") "items");
  render_opt "pv_array_form_bad_type "
    (pv_array ~elem:"Form.Field"
       (hj "{\"items\":[{\"key\":\"k\",\"type\":\"date\"}]}") "items");
  render_opt "pv_array_form_missing_key "
    (pv_array ~elem:"Form.Field" (hj "{\"items\":[{\"type\":\"string\"}]}")
       "items");
  render_opt "pv_array_perm_ok "
    (pv_array ~elem:"Permission.Rule"
       (hj
          "{\"items\":[{\"action\":\"a\",\"resource\":\"r\",\"effect\":\"ask\"}]}")
       "items");
  render_opt "pv_array_perm_missing_effect "
    (pv_array ~elem:"Permission.Rule"
       (hj "{\"items\":[{\"action\":\"a\",\"resource\":\"r\"}]}") "items");
  render_opt "pv_array_perm_bad_effect "
    (pv_array ~elem:"Permission.Rule"
       (hj
          "{\"items\":[{\"action\":\"a\",\"resource\":\"r\",\"effect\":\"maybe\"}]}")
       "items");
  render_opt "pv_array_perm_missing_action "
    (pv_array ~elem:"Permission.Rule"
       (hj "{\"items\":[{\"resource\":\"r\",\"effect\":\"ask\"}]}") "items");
  render_opt "pv_array_elem_string_ok "
    (pv_array ~elem_string:true (hj "{\"items\":[\"a\",\"b\"]}") "items");
  render_opt "pv_array_elem_string_bad "
    (pv_array ~elem_string:true (hj "{\"items\":[\"a\",2]}") "items");
  render_opt "pv_array_elem_object_bad "
    (pv_array ~elem:"object" (hj "{\"items\":[1]}") "items");
  render_opt "pv_array_required_missing "
    (pv_array ~required:true p "missing");
  render_opt "pv_array_optional_missing " (pv_array p "missing");
  render_opt "pv_array_null_ok " (pv_array ~null_ok:true p "z");
  render_opt "pv_array_not_array " (pv_array p "o");
  render_opt "pv_record_ok "
    (pv_record (hj "{\"env\":{\"A\":\"1\",\"B\":\"2\"}}") "env");
  render_opt "pv_record_bad "
    (pv_record (hj "{\"env\":{\"A\":1}}") "env");
  render_opt "pv_record_weird_key "
    (pv_record (hj "{\"env\":{\"a\\\"b\\nc\":1}}") "env");
  render_opt "pv_record_required_missing "
    (pv_record ~required:true p "missing");
  render_opt "pv_record_not_object " (pv_record p "a");
  render_opt "pv_model_ok "
    (pv_model (hj "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"}}") "model");
  render_opt "pv_model_missing_id "
    (pv_model (hj "{\"model\":{\"providerID\":\"p\"}}") "model");
  render_opt "pv_model_missing_provider "
    (pv_model (hj "{\"model\":{\"id\":\"m\"}}") "model");
  render_opt "pv_model_bad_variant "
    (pv_model
       (hj "{\"model\":{\"id\":\"m\",\"providerID\":\"p\",\"variant\":1}}")
       "model");
  render_opt "pv_model_not_object " (pv_model p "s");
  render_opt "pv_model_null_ok " (pv_model ~null_ok:true p "z");
  render_opt "pv_model_required_missing "
    (pv_model ~required:true p "missing");
  render_opt "pv_location_ok "
    (pv_location (hj "{\"loc\":{\"directory\":\"/tmp\"}}") "loc");
  render_opt "pv_location_missing_dir "
    (pv_location (hj "{\"loc\":{}}") "loc");
  render_opt "pv_location_not_object " (pv_location p "s");
  render_opt "pv_delivery_req_ok "
    (pv_delivery ~required:true (hj "{\"delivery\":\"steer\"}"));
  render_opt "pv_delivery_req_missing " (pv_delivery ~required:true p);
  render_opt "pv_delivery_opt_null "
    (pv_delivery (hj "{\"delivery\":null}"));
  render_opt "pv_delivery_opt_bad "
    (pv_delivery (hj "{\"delivery\":\"later\"}"));
  render_opt "pv_delivery_opt_bad_type "
    (pv_delivery (hj "{\"delivery\":1}"))

(* pv_validate direct *)
let () =
  let cases =
    [
      ("generate.speech", "{}");
      ("generate.transcription", "{}");
      ("generate.text", "{}");
      ("generate.text", "{\"prompt\":1}");
      ("generate.text", "{\"prompt\":\"hi\",\"model\":null}");
      ("generate.text", "{\"prompt\":\"hi\",\"model\":\"x\"}");
      ("generate.textLegacy", "{\"prompt\":\"hi\"}");
      ("generate.image", "{\"prompt\":\"hi\"}");
      ("generate.image",
       "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"aspect\":1}");
      ("generate.image",
       "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"images\":{},\"n\":\"x\"}");
      ("generate.image",
       "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"n\":null}");
      ("generate.video.create",
       "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"aspect\":\"auto\"}");
      ("generate.video.create",
       "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"aspect\":\"16:9\"}");
      ("generate.video.create",
       "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"aspect\":\"1.5:1\"}");
      ("generate.video.create",
       "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"aspect\":1}");
      ("generate.decisions", "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"}}");
      ("generate.decisions",
       "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"input\":[]}");
      ("generate.decisions",
       "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"input\":[],\"questions\":[]}");
      ("voice.session", "{}");
      ("voice.session", "{\"model\":\"m\"}");
      ("voice.session", "{\"model\":\"m\",\"transport\":\"x\"}");
      ("voice.session",
       "{\"model\":\"m\",\"transport\":{\"type\":\"websocket\"}}");
      ("voice.session",
       "{\"model\":\"m\",\"transport\":{\"type\":\"webrtc\"}}");
      ("voice.session",
       "{\"model\":\"m\",\"transport\":{\"type\":\"webrtc\",\"sdp\":\"v=0\"}}");
      ("voice.session",
       "{\"model\":\"m\",\"transport\":{\"type\":\"carrier\"}}");
      ("space.write", "{}");
      ("space.write", "{\"changes\":[1]}");
      ("space.write", "{\"changes\":[{}]}");
      ("space.sync", "{\"spaces\":[\"a\"]}");
      ("space.subscribe", "{\"spaces\":[]}");
      ("space.unsubscribe", "{\"stream\":\"s\",\"spaces\":[\"a\",1]}");
      ("space.reset", "not json");
      ("unknown.op", "not json");
      ("generate.text", "");
      ("generate.text", "[1]");
      ("generate.text", "{bad");
    ]
  in
  List.iteri
    (fun i (operation, body) ->
      render_opt
        (Printf.sprintf "pv_validate%d " i)
        (pv_validate operation (req body)))
    cases

(* ================= B. dispatch + default ops ================= *)

let state = make_state ()
let () = state.space.epoch <- "epoch-1"

let () =
  call state "dispatch_unknown " "unknown.op" "{}";
  call state "dispatch_experimental_only " "experimental." "{}";
  call state "dispatch_experimental_text " "experimental.generate.text" "{}";
  call state "dispatch_generate_unknown " "generate.unknown" "{}";
  call state "dispatch_space_unknown " "space.unknown" "{}";
  call state "dispatch_voice_unknown " "voice.unknown" "{}";
  call state "dispatch_prefix_partial " "experimentalx.generate.text" "{}";
  call state "gen_text_default_no_model " "generate.text"
    "{\"prompt\":\"hi\"}";
  call state "gen_text_default_model " "generate.text"
    "{\"prompt\":\"hi\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"}}";
  call state "gen_text_legacy_default " "generate.textLegacy"
    "{\"prompt\":\"hi\"}";
  call state "gen_image_default " "generate.image"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\"}";
  call state "gen_image_bad_aspect " "generate.image"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"aspect\":\"wide\"}";
  call state "gen_image_bad_file " "generate.image"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"images\":[{\"data\":\"AA\",\"mime\":\"text/plain\"}]}";
  call state "gen_image_good_file " "generate.image"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"aspect\":\"1.5:1\",\"images\":[{\"data\":\"AA\",\"mime\":\"image/png\"}]}";
  call state "gen_decisions_default " "generate.decisions"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"input\":[],\"questions\":[{\"name\":\"q1\"}]}";
  call state "gen_decisions_no_name " "generate.decisions"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"input\":[],\"questions\":[{}]}";
  call state "gen_decisions_repeated " "generate.decisions"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"input\":[],\"questions\":[{\"name\":\"q\"},{\"name\":\"q\"}]}";
  call state "gen_decisions_empty " "generate.decisions"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"input\":[],\"questions\":[]}";
  call state "gen_speech_404 " "generate.speech"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"text\":\"hi\"}";
  call state "gen_transcription_404 " "generate.transcription"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"audio\":{\"data\":\"AA\",\"mime\":\"audio/wav\"}}";
  call state "gen_video_create_default " "generate.video.create"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"aspect\":\"auto\"}";
  call_params state "gen_video_get_default " "generate.video.get" ""
    [ ("id", "vid-9") ];
  call state "gen_video_get_no_param " "generate.video.get" "";
  call state "voice_models_default " "voice.models" "";
  call state "voice_session_default_unknown " "voice.session"
    "{\"model\":\"m1\",\"transport\":{\"type\":\"websocket\"}}";
  (* handler layer direct, bypassing pv_validate *)
  let direct op body =
    render_opt ("gen_direct_" ^ op ^ " ")
      (generate_handler state.generate_ops op (req body) [])
  in
  direct "generate.image" "{\"prompt\":\"hi\"}";
  direct "generate.image" "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"}}";
  direct "generate.decisions" "{\"prompt\":\"hi\"}";
  direct "generate.transcription"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"}}";
  direct "generate.transcription"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"audio\":{\"data\":\"AA\",\"mime\":\"audio/wav\"}}";
  direct "generate.speech"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"text\":\"\"}";
  direct "generate.speech"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"text\":\"hi\"}";
  direct "generate.video.create"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"hi\",\"aspect\":\"wide\"}";
  direct "generate.text" "{\"model\":null}";
  direct "generate.unknown" "{}";
  let vdirect label body =
    render_opt label (voice_handler state.voice_ops "voice.session" (req body))
  in
  vdirect "voice_direct_missing_both " "{}";
  vdirect "voice_direct_missing_transport " "{\"model\":\"m\"}";
  vdirect "voice_direct_bad_transport_type "
    "{\"model\":\"m\",\"transport\":{\"type\":\"carrier\"}}";
  drain_log ()

(* ================= C. scripted generate ================= *)

let () =
  state.generate_ops <- scripted_generate_ops;
  gen_queue :=
    [
      Ok "hello text";
      Error
        (Model_not_found
           { provider = "p"; model = "m"; message = "gone" });
    ];
  gen_json_queue :=
    [
      Ok (hj "{\"url\":\"img\"}");
      Ok (hj "{\"answers\":[1]}");
      Error
        (Provider_request
           {
             provider = "p";
             reason = "down";
             message = "boom";
             status = Some 503;
             retry_after_ms = None;
           });
      Ok (hj "{\"id\":\"vid-1\"}");
      Ok (hj "{\"id\":\"vid-1\",\"status\":\"done\"}");
    ];
  gen_speech_queue := [ Ok ("audio/wav", "RIFFdata") ];
  call state "gen_text_ok " "generate.text"
    "{\"prompt\":\"hi\",\"model\":{\"id\":\"m\",\"providerID\":\"p\",\"variant\":\"v\"}}";
  call state "gen_text_legacy_err " "generate.textLegacy"
    "{\"prompt\":\"again\"}";
  call state "gen_image_ok " "generate.image"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"draw\"}";
  call state "gen_decisions_ok " "generate.decisions"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"input\":[{\"x\":1}],\"questions\":[{\"name\":\"q\"}]}";
  render_opt "gen_transcription_err "
    (generate_handler state.generate_ops "generate.transcription"
       (req
          "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"audio\":{\"data\":\"AA\",\"mime\":\"audio/wav\"}}")
       []);
  render_opt "gen_speech_ok "
    (generate_handler state.generate_ops "generate.speech"
       (req "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"text\":\"say\"}")
       []);
  call state "gen_video_create_ok " "generate.video.create"
    "{\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"prompt\":\"clip\"}";
  call_params state "gen_video_get_ok " "generate.video.get" ""
    [ ("id", "vid-1") ];
  call state "gen_text_queue_dry " "generate.text" "{\"prompt\":\"hi\"}";
  call_params state "gen_video_get_queue_dry " "generate.video.get" ""
    [ ("id", "vid-2") ];
  drain_log ()

(* ================= D. scripted voice ================= *)

let engine_by_id id = List.find (fun e -> e.engine_id = id) voice_engines

let () =
  state.voice_ops <- scripted_voice_ops;
  voice_models_list :=
    [
      {
        model = "gpt-live";
        name = "GPT Live";
        engine = engine_by_id "openai-live";
        provider = "openai";
        transports = [ "webrtc" ];
        available = false;
      };
      {
        model = "realtime-1";
        name = "Realtime One";
        engine = engine_by_id "openai-realtime";
        provider = "openai";
        transports = [ "webrtc"; "websocket" ];
        available = true;
      };
      {
        model = "xai-1";
        name = "xAI One";
        engine = engine_by_id "xai-realtime";
        provider = "xai";
        transports = [ "websocket" ];
        available = true;
      };
    ];
  voice_queue :=
    [
      Ok (hj "{\"type\":\"websocket\",\"url\":\"wss://x\"}");
      Error
        (Unavailable { message = "no key"; service = Some "openai" });
    ];
  call state "voice_models_scripted " "voice.models" "";
  call state "voice_session_unknown " "voice.session"
    "{\"model\":\"nope\",\"transport\":{\"type\":\"websocket\"}}";
  call state "voice_session_wrong_transport " "voice.session"
    "{\"model\":\"xai-1\",\"transport\":{\"type\":\"webrtc\",\"sdp\":\"v=0\"}}";
  call state "voice_session_ws_ok " "voice.session"
    "{\"model\":\"realtime-1\",\"session\":{\"voice\":\"alloy\"},\"transport\":{\"type\":\"websocket\"}}";
  call state "voice_session_webrtc_err " "voice.session"
    "{\"model\":\"gpt-live\",\"transport\":{\"type\":\"webrtc\",\"sdp\":\"v=0\"}}";
  call state "voice_session_queue_dry_live " "voice.session"
    "{\"model\":\"gpt-live\",\"transport\":{\"type\":\"webrtc\",\"sdp\":\"v=0\"}}";
  call state "voice_session_queue_dry_xai " "voice.session"
    "{\"model\":\"xai-1\",\"transport\":{\"type\":\"websocket\"}}";
  render_opt "voice_direct_sdp_missing "
    (voice_handler state.voice_ops "voice.session"
       (req "{\"model\":\"realtime-1\",\"transport\":{\"type\":\"webrtc\"}}"));
  render_opt "voice_direct_bad_type "
    (voice_handler state.voice_ops "voice.session"
       (req
          "{\"model\":\"realtime-1\",\"transport\":{\"type\":\"carrier\"}}"));
  render_opt "voice_direct_no_type "
    (voice_handler state.voice_ops "voice.session"
       (req "{\"model\":\"realtime-1\",\"transport\":{}}"));
  drain_log ()

(* ================= E. space ================= *)

let () =
  extension_open state "s1" (send_to "s1");
  state.space.listeners <- [ send_to "listener" ];
  call state "space_write1 " "space.write"
    "{\"changes\":[{\"space\":\"a\",\"key\":\"k1\",\"value\":\"v1\"},{\"space\":\"a\",\"key\":\"k2\",\"value\":\"v2\"},{\"space\":\"b\",\"key\":\"k1\",\"value\":\"x\"}]}";
  drain_out ();
  call state "space_write_same_and_delete " "space.write"
    "{\"changes\":[{\"space\":\"a\",\"key\":\"k1\",\"value\":\"v1\"},{\"space\":\"a\",\"key\":\"k2\",\"value\":null},{\"space\":\"a\",\"key\":\"k2\",\"value\":null},{\"space\":\"a\",\"key\":\"nope\",\"value\":null}]}";
  drain_out ();
  call state "space_sync_snapshot " "space.sync"
    "{\"spaces\":[{\"space\":\"a\"},{\"space\":\"b\"},{\"space\":\"empty\"}]}";
  call state "space_sync_delta1 " "space.sync"
    "{\"spaces\":[{\"space\":\"a\",\"cursor\":\"epoch-1.1\"}]}";
  call state "space_sync_delta0 " "space.sync"
    "{\"spaces\":[{\"space\":\"a\",\"cursor\":\"epoch-1.0\"}]}";
  call state "space_sync_bad_epoch " "space.sync"
    "{\"spaces\":[{\"space\":\"a\",\"cursor\":\"other.1\"}]}";
  call state "space_sync_future " "space.sync"
    "{\"spaces\":[{\"space\":\"a\",\"cursor\":\"epoch-1.99\"}]}";
  call state "space_sync_snapshot_page " "space.sync"
    "{\"spaces\":[{\"space\":\"a\",\"cursor\":\"epoch-1.0.3\"}]}";
  call state "space_sync_cursor_number " "space.sync"
    "{\"spaces\":[{\"space\":\"a\",\"cursor\":3}]}";
  call state "space_sync_repeated " "space.sync"
    "{\"spaces\":[{\"space\":\"a\"},{\"space\":\"a\"}]}";
  call state "space_sync_bad_name " "space.sync"
    "{\"spaces\":[{\"space\":\"bad name!\"}]}";
  call state "space_sync_empty " "space.sync" "{\"spaces\":[]}";
  (* direct page/cursor faces *)
  let render_page label (page, used) =
    lab label
      ("used=" ^ string_of_int used ^ " " ^ Json.to_string page)
  in
  render_page "page_delta_limit1 "
    (space_page state.space "a" (Some "epoch-1.0") 1);
  render_page "page_delta_limit0 "
    (space_page state.space "a" (Some "epoch-1.0") 0);
  render_page "page_snapshot_limit1 " (space_page state.space "a" None 1);
  render_page "page_snapshot_limit0 " (space_page state.space "a" None 0);
  render_page "page_snapshot_cursor "
    (space_page state.space "a" (Some "epoch-1.0.3") 1);
  List.iter
    (fun cursor ->
      lab "parse_cursor "
        (cursor ^ "="
        ^ (match space_parse_cursor state.space cursor with
           | None -> "none"
           | Some (since, head) ->
               string_of_int since ^ ","
               ^ (match head with
                  | Some h -> string_of_int h
                  | None -> "-"))))
    [
      "epoch-1.0"; "epoch-1.007"; "epoch-1.1.2"; "epoch-1."; "epoch-1.x";
      "epoch-1.1.2.3"; "epoch-1"; "epoch-2.1"; "epoch-1.-1";
    ];
  (* subscribe catch-up + live delivery *)
  call state "space_subscribe_catchup " "space.subscribe"
    "{\"stream\":\"s1\",\"spaces\":[{\"space\":\"a\",\"cursor\":\"epoch-1.2\"}]}";
  drain_out ();
  call state "space_write_live " "space.write"
    "{\"changes\":[{\"space\":\"a\",\"key\":\"k3\",\"value\":\"v3\"},{\"space\":\"b\",\"key\":\"k2\",\"value\":\"y\"}]}";
  drain_out ();
  call state "space_unsubscribe " "space.unsubscribe"
    "{\"stream\":\"s1\",\"spaces\":[\"a\"]}";
  call state "space_write_after_unsub " "space.write"
    "{\"changes\":[{\"space\":\"a\",\"key\":\"k4\",\"value\":\"v4\"}]}";
  drain_out ();
  call state "space_subscribe_unknown_stream " "space.subscribe"
    "{\"stream\":\"ghost\",\"spaces\":[{\"space\":\"a\",\"cursor\":\"epoch-1.0\"}]}";
  call state "space_subscribe_bad_cursor " "space.subscribe"
    "{\"stream\":\"s1\",\"spaces\":[{\"space\":\"a\",\"cursor\":\"bogus\"}]}";
  drain_out ();
  call state "space_subscribe_repeated " "space.subscribe"
    "{\"stream\":\"s1\",\"spaces\":[{\"space\":\"a\",\"cursor\":\"epoch-1.0\"},{\"space\":\"a\",\"cursor\":\"epoch-1.0\"}]}";
  call state "space_unsubscribe_unknown " "space.unsubscribe"
    "{\"stream\":\"ghost\",\"spaces\":[\"a\"]}";
  call state "space_unsubscribe_repeated " "space.unsubscribe"
    "{\"stream\":\"s1\",\"spaces\":[\"a\",\"a\"]}";
  call state "space_unsubscribe_bad_name " "space.unsubscribe"
    "{\"stream\":\"s1\",\"spaces\":[\"bad name\"]}";
  call state "space_subscribe_empty " "space.subscribe"
    "{\"stream\":\"s1\",\"spaces\":[]}";
  (* write validation *)
  call state "space_write_empty " "space.write" "{\"changes\":[]}";
  call state "space_write_bad_value " "space.write"
    "{\"changes\":[{\"space\":\"a\",\"key\":\"k\",\"value\":1}]}";
  call state "space_write_missing_key " "space.write"
    "{\"changes\":[{\"space\":\"a\",\"value\":\"v\"}]}";
  call state "space_write_bad_space " "space.write"
    "{\"changes\":[{\"space\":\"bad name\",\"key\":\"k\",\"value\":\"v\"}]}";
  call state "space_write_empty_key " "space.write"
    "{\"changes\":[{\"space\":\"a\",\"key\":\"\",\"value\":\"v\"}]}";
  call state "space_write_long_key " "space.write"
    ("{\"changes\":[{\"space\":\"a\",\"key\":\""
    ^ String.make 1025 'k'
    ^ "\",\"value\":\"v\"}]}");
  call state "space_write_long_space " "space.write"
    ("{\"changes\":[{\"space\":\""
    ^ String.make 129 's'
    ^ "\",\"key\":\"k\",\"value\":\"v\"}]}");
  let many_changes n =
    let buf = Buffer.create 1024 in
    Buffer.add_string buf "{\"changes\":[";
    for i = 0 to n - 1 do
      if i > 0 then Buffer.add_char buf ',';
      Buffer.add_string buf
        (Printf.sprintf "{\"space\":\"many\",\"key\":\"k%d\",\"value\":\"v\"}"
           i)
    done;
    Buffer.add_string buf "]}";
    Buffer.contents buf
  in
  call state "space_write_too_many " "space.write" (many_changes 1025);
  call state "space_write_value_too_big " "space.write"
    ("{\"changes\":[{\"space\":\"huge\",\"key\":\"k\",\"value\":\""
    ^ String.make (1024 * 1024 + 1) 'x'
    ^ "\"}]}");
  call state "space_write_value_exact_1mib " "space.write"
    ("{\"changes\":[{\"space\":\"huge\",\"key\":\"k\",\"value\":\""
    ^ String.make (1024 * 1024) 'x'
    ^ "\"}]}");
  drain_out_count "out_after_huge ";
  let many_spaces n =
    let buf = Buffer.create 256 in
    Buffer.add_string buf "{\"spaces\":[";
    for i = 0 to n - 1 do
      if i > 0 then Buffer.add_char buf ',';
      Buffer.add_string buf (Printf.sprintf "{\"space\":\"s%d\"}" i)
    done;
    Buffer.add_string buf "]}";
    Buffer.contents buf
  in
  call state "space_sync_too_many " "space.sync" (many_spaces 101);
  (* direct write heads order: first appearance, last revision *)
  let heads =
    space_write state.space
      [
        { space = "b"; key = "k9"; value = Some "1" };
        { space = "a"; key = "k9"; value = Some "2" };
        { space = "b"; key = "k10"; value = Some "3" };
        { space = "c"; key = "gone"; value = None };
      ]
  in
  lab "space_write_heads "
    (String.concat ";"
       (List.map
          (fun (space, revision, cursor) ->
            space ^ "=" ^ string_of_int revision ^ "@" ^ cursor)
          heads));
  drain_out ();
  (* reset rotates the epoch; old cursors fall back to snapshot *)
  call state "space_reset " "space.reset" "";
  state.space.epoch <- "epoch-2";
  call state "space_sync_after_reset_old_cursor " "space.sync"
    "{\"spaces\":[{\"space\":\"a\",\"cursor\":\"epoch-1.0\"}]}";
  call state "space_write_after_reset " "space.write"
    "{\"changes\":[{\"space\":\"a\",\"key\":\"k5\",\"value\":\"v5\"}]}";
  drain_out ();
  call state "space_reset2 " "experimental.space.reset" "";
  state.space.epoch <- "epoch-3";
  call state "space_sync_epoch3 " "space.sync"
    "{\"spaces\":[{\"space\":\"a\"}]}"

(* ================= F. DB attach / persistence ================= *)

let () =
  Message.Identifier.counter := 100;
  let db_state = make_state () in
  db_state.space.epoch <- "epoch-9";
  let store = Sqlite_store.make () in
  store.Sqlite_store.exec_queue <- [ Ok () ];
  store.Sqlite_store.query_one_queue <- [ Ok (Some [ Some "stored-epoch" ]) ];
  store.Sqlite_store.query_queue <-
    [
      Ok
        [
          [ Some "floor:sp1"; Some "7" ];
          [ Some "floor:sp2"; Some "abc" ];
          [ Some "other"; Some "3" ];
          [ Some "floor:"; Some "3" ];
          [ Some "floor:sp3"; None ];
          [ None; Some "1" ];
        ];
      Ok
        [
          [ Some "sp1"; Some "k1"; Some "v1"; Some "5" ];
          [ Some "sp1"; Some "k2"; None; Some "9" ];
          [ Some "sp2"; Some "k"; Some "x"; Some "3" ];
          [ Some "sp1"; Some "bad"; Some "v"; Some "zz" ];
          [ None; Some "k"; Some "v"; Some "1" ];
          [ Some "sp1"; Some "k3"; Some "v3"; None ];
        ];
    ];
  attach_db db_state store;
  let printed = ref 0 in
  drain_db store printed;
  lab "db_epoch " db_state.space.epoch;
  lab "db_floor_sp1 " (string_of_int (space_floor db_state.space "sp1"));
  lab "db_head_sp1 " (string_of_int (space_head db_state.space "sp1"));
  call db_state "db_sync_snapshot " "space.sync"
    "{\"spaces\":[{\"space\":\"sp1\"}]}";
  call db_state "db_sync_below_floor " "space.sync"
    "{\"spaces\":[{\"space\":\"sp1\",\"cursor\":\"stored-epoch.6\"}]}";
  call db_state "db_sync_delta_floor " "space.sync"
    "{\"spaces\":[{\"space\":\"sp1\",\"cursor\":\"stored-epoch.7\"}]}";
  call db_state "db_sync_delta_head " "space.sync"
    "{\"spaces\":[{\"space\":\"sp1\",\"cursor\":\"stored-epoch.9\"}]}";
  extension_open db_state "ds" (send_to "ds");
  db_state.space.listeners <- [ send_to "dlistener" ];
  call db_state "db_subscribe " "space.subscribe"
    "{\"stream\":\"ds\",\"spaces\":[{\"space\":\"sp1\",\"cursor\":\"stored-epoch.9\"}]}";
  call db_state "db_write " "space.write"
    "{\"changes\":[{\"space\":\"sp1\",\"key\":\"k4\",\"value\":\"v4\"},{\"space\":\"sp1\",\"key\":\"k1\",\"value\":null}]}";
  drain_out ();
  drain_db store printed;
  (* attach with every read failing; epoch stays, writes and
     reset still persist scripts *)
  Message.Identifier.counter := 200;
  let fail_state = make_state () in
  fail_state.space.epoch <- "epoch-9b";
  let fail_store = Sqlite_store.make () in
  fail_store.Sqlite_store.exec_queue <- [ Error "exec down" ];
  fail_store.Sqlite_store.query_queue <-
    [ Error "floor down"; Error "data down" ];
  attach_db fail_state fail_store;
  let fail_printed = ref 0 in
  drain_db fail_store fail_printed;
  lab "db_fail_epoch " fail_state.space.epoch;
  call fail_state "db_fail_write " "space.write"
    "{\"changes\":[{\"space\":\"sp\",\"key\":\"k\",\"value\":\"v\"}]}";
  call fail_state "db_fail_reset " "space.reset" "";
  let hex_encode text =
    let buf = Buffer.create (String.length text * 2) in
    String.iter
      (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
      text;
    Buffer.contents buf
  in
  replacements :=
    (hex_encode fail_state.space.epoch, hex_encode "epoch-10b")
    :: (fail_state.space.epoch, "epoch-10b") :: !replacements;
  fail_state.space.epoch <- "epoch-10b";
  drain_db fail_store fail_printed;
  call fail_state "db_fail_sync " "space.sync"
    "{\"spaces\":[{\"space\":\"sp\"}]}";
  (* purge past the tombstone limit, seeded directly *)
  for i = 1 to 10002 do
    Hashtbl.replace fail_state.space.rows
      ("p", Printf.sprintf "k%d" i)
      { stored = None; revision = i }
  done;
  space_purge fail_state.space "p";
  lab "purge_floor " (string_of_int (space_floor fail_state.space "p"));
  let remaining =
    Hashtbl.fold
      (fun (space, _) _ acc -> if space = "p" then acc + 1 else acc)
      fail_state.space.rows 0
  in
  lab "purge_remaining " (string_of_int remaining);
  drain_db fail_store fail_printed;
  (* epoch query answers no row *)
  let none_state = make_state () in
  none_state.space.epoch <- "epoch-9c";
  let none_store = Sqlite_store.make () in
  none_store.Sqlite_store.exec_queue <- [ Ok () ];
  none_store.Sqlite_store.query_one_queue <- [ Ok None ];
  none_store.Sqlite_store.query_queue <- [ Ok []; Ok [] ];
  attach_db none_state none_store;
  let none_printed = ref 0 in
  drain_db none_store none_printed;
  lab "db_none_epoch " none_state.space.epoch

(* ================= G. configure / default_handler ================= *)

let () =
  default_state.space.epoch <- "epoch-d";
  let store = Sqlite_store.make () in
  store.Sqlite_store.exec_queue <- [ Ok () ];
  store.Sqlite_store.query_one_queue <- [ Ok None ];
  store.Sqlite_store.query_queue <- [ Ok []; Ok [] ];
  gen_queue := [ Ok "default text" ];
  voice_models_list := [];
  configure ~generate_ops:scripted_generate_ops
    ~voice_ops:scripted_voice_ops ~db:store ();
  let printed = ref 0 in
  drain_db store printed;
  render_opt "default_gen_text "
    (default_handler
       (req "{\"prompt\":\"hi\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"}}")
       (route "generate.text") []);
  render_opt "default_space_write "
    (default_handler
       (req "{\"changes\":[{\"space\":\"a\",\"key\":\"k\",\"value\":\"v\"}]}")
       (route "space.write") []);
  render_opt "default_space_sync "
    (default_handler (req "{\"spaces\":[{\"space\":\"a\"}]}")
       (route "experimental.space.sync") []);
  render_opt "default_voice_models "
    (default_handler (req "") (route "voice.models") []);
  drain_log ();
  drain_db store printed

(* ================= H. sync/subscribe budget ================= *)

let () =
  Message.Identifier.counter := 0;
  let big = make_state () in
  big.space.epoch <- "epoch-big";
  let changes =
    List.init 501 (fun i ->
        {
          space = "big";
          key = Printf.sprintf "k%03d" i;
          value = Some "v";
        })
  in
  let heads = space_write big.space changes in
  lab "big_heads "
    (String.concat ";"
       (List.map
          (fun (space, revision, cursor) ->
            space ^ "=" ^ string_of_int revision ^ "@" ^ cursor)
          heads));
  let page_summary label pages =
    lab label
      (string_of_int (List.length pages)
      ^ ":"
      ^ String.concat ";"
          (List.map
             (fun page ->
               let entries =
                 match Json.find "entries" page with
                 | Some (Json.Array items) -> List.length items
                 | _ -> -1
               in
               let revision =
                 match Json.find "revision" page with
                 | Some (Json.Number n) -> n
                 | _ -> "?"
               in
               let next =
                 match Json.find "next" page with
                 | Some (Json.String s) -> s
                 | _ -> "-"
               in
               Printf.sprintf "rev=%s entries=%d next=%s" revision entries
                 next)
             pages))
  in
  page_summary "big_sync_budget "
    (space_sync big.space [ ("big", None); ("other", None) ]);
  page_summary "big_sync_budget_other_first "
    (space_sync big.space [ ("other", None); ("big", None) ]);
  page_summary "big_sync_delta "
    (space_sync big.space [ ("big", Some "epoch-big.500") ]);
  extension_open big "bs" (send_to "bs");
  lab "big_subscribe_over_budget "
    (bool_str
       (space_subscribe big.space "bs" [ ("big", "epoch-big.0") ]));
  drain_out ();
  lab "big_subscribe_exact_budget "
    (bool_str
       (space_subscribe big.space "bs" [ ("big", "epoch-big.1") ]));
  drain_out_count "big_subscribe_events ";
  lab "big_unsubscribe "
    (bool_str (space_unsubscribe big.space "bs" [ "big" ]));
  lab "big_subscribe_unknown "
    (bool_str
       (space_subscribe big.space "ghost" [ ("big", "epoch-big.0") ]));
  space_detach big.space "bs";
  lab "big_subscribe_after_detach "
    (bool_str
       (space_subscribe big.space "bs" [ ("big", "epoch-big.0") ]));
  drain_out_count "big_final_out ";
  lab "done " "server_media"
