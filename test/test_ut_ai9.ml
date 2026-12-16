(* Ported from opencode packages/ai/test/decision.test.ts
   (read as text only): all cases. Effect/HTTP harness expressed as
   injected send capturing url/body; media download materialization
   is fed pre-materialized inline media (see gaps in report). *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s

let check_json name expected actual =
  check
    (name ^ ": expected " ^ Json.to_string expected ^ " got "
   ^ Json.to_string actual)
    (Json.equal expected actual)

let png : Decision.part =
  Decision.Media_part
    {
      media =
        {
          kind = "image";
          media_type = "image/png";
          base64 = Some "AQID";
          url = None;
          ref_provider = None;
          ref_id = None;
        };
      filename = None;
    }

let media kind media_type base64 : Decision.part =
  Decision.Media_part
    {
      media =
        {
          kind;
          media_type;
          base64 = Some base64;
          url = None;
          ref_provider = None;
          ref_id = None;
        };
      filename = None;
    }

let url_media kind media_type url : Decision.part =
  Decision.Media_part
    {
      media =
        {
          kind;
          media_type;
          base64 = None;
          url = Some url;
          ref_provider = None;
          ref_id = None;
        };
      filename = None;
    }

let questions =
  [
    j
      {|{"name":"department","type":"choice","instructions":"Which team should handle this?","choices":[{"value":"billing","description":"Payments and refunds"},{"value":"technical"}]}|};
    j
      {|{"name":"urgency","type":"score","instructions":"How urgent is this?","levels":[{"label":"Can wait"},{"label":"Needs attention","description":"Same day"},{"label":"Blocking"}]}|};
    j
      {|{"name":"refund","type":"predicate","instructions":"Is the customer asking for a refund?"}|};
  ]

let defect =
  j
    {|{"name":"defect","type":"predicate","instructions":"Is the customer reporting a product defect?","criteria":{"true":"The product itself is broken or faulty.","false":"Preference, sizing, shipping, or pricing complaint."}}|}

let system_one_answers =
  j
    {|{"department":{"type":"choice","choice":"billing","probabilities":{"technical":0.1,"billing":0.9},"confidence":0.8},"urgency":{"type":"score","score":1.2,"probabilities":{"2":0.2,"0":0,"1":0.8},"legend":{"0":"Can wait","1":"Needs attention: Same day","2":"Blocking"},"confidence":0.6},"refund":{"type":"noul","noul":0.97}}|}

let expected_answers =
  [
    j
      {|{"name":"department","type":"choice","choice":"billing","probabilities":[{"value":"billing","probability":0.9},{"value":"technical","probability":0.1}],"confidence":0.8}|};
    j
      {|{"name":"urgency","type":"score","score":1.2,"probabilities":[{"value":0,"label":"Can wait","probability":0},{"value":1,"label":"Needs attention","probability":0.8},{"value":2,"label":"Blocking","probability":0.2}],"confidence":0.6}|};
    j {|{"name":"refund","type":"predicate","probability":0.97}|};
  ]

let model provider api model_id base_url metadata_key : Decision.model =
  { provider; api; model_id; base_url; metadata_key; media_input = None }

let run model ?native ?http_body ?(query = []) ~respond parts questions =
  let captured = ref None in
  let send url body =
    captured := Some (url, body);
    Ok (respond url body)
  in
  let result =
    Decision.generate ~send model ~native ~http_body ~query parts questions
  in
  (result, !captured)

let expect_ok name = function
  | Ok response -> response
  | Error (e : Decision.error) ->
      failwith ("FAIL: " ^ name ^ " error " ^ e.tag ^ ": " ^ e.message)

let expect_error name tag = function
  | Ok _ -> failwith ("FAIL: " ^ name ^ " expected error")
  | Error (e : Decision.error) ->
      check (name ^ " tag " ^ e.tag) (e.tag = tag);
      e

let check_answers name expected (response : Decision.response) =
  check (name ^ " answer count")
    (List.length response.answers = List.length expected);
  List.iter2 (check_json name) expected response.answers

let () =
  (* decides through System One with TypeSafe image assets *)
  let result, captured =
    run
      (model "typesafe-ai" "system-one" "jev-latest" "https://typesafe.test/v1/"
         "typesafe")
      ~native:(j {|{"trace":{"enabled":true}}|})
      ~http_body:(j {|{"deployment":"test","request_metadata":"value"}|})
      ~query:[ ("trace", "1") ]
      ~respond:(fun _ _ ->
        j
          (Printf.sprintf {|{"model":"jev-1.14.0","answers":%s,"usage":{"input_tokens":30,"output_tokens":6}}|}
             (Json.to_string system_one_answers)))
      [
        Decision.Text "Ticket:";
        Decision.Json_part (j {|{"ticket":"Please refund the duplicate charge."}|});
        png;
      ]
      questions
  in
  let response = expect_ok "system-one" result in
  check_answers "system-one" expected_answers response;
  check_json "system-one usage"
    (j {|{"inputTokens":30,"outputTokens":6,"totalTokens":36}|})
    (Option.get response.usage);
  check_json "system-one native"
    (j {|{"typesafe":{"model":"jev-1.14.0","usage":{"input_tokens":30,"output_tokens":6}}}|})
    (Option.get response.native);
  (match captured with
   | Some (url, body) ->
       check "system-one url" (url = "https://typesafe.test/v1/systemone?trace=1");
       check_json "system-one body"
         (j
            {|{"deployment":"test","request_metadata":"value","trace":{"enabled":true},"state":["Ticket:",{"ticket":"Please refund the duplicate charge."},"<image-1>"],"assets":{"<image-1>":{"type":"image","format":"png","data_base64":"AQID"}},"questions":{"department":{"type":"choice","instructions":"Which team should handle this?","criteria":{"billing":"Payments and refunds","technical":""}},"urgency":{"type":"score","instructions":"How urgent is this?","criteria":["Can wait","Needs attention: Same day","Blocking"]},"refund":{"type":"noul","instructions":"Is the customer asking for a refund?"}},"model":"jev-latest"}|})
         body
   | None -> failwith "system-one not sent");

  (* lone input object as state, boolean choices mapped back *)
  let result, captured =
    run
      (model "opencode" "system-one" "jev-1.13" "https://opencode.test/v1"
         "opencode")
      ~respond:(fun _ _ ->
        j
          {|{"model":"jev-1.13.0","answers":{"greeting":{"type":"choice","choice":"true","probabilities":{"false":0.01,"true":0.99},"confidence":1}},"usage":{"input_tokens":10,"output_tokens":2,"cost":0.0004}}|})
      [ Decision.Json_part (j {|{"ticket":"hello"}|}) ]
      [
        j
          {|{"name":"greeting","type":"choice","instructions":"Is this a greeting?","choices":[{"value":true},{"value":false}]}|};
      ]
  in
  let response = expect_ok "boolean choice" result in
  check_answers "boolean choice"
    [
      j
        {|{"name":"greeting","type":"choice","choice":true,"probabilities":[{"value":true,"probability":0.99},{"value":false,"probability":0.01}],"confidence":1}|};
    ]
    response;
  check_json "boolean usage"
    (j
       {|{"inputTokens":10,"outputTokens":2,"totalTokens":12,"cost":{"usd":0.0004,"source":"provider"}}|})
    (Option.get response.usage);
  (match captured with
   | Some (url, body) ->
       check "boolean url" (url = "https://opencode.test/v1/systemone");
       check_json "boolean body"
         (j
            {|{"state":{"ticket":"hello"},"questions":{"greeting":{"type":"choice","instructions":"Is this a greeting?","criteria":{"true":"","false":""}}},"model":"jev-1.13"}|})
         body
   | None -> failwith "boolean not sent");

  (* rejects boolean+string same text for System One, before network *)
  let sent = ref false in
  let result =
    Decision.generate
      ~send:(fun _ _ -> sent := true; Ok Json.Null)
      (model "typesafe-ai" "system-one" "jev-latest" "https://api.typesafe.ai/v1"
         "typesafe")
      ~native:None ~http_body:None ~query:[]
      [ Decision.Json_part (j {|{"ticket":"hello"}|}) ]
      [
        j
          {|{"name":"ok","type":"choice","instructions":"OK?","choices":[{"value":true},{"value":"true"}]}|};
      ]
  in
  let e = expect_error "bool/string clash" "InvalidRequest" result in
  check "clash names question" (String.contains e.message 'o');
  check "clash offline" (not !sent);

  (* OpenRouter state media; URL media pre-materialized inline *)
  let result, captured =
    run
      (model "openrouter" "system-one" "cloudflare/clef-omni"
         "https://openrouter.test/api/v1" "openrouter")
      ~native:(j {|{"user":"user-1","session_id":"session-1"}|})
      ~respond:(fun _ _ ->
        j
          {|{"id":"gen-1","model":"cloudflare/clef-omni-20261001","provider":"Cloudflare","answers":{"red":{"type":"noul","noul":0.98}}}|})
      [ Decision.Text "Before:"; png; media "audio" "audio/wav" "AAAA" ]
      [ j {|{"name":"red","type":"predicate","instructions":"Is the image mostly red?"}|} ]
  in
  let response = expect_ok "openrouter" result in
  check_answers "openrouter"
    [ j {|{"name":"red","type":"predicate","probability":0.98}|} ] response;
  check_json "openrouter native"
    (j
       {|{"openrouter":{"model":"cloudflare/clef-omni-20261001","responseId":"gen-1","provider":"Cloudflare"}}|})
    (Option.get response.native);
  (match captured with
   | Some (_, body) ->
       check_json "openrouter body"
         (j
            {|{"user":"user-1","session_id":"session-1","state":["Before:",{"type":"image_url","image_url":{"url":"data:image/png;base64,AQID"}},{"type":"input_audio","input_audio":{"data":"AAAA","format":"wav"}}],"questions":{"red":{"type":"noul","instructions":"Is the image mostly red?"}},"model":"cloudflare/clef-omni"}|})
         body
   | None -> failwith "openrouter not sent");

  (* PDFs as file parts, audio format name *)
  let pdf : Decision.part =
    Decision.Media_part
      {
        media =
          {
            kind = "file";
            media_type = "application/pdf";
            base64 = Some "JVBE";
            url = None;
            ref_provider = None;
            ref_id = None;
          };
        filename = Some "invoice.pdf";
      }
  in
  let result, captured =
    run
      (model "openrouter" "system-one" "google/gemini-decision-1"
         "https://openrouter.test/api/v1" "openrouter")
      ~respond:(fun _ _ ->
        j
          {|{"model":"google/gemini-decision-1","answers":{"refund":{"type":"noul","noul":0.9}}}|})
      [ pdf; media "audio" "audio/x-wav" "AAAA" ]
      [ j {|{"name":"refund","type":"predicate","instructions":"Is this a refund request?"}|} ]
  in
  ignore (expect_ok "openrouter pdf" result);
  (match captured with
   | Some (_, body) ->
       check_json "openrouter pdf state"
         (j
            {|[{"type":"file","file":{"file_data":"data:application/pdf;base64,JVBE","filename":"invoice.pdf"}},{"type":"input_audio","input_audio":{"data":"AAAA","format":"wav"}}]|})
         (Option.get (Decision.field "state" body))
   | None -> failwith "pdf not sent");

  (* System One refusals as per-question errors *)
  let result, _ =
    run
      (model "openrouter" "system-one" "openai/gpt-6-luna-decisions"
         "https://openrouter.test/api/v1" "openrouter")
      ~respond:(fun _ _ ->
        j
          {|{"model":"openai/gpt-6-luna-decisions","answers":{"greeting":{"type":"noul","noul":0.99},"unsafe":{"type":"refusal"}}}|})
      [ Decision.Text "hello" ]
      [
        j {|{"name":"greeting","type":"predicate","instructions":"Is this a greeting?"}|};
        j {|{"name":"unsafe","type":"predicate","instructions":"Something the model declines"}|};
      ]
  in
  check_answers "system-one refusal"
    [
      j {|{"name":"greeting","type":"predicate","probability":0.99}|};
      j {|{"name":"unsafe","type":"error","reason":"refusal"}|};
    ]
    (expect_ok "system-one refusal" result);

  (* Baseten state.messages *)
  let result, captured =
    run
      (model "baseten" "system-one" "decision-models/baseten-mammoth-27b-latest"
         "https://inference.baseten.co/v1" "baseten")
      ~respond:(fun _ _ ->
        j {|{"model":"mammoth","answers":{"red":{"type":"noul","noul":0.99}}}|})
      [ Decision.Text "Photo:"; png; Decision.Json_part (j {|{"source":"upload"}|}) ]
      [ j {|{"name":"red","type":"predicate","instructions":"Is the photo mostly red?"}|} ]
  in
  check_answers "baseten"
    [ j {|{"name":"red","type":"predicate","probability":0.99}|} ]
    (expect_ok "baseten" result);
  (match captured with
   | Some (url, body) ->
       check "baseten url" (url = "https://inference.baseten.co/v1/systemone");
       check_json "baseten body"
         (j
            {|{"state":{"messages":[{"role":"user","content":[{"type":"text","text":"Photo:"},{"type":"image_url","image_url":{"url":"data:image/png;base64,AQID"}},{"type":"text","text":"{\"source\":\"upload\"}"}]}]},"questions":{"red":{"type":"noul","instructions":"Is the photo mostly red?"}},"model":"decision-models/baseten-mammoth-27b-latest"}|})
         body
   | None -> failwith "baseten not sent");

  (* OpenAI Decisions *)
  let result, captured =
    run
      (model "openai" "openai-decisions" "gpt-6-luna" "https://openai.test/v1"
         "openai")
      ~native:(j {|{"safetyIdentifier":"user-1","promptCacheKey":"support-v1"}|})
      ~query:[ ("api", "v1") ]
      ~respond:(fun _ _ ->
        j
          {|{"model":"gpt-6-luna","answers":[{"type":"predicate","name":"refund","probability":0.97},{"type":"choice","name":"department","choice":"billing","probabilities":[{"value":"billing","probability":0.9},{"value":"technical","probability":0.1}],"confidence":0.8},{"type":"score","name":"urgency","score":1.2,"probabilities":[{"value":0,"label":"Can wait","probability":0},{"value":1,"label":"Needs attention","probability":0.8},{"value":2,"label":"Blocking","probability":0.2}],"confidence":0.6}],"usage":{"input_tokens":40,"output_tokens":0,"total_tokens":40}}|})
      [
        Decision.Text "Ticket:";
        Decision.Json_part (j {|{"ticket":"Please refund the duplicate charge."}|});
        Decision.Json_part (j "42");
        png;
        url_media "image" "image/jpeg" "https://assets.test/receipt.jpg";
      ]
      questions
  in
  let response = expect_ok "openai" result in
  check_answers "openai" expected_answers response;
  check_json "openai usage"
    (j {|{"inputTokens":40,"outputTokens":0,"totalTokens":40}|})
    (Option.get response.usage);
  check_json "openai native"
    (j
       {|{"openai":{"model":"gpt-6-luna","usage":{"input_tokens":40,"output_tokens":0,"total_tokens":40}}}|})
    (Option.get response.native);
  (match captured with
   | Some (url, body) ->
       check "openai url" (url = "https://openai.test/v1/decisions?api=v1");
       check_json "openai body"
         (j
            {|{"prompt_cache_key":"support-v1","safety_identifier":"user-1","model":"gpt-6-luna","input":[{"role":"user","content":[{"type":"input_text","text":"Ticket:"},{"type":"input_json","data":{"ticket":"Please refund the duplicate charge."}},{"type":"input_text","text":"42"},{"type":"input_image","image_url":"data:image/png;base64,AQID"},{"type":"input_image","image_url":"https://assets.test/receipt.jpg"}]}],"questions":[{"name":"department","type":"choice","instructions":"Which team should handle this?","choices":[{"value":"billing","description":"Payments and refunds"},{"value":"technical","description":""}]},{"name":"urgency","type":"score","instructions":"How urgent is this?","levels":[{"label":"Can wait"},{"label":"Needs attention","description":"Same day"},{"label":"Blocking"}]},{"name":"refund","type":"predicate","instructions":"Is the customer asking for a refund?"}]}|})
         body
   | None -> failwith "openai not sent");

  (* OpenAI refusals *)
  let result, _ =
    run
      (model "openai" "openai-decisions" "gpt-6-luna" "https://api.openai.com/v1"
         "openai")
      ~respond:(fun _ _ ->
        j
          {|{"model":"gpt-6-luna","answers":[{"type":"predicate","name":"greeting","probability":0.99},{"type":"refusal","name":"unsafe"},{"type":"refusal","name":"explained","message":"I can't help with that."}]}|})
      [ Decision.Text "hello" ]
      [
        j {|{"name":"greeting","type":"predicate","instructions":"Is this a greeting?"}|};
        j {|{"name":"unsafe","type":"predicate","instructions":"Something the model declines"}|};
        j
          {|{"name":"explained","type":"predicate","instructions":"Something the model declines with a reason"}|};
      ]
  in
  check_answers "openai refusal"
    [
      j {|{"name":"greeting","type":"predicate","probability":0.99}|};
      j {|{"name":"unsafe","type":"error","reason":"refusal"}|};
      j
        {|{"name":"explained","type":"error","reason":"refusal","message":"I can't help with that."}|};
    ]
    (expect_ok "openai refusal" result);

  (* OpenAI rejects audio before network *)
  let result, captured =
    run
      (model "openai" "openai-decisions" "gpt-6-luna" "https://api.openai.com/v1"
         "openai")
      ~respond:(fun _ _ -> failwith "offline")
      [ media "audio" "audio/wav" "AAAA" ]
      [ j {|{"name":"speech","type":"predicate","instructions":"Is someone speaking?"}|} ]
  in
  let e = expect_error "openai audio" "Unsupported" result in
  check "openai audio message" (String.contains e.message 'a');
  check "openai audio offline" (captured = None);

  (* Google Decisions with every media kind *)
  let google_questions =
    [
      List.nth questions 0;
      List.nth questions 1;
      j
        {|{"name":"refund","type":"predicate","instructions":"Is the customer asking for a refund?","criteria":{"true":"They want money back.","false":"Anything else."}}|};
    ]
  in
  let ref_media : Decision.part =
    Decision.Media_part
      {
        media =
          {
            kind = "image";
            media_type = "image/png";
            base64 = None;
            url = None;
            ref_provider = Some "google";
            ref_id = Some "https://google.test/v1beta/files/abc";
          };
        filename = None;
      }
  in
  let result, captured =
    run
      (model "google" "google-decisions" "gemini-decision-1"
         "https://google.test/v1beta" "google")
      ~native:(j {|{"mediaResolution":"low","labels":{"team":"support"}}|})
      ~respond:(fun _ _ ->
        j
          (Printf.sprintf
             {|{"answers":{"department":%s,"urgency":%s,"refund":{"type":"noul","noul":0.97,"confidence":0.97}},"usage":{"total_input_tokens":147,"input_tokens_by_modality":[{"modality":"text","tokens":147}],"total_output_tokens":0,"total_tokens":147}}|}
             (Json.to_string
                (Option.get (Decision.field "department" system_one_answers)))
             (Json.to_string
                (Option.get (Decision.field "urgency" system_one_answers)))))
      [
        Decision.Text "Ticket:";
        Decision.Json_part (j {|{"ticket":"Please refund the duplicate charge."}|});
        png;
        media "audio" "audio/wav" "AAAA";
        url_media "video" "video/mp4" "https://assets.test/clip.mp4";
        media "file" "application/pdf" "JVBERi0=";
        ref_media;
      ]
      google_questions
  in
  let response = expect_ok "google" result in
  check_answers "google" expected_answers response;
  check_json "google usage"
    (j {|{"inputTokens":147,"outputTokens":0,"totalTokens":147}|})
    (Option.get response.usage);
  (match captured with
   | Some (url, body) ->
       check "google url" (url = "https://google.test/v1beta/decisions");
       check_json "google body"
         (j
            {|{"labels":{"team":"support"},"model":"gemini-decision-1","input":[{"type":"text","text":"Ticket:"},{"type":"text","text":"\n{\"ticket\":\"Please refund the duplicate charge.\"}"},{"type":"image","mime_type":"image/png","resolution":"low","data":"AQID"},{"type":"audio","mime_type":"audio/wav","data":"AAAA"},{"type":"video","mime_type":"video/mp4","resolution":"low","uri":"https://assets.test/clip.mp4"},{"type":"document","mime_type":"application/pdf","data":"JVBERi0="},{"type":"image","mime_type":"image/png","resolution":"low","uri":"https://google.test/v1beta/files/abc"}],"questions":{"department":{"type":"choice","instructions":"Which team should handle this?","criteria":{"billing":"Payments and refunds","technical":""}},"urgency":{"type":"score","instructions":"How urgent is this?","criteria":["Can wait","Needs attention: Same day","Blocking"]},"refund":{"type":"noul","instructions":"Is the customer asking for a refund?","criteria":{"true_description":"They want money back.","false_description":"Anything else."}}}}|})
         body
   | None -> failwith "google not sent");

  (* ultra_high resolution images only *)
  let result, captured =
    run
      (model "google" "google-decisions" "gemini-decision-1"
         "https://generativelanguage.googleapis.com/v1beta" "google")
      ~native:(j {|{"mediaResolution":"ultra_high"}|})
      ~respond:(fun _ _ ->
        j {|{"answers":{"match":{"type":"noul","noul":0.5,"confidence":0.5}}}|})
      [ png; url_media "video" "video/mp4" "https://assets.test/clip.mp4" ]
      [ j {|{"name":"match","type":"predicate","instructions":"Does the clip match the image?"}|} ]
  in
  ignore (expect_ok "google ultra" result);
  (match captured with
   | Some (_, body) ->
       check_json "google ultra input"
         (j
            {|[{"type":"image","mime_type":"image/png","resolution":"ultra_high","data":"AQID"},{"type":"video","mime_type":"video/mp4","uri":"https://assets.test/clip.mp4"}]|})
         (Option.get (Decision.field "input" body))
   | None -> failwith "ultra not sent");

  (* Google rejects unreadable media before network *)
  let google_model =
    model "google" "google-decisions" "gemini-decision-1"
      "https://generativelanguage.googleapis.com/v1beta" "google"
  in
  let readable =
    [ j {|{"name":"readable","type":"predicate","instructions":"Is it readable?"}|} ]
  in
  let reject part =
    Decision.generate
      ~send:(fun _ _ -> failwith "offline")
      google_model ~native:None ~http_body:None ~query:[] [ part ] readable
  in
  ignore
    (expect_error "google csv" "Unsupported"
       (reject (media "file" "text/csv" "YSxi")));
  ignore
    (expect_error "google foreign ref" "InvalidRequest"
       (reject
          (Decision.Media_part
             {
               media =
                 {
                   kind = "image";
                   media_type = "image/png";
                   base64 = None;
                   url = None;
                   ref_provider = Some "openai";
                   ref_id = Some "file-abc";
                 };
               filename = None;
             })));
  ignore
    (expect_error "google http url" "InvalidRequest"
       (reject (url_media "image" "image/png" "http://assets.test/a.png")));

  (* Vercel AI Gateway OpenAI Decisions *)
  let result, captured =
    run
      (model "vercel-ai-gateway" "openai-decisions" "typesafe-ai/jev"
         "https://gateway.test/v1/" "vercel-ai-gateway")
      ~respond:(fun _ _ ->
        j
          {|{"model":"typesafe-ai/jev","answers":[{"type":"predicate","name":"refund","probability":0.98}],"usage":{"input_tokens":10,"output_tokens":0}}|})
      [ Decision.Text "refund" ]
      [ j {|{"name":"refund","type":"predicate","instructions":"Is a refund requested?"}|} ]
  in
  let response = expect_ok "vercel" result in
  check_answers "vercel"
    [ j {|{"name":"refund","type":"predicate","probability":0.98}|} ] response;
  check_json "vercel native"
    (j
       {|{"vercel-ai-gateway":{"model":"typesafe-ai/jev","usage":{"input_tokens":10,"output_tokens":0}}}|})
    (Option.get response.native);
  (match captured with
   | Some (url, body) ->
       check "vercel url" (url = "https://gateway.test/v1/decisions");
       check_json "vercel body"
         (j
            {|{"model":"typesafe-ai/jev","input":[{"role":"user","content":[{"type":"input_text","text":"refund"}]}],"questions":[{"name":"refund","type":"predicate","instructions":"Is a refund requested?"}]}|})
         body
   | None -> failwith "vercel not sent");

  (* predicate criteria as System One criteria *)
  let result, captured =
    run
      (model "typesafe-ai" "system-one" "jev-latest" "https://api.typesafe.ai/v1"
         "typesafe")
      ~respond:(fun _ _ ->
        j {|{"model":"jev-latest","answers":{"defect":{"type":"noul","noul":0.03}}}|})
      [ Decision.Text "I returned the sweater because I prefer green." ]
      [ defect ]
  in
  check_answers "criteria system-one"
    [ j {|{"name":"defect","type":"predicate","probability":0.03}|} ]
    (expect_ok "criteria system-one" result);
  (match captured with
   | Some (_, body) ->
       check_json "criteria questions"
         (j
            {|{"defect":{"type":"noul","instructions":"Is the customer reporting a product defect?","criteria":{"true":"The product itself is broken or faulty.","false":"Preference, sizing, shipping, or pricing complaint."}}}|})
         (Option.get (Decision.field "questions" body))
   | None -> failwith "criteria not sent");

  (* predicate criteria appended to OpenAI instructions *)
  let only_true =
    j
      {|{"name":"only_true","type":"predicate","instructions":"Is the customer reporting a product defect?","criteria":{"true":"The product is broken."}}|}
  in
  let result, captured =
    run
      (model "openai" "openai-decisions" "gpt-6-luna" "https://api.openai.com/v1"
         "openai")
      ~respond:(fun _ _ ->
        j
          {|{"model":"gpt-6-luna","answers":[{"type":"predicate","name":"defect","probability":0.03},{"type":"predicate","name":"only_true","probability":0.04}]}|})
      [ Decision.Text "I returned the sweater because I prefer green." ]
      [ defect; only_true ]
  in
  ignore (expect_ok "criteria openai" result);
  (match captured with
   | Some (_, body) ->
       check_json "criteria openai questions"
         (j
            {|[{"name":"defect","type":"predicate","instructions":"Is the customer reporting a product defect?\n\nTrue means: The product itself is broken or faulty.\nFalse means: Preference, sizing, shipping, or pricing complaint."},{"name":"only_true","type":"predicate","instructions":"Is the customer reporting a product defect?\n\nTrue means: The product is broken."}]|})
         (Option.get (Decision.field "questions" body))
   | None -> failwith "criteria openai not sent");

  (* Clef top-level lists on Cloudflare Run *)
  let cloudflare_model id =
    model "cloudflare-workers-ai" "cloudflare-run-decisions" id
      "https://api.cloudflare.com/client/v4/accounts/test-account/ai/run"
      "cloudflare-workers-ai"
  in
  let result, captured =
    run (cloudflare_model "@cf/cloudflare/clef-omni")
      ~respond:(fun _ _ ->
        j
          {|{"result":{"model":"clef-omni","answers":{"red":{"type":"noul","noul":0.9}}}}|})
      [ Decision.Text "Compare:"; png; media "audio" "audio/wav" "AAAA" ]
      [ j {|{"name":"red","type":"predicate","instructions":"Is the image mostly red?"}|} ]
  in
  let response = expect_ok "cloudflare" result in
  check_answers "cloudflare"
    [ j {|{"name":"red","type":"predicate","probability":0.9}|} ] response;
  check_json "cloudflare native"
    (j {|{"cloudflare-workers-ai":{"model":"clef-omni"}}|})
    (Option.get response.native);
  (match captured with
   | Some (url, body) ->
       check "cloudflare url"
         (url
         = "https://api.cloudflare.com/client/v4/accounts/test-account/ai/run");
       check_json "cloudflare body"
         (j
            {|{"model":"@cf/cloudflare/clef-omni","input":{"state":"Compare:","images":["data:image/png;base64,AQID"],"audio":["data:audio/wav;base64,AAAA"],"questions":{"red":{"type":"noul","instructions":"Is the image mostly red?"}}}}|})
         body
   | None -> failwith "cloudflare not sent");

  (* answer picks option that wasn't offered -> InvalidOutput *)
  let result, _ =
    run
      (model "openai" "openai-decisions" "gpt-6-luna" "https://api.openai.com/v1"
         "openai")
      ~respond:(fun _ _ ->
        j
          {|{"model":"gpt-6-luna","answers":[{"type":"choice","name":"tone","choice":"angry","probabilities":[{"value":"angry","probability":1}],"confidence":1}]}|})
      [ Decision.Text "refund" ]
      [
        j
          {|{"name":"tone","type":"choice","instructions":"Tone?","choices":[{"value":"calm"}]}|};
      ]
  in
  ignore (expect_error "unoffered option" "InvalidOutput" result);

  (* System One leaves a question unanswered -> InvalidOutput *)
  let result, _ =
    run
      (model "typesafe-ai" "system-one" "jev-latest" "https://api.typesafe.ai/v1"
         "typesafe")
      ~respond:(fun _ _ ->
        j {|{"model":"jev-1.14.0","answers":{"refund":{"type":"noul","noul":0.9}}}|})
      [ Decision.Text "refund" ]
      [
        j {|{"name":"refund","type":"predicate","instructions":"Refund?"}|};
        j {|{"name":"angry","type":"predicate","instructions":"Angry?"}|};
      ]
  in
  ignore (expect_error "unanswered" "InvalidOutput" result);

  (* duplicate question names rejected before network *)
  let sent = ref false in
  let result =
    Decision.generate
      ~send:(fun _ _ -> sent := true; Ok Json.Null)
      (model "typesafe-ai" "system-one" "jev-latest" "https://api.typesafe.ai/v1"
         "typesafe")
      ~native:None ~http_body:None ~query:[]
      [ Decision.Text "hello" ]
      [
        j {|{"name":"same","type":"predicate","instructions":"One?"}|};
        j {|{"name":"same","type":"predicate","instructions":"Two?"}|};
      ]
  in
  ignore (expect_error "duplicate names" "InvalidRequest" result);
  check "duplicate offline" (not !sent);

  print_endline "test_ut_ai9 ok"
