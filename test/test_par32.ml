open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("par32: " ^ name)

let () =
  (* errors.ts retryHint: only a failed (>=400) response's
     x-should-retry counts; a 2xx stream header says nothing. *)
  check "hint ignored on 200 rate-limit"
    (Provider_transport.retryable_of ~problem:"rate-limit"
       ~status:(Some 200)
       ~headers:[ ("x-should-retry", "false") ]
       ~message:"slow down" ~code:None);
  check "hint ignored on 200 auth"
    (not
       (Provider_transport.retryable_of ~problem:"auth" ~status:(Some 200)
          ~headers:[ ("x-should-retry", "true") ]
          ~message:"bad key" ~code:None));
  check "hint honored on 429"
    (not
       (Provider_transport.retryable_of ~problem:"rate-limit"
          ~status:(Some 429)
          ~headers:[ ("x-should-retry", "false") ]
          ~message:"slow down" ~code:None));
  check "hint honored on 400 auth"
    (Provider_transport.retryable_of ~problem:"auth" ~status:(Some 400)
       ~headers:[ ("x-should-retry", "true") ]
       ~message:"bad key" ~code:None);
  check "hint ignored without status"
    (not
       (Provider_transport.retryable_of ~problem:"auth" ~status:None
          ~headers:[ ("x-should-retry", "true") ]
          ~message:"bad key" ~code:None));
  (* FreeLimitGoActiveError refusal is quota-only (errors.ts). *)
  check "go-active quota never retries"
    (not
       (Provider_transport.retryable_of ~problem:"quota"
          ~status:(Some 429)
          ~headers:[ ("x-should-retry", "true") ]
          ~message:"FreeLimitGoActiveError" ~code:None));
  check "go-active text in rate-limit still retries"
    (Provider_transport.retryable_of ~problem:"rate-limit"
       ~status:(Some 429) ~headers:[] ~message:"FreeLimitGoActiveError"
       ~code:None);
  (* error_of_response: reportedCode from any layout, incl. root
     code and Google details reason. *)
  let e =
    Provider_transport.error_of_response ~url:"https://api.example/v1"
      ~status:400 ~headers:[]
      {|{"code":"model_not_found","message":"no such model"}|}
  in
  check "root code reported" (e.code = Some "model_not_found");
  check "root code problem" (e.problem = "invalid-request");
  let e =
    Provider_transport.error_of_response ~url:"https://api.example/v1"
      ~status:400 ~headers:[]
      {|{"error":{"code":400,"message":"API key not valid","status":"INVALID_ARGUMENT","details":[{"reason":"API_KEY_INVALID"}]}}|}
  in
  check "details reason reported" (e.code = Some "INVALID_ARGUMENT");
  check "google auth" (e.problem = "auth");
  let e =
    Provider_transport.error_of_response ~url:"https://api.example/v1"
      ~status:503
      ~headers:[ ("x-amzn-errortype", "ns#ServiceUnavailableException:uri") ]
      {|{"message":"down"}|}
  in
  check "aws header code" (e.code = Some "ServiceUnavailableException");
  (* open-responses.ts: bare error frame is Provider/internal. *)
  (match
     Provider_responses.parse_sse "data: {\"type\":\"error\"}\n\n"
   with
   | Error e ->
       check "bare error internal" (e.Provider_openai.problem = "internal");
       check "bare error body" (e.Provider_openai.body <> None)
   | Ok _ -> check "bare error internal" false);
  (* venice-chat.ts: rawBody retained on string error. *)
  let parser = Provider_zai_venice.create_venice_parser () in
  (match
     Provider_zai_venice.venice_step parser
       {|{"error":"bad request","issues":[{"path":["model"],"message":"required"}]}|}
   with
   | Error e ->
       check "venice message"
         (e.Provider_openai.message = "bad request; model: required");
       check "venice body retained" (e.Provider_openai.body <> None)
   | Ok _ -> check "venice error" false);
  (* openai-chat.ts: numeric (float) error.code is the status. *)
  let parser = Provider_openai.create_parser () in
  (match
     Provider_openai.step parser
       {|{"error":{"message":"slow down","code":429.0}}|}
   with
   | Error e ->
       check "float code status" (e.Provider_openai.status = Some 429);
       check "float code problem" (e.Provider_openai.problem = "rate-limit")
   | Ok _ -> check "float code error" false);
  (* anthropic-messages.ts: empty type/message count as absent. *)
  let parser = Provider_anthropic.create_parser () in
  (match
     Provider_anthropic.step parser
       {|{"type":"error","error":{"type":"","message":"overloaded"}}|}
   with
   | Error e -> check "anthropic empty type" (e.Provider_openai.message = "overloaded")
   | Ok _ -> check "anthropic error" false);
  (* bedrock-converse.ts: exception rawBody retained. *)
  let parser = Provider_bedrock.create_parser () in
  let json =
    match
      Stream.Json.parse_opt
        {|{"exception":{"type":"throttlingException","details":{"message":"slow down","originalStatusCode":429}}}|}
    with
    | Some json -> json
    | None -> failwith "par32: bedrock json"
  in
  (match Provider_bedrock.step parser json with
   | Error e ->
       check "bedrock throttling" (e.Provider_openai.problem = "rate-limit");
       check "bedrock body retained" (e.Provider_openai.body <> None)
   | Ok _ -> check "bedrock error" false);
  (* executor.ts providerMessage via ai_executor: HTML fallback
     carries origin+pathname only, never credentials/query. *)
  check "html fallback target"
    (Ai_executor.status_error_message ~method_:"POST"
       ~url:"https://user:pass@api.example/v1/chat?key=secret#frag"
       ~status:502 ~body:"  <html>bad gateway</html>"
     = "Provider request failed with HTTP 502 (POST https://api.example/v1/chat)");
  check "trimmed envelope message"
    (Ai_executor.status_error_message ~method_:"POST"
       ~url:"https://api.example/v1" ~status:400
       ~body:"  {\"error\":{\"message\":\"nope\"}}  "
     = "nope");
  print_endline "test_par32 ok"
