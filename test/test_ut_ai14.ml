(* Ported from opencode packages/ai/test/async-tools.test.ts (all 8
   cases), job-outcomes.test.ts (all 8 rows) and
   request-transport.test.ts (both cases), read as text only. The
   compileRequest/HTTP harness is expressed over the pure layers in
   Ai_async_tools, Ai_job_outcomes and Ai_request_transport:
   async enablement, history folding, Responses/Anthropic lowering,
   job status/result classification and per-request fetch/header/
   query selection. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s
let eq name a b = check name (Json.equal a b)
module A = Ai_async_tools
module J = Ai_job_outcomes
module T = Ai_request_transport

let get_weather =
  A.Tool
    {
      name = "get_weather";
      description = "Read a demo weather snapshot for a city.";
      input_schema =
        j {|{"type":"object","properties":{"city":{"type":"string"}}}|};
      async_ = Some true;
    }

let weather_call =
  A.Tool_call
    {
      id = "call_ed2f";
      name = "get_weather";
      input = j {|{"city":"Paris"}|};
      native_item_id = Some "fc_1";
      native_async = true;
    }

let weather_messages =
  [
    {
      A.role = "user";
      content =
        [
          A.Text
            "Check the weather for Paris. Meanwhile, list three essentials \
             for any city trip.";
        ];
    };
    { A.role = "assistant"; content = [ weather_call ] };
    {
      A.role = "tool";
      content =
        [
          A.Tool_result
            {
              id = "call_ed2f";
              name = "get_weather";
              result = Json.String "Started.";
              result_type = "text";
              running = true;
            };
        ];
    };
    { A.role = "user"; content = [ A.Text "Also, what should I wear?" ] };
    {
      A.role = "assistant";
      content = [ A.Text "Layers. The weather lookup is still running." ];
    };
    {
      A.role = "tool";
      content =
        [
          A.Tool_result
            {
              id = "call_ed2f";
              name = "get_weather";
              result = j {|{"city":"Paris","temperature_c":22}|};
              result_type = "json";
              running = false;
            };
        ];
    };
  ]

let has_async_field = function
  | Json.Object fields -> List.mem_assoc "async" fields
  | _ -> false

(* ---- async-tools ---- *)

let () =
  (* OpenAI Responses sends async tools, keeps async on replayed
     calls and leaves running calls unanswered *)
  let enabled =
    A.async_tools_enabled ~protocol_async_tools:true ~model_async:true
  in
  check "async enabled" enabled;
  let tools, messages =
    A.apply_async_tools ~enabled ~tools:[ get_weather ]
      ~declared:[ get_weather ] ~messages:weather_messages
  in
  (match A.responses_tools ~enabled tools with
   | [ Json.Object fields ] ->
       check "tool async true"
         (List.assoc_opt "async" fields = Some (Json.Bool true));
       check "tool name"
         (List.assoc_opt "name" fields = Some (Json.String "get_weather"))
   | _ -> failwith "FAIL: responses tools shape");
  let input = A.responses_input ~enabled messages in
  check "input length" (List.length input = 5);
  eq "replayed call" (List.nth input 1)
    (j
       {|{"type":"function_call","id":"fc_1","call_id":"call_ed2f","name":"get_weather","arguments":"{\"city\":\"Paris\"}","status":"completed","async":true}|});
  eq "final output" (List.nth input 4)
    (j
       {|{"type":"function_call_output","call_id":"call_ed2f","output":"{\"city\":\"Paris\",\"temperature_c\":22}"}|});
  (* folds async calls into ordinary ones on models without async *)
  let enabled =
    A.async_tools_enabled ~protocol_async_tools:true ~model_async:false
  in
  check "async disabled without capability" (not enabled);
  let tools, messages =
    A.apply_async_tools ~enabled ~tools:[ get_weather ]
      ~declared:[ get_weather ] ~messages:weather_messages
  in
  check "folded tool ordinary"
    (match A.responses_tools ~enabled tools with
     | [ tool ] -> not (has_async_field tool)
     | _ -> false);
  let input = A.responses_input ~enabled messages in
  check "folded input length" (List.length input = 5);
  check "folded call ordinary" (not (has_async_field (List.nth input 1)));
  eq "folded output second" (List.nth input 2)
    (j
       {|{"type":"function_call_output","call_id":"call_ed2f","output":"{\"city\":\"Paris\",\"temperature_c\":22}"}|});
  (* folds async tools on Anthropic Messages, even for a model that
     claims them *)
  let run_tests =
    A.Tool
      {
        name = "run_tests";
        description = "Run the test suite.";
        input_schema = j {|{"type":"object","properties":{}}|};
        async_ = Some true;
      }
  in
  let messages =
    [
      {
        A.role = "user";
        content = [ A.Text "Run the tests and tell me what failed." ];
      };
      {
        A.role = "assistant";
        content =
          [
            A.Tool_call
              {
                id = "toolu_01";
                name = "run_tests";
                input = j {|{}|};
                native_item_id = None;
                native_async = false;
              };
          ];
      };
      {
        A.role = "tool";
        content =
          [
            A.Tool_result
              {
                id = "toolu_01";
                name = "run_tests";
                result =
                  Json.String "Started job 12. The tests are still running.";
                result_type = "text";
                running = true;
              };
          ];
      };
      {
        A.role = "assistant";
        content =
          [
            A.Text
              "The test run has started as job 12 and is still going. I'll \
               wait for it to finish.";
            A.Tool_call
              {
                id = "toolu_02";
                name = "wait";
                input = j {|{}|};
                native_item_id = None;
                native_async = false;
              };
          ];
      };
      {
        A.role = "tool";
        content =
          [
            A.Tool_result
              {
                id = "toolu_02";
                name = "wait";
                result = Json.String "A result arrived.";
                result_type = "text";
                running = false;
              };
          ];
      };
      {
        A.role = "tool";
        content =
          [
            A.Tool_result
              {
                id = "toolu_01";
                name = "run_tests";
                result =
                  Json.String "Job 12: 227 passed, 1 failed: test_login";
                result_type = "text";
                running = false;
              };
          ];
      };
    ]
  in
  let enabled =
    A.async_tools_enabled ~protocol_async_tools:false ~model_async:true
  in
  check "anthropic protocol folds" (not enabled);
  let tools, folded =
    A.apply_async_tools ~enabled ~tools:[ run_tests ] ~declared:[ run_tests ]
      ~messages
  in
  check "anthropic tool ordinary"
    (match tools with
     | [ A.Tool t ] -> t.name = "run_tests" && t.async_ = None
     | _ -> false);
  let lowered = A.anthropic_messages folded in
  let content_at index =
    match List.nth lowered index with
    | Json.Object fields -> List.assoc_opt "content" fields
    | _ -> None
  in
  eq "anthropic final takes running place"
    (Option.get (content_at 2))
    (j
       {|[{"type":"tool_result","tool_use_id":"toolu_01","content":"Job 12: 227 passed, 1 failed: test_login"}]|});
  eq "anthropic last cache control"
    (Option.get (content_at 4))
    (j
       {|[{"type":"tool_result","tool_use_id":"toolu_02","content":"A result arrived.","cache_control":{"type":"ephemeral"}}]|});
  (* marks a running call from another provider async on Responses *)
  let messages =
    [
      List.hd weather_messages;
      {
        A.role = "assistant";
        content =
          [
            A.Tool_call
              {
                id = "toolu_01";
                name = "get_weather";
                input = j {|{"city":"Paris"}|};
                native_item_id = None;
                native_async = false;
              };
          ];
      };
      {
        A.role = "tool";
        content =
          [
            A.Tool_result
              {
                id = "toolu_01";
                name = "get_weather";
                result = Json.String "Started.";
                result_type = "text";
                running = true;
              };
          ];
      };
    ]
  in
  let input = A.responses_input ~enabled:true messages in
  check "cross-provider running async"
    (match List.nth input 1 with
     | Json.Object fields ->
         List.assoc_opt "call_id" fields = Some (Json.String "toolu_01")
         && List.assoc_opt "async" fields = Some (Json.Bool true)
     | _ -> false);
  check "running unanswered" (List.length input = 2);
  (* joins the assistant messages a folded late result separated *)
  let messages =
    [
      List.hd weather_messages;
      {
        A.role = "assistant";
        content =
          [
            A.Tool_call
              {
                id = "toolu_01";
                name = "get_weather";
                input = j {|{"city":"Paris"}|};
                native_item_id = None;
                native_async = false;
              };
          ];
      };
      {
        A.role = "tool";
        content =
          [
            A.Tool_result
              {
                id = "toolu_01";
                name = "get_weather";
                result = Json.String "Started.";
                result_type = "text";
                running = true;
              };
          ];
      };
      {
        A.role = "assistant";
        content = [ A.Text "Passport, charger, comfortable shoes." ];
      };
      {
        A.role = "tool";
        content =
          [
            A.Tool_result
              {
                id = "toolu_01";
                name = "get_weather";
                result = Json.String "22°C and clear";
                result_type = "text";
                running = false;
              };
          ];
      };
      {
        A.role = "assistant";
        content = [ A.Text "Paris is 22°C and clear." ];
      };
    ]
  in
  let _, folded =
    A.apply_async_tools ~enabled:false ~tools:[ get_weather ]
      ~declared:[ get_weather ] ~messages
  in
  let lowered = A.anthropic_messages folded in
  check "joined roles"
    (List.map
       (function
         | Json.Object fields -> (
             match List.assoc_opt "role" fields with
             | Some (Json.String role) -> role
             | _ -> "?")
         | _ -> "?")
       lowered
     = [ "user"; "assistant"; "user"; "assistant" ]);
  (match List.nth lowered 3 with
   | Json.Object fields -> (
       match List.assoc_opt "content" fields with
       | Some (Json.Array [ first; second ]) ->
           eq "joined first" first
             (j
                {|{"type":"text","text":"Passport, charger, comfortable shoes."}|});
           check "joined second"
             (match second with
              | Json.Object f ->
                  List.assoc_opt "text" f
                  = Some (Json.String "Paris is 22°C and clear.")
              | _ -> false)
       | _ -> failwith "FAIL: joined content shape")
   | _ -> failwith "FAIL: joined message shape");
  (* keeps the async flag of a streamed OpenAI call for replay *)
  let item_id, async_ =
    A.native_of_responses_item
      (j
         {|{"type":"function_call","id":"fc_1","call_id":"call_ed2f","name":"get_weather","arguments":"{\"city\":\"Paris\"}","status":"completed","async":true}|})
  in
  check "streamed native" (item_id = Some "fc_1" && async_);
  (* accepts running + final without adding a missing one *)
  check "normalize identity"
    (A.normalize_tool_history weather_messages == weather_messages);
  (* bundled catalog marks GPT-6 async *)
  check "gpt-6 async"
    (A.catalog_model_async ~provider:"openai" ~model_id:"gpt-6-luna"
     = Some true);
  check "gpt-5.6 undefined"
    (A.catalog_model_async ~provider:"openai" ~model_id:"gpt-5.6" = None)

(* ---- job-outcomes ---- *)

let outcome_label = function
  | J.Running -> "running"
  | J.Completed -> "completed"
  | J.Cancelled -> "cancelled"
  | J.Expired -> "expired"
  | J.Failed tag -> "failed " ^ tag
  | J.Invalid_output _ -> "InvalidOutput"

let () =
  let rows =
    [
      (J.xai_video_status, {|{"status":"pending"}|}, "running", "JobIncomplete");
      ( J.xai_video_status,
        {|{"status":"failed","error":{"code":"invalid_argument"}}|},
        "failed InvalidRequest",
        "InvalidRequest" );
      (J.xai_video_status, {|{"status":"expired"}|}, "expired", "JobIncomplete");
      ( J.xai_video_status,
        {|{"status":"warming_up"}|},
        "InvalidOutput",
        "InvalidOutput" );
      ( J.minimax_video_status,
        {|{"task":{"id":"job_1"}}|},
        "InvalidOutput",
        "InvalidOutput" );
      ( J.queued_image_status,
        {|{"status":"failed"}|},
        "failed Provider",
        "Provider" );
      ( J.assemblyai_status,
        {|{"id":"job_1","status":"processing"}|},
        "running",
        "JobIncomplete" );
      ( J.assemblyai_status,
        {|{"id":"job_1","status":"error"}|},
        "failed Provider",
        "Provider" );
    ]
  in
  List.iteri
    (fun index (read, body, status, result) ->
      let outcome = read (j body) in
      check
        (Printf.sprintf "job row %d status" index)
        (outcome_label outcome = status);
      check
        (Printf.sprintf "job row %d result" index)
        (J.result_failure outcome = result))
    rows;
  check "unknown status message"
    (match J.xai_video_status (j {|{"status":"warming_up"}|}) with
     | J.Invalid_output message ->
         message = "xAI Video reported an unknown job status: \"warming_up\""
     | _ -> false);
  check "unfinished message"
    (J.unfinished_message ~name:"xAI Video" ~id:"job_1" J.Running
     = "xAI Video generation job_1 has not finished; await it before \
        reading the result")

(* ---- request-transport ---- *)

let () =
  (* text call through its own fetch, call headers winning *)
  check "call fetch chosen"
    (T.choose_fetch ~call_fetch:true = T.Call_fetch);
  check "client fetch otherwise"
    (T.choose_fetch ~call_fetch:false = T.Client_fetch);
  let headers =
    T.merge_headers [ ("x-shared", "provider") ] [ ("x-shared", "call") ]
  in
  check "call header wins" (T.header headers "x-shared" = Some "call");
  (match
     T.render_url ~base_url:"https://openai.test/v1"
       ~path:"/chat/completions" ~query:[ ("trace", [ "1" ]) ]
   with
   | Ok url ->
       check "chat url" (url = "https://openai.test/v1/chat/completions?trace=1")
   | Error e -> failwith ("FAIL: render chat url: " ^ e));
  (* image call through its own fetch *)
  let headers = T.merge_headers [] [ ("x-call", "yes") ] in
  check "image call header" (T.header headers "x-call" = Some "yes");
  (match
     T.render_url ~base_url:"https://openai.test/v1"
       ~path:"/images/generations" ~query:[]
   with
   | Ok url ->
       check "image url" (url = "https://openai.test/v1/images/generations")
   | Error e -> failwith ("FAIL: render image url: " ^ e));
  print_endline "test_ut_ai14 ok"
