(* Ported from opencode packages/ai/test/effort-updates.test.ts
   (read as text only): all cases. compileRequest expressed as the
   Effort_updates pure lowering slice; transport beta preparation as
   anthropic_betas; compaction trigger/endpoint bodies as pure input
   transforms (see gaps in report). *)

open Ocaml_opencode_lib
module E = Effort_updates

let check name cond = if not cond then failwith ("FAIL: " ^ name)

let rec json_equal a b =
  match (a, b) with
  | Message.Null, Message.Null -> true
  | Message.Bool x, Message.Bool y -> x = y
  | Message.Int x, Message.Int y -> x = y
  | Message.Float x, Message.Float y -> x = y
  | Message.String x, Message.String y -> x = y
  | Message.Array x, Message.Array y ->
      List.length x = List.length y && List.for_all2 json_equal x y
  | Message.Object x, Message.Object y ->
      List.length x = List.length y
      && List.for_all
           (fun (k, v) ->
             match List.assoc_opt k y with
             | Some v' -> json_equal v v'
             | None -> false)
           x
  | _ -> false

let check_json name expected actual =
  check
    (name ^ ": expected " ^ E.json_to_string expected ^ " got "
   ^ E.json_to_string actual)
    (json_equal expected actual)

let obj = E.obj
let str = E.str
let arr items = Message.Array items
let text_block text = obj [ ("type", str "text"); ("text", str text) ]

let user_msg text =
  obj [ ("role", str "user"); ("content", arr [ text_block text ]) ]

let system_effort effort =
  obj
    [
      ("role", str "system");
      ("content", arr []);
      ("output_config", obj [ ("effort", str effort) ]);
    ]

let input_text text =
  obj
    [
      ("type", str "message");
      ("role", str "user");
      ( "content",
        arr [ obj [ ("type", str "input_text"); ("text", str text) ] ] );
    ]

let config_update effort =
  obj
    [
      ("type", str "configuration_update");
      ("reasoning", obj [ ("effort", str effort) ]);
    ]

let anthropic ?updates id =
  E.make_request ~provider:"anthropic" ~api_name:"messages"
    ?updates_override:updates ~model_id:id ~protocol:E.Anthropic_messages []

let openai ?updates id =
  E.make_request ~provider:"openai" ~api_name:"responses"
    ?updates_override:updates ~model_id:id ~protocol:E.Openai_responses []

let with_messages request messages = { request with E.messages }

let opus5 = anthropic "claude-opus-5"
let astra = openai "gpt-6-astra"
let low_from_high = E.Effort { effort = Some "low"; previous = Some "high" }

let conversation =
  [ E.User "Before."; low_from_high; E.User "After." ]

let system_messages = function
  | Message.Array messages ->
      List.filter
        (function
          | Message.Object fields ->
              List.assoc_opt "role" fields = Some (str "system")
          | _ -> false)
        messages
  | _ -> []

let updates_of = function
  | Message.Array items ->
      List.filter
        (function
          | Message.Object fields ->
              List.assoc_opt "type" fields = Some (str "configuration_update")
          | _ -> false)
        items
  | _ -> []

let () =
  (* applyEffortUpdates identity *)
  let plain = with_messages opus5 [ E.User "hi" ] in
  check "identity without markers" (E.apply_effort_updates plain == plain);
  let supported =
    { (with_messages opus5 conversation) with E.native_effort = Some "low" }
  in
  check "identity for lowering protocol"
    (E.apply_effort_updates supported == supported);

  (* compiles markers away for protocols without per-message effort *)
  let gemini =
    E.make_request ~provider:"google" ~api_name:"generate-content"
      ~model_id:"gemini-3.5-flash" ~protocol:E.Other conversation
  in
  let stripped = E.apply_effort_updates gemini in
  check "gemini strips markers"
    (stripped.E.messages = [ E.User "Before."; E.User "After." ]);

  (* cache policy: tail breakpoint walks back past trailing marker *)
  let messages, _ =
    E.compile_anthropic
      {
        (with_messages opus5
           [
             E.User "first";
             E.Assistant "reply";
             E.User "latest";
             low_from_high;
           ])
        with
        E.native_effort = Some "low";
        cache_auto = true;
      }
  in
  check_json "cache tail"
    (arr
       [
         user_msg "first";
         obj
           [
             ("role", str "assistant");
             ("content", arr [ text_block "reply" ]);
           ];
         obj
           [
             ("role", str "user");
             ( "content",
               arr
                 [
                   obj
                     [
                       ("type", str "text");
                       ("text", str "latest");
                       ( "cache_control",
                         obj [ ("type", str "ephemeral") ] );
                     ];
                 ] );
           ];
         system_effort "low";
       ])
    messages;

  (* Anthropic lowering + frozen top-level effort *)
  let messages, output_config =
    E.compile_anthropic
      { (with_messages opus5 conversation) with E.native_effort = Some "low" }
  in
  check_json "anthropic frozen effort"
    (obj [ ("effort", str "high") ])
    (Option.get output_config);
  check_json "anthropic messages"
    (arr [ user_msg "Before."; system_effort "low"; user_msg "After." ])
    messages;

  (* model default: omit frozen, switch back sends high *)
  let format =
    obj
      [
        ("type", str "json_schema");
        ("schema", obj [ ("type", str "object") ]);
      ]
  in
  let messages, output_config =
    E.compile_anthropic
      {
        (with_messages opus5
           [
             E.User "One.";
             E.Effort { effort = Some "low"; previous = None };
             E.User "Two.";
             E.Effort { effort = None; previous = Some "low" };
             E.User "Three.";
           ])
        with
        E.format = Some format;
      }
  in
  check_json "anthropic default output_config"
    (obj [ ("format", format) ])
    (Option.get output_config);
  check "anthropic default system messages"
    (system_messages messages = [ system_effort "low"; system_effort "high" ]);

  (* beta only when markers are sent *)
  List.iter
    (fun (model, expected) ->
      let messages, _ =
        E.compile_anthropic
          { (with_messages model conversation) with E.native_effort = Some "low" }
      in
      let betas = E.anthropic_betas messages (Some "existing-beta") in
      check "beta keeps existing" (List.mem "existing-beta" betas);
      check "beta mid-conversation"
        (List.mem "mid-conversation-output-config-2026-07-01" betas
        = expected))
    [ (opus5, true); (anthropic "claude-sonnet-5", false) ];

  (* marker between tool call and result moves after the result *)
  let messages, _ =
    E.compile_anthropic
      {
        (with_messages opus5
           [
             E.User "Weather?";
             E.Assistant_tool_call { id = "call_1"; name = "lookup" };
             low_from_high;
             E.Tool_result
               {
                 id = "call_1";
                 name = "lookup";
                 result = obj [ ("temp", Message.Int 72) ];
               };
           ])
        with
        E.native_effort = Some "low";
      }
  in
  check_json "marker after tool result"
    (arr
       [
         user_msg "Weather?";
         obj
           [
             ("role", str "assistant");
             ( "content",
               arr
                 [
                   obj
                     [
                       ("type", str "tool_use");
                       ("id", str "call_1");
                       ("name", str "lookup");
                       ("input", obj []);
                     ];
                 ] );
           ];
         obj
           [
             ("role", str "user");
             ( "content",
               arr
                 [
                   obj
                     [
                       ("type", str "tool_result");
                       ("tool_use_id", str "call_1");
                       ("content", str "{\"temp\":72}");
                     ];
                 ] );
           ];
         system_effort "low";
       ])
    messages;

  (* held system update released next to effort marker *)
  let messages, _ =
    E.compile_anthropic
      {
        (with_messages opus5
           [
             E.User "Fix it.";
             E.Assistant "Done.";
             low_from_high;
             E.System "Update.";
             E.User "Next.";
           ])
        with
        E.native_effort = Some "low";
      }
  in
  check_json "held system update"
    (arr
       [
         user_msg "Fix it.";
         obj
           [
             ("role", str "assistant");
             ("content", arr [ text_block "Done." ]);
           ];
         system_effort "low";
         user_msg "Next.";
         obj
           [
             ("role", str "system");
             ( "content",
               arr
                 [
                   obj
                     [
                       ("type", str "text");
                       ("text", str "Update.");
                       ("cache_control", Message.Null);
                     ];
                 ] );
           ];
       ])
    messages;

  (* drifted history falls back to plain top-level effort *)
  let drifted_messages, drifted_config =
    E.compile_anthropic
      {
        (with_messages opus5 conversation) with
        E.native_effort = Some "medium";
      }
  in
  let plain_messages, plain_config =
    E.compile_anthropic
      {
        (with_messages opus5 [ E.User "Before."; E.User "After." ]) with
        E.native_effort = Some "medium";
      }
  in
  check_json "anthropic drifted body" plain_messages drifted_messages;
  check_json "anthropic drifted config"
    (obj [ ("effort", str "medium") ])
    (Option.get drifted_config);
  check "anthropic drifted config equal" (drifted_config = plain_config);

  (* model support table *)
  List.iter
    (fun (id, supported) ->
      let messages, output_config =
        E.compile_anthropic
          {
            (with_messages (anthropic id) conversation) with
            E.native_effort = Some "low";
          }
      in
      check
        ("anthropic support " ^ id)
        (List.length (system_messages messages)
        = if supported then 1 else 0);
      check_json
        ("anthropic support effort " ^ id)
        (obj [ ("effort", str (if supported then "high" else "low")) ])
        (Option.get output_config))
    [
      ("claude-opus-5", true);
      ("claude-opus-5-20260901", true);
      ("anthropic/claude-opus-5", true);
      ("claude-fable-5-1", true);
      ("claude-mythos-5-1", true);
      ("claude-opus-5-5", true);
      ("claude-sonnet-5-5", true);
      ("anthropic/claude-sonnet-5-5", true);
      ("claude-sonnet-6", true);
      ("claude-haiku-6", true);
      ("claude-fable-5", false);
      ("claude-opus-4-8", false);
      ("claude-sonnet-5", false);
      ("claude-sonnet-5-20260801", false);
      ("kimi-k2.5", false);
    ];

  (* compatibility override both directions *)
  let enabled, _ =
    E.compile_anthropic
      {
        (with_messages (anthropic ~updates:true "claude-sonnet-5") conversation)
        with
        E.native_effort = Some "low";
      }
  in
  let disabled, _ =
    E.compile_anthropic
      {
        (with_messages (anthropic ~updates:false "claude-opus-5") conversation)
        with
        E.native_effort = Some "low";
      }
  in
  check "anthropic override enabled"
    (List.length (system_messages enabled) = 1);
  check "anthropic override disabled"
    (List.length (system_messages disabled) = 0);

  (* thinking disabled / between_tools strips *)
  List.iter
    (fun thinking ->
      let messages, output_config =
        E.compile_anthropic
          {
            (with_messages (anthropic "claude-sonnet-5-5") conversation) with
            E.native_effort = Some "low";
            thinking = Some thinking;
          }
      in
      check ("thinking off strips " ^ thinking)
        (system_messages messages = []);
      check_json ("thinking off effort " ^ thinking)
        (obj [ ("effort", str "low") ])
        (Option.get output_config))
    [ "disabled"; "between_tools" ];

  (* Bedrock Mantle: Opus 5.0 strips, 5.5 lowers *)
  let mantle id =
    E.make_request ~provider:"amazon-bedrock" ~api_name:"messages"
      ~model_id:id ~protocol:E.Mantle_messages conversation
  in
  let messages, output_config =
    E.compile_anthropic
      { (mantle "anthropic.claude-opus-5") with E.native_effort = Some "low" }
  in
  check "mantle opus5 strips" (system_messages messages = []);
  check_json "mantle opus5 effort" (obj [ ("effort", str "low") ])
    (Option.get output_config);
  let messages, output_config =
    E.compile_anthropic
      {
        (mantle "anthropic.claude-opus-5-5") with
        E.native_effort = Some "low";
      }
  in
  check "mantle opus55 lowers"
    (system_messages messages = [ system_effort "low" ]);
  check_json "mantle opus55 effort" (obj [ ("effort", str "high") ])
    (Option.get output_config);

  (* Vertex Anthropic route *)
  let vertex id =
    E.make_request ~provider:"google-vertex" ~api_name:"messages"
      ~model_id:id ~protocol:E.Anthropic_messages conversation
  in
  let messages, output_config =
    E.compile_anthropic
      { (vertex "claude-opus-5") with E.native_effort = Some "low" }
  in
  check "vertex opus5 lowers"
    (system_messages messages = [ system_effort "low" ]);
  check_json "vertex opus5 effort" (obj [ ("effort", str "high") ])
    (Option.get output_config);
  let messages, output_config =
    E.compile_anthropic
      { (vertex "claude-opus-4-8") with E.native_effort = Some "low" }
  in
  check "vertex opus48 strips" (system_messages messages = []);
  check_json "vertex opus48 effort" (obj [ ("effort", str "low") ])
    (Option.get output_config);

  (* OpenAI Responses lowering + frozen reasoning.effort *)
  let input, reasoning =
    E.compile_responses
      { (with_messages astra conversation) with E.native_effort = Some "low" }
  in
  check_json "responses frozen" (obj [ ("effort", str "high") ])
    (Option.get reasoning);
  check_json "responses input"
    (arr [ input_text "Before."; config_update "low"; input_text "After." ])
    input;

  (* consecutive updates coalesce, newest wins *)
  let input, reasoning =
    E.compile_responses
      {
        (with_messages astra
           [
             E.User "Before.";
             E.Effort { effort = Some "low"; previous = Some "medium" };
             E.Effort { effort = Some "xhigh"; previous = Some "low" };
             E.User "After.";
           ])
        with
        E.native_effort = Some "xhigh";
      }
  in
  check_json "responses coalesce frozen" (obj [ ("effort", str "medium") ])
    (Option.get reasoning);
  check_json "responses coalesce input"
    (arr
       [ input_text "Before."; config_update "xhigh"; input_text "After." ])
    input;

  (* model default: omit reasoning.effort, switch back sends medium *)
  let input, reasoning =
    E.compile_responses
      (with_messages astra
         [
           E.User "One.";
           E.Effort { effort = Some "low"; previous = None };
           E.User "Two.";
           E.Effort { effort = None; previous = Some "low" };
           E.User "Three.";
         ])
  in
  check "responses default reasoning omitted" (reasoning = None);
  check "responses default updates"
    (updates_of input = [ config_update "low"; config_update "medium" ]);

  (* drifted history falls back *)
  let drifted_input, drifted_reasoning =
    E.compile_responses
      {
        (with_messages astra conversation) with
        E.native_effort = Some "xhigh";
      }
  in
  let plain_input, _ =
    E.compile_responses
      {
        (with_messages astra [ E.User "Before."; E.User "After." ]) with
        E.native_effort = Some "xhigh";
      }
  in
  check_json "responses drifted input" plain_input drifted_input;
  check_json "responses drifted reasoning" (obj [ ("effort", str "xhigh") ])
    (Option.get drifted_reasoning);

  (* automatic context management strips *)
  let management =
    arr [ obj [ ("type", str "compaction") ] ]
  in
  let input, reasoning =
    E.compile_responses
      {
        (with_messages (openai "gpt-6-astra") conversation) with
        E.native_effort = Some "low";
        context_management = Some management;
      }
  in
  check "context management strips" (updates_of input = []);
  check_json "context management effort" (obj [ ("effort", str "low") ])
    (Option.get reasoning);

  (* pro reasoning mode via body overlay and via provider options *)
  let input, reasoning =
    E.compile_responses
      {
        (with_messages (openai "gpt-6-sol") conversation) with
        E.native_effort = Some "low";
        body_reasoning_mode = Some "pro";
      }
  in
  check "body pro strips" (updates_of input = []);
  check_json "body pro effort" (obj [ ("effort", str "low") ])
    (Option.get reasoning);
  let input, reasoning =
    E.compile_responses
      {
        (with_messages (openai "gpt-6-sol") conversation) with
        E.native_effort = Some "low";
        reasoning_mode = Some "pro";
      }
  in
  check "options pro strips" (updates_of input = []);
  check_json "options pro reasoning"
    (obj [ ("effort", str "low"); ("mode", str "pro") ])
    (Option.get reasoning);

  (* persistent reasoning strips (supports predicate) *)
  check "persistent strips"
    (not
       (E.supports
          {
            (with_messages astra conversation) with
            E.persistent_reasoning = true;
          }));

  (* model support table *)
  List.iter
    (fun (id, supported) ->
      let input, reasoning =
        E.compile_responses
          {
            (with_messages (openai id) conversation) with
            E.native_effort = Some "low";
          }
      in
      check
        ("responses support " ^ id)
        (List.length (updates_of input) = if supported then 1 else 0);
      check_json
        ("responses support effort " ^ id)
        (obj [ ("effort", str (if supported then "high" else "low")) ])
        (Option.get reasoning))
    [
      ("gpt-6-astra", true);
      ("openai/gpt-6-astra", true);
      ("gpt-6-sol", true);
      ("openai/gpt-6-sol", true);
      ("gpt-6-luna", true);
      ("openai/gpt-6-luna", true);
      ("gpt-6", true);
      ("gpt-6.1-sol", true);
      ("openai/gpt-6.1-sol", true);
      ("GPT-6.1-SOL", true);
      ("gpt-6-astra-2026-09-01", true);
      ("gpt-6-sol-pro", true);
      ("gpt-6-luna-pro", true);
      ("gpt-6-sol-fast", true);
      ("gpt-7", true);
      ("openai/gpt-7.2-new-family", true);
      ("gpt-10.1", true);
      ("gpt-5", false);
      ("gpt-5.6-sol", false);
      ("gpt-5.10", false);
      ("not-gpt-6-sol", false);
      ("gpt-6foo", false);
      ("gpt-6.x-sol", false);
      ("future-model", false);
    ];

  (* compatibility override both directions *)
  let input, _ =
    E.compile_responses
      {
        (with_messages (openai ~updates:true "gpt-5.5") conversation) with
        E.native_effort = Some "low";
      }
  in
  check "responses override enabled" (List.length (updates_of input) = 1);
  let input, _ =
    E.compile_responses
      {
        (with_messages (openai ~updates:false "gpt-6-astra") conversation) with
        E.native_effort = Some "low";
      }
  in
  check "responses override disabled" (updates_of input = []);

  (* compaction trigger keeps updates; endpoint drops markers *)
  let compact_request =
    {
      (with_messages (openai "gpt-6-astra") conversation) with
      E.native_effort = Some "low";
    }
  in
  let input, reasoning = E.compact_trigger_input compact_request in
  check_json "trigger frozen" (obj [ ("effort", str "high") ])
    (Option.get reasoning);
  check_json "trigger input"
    (arr
       [
         input_text "Before.";
         config_update "low";
         input_text "After.";
         obj [ ("type", str "compaction_trigger") ];
       ])
    input;
  let input, _ = E.compact_endpoint_input compact_request in
  check_json "endpoint input"
    (arr [ input_text "Before."; input_text "After." ])
    input;

  (* Open Responses: opt-in only *)
  let compatible updates =
    E.make_request ~provider:"github-copilot" ~api_name:"responses"
      ?updates_override:updates ~model_id:"gpt-6.2-sol"
      ~protocol:E.Open_responses conversation
  in
  let input, reasoning =
    E.compile_responses
      { (compatible (Some true)) with E.native_effort = Some "low" }
  in
  check_json "open responses frozen" (obj [ ("effort", str "high") ])
    (Option.get reasoning);
  check_json "open responses input"
    (arr [ input_text "Before."; config_update "low"; input_text "After." ])
    input;
  let input, reasoning =
    E.compile_responses { (compatible None) with E.native_effort = Some "low" }
  in
  check "open responses strips without opt-in" (updates_of input = []);
  check_json "open responses effort" (obj [ ("effort", str "low") ])
    (Option.get reasoning);

  (* wrapping APIs cover every entry and opt-in only *)
  check "wrapped apis"
    (List.sort compare
       (List.map (fun (p, a) -> p ^ "/" ^ a) E.wrapped_apis)
    = [
        "alibaba/messages";
        "alibaba/responses";
        "meta/messages";
        "meta/responses";
        "openrouter/responses";
        "xai/responses";
        "zai-coding-plan/messages";
        "zai-coding-plan/responses";
      ]);
  List.iter
    (fun (provider, api_name) ->
      let send updates =
        let request =
          E.make_request ~provider ~api_name ?updates_override:updates
            ~model_id:"test-model" ~protocol:(E.wrapped_protocol api_name)
            conversation
        in
        let request = { request with E.native_effort = Some "low" } in
        if api_name = "messages" then
          let messages, _ = E.compile_anthropic request in
          system_messages messages <> []
        else
          let input, _ = E.compile_responses request in
          updates_of input <> []
      in
      check ("wrapped opt-in " ^ provider ^ "/" ^ api_name) (send (Some true));
      check ("wrapped default " ^ provider ^ "/" ^ api_name) (not (send None)))
    E.wrapped_apis;

  print_endline "test_ut_ai10 ok"
