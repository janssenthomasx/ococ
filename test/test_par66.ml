open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("par66: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let err ?code ?status ?retry_after ?http ?delivery type_ =
  Session_runner.provider_error ?code ?http ?delivery ~retryable:true
    {
      Message.type_;
      message = "m";
      status;
      retryAfterMs = retry_after;
    }

let () =
  (* jitter bounds + retry-after hard floor *)
  let low =
    Session_runner.retry_delay_ms ~jitter:(fun () -> 0.8) ~retry_index:0
      (err "internal")
  in
  let high =
    Session_runner.retry_delay_ms ~jitter:(fun () -> 1.2) ~retry_index:0
      (err "internal")
  in
  check "jitter low" (low = 1600);
  check "jitter high" (high = 2400);
  check "retry-after floor"
    (Session_runner.retry_delay_ms ~jitter:(fun () -> 0.8) ~retry_index:0
       (err ~retry_after:5000 "rate-limit")
     = 5000);
  check "retry-after cap"
    (Session_runner.retry_delay_ms ~jitter:(fun () -> 1.0) ~retry_index:0
       (err ~retry_after:9_999_999 "internal")
     = 900_000);
  check "quota no retry-after raise"
    (Session_runner.retry_delay_ms ~jitter:(fun () -> 1.0) ~retry_index:0
       (err ~retry_after:5000 "quota")
     = 2000);

  (* unreachable wall-clock window *)
  let now = ref 0 in
  let state =
    Session_runner.fresh_retry_state ~jitter:(fun () -> 1.0)
      ~now_ms:(fun () -> !now) ()
  in
  let dns = err ~code:"ENOTFOUND" "network" in
  let gap () =
    match Session_runner.retry_policy_decision state dns with
    | Some d -> d.Session_runner.delay_ms
    | None -> -1
  in
  check "unreachable gaps" (List.init 5 (fun _ -> gap ()) = [ 2000; 4000; 8000; 16000; 30000 ]);
  now := 3_600_000;
  check "unreachable window expiry"
    (Session_runner.retry_policy_decision state dns = None);
  check "unreachable keeps general" (state.general = 0);

  (* not_run matrix *)
  let http status hint : Provider_error.http_context =
    {
      url = "https://api.example/v1";
      status;
      headers =
        (match hint with
         | Some value -> [ ("x-should-retry", value) ]
         | None -> []);
    }
  in
  check "not_run hint true wins"
    (Session_runner.not_run (err ~status:400 ~http:(http 400 (Some "true")) "auth"));
  check "not_run hint false wins"
    (not
       (Session_runner.not_run
          (err ~status:429 ~http:(http 429 (Some "false")) "rate-limit")));
  check "not_run rate limit" (Session_runner.not_run (err "rate-limit"));
  check "not_run provider 503"
    (Session_runner.not_run (err ~status:503 "internal"));
  check "not_run provider 500 no"
    (not (Session_runner.not_run (err ~status:500 "internal")));
  check "not_run network not-sent"
    (Session_runner.not_run (err ~delivery:"not-sent" "network"));
  check "not_run network refused"
    (Session_runner.not_run (err ~code:"ECONNREFUSED" "network"));
  check "not_run network unreachable no"
    (not (Session_runner.not_run (err ~code:"ENETUNREACH" "network")));
  check "not_run quota no" (not (Session_runner.not_run (err "quota")));

  (* one-shot cap: 1 + 3 retries *)
  let attempts = ref 0 in
  let sleeps = ref [] in
  let result =
    Session_runner.retry_one_shot
      ~sleep_ms:(fun ms -> sleeps := ms :: !sleeps)
      (fun () ->
        incr attempts;
        Error (err "rate-limit"))
  in
  check "one-shot attempts" (!attempts = 4);
  check "one-shot sleeps" (List.length !sleeps = 3);
  check "one-shot error" (Result.is_error result);

  (* capability table *)
  check "anthropic tool updates"
    (Models_catalog.bundled_tool_updates "anthropic" "claude-opus-5"
     = [ "add"; "remove"; "replace" ]);
  check "openai tool updates"
    (Models_catalog.bundled_tool_updates "openai" "gpt-6-sol"
     = [ "add"; "remove"; "replace" ]);
  check "kimi add only"
    (Models_catalog.bundled_tool_updates "opencode" "kimi-k3" = [ "add" ]);
  check "unknown no updates"
    (Models_catalog.bundled_tool_updates "openai" "gpt-4o" = []);

  (* Chat system update wraps + merges into previous user turn *)
  let chat_body =
    Provider_openai.body
      {
        (Provider_openai.default_request ~provider:"openai" ~model:"m"
           [
             Provider_openai.User "hi";
             Provider_openai.System_update "a<b>&c";
           ])
        with
        tools = []
      }
  in
  let chat_text = Provider_openai.json_to_string chat_body in
  check "chat wrapped merged"
    (contains chat_text
       "hi\\n<system-update>\\na&lt;b&gt;&amp;c\\n</system-update>");

  (* Responses: leading additional_tools + hosted top-level *)
  let tool name native =
    Provider_openai.make_tool ~name ~description:"d"
      ~input_schema:(Message.Object []) ?native ()
  in
  let responses_body =
    Provider_responses.body
      {
        (Provider_responses.default_request ~provider:"openai" ~model:"m"
           [ Provider_openai.User "hi" ])
        with
        tools =
          [
            tool "read" None;
            tool "web"
              (Some
                 (Message.Object
                    [
                      ( "openai",
                        Message.Object
                          [ ("type", Message.String "web_search") ] );
                    ]));
          ];
        tool_updates = [ "add"; "remove"; "replace" ];
        tool_update_extension = true;
      }
  in
  let responses_text = Provider_openai.json_to_string responses_body in
  check "additional_tools head"
    (contains responses_text "\"type\":\"additional_tools\"");
  check "additional_tools before user"
    (match
       ( String.index_opt responses_text 'a',
         contains responses_text "\"name\":\"read\"" )
     with
     | Some _, true -> true
     | _ -> false);
  let folded =
    Provider_responses.body
      {
        (Provider_responses.default_request ~provider:"openai" ~model:"m"
           [ Provider_openai.User "hi" ])
        with
        tools = [ tool "read" None ];
        tool_updates = [ "add" ];
        tool_update_extension = false;
      }
  in
  check "generic route folds"
    (not (contains (Provider_openai.json_to_string folded) "additional_tools"));
  let cm_folded =
    Provider_responses.body
      {
        (Provider_responses.default_request ~provider:"openai" ~model:"m"
           [ Provider_openai.User "hi" ])
        with
        tools = [ tool "read" None ];
        tool_updates = [ "add" ];
        tool_update_extension = true;
        context_management = [ Some 1000 ];
      }
  in
  check "context management folds"
    (not
       (contains (Provider_openai.json_to_string cm_folded) "additional_tools"));

  (* Responses reasoning replay *)
  let native id encrypted =
    Some
      [
        ( "openai",
          Message.Object
            ([
               ("itemId", Message.String id);
               ( "reasoningEncryptedContent",
                 match encrypted with
                 | Some value -> Message.String value
                 | None -> Message.Null );
             ]) );
      ]
  in
  let replay parts =
    Provider_responses.body
      (Provider_responses.default_request ~provider:"openai" ~model:"m"
         [
           Provider_openai.Assistant
             {
               text = "answer";
               reasoning = None;
               reasoning_parts = parts;
               tool_calls = [];
             };
         ])
    |> Provider_openai.json_to_string
  in
  let merged =
    replay
      [
        ("first", native "rs_1" (Some "enc-old"));
        ("second", native "rs_1" (Some "enc-new"));
        ("foreign", native "rs_2" None);
        ("", native "rs_3" (Some "enc-only"));
        ("skip", None);
        ("bad", native "nounderscore" (Some "enc-bad"));
      ]
  in
  check "replay id" (contains merged "\"id\":\"rs_1\"");
  check "replay later encrypted wins" (contains merged "enc-new");
  check "replay old encrypted gone" (not (contains merged "enc-old"));
  check "replay encrypted only" (contains merged "enc-only");
  check "replay foreign skipped" (not (contains merged "skip"));
  check "replay bad id dropped, encrypted kept"
    (contains merged "enc-bad" && not (contains merged "nounderscore"));

  (* Anthropic native vs wrapped system update + tool blocks *)
  let anthropic_body ~model ~system_updates messages =
    Provider_anthropic.body
      {
        (Provider_anthropic.default_request ~model messages) with
        system_updates;
        tools = [];
      }
    |> Provider_openai.json_to_string
  in
  let native_update =
    anthropic_body ~model:"claude-opus-5" ~system_updates:None
      [
        Provider_anthropic.User "hi";
        Provider_anthropic.System_update "note";
      ]
  in
  check "anthropic native update"
    (contains native_update "\"role\":\"system\"");
  let wrapped_update =
    anthropic_body ~model:"claude-sonnet-4-5" ~system_updates:None
      [
        Provider_anthropic.User "hi";
        Provider_anthropic.System_update "note";
      ]
  in
  check "anthropic wrapped update"
    (contains wrapped_update "<system-update>");
  check "anthropic wrapped no system role"
    (not (contains wrapped_update "\"role\":\"system\""));
  let tools_update =
    anthropic_body ~model:"claude-opus-5" ~system_updates:(Some true)
      [
        Provider_anthropic.User "hi";
        Provider_anthropic.Tools_update
          {
            add =
              [
                Provider_openai.make_tool ~name:"read" ~description:"d"
                  ~input_schema:(Message.Object []) ();
              ];
            remove = [ "write" ];
            text = None;
          };
      ]
  in
  check "tool addition block" (contains tools_update "tool_addition");
  check "tool removal block" (contains tools_update "tool_removal");

  (* Anthropic native options + context management transform *)
  let native_options =
    Provider_anthropic.body
      {
        (Provider_anthropic.default_request ~model:"claude-opus-5"
           [ Provider_anthropic.User "hi" ])
        with
        speed = Some "fast";
        inference_geo = Some "us";
        output_effort = Some "high";
        output_format =
          Some (Message.Object [ ("type", Message.String "json_schema") ]);
        native_context_management =
          Some
            (Message.Object
               [
                 ( "edits",
                   Message.Array
                     [
                       Message.Object
                         [
                           ("type", Message.String "compact_20260112");
                           ( "trigger",
                             Message.Object
                               [
                                 ("type", Message.String "input_tokens");
                                 ("value", Message.Int 60_000);
                               ] );
                           ("pauseAfterCompaction", Message.Bool true);
                           ("unknown", Message.String "drop");
                         ];
                     ] );
               ]);
      }
    |> Provider_openai.json_to_string
  in
  check "speed" (contains native_options "\"speed\":\"fast\"");
  check "inference geo" (contains native_options "\"inference_geo\":\"us\"");
  check "output format" (contains native_options "\"format\"");
  check "pause renamed" (contains native_options "pause_after_compaction");
  check "unknown dropped" (not (contains native_options "\"unknown\""));

  (* usage reported billing *)
  let usage =
    Provider_openai.map_usage
      (Some
         (Message.Object
            [
              ("prompt_tokens", Message.Int 10);
              ("completion_tokens", Message.Int 5);
              ("cost", Message.Float 0.25);
            ]))
  in
  check "chat cost"
    (match usage with
     | Some u -> u.Turn.cost_usd = Some 0.25 && u.cost_source = Some "provider"
     | None -> false);
  let copilot =
    Provider_responses.map_usage
      (Some
         (Message.Object
            [
              ("input_tokens", Message.Int 10);
              ("output_tokens", Message.Int 5);
              ( "copilot_usage",
                Message.Object
                  [ ("total_nano_aiu", Message.Float 2.5e10) ] );
            ]))
  in
  check "copilot cost"
    (match copilot with
     | Some u -> u.Turn.cost_usd = Some 0.25
     | None -> false);
  let anthropic_usage =
    Provider_anthropic.map_usage
      (Some
         (Message.Object
            [
              ( "iterations",
                Message.Array
                  [
                    Message.Object
                      [
                        ("type", Message.String "message");
                        ("input_tokens", Message.Int 100);
                        ("cache_read_input_tokens", Message.Int 20);
                        ("cache_creation_input_tokens", Message.Int 5);
                        ("output_tokens", Message.Int 10);
                      ];
                    Message.Object
                      [
                        ("type", Message.String "fallback_message");
                        ("input_tokens", Message.Int 50);
                        ("cache_read_input_tokens", Message.Int 10);
                        ("cache_creation_input_tokens", Message.Int 0);
                        ("output_tokens", Message.Int 5);
                      ];
                  ] );
              ("cost", Message.Float 1.5);
            ]))
  in
  check "anthropic context tokens"
    (match anthropic_usage with
     | Some u -> u.Turn.contextTokens = Some 60. && u.cost_usd = Some 1.5
     | None -> false);
  let gemini_usage =
    Provider_gemini.map_usage
      (Some
         (Message.Object
            [
              ("promptTokenCount", Message.Int 10);
              ("candidatesTokenCount", Message.Int 5);
              ("cost", Message.Float 0.5);
            ]))
  in
  check "gemini cost source"
    (match gemini_usage with
     | Some u -> u.Turn.cost_source = Some "provider"
     | None -> false);

  (* quota marker guard *)
  let map ~problem ~body =
    Runner_provider.session_error_of ~problem ~message:"raw"
      ~body:(Some body) ~status:(Some 429) ~code:None ~http:None
  in
  check "quota marker needs quota problem"
    (fst (map ~problem:"auth" ~body:"FreeUsageLimitError") = "auth");
  check "quota marker quota problem"
    (fst (map ~problem:"quota" ~body:"FreeUsageLimitError")
     = "provider.free-limit");

  (* SSE framing: CR/LF/CRLF, EOF no flush, terminal truncation *)
  check "sse crlf"
    (Stream.parse_all "data: one\r\n\r\ndata: two\r\rdata: three\n\n"
     = [ "one"; "two"; "three" ]);
  check "sse eof no flush" (Stream.parse_all "data: tail\n" = []);
  check "sse terminal truncates"
    (Stream.parse_all ~include_done:true
       "data: one\n\ndata: [DONE]\n\ndata: after\n\n"
     = [ "one"; "[DONE]" ]);
  check "sse responses terminal"
    (Stream.parse_all
       "data: {\"type\":\"response.completed\"}\n\ndata: after\n\n"
     = [ "{\"type\":\"response.completed\"}" ]);

  print_endline "test_par66 ok"
