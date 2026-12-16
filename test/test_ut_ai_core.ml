(* Ported from opencode packages/ai/test (read as text only).
   Each group names the original file and case. Effect/HTTP harness
   cases are adapted to the pure decision they assert; unported
   files are listed at the end of this file. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let approx a b = abs_float (a -. b) < 1e-12
let j s = Json.parse_exn s

(* cost.test.ts: estimateCost, 7 table cases *)
let () =
  let facts usage =
    [
      ("context", Ai_core.Fact_number (Option.value usage.Ai_core.input_tokens ~default:0.));
      ("serviceTier", Ai_core.Fact_string "priority");
      ("batch", Ai_core.Fact_bool false);
    ]
  in
  let cases =
    [
      ( "an override with unset combinators",
        j {|{"text":{"input":{"price":2,"overrides":[{"when":{"context":{"gt":1000}},"price":4}]}}}|},
        { Ai_core.empty_cost_usage with input_tokens = Some 2000. },
        2000. *. 4. /. 1_000_000. );
      ( "per-token prices with cache reads, the first cache write lifetime and reasoning at the output price",
        j {|{"text":{"input":{"price":2,"cache":{"read":0.2,"write":{"5m":2.5,"1h":4}}},"output":{"price":10}}}|},
        {
          Ai_core.empty_cost_usage with
          input_tokens = Some 1000.;
          non_cached_input_tokens = Some 600.;
          cache_read_input_tokens = Some 300.;
          cache_write_input_tokens = Some 100.;
          output_tokens = Some 500.;
          reasoning_tokens = Some 200.;
        },
        (600. *. 2. +. 300. *. 0.2 +. 100. *. 2.5 +. 500. *. 10.)
        /. 1_000_000. );
      ( "an override whose context condition holds",
        j {|{"text":{"input":{"price":2,"overrides":[{"when":{"context":{"gt":1000}},"price":4}]},"output":{"price":10,"overrides":[{"when":{"context":{"gt":1000}},"price":15}]}}}|},
        {
          Ai_core.empty_cost_usage with
          input_tokens = Some 2000.;
          output_tokens = Some 100.;
        },
        (2000. *. 4. +. 100. *. 15.) /. 1_000_000. );
      ( "a matching multiplier on text, one naming an unknown condition skipped, web search per 1,000 unscaled",
        j {|{"text":{"input":{"price":2},"output":{"price":10}},"webSearch":{"price":10},"multipliers":[{"when":{"serviceTier":{"equals":"priority"}},"factor":{"text":2}},{"when":{"not":{"region":{"equals":"global"}}},"factor":1.1}]}|},
        {
          Ai_core.empty_cost_usage with
          input_tokens = Some 1000.;
          output_tokens = Some 100.;
          web_searches = Some 3.;
        },
        ((1000. *. 2. +. 100. *. 10.) *. 2.) /. 1_000_000. +. (3. *. 10. /. 1000.) );
      ( "per-image output and per-second audio input",
        j {|{"image":{"output":{"price":0.04,"unit":"image"}},"audio":{"input":{"price":0.001,"unit":"second"}}}|},
        {
          Ai_core.empty_cost_usage with
          media =
            [
              ("image", "output", [ ("images", 2.) ]);
              ("audio", "input", [ ("seconds", 30.) ]);
            ];
        },
        2. *. 0.04 +. 30. *. 0.001 );
      ( "clamps negative fresh input, visible output, and media-subtracted tokens to zero",
        j {|{"text":{"input":{"price":10,"cache":{"read":1}},"output":{"price":30,"reasoning":5}},"image":{"input":{"price":2}}}|},
        {
          Ai_core.empty_cost_usage with
          input_tokens = Some 100.;
          cache_read_input_tokens = Some 200.;
          output_tokens = Some 10.;
          reasoning_tokens = Some 50.;
          media = [ ("image", "input", [ ("tokens", 20.) ]) ];
        },
        (200. *. 1. +. 50. *. 5. +. 20. *. 2.) /. 1_000_000. );
      ( "clamps fresh input to zero when media input tokens exceed text input tokens",
        j {|{"text":{"input":{"price":10}},"image":{"input":{"price":2}}}|},
        {
          Ai_core.empty_cost_usage with
          input_tokens = Some 100.;
          media = [ ("image", "input", [ ("tokens", 200.) ]) ];
        },
        200. *. 2. /. 1_000_000. );
    ]
  in
  List.iter
    (fun (name, cost, usage, expected) ->
      check ("cost: " ^ name)
        (approx (Ai_core.estimate_cost cost usage (facts usage)) expected))
    cases;
  (* cost.test.ts: cache write lifetime (HTTP harness case; pure part:
     a 1h cacheTTL fact prices writes at the 1h write price) *)
  let cost =
    j {|{"text":{"input":{"price":3,"cache":{"read":0.3,"write":{"5m":3.75,"1h":6}}},"output":{"price":15}}}|}
  in
  let usage =
    {
      Ai_core.empty_cost_usage with
      input_tokens = Some 0.;
      cache_write_input_tokens = Some 1_000_000.;
      output_tokens = Some 0.;
    }
  in
  check "cost: 1h cache write lifetime"
    (approx
       (Ai_core.estimate_cost cost usage
          [ ("cacheTTL", Ai_core.Fact_string "1h") ])
       6.)

(* partial-json.test.ts: 8 cases *)
let () =
  let parse = Ai_core.parse_partial in
  check "partial: parses complete JSON"
    (Json.equal
       (parse {|{"key":"value","items":[1,true,null]}|})
       (j {|{"key":"value","items":[1,true,null]}|}));
  check "partial: __proto__ own key"
    (match parse {|{"__proto__":{"safe":true}}|} with
     | Json.Object fields -> List.mem_assoc "__proto__" fields
     | _ -> false);
  check "partial: parses partial strings"
    (parse {|"hello|} = Json.String "hello"
    && parse "\"hello \\u12" = Json.String "hello ");
  check "partial: disallowed partial string throws PartialJSON"
    (try
       ignore (parse ~allow:(lnot Ai_core.Allow.str) {|"hello|});
       false
     with Ai_core.Partial_json _ -> true);
  check "partial: repairs invalid escapes and raw control characters"
    (Json.equal
       (parse "{\"path\":\"A\\H\",\"text\":\"first\tsecond\"}")
       (Json.Object
          [
            ("path", Json.String "A\\H");
            ("text", Json.String "first\tsecond");
          ]));
  check "partial: preserves prototype keys in partial objects"
    (Json.equal
       (parse {|{"__proto__":{"safe":true}|})
       (j {|{"__proto__":{"safe":true}}|}));
  check "partial: controls partial collection values independently"
    (parse ~allow:Ai_core.Allow.arr {|["|} = Json.Array []
    && parse ~allow:(Ai_core.Allow.arr lor Ai_core.Allow.str) {|["|}
       = Json.Array [ Json.String "" ]
    && parse ~allow:Ai_core.Allow.obj {|{"key":"|} = Json.Object []
    && parse ~allow:(Ai_core.Allow.obj lor Ai_core.Allow.str) {|{"key":"|}
       = Json.Object [ ("key", Json.String "") ]);
  check "partial: parses partial literals and numbers"
    (parse ~allow:Ai_core.Allow.null "nu" = Json.Null
    && parse ~allow:Ai_core.Allow.bool "tr" = Json.Bool true
    && parse ~allow:Ai_core.Allow.bool "fa" = Json.Bool false
    && parse ~allow:Ai_core.Allow.num "1e" = Json.Number "1");
  check "partial: distinguishes disallowed partial from malformed"
    ((try
        ignore (parse ~allow:Ai_core.Allow.str "[");
        false
      with Ai_core.Partial_json _ -> true)
    && try
         ignore (parse ~allow:(lnot Ai_core.Allow.null) "n");
         false
       with Ai_core.Malformed_json _ -> true);
  check "partial: rejects empty input"
    (try
       ignore (parse "  ");
       false
     with Failure msg ->
       let rec contains i =
         i + 8 <= String.length msg
         && (String.sub msg i 8 = "is empty" || contains (i + 1))
       in
       contains 0)

(* sanitize.test.ts: 2 cases (lone surrogates as CESU-8 bytes) *)
let () =
  let lone_high = "\xed\xa0\x80" (* U+D800 *)
  and lone_low = "\xed\xb0\x80" (* U+DC00 *)
  and replacement = "\xef\xbf\xbd" (* U+FFFD *)
  and grin = "\xf0\x9f\x98\x80" (* U+1F600 *) in
  let input =
    Json.Object
      [
        ("system", Json.String ("system " ^ lone_high));
        ( "messages",
          Json.Array
            [
              Json.String ("user " ^ lone_low ^ " " ^ grin);
              Json.Object
                [ ("q" ^ lone_high, Json.String ("input " ^ lone_low)) ];
              Json.Array [ Json.String ("result " ^ lone_high); Json.String "valid" ];
            ] );
      ]
  in
  let expected =
    Json.Object
      [
        ("system", Json.String ("system " ^ replacement));
        ( "messages",
          Json.Array
            [
              Json.String ("user " ^ replacement ^ " " ^ grin);
              Json.Object
                [ ("q" ^ replacement, Json.String ("input " ^ replacement)) ];
              Json.Array
                [ Json.String ("result " ^ replacement); Json.String "valid" ];
            ] );
      ]
  in
  check "sanitize: replaces lone surrogates in nested text, keys, output"
    (Json.equal (Ai_core.sanitize_json input) expected);
  check "sanitize: keeps clean values equal"
    (Ai_core.sanitize_surrogates ("hello " ^ grin) = "hello " ^ grin
    && Json.equal
         (Ai_core.sanitize_json (j {|{"a":[1,"b"]}|}))
         (j {|{"a":[1,"b"]}|}));
  (* a valid surrogate pair collapses to the astral character *)
  check "sanitize: valid pair becomes astral"
    (Ai_core.sanitize_surrogates ("\xed\xa0\xbd\xed\xb8\x80") = grin)

(* endpoint.test.ts: 4 cases (poll-duration half is generation.ts) *)
let () =
  check "endpoint: appends a static path to the model's baseURL"
    (Ai_core.endpoint_render ~base_url:"https://api.example.test/v1/"
       ~path:"/chat" ()
     = Ok "https://api.example.test/v1/chat");
  check "endpoint: query params are appended to the rendered URL"
    (Ai_core.endpoint_render ~base_url:"https://custom.example.test/root/"
       ~path:"/chat?alt=sse"
       ~query:[ ("api-version", [ "2026-01-01" ]); ("alt", [ "json" ]) ]
       ()
     = Ok "https://custom.example.test/root/chat?alt=json&api-version=2026-01-01");
  let model_id = "us.amazon.nova-micro-v1:0" in
  check "endpoint: path may be a function of the validated body"
    (Ai_core.endpoint_render
       ~base_url:"https://bedrock-runtime.us-east-1.amazonaws.com"
       ~path:
         ("/model/" ^ Ai_core.encode_uri_component model_id
        ^ "/converse-stream")
       ()
     = Ok
         "https://bedrock-runtime.us-east-1.amazonaws.com/model/us.amazon.nova-micro-v1%3A0/converse-stream");
  check "endpoint: bad base URL fails as an invalid request"
    (match
       Ai_core.endpoint_render ~base_url:"api.example.test/v1" ~path:"/chat"
         ()
     with
     | Error msg ->
         String.length msg > 15 && String.sub msg 0 15 = "InvalidRequest:"
     | Ok _ -> false)

(* schema.test.ts: ToolResultValue + AI.Usage pure cases *)
let () =
  let guard_cases =
    [
      (j {|{"type":"json","value":{"ok":true}}|}, true);
      (j {|{"type":"text","value":"done"}|}, true);
      (j {|{"type":"error","value":"failed"}|}, true);
      (j {|{"type":"content","value":[{"type":"text","text":"done"}]}|}, true);
      (j {|{"type":"content","value":[{"type":"text"}]}|}, false);
      (j {|{"type":"content","value":"done"}|}, false);
      (j {|{"type":"json"}|}, false);
      (j {|{"type":"unknown","value":"done"}|}, false);
      (j {|{"type":"json","value":{"ok":true},"metadata":{"source":"tool"}}|}, true);
      ( j
          {|{"type":"content","value":[{"type":"file","uri":"https://example.test/result.txt","mime":"text/plain","checksum":"abc"}],"metadata":{"source":"tool"}}|},
        true );
    ]
  in
  List.iteri
    (fun i (value, expected) ->
      check
        (Printf.sprintf "schema: ToolResultValue guard %d" i)
        (Ai_core.is_tool_result_value value = expected))
    guard_cases;
  check "schema: defaults strings to text and non-strings to json"
    (Json.equal
       (Ai_core.tool_result_value (Json.String "22C and clear"))
       (j {|{"type":"text","value":"22C and clear"}|})
    && Json.equal
         (Ai_core.tool_result_value (j {|{"temperature":22}|}))
         (j {|{"type":"json","value":{"temperature":22}}|})
    && Json.equal
         (Ai_core.tool_result_value (Json.Number "42"))
         (j {|{"type":"json","value":42}|})
    && Json.equal (Ai_core.tool_result_value Json.Null)
         (j {|{"type":"json","value":null}|})
    && Json.equal
         (Ai_core.tool_result_value ~result_type:"json"
            (Json.String "22C and clear"))
         (j {|{"type":"json","value":"22C and clear"}|}));
  check "schema: subtractTokens clamps to zero"
    (Ai_core.subtract_tokens (Some 5.) (Some 3.) = Some 2.
    && Ai_core.subtract_tokens (Some 5.) (Some 10.) = Some 0.
    && Ai_core.subtract_tokens (Some 5.) None = Some 5.
    && Ai_core.subtract_tokens None (Some 3.) = None
    && Ai_core.subtract_tokens None None = None);
  check "schema: sumTokens undefined only when every input is undefined"
    (Ai_core.sum_tokens [ Some 1.; Some 2.; Some 3. ] = Some 6.
    && Ai_core.sum_tokens [ Some 1.; None; Some 3. ] = Some 4.
    && Ai_core.sum_tokens [ None; None; None ] = None
    && Ai_core.sum_tokens [] = None);
  check "schema: visibleOutputTokens clamps reasoning > output to zero"
    (Ai_core.visible_output_tokens
       {
         Turn.empty_usage with
         outputTokens = Some 10.;
         reasoningTokens = Some 50.;
       }
     = 0.)

(* tool-history.test.ts: 8 cases *)
let () =
  let open Ai_core in
  let call ?(provider_executed = false) id name =
    History_tool_call { id; name; namespace = None; provider_executed }
  in
  let result ?(provider_executed = false) ?namespace id name value =
    History_tool_result
      { id; name; namespace; provider_executed; result = value }
  in
  let text_result id name value =
    result id name (tool_result_value ~result_type:"text" (Json.String value))
  in
  let missing id =
    result id id
      (tool_result_value ~result_type:"error"
         (Json.String "Tool result missing"))
  in
  let msg role content = { role; content } in
  (* fills missing local results before the next step *)
  let normalized =
    normalize_tool_history
      [
        msg "assistant" [ call "first" "first"; call "second" "second" ];
        msg "tool" [ text_result "first" "wrong" "done" ];
        msg "user" [ History_text "Continue." ];
        msg "assistant" [ call "trailing" "trailing" ];
      ]
  in
  check "tool-history: fills missing local results before the next step"
    (List.map (fun m -> m.role) normalized
     = [ "assistant"; "tool"; "tool"; "user"; "assistant"; "tool" ]
    && (match List.nth normalized 1 with
        | { content = [ History_tool_result r ]; _ } ->
            r.id = "first" && r.name = "first"
        | _ -> false)
    && (List.nth normalized 2).content = [ missing "second" ]
    && (List.nth normalized 5).content = [ missing "trailing" ]);
  (* fills missing results for trailing calls without replacing available *)
  let hosted =
    call ~provider_executed:true "hosted" "web_search"
  in
  check "tool-history: trailing calls, hosted untouched"
    (normalize_tool_history
       [
         msg "assistant" [ call "answered" "answered"; call "unanswered" "unanswered" ];
         msg "tool" [ text_result "answered" "answered" "done" ];
       ]
     = [
         msg "assistant"
           [ call "answered" "answered"; call "unanswered" "unanswered" ];
         msg "tool" [ text_result "answered" "answered" "done" ];
         msg "tool" [ missing "unanswered" ];
       ]
    && normalize_tool_history [ msg "assistant" [ hosted ] ]
       = [ msg "assistant" [ hosted ] ]);
  (* normalizes empty results without changing whitespace or media *)
  let media =
    j {|{"type":"file","uri":"data:image/png;base64,AQID","mime":"image/png"}|}
  in
  let ids = [ "text"; "content"; "error"; "undefined"; "mixed"; "whitespace" ] in
  let normalized =
    normalize_tool_history
      (msg "assistant" (List.map (fun id -> call id id) ids)
       :: [
            msg "tool" [ text_result "text" "text" "" ];
            msg "tool"
              [
                result "content" "content"
                  (tool_result_value ~result_type:"content" (Json.Array []));
              ];
            msg "tool"
              [
                result "error" "error"
                  (tool_result_value ~result_type:"error" (Json.String ""));
              ];
            msg "tool"
              [
                result "undefined" "undefined"
                  (Json.Object [ ("type", Json.String "json") ]);
              ];
            msg "tool"
              [
                result "mixed" "mixed"
                  (tool_result_value ~result_type:"content"
                     (Json.Array
                        [ j {|{"type":"text","text":""}|}; media ]));
              ];
            msg "tool" [ text_result "whitespace" "whitespace" "   " ];
          ])
  in
  let results =
    List.map
      (fun (m : Ai_core.history_message) -> match m.content with [ History_tool_result r ] -> r.result | _ -> Json.Null)
      (List.tl normalized)
  in
  check "tool-history: normalizes empty results"
    (results
     = [
         tool_result_value ~result_type:"text" (Json.String "(no tool output)");
         tool_result_value ~result_type:"text" (Json.String "(no tool output)");
         tool_result_value ~result_type:"error" (Json.String "(no tool output)");
         tool_result_value ~result_type:"text" (Json.String "(no tool output)");
         tool_result_value ~result_type:"content" (Json.Array [ media ]);
         tool_result_value ~result_type:"text" (Json.String "   ");
       ]);
  (* leaves unmatched and provider-executed history unchanged *)
  let hosted_result =
    result ~provider_executed:true "hosted" "web_search"
      (tool_result_value ~result_type:"text" (Json.String ""))
  in
  let orphan = msg "tool" [ text_result "orphan" "orphan" "ignored" ] in
  let hosted_msg = msg "assistant" [ hosted; hosted_result ] in
  check "tool-history: unmatched and provider-executed unchanged"
    (normalize_tool_history [ orphan; hosted_msg ] = [ orphan; hosted_msg ]);
  (* uses a matching call as the complete tool identity *)
  let normalized =
    normalize_tool_history
      [
        msg "assistant" [ call "call_1" "lookup" ];
        msg "tool"
          [
            result ~namespace:"stale" "call_1" "wrong"
              (tool_result_value (Json.String "done"));
          ];
      ]
  in
  check "tool-history: matching call is the complete identity"
    (match (List.nth normalized 1).content with
     | [ History_tool_result r ] -> r.name = "lookup" && r.namespace = None
     | _ -> false);
  (* moves system updates after the results of pending calls *)
  let calls = msg "assistant" [ call "first" "first"; call "second" "second" ] in
  let first = msg "tool" [ text_result "first" "first" "one" ] in
  let second = msg "tool" [ text_result "second" "second" "two" ] in
  let update = msg "system" [ History_text "First update." ] in
  let later = msg "system" [ History_text "Second update." ] in
  let user = msg "user" [ History_text "Continue." ] in
  check "tool-history: system updates move after pending results"
    (normalize_tool_history [ calls; first; update; later; second; user ]
     = [ calls; first; second; update; later; user ]
    && normalize_tool_history
         [ msg "assistant" [ call "first" "first" ]; update; user ]
       = [
           msg "assistant" [ call "first" "first" ];
           msg "tool" [ missing "first" ];
           update;
           user;
         ]
    && normalize_tool_history
         [ msg "assistant" [ call "first" "first" ]; update ]
       = [
           msg "assistant" [ call "first" "first" ];
           msg "tool" [ missing "first" ];
           update;
         ]);
  (* moves effort updates after the results of pending calls;
     Message.effort has role system *)
  let effort = msg "system" [ History_text "effort:low" ] in
  check "tool-history: effort updates move after pending results"
    (normalize_tool_history
       [ msg "assistant" [ call "first" "first" ]; effort; first ]
     = [ msg "assistant" [ call "first" "first" ]; first; effort ]);
  (* keeps system updates in place when no call is pending *)
  let input =
    [
      msg "user" [ History_text "Start." ];
      update;
      msg "assistant" [ call "first" "first" ];
      first;
      update;
      user;
    ]
  in
  check "tool-history: system updates stay when nothing pending"
    (normalize_tool_history input = input)

(* response.test.ts: ResponseFold, 16 cases *)
let () =
  let open Ai_core in
  let finish ?usage ?raw reason =
    Turn.Finish
      {
        finish =
          {
            Turn.reason = Turn.finish_reason_of_string reason;
            detail = None;
            raw;
          };
        usage;
        native = None;
      }
  in
  let fold events = List.fold_left fold_reduce (fold_empty ()) events in
  let complete events = fold_complete (fold events) in
  (* assembles interleaved reasoning and text with end metadata *)
  let events =
    [
      Turn.Reasoning_start { id = "r1"; native = None };
      Turn.Reasoning_delta { id = "r1"; text = "I should "; native = None };
      Turn.Text_start { id = "t1"; native = None };
      Turn.Reasoning_delta { id = "r1"; text = "compare..."; native = None };
      Turn.Reasoning_end
        {
          id = "r1";
          text = None;
          native =
            Some
              [
                ( "anthropic",
                  Message.Object [ ("signature", Message.String "sig") ] );
              ];
        };
      Turn.Text_delta { id = "t1"; text = "Answer"; native = None };
      Turn.Text_end { id = "t1"; text = None; native = None };
      finish ~usage:{ Turn.empty_usage with outputTokens = Some 5. } "stop";
    ]
  in
  (match complete events with
   | Some response ->
       check "response: interleaved reasoning and text"
         (response.finish.Turn.reason = Turn.Stop
         && Option.map (fun u -> u.Turn.outputTokens) response.usage
            = Some (Some 5.)
         && List.map Turn.event_type response.events
            = [
                "reasoning-start";
                "reasoning-delta";
                "text-start";
                "reasoning-delta";
                "reasoning-end";
                "text-delta";
                "text-end";
                "finish";
              ]
         && (match response.content with
             | [
                 Fold_reasoning r;
                 Fold_text t;
               ] ->
                 r.text = "I should compare..."
                 && r.native
                    = Some
                        [
                          ( "anthropic",
                            Message.Object
                              [ ("signature", Message.String "sig") ] );
                        ]
                 && t.text = "Answer"
             | _ -> false))
   | None -> check "response: interleaved reasoning and text" false);
  (* preserves partial content without completing a failed stream *)
  let state =
    fold
      [
        Turn.Text_start { id = "t1"; native = None };
        Turn.Text_delta { id = "t1"; text = "partial"; native = None };
      ]
  in
  check "response: partial content, no complete"
    (fold_complete state = None
    && fold_content state
       = [ Fold_text { text = "partial"; native = None } ]);
  (* does not complete ended content without a terminal finish *)
  let state =
    fold
      [
        Turn.Text_start { id = "t1"; native = None };
        Turn.Text_delta { id = "t1"; text = "partial"; native = None };
        Turn.Text_end { id = "t1"; text = None; native = None };
      ]
  in
  check "response: ended content without finish does not complete"
    (fold_complete state = None
    && fold_content state
       = [ Fold_text { text = "partial"; native = None } ]);
  (* assembles a long text stream *)
  let deltas =
    List.init 50_000 (fun i ->
        Turn.Text_delta
          { id = "t1"; text = string_of_int (i mod 10); native = None })
  in
  (match
     complete
       (Turn.Text_start { id = "t1"; native = None }
        :: deltas @ [ finish "stop" ])
   with
   | Some response ->
       check "response: long text stream"
         (List.length response.events = 50_002
         && response.text
            = String.concat "" (List.init 5_000 (fun _ -> "0123456789")))
   | None -> check "response: long text stream" false);
  (* completes a step without reading partial tool-input deltas:
     the fold never materializes pending tool input as content *)
  (match
     complete
       [
         Turn.Tool_input_start
           {
             id = "call-1";
             name = "write";
             namespace = None;
             providerExecuted = None;
             native = None;
           };
         Turn.Tool_input_delta
           { id = "call-1"; name = "write"; namespace = None; text = "{\"path\":" };
         Turn.Tool_call
           {
             id = "call-1";
             name = "write";
             namespace = None;
             input =
               Message.Object [ ("path", Message.String "a.txt") ];
             providerExecuted = None;
             native = None;
           };
         finish "tool-calls";
       ]
   with
   | Some response ->
       check "response: step completes, tool call only from completed event"
         (List.length response.events = 4
         && List.length (fold_tool_calls (fold response.events)) = 1)
   | None -> check "response: step completes" false);
  (* keeps completed responses independent of later folding *)
  let state =
    fold
      [
        Turn.Text_start { id = "t1"; native = None };
        Turn.Text_delta { id = "t1"; text = "a"; native = None };
        finish "stop";
      ]
  in
  let response = fold_complete state in
  let partial = fold_partial state in
  ignore
    (fold_reduce state
       (Turn.Text_delta { id = "t1"; text = "b"; native = None }));
  check "response: completed response independent of later folding"
    (Option.map (fun r -> r.content) response
     = Some [ Fold_text { text = "a"; native = None } ]
    && partial = "a"
    && fold_empty () != fold_empty ());
  (* terminal usage wins; prior usage kept when finish omits it *)
  let step_finish =
    Turn.Step_finish
      {
        index = 0;
        finish =
          { Turn.reason = Turn.Stop; detail = None; raw = None };
        usage = Some { Turn.empty_usage with inputTokens = Some 3. };
        native = None;
      }
  in
  check "response: usage selection"
    ((match
        complete
          [
            step_finish;
            finish ~usage:{ Turn.empty_usage with outputTokens = Some 2. }
              "stop";
          ]
      with
      | Some r ->
          Option.map (fun u -> u.Turn.outputTokens) r.usage = Some (Some 2.)
      | None -> false)
    && match complete [ step_finish; finish "stop" ] with
       | Some r ->
           Option.map (fun u -> u.Turn.inputTokens) r.usage = Some (Some 3.)
       | None -> false);
  (* preserves the raw finish reason *)
  check "response: raw finish reason"
    (match complete [ finish ~raw:"provider_limit" "unknown" ] with
     | Some r ->
         r.finish.Turn.reason = Turn.Unknown
         && r.finish.Turn.raw = Some "provider_limit"
     | None -> false);
  (* tool-call content only after the completed tool call event *)
  let start =
    [
      Turn.Tool_input_start
        {
          id = "call_1";
          name = "lookup";
          namespace = None;
          providerExecuted = None;
          native = None;
        };
      Turn.Tool_input_delta
        { id = "call_1"; name = "lookup"; namespace = None; text = "{\"query\"" };
    ]
  in
  let pending = fold start in
  check "response: pending tool input is not content"
    (fold_content pending = [] && fold_partial pending = "");
  (match
     complete
       (start
       @ [
           Turn.Tool_input_delta
             {
               id = "call_1";
               name = "lookup";
               namespace = None;
               text = ":\"weather\"}";
             };
           Turn.Tool_input_end
             { id = "call_1"; name = "lookup"; namespace = None; native = None };
           Turn.Tool_call
             {
               id = "call_1";
               name = "lookup";
               namespace = None;
               input =
                 Message.Object [ ("query", Message.String "weather") ];
               providerExecuted = None;
               native = None;
             };
           finish "tool-calls";
         ])
   with
   | Some response ->
       check "response: completed tool call content"
         (match response.content with
          | [ Fold_tool_call call ] ->
              call.id = "call_1" && call.name = "lookup"
              && call.input
                 = Message.Object [ ("query", Message.String "weather") ]
          | _ -> false)
   | None -> check "response: completed tool call content" false);
  (* authoritative text-end / reasoning-end values *)
  check "response: text-end value replaces deltas"
    (match
       complete
         [
           Turn.Text_start { id = "t1"; native = None };
           Turn.Text_delta { id = "t1"; text = "Hel"; native = None };
           Turn.Text_end { id = "t1"; text = Some "Hello!"; native = None };
           finish "stop";
         ]
     with
     | Some r ->
         r.content = [ Fold_text { text = "Hello!"; native = None } ]
         && r.text = "Hello!"
     | None -> false);
  check "response: text-end without value keeps joined deltas"
    (match
       complete
         [
           Turn.Text_start { id = "t1"; native = None };
           Turn.Text_delta { id = "t1"; text = "Hel"; native = None };
           Turn.Text_delta { id = "t1"; text = "lo"; native = None };
           Turn.Text_end { id = "t1"; text = None; native = None };
           finish "stop";
         ]
     with
     | Some r -> r.text = "Hello"
     | None -> false);
  check "response: reasoning-end replaces only its fragment"
    (match
       complete
         [
           Turn.Reasoning_start { id = "r1:0"; native = None };
           Turn.Reasoning_delta
             { id = "r1:0"; text = "First summ"; native = None };
           Turn.Reasoning_end
             { id = "r1:0"; text = Some "First summary."; native = None };
           Turn.Reasoning_start { id = "r1:1"; native = None };
           Turn.Reasoning_delta
             { id = "r1:1"; text = "Second summary."; native = None };
           Turn.Reasoning_end { id = "r1:1"; text = None; native = None };
           finish "stop";
         ]
     with
     | Some r ->
         r.content
         = [
             Fold_reasoning { text = "First summary."; native = None };
             Fold_reasoning { text = "Second summary."; native = None };
           ]
         && r.reasoning = "First summary.Second summary."
     | None -> false);
  check "response: end value recovers fragment with no deltas"
    (match
       complete
         [
           Turn.Text_start { id = "t1"; native = None };
           Turn.Text_end { id = "t1"; text = Some "Hello!"; native = None };
           finish "stop";
         ]
     with
     | Some r -> r.text = "Hello!"
     | None -> false);
  (* message helpers read the same text/reasoning/tool calls *)
  (match
     complete
       [
         Turn.Reasoning_delta { id = "r1"; text = "Think"; native = None };
         Turn.Reasoning_end
           { id = "r1"; text = Some "Thought."; native = None };
         Turn.Text_delta { id = "t1"; text = "Hel"; native = None };
         Turn.Text_end { id = "t1"; text = Some "Hello"; native = None };
         Turn.Text_end { id = "t2"; text = Some " there"; native = None };
         Turn.Tool_call
           {
             id = "call_1";
             name = "lookup";
             namespace = None;
             input = Message.Object [ ("query", Message.String "weather") ];
             providerExecuted = None;
             native = None;
           };
         Turn.Tool_call
           {
             id = "call_2";
             name = "web_search";
             namespace = None;
             input = Message.Object [];
             providerExecuted = Some true;
             native = None;
           };
         Turn.Text_delta { id = "t1"; text = "!"; native = None };
         finish "tool-calls";
       ]
   with
   | Some r ->
       check "response: helpers agree with events"
         (r.text = "Hello! there" && r.reasoning = "Thought."
         && List.length
              (List.filter_map
                 (function Fold_tool_call c -> Some c | _ -> None)
                 r.content)
            = 2)
   | None -> check "response: helpers agree with events" false);
  (* Message.text reads any message role: history text parts *)
  check "response: text reads any role"
    (List.map
       (fun (m : Ai_core.history_message) ->
         List.filter_map
           (function History_text t -> Some t | _ -> None)
           m.content
         |> String.concat "")
       [
         { role = "user"; content = [ History_text "Hi" ] };
         { role = "system"; content = [ History_text "Be brief" ] };
         { role = "assistant"; content = [ History_text "Hello" ] };
       ]
     = [ "Hi"; "Be brief"; "Hello" ]);
  (* clears malformed tool input without appending an executable call *)
  let state =
    fold
      [
        Turn.Tool_input_start
          {
            id = "call_1";
            name = "lookup";
            namespace = None;
            providerExecuted = None;
            native = None;
          };
        Turn.Tool_input_delta
          {
            id = "call_1";
            name = "lookup";
            namespace = None;
            text = "{\"query\":\"partial";
          };
        Turn.Tool_input_error
          {
            id = "call_1";
            name = "lookup";
            namespace = None;
            raw = "{\"query\":\"partial";
          };
      ]
  in
  check "response: malformed tool input cleared, no call appended"
    (List.length state.invalid = 1 && fold_content state = [])

(* Unported from packages/ai/test (non-provider): adapter/api/api-media/
   async-tools/auth/cache-policy/compaction*/compile/decision/effort-updates/
   embedding/error-partial/examples/executor/exports/extraction/generation/
   http-*/image*/job-outcomes/keyless-auth/llm/loop*/media*/openai-freeform/
   partial (done)/promise*/provider*/raw-events/realtime/request-*/
   sanitize (done)/schema (pure part done; sseFraming + AIError parts not)/
   speech/stream-*/testing/tool-choice/tool-runtime/tool-schema-projection/
   tool-standard-schema/tool-stream/tool-updates/transcription/video/
   websocket-* and provider/ + provider-options/ (protocol lines).
   Reasons: Effect/HTTP harness, recorded cassettes, type-level cases,
   or subsystems not yet in lib (generation polling, media jobs,
   websocket pool, extraction, cache policy wiring). *)

let () = print_endline "test_ut_ai_core ok"
