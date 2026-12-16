(* Ported from opencode packages/ai/test (read as text only):
   response.test.ts (ResponseFold, all cases; the getter-read case
   reduces to tool-input deltas carrying no parsed input),
   schema.test.ts pure parts (invalid event type, ToolResultValue,
   Usage token helpers, sseFraming retry/null/keepalive; Effect
   error-class cases not ported), extraction.test.ts (Clairic body
   shaping + typed answer decoding against the mock envelope). *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s

(* ---------- response.test.ts ---------- *)

let finish ?usage reason =
  Turn.Finish
    {
      finish = { reason; detail = None; raw = None };
      usage;
      native = None;
    }

let reduce events =
  List.fold_left Ai_core.fold_reduce (Ai_core.fold_empty ()) events

let response_of events = Ai_core.fold_complete (reduce events)

let content_texts state =
  Ai_core.fold_content state
  |> List.map (function
       | Ai_core.Fold_text t -> ("text", t.text)
       | Ai_core.Fold_reasoning r -> ("reasoning", r.text)
       | Ai_core.Fold_tool_call c -> ("tool-call", c.name)
       | Ai_core.Fold_tool_result r -> ("tool-result", r.name)
       | Ai_core.Fold_compaction c -> ("compaction", c.provider))

let () =
  (* interleaved reasoning and text with end metadata *)
  let native = Some [ ("anthropic", Message.Object [ ("signature", Message.String "sig") ]) ] in
  let events =
    [
      Turn.Reasoning_start { id = "r1"; native = None };
      Turn.Reasoning_delta { id = "r1"; text = "I should "; native = None };
      Turn.Text_start { id = "t1"; native = None };
      Turn.Reasoning_delta { id = "r1"; text = "compare..."; native = None };
      Turn.Reasoning_end { id = "r1"; text = None; native };
      Turn.Text_delta { id = "t1"; text = "Answer"; native = None };
      Turn.Text_end { id = "t1"; text = None; native = None };
      finish ~usage:{ Turn.empty_usage with outputTokens = Some 5. } Turn.Stop;
    ]
  in
  (match response_of events with
   | None -> check "interleaved complete" false
   | Some r ->
       check "interleaved finish" (r.finish.reason = Turn.Stop);
       check "interleaved usage"
         ((Option.get r.usage).outputTokens = Some 5.);
       check "interleaved events kept" (r.events = events);
       check "interleaved event types"
         (List.map Turn.event_type r.events
          = [
              "reasoning-start"; "reasoning-delta"; "text-start";
              "reasoning-delta"; "reasoning-end"; "text-delta"; "text-end";
              "finish";
            ]);
       check "interleaved one finish"
         (List.length
            (List.filter (fun e -> Turn.event_type e = "finish") r.events)
          = 1);
       check "interleaved content"
         (content_texts (reduce events)
          = [ ("reasoning", "I should compare..."); ("text", "Answer") ]);
       check "interleaved native"
         (match r.content with
          | Ai_core.Fold_reasoning reasoning :: _ -> reasoning.native = native
          | _ -> false));
  (* partial content without completing a failed stream *)
  let state =
    reduce
      [
        Turn.Text_start { id = "t1"; native = None };
        Turn.Text_delta { id = "t1"; text = "partial"; native = None };
      ]
  in
  check "partial not complete" (Ai_core.fold_complete state = None);
  check "partial content" (content_texts state = [ ("text", "partial") ]);
  (* ended content without terminal finish *)
  let state =
    reduce
      [
        Turn.Text_start { id = "t1"; native = None };
        Turn.Text_delta { id = "t1"; text = "partial"; native = None };
        Turn.Text_end { id = "t1"; text = None; native = None };
      ]
  in
  check "ended not complete" (Ai_core.fold_complete state = None);
  check "ended content" (content_texts state = [ ("text", "partial") ]);
  (* long text stream *)
  let deltas =
    List.init 50_000 (fun i ->
        Turn.Text_delta
          { id = "t1"; text = string_of_int (i mod 10); native = None })
  in
  (match
     response_of
       (Turn.Text_start { id = "t1"; native = None } :: deltas
       @ [ finish Turn.Stop ])
   with
   | None -> check "long complete" false
   | Some r ->
       check "long events" (List.length r.events = 50_002);
       check "long text"
         (r.text = String.concat "" (List.init 5_000 (fun _ -> "0123456789"))));
  (* tool-input deltas carry no parsed input to read *)
  let delta =
    Turn.Tool_input_delta
      { id = "call-1"; name = "write"; namespace = None; text = "{\"path\":" }
  in
  (match
     response_of
       [
         Turn.Tool_input_start
           {
             id = "call-1";
             name = "write";
             namespace = None;
             providerExecuted = None;
             native = None;
           };
         delta;
         Turn.Tool_call
           {
             id = "call-1";
             name = "write";
             namespace = None;
             input = Message.Object [ ("path", Message.String "a.txt") ];
             providerExecuted = None;
             native = None;
           };
         finish Turn.Tool_calls;
       ]
   with
   | None -> check "tool delta complete" false
   | Some r -> check "tool delta event kept" (List.nth r.events 1 = delta));
  (* completed responses independent of later folding *)
  let state =
    reduce
      [
        Turn.Text_start { id = "t1"; native = None };
        Turn.Text_delta { id = "t1"; text = "a"; native = None };
        finish Turn.Stop;
      ]
  in
  let response = Ai_core.fold_complete state in
  let partial = Ai_core.fold_partial state in
  ignore
    (Ai_core.fold_reduce state
       (Turn.Text_delta { id = "t1"; text = "b"; native = None }));
  check "independent content"
    (match response with
     | Some r -> r.text = "a"
     | None -> false);
  check "independent partial" (partial = "a");
  check "empty states distinct"
    (Ai_core.fold_empty () != Ai_core.fold_empty ());
  (* terminal usage wins; prior usage kept when finish omits it *)
  let step =
    Turn.Step_finish
      {
        index = 0;
        finish = { reason = Turn.Stop; detail = None; raw = None };
        usage = Some { Turn.empty_usage with inputTokens = Some 3. };
        native = None;
      }
  in
  (match
     response_of
       [
         step;
         finish ~usage:{ Turn.empty_usage with outputTokens = Some 2. }
           Turn.Stop;
       ]
   with
   | Some r ->
       check "finish usage" ((Option.get r.usage).outputTokens = Some 2.)
   | None -> check "finish usage complete" false);
  (match response_of [ step; finish Turn.Stop ] with
   | Some r ->
       check "prior usage" ((Option.get r.usage).inputTokens = Some 3.)
   | None -> check "prior usage complete" false);
  (* raw finish reason preserved *)
  (match
     response_of
       [
         Turn.Finish
           {
             finish =
               {
                 reason = Turn.Unknown;
                 detail = None;
                 raw = Some "provider_limit";
               };
             usage = None;
             native = None;
           };
       ]
   with
   | Some r ->
       check "raw finish"
         (r.finish.reason = Turn.Unknown && r.finish.raw = Some "provider_limit")
   | None -> check "raw finish complete" false);
  (* tool-call content only after completed tool call event *)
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
  let pending = reduce start in
  check "pending no content" (Ai_core.fold_content pending = []);
  check "pending partial empty" (Ai_core.fold_partial pending = "");
  (match
     response_of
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
           finish Turn.Tool_calls;
         ])
   with
   | Some r ->
       check "tool call content"
         (match r.content with
          | [ Ai_core.Fold_tool_call c ] ->
              c.id = "call_1" && c.name = "lookup"
              && c.input
                 = Message.Object [ ("query", Message.String "weather") ]
          | _ -> false)
   | None -> check "tool call complete" false);
  (* authoritative text-end replaces deltas *)
  (match
     response_of
       [
         Turn.Text_start { id = "t1"; native = None };
         Turn.Text_delta { id = "t1"; text = "Hel"; native = None };
         Turn.Text_end { id = "t1"; text = Some "Hello!"; native = None };
         finish Turn.Stop;
       ]
   with
   | Some r -> check "text-end authoritative" (r.text = "Hello!")
   | None -> check "text-end complete" false);
  (* text-end without value keeps joined deltas *)
  (match
     response_of
       [
         Turn.Text_start { id = "t1"; native = None };
         Turn.Text_delta { id = "t1"; text = "Hel"; native = None };
         Turn.Text_delta { id = "t1"; text = "lo"; native = None };
         Turn.Text_end { id = "t1"; text = None; native = None };
         finish Turn.Stop;
       ]
   with
   | Some r -> check "text-end joined" (r.text = "Hello")
   | None -> check "text-end joined complete" false);
  (* reasoning-end replaces only its own fragment *)
  (match
     response_of
       [
         Turn.Reasoning_start { id = "r1:0"; native = None };
         Turn.Reasoning_delta { id = "r1:0"; text = "First summ"; native = None };
         Turn.Reasoning_end
           { id = "r1:0"; text = Some "First summary."; native = None };
         Turn.Reasoning_start { id = "r1:1"; native = None };
         Turn.Reasoning_delta
           { id = "r1:1"; text = "Second summary."; native = None };
         Turn.Reasoning_end { id = "r1:1"; text = None; native = None };
         finish Turn.Stop;
       ]
   with
   | Some r ->
       check "reasoning fragments"
         (r.reasoning = "First summary.Second summary.")
   | None -> check "reasoning complete" false);
  (* end value recovers fragment with no deltas *)
  (match
     response_of
       [
         Turn.Text_start { id = "t1"; native = None };
         Turn.Text_end { id = "t1"; text = Some "Hello!"; native = None };
         finish Turn.Stop;
       ]
   with
   | Some r -> check "end recovers" (r.text = "Hello!")
   | None -> check "end recovers complete" false);
  (* message helpers agree with events *)
  (match
     response_of
       [
         Turn.Reasoning_delta { id = "r1"; text = "Think"; native = None };
         Turn.Reasoning_end { id = "r1"; text = Some "Thought."; native = None };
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
         finish Turn.Tool_calls;
       ]
   with
   | Some r ->
       check "helpers text" (r.text = "Hello! there");
       check "helpers reasoning" (r.reasoning = "Thought.");
       check "helpers tool calls"
         (List.map (fun (c : Ai_core.fold_tool_call) -> c.id)
            (Ai_core.fold_tool_calls (reduce r.events))
          = [ "call_1"; "call_2" ])
   | None -> check "helpers complete" false);
  (* malformed tool input cleared without executable call *)
  let state =
    reduce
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
  check "invalid recorded" (List.length state.invalid = 1);
  check "invalid no content" (Ai_core.fold_content state = [])

(* ---------- schema.test.ts (pure parts) ---------- *)

let () =
  check "bogus event rejected"
    (Turn.decode (Message.Object [ ("type", Message.String "bogus") ]) = None);
  (* ToolResultValue canonical guard *)
  let cases =
    [
      ({|{"type":"json","value":{"ok":true}}|}, true);
      ({|{"type":"text","value":"done"}|}, true);
      ({|{"type":"error","value":"failed"}|}, true);
      ({|{"type":"content","value":[{"type":"text","text":"done"}]}|}, true);
      ({|{"type":"content","value":[{"type":"text"}]}|}, false);
      ({|{"type":"content","value":"done"}|}, false);
      ({|{"type":"json"}|}, false);
      ({|{"type":"unknown","value":"done"}|}, false);
      ({|{"type":"json","value":{"ok":true},"metadata":{"source":"tool"}}|}, true);
      ( {|{"type":"content","value":[{"type":"file","uri":"https://example.test/result.txt","mime":"text/plain","checksum":"abc"}],"metadata":{"source":"tool"}}|},
        true );
    ]
  in
  List.iteri
    (fun i (input, expected) ->
      check
        (Printf.sprintf "tool result guard %d" i)
        (Ai_core.is_tool_result_value (j input) = expected))
    cases;
  check "tool result string defaults text"
    (Ai_core.tool_result_value (j {|"22°C and clear"|})
     = j {|{"type":"text","value":"22°C and clear"}|});
  check "tool result object defaults json"
    (Ai_core.tool_result_value (j {|{"temperature":22}|})
     = j {|{"type":"json","value":{"temperature":22}}|});
  check "tool result number defaults json"
    (Ai_core.tool_result_value (j "42") = j {|{"type":"json","value":42}|});
  check "tool result null defaults json"
    (Ai_core.tool_result_value Json.Null = j {|{"type":"json","value":null}|});
  check "tool result override json"
    (Ai_core.tool_result_value ~result_type:"json" (j {|"22°C and clear"|})
     = j {|{"type":"json","value":"22°C and clear"}|});
  (* Usage token helpers *)
  check "subtract" (Ai_core.subtract_tokens (Some 5.) (Some 3.) = Some 2.);
  check "subtract clamp" (Ai_core.subtract_tokens (Some 5.) (Some 10.) = Some 0.);
  check "subtract no part" (Ai_core.subtract_tokens (Some 5.) None = Some 5.);
  check "subtract no total" (Ai_core.subtract_tokens None (Some 3.) = None);
  check "subtract none" (Ai_core.subtract_tokens None None = None);
  check "sum" (Ai_core.sum_tokens [ Some 1.; Some 2.; Some 3. ] = Some 6.);
  check "sum gaps"
    (Ai_core.sum_tokens [ Some 1.; None; Some 3. ] = Some 4.);
  check "sum all none" (Ai_core.sum_tokens [ None; None; None ] = None);
  check "sum empty" (Ai_core.sum_tokens [] = None);
  let visible output reasoning =
    Ai_core.visible_output_tokens
      {
        Turn.empty_usage with
        outputTokens = output;
        reasoningTokens = reasoning;
      }
  in
  check "visible" (visible (Some 10.) (Some 4.) = 6.);
  check "visible no reasoning" (visible (Some 10.) None = 10.);
  check "visible clamp" (visible (Some 4.) (Some 10.) = 0.);
  check "visible empty" (visible None None = 0.);
  (* sseFraming: retry directives ignored, chunk-split safe *)
  let feed_bytes chunks =
    let parser = Stream.create () in
    List.concat_map (Stream.feed parser) chunks @ Stream.finish parser
  in
  let rechunk size s =
    let rec go i acc =
      if i >= String.length s then List.rev acc
      else
        go (i + size)
          (String.sub s i (min size (String.length s - i)) :: acc)
    in
    go 0 []
  in
  check "sse retry ignored"
    (feed_bytes
       (rechunk 1
          "retry: 1000\n\ndata: {\"first\":true}\n\nretry: 2000\n\ndata: \
           {\"second\":true}\n\n")
     = [ "{\"first\":true}"; "{\"second\":true}" ]);
  check "sse retry preserves event data"
    (Stream.parse_all ~events:[ "update" ]
       "event: update\ndata: first\nretry: 1000\ndata: second\n\n"
     = [ "first\nsecond" ]);
  check "sse bare null dropped"
    (Stream.parse_all
       "data: {\"first\":true}\n\ndata: null\n\nevent: update\ndata: \
        null\n\ndata: \"null\"\n\ndata: 0\n\ndata: {\"second\":true}\n\ndata: \
        [DONE]\n\ndata: null\n\n"
     = [ "{\"first\":true}"; "\"null\""; "0"; "{\"second\":true}" ]);
  check "sse keepalive dropped"
    (Stream.parse_all
       "data: {\"first\":true}\n\ndata: : keepalive\n\n: keepalive\n\ndata: : \
        ping\n\ndata: {\"second\":true}\n\n"
     = [ "{\"first\":true}"; ": ping"; "{\"second\":true}" ])

(* ---------- extraction.test.ts ---------- *)

let () =
  let open Ai_core.Extraction in
  let fields =
    [
      ("invoice", j {|{"type":"text","nullThreshold":0.8}|});
      ("total", j {|{"type":"number","decimals":2,"unit":"USD"}|});
      ("due", j {|{"type":"date","instructions":"Issue date plus net days"}|});
      ("contacts", j {|{"type":"list","items":"text"}|});
      ("payDays", j {|{"type":"estimate","min":0,"max":120,"step":1}|});
      ( "sales",
        j {|{"type":"forecast","min":0,"max":500,"horizon":2,"interval":"month"}|} );
    ]
  in
  let input =
    "Invoice INV-7 issued March 2, net 30, total $1,080.00. Contacts: Dana, \
     Priya."
  in
  let request_body =
    body ~model_id:"@cf/cloudflare/clairic" ~input ~fields
      ~reference_date:"2026-01-01"
      ~native:[ ("options", j {|{"include_quantiles":true}|}) ]
      ()
  in
  check "extraction body"
    (request_body
     = j
         {|{"options":{"include_quantiles":true},"model":"@cf/cloudflare/clairic","state":"Invoice INV-7 issued March 2, net 30, total $1,080.00. Contacts: Dana, Priya.","fields":{"invoice":{"type":"text","null_threshold":0.8},"total":{"type":"number","decimals":2,"unit":"USD"},"due":{"type":"date","instructions":"Issue date plus net days"},"contacts":{"type":"list","items":"text"},"payDays":{"type":"estimate","min":0,"max":120,"step":1},"sales":{"type":"forecast","min":0,"max":500,"horizon":2,"interval":"month"}},"reference_date":"2026-01-01"}|});
  check "extraction endpoint"
    (endpoint_path "@cf/cloudflare/clairic" = "/@cf/cloudflare/clairic");
  let envelope =
    j
      {|{"result":{"model":"clairic","answers":{"invoice":{"type":"text","p_null":0.01,"span":[8,13],"guess":"INV-7","confidence":0.99,"value":"INV-7"},"total":{"type":"number","p_null":0.6,"guess":1080,"confidence":0.9,"value":null},"due":{"type":"date","p_null":0,"confidence":1,"value":"2026-04-01"},"contacts":{"type":"list","value":["Dana","Priya"],"spans":[[67,71],[73,78]],"confidence":0.98},"payDays":{"type":"estimate","value":30,"mean":29.5,"median":30,"p10":21,"p90":38,"p_below":0.001,"p_above":0.002,"quantiles":[20,30,40]},"sales":{"type":"forecast","value":[140,148],"median":[141,148],"p10":[130,131],"p90":[151,165],"steps":[{"value":140,"mean":140,"median":141,"p10":130,"p90":151},{"value":148,"mean":148,"median":148,"p10":131,"p90":165}]}},"truncated":false,"usage":{"state_tokens":61,"image_tokens":0,"schema_tokens":472,"input_tokens":655,"output_tokens":0,"passes":3}},"success":true,"errors":[],"messages":[]}|}
  in
  (match decode_response ~fields envelope with
   | Error e -> check ("extraction decode: " ^ e.message) false
   | Ok r ->
       check "extraction answers"
         (Json.Object r.answers
          = j
              {|{"invoice":{"value":"INV-7","guess":"INV-7","nullProbability":0.01,"confidence":0.99,"span":[8,13]},"total":{"value":null,"guess":1080,"nullProbability":0.6,"confidence":0.9},"due":{"value":"2026-04-01","nullProbability":0,"confidence":1},"contacts":{"value":["Dana","Priya"],"spans":[[67,71],[73,78]],"confidence":0.98},"payDays":{"value":30,"mean":29.5,"median":30,"p10":21,"p90":38,"belowProbability":0.001,"aboveProbability":0.002,"quantiles":[20,30,40]},"sales":{"value":[140,148],"steps":[{"value":140,"mean":140,"median":141,"p10":130,"p90":151},{"value":148,"mean":148,"median":148,"p10":131,"p90":165}]}}|});
       check "extraction usage"
         ((Option.get r.usage).inputTokens = Some 655.);
       check "extraction usage native passes"
         (match r.usage_native with
          | Some usage -> Json.find "passes" usage = Some (j "3")
          | None -> false);
       check "extraction native"
         (r.native
          = j
              {|{"cloudflare-workers-ai":{"model":"clairic","truncated":false}}|}));
  (* unknown field types pass through, extra answers dropped *)
  let fields2 =
    [
      ("ship", j {|{"type":"date"}|});
      ("money", j {|{"type":"currency","codes":["EUR"]}|});
    ]
  in
  check "extraction unknown field body"
    (match
       Json.find "fields"
         (body ~model_id:"@cf/cloudflare/clairic"
            ~input:"Ship by May 20 in EUR." ~fields:fields2 ())
     with
     | Some fields_json ->
         Json.find "money" fields_json = Some (j {|{"type":"currency","codes":["EUR"]}|})
     | None -> false);
  (match
     decode_response ~fields:fields2
       (j
          {|{"result":{"model":"clairic","answers":{"ship":{"type":"date","value":"2026-05-20","confidence":0.97,"calendar":"gregorian"},"money":{"type":"currency","value":"EUR","p_null":0},"extra":{"type":"hologram","value":{"x":1}}},"future_flag":true}}|})
   with
   | Error e -> check ("extraction passthrough: " ^ e.message) false
   | Ok r ->
       check "extraction passthrough answers"
         (Json.Object r.answers
          = j
              {|{"ship":{"value":"2026-05-20","confidence":0.97},"money":{"type":"currency","value":"EUR","p_null":0}}|}));
  (* missing answer -> InvalidOutput *)
  (match
     decode_response
       ~fields:[ ("total", j {|{"type":"number"}|}) ]
       (j
          {|{"result":{"model":"clairic","answers":{},"usage":{"input_tokens":1}}}|})
   with
   | Error e -> check "extraction missing tag" (e.tag = "InvalidOutput")
   | Ok _ -> check "extraction missing fails" false);
  (* value mismatch -> InvalidOutput *)
  (match
     decode_response
       ~fields:[ ("total", j {|{"type":"number"}|}) ]
       (j
          {|{"result":{"model":"clairic","answers":{"total":{"type":"number","value":"lots"}}}}|})
   with
   | Error e -> check "extraction mismatch tag" (e.tag = "InvalidOutput")
   | Ok _ -> check "extraction mismatch fails" false);
  (* empty field map -> InvalidRequest before network *)
  (match validate_fields [] with
   | Error e -> check "extraction empty tag" (e.tag = "InvalidRequest")
   | Ok () -> check "extraction empty fails" false);
  check "extraction nonempty ok" (validate_fields fields2 = Ok ());
  print_endline "test_ut_ai3 ok"
