(* Provider_meta differential oracle: mirrors
   provider_meta_harness.sla case for case. Canonical output:
   one [case <id>] header per case, then result lines. JSON is
   printed with Provider_openai.json_to_string (the function
   under test on the SLA side is pm_json_to_string). *)

open Printf

let esc s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if c = '\\' then Buffer.add_string b "\\\\"
      else if c = '\n' then Buffer.add_string b "\\n"
      else if c = '\r' then Buffer.add_string b "\\r"
      else if c = '\t' then Buffer.add_string b "\\t"
      else if n < 32 || n > 126 then Buffer.add_string b (sprintf "\\x%02x" n)
      else Buffer.add_char b c)
    s;
  Buffer.contents b

let opt_str = function None -> "-" | Some s -> "+" ^ esc s
let opt_int = function None -> "-" | Some i -> "+" ^ string_of_int i
let opt_bool = function None -> "-" | Some b -> if b then "+true" else "+false"
let opt_float = function None -> "-" | Some f -> "+" ^ sprintf "%g" f

let show_json j = Provider_openai.json_to_string j

let show_error (e : Provider_openai.error) =
  sprintf
    "error problem=%s message=%s status=%s code=%s retry=%s body=%s cause=%s http=%s"
    (esc e.problem) (esc e.message) (opt_int e.status) (opt_str e.code)
    (opt_int e.retry_after_ms) (opt_str e.body) (opt_str e.cause)
    (match e.http with None -> "none" | Some _ -> "some")

let show_res f =
  try
    match f () with
    | Ok j -> "ok " ^ show_json j
    | Error e -> show_error e
  with
  | Failure msg -> "failure " ^ esc msg
  | Ai_core.Media.Invalid msg -> "failure " ^ esc msg

let show_format = function
  | None -> "-"
  | Some (Ai_freeform.Text field) -> "text(" ^ opt_str field ^ ")"
  | Some (Ai_freeform.Lark { grammar; field }) ->
      "lark(" ^ esc grammar ^ "," ^ opt_str field ^ ")"
  | Some (Ai_freeform.Regex { pattern; field }) ->
      "regex(" ^ esc pattern ^ "," ^ opt_str field ^ ")"

let show_tool (t : Provider_meta.tool) =
  sprintf "tool name=%s desc=%s schema=%s native=%s async=%s freeform=%s"
    (esc t.name) (esc t.description) (show_json t.input_schema)
    (match t.native with None -> "-" | Some j -> "+" ^ show_json j)
    (opt_bool t.async_) (show_format t.freeform)

let show_otool (t : Provider_openai.tool) =
  sprintf "otool name=%s desc=%s schema=%s native=%s async=%s freeform=%s"
    (esc t.name) (esc t.description) (show_json t.input_schema)
    (match t.native with None -> "-" | Some j -> "+" ^ show_json j)
    (opt_bool t.async_) (show_format t.freeform)

let show_native = function
  | None -> "-"
  | Some fields -> "+" ^ show_json (Message.Object fields)

let show_usage (u : Turn.usage) =
  sprintf
    "usage context=%s input=%s output=%s noncached=%s cacheread=%s cachewrite=%s reasoning=%s total=%s cost=%s source=%s"
    (opt_float u.contextTokens) (opt_float u.inputTokens)
    (opt_float u.outputTokens) (opt_float u.nonCachedInputTokens)
    (opt_float u.cacheReadInputTokens) (opt_float u.cacheWriteInputTokens)
    (opt_float u.reasoningTokens) (opt_float u.totalTokens)
    (opt_float u.cost_usd) (opt_str u.cost_source)

let show_finish (f : Turn.finish_details) =
  sprintf "finish reason=%s detail=%s raw=%s"
    (Turn.finish_reason_to_string f.reason) (opt_str f.detail)
    (opt_str f.raw)

let show_event = function
  | Turn.Step_start { index } -> sprintf "step-start index=%d" index
  | Turn.Text_start { id; native } ->
      sprintf "text-start id=%s native=%s" (esc id) (show_native native)
  | Turn.Text_delta { id; text; native } ->
      sprintf "text-delta id=%s text=%s native=%s" (esc id) (esc text)
        (show_native native)
  | Turn.Text_end { id; text; native } ->
      sprintf "text-end id=%s text=%s native=%s" (esc id) (opt_str text)
        (show_native native)
  | Turn.Reasoning_start { id; native } ->
      sprintf "reasoning-start id=%s native=%s" (esc id) (show_native native)
  | Turn.Reasoning_delta { id; text; native } ->
      sprintf "reasoning-delta id=%s text=%s native=%s" (esc id) (esc text)
        (show_native native)
  | Turn.Reasoning_end { id; text; native } ->
      sprintf "reasoning-end id=%s text=%s native=%s" (esc id) (opt_str text)
        (show_native native)
  | Turn.Tool_input_start { id; name; namespace; providerExecuted; native } ->
      sprintf "tool-input-start id=%s name=%s ns=%s pe=%s native=%s" (esc id)
        (esc name) (opt_str namespace) (opt_bool providerExecuted)
        (show_native native)
  | Turn.Tool_input_delta { id; name; namespace; text } ->
      sprintf "tool-input-delta id=%s name=%s ns=%s text=%s" (esc id)
        (esc name) (opt_str namespace) (esc text)
  | Turn.Tool_input_end { id; name; namespace; native } ->
      sprintf "tool-input-end id=%s name=%s ns=%s native=%s" (esc id)
        (esc name) (opt_str namespace) (show_native native)
  | Turn.Tool_input_error { id; name; namespace; raw } ->
      sprintf "tool-input-error id=%s name=%s ns=%s raw=%s" (esc id)
        (esc name) (opt_str namespace) (esc raw)
  | Turn.Tool_call { id; name; namespace; input; providerExecuted; native } ->
      sprintf "tool-call id=%s name=%s ns=%s input=%s pe=%s native=%s"
        (esc id) (esc name) (opt_str namespace) (show_json input)
        (opt_bool providerExecuted) (show_native native)
  | Turn.Tool_result
      { id; name; namespace; result; providerExecuted; native; metadata } ->
      sprintf "tool-result id=%s name=%s ns=%s result=%s pe=%s native=%s metadata=%s"
        (esc id) (esc name) (opt_str namespace) (show_json result)
        (opt_bool providerExecuted) (show_native native)
        (show_native metadata)
  | Turn.Tool_progress { id; metadata } ->
      sprintf "tool-progress id=%s metadata=%s" (esc id)
        (show_json (Message.Object metadata))
  | Turn.Step_finish { index; finish; usage; native } ->
      sprintf "step-finish index=%d %s usage=%s native=%s" index
        (show_finish finish)
        (match usage with None -> "-" | Some u -> "+" ^ show_usage u)
        (show_native native)
  | Turn.Finish { finish; usage; native } ->
      sprintf "finish-event %s usage=%s native=%s" (show_finish finish)
        (match usage with None -> "-" | Some u -> "+" ^ show_usage u)
        (show_native native)
  | Turn.Compaction { provider; id; representation } ->
      sprintf "compaction provider=%s id=%s repr=%s" (esc provider)
        (opt_str id)
        (match representation with
        | Turn.Encrypted s -> "encrypted:" ^ esc s
        | Turn.Summary s -> "summary:" ^ opt_str s)
  | Turn.Raw j -> "raw " ^ show_json j

let print_events events = List.iter (fun e -> print_endline (show_event e)) events

let show_step f =
  try
    match f () with
    | Ok events -> print_events events
    | Error e -> print_endline (show_error e)
  with
  | Failure msg -> print_endline ("failure " ^ esc msg)
  | Ai_core.Media.Invalid msg -> print_endline ("failure " ^ esc msg)

let case id = print_endline ("case " ^ id)

(* --- builders --- *)

let j s =
  match Stream.Json.parse_opt s with
  | Some v -> v
  | None -> failwith ("bad json literal: " ^ s)

let obj = Provider_openai.obj
let str = Provider_openai.str

let schema_weather =
  obj
    [
      ("type", str "object");
      ("properties", obj [ ("city", obj [ ("type", str "string") ]) ]);
      ("required", Message.Array [ str "city" ]);
      ("additionalProperties", Message.Bool false);
    ]

let otool_weather =
  Provider_openai.make_tool ~name:"get_weather" ~description:"Get weather"
    ~input_schema:schema_weather ()

let tool_weather = Provider_meta.function_tool otool_weather

let png_bytes = "\137PNG\r\n\026\n\000\000\000\013IHDR\000\000\000\001"
let jpeg_bytes = "\255\216\255\224\000\016JFIF\000\001\001\000"

module M = Ai_core.Media
module CP = Ai_core.Content_part

let part_text s = CP.Text s

let part_media asset ?filename ?native () =
  CP.Media { asset; filename; native }

let asset_url ?media_type url =
  M.of_source (M.Url { url; media_type; expires_at = None })

let asset_ref ?media_type provider id =
  M.of_source (M.Ref { provider; id; media_type })

let call id name input : Provider_openai.tool_call =
  { id; name; input; native = None }

let call_native id name input native : Provider_openai.tool_call =
  { id; name; input; native = Some native }

let resp_req messages =
  Provider_responses.default_request ~provider:"openai" ~model:"meta-model"
    messages

let chat_req messages =
  Provider_openai.default_request ~provider:"openai" ~model:"meta-model"
    messages

let anth_req messages =
  Provider_anthropic.default_request ~model:"meta-model" messages

let run_meta ?include_raw ?custom_tools payloads =
  let parser = Provider_meta.create_parser ?include_raw ?custom_tools () in
  let stop = ref false in
  List.iter
    (fun payload ->
      if not !stop then
        try
          match Provider_meta.step parser payload with
          | Ok events -> print_events events
          | Error e ->
              print_endline (show_error e);
              stop := true
        with
        | Failure msg ->
            print_endline ("failure " ^ esc msg);
            stop := true
        | Ai_core.Media.Invalid msg ->
            print_endline ("failure " ^ esc msg);
            stop := true)
    payloads

let run_meta_sse ?include_raw ?custom_tools body =
  show_step (fun () -> Provider_meta.parse_sse ?include_raw ?custom_tools body)

let run_anth payloads =
  let parser = Provider_meta.create_messages_parser () in
  let stop = ref false in
  List.iter
    (fun payload ->
      if not !stop then
        try
          match Provider_meta.messages_step parser payload with
          | Ok events -> print_events events
          | Error e ->
              print_endline (show_error e);
              stop := true
        with
        | Failure msg ->
            print_endline ("failure " ^ esc msg);
            stop := true
        | Ai_core.Media.Invalid msg ->
            print_endline ("failure " ^ esc msg);
            stop := true)
    payloads;
  print_endline
    ("finished " ^ if Provider_meta.messages_finished parser then "true" else "false")

let run_anth_sse ?include_raw body =
  show_step (fun () -> Provider_meta.messages_parse_sse ?include_raw body)

(* --- A: constants --- *)

let () =
  case "A01";
  print_endline ("provider_id " ^ esc Provider_meta.provider_id);
  print_endline ("default_base_url " ^ esc Provider_meta.default_base_url);
  print_endline ("env_var " ^ esc Provider_meta.env_var);
  print_endline ("metadata_key " ^ esc Provider_meta.metadata_key);
  print_endline ("responses_adapter " ^ esc Provider_meta.responses_adapter);
  print_endline ("responses_name " ^ esc Provider_meta.responses_name);
  print_endline ("responses_path " ^ esc Provider_meta.responses_path);
  print_endline ("responses_transport " ^ esc Provider_meta.responses_transport);
  print_endline ("messages_adapter " ^ esc Provider_meta.messages_adapter);
  print_endline ("messages_path " ^ esc Provider_meta.messages_path);
  print_endline ("chat_adapter " ^ esc Provider_meta.chat_adapter);
  print_endline ("chat_path " ^ esc Provider_meta.chat_path);
  print_endline ("chat_max_tokens_field " ^ esc Provider_meta.chat_max_tokens_field)

(* --- B: function_tool / openai_tool --- *)

let () =
  case "B01";
  print_endline (show_tool (Provider_meta.function_tool otool_weather));
  case "B02";
  let t =
    Provider_openai.make_tool ~name:"search" ~description:"Search"
      ~input_schema:schema_weather
      ~native:
        (obj
           [
             ("meta", obj [ ("type", str "web_search") ]);
             ("other", Message.Int 1);
           ])
      ()
  in
  print_endline (show_tool (Provider_meta.function_tool t));
  case "B03";
  let t =
    Provider_openai.make_tool ~name:"x" ~description:"X"
      ~input_schema:schema_weather ~native:(str "nope") ()
  in
  print_endline (show_tool (Provider_meta.function_tool t));
  case "B04";
  let t =
    Provider_openai.make_tool ~name:"x" ~description:"X"
      ~input_schema:schema_weather
      ~native:(obj [ ("openai", obj [ ("type", str "web_search") ]) ])
      ()
  in
  print_endline (show_tool (Provider_meta.function_tool t));
  case "B05";
  let t =
    Provider_openai.make_tool ~name:"edit" ~description:"Edit"
      ~input_schema:schema_weather ~async_:true
      ~freeform:(Ai_freeform.Text (Some "input")) ()
  in
  print_endline (show_tool (Provider_meta.function_tool t));
  case "B06";
  let t =
    Provider_openai.make_tool ~name:"patch" ~description:"Patch"
      ~input_schema:schema_weather
      ~freeform:
        (Ai_freeform.Lark { grammar = "start: WORD+"; field = Some "patch" })
      ()
  in
  print_endline (show_tool (Provider_meta.function_tool t));
  case "B07";
  print_endline (show_otool (Provider_meta.openai_tool tool_weather));
  case "B08";
  print_endline (show_json Provider_meta.empty_input_schema)

(* --- C: hosted tool definitions --- *)

let () =
  case "C01";
  print_endline (show_tool (Provider_meta.web_search ()));
  case "C02";
  print_endline
    (show_tool (Provider_meta.web_search ~search_context_size:"high" ()));
  case "C03";
  print_endline
    (show_tool
       (Provider_meta.web_search
          ~user_location:
            {
              Provider_meta.city = Some "San Francisco";
              region = Some "CA";
              country = Some "US";
              timezone = Some "America/Los_Angeles";
            }
          ()));
  case "C04";
  print_endline
    (show_tool
       (Provider_meta.web_search
          ~user_location:
            {
              Provider_meta.city = Some "Berlin";
              region = None;
              country = None;
              timezone = None;
            }
          ()));
  case "C05";
  print_endline (show_tool (Provider_meta.image_generation ()));
  case "C06";
  print_endline
    (show_tool
       (Provider_meta.image_generation ~size:"1024x1024" ~output_format:"png"
          ~reasoning_strength:"high" ~enable_image_search:true
          ~enable_web_search:false ~enable_shell:true ()))

(* --- D: validate_native --- *)

let () =
  let v id native =
    case id;
    print_endline (show_res (fun () -> Provider_meta.validate_native native))
  in
  v "D01" (j {|{"type":"web_search"}|});
  v "D02"
    (j
       {|{"type":"web_search","search_context_size":"low","user_location":{"type":"approximate","city":"SF","region":"CA","country":"US","timezone":"UTC"}}|});
  v "D03" (j {|{"type":"web_search","search_context_size":3}|});
  v "D04"
    (j {|{"type":"web_search","user_location":{"type":"exact","city":"SF"}}|});
  v "D05"
    (j
       {|{"type":"web_search","user_location":{"type":"approximate","city":5}}|});
  v "D06" (j {|{"type":"web_search","user_location":"SF"}|});
  v "D07"
    (j
       {|{"type":"image_generation","size":"512x512","output_format":"jpeg","reasoning_strength":"low","enable_image_search":true,"enable_web_search":false,"enable_shell":true}|});
  v "D08" (j {|{"type":"image_generation","size":512}|});
  v "D09" (j {|{"type":"image_generation","enable_shell":"yes"}|});
  v "D10" (j {|{"type":"code_interpreter"}|});
  v "D11" (j {|{"size":"512x512"}|});
  v "D12" (str "web_search")

(* --- E: lower_responses_tool --- *)

let otool_patch =
  Provider_openai.make_tool ~name:"apply_patch" ~description:"Apply patch"
    ~input_schema:
      (obj
         [
           ("type", str "object");
           ( "properties",
             obj
               [
                 ("patch", obj [ ("type", str "string") ]);
                 ("timeout", obj [ ("type", str "integer") ]);
               ] );
           ("required", Message.Array [ str "patch" ]);
         ])
    ~freeform:
      (Ai_freeform.Lark { grammar = "start: /.+/"; field = Some "patch" })
    ()

let tool_patch = Provider_meta.function_tool otool_patch

let () =
  case "E01";
  print_endline
    (show_res (fun () -> Provider_meta.lower_responses_tool tool_weather));
  case "E02";
  let t =
    Provider_meta.function_tool
      (Provider_openai.make_tool ~name:"slow" ~description:"Slow"
         ~input_schema:schema_weather ~async_:true ())
  in
  print_endline (show_res (fun () -> Provider_meta.lower_responses_tool t));
  case "E03";
  let custom =
    List.assoc_opt "apply_patch"
      (Provider_responses.custom_tools [ otool_patch ] [ "lark" ])
  in
  print_endline
    (show_res (fun () -> Provider_meta.lower_responses_tool ?custom tool_patch));
  case "E04";
  let otool_text =
    Provider_openai.make_tool ~name:"run_code" ~description:"Run"
      ~input_schema:schema_weather
      ~freeform:(Ai_freeform.Text (Some "code")) ()
  in
  let custom =
    List.assoc_opt "run_code"
      (Provider_responses.custom_tools [ otool_text ] [ "text" ])
  in
  print_endline
    (show_res
       (fun () ->
         Provider_meta.lower_responses_tool ?custom
           (Provider_meta.function_tool otool_text)));
  case "E05";
  print_endline
    (show_res
       (fun () ->
         Provider_meta.lower_responses_tool (Provider_meta.web_search ())));
  case "E06";
  let t =
    {
      tool_weather with
      Provider_meta.native = Some (j {|{"type":"image_generation","size":3}|});
    }
  in
  print_endline (show_res (fun () -> Provider_meta.lower_responses_tool t));
  case "E07";
  let t =
    {
      tool_weather with
      Provider_meta.native = Some (j {|{"type":"mystery"}|});
    }
  in
  print_endline (show_res (fun () -> Provider_meta.lower_responses_tool t));
  case "E08";
  print_endline
    (show_res (fun () -> Provider_meta.lower_responses_tool tool_patch))

(* --- F: responses_body --- *)

let resp_body id req tools =
  case id;
  print_endline (show_res (fun () -> Provider_meta.responses_body req tools))

let () =
  resp_body "F01" (resp_req [ Provider_openai.User "hi" ]) [];
  resp_body "F02"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.options =
        {
          Provider_responses.default_options with
          store = Some true;
          include_ = Some [];
        };
    }
    [];
  resp_body "F03"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.options =
        {
          Provider_responses.default_options with
          include_ = Some [ "reasoning.encrypted_content"; "file_search_call.results" ];
        };
    }
    [];
  resp_body "F04"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.hosted_tools = [ j {|{"type":"file_search"}|} ];
    }
    [ tool_weather; Provider_meta.web_search (); Provider_meta.image_generation () ];
  let tc id choice =
    resp_body id
      {
        (resp_req [ Provider_openai.User "hi" ]) with
        Provider_responses.tool_choice = Some choice;
      }
      [ tool_weather ]
  in
  tc "F05" Provider_openai.Auto;
  tc "F06" Provider_openai.None_choice;
  tc "F07" Provider_openai.Required;
  tc "F08" (Provider_openai.Function "get_weather");
  resp_body "F09a"
    {
      (resp_req
         [
           Provider_openai.System "sysmsg";
           Provider_openai.User "hello";
           Provider_openai.Assistant
             {
               text = "answer";
               reasoning = Some "thinking...";
               reasoning_parts = [];
               tool_calls =
                 [ call "call_1" "get_weather" (j {|{"city":"SF"}|}) ];
             };
           Provider_openai.Tool_result { id = "call_1"; content = "sunny" };
           Provider_openai.Effort_update (Some "high");
           Provider_openai.User "again";
           Provider_openai.Effort_update None;
           Provider_openai.User "last";
         ])
      with
      Provider_responses.system = [ "You are helpful."; "Second line" ];
    }
    [ tool_weather ];
  resp_body "F09b"
    (resp_req
       [
         Provider_openai.User_content
           [
             part_text "look";
             part_media
               (asset_url ~media_type:"image/png" "https://x.test/a.png")
               ~native:(j {|{"meta":{"detail":"low"}}|}) ();
             part_media (M.bytes ~media_type:"image/png" png_bytes) ();
             part_media (asset_ref ~media_type:"video/mp4" "meta" "vid_1") ();
             part_media (M.bytes ~media_type:"audio/wav" "RIFF....") ();
             part_media
               (asset_url ~media_type:"application/pdf" "https://x.test/d.pdf")
               ();
             part_media (M.bytes ~media_type:"text/plain" "plain file")
               ~filename:"notes.txt" ();
           ];
       ])
    [];
  resp_body "F09c"
    (resp_req
       [
         Provider_openai.Assistant_content
           [
             part_text "a";
             part_media
               (asset_url ~media_type:"image/png" "https://x.test/b.png")
               ();
             part_text "b";
           ];
         Provider_openai.Assistant_compaction
           {
             provider = "meta";
             id = Some "cmp_1";
             encrypted = Some "enc-data";
             text = None;
           };
       ])
    [];
  resp_body "F10"
    (resp_req
       [
         Provider_openai.Assistant
           {
             text = "done";
             reasoning = None;
             reasoning_parts =
               [
                 ( "part one",
                   Some
                     [
                       ( "meta",
                         j
                           {|{"itemId":"rs_1","reasoningEncryptedContent":"enc1"}|}
                       );
                     ] );
                 ( "",
                   Some
                     [
                       ( "meta",
                         j
                           {|{"itemId":"rs_2","reasoningEncryptedContent":null}|}
                       );
                     ] );
                 ( "kept",
                   Some
                     [
                       ( "meta",
                         j
                           {|{"itemId":"rs_3","reasoningEncryptedContent":null}|}
                       );
                     ] );
                 ( "x",
                   Some
                     [
                       ( "meta",
                         j
                           {|{"itemId":"nounderscore","reasoningEncryptedContent":"e"}|}
                       );
                     ] );
                 ( "y",
                   Some
                     [
                       ( "meta",
                         j
                           {|{"itemId":"_lead","reasoningEncryptedContent":"e"}|}
                       );
                     ] );
                 ( "a",
                   Some
                     [
                       ( "meta",
                         j
                           {|{"itemId":"rs_9","reasoningEncryptedContent":"e1"}|}
                       );
                     ] );
                 ( "b",
                   Some
                     [
                       ( "meta",
                         j
                           {|{"itemId":"rs_9","reasoningEncryptedContent":"e2"}|}
                       );
                     ] );
                 ( "foreign",
                   Some
                     [
                       ( "openai",
                         j
                           {|{"itemId":"rs_10","reasoningEncryptedContent":"e"}|}
                       );
                     ] );
               ];
             tool_calls = [];
           };
       ])
    [];
  resp_body "F11"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.max_output_tokens = Some 100;
      temperature = Some 0.5;
      top_p = Some 0.9;
      presence_penalty = Some 0.1;
      frequency_penalty = Some (-0.2);
      prompt_cache_key = Some "k1";
      reasoning_mode = Some "pro";
      reasoning_context = Some "all_turns";
      context_management = [ Some 50000; None ];
      options =
        {
          Provider_responses.default_options with
          store = Some true;
          metadata = Some [ ("k", "v"); ("a", "b") ];
          safety_identifier = Some "user-1";
          include_obfuscation = Some true;
          top_logprobs = Some 3;
          reasoning_effort = Some "high";
          reasoning_summary = Some "auto";
          text_verbosity = Some "low";
          service_tier = Some "flex";
          truncation = Some "auto";
          allowed_tools = Some ("auto", [ "get_weather" ]);
          max_tool_calls = Some 5;
          parallel_tool_calls = Some false;
        };
    }
    [ tool_weather ];
  resp_body "F12"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.persistent_deadline = Some "2026-01-01T00:00:00Z";
      hosted_items = [ j {|{"type":"clock_call","id":"clk_1"}|} ];
      options =
        {
          Provider_responses.default_options with
          reasoning_effort = Some "high";
        };
    }
    [ tool_weather ];
  resp_body "F13"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.hosted_tools =
        [ j {|{"type":"image_generation","size":"0x10"}|} ];
    }
    [];
  resp_body "F14"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.hosted_tools =
        [ j {|{"type":"video_read","execution":"client"}|} ];
    }
    [];
  resp_body "F15"
    (resp_req
       [
         Provider_openai.Assistant_compaction
           {
             provider = "openai";
             id = Some "cmp_1";
             encrypted = Some "enc";
             text = None;
           };
       ])
    [];
  resp_body "F16"
    (resp_req
       [
         Provider_openai.User_content
           [
             part_media
               (asset_url ~media_type:"image/png" "https://x.test/a.png")
               ~native:(j {|{"meta":{"detail":3}}|}) ();
           ];
       ])
    [];
  resp_body "F18"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.system = [ ""; "a"; "" ];
    }
    [];
  resp_body "F19"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.system = [ "" ];
    }
    [];
  resp_body "F20" (resp_req [ Provider_openai.User "" ]) [];
  resp_body "F21"
    {
      (resp_req
         [
           Provider_openai.Assistant
             {
               text = "";
               reasoning = None;
               reasoning_parts = [];
               tool_calls =
                 [
                   call_native "call_9" "apply_patch"
                     (j {|{"patch":"*** Begin Patch","timeout":5000}|})
                     [ ("meta", j {|{"itemId":"ctc_1","custom":true}|}) ];
                   call "call_10" "apply_patch" (j {|{"patch":"second"}|});
                 ];
             };
         ])
      with
      Provider_responses.freeform_formats = [ "lark" ];
    }
    [ tool_patch ];
  resp_body "F22"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.tool_updates = [ "add" ];
      tool_update_extension = true;
    }
    [ tool_weather ];
  resp_body "F23"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.tool_updates = [ "add" ];
      tool_update_extension = false;
    }
    [ tool_weather ];
  resp_body "F24"
    {
      (resp_req [ Provider_openai.User "hi" ]) with
      Provider_responses.options =
        {
          Provider_responses.default_options with
          allowed_tools = Some ("required", [ "get_weather" ]);
        };
    }
    [ tool_weather ];
  resp_body "F26"
    (resp_req
       [
         Provider_openai.System_update "new rule";
         Provider_openai.User "hi";
       ])
    [];
  resp_body "F27"
    (resp_req
       [
         Provider_openai.Tool_result_content
           {
             id = "call_1";
             content =
               [
                 part_text "see this";
                 part_media
                   (asset_url ~media_type:"image/png" "https://x.test/c.png")
                   ();
               ];
           };
       ])
    []

(* --- G: image replay --- *)

let () =
  case "G01";
  print_endline (show_json (Provider_meta.image_replay_item "img_1"));
  let t id json =
    case id;
    print_endline
      ("is_image " ^ if Provider_meta.is_image_item json then "true" else "false")
  in
  t "G02" (Provider_meta.image_replay_item "img_1");
  t "G03" (j {|{"type":"image_generation_call"}|});
  t "G04" (j {|{"type":"message","id":"m1"}|});
  t "G05" (str "image_generation_call")

(* --- H: lower_messages_tool --- *)

let () =
  let t id tool =
    case id;
    print_endline
      (show_res (fun () -> Provider_meta.lower_messages_tool tool))
  in
  t "H01" tool_weather;
  t "H02" (Provider_meta.web_search ());
  t "H03"
    (Provider_meta.web_search
       ~user_location:
         {
           Provider_meta.city = Some "SF";
           region = None;
           country = Some "US";
           timezone = None;
         }
       ());
  t "H04" (Provider_meta.web_search ~search_context_size:"low" ());
  t "H05" (Provider_meta.image_generation ());
  t "H06"
    {
      tool_weather with
      Provider_meta.native =
        Some (j {|{"type":"web_search","user_location":{"type":"exact"}}|});
    };
  t "H07"
    { tool_weather with Provider_meta.native = Some (j {|{"type":"mystery"}|}) }

(* --- I: messages_body --- *)

let msg_body id ?effort req tools =
  case id;
  print_endline
    (show_res (fun () -> Provider_meta.messages_body ?effort req tools))

let anth_call id name input = call id name input

let () =
  msg_body "I01"
    {
      (anth_req
         [
           Provider_anthropic.User "hi";
           Provider_anthropic.Assistant
             {
               text = "hello";
               thinking = Some "pondering";
               signature = Some "sig1";
               tool_calls = [ anth_call "call_1" "get_weather" (j {|{"city":"SF"}|}) ];
             };
           Provider_anthropic.Tool_result
             { id = "call_1"; content = "sunny"; is_error = false };
           Provider_anthropic.User "thanks";
         ])
      with
      Provider_anthropic.system = [ "Be helpful" ];
    }
    [ tool_weather ];
  msg_body "I02"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.thinking = Some (Provider_anthropic.Enabled 5000);
      max_tokens = Some 4000;
    }
    [];
  msg_body "I03"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.thinking = Some Provider_anthropic.Disabled;
    }
    [];
  msg_body "I04"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.native_thinking =
        Some (j {|{"type":"enabled","budget_tokens":3000,"display":"summarized"}|});
      max_tokens = Some 4000;
    }
    [];
  msg_body "I05" ~effort:"high"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.output_effort = Some "low";
    }
    [];
  msg_body "I06"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.output_effort = Some "medium";
    }
    [];
  let tc id choice =
    msg_body id
      {
        (anth_req [ Provider_anthropic.User "hi" ]) with
        Provider_anthropic.tool_choice = Some choice;
      }
      [ tool_weather ]
  in
  tc "I07" Provider_anthropic.Auto;
  tc "I08" Provider_anthropic.Any;
  tc "I09" Provider_anthropic.None_choice;
  tc "I10" (Provider_anthropic.Tool "get_weather");
  msg_body "I11"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.tool_choice = Some Provider_anthropic.Auto;
    }
    [];
  msg_body "I12"
    {
      (anth_req
         [ Provider_anthropic.User "first"; Provider_anthropic.User "second" ])
      with
      Provider_anthropic.system = [ "sys one"; "sys two" ];
    }
    [ tool_weather ];
  msg_body "I13"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.system = [ "sys" ];
      cache_auto = false;
    }
    [ tool_weather ];
  msg_body "I14"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.system = [ "sys" ];
      cache =
        Some
          (Ai_core.Cache_policy.Object
             { tools = None; system = None; messages = None; ttl = Some "1h" });
    }
    [ tool_weather ];
  msg_body "I15"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.system = [ "sys" ];
      cache = Some Ai_core.Cache_policy.None_policy;
    }
    [ tool_weather ];
  msg_body "I16"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.system = [ "sys" ];
      cache_explicit = Some Ai_core.Cache_policy.No_explicit;
    }
    [ tool_weather ];
  let sysupd model =
    {
      (anth_req
         [
           Provider_anthropic.User "a";
           Provider_anthropic.System_update "new rule";
           Provider_anthropic.User "b";
         ])
      with
      Provider_anthropic.model = model;
    }
  in
  msg_body "I17" (sysupd "claude-opus-4-8") [];
  msg_body "I18" (sysupd "meta-model") [];
  let toolsupd model =
    {
      (anth_req
         [
           Provider_anthropic.User "a";
           Provider_anthropic.Tools_update
             {
               add =
                 [
                   Provider_openai.make_tool ~name:"new_tool"
                     ~description:"New" ~input_schema:schema_weather ();
                 ];
               remove = [ "old_tool" ];
               text = Some "tools changed";
             };
           Provider_anthropic.Assistant
             { text = "ok"; thinking = None; signature = None; tool_calls = [] };
         ])
      with
      Provider_anthropic.model = model;
    }
  in
  msg_body "I19" (toolsupd "claude-opus-4-8") [ tool_weather ];
  msg_body "I20" (toolsupd "meta-model") [ tool_weather ];
  msg_body "I21"
    (anth_req
       [
         Provider_anthropic.Effort_update (Some "high");
         Provider_anthropic.User "x";
       ])
    [];
  msg_body "I22"
    (anth_req
       [ Provider_anthropic.Effort_update None; Provider_anthropic.User "x" ])
    [];
  msg_body "I23"
    (anth_req
       [
         Provider_anthropic.Assistant_hosted
           {
             calls =
               [
                 anth_call "srv_1" "web_search" (j {|{"query":"cats"}|});
               ];
             results =
               [
                 ( "srv_1",
                   "web_search",
                   j
                     {|[{"type":"web_search_result","title":"Cats","url":"https://x.test"}]|}
                 );
               ];
           };
       ])
    [];
  msg_body "I24"
    (anth_req
       [
         Provider_anthropic.Assistant_hosted
           {
             calls = [];
             results = [ ("srv_1", "mystery", j {|{"x":1}|}) ];
           };
       ])
    [];
  msg_body "I25"
    (anth_req
       [
         Provider_anthropic.Assistant_compaction
           { provider = "anthropic"; text = Some "summary text" };
       ])
    [];
  msg_body "I26"
    (anth_req
       [
         Provider_anthropic.Assistant_compaction
           { provider = "meta"; text = Some "summary text" };
       ])
    [];
  let cm id native =
    msg_body id
      {
        (anth_req [ Provider_anthropic.User "hi" ]) with
        Provider_anthropic.native_context_management = Some native;
      }
      []
  in
  cm "I27"
    (j
       {|{"edits":[{"type":"compact_20260112","trigger":{"type":"input_tokens","value":60000},"pauseAfterCompaction":true}]}|});
  cm "I28"
    (j
       {|{"edits":[{"type":"compact_20260112","trigger":{"type":"input_tokens","value":100}}]}|});
  cm "I29" (j {|{"edits":[{"type":"compact_999","trigger":{"type":"input_tokens","value":60000}}]}|});
  msg_body "I30"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.max_tokens = Some 8000;
      temperature = Some 0.3;
      top_p = Some 0.8;
      top_k = Some 40;
      stop_sequences = Some [ "STOP" ];
      metadata = Some (j {|{"user_id":"u1"}|});
      service_tier = Some "standard_only";
      speed = Some "fast";
      container = Some (j {|{"id":"c1"}|});
      inference_geo = Some "us";
      cache_control = Some (j {|{"type":"ephemeral"}|});
      output_format = Some (j {|{"type":"json_schema","schema":{"type":"object"}}|});
      system_updates = Some true;
    }
    [ tool_weather ];
  msg_body "I31"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.model = "claude-sonnet-5-1";
      thinking = Some (Provider_anthropic.Enabled 5000);
    }
    [];
  msg_body "I32"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.model = "claude-opus-5";
      thinking = Some (Provider_anthropic.Enabled 5000);
    }
    [];
  msg_body "I33"
    (anth_req
       [
         Provider_anthropic.Assistant
           {
             text = "";
             thinking = None;
             signature = None;
             tool_calls = [ anth_call "call:1/2" "get_weather" (j {|{}|}) ];
           };
       ])
    [];
  msg_body "I34"
    (anth_req
       [
         Provider_anthropic.Assistant_content
           [
             part_media
               (asset_url ~media_type:"image/png" "https://x.test/a.png")
               ();
           ];
       ])
    [];
  msg_body "I35"
    (anth_req
       [
         Provider_anthropic.User_content
           [ part_media (M.bytes ~media_type:"audio/wav" "RIFF....") () ];
       ])
    [];
  msg_body "I36"
    (anth_req
       [
         Provider_anthropic.User_content
           [
             part_media
               (asset_url ~media_type:"text/plain" "https://x.test/notes.txt")
               ();
           ];
       ])
    [];
  msg_body "I37"
    (anth_req
       [
         Provider_anthropic.User_content
           [
             part_text "docs";
             part_media
               (asset_url ~media_type:"image/png" "https://x.test/a.png")
               ();
             part_media (M.bytes ~media_type:"image/png" png_bytes) ();
             part_media (M.bytes ~media_type:"application/pdf" "%PDF-1.4 fake")
               ();
             part_media (M.bytes ~media_type:"text/plain" "hello doc") ();
             part_media
               (asset_url ~media_type:"video/mp4" "https://x.test/v.mp4")
               ();
           ];
       ])
    [];
  msg_body "I38"
    (anth_req
       [
         Provider_anthropic.Tool_result_content
           {
             id = "call_1";
             content =
               [
                 part_text "see";
                 part_media
                   (asset_url ~media_type:"video/mp4" "https://x.test/v.mp4")
                   ();
                 part_text "after";
               ];
             is_error = false;
           };
         Provider_anthropic.User "next";
       ])
    [];
  msg_body "I39"
    (anth_req
       [
         Provider_anthropic.Tool_result
           { id = "call_1"; content = "failed"; is_error = true };
       ])
    [];
  msg_body "I40"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.system = [ "sys" ];
      cache_manual =
        {
          Ai_core.Cache_policy.empty_manual with
          message_hints = [ ((0, 0), { Ai_core.Cache_policy.ttl = Some "5m" }) ];
        };
    }
    [ tool_weather ];
  msg_body "I41"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.thinking = Some Provider_anthropic.Adaptive;
    }
    [];
  msg_body "I42"
    {
      (anth_req [ Provider_anthropic.User "hi" ]) with
      Provider_anthropic.max_tokens = Some 1000;
    }
    [];
  msg_body "I44"
    (anth_req
       [
         Provider_anthropic.Assistant
           {
             text = "";
             thinking = Some "only thinking";
             signature = None;
             tool_calls = [ anth_call "call_2" "get_weather" (j {|{}|}) ];
           };
       ])
    []

(* --- J: chat_body --- *)

let chat_body id req =
  case id;
  print_endline
    (show_res (fun () -> Ok (Provider_meta.chat_body req)))

let chat_asst text reasoning tool_calls : Provider_openai.message =
  Provider_openai.Assistant
    { text; reasoning; reasoning_parts = []; tool_calls }

let () =
  chat_body "J01"
    (chat_req
       [
         Provider_openai.System "sys";
         Provider_openai.User "hi";
         chat_asst "hello" None [];
       ]);
  chat_body "J02"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.max_tokens = Some 100;
    };
  chat_body "J03"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.base_url = "https://api.openai.com/v1";
      store = Some true;
    };
  chat_body "J04"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.store = Some true;
    };
  chat_body "J05"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.tools = [ otool_weather; otool_patch ];
      freeform_formats = [ "lark" ];
    };
  let tc id choice =
    chat_body id
      {
        (chat_req [ Provider_openai.User "hi" ]) with
        Provider_openai.tools = [ otool_weather ];
        tool_choice = Some choice;
      }
  in
  tc "J06" Provider_openai.Auto;
  tc "J07" Provider_openai.None_choice;
  tc "J08" Provider_openai.Required;
  tc "J09" (Provider_openai.Function "get_weather");
  chat_body "J10"
    (chat_req
       [
         chat_asst "" None [ call "call_1" "get_weather" (j {|{}|}) ];
         Provider_openai.Tool_result { id = "call_1"; content = "sunny" };
       ]);
  chat_body "J11"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.tools = [ otool_weather ];
      tool_choice = Some (Provider_openai.Function "nope");
    };
  chat_body "J12"
    (chat_req
       [
         Provider_openai.User "a";
         Provider_openai.System_update "upd";
         Provider_openai.User "b";
       ]);
  chat_body "J13"
    (chat_req
       [ Provider_openai.System_update "first"; Provider_openai.User "b" ]);
  chat_body "J14"
    (chat_req
       [
         Provider_openai.User_content
           [ part_text "one "; part_text "two" ];
       ]);
  chat_body "J15"
    (chat_req
       [
         Provider_openai.User_content
           [
             part_text "look";
             part_media
               (asset_url ~media_type:"image/png" "https://x.test/a.png")
               ();
             part_media (M.bytes ~media_type:"image/png" png_bytes) ();
             part_media (M.bytes ~media_type:"audio/x-wav" "RIFF....") ();
             part_media (M.bytes ~media_type:"audio/mpeg" "ID3....") ();
             part_media (M.bytes ~media_type:"application/pdf" "%PDF-1.4 fake")
               ~filename:"doc.pdf" ();
             part_media
               (asset_url ~media_type:"video/mp4" "https://x.test/v.mp4")
               ();
           ];
       ]);
  chat_body "J16"
    (chat_req
       [
         Provider_openai.User_content
           [ part_media (asset_ref ~media_type:"video/mp4" "meta" "vid_1") () ];
       ]);
  chat_body "J17"
    (chat_req
       [
         Provider_openai.Assistant_content
           [
             part_media
               (asset_url ~media_type:"image/png" "https://x.test/a.png")
               ();
           ];
       ]);
  chat_body "J18"
    (chat_req
       [ Provider_openai.Effort_update (Some "high"); Provider_openai.User "x" ]);
  chat_body "J19"
    (chat_req
       [
         Provider_openai.Assistant_compaction
           {
             provider = "meta";
             id = Some "cmp_1";
             encrypted = Some "enc";
             text = None;
           };
       ]);
  chat_body "J20"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.temperature = Some 0.5;
      top_p = Some 0.9;
      frequency_penalty = Some 0.1;
      presence_penalty = Some (-0.1);
      seed = Some 42;
      stop = Some [ "END" ];
      reasoning_effort = Some "high";
      stream_usage = false;
      prompt_cache_key = Some "key1";
      service_tier = Some "flex";
      parallel_tool_calls = Some false;
      metadata = Some [ ("k", "v") ];
      safety_identifier = Some "user-1";
      verbosity = Some "low";
    };
  let cache_case id explicit ttl marker_writer =
    chat_body id
      {
        (chat_req
           [ Provider_openai.System "sys"; Provider_openai.User "hi" ])
        with
        Provider_openai.tools = [ otool_weather ];
        cache =
          Some
            (Ai_core.Cache_policy.Object
               { tools = None; system = None; messages = None; ttl });
        cache_explicit = explicit;
        cache_marker_writer = marker_writer;
      }
  in
  cache_case "J21" (Some Ai_core.Cache_policy.Explicit_all) (Some "24h") None;
  cache_case "J22" (Some Ai_core.Cache_policy.No_explicit) (Some "24h") None;
  cache_case "J23" (Some Ai_core.Cache_policy.Explicit_all) (Some "1h") None;
  cache_case "J24" (Some Ai_core.Cache_policy.No_explicit) (Some "1h") (Some true);
  chat_body "J25"
    {
      (chat_req [ Provider_openai.System "sys"; Provider_openai.User "hi" ]) with
      Provider_openai.cache_manual =
        {
          Ai_core.Cache_policy.empty_manual with
          message_hints = [ ((0, 0), { Ai_core.Cache_policy.ttl = Some "5m" }) ];
        };
    };
  chat_body "J26"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.model = "llama-3.3-70b";
      groq = true;
      tools = [ otool_weather ];
    };
  chat_body "J27"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.model = "gpt-oss-120b";
      groq = true;
    };
  chat_body "J28"
    {
      (chat_req [ chat_asst "ans" (Some "deep") [] ]) with
      Provider_openai.groq = true;
      reasoning_format = Some "parsed";
      include_reasoning = Some true;
      user = Some "u1";
    };
  chat_body "J29" (chat_req [ chat_asst "ans" (Some "deep thought") [] ]);
  chat_body "J30"
    (chat_req [ chat_asst "" None [ call "call_1" "get_weather" (j {|{}|}) ] ]);
  chat_body "J31"
    (chat_req
       [
         Provider_openai.Tool_result_content
           {
             id = "call_1";
             content =
               [
                 part_text "see";
                 part_media
                   (asset_url ~media_type:"image/png" "https://x.test/a.png")
                   ();
               ];
           };
       ]);
  chat_body "J32"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.base_url = "https://api.deepseek.com/v1";
      max_tokens = Some 100;
    };
  let custom_replay id native =
    chat_body id
      {
        (chat_req
           [
             chat_asst "" None
               [
                 call_native "call_9" "apply_patch"
                   (j {|{"patch":"*** Begin","timeout":5000}|})
                   native;
               ];
           ])
        with
        Provider_openai.tools = [ otool_patch ];
        freeform_formats = [ "lark" ];
      }
  in
  custom_replay "J33" [];
  custom_replay "J34"
    [ ("meta", j {|{"header":"// @options: { \"timeout\" : 5000 }"}|}) ];
  custom_replay "J35"
    [ ("meta", j {|{"header":"// @options: {\"timeout\":9999}"}|}) ];
  chat_body "J36"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.stop = Some [];
    };
  chat_body "J37"
    {
      (chat_req [ Provider_openai.User "hi" ]) with
      Provider_openai.stream_usage = false;
    }

(* --- K: json_to_string --- *)

let () =
  case "K01";
  let t label v = print_endline (label ^ " " ^ show_json v) in
  t "f1.0" (Message.Float 1.0);
  t "f0.1" (Message.Float 0.1);
  t "f1e20" (Message.Float 1e20);
  t "f-0.0" (Message.Float (-0.0));
  t "f2.5" (Message.Float 2.5);
  t "f1e-7" (Message.Float 1e-7);
  t "f100" (Message.Float 100.0);
  t "f0.0001" (Message.Float 0.0001);
  t "f123456789" (Message.Float 123456789.0);
  t "f1e21" (Message.Float 1e21);
  t "int" (Message.Int (-3));
  t "esc" (str "quote\" back\\ slash\n tab\t ctrl\001 uni\195\169");
  t "nested"
    (j {|{"a":[1,2.5,"x",true,null],"b":{"c":[]}}|});
  t "bool" (Message.Bool true);
  t "null" Message.Null

(* --- L: decode_base64 --- *)

let () =
  case "L01";
  let t label s =
    print_endline
      (label ^ " "
      ^ match Provider_meta.decode_base64 s with
        | None -> "none"
        | Some bytes -> "some:" ^ esc bytes)
  in
  t "hello" "aGVsbG8=";
  t "nopad" "aGVsbG8";
  t "badchar" "aGVs*bG8=";
  t "empty" "";
  t "eq4" "====";
  t "ab" "YWI=";
  t "a" "YQ==";
  t "mid" "Y=Q=";
  t "short" "YQ";
  t "hash" "####"

(* --- M: hosted_result / hosted_events --- *)

let () =
  let t id item =
    case id;
    print_endline
      ("result " ^ show_res (fun () -> Provider_meta.hosted_result item));
    print_endline "events:";
    show_step (fun () -> Provider_meta.hosted_events item)
  in
  t "M01" (j {|{"type":"web_search_call","id":"ws_1","action":{"query":"cats"}}|});
  t "M02"
    (j {|{"type":"web_search_call","id":"ws_1","error":{"code":"x","message":"bad"}}|});
  t "M03" (j {|{"type":"web_search_call","id":"ws_1","error":null,"action":{}}|});
  t "M04" (j {|{"type":"image_generation_call","id":"ig_1","result":"iVBORw0KGgo="}|});
  t "M05"
    (j
       {|{"type":"image_generation_call","id":"ig_1","result":"iVBORw0KGgo=","output_format":"jpeg"}|});
  t "M06" (j {|{"type":"image_generation_call","id":"ig_1","result":"aGVsbG8="}|});
  t "M07" (j {|{"type":"image_generation_call","id":"ig_1","result":""}|});
  t "M08" (j {|{"type":"image_generation_call","id":"ig_1"}|});
  t "M09" (j {|{"type":"image_generation_call","id":"ig_1","result":"aGVsbG8"}|});
  t "M10" (j {|{"type":"image_generation_call","id":"ig_1","result":5}|});
  t "M11"
    (j
       {|{"type":"image_generation_call","id":"ig_1","error":{"code":"e"},"result":"iVBORw0KGgo="}|});
  t "M12" (j {|{"type":"file_search_call","id":"fs_1"}|});
  t "M13" (j {|{"id":"x_1"}|});
  t "M14" (j {|{"type":"web_search_call","action":{"query":"dogs"}}|})

(* --- N: Meta responses parser --- *)

let msg_added id =
  {|{"type":"response.output_item.added","output_index":0,"item":{"type":"message","id":"|}
  ^ id ^ {|","role":"assistant","content":[]}}|}

let msg_done id text annotations =
  {|{"type":"response.output_item.done","output_index":0,"item":{"type":"message","id":"|}
  ^ id ^ {|","role":"assistant","content":[{"type":"output_text","text":"|}
  ^ text ^ {|","annotations":|} ^ annotations ^ {|}]}}|}

let completed output usage =
  {|{"type":"response.completed","response":{"id":"resp_1","output":|} ^ output
  ^ {|,"usage":|} ^ usage ^ {|}}|}

let usage_basic = {|{"input_tokens":10,"output_tokens":5,"total_tokens":15}|}

let () =
  case "N01";
  run_meta
    [
      msg_added "msg_1";
      {|{"type":"response.output_text.delta","item_id":"msg_1","delta":"Hel"}|};
      {|{"type":"response.output_text.delta","item_id":"msg_1","delta":"lo"}|};
      {|{"type":"response.output_text.done","item_id":"msg_1","text":"Hello"}|};
      msg_done "msg_1" "Hello"
        {|[{"type":"url_citation","url":"https://x.test","title":"X"}]|};
      completed
        {|[{"type":"message","id":"msg_1","role":"assistant","content":[{"type":"output_text","text":"Hello","annotations":[]}]}]|}
        usage_basic;
    ];
  case "N02";
  run_meta
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"get_weather","arguments":""}}|};
      {|{"type":"response.function_call_arguments.delta","item_id":"fc_1","delta":"{\"ci"}|};
      {|{"type":"response.function_call_arguments.delta","item_id":"fc_1","delta":"ty\":\"SF\"}"}|};
      {|{"type":"response.function_call_arguments.done","item_id":"fc_1","arguments":"{\"city\":\"SF\"}"}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"get_weather","arguments":"{\"city\":\"SF\"}"}}|};
      completed
        {|[{"type":"function_call","id":"fc_1","call_id":"call_1","name":"get_weather","arguments":"{\"city\":\"SF\"}"}]|}
        usage_basic;
    ];
  case "N03";
  run_meta
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"f","arguments":""}}|};
      {|{"type":"response.function_call_arguments.delta","item_id":"fc_1","delta":"{\"a\":1}"}|};
      {|{"type":"response.function_call_arguments.done","item_id":"fc_1","arguments":"{\"b\":2}"}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"f","arguments":"{\"b\":2}"}}|};
    ];
  case "N04";
  run_meta
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"f","arguments":""}}|};
      {|{"type":"response.function_call_arguments.delta","item_id":"fc_1","delta":"not json"}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"f","arguments":"not json"}}|};
    ];
  case "N05";
  run_meta
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"f","arguments":""}}|};
    ];
  case "N06";
  run_meta
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"f","arguments":"{\"x\":1}"}}|};
    ];
  case "N07";
  run_meta
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"reasoning","id":"rs_1","summary":[]}}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"reasoning","id":"rs_1","summary":[{"type":"summary_text","text":"thought"}]}}|};
      completed
        {|[{"type":"reasoning","id":"rs_2","summary":[{"type":"summary_text","text":"thought"}]},{"type":"function_call","id":"fc_9","call_id":"call_9","name":"f","arguments":"{}"}]|}
        usage_basic;
    ];
  case "N08";
  run_meta [ msg_added "msg_1"; msg_done "msg_1" "hi" "[]"; msg_done "msg_1" "hi" "[]" ];
  case "N09";
  run_meta
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"web_search_call","id":"ws_1","action":{"query":"cats"}}}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"web_search_call","id":"ws_1","action":{"query":"cats"}}}|};
    ];
  case "N10";
  run_meta
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"image_generation_call","id":"ig_1","result":"iVBORw0KGgo="}}|};
    ];
  case "N11";
  run_meta
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"image_generation_call","id":"ig_1","result":"aGVsbG8"}}|};
    ];
  case "N12";
  run_meta
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"reasoning","id":"rs_1","summary":[]}}|};
      {|{"type":"response.reasoning_summary_text.delta","item_id":"rs_1","delta":"th"}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"reasoning","id":"rs_1","summary":[{"type":"summary_text","text":"a"},{"type":"summary_text","text":"b"}]}}|};
    ];
  case "N13";
  run_meta
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"reasoning","id":"rs_1","summary":[],"content":[{"type":"reasoning_text","text":"deep"}]}}|};
    ];
  case "N14";
  run_meta
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"reasoning","id":"rs_1","summary":[{"type":"summary_text","text":"solo"}]}}|};
    ];
  case "N15";
  run_meta
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"reasoning","id":"rs_1","summary":[]}}|};
      {|{"type":"response.output_item.added","output_index":1,"item":{"type":"reasoning","id":"rs_2","summary":[]}}|};
    ];
  case "N16";
  run_meta
    [
      msg_added "msg_1";
      {|{"type":"response.refusal.delta","item_id":"msg_1","delta":"I can't"}|};
      {|{"type":"response.refusal.done","item_id":"msg_1","refusal":"I can't"}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"message","id":"msg_1","role":"assistant","content":[{"type":"refusal","refusal":"I can't"}]}}|};
      completed
        {|[{"type":"message","id":"msg_1","role":"assistant","content":[{"type":"refusal","refusal":"I can't"}]}]|}
        usage_basic;
    ];
  case "N17";
  run_meta
    [
      msg_added "msg_1";
      {|{"type":"response.incomplete","response":{"id":"resp_1","incomplete_details":{"reason":"max_output_tokens"},"usage":|}
      ^ usage_basic ^ {|}}|};
    ];
  case "N18";
  run_meta
    [
      {|{"type":"response.incomplete","response":{"id":"resp_1","usage":|}
      ^ usage_basic ^ {|}}|};
    ];
  case "N19";
  run_meta
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"f","arguments":"{}"}}|};
      {|{"type":"response.incomplete","response":{"id":"resp_1","usage":|}
      ^ usage_basic ^ {|}}|};
    ];
  case "N20";
  run_meta
    [
      {|{"type":"response.failed","response":{"error":{"code":"server_error","message":"boom"}}}|};
    ];
  case "N21";
  run_meta
    [
      {|{"type":"response.failed","response":{"error":{"code":"insufficient_quota","message":"quota out"}}}|};
    ];
  case "N22";
  run_meta [ {|{"type":"error","status":429,"error":{"message":"slow down"}}|} ];
  case "N23";
  run_meta [ {|{"type":"error","message":"oops"}|} ];
  case "N24";
  run_meta [ {|{"error":{"message":"x"}}|} ];
  case "N25";
  run_meta [ "not json" ];
  case "N26";
  run_meta [ {|{"type":"response.output_text.delta","delta":"hi"}|} ];
  case "N27";
  run_meta [ {|{"type":"response.created","response":{"id":"resp_1"}}|} ];
  case "N28";
  run_meta ~include_raw:true
    [
      msg_added "msg_1";
      {|{"type":"response.output_text.delta","item_id":"msg_1","delta":"hi"}|};
    ];
  let custom_tools = Provider_responses.custom_tools [ otool_patch ] [ "lark" ] in
  case "N29";
  run_meta ~custom_tools
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"apply_patch","input":""}}|};
      {|{"type":"response.custom_tool_call_input.delta","item_id":"ctc_1","delta":"*** Begin"}|};
      {|{"type":"response.custom_tool_call_input.delta","item_id":"ctc_1","delta":" Patch"}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"apply_patch","input":"*** Begin Patch"}}|};
    ];
  case "N30";
  run_meta ~custom_tools
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"apply_patch","input":"// @options: {\"timeout\":5000}\n*** Begin"}}|};
    ];
  case "N31";
  run_meta ~custom_tools
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"apply_patch","input":"abc"}}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"apply_patch","input":"xyz"}}|};
    ];
  case "N32";
  run_meta
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"message","id":"msg_1","role":"assistant","phase":"commentary","content":[]}}|};
      {|{"type":"response.output_text.delta","item_id":"msg_1","delta":"working"}|};
    ];
  case "N33";
  run_meta
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"message","id":"msg_1","role":"assistant","phase":"weird","content":[]}}|};
      {|{"type":"response.output_text.delta","item_id":"msg_1","delta":"hi"}|};
    ];
  case "N34";
  run_meta [ msg_added "msg_1"; msg_done "msg_1" "full text" "[]" ];
  case "N35";
  run_meta
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"compaction","id":"cmp_1","encrypted_content":"enc-data"}}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"compaction","id":"cmp_1","encrypted_content":"enc-data"}}|};
    ];
  case "N36";
  run_meta
    [
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"compaction","id":"cmp_1"}}|};
    ];
  case "N37";
  run_meta
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"message","role":"assistant","content":[]}}|};
      {|{"type":"response.output_item.added","output_index":1,"item":{"type":"reasoning","summary":[]}}|};
    ];
  case "N38";
  run_meta_sse
    (": comment\ndata: " ^ msg_added "msg_1"
   ^ "\n\ndata: {\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"hi\"}\n\ndata: [DONE]\n\n");
  case "N39";
  run_meta_sse
    ("data: " ^ completed "[]" usage_basic
   ^ "\n\ndata: {\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"late\"}\n\n");
  case "N40";
  run_meta
    [
      {|{"type":"response.completed","response":{"id":"resp_9","service_tier":"flex","output":[],"usage":{"input_tokens":100,"output_tokens":50,"total_tokens":150,"input_tokens_details":{"cached_tokens":30,"cache_write_tokens":10},"output_tokens_details":{"reasoning_tokens":20},"cost":0.25,"copilot_usage":{"total_nano_aiu":5000000000}}}}|};
    ];
  case "N41";
  run_meta
    [
      {|{"type":"response.completed","response":{"output":[],"usage":{"input_tokens":10,"output_tokens":5,"copilot_usage":{"total_nano_aiu":5000000000}}}}|};
    ];
  case "N42";
  run_meta
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"f","namespace":"ns1","arguments":""}}|};
    ];
  case "N43";
  run_meta
    [
      msg_added "msg_1";
      {|{"type":"response.output_text.delta","item_id":"msg_other","delta":"hi"}|};
    ];
  case "N44";
  run_meta
    [
      msg_added "msg_1";
      {|{"type":"response.output_text.done","item_id":"msg_1","text":"hi"}|};
    ];
  case "N45";
  run_meta
    [
      {|{"type":"response.function_call_arguments.delta","item_id":"fc_nope","delta":"x"}|};
    ];
  case "N47";
  run_meta [ {|{"type":"response.refusal.delta","item_id":"msg_1"}|} ];
  case "N48";
  run_meta [ {|{"type":"response.output_item.done","output_index":0}|} ]

(* --- O: Messages parser --- *)

let anth_start =
  {|{"type":"message_start","message":{"id":"msg_1","usage":{"input_tokens":10,"output_tokens":1}}}|}

let () =
  case "O01";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"text","text":""}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"Hel"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"lo"}}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"message_delta","delta":{"stop_reason":"end_turn"},"usage":{"output_tokens":5}}|};
      {|{"type":"message_stop"}|};
    ];
  case "O02";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"thinking","thinking":"","signature":"a"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"signature_delta","signature":"b"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"signature_delta","signature":"c"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"thinking_delta","thinking":"thought"}}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"message_stop"}|};
    ];
  case "O03";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"toolu_1","name":"get_weather","input":{}}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"input_json_delta","partial_json":"{\"ci"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"input_json_delta","partial_json":"ty\":\"SF\"}"}}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"message_stop"}|};
    ];
  case "O04";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"toolu_1","name":"get_weather","input":{"city":"SF"}}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  case "O05";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"toolu_1","name":"f","input":{}}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"input_json_delta","partial_json":"not json"}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  case "O06";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":1,"content_block":{"type":"tool_use","id":"toolu_2","name":"f","input":{}}}|};
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"toolu_1","name":"g","input":{}}}|};
      {|{"type":"message_stop"}|};
    ];
  case "O07";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"server_tool_use","id":"srv_1","name":"web_search","input":{"query":"cats"}}}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"content_block_start","index":1,"content_block":{"type":"web_search_tool_result","tool_use_id":"srv_1","content":[{"type":"web_search_result","title":"Cats","url":"https://x.test"}]}}|};
      {|{"type":"message_stop"}|};
    ];
  case "O08";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"web_search_tool_result","tool_use_id":"srv_1","content":{"type":"web_search_tool_result_error","error_code":"unavailable"}}}|};
    ];
  case "O09";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"compaction","content":"summary text"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"compaction_delta","content":"more summary"}}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"message_stop"}|};
    ];
  case "O10";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"compaction","content":"summary text"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"compaction_delta","content":null}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  case "O11";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"redacted_thinking","data":"abc123"}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  case "O12";
  run_anth [ {|{"type":"error","error":{"type":"overloaded_error","message":"Overloaded"}}|} ];
  case "O13";
  run_anth [ {|{"type":"error","error":{"type":"api_error","message":5}}|} ];
  case "O14";
  run_anth [ {|{"type":"error","error":{"message":"plain failure"}}|} ];
  case "O15";
  run_anth [ {|{"type":"ping"}|}; {|{"type":"foo"}|}; "not json" ];
  case "O16";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","name":"f","input":{}}}|};
    ];
  let stop_case id delta =
    case id;
    run_anth [ anth_start; delta; {|{"type":"message_stop"}|} ]
  in
  stop_case "O17"
    {|{"type":"message_delta","delta":{"stop_reason":"max_tokens"}}|};
  stop_case "O18"
    {|{"type":"message_delta","delta":{"stop_reason":"refusal","stop_details":{"category":"policy","explanation":"refused"}}}|};
  stop_case "O19"
    {|{"type":"message_delta","delta":{"stop_reason":"tool_use"}}|};
  stop_case "O20"
    {|{"type":"message_delta","delta":{"stop_reason":"weird_reason"}}|};
  case "O21";
  run_anth
    [
      {|{"type":"message_start","message":{"id":"msg_1","usage":{"iterations":[{"type":"message","input_tokens":5,"cache_read_input_tokens":2,"cache_creation_input_tokens":1,"output_tokens":3,"output_tokens_details":{"thinking_tokens":2}},{"type":"fallback_message","input_tokens":4,"output_tokens":2}],"cost":0.5}}}|};
      {|{"type":"message_delta","delta":{"stop_reason":"end_turn"}}|};
      {|{"type":"message_stop"}|};
    ];
  case "O22";
  run_anth_sse
    ("event: foo\ndata: " ^ anth_start
   ^ "\n\nevent: message_start\ndata: " ^ anth_start
   ^ "\n\nevent: message_stop\ndata: {\"type\":\"message_stop\"}\n\n");
  case "O23";
  run_anth_sse ~include_raw:true
    ("event: foo\ndata: " ^ anth_start
   ^ "\n\nevent: message_stop\ndata: {\"type\":\"message_stop\"}\n\n");
  case "O24";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_delta","index":5,"delta":{"type":"text_delta","text":"hi"}}|};
    ];
  case "O25";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"text","text":""}}|};
      {|{"type":"content_block_start","index":1,"content_block":{"type":"thinking","thinking":"","signature":"s1"}}|};
      {|{"type":"message_stop"}|};
    ];
  case "O27";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"thinking","thinking":"initial thought","signature":"sig9"}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  case "O28";
  run_anth
    [
      anth_start;
      {|{"type":"content_block_start","index":0,"content_block":{"type":"image","source":{}}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"hi"}}|};
    ];
  case "O29";
  run_anth [ {|{"error":{"type":"api_error","message":"x"}}|} ];
  case "O30";
  run_anth
    [
      anth_start;
      {|{"type":"message_delta","delta":{"stop_reason":"end_turn"},"usage":{"output_tokens":7}}|};
      {|{"type":"message_stop"}|};
    ]

(* --- P: SSE framing --- *)

let () =
  case "P01";
  run_meta_sse
    ("\239\187\191data: " ^ msg_added "msg_1" ^ "\n\n");
  case "P02";
  run_meta_sse
    ("data: null\n\n: keepalive\n\ndata: " ^ msg_added "msg_1" ^ "\n\n");
  case "P03";
  run_meta_sse
    "data: {\"type\":\"response.output_text.delta\",\ndata: \"item_id\":\"msg_1\",\"delta\":\"hi\"}\n\n";
  case "P04";
  run_meta_sse ("data: " ^ msg_added "msg_1");
  case "P05";
  run_meta_sse ("data: " ^ msg_added "msg_1" ^ "\r\r");
  case "P06";
  run_meta_sse ("data: " ^ msg_added "msg_1" ^ "\r");
  case "P07";
  run_anth_sse
    ("event: message_start\r\ndata: " ^ anth_start
   ^ "\r\n\r\nevent: message_stop\r\ndata: {\"type\":\"message_stop\"}\r\n\r\n")
