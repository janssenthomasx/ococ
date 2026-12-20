(* Oracle driver for lib/provider_cohere.ml. Compiled with the real
   json/message/provider_error/provider_cohere and verbatim stubs
   for Provider_openai / Turn / Stream / Ai_core. *)

module Pc = Provider_cohere

let jts = Provider_openai.json_to_string

let dump_error e =
  Printf.printf
    "err msg=%S problem=%s status=%s code=%s retry=%s body=%s http=%s cause=%s\n"
    e.Provider_openai.message e.Provider_openai.problem
    (match e.Provider_openai.status with None -> "-" | Some s -> string_of_int s)
    (match e.Provider_openai.code with None -> "-" | Some c -> c)
    (match e.Provider_openai.retry_after_ms with
     | None -> "-"
     | Some r -> string_of_int r)
    (match e.Provider_openai.body with None -> "-" | Some b -> Printf.sprintf "%S" b)
    (match e.Provider_openai.http with None -> "-" | Some _ -> "some")
    (match e.Provider_openai.cause with None -> "-" | Some c -> c)

let dump_json_result = function
  | Ok json -> Printf.printf "ok %s\n" (jts json)
  | Error e -> dump_error e

let dump_float_opt = function
  | None -> "-"
  | Some f -> jts (Message.Float f)

let dump_usage = function
  | None -> Printf.printf "usage -\n"
  | Some u ->
      Printf.printf
        "usage ctx=%s in=%s out=%s noncached=%s cacheread=%s cachewrite=%s reasoning=%s total=%s cost=%s costsrc=%s\n"
        (dump_float_opt u.Turn.contextTokens)
        (dump_float_opt u.Turn.inputTokens)
        (dump_float_opt u.Turn.outputTokens)
        (dump_float_opt u.Turn.nonCachedInputTokens)
        (dump_float_opt u.Turn.cacheReadInputTokens)
        (dump_float_opt u.Turn.cacheWriteInputTokens)
        (dump_float_opt u.Turn.reasoningTokens)
        (dump_float_opt u.Turn.totalTokens)
        (dump_float_opt u.Turn.cost_usd)
        (match u.Turn.cost_source with None -> "-" | Some s -> s)

let dump_native = function
  | None -> "-"
  | Some fields ->
      "["
      ^ String.concat ";"
          (List.map (fun (k, v) -> k ^ "=" ^ jts v) fields)
      ^ "]"

let reason_name = function
  | Turn.Stop -> "stop"
  | Turn.Length -> "length"
  | Turn.Tool_calls -> "tool-calls"
  | Turn.Content_filter -> "content-filter"
  | Turn.Error -> "error"
  | Turn.Unknown -> "unknown"

let dump_event = function
  | Turn.Text_start { id; native } ->
      Printf.printf "ev text-start id=%S native=%s\n" id (dump_native native)
  | Turn.Text_delta { id; text; native } ->
      Printf.printf "ev text-delta id=%S text=%S native=%s\n" id text
        (dump_native native)
  | Turn.Text_end { id; text; native } ->
      Printf.printf "ev text-end id=%S text=%s native=%s\n" id
        (match text with None -> "-" | Some t -> Printf.sprintf "%S" t)
        (dump_native native)
  | Turn.Reasoning_start { id; native } ->
      Printf.printf "ev reasoning-start id=%S native=%s\n" id (dump_native native)
  | Turn.Reasoning_delta { id; text; native } ->
      Printf.printf "ev reasoning-delta id=%S text=%S native=%s\n" id text
        (dump_native native)
  | Turn.Reasoning_end { id; text; native } ->
      Printf.printf "ev reasoning-end id=%S text=%s native=%s\n" id
        (match text with None -> "-" | Some t -> Printf.sprintf "%S" t)
        (dump_native native)
  | Turn.Tool_input_start { id; name; namespace; providerExecuted; native } ->
      Printf.printf "ev tool-input-start id=%S name=%S ns=%s pe=%s native=%s\n"
        id name
        (match namespace with None -> "-" | Some s -> s)
        (match providerExecuted with
         | None -> "-"
         | Some b -> if b then "1" else "0")
        (dump_native native)
  | Turn.Tool_input_delta { id; name; namespace; text } ->
      Printf.printf "ev tool-input-delta id=%S name=%S ns=%s text=%S\n" id name
        (match namespace with None -> "-" | Some s -> s)
        text
  | Turn.Tool_input_end { id; name; namespace; native } ->
      Printf.printf "ev tool-input-end id=%S name=%S ns=%s native=%s\n" id name
        (match namespace with None -> "-" | Some s -> s)
        (dump_native native)
  | Turn.Tool_input_error { id; name; namespace; raw } ->
      Printf.printf "ev tool-input-error id=%S name=%S ns=%s raw=%S\n" id name
        (match namespace with None -> "-" | Some s -> s)
        raw
  | Turn.Tool_call { id; name; namespace; input; providerExecuted; native } ->
      Printf.printf "ev tool-call id=%S name=%S ns=%s input=%s pe=%s native=%s\n"
        id name
        (match namespace with None -> "-" | Some s -> s)
        (jts input)
        (match providerExecuted with
         | None -> "-"
         | Some b -> if b then "1" else "0")
        (dump_native native)
  | Turn.Finish { finish; usage; native } ->
      Printf.printf "ev finish reason=%s detail=%s raw=%s native=%s\n"
        (reason_name finish.Turn.reason)
        (match finish.Turn.detail with None -> "-" | Some s -> s)
        (match finish.Turn.raw with None -> "-" | Some s -> s)
        (dump_native native);
      dump_usage usage
  | Turn.Raw json -> Printf.printf "ev raw %s\n" (jts json)
  | _ -> Printf.printf "ev other\n"

let dump_events_result = function
  | Ok events -> List.iter dump_event events
  | Error e -> dump_error e

let dump_media m =
  Printf.printf "media type=%S url=%s data_url=%s\n" m.Pc.media_type
    (match m.Pc.url with None -> "-" | Some u -> Printf.sprintf "%S" u)
    (match m.Pc.data_url with None -> "-" | Some u -> Printf.sprintf "%S" u)

let dump_part = function
  | Pc.Text t -> Printf.printf "part text %S\n" t
  | Pc.Thinking t -> Printf.printf "part thinking %S\n" t
  | Pc.Tool_plan t -> Printf.printf "part tool-plan %S\n" t
  | Pc.Tool_call { id; name; input } ->
      Printf.printf "part tool-call id=%S name=%S input=%s\n" id name (jts input)
  | Pc.Media m -> dump_media m

let dump_message = function
  | Pc.System_update t -> Printf.printf "msg system-update %S\n" t
  | Pc.User parts ->
      Printf.printf "msg user\n";
      List.iter dump_part parts
  | Pc.Assistant parts ->
      Printf.printf "msg assistant\n";
      List.iter dump_part parts
  | Pc.Tool_result { id; name; result } ->
      Printf.printf "msg tool-result id=%S name=%S\n" id name;
      (match result with
       | Pc.Text_result t -> Printf.printf "result text %S\n" t
       | Pc.Json_result j -> Printf.printf "result json %s\n" (jts j)
       | Pc.Content_result items ->
           List.iter
             (function
               | Pc.Tool_text t -> Printf.printf "result ctext %S\n" t
               | Pc.Tool_file { mime; uri } ->
                   Printf.printf "result cfile mime=%S uri=%S\n" mime uri)
             items)

let s_consts () =
  Printf.printf "== consts\n";
  Printf.printf
    "adapter=%s api=%s provider=%s base=%s compatbase=%s path=%s compatpath=%s auth=%s maxtokfield=%s reasoningfield=%s nativekeys=[%s] embedpath=%s embedadapter=%s\n"
    Pc.adapter Pc.api_name Pc.provider_id Pc.default_base_url
    Pc.compatibility_base_url Pc.path Pc.compatibility_path Pc.auth_env
    Pc.compatibility_max_tokens_field Pc.compatibility_reasoning_field
    (String.concat ";" Pc.native_keys) Pc.embed_path Pc.embed_adapter;
  let t = Pc.tool ~name:"search" ~description:"find" (Message.Object [ ("type", Message.String "object") ]) in
  Printf.printf "tool name=%S desc=%S schema=%s native=%s\n" t.Pc.name
    t.Pc.description (jts t.Pc.input_schema)
    (match t.Pc.native with None -> "-" | Some j -> jts j);
  let t2 =
    Pc.tool ~native:(Message.String "n") ~name:"x" ~description:"y" Message.Null
  in
  Printf.printf "tool2 native=%s\n"
    (match t2.Pc.native with None -> "-" | Some j -> jts j)

let media_case label media =
  Printf.printf "== %s\n" label;
  dump_json_result (Pc.lower_media media)

let s_media () =
  media_case "media_url"
    { Pc.media_type = "image/png"; url = Some "https://x/y.png"; data_url = None };
  media_case "media_data"
    { Pc.media_type = "image/jpeg"; url = None; data_url = Some "data:image/jpeg;base64,AA" };
  media_case "media_both"
    { Pc.media_type = "image/png"; url = Some "u1"; data_url = Some "u2" };
  media_case "media_none"
    { Pc.media_type = "image/png"; url = None; data_url = None };
  media_case "media_video"
    { Pc.media_type = "video/mp4"; url = Some "u"; data_url = None };
  media_case "media_bare_image"
    { Pc.media_type = "image"; url = Some "u"; data_url = None };
  media_case "media_case"
    { Pc.media_type = "IMAGE/png"; url = Some "u"; data_url = None };
  media_case "media_empty_type"
    { Pc.media_type = ""; url = Some "u"; data_url = None };
  media_case "media_slash_first"
    { Pc.media_type = "/png"; url = Some "u"; data_url = None };
  let tf label ~mime ~uri =
    Printf.printf "== %s\n" label;
    dump_media (Pc.media_of_tool_file ~mime ~uri)
  in
  tf "tf_data" ~mime:"image/png" ~uri:"data:image/png;base64,AA";
  tf "tf_https" ~mime:"image/png" ~uri:"https://x/y.png";
  tf "tf_raw" ~mime:"image/png" ~uri:"AAAB";
  tf "tf_scheme_mid" ~mime:"text/plain" ~uri:"a://b";
  tf "tf_data_upper" ~mime:"image/png" ~uri:"DATA:image/png;base64,AA";
  tf "tf_data_nocolon" ~mime:"image/png" ~uri:"data";
  tf "tf_empty" ~mime:"image/png" ~uri:"";
  tf "tf_slashes" ~mime:"image/png" ~uri:"//x/y"

let s_canonical () =
  let asset_case label asset =
    Printf.printf "== %s\n" label;
    dump_media (Pc.media_of_asset asset)
  in
  asset_case "asset_url"
    { Ai_core.Media.source =
        Ai_core.Media.Url { url = "https://x"; media_type = None; expires_at = None };
      media_type = "image/png" };
  asset_case "asset_ref"
    { Ai_core.Media.source =
        Ai_core.Media.Ref { provider = "p"; id = "i1"; media_type = None };
      media_type = "image/png" };
  asset_case "asset_bytes"
    { Ai_core.Media.source =
        Ai_core.Media.Bytes { data = "hi!"; media_type = "image/png" };
      media_type = "image/png" };
  asset_case "asset_bytes_upper"
    { Ai_core.Media.source =
        Ai_core.Media.Bytes { data = "\x00\xff\xfe"; media_type = "IMAGE/PNG" };
      media_type = "IMAGE/PNG" };
  asset_case "asset_base64"
    { Ai_core.Media.source =
        Ai_core.Media.Base64 { data = "aGk="; media_type = "image/gif" };
      media_type = "Image/GIF" };
  asset_case "asset_bytes_empty"
    { Ai_core.Media.source =
        Ai_core.Media.Bytes { data = ""; media_type = "image/png" };
      media_type = "image/png" };
  asset_case "asset_bytes_1"
    { Ai_core.Media.source =
        Ai_core.Media.Bytes { data = "a"; media_type = "image/png" };
      media_type = "image/png" };
  asset_case "asset_bytes_2"
    { Ai_core.Media.source =
        Ai_core.Media.Bytes { data = "ab"; media_type = "image/png" };
      media_type = "image/png" };
  asset_case "asset_bytes_4"
    { Ai_core.Media.source =
        Ai_core.Media.Bytes { data = "abcd"; media_type = "image/png" };
      media_type = "image/png" };
  Printf.printf "== canonical_user\n";
  dump_message
    (Pc.user_of_canonical
       [
         Ai_core.Content_part.Text "hello";
         Ai_core.Content_part.Media
           { asset =
               { Ai_core.Media.source =
                   Ai_core.Media.Url
                     { url = "u"; media_type = None; expires_at = None };
                 media_type = "image/png" };
             filename = Some "f.png";
             native = None };
       ]);
  Printf.printf "== canonical_assistant\n";
  dump_message (Pc.assistant_of_canonical [ Ai_core.Content_part.Text "a" ])

let s_tool_content () =
  let case label item =
    Printf.printf "== %s\n" label;
    dump_json_result (Pc.lower_tool_content item)
  in
  case "tc_text" (Pc.Tool_text "hello");
  case "tc_file_image" (Pc.Tool_file { mime = "image/png"; uri = "https://x" });
  case "tc_file_raw" (Pc.Tool_file { mime = "image/png"; uri = "AA" });
  case "tc_file_text" (Pc.Tool_file { mime = "text/plain"; uri = "https://x" });
  let tr label result =
    Printf.printf "== %s\n" label;
    Printf.printf "text=%S\n" (Pc.tool_result_text result)
  in
  tr "tr_text" (Pc.Text_result "plain");
  tr "tr_json_obj"
    (Pc.Json_result
       (Message.Object [ ("a", Message.Int 1); ("b", Message.String "x\ny") ]));
  tr "tr_json_floats"
    (Pc.Json_result
       (Message.Array
          [
            Message.Float 1.5;
            Message.Float 2.0;
            Message.Float (-0.0);
            Message.Float 0.1;
            Message.Float 1e21;
            Message.Float 1e-5;
            Message.Float (1.0 /. 3.0);
            Message.Float infinity;
            Message.Float neg_infinity;
            Message.Float nan;
            Message.Float 123456789.25;
          ]));
  tr "tr_json_nested"
    (Pc.Json_result
       (Message.Object
          [
            ("arr", Message.Array [ Message.Bool true; Message.Null ]);
            ("s", Message.String "q\"\\");
          ]));
  tr "tr_json_int" (Pc.Json_result (Message.Int (-42)))

let msg_case label message =
  Printf.printf "== %s\n" label;
  dump_json_result (Pc.lower_message message)

let s_messages () =
  msg_case "msg_system" (Pc.System_update "be nice & <calm> > ok");
  msg_case "msg_system_plain" (Pc.System_update "plain");
  msg_case "msg_tr_text"
    (Pc.Tool_result { id = "c1"; name = "t"; result = Pc.Text_result "done" });
  msg_case "msg_tr_json"
    (Pc.Tool_result
       { id = "c2"; name = "t"; result = Pc.Json_result (Message.Int 7) });
  msg_case "msg_tr_content_text"
    (Pc.Tool_result
       { id = "c3";
         name = "t";
         result = Pc.Content_result [ Pc.Tool_text "a"; Pc.Tool_text "b" ] });
  msg_case "msg_tr_content_empty"
    (Pc.Tool_result { id = "c4"; name = "t"; result = Pc.Content_result [] });
  msg_case "msg_tr_content_file"
    (Pc.Tool_result
       { id = "c5";
         name = "t";
         result =
           Pc.Content_result
             [ Pc.Tool_text "see"; Pc.Tool_file { mime = "image/png"; uri = "https://x" } ] });
  msg_case "msg_tr_content_badfile"
    (Pc.Tool_result
       { id = "c6";
         name = "t";
         result =
           Pc.Content_result [ Pc.Tool_file { mime = "video/mp4"; uri = "https://x" } ] });
  msg_case "msg_user_text" (Pc.User [ Pc.Text "hi"; Pc.Text "there" ]);
  msg_case "msg_user_media"
    (Pc.User
       [ Pc.Text "look";
         Pc.Media { Pc.media_type = "image/png"; url = Some "u"; data_url = None } ]);
  msg_case "msg_user_thinking" (Pc.User [ Pc.Thinking "hmm" ]);
  msg_case "msg_user_toolplan" (Pc.User [ Pc.Tool_plan "plan" ]);
  msg_case "msg_user_toolcall"
    (Pc.User [ Pc.Tool_call { id = "i"; name = "n"; input = Message.Null } ]);
  msg_case "msg_user_badmedia_first"
    (Pc.User
       [ Pc.Media { Pc.media_type = "video/mp4"; url = Some "u"; data_url = None };
         Pc.Thinking "x" ]);
  msg_case "msg_user_unsupported_first"
    (Pc.User
       [ Pc.Thinking "x";
         Pc.Media { Pc.media_type = "video/mp4"; url = Some "u"; data_url = None } ]);
  msg_case "msg_user_empty" (Pc.User []);
  msg_case "msg_asst_text" (Pc.Assistant [ Pc.Text "answer" ]);
  msg_case "msg_asst_thinking" (Pc.Assistant [ Pc.Thinking "deep"; Pc.Text "a" ]);
  msg_case "msg_asst_plan"
    (Pc.Assistant [ Pc.Tool_plan "p1"; Pc.Text "x"; Pc.Tool_plan "p2" ]);
  msg_case "msg_asst_call"
    (Pc.Assistant
       [ Pc.Tool_call
           { id = "c1"; name = "search"; input = Message.Object [ ("q", Message.String "x") ] } ]);
  msg_case "msg_asst_media"
    (Pc.Assistant
       [ Pc.Media { Pc.media_type = "image/png"; url = Some "u"; data_url = None } ]);
  msg_case "msg_asst_mixed"
    (Pc.Assistant
       [ Pc.Thinking "t";
         Pc.Tool_plan "plan";
         Pc.Text "body";
         Pc.Tool_call { id = "c9"; name = "f"; input = Message.Array [] } ]);
  msg_case "msg_asst_empty" (Pc.Assistant []);
  msg_case "msg_asst_plan_only" (Pc.Assistant [ Pc.Tool_plan "only" ])

let req ?(system = []) ?(tools = []) ?tool_choice ?max_tokens ?temperature
    ?top_p ?top_k ?frequency_penalty ?presence_penalty ?seed ?stop ?thinking
    ?(native = []) messages =
  { (Pc.default_request ~provider:"cohere" ~model:"command-a" messages) with
    Pc.system;
    tools;
    tool_choice;
    max_tokens;
    temperature;
    top_p;
    top_k;
    frequency_penalty;
    presence_penalty;
    seed;
    stop;
    thinking;
    native }

let s_thinking () =
  let case label thinking max_tokens =
    Printf.printf "== %s\n" label;
    match Pc.lower_thinking (req ?max_tokens ?thinking [ Pc.User [ Pc.Text "x" ] ]) with
    | Ok None -> Printf.printf "ok -\n"
    | Ok (Some json) -> Printf.printf "ok %s\n" (jts json)
    | Error e -> dump_error e
  in
  case "th_none" None None;
  case "th_type_none" (Some { Pc.thinking_type = None; token_budget = None }) None;
  case "th_enabled" (Some { Pc.thinking_type = Some "enabled"; token_budget = None }) None;
  case "th_disabled" (Some { Pc.thinking_type = Some "disabled"; token_budget = Some 100 }) None;
  case "th_bad_type" (Some { Pc.thinking_type = Some "auto"; token_budget = None }) None;
  case "th_bad_type_budget0" (Some { Pc.thinking_type = Some "auto"; token_budget = Some 0 }) None;
  case "th_budget0" (Some { Pc.thinking_type = Some "enabled"; token_budget = Some 0 }) None;
  case "th_budget_neg" (Some { Pc.thinking_type = None; token_budget = Some (-5) }) None;
  case "th_budget_fit_under" (Some { Pc.thinking_type = None; token_budget = Some 100 }) (Some 400);
  case "th_budget_fit_over" (Some { Pc.thinking_type = None; token_budget = Some 300 }) (Some 400);
  case "th_budget_fit_half" (Some { Pc.thinking_type = None; token_budget = Some 200 }) (Some 400);
  case "th_budget_fit_odd" (Some { Pc.thinking_type = None; token_budget = Some 2 }) (Some 3);
  case "th_budget_fit_one" (Some { Pc.thinking_type = None; token_budget = Some 5 }) (Some 1);
  case "th_budget_fit_zero_max" (Some { Pc.thinking_type = None; token_budget = Some 5 }) (Some 0);
  case "th_budget_fit_neg_max" (Some { Pc.thinking_type = None; token_budget = Some 5 }) (Some (-10))

let s_body () =
  let tool1 = Pc.tool ~name:"search" ~description:"find things" (Message.Object [ ("type", Message.String "object") ]) in
  let tool2 = Pc.tool ~name:"calc" ~description:"math" Message.Null in
  let tool_native = Pc.tool ~native:(Message.Bool true) ~name:"native_tool" ~description:"x" Message.Null in
  let case label request =
    Printf.printf "== %s\n" label;
    dump_json_result (Pc.body request)
  in
  case "body_min" (req [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_system1" (req ~system:[ "be brief" ] [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_system2" (req ~system:[ "a"; "b" ] [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_tools" (req ~tools:[ tool1; tool2 ] [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_choice_auto"
    (req ~tools:[ tool1 ] ~tool_choice:Pc.Auto [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_choice_none"
    (req ~tools:[ tool1 ] ~tool_choice:Pc.None_choice [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_choice_required"
    (req ~tools:[ tool1 ] ~tool_choice:Pc.Required [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_choice_fn"
    (req ~tools:[ tool1; tool2 ] ~tool_choice:(Pc.Function "calc") [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_choice_fn_missing"
    (req ~tools:[ tool1 ] ~tool_choice:(Pc.Function "nope") [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_native_tool"
    (req ~tools:[ tool_native ] [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_native_tool_filtered"
    (req ~tools:[ tool1; tool_native ] ~tool_choice:(Pc.Function "search") [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_sampling"
    (req ~max_tokens:512 ~temperature:0.5 ~top_p:0.9 ~top_k:40 ~seed:7
       ~stop:[ "END"; "STOP" ] ~frequency_penalty:0.25 ~presence_penalty:(-0.5)
       [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_sampling_ints"
    (req ~temperature:2.0 ~top_p:1.0 ~stop:[] [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_thinking"
    (req ~thinking:{ Pc.thinking_type = Some "enabled"; token_budget = Some 1000 }
       ~max_tokens:4000 [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_thinking_err"
    (req ~thinking:{ Pc.thinking_type = Some "x"; token_budget = None }
       [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_native_passthrough"
    (req
       ~native:
         [ ("thinking", Message.String "dropped");
           ("model", Message.String "dropped");
           ("extra", Message.Int 3);
           ("extra", Message.Int 4) ]
       [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_native_vs_fields"
    (req ~max_tokens:10 ~native:[ ("max_tokens", Message.Int 99); ("seed", Message.Int 1) ]
       [ Pc.User [ Pc.Text "hi" ] ]);
  case "body_msg_err" (req [ Pc.User [ Pc.Thinking "x" ] ]);
  case "body_multi"
    (req ~system:[ "sys" ]
       [ Pc.User [ Pc.Text "q" ];
         Pc.Assistant [ Pc.Text "a" ];
         Pc.Tool_result { id = "c1"; name = "t"; result = Pc.Text_result "r" };
         Pc.System_update "note" ])

let s_compat () =
  let case label body_json =
    Printf.printf "== %s\n" label;
    Printf.printf "ok %s\n" (jts (Pc.compatibility_body { Provider_openai.body_json }))
  in
  case "compat_full"
    (Message.Object
       [ ("model", Message.String "m");
         ("max_completion_tokens", Message.Int 100);
         ("store", Message.Bool true);
         ("parallel_tool_calls", Message.Bool false);
         ("prompt_cache_key", Message.String "k");
         ("temperature", Message.Float 0.5) ]);
  case "compat_min" (Message.Object [ ("model", Message.String "m") ]);
  case "compat_array" (Message.Array [ Message.Int 1 ]);
  case "compat_string" (Message.String "raw");
  case "compat_dup"
    (Message.Object
       [ ("max_completion_tokens", Message.Int 1);
         ("max_tokens", Message.Int 2);
         ("max_completion_tokens", Message.Int 3) ])

let classify_case label ~message ?status ?code () =
  Printf.printf "== %s\n" label;
  dump_error (Pc.classify ~message ?status ?code ())

let s_classify () =
  classify_case "cl_too_many" ~message:"Error: too many tokens in request" ();
  classify_case "cl_too_many_400" ~message:"too many tokens" ~status:400 ();
  classify_case "cl_too_many_429" ~message:"too many tokens" ~status:429 ();
  classify_case "cl_too_many_maxtok" ~message:"too many tokens: max tokens must be less than 100" ~status:400 ();
  classify_case "cl_too_many_maxtok2" ~message:"too many tokens, max_tokens must be less than 5" ~status:400 ();
  classify_case "cl_too_many_case" ~message:"TOO MANY TOKENS" ~status:400 ();
  classify_case "cl_media" ~message:"too many images in request" ~status:400 ();
  classify_case "cl_media_500" ~message:"too many images" ~status:500 ();
  classify_case "cl_media_none" ~message:"too many images" ();
  classify_case "cl_media_excl" ~message:"too many images pages" ~status:400 ();
  classify_case "cl_payload" ~message:"payload too large" ~status:400 ();
  classify_case "cl_payload_413" ~message:"request failed" ~status:413 ();
  classify_case "cl_payload_429" ~message:"payload too large" ~status:429 ();
  classify_case "cl_overflow" ~message:"prompt is too long" ~status:400 ();
  classify_case "cl_overflow_excl" ~message:"rate limit: prompt is too long" ~status:400 ();
  classify_case "cl_overflow_code" ~message:"{\"error\":{\"code\":\"context_length_exceeded\"}}" ~status:400 ();
  classify_case "cl_overflow_500" ~message:"prompt is too long" ~status:500 ();
  classify_case "cl_thinking_sig" ~message:"invalid signature in thinking block" ~status:400 ();
  classify_case "cl_content" ~message:"content policy violation" ~status:400 ();
  classify_case "cl_content_code" ~message:"{\"error\":{\"code\":\"content_filter\"}}" ();
  classify_case "cl_quota_402" ~message:"payment required" ~status:402 ();
  classify_case "cl_quota_code" ~message:"{\"error\":{\"code\":\"insufficient_quota\"}}" ~status:429 ();
  classify_case "cl_quota_text" ~message:"usage limit reached" ~status:429 ();
  classify_case "cl_auth_401" ~message:"unauthorized" ~status:401 ();
  classify_case "cl_auth_403" ~message:"forbidden" ~status:403 ();
  classify_case "cl_auth_key" ~message:"incorrect api key provided" ~status:400 ();
  classify_case "cl_auth_code" ~message:"{\"error\":{\"code\":\"api_key_invalid\"}}" ();
  classify_case "cl_rate_429" ~message:"slow down" ~status:429 ();
  classify_case "cl_rate_text" ~message:"rate increased too quickly" ();
  classify_case "cl_rate_code" ~message:"{\"error\":{\"code\":\"rate_limit_exceeded\"}}" ();
  classify_case "cl_provider_500" ~message:"boom" ~status:500 ();
  classify_case "cl_provider_408" ~message:"timeout" ~status:408 ();
  classify_case "cl_provider_text" ~message:"service unavailable, please retry the request" ();
  classify_case "cl_provider_code" ~message:"{\"error\":{\"code\":\"api_error\"}}" ();
  classify_case "cl_provider_code_400" ~message:"{\"error\":{\"code\":\"api_error\"}}" ~status:400 ();
  classify_case "cl_invalid_code" ~message:"{\"error\":{\"code\":\"model_not_found\"}}" ();
  classify_case "cl_invalid_404" ~message:"not found" ~status:404 ();
  classify_case "cl_unknown" ~message:"something odd happened" ();
  classify_case "cl_unknown_code_arg" ~message:"something odd" ~code:"weird_code" ();
  classify_case "cl_gateway" ~message:"gateway: [rate_limit_exceeded] slow" ();
  classify_case "cl_aws" ~message:"{\"__type\":\"com.amazonaws#ThrottlingException\"}" ~status:400 ();
  classify_case "cl_empty" ~message:"" ();
  classify_case "cl_status_200" ~message:"fine" ~status:200 ();
  classify_case "cl_status_302" ~message:"redirect" ~status:302 ();
  classify_case "cl_throttling_media" ~message:"{\"error\":{\"code\":\"ThrottlingException\"}} too many images" ~status:400 ();
  Printf.printf "== retryable\n";
  List.iter
    (fun p -> Printf.printf "retryable %s=%d\n" p (if Pc.retryable p then 1 else 0))
    [ "rate-limit"; "internal"; "incomplete-stream"; "unknown"; "auth";
      "invalid-request"; "quota"; "context-overflow"; "" ]

let http_case label ~status body =
  Printf.printf "== %s\n" label;
  dump_error (Pc.error_of_http ~status body)

let s_http () =
  http_case "http_cohere" ~status:400
    "{\"id\":\"x\",\"error_type\":\"invalid_request\",\"message\":\"bad input\"}";
  http_case "http_nested" ~status:429
    "{\"error\":{\"message\":\"slow down\",\"error_type\":\"rate_limit\"}}";
  http_case "http_nested_code_only" ~status:401
    "{\"error\":{\"error_type\":\"auth_error\"}}";
  http_case "http_empty_message" ~status:400
    "{\"message\":\"\",\"error\":{\"message\":\"nested msg\"}}";
  http_case "http_plain" ~status:500 "server exploded";
  http_case "http_json_no_msg" ~status:400 "{\"foo\":1}";
  http_case "http_too_many" ~status:400 "{\"message\":\"too many tokens\"}";
  http_case "http_msg_nonstring" ~status:400 "{\"message\":42}";
  http_case "http_error_nonobject" ~status:400 "{\"error\":\"oops\"}";
  http_case "http_top_code_wins" ~status:400
    "{\"error_type\":\"top\",\"error\":{\"message\":\"m\",\"error_type\":\"nested\"}}"

let s_finish () =
  Printf.printf "== finish_reasons\n";
  List.iter
    (fun r -> Printf.printf "finish %S=%s\n" r (reason_name (Pc.map_finish_reason r)))
    [ "COMPLETE"; "STOP_SEQUENCE"; "MAX_TOKENS"; "TOOL_CALL"; "ERROR";
      "TIMEOUT"; "complete"; ""; "UNKNOWN" ];
  let usage_case label json =
    Printf.printf "== %s\n" label;
    dump_usage (Pc.map_usage json)
  in
  usage_case "usage_none" None;
  usage_case "usage_null" (Some Message.Null);
  usage_case "usage_empty" (Some (Message.Object []));
  usage_case "usage_full"
    (Some
       (Message.Object
          [ ("tokens",
             Message.Object
               [ ("input_tokens", Message.Int 100);
                 ("output_tokens", Message.Float 50.5);
                 ("reasoning_tokens", Message.Int 10) ]);
            ("cached_tokens", Message.Int 30);
            ("billed_units", Message.Object [ ("input_tokens", Message.Int 100) ]) ]));
  usage_case "usage_cached_over"
    (Some
       (Message.Object
          [ ("tokens", Message.Object [ ("input_tokens", Message.Int 10) ]);
            ("cached_tokens", Message.Int 25) ]));
  usage_case "usage_cached_only"
    (Some (Message.Object [ ("cached_tokens", Message.Int 5) ]));
  usage_case "usage_output_only"
    (Some
       (Message.Object
          [ ("tokens", Message.Object [ ("output_tokens", Message.Int 7) ]) ]));
  usage_case "usage_string" (Some (Message.String "x"));
  usage_case "usage_tokens_string"
    (Some (Message.Object [ ("tokens", Message.String "x") ]));
  usage_case "usage_float_ints"
    (Some
       (Message.Object
          [ ("tokens",
             Message.Object
               [ ("input_tokens", Message.Float 3.9);
                 ("output_tokens", Message.String "5") ]) ]))

let step_case label payloads =
  Printf.printf "== %s\n" label;
  let parser = Pc.create_parser () in
  List.iter
    (fun payload ->
      Printf.printf "-- step %S\n" payload;
      dump_events_result (Pc.step parser payload))
    payloads;
  Printf.printf "-- finish\n";
  dump_events_result (Pc.finish_events parser)

let s_stream () =
  step_case "st_basic"
    [ "{\"type\":\"message-start\"}";
      "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"type\":\"text\",\"text\":\"Hello\"}}}}";
      "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"type\":\"text\",\"text\":\" world\"}}}}";
      "{\"type\":\"content-end\",\"index\":0}";
      "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\",\"usage\":{\"tokens\":{\"input_tokens\":3,\"output_tokens\":2}}}}" ];
  step_case "st_thinking"
    [ "{\"type\":\"content-delta\",\"index\":1,\"delta\":{\"message\":{\"content\":{\"type\":\"thinking\",\"thinking\":\"ponder\"}}}}";
      "{\"type\":\"content-delta\",\"index\":1,\"delta\":{\"message\":{\"content\":{\"type\":\"thinking\",\"thinking\":\"ing\"}}}}";
      "{\"type\":\"content-end\",\"index\":1}";
      "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"MAX_TOKENS\"}}" ];
  step_case "st_both_text_thinking"
    [ "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"text\":\"t\",\"thinking\":\"th\"}}}}" ];
  step_case "st_content_start"
    [ "{\"type\":\"content-start\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"type\":\"text\",\"text\":\"\"}}}}";
      "{\"type\":\"content-start\",\"index\":0,\"delta\":{\"message\":{}}}";
      "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"text\":\"x\"}}}}" ];
  step_case "st_bad_text_type"
    [ "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"text\":5}}}}" ];
  step_case "st_bad_thinking_type"
    [ "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"thinking\":true}}}}" ];
  step_case "st_missing_index"
    [ "{\"type\":\"content-delta\",\"delta\":{\"message\":{\"content\":{\"text\":\"x\"}}}}";
      "{\"type\":\"content-end\"}" ];
  step_case "st_missing_delta"
    [ "{\"type\":\"content-delta\",\"index\":0}";
      "{\"type\":\"tool-plan-delta\"}";
      "{\"type\":\"message-end\"}" ];
  step_case "st_tool_plan"
    [ "{\"type\":\"tool-plan-delta\",\"delta\":{\"message\":{\"tool_plan\":\"I will search\"}}}";
      "{\"type\":\"tool-plan-delta\",\"delta\":{\"message\":{\"tool_plan\":\" now\"}}}";
      "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"TOOL_CALL\"}}" ];
  step_case "st_tool_plan_missing"
    [ "{\"type\":\"tool-plan-delta\",\"delta\":{\"message\":{}}}" ];
  step_case "st_tool_call"
    [ "{\"type\":\"tool-call-start\",\"index\":0,\"delta\":{\"message\":{\"tool_calls\":{\"id\":\"c1\",\"function\":{\"name\":\"search\",\"arguments\":\"{\\\"q\\\":\"}}}}}";
      "{\"type\":\"tool-call-delta\",\"index\":0,\"delta\":{\"message\":{\"tool_calls\":{\"function\":{\"arguments\":\"\\\"x\\\"}\"}}}}}";
      "{\"type\":\"tool-call-end\",\"index\":0}";
      "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"TOOL_CALL\"}}" ];
  step_case "st_tool_empty_args"
    [ "{\"type\":\"tool-call-start\",\"index\":2,\"delta\":{\"message\":{\"tool_calls\":{\"id\":\"c2\",\"function\":{\"name\":\"ping\"}}}}}";
      "{\"type\":\"tool-call-end\",\"index\":2}" ];
  step_case "st_tool_bad_json"
    [ "{\"type\":\"tool-call-start\",\"index\":0,\"delta\":{\"message\":{\"tool_calls\":{\"id\":\"c3\",\"function\":{\"name\":\"f\",\"arguments\":\"{bad\"}}}}}";
      "{\"type\":\"tool-call-end\",\"index\":0}" ];
  step_case "st_tool_missing_id"
    [ "{\"type\":\"tool-call-start\",\"index\":0,\"delta\":{\"message\":{\"tool_calls\":{\"function\":{\"name\":\"f\"}}}}}" ];
  step_case "st_tool_missing_name"
    [ "{\"type\":\"tool-call-delta\",\"index\":0,\"delta\":{\"message\":{\"tool_calls\":{\"id\":\"c1\",\"function\":{}}}}}" ];
  step_case "st_tool_delta_unknown"
    [ "{\"type\":\"tool-call-delta\",\"index\":5,\"delta\":{\"message\":{\"tool_calls\":{\"function\":{\"arguments\":\"{}\"}}}}}" ];
  step_case "st_tool_end_unknown"
    [ "{\"type\":\"tool-call-end\",\"index\":9}" ];
  step_case "st_tool_restart"
    [ "{\"type\":\"tool-call-start\",\"index\":0,\"delta\":{\"message\":{\"tool_calls\":{\"id\":\"a\",\"function\":{\"name\":\"f\",\"arguments\":\"1\"}}}}}";
      "{\"type\":\"tool-call-start\",\"index\":0,\"delta\":{\"message\":{\"tool_calls\":{\"id\":\"b\",\"function\":{\"name\":\"g\",\"arguments\":\"2\"}}}}}";
      "{\"type\":\"tool-call-end\",\"index\":0}" ];
  step_case "st_message_end_error"
    [ "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"ERROR\"}}" ];
  step_case "st_message_end_timeout"
    [ "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"TIMEOUT\"}}" ];
  step_case "st_message_end_unknown"
    [ "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"WEIRD\"}}" ];
  step_case "st_message_end_no_reason"
    [ "{\"type\":\"message-end\",\"delta\":{}}" ];
  step_case "st_citations"
    [ "{\"type\":\"citation-start\"}";
      "{\"type\":\"citation-end\"}";
      "{\"type\":\"future-event\",\"x\":1}";
      "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"STOP_SEQUENCE\"}}" ];
  step_case "st_no_type" [ "{\"delta\":{}}" ];
  step_case "st_malformed" [ "not json"; ""; "{\"type\":" ];
  step_case "st_type_nonstring" [ "{\"type\":5}" ];
  step_case "st_index_float"
    [ "{\"type\":\"content-delta\",\"index\":1.9,\"delta\":{\"message\":{\"content\":{\"text\":\"x\"}}}}" ];
  step_case "st_index_string"
    [ "{\"type\":\"content-delta\",\"index\":\"0\",\"delta\":{\"message\":{\"content\":{\"text\":\"x\"}}}}" ];
  step_case "st_two_blocks"
    [ "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"text\":\"a\"}}}}";
      "{\"type\":\"content-delta\",\"index\":1,\"delta\":{\"message\":{\"content\":{\"thinking\":\"b\"}}}}";
      "{\"type\":\"content-delta\",\"index\":2,\"delta\":{\"message\":{\"content\":{\"text\":\"c\"}}}}";
      "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}" ];
  step_case "st_finish_open_tools"
    [ "{\"type\":\"tool-call-start\",\"index\":1,\"delta\":{\"message\":{\"tool_calls\":{\"id\":\"b\",\"function\":{\"name\":\"g\",\"arguments\":\"{}\"}}}}}";
      "{\"type\":\"tool-call-start\",\"index\":0,\"delta\":{\"message\":{\"tool_calls\":{\"id\":\"a\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}}}}";
      "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}" ];
  step_case "st_text_empty_delta"
    [ "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"type\":\"text\"}}}}" ];
  step_case "st_content_end_twice"
    [ "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"text\":\"a\"}}}}";
      "{\"type\":\"content-end\",\"index\":0}";
      "{\"type\":\"content-end\",\"index\":0}" ];
  step_case "st_numbers"
    [ "{\"type\":\"content-delta\",\"index\":01,\"delta\":{\"message\":{\"content\":{\"text\":\"x\"}}}}";
      "{\"type\":\"content-delta\",\"index\":1e2,\"delta\":{\"message\":{\"content\":{\"text\":\"x\"}}}}";
      "{\"type\":\"content-delta\",\"index\":-3,\"delta\":{\"message\":{\"content\":{\"text\":\"x\"}}}}" ]

let s_sse () =
  let case label ?include_raw body =
    Printf.printf "== %s\n" label;
    dump_events_result (Pc.parse_sse ?include_raw body)
  in
  let frame payload = "data: " ^ payload ^ "\n\n" in
  case "sse_basic"
    (frame "{\"type\":\"message-start\"}"
     ^ frame "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"text\":\"hi\"}}}}"
     ^ frame "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}");
  case "sse_crlf"
    "data: {\"type\":\"message-start\"}\r\n\r\ndata: {\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\r\n\r\n";
  case "sse_cr"
    "data: {\"type\":\"message-start\"}\r\rdata: {\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\r\r";
  case "sse_comments"
    ": keepalive\n\ndata: : keepalive\n\ndata: {\"type\":\"message-start\"}\n\ndata: {\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\n\n";
  case "sse_done"
    (frame "{\"type\":\"message-start\"}" ^ "data: [DONE]\n\n"
     ^ frame "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}");
  case "sse_null"
    "data: null\n\ndata: {\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\n\n";
  case "sse_multiline"
    "data: {\"type\":\"content-delta\",\"index\":0,\ndata: \"delta\":{\"message\":{\"content\":{\"text\":\"x\"}}}}\n\ndata: {\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\n\n";
  case "sse_terminal_stop"
    (frame "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}"
     ^ frame "{\"type\":\"content-delta\",\"index\":0,\"delta\":{\"message\":{\"content\":{\"text\":\"late\"}}}}");
  case "sse_no_final_blank"
    (frame "{\"type\":\"message-start\"}"
     ^ "data: {\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\n");
  case "sse_bom"
    ("\xef\xbb\xbf" ^ frame "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}");
  case "sse_event_field"
    "event: message-start\ndata: {\"type\":\"message-start\"}\n\nevent: whatever\ndata: {\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\n\n";
  case "sse_data_nospace"
    "data:{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\n\n";
  case "sse_data_only"
    "data\n\ndata: {\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\n\n";
  case "sse_empty" "";
  case "sse_raw" ~include_raw:true
    (frame "{\"type\":\"message-start\"}" ^ frame "hello"
     ^ frame "{\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}");
  case "sse_raw_err" ~include_raw:true (frame "not json");
  case "sse_trailing_cr"
    "data: {\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\r";
  case "sse_incomplete"
    (frame "{\"type\":\"message-start\"}");
  case "sse_unknown_field"
    "retry: 100\nid: 5\ndata: {\"type\":\"message-end\",\"delta\":{\"finish_reason\":\"COMPLETE\"}}\n\n"

let s_embed () =
  let case label request =
    Printf.printf "== %s\n" label;
    dump_json_result (Pc.embed_body request)
  in
  case "embed_texts" (Pc.embed_request ~model:"embed-v4" ~texts:[ "a"; "b" ] ());
  case "embed_empty" (Pc.embed_request ~model:"m" ());
  case "embed_images" (Pc.embed_request ~model:"m" ~images:[ "data:image/png;base64,AA" ] ());
  case "embed_query" (Pc.embed_request ~model:"m" ~texts:[ "q" ] ~input_type:"query" ());
  case "embed_document" (Pc.embed_request ~model:"m" ~texts:[ "d" ] ~input_type:"document" ());
  case "embed_classification" (Pc.embed_request ~model:"m" ~texts:[ "d" ] ~input_type:"classification" ());
  case "embed_truncate" (Pc.embed_request ~model:"m" ~texts:[ "d" ] ~truncate:"START" ());
  case "embed_truncate_bad" (Pc.embed_request ~model:"m" ~texts:[ "d" ] ~truncate:"MIDDLE" ());
  case "embed_types" (Pc.embed_request ~model:"m" ~texts:[ "d" ] ~embedding_types:[ "float"; "int8" ] ());
  case "embed_types_empty" (Pc.embed_request ~model:"m" ~texts:[ "d" ] ~embedding_types:[] ());
  case "embed_dim" (Pc.embed_request ~model:"m" ~texts:[ "d" ] ~output_dimension:256 ());
  case "embed_native"
    (Pc.embed_request ~model:"m" ~texts:[ "d" ]
       ~native:[ ("model", Message.String "x"); ("extra", Message.Bool true) ] ());
  case "embed_both"
    (Pc.embed_request ~model:"m" ~texts:[ "d" ] ~images:[ "data:x" ]
       ~input_type:"image" ~truncate:"NONE" ~output_dimension:0 ());
  Printf.printf "== embed_input_type\n";
  List.iter
    (fun v ->
      Printf.printf "input_type %s=%s\n"
        (match v with None -> "-" | Some s -> s)
        (match Pc.embed_input_type v with None -> "-" | Some s -> s))
    [ None; Some "query"; Some "document"; Some "clustering"; Some "" ];
  let decode_case label body =
    Printf.printf "== %s\n" label;
    match Pc.decode_embed body with
    | Error e -> dump_error e
    | Ok r ->
        Printf.printf "ok id=%s tokens=%s embeddings=[%s]\n"
          (match r.Pc.id with None -> "-" | Some s -> s)
          (dump_float_opt r.Pc.input_tokens)
          (String.concat ";"
             (List.map
                (fun vec ->
                  "[" ^ String.concat "," (List.map (fun f -> jts (Message.Float f)) vec) ^ "]")
                r.Pc.embeddings))
  in
  decode_case "dec_float"
    (Message.Object
       [ ("id", Message.String "e1");
         ("embeddings",
          Message.Object
            [ ("float",
               Message.Array
                 [ Message.Array [ Message.Float 0.5; Message.Int 2 ];
                   Message.Array [ Message.Float (-1.25) ] ]) ]);
         ("meta",
          Message.Object
            [ ("billed_units", Message.Object [ ("input_tokens", Message.Int 42) ]) ]) ]);
  decode_case "dec_bare"
    (Message.Object
       [ ("embeddings", Message.Array [ Message.Array [ Message.Float 1.5 ] ]) ]);
  decode_case "dec_missing" (Message.Object []);
  decode_case "dec_nonarray"
    (Message.Object [ ("embeddings", Message.String "x") ]);
  decode_case "dec_float_nonarray"
    (Message.Object [ ("embeddings", Message.Object [ ("float", Message.Int 3) ]) ]);
  decode_case "dec_mixed"
    (Message.Object
       [ ("embeddings",
          Message.Array
            [ Message.Array [ Message.Int 1; Message.String "x"; Message.Float 2.5; Message.Bool true ];
              Message.String "notarray";
              Message.Array [] ]) ]);
  decode_case "dec_id_nonstring"
    (Message.Object
       [ ("id", Message.Int 9); ("embeddings", Message.Array []) ]);
  decode_case "dec_meta_float"
    (Message.Object
       [ ("embeddings", Message.Array []);
         ("meta",
          Message.Object
            [ ("billed_units", Message.Object [ ("input_tokens", Message.Float 3.5) ]) ]) ]);
  decode_case "dec_meta_missing_billed"
    (Message.Object
       [ ("embeddings", Message.Array []); ("meta", Message.Object []) ])

let () =
  s_consts ();
  s_media ();
  s_canonical ();
  s_tool_content ();
  s_messages ();
  s_thinking ();
  s_body ();
  s_compat ();
  s_classify ();
  s_http ();
  s_finish ();
  s_stream ();
  s_sse ();
  s_embed ();
  Printf.printf "== done\n"
