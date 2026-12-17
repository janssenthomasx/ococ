(* Cache_policy body lowering: anthropic / bedrock / chat
   (cache-policy.ts + protocols/{anthropic-messages,bedrock-converse,
   openai-chat,alibaba-chat}.ts + utils/{cache,bedrock-cache}.ts). *)

open Ocaml_opencode_lib

module C = Ai_core.Cache_policy

let field = Provider_openai.field
let check name condition =
  if not condition then failwith ("assert failed: " ^ name)

let tool name : Provider_openai.tool =
  {
    name;
    description = name;
    input_schema = Message.Object [ ("type", Message.String "object") ];
    async_ = None;
    native = None;
    freeform = None;
  }

let cache_control_of json = field "cache_control" json
let ttl_of json =
  Option.bind (cache_control_of json) (Provider_openai.string_field "ttl")

let array_field name json =
  match field name json with
  | Some (Message.Array items) -> items
  | _ -> failwith ("missing array " ^ name)

let content_blocks message = array_field "content" message

let obj ?tools ?system ?messages ?ttl () : C.policy =
  C.Object { tools; system; messages; ttl }

(* ---------- Anthropic ---------- *)

let anthropic_request cache =
  {
    (Provider_anthropic.default_request ~model:"claude-sonnet-4-5"
       [
         Provider_anthropic.User "first";
         Provider_anthropic.Assistant
           { text = "answer"; thinking = None; signature = None; tool_calls = [] };
         Provider_anthropic.User "tail";
       ])
    with
    Provider_anthropic.system = [ "base"; "project" ];
    tools = [ tool "read"; tool "edit" ];
    cache;
  }

let () =
  (* auto: last tool, first+last system, tail; ttl on every marker *)
  let body =
    Provider_anthropic.body (anthropic_request (Some (obj ~ttl:"1h" ())))
  in
  let tools = array_field "tools" body in
  check "anthropic first tool unmarked"
    (cache_control_of (List.nth tools 0) = None);
  check "anthropic last tool ttl" (ttl_of (List.nth tools 1) = Some "1h");
  let system = array_field "system" body in
  check "anthropic system both marked"
    (List.for_all (fun b -> ttl_of b = Some "1h") system);
  let messages = array_field "messages" body in
  check "anthropic only tail marked"
    (cache_control_of (List.hd (content_blocks (List.nth messages 0))) = None
    && cache_control_of (List.hd (content_blocks (List.nth messages 1))) = None
    && ttl_of (List.hd (content_blocks (List.nth messages 2))) = Some "1h");
  (* granular: tools/system off, latest-assistant *)
  let body =
    Provider_anthropic.body
      (anthropic_request
         (Some
            (obj ~tools:false ~system:false
               ~messages:(Some C.Latest_assistant) ())))
  in
  check "anthropic granular tools off"
    (List.for_all (fun t -> cache_control_of t = None) (array_field "tools" body));
  check "anthropic granular system off"
    (List.for_all
       (fun b -> cache_control_of b = None)
       (array_field "system" body));
  let messages = array_field "messages" body in
  check "anthropic latest assistant marked"
    (cache_control_of (List.hd (content_blocks (List.nth messages 1))) <> None
    && cache_control_of (List.hd (content_blocks (List.nth messages 2))) = None);
  (* none: manual hint still lowers, auto places nothing *)
  let request =
    {
      (anthropic_request (Some C.None_policy)) with
      Provider_anthropic.cache_manual =
        {
          C.empty_manual with
          message_hints = [ ((0, 0), { C.ttl = Some "5m" }) ];
        };
    }
  in
  let body = Provider_anthropic.body request in
  let messages = array_field "messages" body in
  check "anthropic manual under none"
    (ttl_of (List.hd (content_blocks (List.nth messages 0))) = Some "5m"
    && cache_control_of (List.hd (content_blocks (List.nth messages 2))) = None
    && List.for_all (fun t -> cache_control_of t = None) (array_field "tools" body));
  (* manual over cap: lowering spends tools -> system -> messages *)
  let manual =
    {
      C.tool_hints = [ (0, { C.ttl = None }); (1, { C.ttl = None }) ];
      system_hints = [ (0, { C.ttl = None }); (1, { C.ttl = None }) ];
      message_hints = [ ((2, 0), { C.ttl = None }) ];
    }
  in
  let body =
    Provider_anthropic.body
      {
        (anthropic_request (Some C.None_policy)) with
        Provider_anthropic.cache_manual = manual;
      }
  in
  let messages = array_field "messages" body in
  check "anthropic cap drops message marker last"
    (List.for_all (fun t -> cache_control_of t <> None) (array_field "tools" body)
    && List.for_all (fun b -> cache_control_of b <> None) (array_field "system" body)
    && cache_control_of (List.hd (content_blocks (List.nth messages 2))) = None);
  (* gateway explicit targets: qwen never marks tools *)
  let body =
    Provider_anthropic.body
      {
        (anthropic_request None) with
        Provider_anthropic.cache_explicit = Some C.qwen;
      }
  in
  check "anthropic qwen targets"
    (List.for_all (fun t -> cache_control_of t = None) (array_field "tools" body)
    && List.exists (fun b -> cache_control_of b <> None) (array_field "system" body))

(* ---------- Bedrock ---------- *)

let bedrock_request ?(model = "anthropic.claude-sonnet-4-5-v1:0") cache =
  {
    (Provider_bedrock.default_request ~model
       [
         Provider_bedrock.User "first";
         Provider_bedrock.Assistant
           {
             text = "calling";
             reasoning = Some "think";
             signature = Some "sig";
             redacted = None;
             tool_calls =
               [ { Provider_openai.id = "t1"; name = "read"; input = Message.Object []; native = None } ];
           };
         Provider_bedrock.Tool_result
           { id = "t1"; content = "ok"; json = None; is_error = false };
       ])
    with
    Provider_bedrock.system = [ "base"; "project" ];
    tools = [ tool "read"; tool "edit" ];
    cache;
  }

let cache_point_ttl block =
  match field "cachePoint" block with
  | Some point -> Provider_openai.string_field "ttl" point
  | None -> None

let is_cache_point block = field "cachePoint" block <> None

let () =
  let body =
    Provider_bedrock.body (bedrock_request (Some (obj ~ttl:"1h" ())))
  in
  let tools =
    match field "toolConfig" body with
    | Some config -> array_field "tools" config
    | None -> failwith "toolConfig"
  in
  check "bedrock tool cachePoint after last tool"
    (List.length tools = 3
    && is_cache_point (List.nth tools 2)
    && cache_point_ttl (List.nth tools 2) = Some "1h");
  let system = array_field "system" body in
  check "bedrock system cachePoints"
    (List.length system = 4
    && is_cache_point (List.nth system 1)
    && is_cache_point (List.nth system 3));
  let messages = array_field "messages" body in
  (* tail is the tool result: cachePoint after its block *)
  let tail = List.nth messages (List.length messages - 1) in
  let blocks = content_blocks tail in
  check "bedrock tail cachePoint"
    (is_cache_point (List.nth blocks (List.length blocks - 1)));
  (* granular messages false *)
  let body =
    Provider_bedrock.body
      (bedrock_request (Some (obj ~messages:None ())))
  in
  let messages = array_field "messages" body in
  check "bedrock messages off"
    (List.for_all
       (fun m -> not (List.exists is_cache_point (content_blocks m)))
       messages);
  (* non-Claude model: implicit caching only, no cachePoint *)
  let body =
    Provider_bedrock.body
      (bedrock_request ~model:"amazon.nova-pro-v1:0" None)
  in
  check "bedrock nova no cachePoint"
    (not (List.exists is_cache_point (array_field "system" body)));
  (* legacy Claude: no explicit caching *)
  let body =
    Provider_bedrock.body
      (bedrock_request ~model:"anthropic.claude-3-opus-20240229-v1:0" None)
  in
  check "bedrock legacy claude no cachePoint"
    (not (List.exists is_cache_point (array_field "system" body)));
  (* five-minute-only release: 1h ttl falls back to default *)
  let body =
    Provider_bedrock.body
      (bedrock_request
         ~model:"anthropic.claude-sonnet-4-20250514-v1:0"
         (Some (obj ~ttl:"1h" ())))
  in
  let system = array_field "system" body in
  check "bedrock 5m ttl fallback"
    (is_cache_point (List.nth system 1)
    && cache_point_ttl (List.nth system 1) = None);
  (* declared tools target opts an opaque model id in *)
  let body =
    Provider_bedrock.body
      {
        (bedrock_request ~model:"arn:aws:bedrock:us-east-1:1:profile/x" None)
        with
        Provider_bedrock.cache_explicit =
          Some
            (C.Explicit_targets
               { targets = [ "tools"; "system"; "messages" ]; max_breakpoints = None });
      }
  in
  check "bedrock declared tools opt-in"
    (List.exists is_cache_point (array_field "system" body))

(* ---------- OpenAI Chat ---------- *)

let chat_request ?(provider = "openrouter") ?(model = "anthropic/claude-sonnet-4.5")
    cache =
  {
    (Provider_openai.default_request ~provider ~model
       [
         Provider_openai.System "base";
         Provider_openai.System "project";
         Provider_openai.User "first";
         Provider_openai.User "tail";
       ])
    with
    Provider_openai.tools = [ tool "read"; tool "edit" ];
    cache;
  }

let marked_text message =
  match field "content" message with
  | Some (Message.Array [ block ]) -> cache_control_of block
  | _ -> None

let () =
  (* OpenRouter anthropic gateway: auto markers everywhere *)
  let body = Provider_openai.body (chat_request (Some (obj ~ttl:"1h" ()))) in
  let messages = array_field "messages" body in
  check "chat system markers"
    (marked_text (List.nth messages 0) <> None
    && marked_text (List.nth messages 1) <> None);
  check "chat tail marker only"
    (marked_text (List.nth messages 2) = None
    && marked_text (List.nth messages 3) <> None);
  let tools = array_field "tools" body in
  check "chat last tool marker"
    (cache_control_of (List.nth tools 0) = None
    && ttl_of (List.nth tools 1) = Some "1h");
  check "chat no request ttl when markers placed"
    (field "prompt_cache_options" body = None
    && field "prompt_cache_retention" body = None);
  (* OpenRouter qwen: system+messages, never tools *)
  let body =
    Provider_openai.body (chat_request ~model:"qwen/qwen3-coder" None)
  in
  check "chat qwen no tool marker"
    (List.for_all (fun t -> cache_control_of t = None) (array_field "tools" body)
    && marked_text (List.nth (array_field "messages" body) 3) <> None);
  (* OpenRouter other upstream: no markers, ttl goes request-level *)
  let body =
    Provider_openai.body
      (chat_request ~model:"openai/gpt-5" (Some (obj ~ttl:"24h" ())))
  in
  check "chat implicit ttl retention"
    (field "prompt_cache_retention" body = Some (Message.String "24h")
    && List.for_all
         (fun m -> marked_text m = None)
         (array_field "messages" body));
  let body =
    Provider_openai.body
      (chat_request ~provider:"openai" ~model:"gpt-5" (Some (obj ~ttl:"1h" ())))
  in
  check "chat implicit ttl options"
    (match field "prompt_cache_options" body with
     | Some options ->
         Provider_openai.string_field "ttl" options = Some "1h"
     | None -> false);
  (* DigitalOcean explicit: auto markers *)
  let body =
    Provider_openai.body
      (chat_request ~provider:"digitalocean" ~model:"claude-sonnet-4-5" None)
  in
  check "chat digitalocean markers"
    (marked_text (List.nth (array_field "messages" body) 3) <> None);
  (* granular tail:2 *)
  let body =
    Provider_openai.body
      (chat_request
         (Some
            (obj ~tools:false ~system:false ~messages:(Some (C.Tail 2)) ())))
  in
  let messages = array_field "messages" body in
  check "chat tail 2"
    (marked_text (List.nth messages 2) <> None
    && marked_text (List.nth messages 3) <> None);
  (* manual over cap: messages spend before tools in chat lowering *)
  let manual =
    {
      C.tool_hints = [ (1, { C.ttl = None }) ];
      system_hints = [ (0, { C.ttl = None }); (1, { C.ttl = None }) ];
      message_hints = [ ((2, 0), { C.ttl = None }); ((3, 0), { C.ttl = None }) ];
    }
  in
  let body =
    Provider_openai.body
      {
        (chat_request (Some C.None_policy)) with
        Provider_openai.cache_manual = manual;
      }
  in
  check "chat cap drops tool marker"
    (List.for_all (fun t -> cache_control_of t = None) (array_field "tools" body)
    && marked_text (List.nth (array_field "messages" body) 3) <> None)

(* ---------- Alibaba ---------- *)

let () =
  let request =
    {
      (Provider_alibaba.default_chat_request ~model:"qwen3-coder"
         [
           Provider_alibaba.Chat_system "base";
           Provider_alibaba.Chat_user "hi";
         ])
      with
      Provider_alibaba.tools = [ tool "read" ];
      cache = Some (obj ~ttl:"1h" ());
    }
  in
  (match Provider_alibaba.chat_body request with
   | Error e -> failwith e.message
   | Ok body ->
       let messages = array_field "messages" body in
       check "alibaba qwen system+tail markers"
         (marked_text (List.nth messages 0) <> None
         && marked_text (List.nth messages 1) <> None);
       check "alibaba qwen no tool marker"
         (List.for_all
            (fun t -> cache_control_of t = None)
            (array_field "tools" body)));
  (* non-qwen: no auto placement, manual hint still lowers *)
  let request =
    {
      (Provider_alibaba.default_chat_request ~model:"glm-5"
         [ Provider_alibaba.Chat_user "hi" ])
      with
      Provider_alibaba.cache_manual =
        { C.empty_manual with message_hints = [ ((0, 0), { C.ttl = Some "5m" }) ] };
    }
  in
  (match Provider_alibaba.chat_body request with
   | Error e -> failwith e.message
   | Ok body ->
       check "alibaba manual marker"
         (marked_text (List.hd (array_field "messages" body)) <> None));
  (* messages dialect inherits anthropic markers *)
  let request =
    {
      (Provider_alibaba.default_messages_request ~model:"qwen3-coder"
         [ Provider_alibaba.Messages_user "hi" ])
      with
      Provider_alibaba.system = [ "base" ];
      tools = [ tool "read" ];
      cache = Some (obj ~ttl:"1h" ());
    }
  in
  match Provider_alibaba.messages_body request with
  | Error e -> failwith e.message
  | Ok body ->
      check "alibaba messages markers"
        (ttl_of (List.hd (array_field "system" body)) = Some "1h"
        && ttl_of (List.hd (array_field "tools" body)) = Some "1h"
        && ttl_of
             (List.hd
                (content_blocks (List.hd (array_field "messages" body))))
           = Some "1h")

let () = print_endline "test_cache_wire ok"
