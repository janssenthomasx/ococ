(* Free request-body audit assertions: field-level alignment with
   openai-chat.ts / open-responses.ts / anthropic-messages.ts and the
   statelessResponses provider defaults. Mock only, no network. *)

open Ocaml_opencode_lib

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let tool : Provider_openai.tool =
  {
    name = "read";
    description = "Read";
    input_schema = Message.Object [ ("type", Message.String "object") ];
    async_ = None;
    native = None;
    freeform = None;
  }

let () =
  (* Chat: opencode gateway baseURL -> max_completion_tokens, no store,
     strict:false tools, stream_options include_usage. *)
  let chat =
    Provider_openai.body
      {
        (Provider_openai.default_request ~provider:"opencode"
           ~model:"deepseek-v4.1-flash-free"
           [ Provider_openai.User "hi" ])
        with
        Provider_openai.base_url = "https://opencode.ai/inference/openai/v1";
        tools = [ tool ];
        max_tokens = Some 32000;
      }
  in
  assert (field "max_completion_tokens" chat = Some (Message.Int 32000));
  assert (field "max_tokens" chat = None);
  assert (field "store" chat = None);
  assert (field "temperature" chat = None);
  assert (field "tool_choice" chat = None);
  assert (field "parallel_tool_calls" chat = None);
  assert (field "prompt_cache_key" chat = None);
  (match field "tools" chat with
   | Some (Message.Array [ Message.Object fields ]) -> (
       match List.assoc_opt "function" fields with
       | Some fn -> assert (field "strict" fn = Some (Message.Bool false))
       | None -> assert false)
   | _ -> assert false);
  (* Chat: nvidia/deepseek style -> max_tokens, no strict. *)
  let chat2 =
    Provider_openai.body
      {
        (Provider_openai.default_request ~provider:"nvidia" ~model:"m"
           [ Provider_openai.User "hi" ])
        with
        Provider_openai.base_url = "https://integrate.api.nvidia.com/v1";
        tools = [ tool ];
        max_tokens = Some 2048;
        parallel_tool_calls = Some false;
      }
  in
  assert (field "max_tokens" chat2 = Some (Message.Int 2048));
  assert (field "max_completion_tokens" chat2 = None);
  assert (field "parallel_tool_calls" chat2 = Some (Message.Bool false));
  (match field "tools" chat2 with
   | Some (Message.Array [ Message.Object fields ]) -> (
       match List.assoc_opt "function" fields with
       | Some fn -> assert (field "strict" fn = None)
       | None -> assert false)
   | _ -> assert false);
  (* Chat: openai provider -> explicit store:false. *)
  let chat3 =
    Provider_openai.body
      (Provider_openai.default_request ~provider:"openai" ~model:"gpt-5"
         [ Provider_openai.User "hi" ])
  in
  assert (field "store" chat3 = Some (Message.Bool false));
  (* Responses defaults as wired by runner: store false + include
     encrypted reasoning (statelessResponses). *)
  let responses =
    Provider_responses.body
      {
        (Provider_responses.default_request ~provider:"opencode"
           ~model:"muse-ember-1.1-free" [ Provider_openai.User "hi" ])
        with
        Provider_responses.tools = [ tool ];
        max_output_tokens = Some 131072;
        prompt_cache_key = Some (String.make 64 'a');
        options =
          {
            Provider_responses.default_options with
            store = Some false;
            include_ = Some [ "reasoning.encrypted_content" ];
          };
      }
  in
  assert (field "store" responses = Some (Message.Bool false));
  assert (
    field "include" responses
    = Some (Message.Array [ Message.String "reasoning.encrypted_content" ]));
  assert (field "max_output_tokens" responses = Some (Message.Int 131072));
  assert (field "temperature" responses = None);
  assert (field "service_tier" responses = None);
  assert (field "metadata" responses = None);
  (* Anthropic: auto cache breakpoints last tool / system / tail,
     metadata + service_tier + output_config effort passthrough. *)
  let anthropic =
    Provider_anthropic.body
      {
        (Provider_anthropic.default_request ~model:"claude-free"
           [ Provider_anthropic.User "hi" ])
        with
        Provider_anthropic.system = [ "sys" ];
        tools = [ tool ];
        max_tokens = Some 32000;
        service_tier = Some "auto";
        output_effort = Some "high";
        metadata =
          Some (Message.Object [ ("user_id", Message.String "u1") ]);
      }
  in
  assert (field "service_tier" anthropic = Some (Message.String "auto"));
  (match field "output_config" anthropic with
   | Some oc -> assert (field "effort" oc = Some (Message.String "high"))
   | None -> assert false);
  (match field "system" anthropic with
   | Some (Message.Array [ block ]) ->
       assert (field "cache_control" block <> None)
   | _ -> assert false);
  (match field "tools" anthropic with
   | Some (Message.Array [ tool_obj ]) ->
       assert (field "cache_control" tool_obj <> None)
   | _ -> assert false);
  (match field "messages" anthropic with
   | Some (Message.Array [ message ]) -> (
       match field "content" message with
       | Some (Message.Array [ block ]) ->
           assert (field "cache_control" block <> None)
       | _ -> assert false)
   | _ -> assert false);
  print_endline "test_free_audit_body ok"
