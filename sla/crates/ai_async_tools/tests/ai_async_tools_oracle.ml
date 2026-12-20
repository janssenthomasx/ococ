(* Differential oracle for lib/ai_async_tools.ml. *)

open Ai_async_tools

let render_part = function
  | Text s -> "text[" ^ s ^ "]"
  | Tool_call c ->
      Printf.sprintf "call(%s,%s,%s,%s,%b)" c.id c.name
        (Json.to_string c.input)
        (Option.value c.native_item_id ~default:"-")
        c.native_async
  | Tool_result r ->
      Printf.sprintf "result(%s,%s,%s,%s,%b)" r.id r.name
        (Json.to_string r.result) r.result_type r.running

let render_message m =
  m.role ^ ":[" ^ String.concat "|" (List.map render_part m.content) ^ "]"

let render_messages ms = String.concat ";" (List.map render_message ms)

let rec render_tool = function
  | Tool t ->
      Printf.sprintf "tool(%s,%s,%s,%s)" t.name t.description
        (Json.to_string t.input_schema)
        (match t.async_ with
         | Some true -> "some-true"
         | Some false -> "some-false"
         | None -> "none")
  | Namespace ns ->
      "ns(" ^ ns.name ^ ",["
      ^ String.concat "|" (List.map render_tool ns.tools)
      ^ "])"

let render_tools ts = String.concat ";" (List.map render_tool ts)

let call ?(native_item_id = None) ?(native_async = false) id name input =
  Tool_call { id; name; input; native_item_id; native_async }

let result ?(result_type = "text") ?(running = false) id name res =
  Tool_result { id; name; result = res; result_type; running }

let msg role content = { role; content }

let tool ?(async_ = None) name =
  Tool
    {
      name;
      description = "d-" ^ name;
      input_schema = Json.Object [ ("type", Json.String "object") ];
      async_;
    }

let jstr s = Json.String s
let jnum n = Json.Number (string_of_int n)

let () =
  Printf.printf "enabled %b %b %b %b\n"
    (async_tools_enabled ~protocol_async_tools:true ~model_async:true)
    (async_tools_enabled ~protocol_async_tools:true ~model_async:false)
    (async_tools_enabled ~protocol_async_tools:false ~model_async:true)
    (async_tools_enabled ~protocol_async_tools:false ~model_async:false);
  Printf.printf "has_async empty=%b plain=%b somefalse=%b nested=%b nsempty=%b\n"
    (has_async [])
    (has_async [ tool "a" ])
    (has_async [ tool ~async_:(Some false) "a" ])
    (has_async
       [ Namespace { name = "n"; tools = [ Namespace { name = "m"; tools = [ tool ~async_:(Some true) "x" ] } ] } ])
    (has_async [ Namespace { name = "n"; tools = [] } ]);
  Printf.printf "ordinary %s\n"
    (render_tools
       (ordinary
          [
            tool ~async_:(Some true) "a";
            tool "b";
            Namespace
              { name = "n"; tools = [ tool ~async_:(Some false) "c"; tool "d" ] };
          ]));
  let fold_case name messages =
    Printf.printf "%s %s\n" name (render_messages (fold_results messages))
  in
  fold_case "fold_none"
    [ msg "assistant" [ call "c1" "t" (jstr "in") ]; msg "tool" [ result "c1" "t" (jstr "out") ] ];
  fold_case "fold_basic"
    [
      msg "assistant" [ call "c1" "t" (jstr "in") ];
      msg "tool" [ result ~running:true "c1" "t" (jstr "running") ];
      msg "assistant" [ Text "thinking" ];
      msg "tool" [ result "c1" "t" (jstr "final") ];
    ];
  fold_case "fold_still_running"
    [
      msg "assistant" [ call "c1" "t" (jstr "in") ];
      msg "tool" [ result ~running:true "c1" "t" (jstr "running") ];
    ];
  fold_case "fold_dup_final"
    [
      msg "tool" [ result ~running:true "c1" "t" (jstr "running") ];
      msg "tool" [ result "c1" "t" (jstr "final1") ];
      msg "tool" [ result "c1" "t" (jstr "final2") ];
    ];
  fold_case "fold_dup_running"
    [
      msg "tool" [ result ~running:true "c1" "t" (jstr "run1") ];
      msg "tool" [ result ~running:true "c1" "t" (jstr "run2") ];
    ];
  fold_case "fold_final_first"
    [
      msg "tool" [ result "c1" "t" (jstr "early") ];
      msg "tool" [ result ~running:true "c1" "t" (jstr "running") ];
      msg "tool" [ result "c1" "t" (jstr "late") ];
    ];
  fold_case "fold_merge_assistants"
    [
      msg "assistant" [ Text "a1"; call "c1" "t" (jstr "in") ];
      msg "tool" [ result ~running:true "c1" "t" (jstr "running") ];
      msg "tool" [ result "c1" "t" (jstr "final") ];
      msg "tool" [ result "c1" "t" (jstr "dup") ];
      msg "assistant" [ Text "a2" ];
    ];
  fold_case "fold_no_merge_user"
    [
      msg "assistant" [ Text "a1" ];
      msg "tool" [ result ~running:true "c1" "t" (jstr "running") ];
      msg "tool" [ result "c1" "t" (jstr "dup") ];
      msg "user" [ Text "u1" ];
      msg "assistant" [ Text "a2" ];
    ];
  fold_case "fold_tool_text_kept"
    [
      msg "tool" [ result ~running:true "c1" "t" (jstr "running") ];
      msg "tool" [ Text "note"; result "c1" "t" (jstr "final") ];
    ];
  fold_case "fold_multi"
    [
      msg "tool"
        [
          result ~running:true "c1" "t1" (jstr "r1");
          result ~running:true "c2" "t2" (jstr "r2");
          result "c3" "t3" (jstr "plain");
        ];
      msg "tool" [ result "c2" "t2" (jstr "f2") ];
      msg "system" [ Text "sys" ];
      msg "tool" [ result "c1" "t1" (jstr "f1") ];
    ];
  fold_case "fold_system_between"
    [
      msg "assistant" [ Text "a1" ];
      msg "tool" [ result ~running:true "c1" "t" (jstr "running") ];
      msg "tool" [ result "c1" "t" (jstr "dup") ];
      msg "system" [ Text "sys" ];
      msg "assistant" [ Text "a2" ];
    ];
  let apply_case name ~enabled ~tools ~declared ~messages =
    let tools', messages' = apply_async_tools ~enabled ~tools ~declared ~messages in
    Printf.printf "%s tools=%s messages=%s\n" name (render_tools tools')
      (render_messages messages')
  in
  apply_case "apply_enabled" ~enabled:true
    ~tools:[ tool ~async_:(Some true) "a" ]
    ~declared:[ tool ~async_:(Some true) "a" ]
    ~messages:[ msg "tool" [ result ~running:true "c1" "a" (jstr "r") ] ];
  apply_case "apply_disabled_clean" ~enabled:false ~tools:[ tool "a" ]
    ~declared:[ tool "a" ]
    ~messages:[ msg "tool" [ result "c1" "a" (jstr "r") ] ];
  apply_case "apply_disabled_declared" ~enabled:false
    ~tools:[ tool ~async_:(Some true) "a" ]
    ~declared:[ tool ~async_:(Some true) "a" ]
    ~messages:[ msg "tool" [ result "c1" "a" (jstr "r") ] ];
  apply_case "apply_disabled_running" ~enabled:false
    ~tools:[ tool ~async_:(Some true) "a" ] ~declared:[ tool "a" ]
    ~messages:[ msg "tool" [ result ~running:true "c1" "a" (jstr "r") ] ];
  let norm_case name messages =
    Printf.printf "%s %s\n" name (render_messages (normalize_tool_history messages))
  in
  norm_case "norm_empty" [];
  norm_case "norm_missing_end"
    [ msg "assistant" [ call "c1" "t" (jstr "in") ] ];
  norm_case "norm_missing_before_user"
    [
      msg "assistant" [ call "c1" "t" (jstr "in") ];
      msg "user" [ Text "hi" ];
    ];
  norm_case "norm_running_answers"
    [
      msg "assistant" [ call "c1" "t" (jstr "in") ];
      msg "tool" [ result ~running:true "c1" "t" (jstr "running") ];
      msg "tool" [ result "c1" "t" (jstr "final") ];
      msg "user" [ Text "hi" ];
    ];
  norm_case "norm_dup_call"
    [
      msg "assistant" [ call "c1" "t1" (jstr "in") ];
      msg "assistant" [ call "c1" "t2" (jstr "in") ];
    ];
  norm_case "norm_two_calls_one_result"
    [
      msg "assistant" [ call "c1" "t1" (jstr "in"); call "c2" "t2" (jstr "in") ];
      msg "tool" [ result "c2" "t2" (jstr "out") ];
      msg "assistant" [ Text "next" ];
    ];
  norm_case "norm_unknown_result"
    [
      msg "assistant" [ call "c1" "t" (jstr "in") ];
      msg "tool" [ result "c9" "x" (jstr "out") ];
      msg "user" [ Text "hi" ];
    ];
  norm_case "norm_tool_then_assistant"
    [
      msg "assistant" [ call "c1" "t" (jstr "in") ];
      msg "tool" [ result "c1" "t" (jstr "out") ];
      msg "assistant" [ call "c2" "t" (jstr "in") ];
      msg "tool" [ result "c2" "t" (jstr "out") ];
    ];
  Printf.printf "result_output %s|%s|%s|%s|%s\n"
    (result_output { id = "c"; name = "t"; result = jstr "plain"; result_type = "text"; running = false })
    (result_output { id = "c"; name = "t"; result = Json.Object [ ("k", jnum 1) ]; result_type = "text"; running = false })
    (result_output { id = "c"; name = "t"; result = jnum 7; result_type = "error"; running = false })
    (result_output { id = "c"; name = "t"; result = jstr "quoted"; result_type = "json"; running = false })
    (result_output { id = "c"; name = "t"; result = Json.Array [ jstr "a" ]; result_type = "content"; running = false });
  Printf.printf "responses_tools_enabled %s\n"
    (Json.to_string
       (Json.Array
          (responses_tools ~enabled:true
             [
               tool ~async_:(Some true) "a";
               tool ~async_:(Some false) "b";
               tool "c";
               Namespace { name = "n"; tools = [ tool "d" ] };
             ])));
  Printf.printf "responses_tools_disabled %s\n"
    (Json.to_string
       (Json.Array
          (responses_tools ~enabled:false [ tool ~async_:(Some true) "a" ])));
  let resp_case name ~enabled messages =
    Printf.printf "%s %s\n" name
      (Json.to_string (Json.Array (responses_input ~enabled messages)))
  in
  resp_case "resp_enabled" ~enabled:true
    [
      msg "system" [ Text "sys" ];
      msg "user" [ Text "hi"; call "cx" "t" (jstr "in") ];
      msg "assistant"
        [
          Text "let me check";
          call ~native_item_id:(Some "item1") ~native_async:true "c1" "t1"
            (Json.Object [ ("q", jstr "x") ]);
          call "c2" "t2" (jstr "in2");
          result "c9" "t9" (jstr "stray");
        ];
      msg "tool"
        [
          result ~running:true "c1" "t1" (jstr "running");
          result "c2" "t2" (jstr "done");
        ];
      msg "assistant" [ call "c3" "t3" (jstr "in3") ];
      msg "tool" [ result ~running:true "c3" "t3" (jstr "running3") ];
    ];
  resp_case "resp_disabled" ~enabled:false
    [
      msg "assistant"
        [ call ~native_async:true "c1" "t1" (jstr "in") ];
      msg "tool" [ result ~running:true "c1" "t1" (jstr "running") ];
    ];
  resp_case "resp_empty" ~enabled:true [];
  let anth_case name messages =
    Printf.printf "%s %s\n" name
      (Json.to_string (Json.Array (anthropic_messages messages)))
  in
  anth_case "anth_basic"
    [
      msg "user" [ Text "hi" ];
      msg "assistant" [ Text "checking"; call "c1" "t" (Json.Object [ ("q", jnum 1) ]) ];
      msg "tool" [ result "c1" "t" (jstr "out") ];
    ];
  anth_case "anth_empty_last"
    [ msg "user" [ Text "hi" ]; msg "assistant" [] ];
  anth_case "anth_empty" [];
  anth_case "anth_single_tool"
    [ msg "tool" [ result ~result_type:"json" "c1" "t" (Json.Array [ jnum 1 ]) ] ];
  let native_case name item =
    let id, async_ = native_of_responses_item item in
    Printf.printf "%s id=%s async=%b\n" name
      (Option.value id ~default:"-") async_
  in
  native_case "native_full"
    (Json.Object [ ("id", jstr "item9"); ("async", Json.Bool true) ]);
  native_case "native_false"
    (Json.Object [ ("id", jstr "item9"); ("async", Json.Bool false) ]);
  native_case "native_str_async"
    (Json.Object [ ("async", jstr "yes") ]);
  native_case "native_num_id" (Json.Object [ ("id", jnum 3) ]);
  native_case "native_empty" (Json.Object []);
  native_case "native_nonobject" (jstr "x");
  Printf.printf "catalog %s %s %s %s %s\n"
    (match catalog_model_async ~provider:"openai" ~model_id:"gpt-6" with Some true -> "some-true" | Some false -> "some-false" | None -> "none")
    (match catalog_model_async ~provider:"openai" ~model_id:"gpt-6-mini" with Some true -> "some-true" | Some false -> "some-false" | None -> "none")
    (match catalog_model_async ~provider:"openai" ~model_id:"gpt-5" with Some true -> "some-true" | Some false -> "some-false" | None -> "none")
    (match catalog_model_async ~provider:"azure" ~model_id:"gpt-6" with Some true -> "some-true" | Some false -> "some-false" | None -> "none")
    (match catalog_model_async ~provider:"openai" ~model_id:"gpt-" with Some true -> "some-true" | Some false -> "some-false" | None -> "none");
  let settings flag =
    Some
      (Json.Object
         [ ("compatibility", Json.Object [ ("supportsAsyncTools", Json.Bool flag) ]) ])
  in
  let str_override =
    async_enabled_for ~protocol_async_tools:true ~provider:"openai"
      ~model_id:"gpt-6"
      ~settings:
        (Some
           (Json.Object
              [
                ( "compatibility",
                  Json.Object [ ("supportsAsyncTools", jstr "yes") ] );
              ]))
  in
  Printf.printf "enabled_for %b %b %b %b %b %b\n"
    (async_enabled_for_catalog ~catalog_async:(Some false) ~protocol_async_tools:true ~provider:"openai" ~model_id:"gpt-5" ~settings:(settings true))
    (async_enabled_for_catalog ~catalog_async:(Some true) ~protocol_async_tools:true ~provider:"openai" ~model_id:"gpt-6" ~settings:(settings false))
    (async_enabled_for_catalog ~catalog_async:(Some true) ~protocol_async_tools:true ~provider:"openai" ~model_id:"gpt-5" ~settings:None)
    (async_enabled_for_catalog ~catalog_async:None ~protocol_async_tools:true ~provider:"openai" ~model_id:"gpt-6" ~settings:None)
    (async_enabled_for_catalog ~catalog_async:None ~protocol_async_tools:false ~provider:"openai" ~model_id:"gpt-6" ~settings:(settings true))
    str_override;
  Printf.printf "names_array [%s]\n"
    (String.concat "|"
       (async_tool_names_of_settings
          (Some (Json.Object [ ("asyncTools", Json.Array [ jstr "a"; jnum 1; jstr "b" ]) ]))));
  Printf.printf "names_object [%s]\n"
    (String.concat "|"
       (async_tool_names_of_settings
          (Some
             (Json.Object
                [
                  ( "asyncTools",
                    Json.Object
                      [ ("a", Json.Bool true); ("b", Json.Bool false); ("c", jstr "yes") ] );
                ]))));
  Printf.printf "names_other [%s] [%s] [%s]\n"
    (String.concat "|" (async_tool_names_of_settings None))
    (String.concat "|"
       (async_tool_names_of_settings (Some (Json.Object [ ("asyncTools", jstr "a") ]))))
    (String.concat "|" (async_tool_names_of_settings (Some (jstr "x"))));
  let mark_case name ~async_names ~running_ids body =
    Printf.printf "%s %s\n" name
      (Json.to_string (mark_responses_body ~async_names ~running_ids body))
  in
  mark_case "mark_basic" ~async_names:[ "a" ] ~running_ids:[ "c2" ]
    (Json.Object
       [
         ( "tools",
           Json.Array
             [
               Json.Object [ ("name", jstr "a"); ("type", jstr "function") ];
               Json.Object [ ("name", jstr "b") ];
               Json.Object [ ("name", jstr "a"); ("async", Json.Bool false) ];
               jstr "notool";
             ] );
         ( "input",
           Json.Array
             [
               Json.Object
                 [ ("type", jstr "function_call"); ("name", jstr "a"); ("call_id", jstr "c1") ];
               Json.Object
                 [ ("type", jstr "function_call"); ("name", jstr "b"); ("call_id", jstr "c2") ];
               Json.Object
                 [ ("type", jstr "function_call"); ("name", jstr "b"); ("call_id", jstr "c3") ];
               Json.Object [ ("type", jstr "message"); ("name", jstr "a") ];
               Json.Object [ ("type", jstr "function_call") ];
               jnum 5;
             ] );
         ("model", jstr "gpt-6");
       ]);
  mark_case "mark_nonarray" ~async_names:[ "a" ] ~running_ids:[]
    (Json.Object [ ("tools", jstr "x"); ("input", Json.Object []) ]);
  mark_case "mark_nonobject" ~async_names:[ "a" ] ~running_ids:[] (jstr "body")
