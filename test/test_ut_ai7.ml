(* Ported from opencode packages/ai/test (read as text only):
   loop-steps.test.ts (all 7 cases), tool-updates.test.ts
   Message.tools + planToolUpdates (all pure cases), and
   api.test.ts Api.with / variants / Api.make / context.apiKey.
   The Effect/HTTP harness becomes direct calls on Ai_loop /
   Tool_updates / Api_with with the same assertions. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s

let json_eq name expected actual =
  check name (Json.to_string expected = Json.to_string actual)

(* ---------- loop-steps.test.ts ---------- *)

let call id name ?provider_executed input : Ai_loop.tool_call =
  {
    id;
    name;
    namespace = None;
    input;
    provider_executed;
    native = None;
  }

let step events =
  {
    Ai_loop.message = Ai_loop.assistant events;
    finish_reason = "tool-calls";
    usage = None;
  }

let read_call = call "call-1" "read_file" (j {|{"path":"a.txt"}|})
let hosted = call "call-2" "web_search" ~provider_executed:true (j {|{}|})

let invalid : Ai_loop.tool_input_error =
  { id = "call-4"; name = "read_file"; namespace = None; raw = {|{"path": "a|} }

let () =
  (* pendingCalls: client calls, provider-executed skipped *)
  let pending =
    Ai_loop.pending_calls
      (step [ Tool_call read_call; Tool_call hosted ])
      []
  in
  check "pending ids"
    (List.map (fun (p : Ai_loop.pending_call) -> p.call.id) pending
    = [ "call-1" ]);
  (* invalid JSON input: error + empty replayed call *)
  let pending = Ai_loop.pending_calls (step []) [ invalid ] in
  (match pending with
  | [ item ] ->
      check "invalid call shape"
        (item.call.id = "call-4" && item.call.name = "read_file"
        && Json.to_string item.call.input = "{}");
      check "invalid error text"
        (item.error
        = Some
            {|Invalid tool arguments: the input is not valid JSON. Received: {"path": "a|})
  | _ -> failwith "FAIL: invalid pending count");
  (* output token limit: nothing pending *)
  let cut_off =
    { (step [ Tool_call read_call ]) with finish_reason = "length" }
  in
  check "length pending empty" (Ai_loop.pending_calls cut_off [ invalid ] = []);
  (* nextRequest appends assistant + one tool message per call *)
  let request =
    Ai_loop.request ~model_id:"fictional-model" ~provider:"fixture"
      [ Ai_loop.user "Read the file." ]
  in
  let response = step [ Tool_call read_call ] in
  let results : Ai_loop.dispatch_result list =
    [ { result = j {|{"type":"text","value":"hello"}|}; events = [] } ]
  in
  let next =
    Ai_loop.next_request request response
      [ { call = read_call; error = None } ]
      results
  in
  check "next roles"
    (List.map (fun (m : Ai_loop.message) -> m.role) next.messages
    = [ "user"; "assistant"; "tool" ]);
  check "next assistant is response message"
    (List.nth next.messages 1 == response.message);
  let tool_msg = List.nth next.messages 2 in
  check "tool message fields"
    (tool_msg.tool_id = Some "call-1" && tool_msg.tool_name = Some "read_file"
    && tool_msg.tool_result = Some (j {|{"type":"text","value":"hello"}|}));
  (* forced toolChoice resets; replayed call joins assistant content *)
  let request =
    Ai_loop.request ~model_id:"fictional-model" ~provider:"fixture"
      ~tool_choice:{ kind = "required"; disable_parallel = Some true }
      [ Ai_loop.user "Read the file." ]
  in
  let response = step [] in
  let calls = Ai_loop.pending_calls response [ invalid ] in
  let results : Ai_loop.dispatch_result list =
    [ { result = j {|{"type":"error","value":"bad"}|}; events = [] } ]
  in
  let next = Ai_loop.next_request request response calls results in
  check "toolChoice reset to auto"
    (next.tool_choice
    = Some { Ai_loop.kind = "auto"; disable_parallel = Some true });
  check "assistant content is replayed call"
    ((List.nth next.messages 1).content
    = [ Ai_loop.Tool_call (List.hd calls).call ]);
  (* addUsage: sums counts, latest context size *)
  let total =
    Ai_loop.add_usage
      (Some
         {
           Ai_loop.empty_usage with
           input_tokens = Some 10.;
           output_tokens = Some 2.;
           context_tokens = Some 12.;
         })
      (Some
         {
           Ai_loop.empty_usage with
           input_tokens = Some 20.;
           context_tokens = Some 34.;
         })
  in
  (match total with
  | Some total ->
      check "usage sums"
        (total.input_tokens = Some 30. && total.output_tokens = Some 2.
        && total.context_tokens = Some 34.)
  | None -> failwith "FAIL: usage none");
  (* addUsage: media meters, web searches, experimental key by key *)
  let total =
    Ai_loop.add_usage
      (Some
         {
           Ai_loop.empty_usage with
           web_searches = Some 1.;
           image =
             Some
               {
                 input = Some [ ("tokens", Some 258.) ];
                 output = None;
               };
           audio =
             Some
               { input = None; output = Some [ ("seconds", Some 2.) ] };
           experimental = Some [ ("inputCharacters", Some 20.) ];
         })
      (Some
         {
           Ai_loop.empty_usage with
           web_searches = Some 2.;
           image =
             Some
               {
                 input = Some [ ("tokens", Some 10.); ("images", Some 1.) ];
                 output = Some [ ("images", Some 2.) ];
               };
           video =
             Some
               { input = None; output = Some [ ("seconds", Some 4.) ] };
           experimental =
             Some
               [ ("inputCharacters", Some 5.); ("planCredits", Some 3.) ];
         })
  in
  (match total with
  | Some total ->
      check "web searches" (total.web_searches = Some 3.);
      check "image flow"
        (total.image
        = Some
            {
              Ai_loop.input =
                Some [ ("tokens", Some 268.); ("images", Some 1.) ];
              output = Some [ ("images", Some 2.) ];
            });
      check "audio flow kept"
        (total.audio
        = Some
            {
              Ai_loop.input = None;
              output = Some [ ("seconds", Some 2.) ];
            });
      check "video flow"
        (total.video
        = Some
            {
              Ai_loop.input = None;
              output = Some [ ("seconds", Some 4.) ];
            });
      check "experimental sums"
        (total.experimental
        = Some
            [ ("inputCharacters", Some 25.); ("planCredits", Some 3.) ])
  | None -> failwith "FAIL: usage meters none");
  (* addUsage cost/native rules from loop.ts *)
  let total =
    Ai_loop.add_usage
      (Some
         {
           Ai_loop.empty_usage with
           cost = Some (1.5, "provider");
           native = Some (j {|{"a":1}|});
         })
      (Some
         {
           Ai_loop.empty_usage with
           cost = Some (2.5, "estimate");
           native = Some (j {|{"b":2}|});
         })
  in
  (match total with
  | Some total ->
      check "cost estimate wins" (total.cost = Some (4., "estimate"));
      check "native dropped" (total.native = None)
  | None -> failwith "FAIL: usage cost none");
  check "addUsage undefined sides"
    (Ai_loop.add_usage None None = None
    && Ai_loop.add_usage (Some Ai_loop.empty_usage) None
       = Some Ai_loop.empty_usage)

(* ---------- tool-updates.test.ts (pure) ---------- *)

let define name ?(description = name ^ " tool") () =
  Tool_updates.define name description (j {|{"type":"object"}|})

let read = define "read" ()
let edit = define "edit" ()
let write = define "write" ()
let jira = define "jira" ()
let lookup = define "lookup" ~description:"Look something up." ()

let names (req : Ai_loop.request) =
  List.map Tool_updates.entry_name req.tools

let markers (req : Ai_loop.request) =
  List.filter_map
    (fun (msg : Ai_loop.message) ->
      if msg.role = "system" then msg.tools else None)
    req.messages

let marker_names req =
  List.map
    (fun (changes : Ai_loop.tool_changes) ->
      (List.map Tool_updates.entry_name changes.add, changes.remove))
    (markers req)

(* anthropic encoding covers all three kinds *)
let plan ?updates ~tools messages =
  Ai_loop.plan_tool_updates
    (Ai_loop.request ~model_id:"claude-opus-5" ~provider:"anthropic" ~tools
       ?tool_updates:updates
       ~encoding_kinds:[ "add"; "remove"; "replace" ]
       messages)

let () =
  (* Message.tools: empty system message, changes stored *)
  let msg = Ai_loop.tools_message ~add:[ write ] () in
  check "tools message shape"
    (msg.role = "system" && msg.content = []
    && msg.tools = Some { Ai_loop.add = [ write ]; remove = [] });
  let msg =
    Ai_loop.tools_message ~add:[ lookup ]
      ~remove:[ "lookup"; "read"; "edit" ]
      ()
  in
  check "removals stored as names"
    (Option.map (fun (c : Ai_loop.tool_changes) -> c.remove) msg.tools
    = Some [ "lookup"; "read"; "edit" ]);
  check "plain system has no tools" ((Ai_loop.system "Note.").tools = None);
  (* folds every marker in history order without in-place changes:
     chat encoding has no tool updates *)
  let result =
    Ai_loop.plan_tool_updates
      (Ai_loop.request ~model_id:"gpt-4.1-mini" ~provider:"openai"
         ~tools:[ read; edit; lookup ]
         ~tool_updates:[ "add"; "remove"; "replace" ]
         [
           Ai_loop.user "One.";
           Ai_loop.tools_message
             ~add:[ write; define "edit" ~description:"edit v2" () ]
             ();
           Ai_loop.user "Two.";
           Ai_loop.tools_message ~remove:[ "lookup"; "read" ] ();
           {
             (Ai_loop.system "Tools changed.") with
             tools =
               Some
                 {
                   add = [ define "read" ~description:"read v2" () ];
                   remove = [];
                 };
           };
         ])
  in
  check "folded tools order"
    (result.tools
    = [
        define "edit" ~description:"edit v2" ();
        write;
        define "read" ~description:"read v2" ();
      ]);
  check "folded messages"
    (List.map
       (fun (m : Ai_loop.message) ->
         ( m.role,
           match m.content with [ Ai_loop.Text text ] -> text | _ -> "" ))
       result.messages
    = [ ("user", "One."); ("user", "Two."); ("system", "Tools changed.") ]);
  (* identity without markers *)
  let plain =
    Ai_loop.request ~model_id:"claude-opus-5" ~provider:"anthropic"
      ~tools:[ read ] ~tool_updates:[ "add"; "remove"; "replace" ]
      ~encoding_kinds:[ "add"; "remove"; "replace" ]
      [ Ai_loop.user "hi" ]
  in
  check "identity without markers" (Ai_loop.plan_tool_updates plain == plain);
  (* updates table *)
  let history =
    [
      Ai_loop.user "One.";
      Ai_loop.tools_message ~add:[ jira ] ();
      Ai_loop.user "Two.";
      Ai_loop.tools_message ~remove:[ "edit" ] ();
      Ai_loop.user "Three.";
      Ai_loop.tools_message ~add:[ write ] ();
      Ai_loop.user "Four.";
      Ai_loop.tools_message
        ~add:[ define "read" ~description:"read v2" () ]
        ();
    ]
  in
  let cases =
    [
      (None, [ "read"; "jira"; "write" ], []);
      (Some [], [ "read"; "jira"; "write" ], []);
      (Some [ "add" ], [ "read"; "jira"; "write" ], []);
      (Some [ "add"; "remove" ], [ "read"; "jira"; "write" ], []);
      ( Some [ "add"; "replace" ],
        [ "read"; "jira" ],
        [ ([ "write" ], []); ([ "read" ], []) ] );
      ( Some [ "remove"; "replace" ],
        [ "read"; "jira"; "write" ],
        [ ([ "read" ], []) ] );
      ( Some [ "add"; "remove"; "replace" ],
        [ "read"; "edit" ],
        [
          ([ "jira" ], []);
          ([], [ "edit" ]);
          ([ "write" ], []);
          ([ "read" ], []);
        ] );
    ]
  in
  List.iteri
    (fun i (updates, tools, kept) ->
      let result = plan ?updates ~tools:[ read; edit ] history in
      check
        (Printf.sprintf "updates table %d tools" i)
        (names result = tools);
      check
        (Printf.sprintf "updates table %d markers" i)
        (marker_names result = kept))
    cases;
  (* additions after the last removal stay in place with add only *)
  let result =
    plan ~updates:[ "add" ] ~tools:[ read; edit ]
      (List.filteri (fun i _ -> i < 6) history)
  in
  check "add-only tools" (names result = [ "read"; "jira" ]);
  check "add-only markers" (marker_names result = [ ([ "write" ], []) ]);
  (* re-adding a removed tool counts as replacement *)
  let result =
    plan ~updates:[ "add"; "remove" ] ~tools:[ read; edit ]
      [
        Ai_loop.user "One.";
        Ai_loop.tools_message ~remove:[ "edit" ] ();
        Ai_loop.user "Two.";
        Ai_loop.tools_message ~add:[ edit ] ();
      ]
  in
  check "re-add folded" (names result = [ "read"; "edit" ] && markers result = []);
  (* remove+add same name in one marker is a replacement *)
  let v2 = define "edit" ~description:"edit v2" () in
  let messages =
    [
      Ai_loop.user "One.";
      Ai_loop.tools_message ~add:[ v2 ] ~remove:[ "edit" ] ();
    ]
  in
  check "same-marker replace kept"
    (marker_names (plan ~updates:[ "replace" ] ~tools:[ read; edit ] messages)
    = [ ([ "edit" ], []) ]);
  check "same-marker remove folded"
    (markers (plan ~updates:[ "remove" ] ~tools:[ read; edit ] messages) = []);
  (* unknown removals and no-op markers drop *)
  let result =
    plan ~updates:[ "add"; "remove"; "replace" ] ~tools:[ read; edit ]
      [
        Ai_loop.user "One.";
        Ai_loop.tools_message ~remove:[ "ghost"; "edit" ] ();
        Ai_loop.tools_message ~remove:[ "ghost" ] ();
        Ai_loop.tools_message ();
      ]
  in
  check "unknown removal tools" (names result = [ "read"; "edit" ]);
  check "unknown removal roles"
    (List.map (fun (m : Ai_loop.message) -> m.role) result.messages
    = [ "user"; "system" ]);
  check "unknown removal markers"
    (marker_names result = [ ([], [ "edit" ]) ]);
  (* markers before the conversation fold into the leading declaration *)
  let result =
    plan ~updates:[ "add"; "remove"; "replace" ] ~tools:[ read; edit ]
      [
        Ai_loop.tools_message ~add:[ jira ] ~remove:[ "read" ] ();
        Ai_loop.user "One.";
      ]
  in
  check "leading fold tools" (names result = [ "edit"; "jira" ]);
  check "leading fold messages"
    (List.map (fun (m : Ai_loop.message) -> m.role) result.messages
    = [ "user" ]);
  (* redefining a namespace without some tools counts as removal *)
  let ns tools = Tool_updates.namespace "jira" tools in
  let request updates =
    plan ~updates ~tools:[ ns [ read; edit ] ]
      [
        Ai_loop.user "One.";
        Ai_loop.tools_message ~add:[ ns [ read ] ] ();
      ]
  in
  check "namespace shrink needs remove"
    (markers (request [ "add"; "replace" ]) = []
    && List.length (markers (request [ "add"; "remove"; "replace" ])) = 1);
  (* flattenTools / withdrawnTools *)
  let flat =
    Tool_updates.flatten_tools
      [ ns [ read; Tool_updates.namespace "sub" [ edit ] ]; write ]
  in
  check "flatten names"
    (List.map (fun (d : Tool_updates.definition) -> d.name) flat
    = [ "jira_read"; "jira_sub_edit"; "write" ]);
  check "withdrawn"
    (Tool_updates.withdrawn_tools [ ns [ read; edit ] ] [ ns [ read ] ]
    = [ "jira_edit" ])

(* ---------- api.test.ts ---------- *)

let chat_api =
  Api_with.make_api ~name:"chat-completions" ~protocol:"chat-completions"
    ~path:"/chat/completions" ()

let host_patch =
  {
    Api_with.empty_patch with
    p_base_url = Some (Some "https://api.deepseek.com/v1");
    p_auth = Some (Api_with.Bearer "fixture");
    p_metadata_key = Some "deepseek";
  }

let () =
  (* with returns a copy that sends to the host it names *)
  let api = Api_with.with_language chat_api host_patch in
  check "original baseURL unset" (chat_api.base_url = None);
  check "copy is distinct" (api != chat_api);
  check "protocol kept" (api.protocol = chat_api.protocol);
  check "host url"
    (Api_with.request_url api
    = Ok "https://api.deepseek.com/v1/chat/completions");
  check "bearer auth" (api.auth = Some (Api_with.Bearer "fixture"));
  (* merges capabilities, compatibility and options over the API's *)
  let api =
    {
      chat_api with
      capabilities =
        Some
          (Api_with.Fixed
             (j {|{"store":false,"tools":{"strict":true}}|}));
    }
  in
  let api =
    Api_with.with_language api
      {
        Api_with.empty_patch with
        p_capabilities =
          Some (Api_with.Fixed (j {|{"tools":{"choice":["auto"]}}|}));
        p_compatibility =
          Some (Api_with.Fixed (j {|{"maxTokensField":"max_tokens"}|}));
      }
  in
  let api =
    Api_with.with_language api
      {
        Api_with.empty_patch with
        p_compatibility =
          Some (Api_with.Fixed (j {|{"reasoningField":"reasoning"}|}));
        p_options = Some (Api_with.Fixed (j {|{"native":{"a":1}}|}));
      }
  in
  let api =
    Api_with.with_language api
      {
        Api_with.empty_patch with
        p_options =
          Some
            (Api_with.By_model
               (fun model_id ->
                 Some
                   (Json.Object
                      [ ("native", Json.Object [ ("b", Json.String model_id) ]) ])));
      }
  in
  (match api.capabilities with
  | Some (Api_with.Fixed capabilities) ->
      json_eq "capabilities merged"
        (j {|{"store":false,"tools":{"strict":true,"choice":["auto"]}}|})
        capabilities
  | _ -> failwith "FAIL: capabilities shape");
  (match api.compatibility with
  | Some (Api_with.Fixed compatibility) ->
      json_eq "compatibility merged"
        (j {|{"maxTokensField":"max_tokens","reasoningField":"reasoning"}|})
        compatibility
  | _ -> failwith "FAIL: compatibility shape");
  (match Api_with.model_options api "m" with
  | Some options ->
      json_eq "options merged by model" (j {|{"native":{"a":1,"b":"m"}}|})
        options
  | None -> failwith "FAIL: options none");
  (* sends the API's query and headers *)
  let api = { chat_api with headers = [ ("x-version", "1") ] } in
  let api =
    Api_with.with_language api
      { host_patch with p_query = Some [ ("v", Some "2") ] }
  in
  check "query url"
    (Api_with.request_url api
    = Ok "https://api.deepseek.com/v1/chat/completions?v=2");
  check "headers kept" (api.headers = [ ("x-version", "1") ]);
  (* merges query params, ignores explicit undefined across chained with *)
  let base =
    Api_with.with_language chat_api
      {
        host_patch with
        p_query = Some [ ("api-version", Some "2025-01-01") ];
      }
  in
  let chained =
    Api_with.with_language
      (Api_with.with_language base
         { Api_with.empty_patch with p_query = Some [ ("trace", Some "1") ] })
      {
        Api_with.empty_patch with
        p_base_url = Some None;
        p_metadata_key = Some "custom";
      }
  in
  check "chained query url"
    (Api_with.request_url chained
    = Ok
        "https://api.deepseek.com/v1/chat/completions?api-version=2025-01-01&trace=1");
  check "undefined baseURL ignored"
    (chained.base_url = Some "https://api.deepseek.com/v1");
  check "metadata key replaced" (chained.metadata_key = Some "custom");
  (* deferred base URL read at send; missing fails InvalidRequest *)
  let lazy_api =
    Api_with.with_language chat_api
      {
        host_patch with
        p_base_url = None;
        p_base_url_lazy = Some (fun () -> "https://lazy.test/v1");
      }
  in
  check "lazy base url"
    (Api_with.request_url lazy_api
    = Ok "https://lazy.test/v1/chat/completions");
  check "missing baseURL error"
    (Api_with.compile_http ~provider:"deepseek" chat_api
    = Error
        ("InvalidRequest", "deepseek/chat-completions needs a baseURL"));
  (* a spread variant keeps the parent's codec, changes what it names *)
  let variant = { chat_api with name = "chat-v2"; path = "/v2/chat" } in
  check "variant protocol" (variant.protocol = chat_api.protocol);
  let variant = Api_with.with_language variant host_patch in
  check "variant url"
    (Api_with.request_url variant
    = Ok "https://api.deepseek.com/v1/v2/chat");
  (* Api.make streams the function's events, normalized request *)
  let echo =
    Api_with.make_api ~name:"echo" ~protocol:"echo"
      ~custom_stream:(fun req _api_key ->
        [
          Ai_loop.Text_delta
            (Printf.sprintf "%s:%d" req.model_id (List.length req.messages));
          Ai_loop.Finish { reason = "stop"; usage = None };
        ])
      ()
  in
  let request =
    Ai_loop.request ~model_id:"echo-1" ~provider:"local"
      [ Ai_loop.user "hi" ]
  in
  let no_env _ = None in
  (match Api_with.run_custom ~env:no_env echo Api_with.No_source None request with
  | Ok events ->
      check "custom events"
        (events
        = [
            Ai_loop.Text_delta "echo-1:1";
            Ai_loop.Finish { reason = "stop"; usage = None };
          ])
  | Error (_, message) -> failwith ("FAIL: custom stream " ^ message));
  (* compile: name, protocol, metadata key defaults to provider, body *)
  let name, protocol, metadata_key, body =
    Api_with.compile_custom ~provider:"local" echo request
  in
  check "compile custom"
    (name = "echo" && protocol = "echo" && metadata_key = "local");
  json_eq "compile body" (j {|{"messages":[{"role":"user"}]}|}) body;
  (* unfinished custom stream fails incomplete-stream *)
  let unfinished =
    Api_with.make_api ~name:"unfinished" ~protocol:"unfinished"
      ~custom_stream:(fun _ _ -> [ Ai_loop.Text_delta "x" ])
      ()
  in
  check "incomplete stream"
    (Api_with.run_custom ~env:no_env unfinished Api_with.No_source None
       request
    = Error ("Provider", "incomplete-stream"));
  (* normalize: system messages become <system-update> user text *)
  let normalized =
    Api_with.normalize
      (Ai_loop.request ~model_id:"m" ~provider:"local"
         [
           Ai_loop.system "Be <careful> & kind.";
           Ai_loop.user "hi";
           Ai_loop.tools_message ~add:[ write ] ();
         ])
  in
  check "normalize roles"
    (List.map (fun (m : Ai_loop.message) -> m.role) normalized.messages
    = [ "user"; "user" ]);
  check "normalize system update text"
    ((List.hd normalized.messages).content
    = [
        Ai_loop.Text
          "<system-update>\nBe &lt;careful&gt; &amp; kind.\n</system-update>";
      ]);
  check "normalize folds tools" (names normalized = [ "write" ]);
  (* context.apiKey resolution *)
  let capture =
    Api_with.make_api ~name:"capture" ~protocol:"capture"
      ~custom_stream:(fun _ api_key ->
        (match api_key with
        | Some key -> [ Ai_loop.Text_delta key ]
        | None -> [])
        @ [ Ai_loop.Finish { reason = "stop"; usage = None } ])
      ()
  in
  let read_key ?(env = no_env) source request_key =
    match
      Api_with.run_custom ~env capture source request_key
        (Ai_loop.request ~model_id:"m" ~provider:"local"
           [ Ai_loop.user "hi" ])
    with
    | Ok (Ai_loop.Text_delta key :: _) -> Ok (Some key)
    | Ok _ -> Ok None
    | Error (tag, _) -> Error tag
  in
  check "provider key"
    (read_key (Api_with.Key_source "sk-bare") None = Ok (Some "sk-bare"));
  check "request key wins"
    (read_key (Api_with.Key_source "sk-provider") (Some "sk-request")
    = Ok (Some "sk-request"));
  let env = function
    | "CUSTOM_FALLBACK_KEY" -> Some "sk-env"
    | _ -> None
  in
  check "env fallback"
    (read_key ~env
       (Api_with.Env_source [ "CUSTOM_PRIMARY_KEY"; "CUSTOM_FALLBACK_KEY" ])
       None
    = Ok (Some "sk-env"));
  check "env unset undefined"
    (read_key
       (Api_with.Env_source [ "CUSTOM_PRIMARY_KEY"; "CUSTOM_FALLBACK_KEY" ])
       None
    = Ok None);
  check "empty explicit key fails"
    (read_key (Api_with.Key_source "") None = Error "Authentication");
  check "redacted explicit key fails"
    (read_key (Api_with.Key_source "<redacted>") None
    = Error "Authentication");
  check "empty request key fails"
    (read_key (Api_with.Key_source "sk-provider") (Some "")
    = Error "Authentication");
  check "redacted request key fails"
    (read_key (Api_with.Key_source "sk-provider") (Some "<redacted>")
    = Error "Authentication");
  check "keyless undefined"
    (read_key Api_with.Keyless_source None = Ok None);
  check "authToken undefined"
    (read_key Api_with.Token_source None = Ok None);
  check "sigv4/custom undefined"
    (read_key Api_with.Custom_source None = Ok None);
  check "bare undefined" (read_key Api_with.No_source None = Ok None);
  print_endline "test_ut_ai7 ok"
