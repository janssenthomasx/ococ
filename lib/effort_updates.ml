(* Effort updates, aligned with opencode packages/ai/src/effort-updates.ts
   plus the supportsEffortUpdates predicates and marker lowering in
   protocols/anthropic-messages.ts, protocols/openai-responses.ts,
   protocols/open-responses.ts, providers/amazon-bedrock.ts (Mantle),
   cache-policy.ts (tail breakpoint walks past markers) and
   tool-history.ts (system updates held until pending tool calls are
   answered). Changing the top-level reasoning effort invalidates the
   provider prompt cache; protocols with a native per-message update
   keep it frozen and lower Message.effort(...) markers instead, other
   routes strip them. *)

type message =
  | User of string
  | Assistant of string
  | Assistant_tool_call of { id : string; name : string }
  | Tool_result of { id : string; name : string; result : Message.json }
  | System of string
  | Effort of { effort : string option; previous : string option }

type protocol =
  | Anthropic_messages
  | Mantle_messages (* Bedrock Mantle Anthropic Messages *)
  | Wrapped_messages (* Alibaba/Meta/ZAI messages: Anthropic format, opt-in *)
  | Openai_responses
  | Open_responses (* opt-in only *)
  | Other (* e.g. Gemini: markers compile away *)

type request = {
  model_id : string;
  provider : string;
  api_name : string;
  protocol : protocol;
  updates_override : bool option;
  thinking : string option; (* native.thinking.type *)
  native_effort : string option;
    (* anthropic: native.effort / output_config.effort;
       responses: native.reasoningEffort *)
  format : Message.json option; (* anthropic output_config.format *)
  context_management : Message.json option;
  reasoning_mode : string option; (* native.reasoningMode *)
  body_reasoning_mode : string option; (* http.body.reasoning.mode *)
  persistent_reasoning : bool;
  cache_auto : bool;
  messages : message list;
}

let make_request ?(provider = "") ?(api_name = "") ?updates_override ?thinking
    ?native_effort ?format ?context_management ?reasoning_mode
    ?body_reasoning_mode ?(persistent_reasoning = false) ?(cache_auto = false)
    ~model_id ~protocol messages =
  {
    model_id;
    provider;
    api_name;
    protocol;
    updates_override;
    thinking;
    native_effort;
    format;
    context_management;
    reasoning_mode;
    body_reasoning_mode;
    persistent_reasoning;
    cache_auto;
    messages;
  }

let effort_update = function
  | Effort { effort; previous } -> Some (effort, previous)
  | _ -> None

let strip_effort_updates request =
  let messages =
    List.filter (fun m -> effort_update m = None) request.messages
  in
  if List.length messages = List.length request.messages then request
  else { request with messages }

(* claudeVersion (protocols/utils/claude-model.ts): accept gateway
   namespaces and Vertex suffixes without treating a snapshot date as a
   minor version. Regex: (?:^|[./])claude-([a-z]+)-(\d+)(?:[.-](\d{1,2}))?(?:$|[-:@])
   on the lowercased id. *)
let claude_version id =
  let id = String.lowercase_ascii id in
  let n = String.length id in
  let is_digit c = c >= '0' && c <= '9' in
  let is_alpha c = c >= 'a' && c <= 'z' in
  let starts_at i prefix =
    let m = String.length prefix in
    i + m <= n && String.sub id i m = prefix
  in
  let rec scan i =
    if i >= n then None
    else if
      (i = 0 || id.[i - 1] = '.' || id.[i - 1] = '/')
      && starts_at i "claude-"
    then (
      let j = ref (i + 7) in
      while !j < n && is_alpha id.[!j] do
        incr j
      done;
      if !j = i + 7 || !j >= n || id.[!j] <> '-' then scan (i + 1)
      else
        let family = String.sub id (i + 7) (!j - i - 7) in
        let k = ref (!j + 1) in
        while !k < n && is_digit id.[!k] do
          incr k
        done;
        if !k = !j + 1 then scan (i + 1)
        else
          let major =
            int_of_string (String.sub id (!j + 1) (!k - !j - 1))
          in
          (* optional minor: [.-](\d{1,2}) followed by ($|[-:@]); the
             regex backtracks to no-minor when that fails *)
          let minor, after =
            if !k < n && (id.[!k] = '.' || id.[!k] = '-') then
              let m = ref (!k + 1) in
              while !m < n && is_digit id.[!m] && !m - !k <= 2 do
                incr m
              done;
              if !m > !k + 1 && (!m >= n || id.[!m] = '-' || id.[!m] = ':' || id.[!m] = '@')
              then
                ( int_of_string (String.sub id (!k + 1) (!m - !k - 1)),
                  !m )
              else (0, !k)
            else (0, !k)
          in
          if after >= n || id.[after] = '-' || id.[after] = ':' || id.[after] = '@'
          then Some (family, major, minor)
          else scan (i + 1))
    else scan (i + 1)
  in
  scan 0

let is_thinking_off = function
  | Some ("disabled" | "between_tools") -> true
  | _ -> false

(* Per-turn effort started with Claude Opus 5 and every Claude 5.1
   model; later versions of any family inherit it. *)
let supports_anthropic request =
  if is_thinking_off request.thinking then false
  else
    match request.updates_override with
    | Some override -> override
    | None -> (
        match claude_version request.model_id with
        | None -> false
        | Some (family, major, minor) ->
            if family = "opus" && major >= 5 then true
            else major > 5 || (major = 5 && minor >= 1))

(* Mantle rejects mid-conversation output_config on Opus 5.0; support
   starts at 5.1+. *)
let supports_mantle request =
  if not (supports_anthropic request) then false
  else if request.updates_override <> None then true
  else
    match claude_version request.model_id with
    | None -> false
    | Some (_, major, minor) -> major > 5 || (major = 5 && minor >= 1)

(* GPT-6 and later default to configuration_update support, except in
   reasoning.mode "pro", with automatic context management, or with
   persistent reasoning (which sends no effort at all). *)
let supports_openai_responses request =
  if request.context_management <> None then false
  else if request.persistent_reasoning then false
  else if request.reasoning_mode = Some "pro" then false
  else if request.body_reasoning_mode = Some "pro" then false
  else
    match request.updates_override with
    | Some override -> override
    | None ->
        (* /(?:^|\/)gpt-(\d+)(?:\.\d+)?(?:-|$)/i *)
        let id = String.lowercase_ascii request.model_id in
        let n = String.length id in
        let is_digit c = c >= '0' && c <= '9' in
        let rec scan i =
          if i + 4 > n then false
          else if
            (i = 0 || id.[i - 1] = '/') && String.sub id i 4 = "gpt-"
          then
            let k = ref (i + 4) in
            while !k < n && is_digit id.[!k] do
              incr k
            done;
            if !k = i + 4 then scan (i + 1)
            else
              let major =
                int_of_string (String.sub id (i + 4) (!k - i - 4))
              in
              let after =
                if !k < n && id.[!k] = '.' then
                  let m = ref (!k + 1) in
                  while !m < n && is_digit id.[!m] do
                    incr m
                  done;
                  if !m > !k + 1 then !m else !k
                else !k
              in
              if after >= n || id.[after] = '-' then major >= 6
              else scan (i + 1)
          else scan (i + 1)
        in
        scan 0

let supports request =
  match request.protocol with
  | Anthropic_messages -> supports_anthropic request
  | Mantle_messages -> supports_mantle request
  | Wrapped_messages | Open_responses ->
      (* Not every server accepts the update, so only models that opt
         in get it. *)
      request.updates_override = Some true
  | Openai_responses -> supports_openai_responses request
  | Other -> false

let apply_effort_updates request =
  if supports request then request else strip_effort_updates request

(* Reverted or forked history can leave the last marker disagreeing
   with the requested effort. *)
let resolve_effort_updates request current =
  let updates =
    List.filter_map effort_update request.messages
  in
  match updates with
  | [] -> (request, current)
  | first :: _ ->
      let last_effort, _ = List.nth updates (List.length updates - 1) in
      if last_effort <> current then (strip_effort_updates request, current)
      else (request, snd first)

(* normalizeToolHistory (tool-history.ts): system updates cannot sit
   between a tool call and its results, so they wait until every
   pending call is answered. *)
let normalize_tool_history messages =
  let pending = ref [] in
  let held = ref [] in
  let out = ref [] in
  let release () =
    if !pending = [] then (
      out := !out @ !held;
      held := [])
  in
  List.iter
    (fun message ->
      match message with
      | Tool_result { id; _ } ->
          pending := List.filter (fun p -> p <> id) !pending;
          out := !out @ [ message ];
          release ()
      | System _ | Effort _ when !pending <> [] -> held := !held @ [ message ]
      | Assistant_tool_call { id; _ } ->
          out := !out @ [ message ];
          pending := id :: !pending
      | _ -> out := !out @ [ message ])
    messages;
  out := !out @ !held;
  !out

let rec json_to_string = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> string_of_int i
  | Message.Float f -> Printf.sprintf "%g" f
  | Message.String s -> Printf.sprintf "%S" s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_to_string items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map
             (fun (k, v) -> Printf.sprintf "%S:%s" k (json_to_string v))
             fields)
      ^ "}"

let obj fields = Message.Object fields
let str s = Message.String s

(* ---- Anthropic Messages lowering (marker-relevant slice) ---- *)

let anthropic_default_effort = "high"

let supports_native_system_updates request =
  match claude_version request.model_id with
  | None -> false
  | Some (family, major, minor) ->
      if family = "opus" && major = 4 then minor >= 8 else major >= 5

(* Returns (messages json, output_config json option). Cache policy:
   the tail breakpoint walks back past a trailing effort marker and
   marks the latest user text block ephemeral. *)
let compile_anthropic request =
  let request = apply_effort_updates request in
  let messages = normalize_tool_history request.messages in
  let request = { request with messages } in
  let resolved, frozen =
    resolve_effort_updates request request.native_effort
  in
  let hold = supports_native_system_updates resolved in
  let out = ref [] in
  let held = ref [] in
  let text_block ?cache text =
    obj
      ([ ("type", str "text"); ("text", str text) ]
      @
      match cache with
      | Some marker -> [ ("cache_control", marker) ]
      | None -> [])
  in
  let accepts_native () =
    match
      List.find_opt
        (fun m ->
          match m with
          | Message.Object fields ->
              List.assoc_opt "role" fields <> Some (str "system")
          | _ -> false)
        (List.rev !out)
    with
    | Some (Message.Object fields) ->
        List.assoc_opt "role" fields = Some (str "user")
    | _ -> false
  in
  let release_held () =
    let native = accepts_native () in
    List.iter
      (fun text ->
        if native then
          out :=
            !out
            @ [
                obj
                  [
                    ("role", str "system");
                    ( "content",
                      Message.Array
                        [
                          obj
                            [
                              ("type", str "text");
                              ("text", str text);
                              ("cache_control", Message.Null);
                            ];
                        ] );
                  ];
              ]
        else
          (* appendToUserTurn with the wrapped system update *)
          let block = text_block text in
          match List.rev !out with
          | Message.Object fields :: rest
            when List.assoc_opt "role" fields = Some (str "user") ->
              let content =
                match List.assoc_opt "content" fields with
                | Some (Message.Array blocks) -> blocks @ [ block ]
                | _ -> [ block ]
              in
              out :=
                List.rev rest
                @ [
                    obj
                      [
                        ("role", str "user");
                        ("content", Message.Array content);
                      ];
                  ]
          | _ ->
              out :=
                !out
                @ [
                    obj
                      [
                        ("role", str "user");
                        ("content", Message.Array [ block ]);
                      ];
                  ])
      !held;
    held := []
  in
  (* tail cache mark: latest non-marker message when it is a user turn *)
  let tail_index =
    if not resolved.cache_auto then None
    else
      let rec go i = function
        | [] -> None
        | Effort _ :: rest -> go (i + 1) rest
        | _ -> Some i
      in
      go 0 (List.rev resolved.messages)
      |> Option.map (fun from_end ->
             List.length resolved.messages - 1 - from_end)
  in
  List.iteri
    (fun index message ->
      match message with
      | Effort { effort; _ } ->
          out :=
            !out
            @ [
                obj
                  [
                    ("role", str "system");
                    ("content", Message.Array []);
                    ( "output_config",
                      obj
                        [
                          ( "effort",
                            str
                              (Option.value effort
                                 ~default:anthropic_default_effort) );
                        ] );
                  ];
              ]
      | System text ->
          if hold then held := !held @ [ text ]
          else (
            held := !held @ [ text ];
            release_held ())
      | User text ->
          let cache =
            if tail_index = Some index then
              Some (obj [ ("type", str "ephemeral") ])
            else None
          in
          out :=
            !out
            @ [
                obj
                  [
                    ("role", str "user");
                    ("content", Message.Array [ text_block ?cache text ]);
                  ];
              ]
      | Assistant text ->
          release_held ();
          out :=
            !out
            @ [
                obj
                  [
                    ("role", str "assistant");
                    ("content", Message.Array [ text_block text ]);
                  ];
              ]
      | Assistant_tool_call { id; name } ->
          release_held ();
          out :=
            !out
            @ [
                obj
                  [
                    ("role", str "assistant");
                    ( "content",
                      Message.Array
                        [
                          obj
                            [
                              ("type", str "tool_use");
                              ("id", str id);
                              ("name", str name);
                              ("input", obj []);
                            ];
                        ] );
                  ];
              ]
      | Tool_result { id; result; _ } ->
          let content =
            match result with
            | Message.String s -> s
            | other -> json_to_string other
          in
          let block =
            obj
              [
                ("type", str "tool_result");
                ("tool_use_id", str id);
                ("content", str content);
              ]
          in
          (match List.rev !out with
          | Message.Object fields :: rest
            when List.assoc_opt "role" fields = Some (str "user")
                 && (match List.assoc_opt "content" fields with
                    | Some (Message.Array blocks) ->
                        List.for_all
                          (function
                            | Message.Object b ->
                                List.assoc_opt "type" b
                                = Some (str "tool_result")
                            | _ -> false)
                          blocks
                    | _ -> false) ->
              let blocks =
                match List.assoc_opt "content" fields with
                | Some (Message.Array blocks) -> blocks @ [ block ]
                | _ -> [ block ]
              in
              out :=
                List.rev rest
                @ [
                    obj
                      [
                        ("role", str "user");
                        ("content", Message.Array blocks);
                      ];
                  ]
          | _ ->
              out :=
                !out
                @ [
                    obj
                      [
                        ("role", str "user");
                        ("content", Message.Array [ block ]);
                      ];
                  ]))
    resolved.messages;
  release_held ();
  let output_config =
    match (frozen, resolved.format) with
    | None, None -> None
    | _ ->
        Some
          (obj
             ((match frozen with
               | Some effort -> [ ("effort", str effort) ]
               | None -> [])
             @
             match resolved.format with
             | Some format -> [ ("format", format) ]
             | None -> []))
  in
  (Message.Array !out, output_config)

(* requiredBetaHeaders: always interleaved thinking; the
   mid-conversation output config beta only when markers are sent. *)
let anthropic_betas messages_json existing =
  let betas = ref [ "interleaved-thinking-2025-05-14" ] in
  (match messages_json with
  | Message.Array messages ->
      if
        List.exists
          (function
            | Message.Object fields ->
                List.assoc_opt "role" fields = Some (str "system")
                && List.mem_assoc "output_config" fields
            | _ -> false)
          messages
      then betas := !betas @ [ "mid-conversation-output-config-2026-07-01" ]
  | _ -> ());
  let existing =
    match existing with
    | None -> []
    | Some header ->
        String.split_on_char ',' header
        |> List.map String.trim
        |> List.filter (fun s -> s <> "")
  in
  let seen = ref [] in
  List.filter
    (fun beta ->
      if List.mem beta !seen then false
      else (
        seen := beta :: !seen;
        true))
    (existing @ !betas)

(* ---- Responses lowering (marker-relevant slice) ---- *)

let responses_default_effort = "medium"

(* Returns (input json, reasoning json option). Consecutive updates
   coalesce so the newest wins. *)
let compile_responses request =
  let request = apply_effort_updates request in
  let messages = normalize_tool_history request.messages in
  let request = { request with messages } in
  let resolved, frozen =
    resolve_effort_updates request request.native_effort
  in
  let input = ref [] in
  List.iter
    (fun message ->
      match message with
      | Effort { effort; _ } ->
          (match List.rev !input with
          | Message.Object fields :: rest
            when List.assoc_opt "type" fields
                 = Some (str "configuration_update") ->
              input := List.rev rest
          | _ -> ());
          input :=
            !input
            @ [
                obj
                  [
                    ("type", str "configuration_update");
                    ( "reasoning",
                      obj
                        [
                          ( "effort",
                            str
                              (Option.value effort
                                 ~default:responses_default_effort) );
                        ] );
                  ];
              ]
      | User text ->
          input :=
            !input
            @ [
                obj
                  [
                    ("type", str "message");
                    ("role", str "user");
                    ( "content",
                      Message.Array
                        [
                          obj
                            [
                              ("type", str "input_text");
                              ("text", str text);
                            ];
                        ] );
                  ];
              ]
      | Assistant text ->
          input :=
            !input
            @ [
                obj
                  [
                    ("type", str "message");
                    ("role", str "assistant");
                    ( "content",
                      Message.Array
                        [
                          obj
                            [
                              ("type", str "output_text");
                              ("text", str text);
                            ];
                        ] );
                  ];
              ]
      | System text ->
          input :=
            !input
            @ [
                obj
                  [
                    ("type", str "message");
                    ("role", str "developer");
                    ("content", str text);
                  ];
              ]
      | Assistant_tool_call { id; name } ->
          input :=
            !input
            @ [
                obj
                  [
                    ("type", str "function_call");
                    ("call_id", str id);
                    ("name", str name);
                    ("arguments", str "{}");
                  ];
              ]
      | Tool_result { id; result; _ } ->
          input :=
            !input
            @ [
                obj
                  [
                    ("type", str "function_call_output");
                    ("call_id", str id);
                    ( "output",
                      str
                        (match result with
                        | Message.String s -> s
                        | other -> json_to_string other) );
                  ];
              ])
    resolved.messages;
  let reasoning =
    match (frozen, resolved.reasoning_mode) with
    | None, None -> None
    | _ ->
        Some
          (obj
             ((match frozen with
               | Some effort -> [ ("effort", str effort) ]
               | None -> [])
             @
             match resolved.reasoning_mode with
             | Some mode -> [ ("mode", str mode) ]
             | None -> []))
  in
  (Message.Array !input, reasoning)

(* Compaction bodies: the trigger checkpoint keeps configuration
   updates and appends compaction_trigger; the endpoint body drops
   markers (responses-compaction.ts stripEffortUpdates). *)
let compact_trigger_input request =
  let input, reasoning = compile_responses request in
  match input with
  | Message.Array items ->
      ( Message.Array (items @ [ obj [ ("type", str "compaction_trigger") ] ]),
        reasoning )
  | _ -> (input, reasoning)

let compact_endpoint_input request =
  compile_responses (strip_effort_updates request)

(* Wrapped APIs built on the Anthropic Messages / Open Responses
   formats inherit effort update support as opt-in. *)
let wrapped_apis =
  [
    ("alibaba", "messages");
    ("alibaba", "responses");
    ("meta", "messages");
    ("meta", "responses");
    ("openrouter", "responses");
    ("xai", "responses");
    ("zai-coding-plan", "messages");
    ("zai-coding-plan", "responses");
  ]

let wrapped_protocol api_name =
  if api_name = "messages" then Wrapped_messages else Open_responses
