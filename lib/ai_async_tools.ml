(* Async tools (opencode packages/ai src/async-tools.ts,
   src/tool-history.ts running-result handling, and the OpenAI
   Responses / Anthropic Messages lowering of async calls, read as
   text only).

   An async call gets a [running] result where an ordinary call's
   result would be, and its final result in a later tool message. A
   route whose protocol and model both take that sends it as is.
   Every other route gets the history an ordinary call would have
   left, so switching models mid-session keeps the history valid. *)

type tool_call = {
  id : string;
  name : string;
  input : Json.t;
  native_item_id : string option;
  native_async : bool;
}

type tool_result = {
  id : string;
  name : string;
  result : Json.t;
  result_type : string; (* "text" | "json" | "error" | "content" *)
  running : bool;
}

type part =
  | Text of string
  | Tool_call of tool_call
  | Tool_result of tool_result

type message = { role : string; content : part list }

type tool_entry =
  | Tool of {
      name : string;
      description : string;
      input_schema : Json.t;
      async_ : bool option;
    }
  | Namespace of { name : string; tools : tool_entry list }

(* asyncToolsEnabled: protocol lowers async tools and model takes them *)
let async_tools_enabled ~protocol_async_tools ~model_async =
  protocol_async_tools && model_async

let rec has_async tools =
  List.exists
    (function
      | Namespace ns -> has_async ns.tools
      | Tool t -> t.async_ <> None)
    tools

let rec ordinary tools =
  List.map
    (function
      | Namespace ns -> Namespace { ns with tools = ordinary ns.tools }
      | Tool t ->
          if t.async_ = None then Tool t else Tool { t with async_ = None })
    tools

(* A running call's final result takes its first running result's
   place, and later results for it are dropped. A call still running
   keeps its running result as an ordinary one. A tool message left
   empty may have separated two assistant messages, which join so
   roles still alternate. *)
let fold_results messages =
  let running = ref [] in
  let finals = ref [] in
  List.iter
    (fun message ->
      if message.role = "tool" then
        List.iter
          (function
            | Tool_result r ->
                if r.running then begin
                  if not (List.mem r.id !running) then
                    running := !running @ [ r.id ]
                end
                else if
                  List.mem r.id !running
                  && not (List.mem_assoc r.id !finals)
                then finals := !finals @ [ (r.id, r) ]
            | _ -> ())
          message.content)
    messages;
  if !running = [] then messages
  else begin
    let placed = ref [] in
    let dropped = ref false in
    let folded = ref [] in
    List.iter
      (fun message ->
        let previous =
          match List.rev !folded with last :: _ -> Some last | [] -> None
        in
        (match (message.role, !dropped, previous) with
         | "assistant", true, Some prev when prev.role = "assistant" ->
             folded :=
               List.rev
                 (match List.rev !folded with
                  | _ :: rest ->
                      { prev with content = prev.content @ message.content }
                      :: rest
                  | [] -> [])
         | "tool", _, _ -> ()
         | _ -> folded := !folded @ [ message ]);
        dropped := false;
        if message.role = "tool" then begin
          let content =
            List.filter_map
              (function
                | Tool_result r when List.mem r.id !running ->
                    if List.mem r.id !placed then None
                    else begin
                      placed := !placed @ [ r.id ];
                      let final =
                        match List.assoc_opt r.id !finals with
                        | Some f -> f
                        | None -> r
                      in
                      Some (Tool_result { final with running = false })
                    end
                | part -> Some part)
              message.content
          in
          if content = [] then dropped := true
          else folded := !folded @ [ { message with content } ]
        end)
      messages;
    !folded
  end

(* applyAsyncTools: unchanged where enabled, folded elsewhere. The
   system-message tools-update add list is folded by the caller via
   [ordinary]; here [declared] covers request + update tools for the
   unchanged check. *)
let apply_async_tools ~enabled ~tools ~declared ~messages =
  if enabled then (tools, messages)
  else begin
    let folded = fold_results messages in
    if folded = messages && not (has_async declared) then (tools, messages)
    else (ordinary tools, folded)
  end

(* normalizeToolHistory with running results: a running result
   answers its call, and the later final result is accepted without
   adding a missing one. Returns [messages] physically when nothing
   changes, like the original. *)
let normalize_tool_history messages =
  let pending = ref [] in
  let changed = ref false in
  let out = ref [] in
  let append_missing () =
    if !pending <> [] then begin
      changed := true;
      out :=
        !out
        @ [
            {
              role = "tool";
              content =
                List.map
                  (fun (id, name) ->
                    Tool_result
                      {
                        id;
                        name;
                        result = Json.String "Tool result missing";
                        result_type = "error";
                        running = false;
                      })
                  !pending;
            };
          ];
      pending := []
    end
  in
  List.iter
    (fun message ->
      if message.role = "user" || message.role = "assistant" then
        append_missing ();
      out := !out @ [ message ];
      if message.role = "assistant" then
        List.iter
          (function
            | Tool_call c ->
                pending :=
                  List.filter (fun (id, _) -> id <> c.id) !pending
                  @ [ (c.id, c.name) ]
            | _ -> ())
          message.content
      else if message.role = "tool" then
        List.iter
          (function
            | Tool_result r ->
                pending := List.filter (fun (id, _) -> id <> r.id) !pending
            | _ -> ())
          message.content)
    messages;
  append_missing ();
  if !changed then !out else messages

let result_output r =
  match r.result_type with
  | "text" | "error" -> (
      match r.result with Json.String s -> s | other -> Json.to_string other)
  | _ -> Json.to_string r.result

(* OpenAI Responses input lowering (open-responses.ts): async tools
   carry async:true; a replayed call keeps async from its native
   metadata or from a running result in history; running results
   stay unanswered (dropped), final results become
   function_call_output. Folded histories send ordinary calls. *)
let responses_tools ~enabled tools =
  List.filter_map
    (function
      | Namespace _ -> None
      | Tool t ->
          let fields =
            [
              ("type", Json.String "function");
              ("name", Json.String t.name);
              ("description", Json.String t.description);
              ("parameters", t.input_schema);
            ]
          in
          let fields =
            if enabled && t.async_ = Some true then
              fields @ [ ("async", Json.Bool true) ]
            else fields
          in
          Some (Json.Object fields))
    tools

let responses_input ~enabled messages =
  let running_ids =
    List.concat_map
      (fun message ->
        if message.role <> "tool" then []
        else
          List.filter_map
            (function
              | Tool_result r when r.running -> Some r.id | _ -> None)
            message.content)
      messages
  in
  List.concat_map
    (fun message ->
      match message.role with
      | "tool" ->
          List.filter_map
            (function
              | Tool_result r ->
                  if enabled && r.running then None
                  else
                    Some
                      (Json.Object
                         [
                           ("type", Json.String "function_call_output");
                           ("call_id", Json.String r.id);
                           ("output", Json.String (result_output r));
                         ])
              | _ -> None)
            message.content
      | "assistant" ->
          List.map
            (function
              | Tool_call c ->
                  let fields =
                    [
                      ("type", Json.String "function_call");
                    ]
                    @ (match c.native_item_id with
                       | Some item_id -> [ ("id", Json.String item_id) ]
                       | None -> [])
                    @ [
                        ("call_id", Json.String c.id);
                        ("name", Json.String c.name);
                        ("arguments", Json.String (Json.to_string c.input));
                        ("status", Json.String "completed");
                      ]
                  in
                  let fields =
                    if
                      enabled
                      && (c.native_async || List.mem c.id running_ids)
                    then fields @ [ ("async", Json.Bool true) ]
                    else fields
                  in
                  Json.Object fields
              | Text text ->
                  Json.Object
                    [
                      ("role", Json.String "assistant");
                      ("content", Json.String text);
                    ]
              | Tool_result _ -> Json.Null)
            message.content
          |> List.filter (fun item -> item <> Json.Null)
      | role ->
          List.map
            (function
              | Text text ->
                  Json.Object
                    [
                      ("role", Json.String role);
                      ("content", Json.String text);
                    ]
              | _ -> Json.Null)
            message.content
          |> List.filter (fun item -> item <> Json.Null))
    messages

(* Anthropic Messages lowering: async tools fold even for a model
   that claims them (the protocol does not lower async tools), so
   callers pass the folded history. tool_result blocks carry
   cache_control on the last block of the last message. *)
let anthropic_messages messages =
  let lowered =
    List.map
      (fun message ->
        let role = if message.role = "tool" then "user" else message.role in
        let content =
          List.map
            (function
              | Text text ->
                  Json.Object
                    [ ("type", Json.String "text"); ("text", Json.String text) ]
              | Tool_call c ->
                  Json.Object
                    [
                      ("type", Json.String "tool_use");
                      ("id", Json.String c.id);
                      ("name", Json.String c.name);
                      ("input", c.input);
                    ]
              | Tool_result r ->
                  Json.Object
                    [
                      ("type", Json.String "tool_result");
                      ("tool_use_id", Json.String r.id);
                      ("content", Json.String (result_output r));
                    ])
            message.content
        in
        (role, content))
      messages
  in
  let total = List.length lowered in
  List.mapi
    (fun index (role, content) ->
      let content =
        if index = total - 1 then
          match List.rev content with
          | Json.Object fields :: rest ->
              List.rev
                (Json.Object
                   (fields
                   @ [
                       ( "cache_control",
                         Json.Object [ ("type", Json.String "ephemeral") ] );
                     ])
                :: rest)
          | _ -> content
        else content
      in
      Json.Object
        [
          ("role", Json.String role);
          ("content", Json.Array content);
        ])
    lowered

(* Streamed OpenAI call keeps its async flag for replay: native
   metadata from the completed function_call item. *)
let native_of_responses_item item =
  match item with
  | Json.Object fields ->
      let item_id =
        match List.assoc_opt "id" fields with
        | Some (Json.String id) -> Some id
        | _ -> None
      in
      let async_ =
        match List.assoc_opt "async" fields with
        | Some (Json.Bool true) -> true
        | _ -> false
      in
      (item_id, async_)
  | _ -> (None, false)

(* Bundled catalog capability: GPT-6 on OpenAI Responses takes async
   tools; earlier models leave it undefined. *)
let catalog_model_async ~provider ~model_id =
  if provider = "openai" && String.length model_id >= 5
     && String.sub model_id 0 5 = "gpt-6"
  then Some true
  else None

(* Runner wiring: protocol lowers async tools (Responses) and the
   model takes them — settings compatibility.supportsAsyncTools
   overrides the bundled catalog capability either way. *)
let async_enabled_for_catalog ~catalog_async ~protocol_async_tools ~provider ~model_id ~settings =
  let override =
    match settings with
    | Some (Json.Object fields) -> (
        match List.assoc_opt "compatibility" fields with
        | Some (Json.Object compat) -> (
            match List.assoc_opt "supportsAsyncTools" compat with
            | Some (Json.Bool value) -> Some value
            | _ -> None)
        | _ -> None)
    | _ -> None
  in
  let model_async =
    match override with
    | Some value -> value
    | None -> (
        match catalog_async with
        | Some value -> value
        | _ -> catalog_model_async ~provider ~model_id = Some true)
  in
  async_tools_enabled ~protocol_async_tools ~model_async

(* Async-declared tool names from settings.asyncTools (array of
   names, or object name -> true). Core tool definitions carry no
   async flag yet, so this is the declaration channel. *)
let async_tool_names_of_settings settings =
  match settings with
  | Some (Json.Object fields) -> (
      match List.assoc_opt "asyncTools" fields with
      | Some (Json.Array items) ->
          List.filter_map
            (function Json.String name -> Some name | _ -> None)
            items
      | Some (Json.Object entries) ->
          List.filter_map
            (fun (name, value) ->
              if value = Json.Bool true then Some name else None)
            entries
      | _ -> [])
  | _ -> []

(* Mark a lowered Responses body: async-declared tools and
   replayed calls for running/async tools carry async:true;
   running results stay unanswered (their outputs are dropped
   when a final output for the same call follows). *)
let mark_responses_body ~async_names ~running_ids body =
  let mark fields =
    if List.mem_assoc "async" fields then fields
    else fields @ [ ("async", Json.Bool true) ]
  in
  let transform_item = function
    | Json.Object fields as item -> (
        match List.assoc_opt "type" fields with
        | Some (Json.String "function_call") ->
            let name =
              match List.assoc_opt "name" fields with
              | Some (Json.String name) -> name
              | _ -> ""
            in
            let call_id =
              match List.assoc_opt "call_id" fields with
              | Some (Json.String id) -> id
              | _ -> ""
            in
            if List.mem name async_names || List.mem call_id running_ids
            then Json.Object (mark fields)
            else item
        | _ -> item)
    | item -> item
  in
  match body with
  | Json.Object fields ->
      Json.Object
        (List.map
           (fun (key, value) ->
             match (key, value) with
             | "tools", Json.Array tools ->
                 ( key,
                   Json.Array
                     (List.map
                        (function
                          | Json.Object tool_fields as tool -> (
                              match List.assoc_opt "name" tool_fields with
                              | Some (Json.String name)
                                when List.mem name async_names ->
                                  Json.Object (mark tool_fields)
                              | _ -> tool)
                          | tool -> tool)
                        tools) )
             | "input", Json.Array items ->
                 (key, Json.Array (List.map transform_item items))
             | _ -> (key, value))
           fields)
  | other -> other

let async_enabled_for ~protocol_async_tools ~provider ~model_id ~settings =
  async_enabled_for_catalog ~catalog_async:None ~protocol_async_tools
    ~provider ~model_id ~settings
