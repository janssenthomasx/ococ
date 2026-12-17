(* LLM request constructors (opencode packages/ai test/llm.test.ts
   and src/schema/messages.ts, read as text only): ergonomic input
   normalizes into a plain request — system text parts, a user
   message from the prompt, recursive tool namespaces, tool-choice
   modes, and tool-result values typed by shape. Request options
   stay separate from route/model defaults. *)

type tool_entry =
  | Tool of {
      name : string;
      description : string;
      input_schema : Json.t;
      async_ : bool option;
    }
  | Namespace of {
      name : string;
      description : string option;
      tools : tool_entry list;
    }

let rec tool_entry_to_json = function
  | Tool t ->
      Json.Object
        ([
           ("type", Json.String "tool");
           ("name", Json.String t.name);
           ("description", Json.String t.description);
           ("inputSchema", t.input_schema);
         ]
        @ (match t.async_ with
           | Some async_ -> [ ("async", Json.Bool async_) ]
           | None -> []))
  | Namespace ns ->
      Json.Object
        ([
           ("type", Json.String "namespace");
           ("name", Json.String ns.name);
         ]
        @ (match ns.description with
           | Some description -> [ ("description", Json.String description) ]
           | None -> [])
        @ [
            ( "tools",
              Json.Array (List.map tool_entry_to_json ns.tools) );
          ])

let rec tool_entry_of_json json =
  match json with
  | Json.Object fields -> (
      let field name = List.assoc_opt name fields in
      match field "type" with
      | Some (Json.String "namespace") ->
          let name =
            match field "name" with Some (Json.String n) -> n | _ -> ""
          in
          let description =
            match field "description" with
            | Some (Json.String d) -> Some d
            | _ -> None
          in
          let tools =
            match field "tools" with
            | Some (Json.Array items) -> List.map tool_entry_of_json items
            | _ -> []
          in
          Namespace { name; description; tools }
      | _ ->
          let name =
            match field "name" with Some (Json.String n) -> n | _ -> ""
          in
          let description =
            match field "description" with
            | Some (Json.String d) -> d
            | _ -> ""
          in
          let input_schema =
            Option.value (field "inputSchema") ~default:(Json.Object [])
          in
          let async_ =
            match field "async" with
            | Some (Json.Bool value) -> Some value
            | _ -> None
          in
          Tool { name; description; input_schema; async_ })
  | _ ->
      Tool
        {
          name = "";
          description = "";
          input_schema = Json.Object [];
          async_ = None;
        }

(* GenerationOptions portable knobs, in schema field order. *)
let generation_option_fields =
  [
    "maxTokens";
    "temperature";
    "topP";
    "topK";
    "frequencyPenalty";
    "presencePenalty";
    "seed";
    "stop";
  ]

type tool_choice = Auto | None_choice | Required | Tool_named of string

(* A tool-choice string is always a mode; forcing a tool takes the
   object form. *)
let tool_choice_of_string = function
  | "auto" -> Ok Auto
  | "none" -> Ok None_choice
  | "required" -> Ok Required
  | name ->
      Error
        (Printf.sprintf "force a tool with { type: \"tool\", name: %S }" name)

let tool_choice_to_json = function
  | Auto -> Json.Object [ ("type", Json.String "auto") ]
  | None_choice -> Json.Object [ ("type", Json.String "none") ]
  | Required -> Json.Object [ ("type", Json.String "required") ]
  | Tool_named name ->
      Json.Object
        [ ("type", Json.String "tool"); ("name", Json.String name) ]

(* ToolResultValue.make: strings are text unless typed json. *)
let tool_result_value ?result_type result =
  let type_ =
    match result_type with
    | Some type_ -> type_
    | None -> ( match result with Json.String _ -> "text" | _ -> "json")
  in
  Json.Object [ ("type", Json.String type_); ("value", result) ]

let tool_result_part ~id ~name ?result_type result =
  Json.Object
    [
      ("type", Json.String "tool-result");
      ("id", Json.String id);
      ("name", Json.String name);
      ("result", tool_result_value ?result_type result);
    ]

type message = { role : string; content : Json.t list }

let text_part ?cache text =
  Json.Object
    ([ ("type", Json.String "text"); ("text", Json.String text) ]
    @ (match cache with
       | Some cache -> [ ("cache", Json.Object [ ("type", Json.String cache) ]) ]
       | None -> []))

let user_message text = { role = "user"; content = [ text_part text ] }
let assistant_message text = { role = "assistant"; content = [ text_part text ] }

(* Chronological system updates are their own messages, separate
   from the initial system prompt. *)
let system_message parts = { role = "system"; content = parts }

let tool_message parts = { role = "tool"; content = parts }

type request = {
  model_id : string;
  provider : string;
  kind : string;
  system : Json.t list;
  messages : message list;
  tools : tool_entry list;
  tool_choice : tool_choice option;
  max_tokens : int option;
  temperature : float option;
  native : Json.t option;
  http : Json.t option;
  (* Model defaults/compatibility ride on the model, never copied
     into the request. *)
  model_options : Json.t option;
  model_compatibility : Json.t option;
}

(* ai.request normalization: prompt becomes a user message after
   any supplied messages; system string becomes one text part;
   passing a built request back through returns it unchanged
   (physical identity of messages is the caller's record). *)
let make_request ~model_id ~provider ?system ?prompt ?(messages = [])
    ?(tools = []) ?tool_choice ?max_tokens ?temperature ?native ?http
    ?model_options ?model_compatibility () =
  {
    model_id;
    provider;
    kind = "language";
    system =
      (match system with Some text -> [ text_part text ] | None -> []);
    messages =
      messages
      @ (match prompt with Some text -> [ user_message text ] | None -> []);
    tools;
    tool_choice;
    max_tokens;
    temperature;
    native;
    http;
    model_options;
    model_compatibility;
  }
