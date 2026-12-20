(* ToolStream (opencode packages/ai
   src/protocols/utils/tool-stream.ts, read as text only): the
   shared accumulation of streamed tool-call input deltas. A delta
   starts a tool when its key is new, appends text otherwise, and
   exposes the cumulative partial input (partial-JSON parsed, {}
   when unparseable). Finishing parses the final input strictly: a
   local call with incomplete/malformed input becomes a
   tool-input-error event, a provider-executed one fails. *)

type event =
  | Input_start of { id : string; name : string }
  | Input_delta of { id : string; name : string; text : string; input : Json.t }
  | Input_end of { id : string; name : string }
  | Input_error of { id : string; name : string; raw : string }
  | Call of {
      id : string;
      name : string;
      input : Json.t;
      provider_executed : bool;
    }

type entry = {
  id : string;
  name : string;
  text : string;
  provider_executed : bool;
}

(* Insertion-ordered, like the original record keyed by index/item. *)
type state = (string * entry) list

let empty : state = []

let event_to_json = function
  | Input_start { id; name } ->
      Json.Object
        [
          ("type", Json.String "tool-input-start");
          ("id", Json.String id);
          ("name", Json.String name);
        ]
  | Input_delta { id; name; text; input } ->
      Json.Object
        [
          ("type", Json.String "tool-input-delta");
          ("id", Json.String id);
          ("name", Json.String name);
          ("text", Json.String text);
          ("input", input);
        ]
  | Input_end { id; name } ->
      Json.Object
        [
          ("type", Json.String "tool-input-end");
          ("id", Json.String id);
          ("name", Json.String name);
        ]
  | Input_error { id; name; raw } ->
      Json.Object
        [
          ("type", Json.String "tool-input-error");
          ("id", Json.String id);
          ("name", Json.String name);
          ("raw", Json.String raw);
        ]
  | Call { id; name; input; provider_executed } ->
      Json.Object
        ([
           ("type", Json.String "tool-call");
           ("id", Json.String id);
           ("name", Json.String name);
           ("input", input);
         ]
        @
        if provider_executed then [ ("providerExecuted", Json.Bool true) ]
        else [])

let partial_input text =
  if String.trim text = "" then Json.Object []
  else
    try Ai_core.parse_partial text
    with _ -> Json.Object []

let replace state key entry =
  if List.mem_assoc key state then
    List.map (fun (k, e) -> if k = key then (k, entry) else (k, e)) state
  else state @ [ (key, entry) ]

(* start: register a tool under [key] with its initial input text. *)
let start state key ~id ~name ?(input = "") ?(provider_executed = false) () =
  replace state key { id; name; text = input; provider_executed }

type delta = { d_id : string option; d_name : string option; d_text : string }

(* appendOrStart: a new key starts the tool (input-start then
   input-delta); an existing key appends, keeping the accumulated
   identity when the delta carries empty id/name. A delta for a new
   key without identity is the caller's missing-tool error. *)
let append_or_start ~adapter:_ state key (delta : delta) ~missing =
  match List.assoc_opt key state with
  | Some entry ->
      let entry = { entry with text = entry.text ^ delta.d_text } in
      Ok
        ( replace state key entry,
          [
            Input_delta
              {
                id = entry.id;
                name = entry.name;
                text = delta.d_text;
                input = partial_input entry.text;
              };
          ] )
  | None -> (
      match (delta.d_id, delta.d_name) with
      | Some id, Some name when id <> "" && name <> "" ->
          let entry =
            { id; name; text = delta.d_text; provider_executed = false }
          in
          Ok
            ( replace state key entry,
              [
                Input_start { id; name };
                Input_delta
                  { id; name; text = delta.d_text; input = partial_input delta.d_text };
              ] )
      | _ -> Error missing)

(* appendExisting: the provider must have started the tool. *)
let append_existing ~adapter:_ state key text ~missing =
  match List.assoc_opt key state with
  | None -> Error missing
  | Some entry ->
      let entry = { entry with text = entry.text ^ text } in
      Ok
        ( replace state key entry,
          [
            Input_delta
              {
                id = entry.id;
                name = entry.name;
                text;
                input = partial_input entry.text;
              };
          ] )

let finish_entry entry final =
  let raw = Option.value final ~default:entry.text in
  let parsed =
    if String.trim raw = "" then Ok (Json.Object [])
    else Json.parse raw
  in
  match parsed with
  | Ok input ->
      Ok
        [
          Input_end { id = entry.id; name = entry.name };
          Call
            {
              id = entry.id;
              name = entry.name;
              input;
              provider_executed = entry.provider_executed;
            };
        ]
  | Error _ ->
      if entry.provider_executed then
        Error
          (Printf.sprintf "Invalid tool input for %s: %s" entry.name raw)
      else
        Ok
          [
            Input_end { id = entry.id; name = entry.name };
            Input_error { id = entry.id; name = entry.name; raw };
          ]

(* finish: one tool, removed from state. [final] overrides the
   accumulated text without losing it for the error raw. *)
let finish ~adapter:_ state key ?final () =
  match List.assoc_opt key state with
  | None -> Ok (state, [])
  | Some entry ->
      let state = List.filter (fun (k, _) -> k <> key) state in
      Result.map (fun events -> (state, events)) (finish_entry entry final)

(* finishAll: every tool in insertion order; one malformed local
   call does not drop valid parallel calls. *)
let finish_all ~adapter:_ state =
  let rec go acc = function
    | [] -> Ok ([], List.concat (List.rev acc))
    | (_, entry) :: rest -> (
        match finish_entry entry None with
        | Ok events -> go (events :: acc) rest
        | Error _ as error -> error)
  in
  go [] state
