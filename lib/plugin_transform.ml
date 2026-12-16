(* Plugin context transform editors (agent/command/provider/model)
   and the session/credential client API surface, transcribed from
   the original (read as plain text):
   - plugin/src/effect/{agent,command,provider,model,session}.ts
     editor and domain shapes; credential is only [activate]
     (plugin/src/effect/plugin.ts).
   - core/src/{agent,command,provider,model}.ts editor semantics
     over core/src/state.ts: transforms are synchronous, replayable
     edits; reads rebuild by applying every registered transform in
     registration order over the initial state; disposing a
     registration removes it and rebuilds; reload invalidates and
     rebuilds from the (possibly changed) initial state.
   - core/src/plugin/host.ts client wiring: agent/provider get
     fail with "Agent not found: <id>" / "Provider not found: <id>",
     session.command maps [name] to the command name, session
     update applies title/metadata/permissions/archived in order.

   State values are JSON (the wire shape plugin code sees); editor
   update callbacks mutate a copy and the id fields are forced back,
   as in the original editors. *)

type json = Json.t

let field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name value =
  match field name value with Some (Json.String s) -> Some s | _ -> None

let set_field name replacement = function
  | Json.Object fields ->
      Json.Object
        ((name, replacement)
        :: List.filter (fun (key, _) -> key <> name) fields)
  | other -> other

let clone value =
  match Json.parse (Json.to_string value) with Ok copy -> copy | Error _ -> value

(* ---------- agent editor ---------- *)

type agent_state = { agents : (string * json) list; default : string option }

let empty_agents = { agents = []; default = None }

type agent_editor = {
  agent_list : unit -> json list;
  agent_get : string -> json option;
  agent_default : string option -> unit;
  agent_update : string -> (json -> json) -> unit;
  agent_remove : string -> unit;
}

let agent_editor state =
  let current = ref state in
  ( {
      agent_list = (fun () -> List.map snd !current.agents);
      agent_get = (fun id -> List.assoc_opt id !current.agents);
      agent_default =
        (fun id -> current := { !current with default = id });
      agent_update =
        (fun id update ->
          (* core/agent.ts: update creates Info.default(id) when
             absent, then forces current.id = id. *)
          let existing =
            match List.assoc_opt id !current.agents with
            | Some agent -> agent
            | None -> Json.Object [ ("id", Json.String id) ]
          in
          let updated =
            set_field "id" (Json.String id) (update (clone existing))
          in
          let agents =
            if List.mem_assoc id !current.agents then
              List.map
                (fun (key, agent) ->
                  if key = id then (key, updated) else (key, agent))
                !current.agents
            else !current.agents @ [ (id, updated) ]
          in
          current := { !current with agents });
      agent_remove =
        (fun id ->
          current :=
            {
              !current with
              agents =
                List.filter (fun (key, _) -> key <> id) !current.agents;
            });
    },
    fun () -> !current )

(* Selected default: configured default if selectable, else build,
   else first selectable (core/agent.ts selectedDefault/list). *)
let selectable agent =
  string_field "mode" agent <> Some "subagent"
  && field "hidden" agent <> Some (Json.Bool true)

let agent_selected_default state =
  let pick id =
    match List.assoc_opt id state.agents with
    | Some agent when selectable agent -> Some agent
    | _ -> None
  in
  match Option.bind state.default pick with
  | Some _ as found -> found
  | None -> (
      match pick "build" with
      | Some _ as found -> found
      | None ->
          List.find_map
            (fun (_, agent) -> if selectable agent then Some agent else None)
            state.agents)

let agent_list_sorted state =
  let agents = List.map snd state.agents in
  match agent_selected_default state with
  | None -> agents
  | Some selected ->
      let selected_id = string_field "id" selected in
      selected
      :: List.filter
           (fun agent -> string_field "id" agent <> selected_id)
           agents

(* ---------- command editor ---------- *)

type command_state = (string * json) list

type command_editor = { command_add : json -> unit }

let command_editor state =
  let current = ref state in
  ( {
      command_add =
        (fun definition ->
          match string_field "name" definition with
          | Some name ->
              let info =
                Json.Object
                  (("name", Json.String name)
                  ::
                  (match field "description" definition with
                   | Some description -> [ ("description", description) ]
                   | None -> []))
              in
              current :=
                (if List.mem_assoc name !current then
                   List.map
                     (fun (key, command) ->
                       if key = name then (key, info) else (key, command))
                     !current
                 else !current @ [ (name, info) ])
          | None -> ());
    },
    fun () -> !current )

let command_not_found name = "Command not found: " ^ name

(* ---------- provider editor ---------- *)

type provider_record = {
  provider : json;
  models : (string * json) list;
  source_connection : json option;
}

type provider_state = (string * provider_record) list

type provider_editor = {
  provider_list : unit -> provider_record list;
  provider_get : string -> provider_record option;
  provider_add : provider_record -> unit;
  provider_update : string -> (json -> json) -> unit;
  provider_remove : string -> unit;
  provider_models_set : string -> json list -> unit;
  provider_models_update : string -> string -> (json -> json) -> unit;
  provider_models_remove : string -> string -> unit;
}

let empty_provider id = Json.Object [ ("id", Json.String id) ]

let index_models models =
  List.filter_map
    (fun model ->
      match string_field "id" model with
      | Some id -> Some (id, clone model)
      | None -> None)
    models

let provider_editor state =
  let current = ref state in
  let entry id =
    match List.assoc_opt id !current with
    | Some record -> record
    | None ->
        let record =
          { provider = empty_provider id; models = []; source_connection = None }
        in
        current := !current @ [ (id, record) ];
        record
  in
  let replace id record =
    current :=
      List.map
        (fun (key, existing) -> if key = id then (key, record) else (key, existing))
        !current
  in
  ( {
      provider_list = (fun () -> List.map snd !current);
      provider_get = (fun id -> List.assoc_opt id !current);
      provider_add =
        (fun record ->
          match string_field "id" record.provider with
          | Some id ->
              let record =
                { record with provider = clone record.provider }
              in
              if List.mem_assoc id !current then replace id record
              else current := !current @ [ (id, record) ]
          | None -> ());
      provider_update =
        (fun id update ->
          let record = entry id in
          let provider =
            set_field "id" (Json.String id) (update (clone record.provider))
          in
          replace id { record with provider });
      provider_remove =
        (fun id ->
          current := List.filter (fun (key, _) -> key <> id) !current);
      provider_models_set =
        (fun id models ->
          let record = entry id in
          replace id { record with models = index_models models });
      provider_models_update =
        (fun provider_id model_id update ->
          let record = entry provider_id in
          let existing =
            match List.assoc_opt model_id record.models with
            | Some model -> clone model
            | None ->
                Json.Object
                  [
                    ("id", Json.String model_id);
                    ("providerID", Json.String provider_id);
                  ]
          in
          let model =
            set_field "id" (Json.String model_id) (update existing)
          in
          let models =
            if List.mem_assoc model_id record.models then
              List.map
                (fun (key, existing) ->
                  if key = model_id then (key, model) else (key, existing))
                record.models
            else record.models @ [ (model_id, model) ]
          in
          replace provider_id { record with models });
      provider_models_remove =
        (fun provider_id model_id ->
          match List.assoc_opt provider_id !current with
          | None -> ()
          | Some record ->
              replace provider_id
                {
                  record with
                  models =
                    List.filter (fun (key, _) -> key <> model_id) record.models;
                });
    },
    fun () -> !current )

(* ---------- model editor ---------- *)

type model_state = {
  models : (string * (string * json) list) list;
  default_model : (string * string) option;
  providers : provider_state;
}

type model_editor = {
  model_list : string option -> json list;
  model_get : string -> string -> json option;
  model_update : string -> string -> (json -> json) -> unit;
  model_remove : string -> string -> unit;
  model_default_get : unit -> (string * string) option;
  model_default_set : string -> string -> unit;
  model_provider_list : unit -> provider_record list;
  model_provider_get : string -> provider_record option;
}

let model_editor state =
  let current = ref state in
  let replace_models provider_id models =
    current :=
      {
        !current with
        models =
          List.map
            (fun (key, existing) ->
              if key = provider_id then (key, models) else (key, existing))
            !current.models;
      }
  in
  ( {
      model_list =
        (fun provider_id ->
          let ids =
            match provider_id with
            | Some id -> [ id ]
            | None -> List.map fst !current.models
          in
          List.concat_map
            (fun id ->
              match List.assoc_opt id !current.models with
              | Some models -> List.map (fun (_, model) -> clone model) models
              | None -> [])
            ids);
      model_get =
        (fun provider_id model_id ->
          match List.assoc_opt provider_id !current.models with
          | Some models ->
              Option.map clone (List.assoc_opt model_id models)
          | None -> None);
      model_update =
        (fun provider_id model_id update ->
          (* core/model.ts: edits cannot create/enable a provider. *)
          match List.assoc_opt provider_id !current.models with
          | None -> ()
          | Some models ->
              let existing =
                match List.assoc_opt model_id models with
                | Some model -> clone model
                | None ->
                    Json.Object
                      [
                        ("id", Json.String model_id);
                        ("providerID", Json.String provider_id);
                      ]
              in
              let model =
                existing |> update
                |> set_field "id" (Json.String model_id)
                |> set_field "providerID" (Json.String provider_id)
              in
              let models =
                if List.mem_assoc model_id models then
                  List.map
                    (fun (key, existing) ->
                      if key = model_id then (key, model) else (key, existing))
                    models
                else models @ [ (model_id, model) ]
              in
              replace_models provider_id models);
      model_remove =
        (fun provider_id model_id ->
          match List.assoc_opt provider_id !current.models with
          | None -> ()
          | Some models ->
              replace_models provider_id
                (List.filter (fun (key, _) -> key <> model_id) models));
      model_default_get = (fun () -> !current.default_model);
      model_default_set =
        (fun provider_id model_id ->
          current :=
            { !current with default_model = Some (provider_id, model_id) });
      model_provider_list = (fun () -> List.map snd !current.providers);
      model_provider_get =
        (fun id -> List.assoc_opt id !current.providers);
    },
    fun () -> !current )

(* ---------- replayable transform registry (core/state.ts) ---------- *)

type 'editor registry = {
  initial : unit -> 'editor;
  mutable callbacks : (int * ('editor -> unit)) list;
  mutable next_id : int;
}

let registry initial = { initial; callbacks = []; next_id = 1 }

(* Registering applies immediately in registration order; the
   returned dispose removes only this registration. Rebuilds replay
   the surviving callbacks over a fresh initial editor. *)
let register registry callback =
  let id = registry.next_id in
  registry.next_id <- id + 1;
  registry.callbacks <- registry.callbacks @ [ (id, callback) ];
  fun () ->
    registry.callbacks <-
      List.filter (fun (key, _) -> key <> id) registry.callbacks

let rebuild registry =
  let editor = registry.initial () in
  List.iter (fun (_, callback) -> callback editor) registry.callbacks;
  editor

let reload registry = rebuild registry

(* ---------- session / credential client API ---------- *)

(* plugin/src/effect/session.ts SessionDomain picks, plus the
   experimental wait/instructions picks. *)
let session_methods =
  [
    "list";
    "create";
    "get";
    "remove";
    "switchAgent";
    "switchModel";
    "prompt";
    "generate";
    "command";
    "compact";
    "synthetic";
    "interrupt";
    "update";
    "move";
    "context";
    "wait";
  ]

let session_form_methods = [ "list"; "create"; "get"; "reply"; "cancel" ]

let session_instruction_methods = [ "list"; "put"; "remove" ]

(* plugin/src/effect/plugin.ts: credential is activate only. *)
let credential_methods = [ "activate" ]

type client = {
  session : string -> json -> (json, string) result;
  credential_activate : json -> (json, string) result;
  agent_list : json -> (json, string) result;
  agent_get : string -> (json, string) result;
  provider_list : unit -> (json, string) result;
  provider_get : string -> (json, string) result;
  model_list : json -> (json, string) result;
  model_default : unit -> (json, string) result;
  command_list : unit -> (json, string) result;
  reload : string -> (json, string) result;
}

let not_found kind id = Error (kind ^ " not found: " ^ id)

(* Reverse-RPC dispatch for the client domains. Unknown methods
   reject with the same wording the host uses for unavailable
   reverse RPC; session.command renames [name] to [command]
   (core/plugin/host.ts). *)
let reverse_handler client method_name params =
  let session_call name =
    if List.mem name session_methods then
      let params =
        if name = "command" then
          match field "name" params with
          | Some command -> set_field "command" command params
          | None -> params
        else params
      in
      client.session name params
    else Error ("Reverse RPC is not available: session." ^ name)
  in
  match String.split_on_char '.' method_name with
  | [ "session"; name ] -> session_call name
  | [ "session"; "form"; name ] ->
      if List.mem name session_form_methods then
        client.session ("form." ^ name) params
      else Error ("Reverse RPC is not available: " ^ method_name)
  | [ "session"; "instructions"; "entry"; name ] ->
      if List.mem name session_instruction_methods then
        client.session ("instructions.entry." ^ name) params
      else Error ("Reverse RPC is not available: " ^ method_name)
  | [ "credential"; "activate" ] -> client.credential_activate params
  | [ "agent"; "list" ] -> client.agent_list params
  | [ "agent"; "get" ] -> (
      match string_field "agentID" params with
      | Some id -> client.agent_get id
      | None -> Error "Agent not found: ")
  | [ "provider"; "list" ] -> client.provider_list ()
  | [ "provider"; "get" ] -> (
      match string_field "providerID" params with
      | Some id -> client.provider_get id
      | None -> Error "Provider not found: ")
  | [ "model"; "list" ] -> client.model_list params
  | [ "model"; "default" ] -> client.model_default ()
  | [ "command"; "list" ] -> client.command_list ()
  | [ domain; "reload" ]
    when List.mem domain [ "agent"; "command"; "provider"; "model" ] ->
      client.reload domain
  | _ -> Error ("Reverse RPC is not available: " ^ method_name)
