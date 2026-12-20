(* Mirror stub for lib/plugin_transform.ml: real editor
   semantics and seed/snapshot parsing, with a State-lite
   registry (rebuild by replay, batch-coalesced notify,
   changes-projection publish) matching core/state.ts as
   transcribed in the real module (G298). *)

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
      agent_default = (fun id -> current := { !current with default = id });
      agent_update =
        (fun id update ->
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
              agents = List.filter (fun (key, _) -> key <> id) !current.agents;
            });
    },
    fun () -> !current )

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
      :: List.filter (fun agent -> string_field "id" agent <> selected_id) agents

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

(* ---------- skill editor ---------- *)

type skill_state = (string * json) list

type skill_editor = {
  skill_list : unit -> json list;
  skill_get : string -> json option;
  skill_add : json -> unit;
  skill_update : string -> (json -> json) -> unit;
  skill_remove : string -> unit;
}

let skill_editor state =
  let current = ref state in
  ( {
      skill_list = (fun () -> List.map snd !current);
      skill_get = (fun id -> List.assoc_opt id !current);
      skill_add =
        (fun skill ->
          match string_field "id" skill with
          | None -> ()
          | Some id ->
              let skill =
                match field "content" skill with
                | Some (Json.String _) -> skill
                | _ -> set_field "content" (Json.String "") skill
              in
              current :=
                (if List.mem_assoc id !current then
                   List.map
                     (fun (key, entry) ->
                       if key = id then (key, skill) else (key, entry))
                     !current
                 else !current @ [ (id, skill) ]));
      skill_update =
        (fun id update ->
          match List.assoc_opt id !current with
          | None -> ()
          | Some existing ->
              let updated =
                set_field "id" (Json.String id) (update (clone existing))
              in
              current :=
                List.map
                  (fun (key, entry) ->
                    if key = id then (key, updated) else (key, entry))
                  !current);
      skill_remove =
        (fun id -> current := List.filter (fun (key, _) -> key <> id) !current);
    },
    fun () -> !current )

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
              let record = { record with provider = clone record.provider } in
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
        (fun id -> current := List.filter (fun (key, _) -> key <> id) !current);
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
          let model = set_field "id" (Json.String model_id) (update existing) in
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
          | Some models -> Option.map clone (List.assoc_opt model_id models)
          | None -> None);
      model_update =
        (fun provider_id model_id update ->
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
          current := { !current with default_model = Some (provider_id, model_id) });
      model_provider_list = (fun () -> List.map snd !current.providers);
      model_provider_get = (fun id -> List.assoc_opt id !current.providers);
    },
    fun () -> !current )

(* ---------- seed parsing ---------- *)

let agent_state_of_json value =
  let agents =
    match field "agents" value with
    | Some (Json.Array items) ->
        List.filter_map
          (fun agent -> Option.map (fun id -> (id, agent)) (string_field "id" agent))
          items
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  { agents; default = string_field "default" value }

let command_state_of_json = function
  | Json.Array items ->
      List.filter_map
        (fun command ->
          Option.map (fun name -> (name, command)) (string_field "name" command))
        items
  | Json.Object fields -> fields
  | _ -> []

let skill_state_of_json = function
  | Json.Array items ->
      List.filter_map
        (fun skill -> Option.map (fun id -> (id, skill)) (string_field "id" skill))
        items
  | Json.Object fields -> fields
  | _ -> []

let provider_record_of_json value =
  match field "provider" value with
  | Some provider ->
      let models =
        match field "models" value with
        | Some (Json.Array items) -> index_models items
        | Some (Json.Object fields) -> fields
        | _ -> []
      in
      Some
        {
          provider;
          models;
          source_connection =
            (match field "sourceConnection" value with
             | Some Json.Null | None -> None
             | Some other -> Some other);
        }
  | None -> None

let provider_state_of_json = function
  | Json.Array items ->
      List.filter_map
        (fun item ->
          Option.bind (provider_record_of_json item) (fun record ->
              Option.map (fun id -> (id, record)) (string_field "id" record.provider)))
        items
  | Json.Object fields ->
      List.filter_map
        (fun (id, item) ->
          Option.map (fun record -> (id, record)) (provider_record_of_json item))
        fields
  | _ -> []

let model_state_of_json providers value =
  let models =
    match field "models" value with
    | Some (Json.Object fields) ->
        List.map
          (fun (provider_id, models) ->
            ( provider_id,
              match models with
              | Json.Array items -> index_models items
              | Json.Object fields -> fields
              | _ -> [] ))
          fields
    | _ -> []
  in
  let default_model =
    match field "defaultModel" value with
    | Some default -> (
        match
          (string_field "providerID" default, string_field "modelID" default)
        with
        | Some provider_id, Some model_id -> Some (provider_id, model_id)
        | _ -> None)
    | None -> None
  in
  { models; default_model; providers }

(* ---------- State-lite domains ---------- *)

type ('state, 'editor) domain = {
  d_seed : 'state;
  d_make_editor : 'state ref -> 'editor;
  d_project : 'state -> Json.t option;
  d_event : string;
  mutable d_transforms : (int * ('editor -> unit)) list;
  mutable d_next_id : int;
  mutable d_published : string option;
}

type domain_registry = {
  agents : (agent_state, agent_editor) domain;
  commands : (command_state, command_editor) domain;
  skills : (skill_state, skill_editor) domain;
  providers : (provider_state, provider_editor) domain;
  models : (model_state, model_editor) domain;
  events : string list ref;
  on_event : (string -> unit) option;
}

let publish registry event =
  registry.events := !(registry.events) @ [ event ];
  Option.iter (fun on_event -> on_event event) registry.on_event

let domain_get domain =
  let cell = ref domain.d_seed in
  let editor = domain.d_make_editor cell in
  List.iter (fun (_, transform) -> transform editor) domain.d_transforms;
  !cell

let domain_notify registry domain =
  match domain.d_project (domain_get domain) with
  | Some projection ->
      let next = Json.to_string projection in
      if domain.d_published <> Some next then begin
        domain.d_published <- Some next;
        publish registry domain.d_event
      end
  | None -> publish registry domain.d_event

let current_batch : (string * (unit -> unit)) list ref option ref = ref None

let changed name notify =
  match !current_batch with
  | Some pending ->
      if not (List.mem_assoc name !pending) then
        pending := !pending @ [ (name, notify) ]
  | None -> notify ()

let batch run =
  match !current_batch with
  | Some _ -> run ()
  | None ->
      let pending = ref [] in
      current_batch := Some pending;
      let result =
        Fun.protect
          ~finally:(fun () -> current_batch := None)
          (fun () -> run ())
      in
      List.iter (fun (_, notify) -> notify ()) !pending;
      result

let domain_transform registry name domain update =
  let id = domain.d_next_id in
  domain.d_next_id <- id + 1;
  domain.d_transforms <- domain.d_transforms @ [ (id, update) ];
  changed name (fun () -> domain_notify registry domain);
  fun () ->
    if List.mem_assoc id domain.d_transforms then begin
      domain.d_transforms <-
        List.filter (fun (key, _) -> key <> id) domain.d_transforms;
      changed name (fun () -> domain_notify registry domain)
    end

(* Editor-over-ref wrappers (real plugin_transform). *)

let agent_editor_ref cell =
  let editor, get = agent_editor !cell in
  let sync () = cell := get () in
  {
    agent_list = editor.agent_list;
    agent_get = editor.agent_get;
    agent_default = (fun id -> editor.agent_default id; sync ());
    agent_update = (fun id update -> editor.agent_update id update; sync ());
    agent_remove = (fun id -> editor.agent_remove id; sync ());
  }

let command_editor_ref cell =
  let editor, get = command_editor !cell in
  { command_add = (fun definition -> editor.command_add definition; cell := get ()) }

let skill_editor_ref cell =
  let editor, get = skill_editor !cell in
  let sync () = cell := get () in
  {
    skill_list = editor.skill_list;
    skill_get = editor.skill_get;
    skill_add = (fun skill -> editor.skill_add skill; sync ());
    skill_update = (fun id update -> editor.skill_update id update; sync ());
    skill_remove = (fun id -> editor.skill_remove id; sync ());
  }

let provider_editor_ref cell =
  let editor, get = provider_editor !cell in
  let sync () = cell := get () in
  {
    provider_list = editor.provider_list;
    provider_get = editor.provider_get;
    provider_add = (fun record -> editor.provider_add record; sync ());
    provider_update = (fun id update -> editor.provider_update id update; sync ());
    provider_remove = (fun id -> editor.provider_remove id; sync ());
    provider_models_set =
      (fun id models -> editor.provider_models_set id models; sync ());
    provider_models_update =
      (fun p m update -> editor.provider_models_update p m update; sync ());
    provider_models_remove =
      (fun p m -> editor.provider_models_remove p m; sync ());
  }

let model_editor_ref cell =
  let editor, get = model_editor !cell in
  let sync () = cell := get () in
  {
    model_list = editor.model_list;
    model_get = editor.model_get;
    model_update = (fun p m update -> editor.model_update p m update; sync ());
    model_remove = (fun p m -> editor.model_remove p m; sync ());
    model_default_get = editor.model_default_get;
    model_default_set = (fun p m -> editor.model_default_set p m; sync ());
    model_provider_list = editor.model_provider_list;
    model_provider_get = editor.model_provider_get;
  }

let make_domain seed make_editor project event =
  {
    d_seed = seed;
    d_make_editor = make_editor;
    d_project = project;
    d_event = event;
    d_transforms = [];
    d_next_id = 1;
    d_published = None;
  }

let create_registry ?(seed = Json.Object []) ?on_event () =
  let seed_field name = Option.value (field name seed) ~default:(Json.Object []) in
  let agent_seed = agent_state_of_json (seed_field "agent") in
  let command_seed = command_state_of_json (seed_field "command") in
  let skill_seed = skill_state_of_json (seed_field "skill") in
  let provider_seed = provider_state_of_json (seed_field "provider") in
  let model_seed = model_state_of_json provider_seed (seed_field "model") in
  {
    agents =
      make_domain agent_seed agent_editor_ref
        (fun state -> Some (Json.Array (agent_list_sorted state)))
        "agent.updated";
    commands =
      make_domain command_seed command_editor_ref
        (fun state -> Some (Json.Array (List.map snd state)))
        "command.updated";
    skills =
      make_domain skill_seed skill_editor_ref
        (fun state -> Some (Json.Array (List.map snd state)))
        "skill.updated";
    providers =
      make_domain provider_seed provider_editor_ref (fun _ -> None)
        "provider.updated";
    models =
      make_domain model_seed model_editor_ref (fun _ -> None) "model.updated";
    events = ref [];
    on_event;
  }

let registry_agents registry = domain_get registry.agents
let registry_commands registry = domain_get registry.commands
let registry_skills registry = domain_get registry.skills
let registry_providers registry = domain_get registry.providers
let registry_models registry = domain_get registry.models
let registry_events registry = !(registry.events)

let registry_seed_json registry =
  let agents = registry_agents registry in
  let providers = registry_providers registry in
  let models = registry_models registry in
  let provider_json (id, record) =
    ( id,
      Json.Object
        ([
           ("provider", record.provider);
           ("models", Json.Object record.models);
         ]
        @
        match record.source_connection with
        | Some connection -> [ ("sourceConnection", connection) ]
        | None -> []) )
  in
  Json.Object
    [
      ( "agent",
        Json.Object
          (("agents", Json.Object agents.agents)
          ::
          (match agents.default with
           | Some default -> [ ("default", Json.String default) ]
           | None -> [])) );
      ("command", Json.Object (registry_commands registry));
      ("skill", Json.Object (registry_skills registry));
      ("provider", Json.Object (List.map provider_json providers));
      ( "model",
        Json.Object
          ([
             ( "models",
               Json.Object
                 (List.map (fun (id, models) -> (id, Json.Object models)) models.models) );
             ("providers", Json.Object (List.map provider_json providers));
           ]
          @
          match models.default_model with
          | Some (provider_id, model_id) ->
              [
                ( "defaultModel",
                  Json.Object
                    [
                      ("providerID", Json.String provider_id);
                      ("modelID", Json.String model_id);
                    ] );
              ]
          | None -> []) );
    ]

let apply_snapshot registry ~report:_ snapshot =
  let disposers = ref [] in
  batch (fun () ->
      (match field "agent" snapshot with
       | Some agent ->
           let state = agent_state_of_json agent in
           disposers :=
             domain_transform registry "agent" registry.agents (fun editor ->
                 List.iter
                   (fun (id, value) -> editor.agent_update id (fun _ -> clone value))
                   state.agents;
                 Option.iter (fun id -> editor.agent_default (Some id)) state.default)
             :: !disposers
       | None -> ());
      (match field "command" snapshot with
       | Some command ->
           let state = command_state_of_json command in
           disposers :=
             domain_transform registry "command" registry.commands (fun editor ->
                 List.iter (fun (_, value) -> editor.command_add (clone value)) state)
             :: !disposers
       | None -> ());
      (match field "skill" snapshot with
       | Some skill ->
           let state = skill_state_of_json skill in
           disposers :=
             domain_transform registry "skill" registry.skills (fun editor ->
                 List.iter (fun (_, value) -> editor.skill_add (clone value)) state)
             :: !disposers
       | None -> ());
      (match field "provider" snapshot with
       | Some provider ->
           let state = provider_state_of_json provider in
           disposers :=
             domain_transform registry "provider" registry.providers (fun editor ->
                 List.iter (fun (_, record) -> editor.provider_add record) state)
             :: !disposers
       | None -> ());
      match field "model" snapshot with
      | Some model ->
          let state = model_state_of_json [] model in
          disposers :=
            domain_transform registry "model" registry.models (fun editor ->
                List.iter
                  (fun (provider_id, models) ->
                    List.iter
                      (fun (model_id, value) ->
                        editor.model_update provider_id model_id (fun _ -> clone value))
                      models)
                  state.models;
                Option.iter
                  (fun (provider_id, model_id) ->
                    editor.model_default_set provider_id model_id)
                  state.default_model)
            :: !disposers
      | None -> ());
  fun () -> batch (fun () -> List.iter (fun dispose -> dispose ()) !disposers)
