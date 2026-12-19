(* Plugin context transform editors (agent/command/skill/provider/model)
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

(* ---------- skill editor ---------- *)

(* core/skill.ts Editor over the entries map: list/get/add/update/
   remove. add replaces by id keeping the first position (Map.set);
   update is a no-op for an absent id and forces info.id back;
   remove deletes. A skill added without inline content is listed
   with content "" until loaded (the wire shape carries content
   inline, so a missing content field normalizes to ""). *)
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
        (fun id ->
          current := List.filter (fun (key, _) -> key <> id) !current);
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

(* ---------- State: group / batch / notify (core/src/state.ts) ---------- *)

(* Synchronous transcription of core/state.ts. Effects become plain
   thunks; Scope finalizers become the returned dispose function.
   Semantics kept 1:1:
   - reads rebuild lazily when dirty, replaying transforms in
     registration order over a fresh initial state; a grouped
     transform that throws disables its whole group (all its
     registrations detach, report fires with a refresh thunk) and
     the read restarts from a fresh candidate; an ungrouped throw
     propagates.
   - every registration/disposal/reload invalidates (revision+1)
     and notifies once applied; a batch coalesces notifications
     into one per State at batch end (reads inside stay fresh,
     nothing rolls back, nested batches join the outer one);
     a shutdown batch closes changed States permanently and they
     never notify again.
   - registering into a failed group is a no-op registration. *)
module State = struct
  type failure = { state : string; cause : exn }

  type group = {
    mutable failed : bool;
    mutable registrations : grouped_registration list;
    report : failure -> (unit -> unit) -> unit;
  }

  and grouped_registration = {
    remove : unit -> bool;
    notify : unit -> unit;
    (* The owning State, for per-domain notification dedupe: each
       registration has its own notify closure. *)
    owner : Obj.t;
  }

  let group report = { failed = false; registrations = []; report }

  let group_failed group = group.failed

  let disable group failure =
    if not group.failed then begin
      group.failed <- true;
      let notifications = ref [] in
      List.iter
        (fun registration ->
          ignore (registration.remove ());
          if
            not
              (List.exists
                 (fun (owner, _) -> owner == registration.owner)
                 !notifications)
          then
            notifications :=
              (registration.owner, registration.notify) :: !notifications)
        group.registrations;
      group.report failure (fun () ->
          List.iter (fun (_, notify) -> notify ()) (List.rev !notifications))
    end

  type batch = {
    mutable active : bool;
    shutdown : bool;
    mutable notifications : (unit -> unit) list;
  }

  let current_batch : batch option ref = ref None
  let current_group : group option ref = ref None

  let with_group group run =
    let previous = !current_group in
    current_group := Some group;
    Fun.protect ~finally:(fun () -> current_group := previous) run

  let run_batch shutdown run =
    match !current_batch with
    | Some batch when batch.active && not shutdown -> run ()
    | _ ->
        let batch = { active = true; shutdown; notifications = [] } in
        let previous = !current_batch in
        current_batch := Some batch;
        let exit =
          Fun.protect
            ~finally:(fun () -> current_batch := previous)
            (fun () ->
              match run () with
              | value -> Ok value
              | exception cause -> Error cause)
        in
        batch.active <- false;
        let first_error = ref None in
        List.iter
          (fun notify ->
            match notify () with
            | () -> ()
            | exception cause ->
                if !first_error = None then first_error := Some cause)
          (List.rev batch.notifications);
        (match (exit, !first_error) with
        | Error cause, _ -> raise cause
        | Ok _, Some cause -> raise cause
        | Ok value, None -> value)

  let batch run = run_batch false run
  let shutdown run = run_batch true run

  (* State.changes: notify only when the serialized projection
     differs from the last notified value; first always runs. *)
  let changes project notify =
    let published = ref None in
    fun state ->
      let next = Json.to_string (project state) in
      if !published <> Some next then begin
        published := Some next;
        notify state
      end

  type ('state, 'editor) t = {
    name : string;
    initial : unit -> 'state;
    editor : 'state -> 'editor;
    notify_state : ('state -> unit) option;
    mutable value : 'state;
    mutable transforms : transform list;
    mutable dirty : bool;
    mutable closed : bool;
    mutable version : int;
    mutable notify_thunk : (unit -> unit) option;
  }

  and transform = {
    run : Obj.t -> unit;
    transform_group : group option;
  }

  let create ?(name = "anonymous") ~initial ~editor ?notify () =
    {
      name;
      initial;
      editor;
      notify_state = notify;
      value = initial ();
      transforms = [];
      dirty = false;
      closed = false;
      version = 0;
      notify_thunk = None;
    }

  let invalidate state =
    state.dirty <- true;
    state.version <- state.version + 1

  let revision state = state.version

  let rec get state =
    if state.closed || not state.dirty then state.value
    else begin
      let started = state.version in
      let next = state.initial () in
      let editor = state.editor next in
      let rec apply = function
        | [] -> ()
        | transform :: rest ->
            (match transform.run (Obj.repr editor) with
            | () -> ()
            | exception cause -> (
                match transform.transform_group with
                | None -> raise cause
                | Some group ->
                    disable group { state = state.name; cause }));
            if state.version = started then apply rest
      in
      apply state.transforms;
      if state.version <> started then get state
      else begin
        state.value <- next;
        state.dirty <- false;
        state.value
      end
    end

  (* One stable notify thunk per State, so a batch holds it once. *)
  let notify_thunk state =
    match state.notify_thunk with
    | Some thunk -> thunk
    | None ->
        let thunk =
          match state.notify_state with
          | None -> fun () -> ()
          | Some notify -> fun () -> if not state.closed then notify (get state)
        in
        state.notify_thunk <- Some thunk;
        thunk

  let changed state =
    if not state.closed then begin
      invalidate state;
      match !current_batch with
      | Some batch when batch.active ->
          if batch.shutdown then state.closed <- true
          else begin
            let notify = notify_thunk state in
            if not (List.exists (fun n -> n == notify) batch.notifications)
            then batch.notifications <- notify :: batch.notifications
          end
      | _ -> notify_thunk state ()
    end

  let transform state update =
    let group = !current_group in
    match group with
    | Some group when group.failed -> fun () -> ()
    | _ ->
        let entry =
          {
            run = (fun editor -> update (Obj.obj editor));
            transform_group = group;
          }
        in
        let registration_ref = ref None in
        let registration =
          {
            remove =
              (fun () ->
                if List.exists (fun t -> t == entry) state.transforms then begin
                  state.transforms <-
                    List.filter (fun t -> t != entry) state.transforms;
                  (match group with
                  | Some group ->
                      group.registrations <-
                        List.filter
                          (fun r -> Some r != !registration_ref)
                          group.registrations
                  | None -> ());
                  invalidate state;
                  true
                end
                else false);
            notify = (fun () -> changed state);
            owner = Obj.repr state;
          }
        in
        registration_ref := Some registration;
        state.transforms <- state.transforms @ [ entry ];
        (match group with
        | Some group -> group.registrations <- registration :: group.registrations
        | None -> ());
        changed state;
        fun () -> if registration.remove () then changed state

  let reload state = changed state
end

(* ---------- domain registries over State ---------- *)

(* The transform domains as live registries seeded from the real
   catalogs (agent/command/skill/provider/model *.ts): initial
   state is the seed, plugin transforms replay over it, notify
   publishes the domain *.updated event through State.changes
   where the original does (agent/command/skill), provider/model
   notify directly. *)
type domain_registry = {
  agents : (agent_state ref, agent_editor) State.t;
  commands : (command_state ref, command_editor) State.t;
  skills : (skill_state ref, skill_editor) State.t;
  providers : (provider_state ref, provider_editor) State.t;
  models : (model_state ref, model_editor) State.t;
  events : string list ref;
}

let agent_state_of_json value =
  let agents =
    match field "agents" value with
    | Some (Json.Array items) ->
        List.filter_map
          (fun agent ->
            Option.map (fun id -> (id, agent)) (string_field "id" agent))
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
        (fun skill ->
          Option.map (fun id -> (id, skill)) (string_field "id" skill))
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
              Option.map
                (fun id -> (id, record))
                (string_field "id" record.provider)))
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

(* Editors mutate a ref cell so State rebuilds produce fresh state
   values while earlier reads stay untouched. *)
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
    provider_update =
      (fun id update -> editor.provider_update id update; sync ());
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

let create_registry ?(seed = Json.Object []) ?on_event () =
  let events = ref [] in
  let publish event =
    events := !events @ [ event ];
    Option.iter (fun on_event -> on_event event) on_event
  in
  let seed_field name =
    Option.value (field name seed) ~default:(Json.Object [])
  in
  let agent_seed = agent_state_of_json (seed_field "agent") in
  let command_seed = command_state_of_json (seed_field "command") in
  let skill_seed = skill_state_of_json (seed_field "skill") in
  let provider_seed = provider_state_of_json (seed_field "provider") in
  let model_seed = model_state_of_json provider_seed (seed_field "model") in
  {
    agents =
      State.create ~name:"agent"
        ~initial:(fun () -> ref agent_seed)
        ~editor:agent_editor_ref
        ~notify:
          (State.changes
             (fun cell -> Json.Array (agent_list_sorted !cell))
             (fun _ -> publish "agent.updated"))
        ();
    commands =
      State.create ~name:"command"
        ~initial:(fun () -> ref command_seed)
        ~editor:command_editor_ref
        ~notify:
          (State.changes
             (fun cell -> Json.Array (List.map snd !cell))
             (fun _ -> publish "command.updated"))
        ();
    skills =
      State.create ~name:"skill"
        ~initial:(fun () -> ref skill_seed)
        ~editor:skill_editor_ref
        ~notify:
          (State.changes
             (fun cell -> Json.Array (List.map snd !cell))
             (fun _ -> publish "skill.updated"))
        ();
    providers =
      State.create ~name:"provider"
        ~initial:(fun () -> ref provider_seed)
        ~editor:provider_editor_ref
        ~notify:(fun _ -> publish "provider.updated")
        ();
    models =
      State.create ~name:"model"
        ~initial:(fun () -> ref model_seed)
        ~editor:model_editor_ref
        ~notify:(fun _ -> publish "model.updated")
        ();
    events;
  }

let registry_agents registry = !(State.get registry.agents)
let registry_commands registry = !(State.get registry.commands)
let registry_skills registry = !(State.get registry.skills)
let registry_providers registry = !(State.get registry.providers)
let registry_models registry = !(State.get registry.models)
let registry_events registry = !(registry.events)

(* Seed shape plugin_js load expects (record.seed): agent
   {agents:{id:agent},default}, command {name:info}, provider
   {id:{provider,models:{id:model},sourceConnection}}, model
   {models:{providerID:{id:model}},defaultModel,providers}. *)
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
                 (List.map
                    (fun (id, models) -> (id, Json.Object models))
                    models.models) );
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

(* Apply one plugin's transform snapshot (plugin_js loaded.transforms)
   as a grouped registration per domain: the snapshot replaces the
   seeded entries it names, exactly the editor operations the
   plugin performed. A failure while replaying disables the group
   (State.group) and reports through [report]; dispose removes the
   plugin's contribution and rebuilds. *)
let apply_snapshot registry ~report snapshot =
  let group =
    State.group (fun failure refresh ->
        report failure.State.state (Printexc.to_string failure.State.cause);
        refresh ())
  in
  let disposers = ref [] in
  State.with_group group (fun () ->
      State.batch (fun () ->
          (match field "agent" snapshot with
          | Some agent ->
              let state = agent_state_of_json agent in
              disposers :=
                State.transform registry.agents (fun editor ->
                    List.iter
                      (fun (id, value) ->
                        editor.agent_update id (fun _ -> clone value))
                      state.agents;
                    Option.iter (fun id -> editor.agent_default (Some id)) state.default)
                :: !disposers
          | None -> ());
          (match field "command" snapshot with
          | Some command ->
              let state = command_state_of_json command in
              disposers :=
                State.transform registry.commands (fun editor ->
                    List.iter
                      (fun (_, value) -> editor.command_add (clone value))
                      state)
                :: !disposers
          | None -> ());
          (match field "skill" snapshot with
          | Some skill ->
              let state = skill_state_of_json skill in
              disposers :=
                State.transform registry.skills (fun editor ->
                    List.iter
                      (fun (_, value) -> editor.skill_add (clone value))
                      state)
                :: !disposers
          | None -> ());
          (match field "provider" snapshot with
          | Some provider ->
              let state = provider_state_of_json provider in
              disposers :=
                State.transform registry.providers (fun editor ->
                    List.iter
                      (fun (_, record) -> editor.provider_add record)
                      state)
                :: !disposers
          | None -> ());
          match field "model" snapshot with
          | Some model ->
              let state = model_state_of_json [] model in
              disposers :=
                State.transform registry.models (fun editor ->
                    List.iter
                      (fun (provider_id, models) ->
                        List.iter
                          (fun (model_id, value) ->
                            editor.model_update provider_id model_id
                              (fun _ -> clone value))
                          models)
                      state.models;
                    Option.iter
                      (fun (provider_id, model_id) ->
                        editor.model_default_set provider_id model_id)
                      state.default_model)
                :: !disposers
          | None -> ()));
  fun () -> State.batch (fun () -> List.iter (fun dispose -> dispose ()) !disposers)
