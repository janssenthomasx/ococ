(* Global config patching, mirroring core/src/config.ts
   update/applyPatch/applyAgentModelPatch: the highest-precedence
   global document (the last existing candidate in the global config
   directory, else a fresh opencode.jsonc) is edited in place with
   jsonc-parser modify semantics, so comments and unrelated fields
   survive. A null patch field deletes its key. *)

(* JS object lookup: a repeated key keeps its last value. *)
let lookup key = function
  | Json.Object fields ->
      List.fold_left
        (fun acc (name, value) -> if name = key then Some value else acc)
        None fields
  | _ -> None

let own_record parent key =
  match lookup key parent with
  | Some (Json.Object _ as value) -> Some value
  | _ -> None

let has_own parent key = lookup key parent <> None

(* editConfigJson: modify(text, path, value) with tabSize 2;
   [None] value deletes the property. A document the JSONC scanner
   cannot walk (non-object root) is replaced by the nested object a
   set needs, or left alone by a delete; malformed JSONC is an
   error, as applyPatch throwing surfaces through Config.update. *)
let edit text path value =
  let edited =
    match value with
    | Some value -> Jsonc_edit.modify text path value
    | None -> Jsonc_edit.remove text path
  in
  match edited with
  | Some updated -> Ok updated
  | None -> (
      match Json.parse text with
      | Error error -> Error (Json.error_to_string error)
      | Ok _ -> (
          match value with
          | None -> Ok text
          | Some value ->
              let rec nest = function
                | [] -> value
                | key :: rest -> Json.Object [ (key, nest rest) ]
              in
              Ok (Json.to_string_pretty (nest path))))

let ( >>= ) result next =
  match result with Ok value -> next value | Error _ as error -> error

let split_model_variant model =
  match String.index_opt model '#' with
  | None -> (model, None)
  | Some hash ->
      let variant =
        String.sub model (hash + 1) (String.length model - hash - 1)
      in
      ( String.sub model 0 hash,
        if variant = "" then None else Some variant )

(* `mode` outranks `agent` in ConfigNormalize, so list it first. *)
let legacy_agent_roots parsed id =
  (if own_record (Option.value (lookup "mode" parsed) ~default:Json.Null) id
      <> None
   then [ "mode" ]
   else [])
  @
  if own_record (Option.value (lookup "agent" parsed) ~default:Json.Null) id
     <> None
  then [ "agent" ]
  else []

let has_legacy_agent_model parsed id =
  (id = "title"
  &&
  match lookup "small_model" parsed with
  | Some (Json.String _) -> true
  | _ -> false)
  || List.exists
       (fun root ->
         match
           own_record
             (Option.value (lookup root parsed) ~default:Json.Null)
             id
         with
         | Some entry -> has_own entry "model"
         | None -> false)
       (legacy_agent_roots parsed id)

let prune_empty_object_path text root_key child_key =
  match Json.parse text with
  | Ok (Json.Object _ as parsed) -> (
      match lookup root_key parsed with
      | Some (Json.Object root_fields as root) ->
          let child = lookup child_key root in
          let empty_child =
            match child with Some (Json.Object []) -> true | _ -> false
          in
          let without_child =
            if empty_child then edit text [ root_key; child_key ] None
            else Ok text
          in
          without_child >>= fun without_child ->
          let remaining =
            List.filter
              (fun (key, _) -> key <> child_key || not empty_child)
              root_fields
          in
          if remaining = [] then edit without_child [ root_key ] None
          else Ok without_child
      | _ -> Ok text)
  | _ -> Ok text

let apply_agent_model_patch text id model =
  match Json.parse text with
  | Ok (Json.Object _ as parsed) -> (
      let native_agent =
        own_record
          (Option.value (lookup "agents" parsed) ~default:Json.Null)
          id
      in
      let legacy_roots = legacy_agent_roots parsed id in
      (* Edit legacy V1 `agent.<id>` / `mode.<id>` entries in place
         when no native `agents.<id>` exists, avoiding a duplicate
         native block that would silently shadow later edits to the
         legacy entry. *)
      if native_agent = None && legacy_roots <> [] then
        match model with
        | Some model ->
            let target = List.hd legacy_roots in
            let entry =
              Option.value
                (own_record
                   (Option.value (lookup target parsed) ~default:Json.Null)
                   id)
                ~default:Json.Null
            in
            let base, variant = split_model_variant model in
            edit text [ target; id; "model" ] (Some (Json.String base))
            >>= fun with_model ->
            (match variant with
             | Some variant ->
                 edit with_model [ target; id; "variant" ]
                   (Some (Json.String variant))
             | None ->
                 if has_own entry "variant" then
                   edit with_model [ target; id; "variant" ] None
                 else Ok with_model)
        | None ->
            let cleared =
              List.fold_left
                (fun current root ->
                  current >>= fun current ->
                  let entry =
                    own_record
                      (Option.value (lookup root parsed) ~default:Json.Null)
                      id
                  in
                  let without_model =
                    match entry with
                    | Some entry when has_own entry "model" ->
                        edit current [ root; id; "model" ] None
                    | _ -> Ok current
                  in
                  without_model >>= fun without_model ->
                  let without_variant =
                    match entry with
                    | Some entry when has_own entry "variant" ->
                        edit without_model [ root; id; "variant" ] None
                    | _ -> Ok without_model
                  in
                  without_variant >>= fun without_variant ->
                  prune_empty_object_path without_variant root id)
                (Ok text) legacy_roots
            in
            cleared >>= fun cleared ->
            if
              id = "title"
              &&
              match lookup "small_model" parsed with
              | Some (Json.String _) -> true
              | _ -> false
            then edit cleared [ "agents"; "title" ] (Some (Json.Object []))
            else Ok cleared
      else
        match model with
        | Some model ->
            edit text [ "agents"; id; "model" ] (Some (Json.String model))
        | None ->
            let without_model =
              match native_agent with
              | Some entry when has_own entry "model" ->
                  edit text [ "agents"; id; "model" ] None
              | _ -> Ok text
            in
            without_model >>= fun without_model ->
            (* Keep an explicit native `agents.<id>` when legacy V1
               keys still supply a model (such as `small_model` for
               `title`, or a legacy block alongside a native one)
               without deleting the legacy keys. *)
            if has_legacy_agent_model parsed id then
              if native_agent <> None then Ok without_model
              else
                edit without_model [ "agents"; id ] (Some (Json.Object []))
            else if native_agent <> None then
              prune_empty_object_path without_model "agents" id
            else Ok without_model)
  | _ -> (
      match model with
      | Some model ->
          edit text [ "agents"; id; "model" ] (Some (Json.String model))
      | None -> Ok text)

(* Config.Patch (schema/config.ts): shell, agents.<id>.model and
   experimental.mcp_apps/env_secrets; absent fields are untouched,
   null deletes. Payload shape is validated at the route boundary,
   as the original's schema decode does before update runs. *)
let apply_patch text patch =
  let with_shell =
    match lookup "shell" patch with
    | None -> Ok text
    | Some Json.Null -> edit text [ "shell" ] None
    | Some value -> edit text [ "shell" ] (Some value)
  in
  let with_agents =
    with_shell >>= fun with_shell ->
    match lookup "agents" patch with
    | Some (Json.Object agents) ->
        List.fold_left
          (fun current (id, agent) ->
            current >>= fun current ->
            match lookup "model" agent with
            | None -> Ok current
            | Some Json.Null -> apply_agent_model_patch current id None
            | Some (Json.String model) ->
                apply_agent_model_patch current id (Some model)
            | Some _ -> Ok current)
          (Ok with_shell) agents
    | _ -> Ok with_shell
  in
  let experimental_field current name =
    match lookup "experimental" patch with
    | Some (Json.Object _ as experimental) -> (
        match lookup name experimental with
        | None -> Ok current
        | Some Json.Null -> edit current [ "experimental"; name ] None
        | Some value -> edit current [ "experimental"; name ] (Some value))
    | _ -> Ok current
  in
  with_agents >>= fun with_agents ->
  experimental_field with_agents "mcp_apps" >>= fun with_mcp_apps ->
  experimental_field with_mcp_apps "env_secrets"

(* Config.update's updateLock: patches serialize. *)
let update_lock = Mutex.create ()

let is_file path =
  try (Unix.stat path).Unix.st_kind = Unix.S_REG with _ -> false

(* FSUtil.readFileStringSafe: NotFound and access-denied read as
   absent, other errors surface. *)
let read_safe path =
  try
    let channel = open_in_bin path in
    let text =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    Ok (Some text)
  with
  | Sys_error _ when not (Sys.file_exists path) -> Ok None
  | Unix.Unix_error (Unix.EACCES, _, _) -> Ok None
  | Sys_error message -> Error message
  | Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)

(* FSUtil.writeWithDirs: create parent directories as needed. *)
let write_with_dirs path content =
  try
    Global_paths.mkdir_p (Filename.dirname path);
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel content);
    Ok ()
  with
  | Sys_error message -> Error message
  | Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)

(* Config.update: patch the last existing global candidate, else
   create opencode.jsonc in the global config directory. Reloading
   after the write is the caller's side, as in the original where
   update reloads before answering. *)
let update ?directory patch =
  Mutex.lock update_lock;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock update_lock)
    (fun () ->
      let directory =
        Option.value directory
          ~default:(Global_paths.current ()).Global_paths.config
      in
      let candidates =
        List.map (Filename.concat directory) Config_discovery.names
      in
      let filepath =
        match List.filter is_file candidates with
        | [] -> Filename.concat directory "opencode.jsonc"
        | existing -> List.hd (List.rev existing)
      in
      read_safe filepath >>= fun text ->
      let text = Option.value text ~default:"{}\n" in
      apply_patch text patch >>= fun updated ->
      let updated =
        if String.ends_with ~suffix:"\n" updated then updated
        else updated ^ "\n"
      in
      write_with_dirs filepath updated >>= fun () -> Ok filepath)
