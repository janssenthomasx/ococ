(* Verbatim copy of lib/config_load.ml. *)
(* Config file loading, mirroring opencode packages/core/src/config.ts
   (load / loadFile / loadDirectory / parseInfo), config/variable.ts
   ({env:VAR} and {file:path} substitution) and the legacy half of
   config/normalize.ts. Linux only: no macOS MDM preferences, no
   Windows registry, no watching. Wellknown/integration documents
   are built by the caller (cli.ml) and spliced into the entry
   list after managed policies, as in the original. The project
   overlay (config/discovery.ts overlay)
   loads after the repo project directories when the
   project_overlay flag resolves on from everything but itself.

   Entry order, lowest to highest priority, as in the original:
   managed policies (system directory, reversed), global directory,
   explicit file, direct files (far to near), project .opencode
   directories (far to near), inline content, managed settings
   (system directory without policies). *)

type entry =
  | Document of { path : string option; info : Config.t }
  | Directory of string
  (* ConfigIntegration.Document (config/integration.ts): Console
     document carrying organization for policy messages. *)
  | Integration of {
      integration_id : string;
      organization : string option;
      info : Config.t;
    }
  (* ConfigIntegration.WellKnownDocument: a document a well-known
     origin delivers; integration_id is the origin, so
     integration.use decides its providers by origin. *)
  | Wellknown of { integration_id : string; info : Config.t }

let entry_info = function
  | Document { info; _ } -> Some info
  | Integration { info; _ } -> Some info
  | Wellknown { info; _ } -> Some info
  | Directory _ -> None

(* ConfigIntegration.suppliers: the well-known origin whose
   document last defines each provider. *)
let suppliers entries =
  List.fold_left
    (fun acc entry ->
      match entry with
      | Wellknown { integration_id; info } ->
          List.fold_left
            (fun acc (provider_id, _) ->
              (provider_id, integration_id) :: List.remove_assoc provider_id acc)
            acc
            (Option.value info.Config.providers ~default:[])
      | _ -> acc)
    [] entries

type sourced_diagnostic = { source : string; diagnostic : Config.diagnostic }

type loaded = {
  entries : entry list;
  config : Config.t;
  diagnostics : sourced_diagnostic list;
  references : string list;
}

let join = Global_paths.join

let read_file path =
  try
    let channel = open_in_bin path in
    let length = in_channel_length channel in
    let text = really_input_string channel length in
    close_in channel;
    Some text
  with Sys_error _ | End_of_file -> None

(* --- {env:VAR} / {file:path} substitution (config/variable.ts) --- *)

let replace_env getenv escape text =
  let buf = Buffer.create (String.length text) in
  let len = String.length text in
  let rec loop i =
    if i >= len then Buffer.contents buf
    else if i + 5 <= len && String.sub text i 5 = "{env:" then
      match String.index_from_opt text i '}' with
      | Some close when close > i + 5 ->
          let name = String.sub text (i + 5) (close - i - 5) in
          let value = Option.value (getenv name) ~default:"" in
          let value =
            if escape then
              let printed = Json.to_string (Json.String value) in
              String.sub printed 1 (String.length printed - 2)
            else value
          in
          Buffer.add_string buf value;
          loop (close + 1)
      | _ ->
          Buffer.add_char buf text.[i];
          loop (i + 1)
    else begin
      Buffer.add_char buf text.[i];
      loop (i + 1)
    end
  in
  loop 0

let contains_sub text needle =
  let len = String.length text and nlen = String.length needle in
  let rec go i =
    i + nlen <= len && (String.sub text i nlen = needle || go (i + 1))
  in
  go 0

let trim text =
  let len = String.length text in
  let is_space = function ' ' | '\t' | '\n' | '\r' | '\012' | '\011' -> true | _ -> false in
  let first = ref 0 and last = ref (len - 1) in
  while !first < len && is_space text.[!first] do
    incr first
  done;
  while !last >= !first && is_space text.[!last] do
    decr last
  done;
  if !last < !first then "" else String.sub text !first (!last - !first + 1)

let substitute_files ~home ~dir text =
  let buf = Buffer.create (String.length text) in
  let references = ref [] in
  let len = String.length text in
  let rec loop i =
    if i >= len then (Buffer.contents buf, List.rev !references)
    else if i + 6 <= len && String.sub text i 6 = "{file:" then
      match String.index_from_opt text i '}' with
      | Some close when close > i + 6 ->
          let token = String.sub text i (close - i + 1) in
          let line_start =
            match
              if i = 0 then None
              else String.rindex_from_opt text (i - 1) '\n'
            with
            | Some index -> index + 1
            | None -> 0
          in
          let prefix = trim (String.sub text line_start (i - line_start)) in
          if String.length prefix >= 2 && String.sub prefix 0 2 = "//" then begin
            Buffer.add_string buf token;
            loop (close + 1)
          end
          else begin
            let file_path = String.sub text (i + 6) (close - i - 6) in
            let expanded =
              if String.length file_path >= 2 && String.sub file_path 0 2 = "~/"
              then join home (String.sub file_path 2 (String.length file_path - 2))
              else file_path
            in
            let resolved =
              if String.length expanded > 0 && expanded.[0] = '/' then
                Config_discovery.normalize expanded
              else Config_discovery.normalize (join dir expanded)
            in
            references := resolved :: !references;
            (* A missing or unreadable file substitutes empty, like a
               missing {env:VAR}. *)
            let content = Option.value (read_file resolved) ~default:"" in
            let printed = Json.to_string (Json.String (trim content)) in
            Buffer.add_string buf
              (String.sub printed 1 (String.length printed - 2));
            loop (close + 1)
          end
      | _ ->
          Buffer.add_char buf text.[i];
          loop (i + 1)
    else begin
      Buffer.add_char buf text.[i];
      loop (i + 1)
    end
  in
  loop 0

let substitute ?(getenv = Sys.getenv_opt) ~home ~dir text =
  if not (contains_sub text "{file:") then
    (Config.substitute_env ~getenv text, [])
  else
    let raw, references =
      substitute_files ~home ~dir (replace_env getenv false text)
    in
    if not (contains_sub text "{env:") then (raw, references)
    else
      match Json.parse raw with
      | Ok _ -> (raw, references)
      | Error _ ->
          substitute_files ~home ~dir (replace_env getenv true text)

(* --- legacy normalization (config/normalize.ts) --- *)

let normalize_action = function
  | "write" | "patch" | "apply_patch" -> "edit"
  | "task" -> "subagent"
  | "bash" -> "shell"
  | "experimental_image_generate" -> "generate_image"
  | "experimental_video_generate" -> "generate_video"
  | action -> action

let renamed_tool = function
  | "experimental_image_generate" -> "generate_image"
  | "experimental_video_generate" -> "generate_video"
  | action -> action

let provider_id = function
  | "azure-cognitive-services" -> "azure"
  | "google-vertex-anthropic" -> "google-vertex"
  | id -> id

let normalize_legacy value =
  match value with
  | Json.Object fields ->
      let diagnostics = ref [] in
      let diagnose kind path message =
        diagnostics := { Config.kind; path; message } :: !diagnostics
      in
      let fields = ref fields in
      let get name = List.assoc_opt name !fields in
      let set name value =
        fields := (name, value) :: List.remove_assoc name !fields
      in
      let remove name = fields := List.remove_assoc name !fields in
      let prefer name legacy =
        match (legacy, get name) with
        | None, _ -> ()
        | Some value, None -> set name value
        | Some value, Some native ->
            if not (Json.equal value native) then
              diagnose Conflict [ name ]
                "retained native value over legacy value"
      in
      List.iter
        (fun key ->
          if get key <> None then
            diagnose Unsupported [ key ] "omitted unsupported legacy setting";
          remove key)
        [ "logLevel"; "server"; "subagent_depth"; "layout" ];
      (* Unsupported legacy leaves diagnose (normalize.ts
         diagnoseProviderUnsupported / diagnoseAgentUnsupported /
         diagnoseSelectionMap); values still migrate. *)
      let diagnose_selection path entry =
        let model_valid =
          match List.assoc_opt "model" entry with
          | Some (Json.String text) -> (
              match Model_ref.parse text with Ok _ -> true | Error _ -> false)
          | _ -> false
        in
        (match List.assoc_opt "model" entry with
         | Some (Json.String _) when not model_valid ->
             diagnose Unsupported (path @ [ "model" ])
               "omitted unsupported legacy model reference"
         | _ -> ());
        match List.assoc_opt "variant" entry with
        | Some (Json.String variant)
          when (not model_valid) || variant = ""
               || String.contains variant '#' ->
            diagnose Unsupported (path @ [ "variant" ])
              "omitted unsupported legacy model variant"
        | _ -> ()
      in
      List.iter
        (fun map_name ->
          match get map_name with
          | Some (Json.Object entries) ->
              List.iter
                (fun (name, entry) ->
                  match entry with
                  | Json.Object fields ->
                      if map_name <> "command"
                         && List.mem_assoc "name" fields
                      then
                        diagnose Unsupported [ map_name; name; "name" ]
                          "omitted unsupported legacy setting";
                      diagnose_selection [ map_name; name ] fields
                  | _ -> ())
                entries
          | _ -> ())
        [ "agent"; "mode"; "command" ];
      (match get "provider" with
       | Some (Json.Object entries) ->
           List.iter
             (fun (name, entry) ->
               match entry with
               | Json.Object fields ->
                   List.iter
                     (fun key ->
                       if List.mem_assoc key fields then
                         diagnose Unsupported [ "provider"; name; key ]
                           "omitted unsupported legacy setting")
                     [ "id"; "whitelist"; "blacklist" ];
                   (match List.assoc_opt "models" fields with
                    | Some (Json.Object models) ->
                        List.iter
                          (fun (model_name, model) ->
                            match model with
                            | Json.Object model_fields ->
                                List.iter
                                  (fun key ->
                                    if List.mem_assoc key model_fields then
                                      diagnose Unsupported
                                        [ "provider"; name; "models";
                                          model_name; key ]
                                        "omitted unsupported legacy setting")
                                  [ "release_date"; "attachment";
                                    "reasoning"; "temperature";
                                    "experimental" ];
                                (match List.assoc_opt "status" model_fields with
                                 | Some (Json.String "deprecated") -> ()
                                 | Some _ ->
                                     diagnose Unsupported
                                       [ "provider"; name; "models";
                                         model_name; "status" ]
                                       "omitted unsupported legacy setting"
                                 | None -> ());
                                (match
                                   List.assoc_opt "interleaved" model_fields
                                 with
                                 | Some (Json.Bool _) ->
                                     diagnose Unsupported
                                       [ "provider"; name; "models";
                                         model_name; "interleaved" ]
                                       "omitted unsupported legacy setting"
                                 | _ -> ())
                            | _ -> ())
                          models
                    | _ -> ())
               | _ -> ())
             entries
       | _ -> ());

      (* Native atomic values decode first; an invalid native
         value is diagnosed and dropped, so a legacy value can
         still apply (normalize.ts overlay/prefer). *)
      let validate_native name valid =
        match get name with
        | Some value when not (valid value) ->
            diagnose Invalid [ name ] "skipped malformed recognized value";
            remove name
        | _ -> ()
      in
      validate_native "snapshots" (function Json.Bool _ -> true | _ -> false);
      validate_native "update" (function
        | Json.String ("disable" | "notify" | "auto") -> true
        | _ -> false);
      validate_native "share" (function
        | Json.String ("manual" | "auto" | "disabled") -> true
        | _ -> false);
      validate_native "media" (function
        | Json.Object media -> (
            match List.assoc_opt "image" media with
            | None -> true
            | Some (Json.Object image) ->
                List.for_all
                  (fun (key, value) ->
                    match key with
                    | "auto_resize" -> (
                        match value with Json.Bool _ -> true | _ -> false)
                    | "max_width" | "max_height" | "max_base64_bytes" -> (
                        match value with
                        | Json.Number text -> (
                            match float_of_string_opt text with
                            | Some n -> n >= 1. && Float.is_integer n
                            | None -> false)
                        | _ -> false)
                    | _ -> true)
                  image
            | Some _ -> false)
        | _ -> false);
      (match get "snapshot" with
       | Some (Json.Bool _ as value) -> prefer "snapshots" (Some value)
       | Some _ ->
           diagnose Invalid [ "snapshot" ] "skipped malformed recognized value"
       | None -> ());
      remove "snapshot";
      (match get "autoupdate" with
       | Some (Json.Bool false) -> prefer "update" (Some (Json.String "disable"))
       | Some (Json.Bool true) -> prefer "update" (Some (Json.String "auto"))
       | Some (Json.String "notify") ->
           prefer "update" (Some (Json.String "notify"))
       | Some _ ->
           diagnose Invalid [ "autoupdate" ]
             "skipped malformed recognized value"
       | None -> ());
      remove "autoupdate";
      (match get "autoshare" with
       | Some (Json.Bool true) -> prefer "share" (Some (Json.String "auto"))
       | Some (Json.Bool false) -> ()
       | Some _ ->
           diagnose Invalid [ "autoshare" ]
             "skipped malformed recognized value"
       | None -> ());
      remove "autoshare";
      (match get "attachment" with
       | Some value ->
           if get "media" = None then set "media" value
           else prefer "media" (Some value)
       | None -> ());
      remove "attachment";
      let merge_map ?(native_valid = fun _ -> true) legacy_name native_name transform =
        let legacy =
          match get legacy_name with
          | Some (Json.Object entries) -> transform entries
          | Some _ ->
              diagnose Invalid [ legacy_name ]
                "skipped malformed recognized value";
              []
          | None -> []
        in
        let native =
          match get native_name with
          | Some (Json.Object entries) ->
              List.filter
                (fun (name, value) ->
                  if native_valid value then true
                  else begin
                    diagnose Invalid [ native_name; name ]
                      "skipped malformed recognized value";
                    false
                  end)
                entries
          | Some _ ->
              diagnose Invalid [ native_name ]
                "skipped malformed recognized value";
              []
          | None -> []
        in
        let present =
          (match get legacy_name with
           | Some (Json.Object _) -> true
           | _ -> false)
          || match get native_name with
             | Some (Json.Object _) -> true
             | _ -> false
        in
        if legacy <> [] || native <> [] || present then begin
          let merged =
            List.fold_left
              (fun acc (name, value) ->
                (match List.assoc_opt name acc with
                 | Some existing when not (Json.equal existing value) ->
                     diagnose Conflict [ native_name; name ]
                       "retained native value over legacy value"
                 | _ -> ());
                if List.mem_assoc name acc then
                  List.map
                    (fun (key, item) ->
                      if key = name then (key, value) else (key, item))
                    acc
                else acc @ [ (name, value) ])
              legacy native
          in
          set native_name (Json.Object merged)
        end;
        remove legacy_name
      in
      merge_map "reference" "references" (fun entries -> entries);
      let legacy_command_names =
        match get "command" with
        | Some (Json.Object entries) -> List.map fst entries
        | _ -> []
      in
      let native_command_names =
        match get "commands" with
        | Some (Json.Object entries) -> List.map fst entries
        | _ -> []
      in
      merge_map
        ~native_valid:(function
          | Json.Object fields -> (
              match List.assoc_opt "template" fields with
              | Some (Json.String _) -> true
              | _ -> false)
          | _ -> false)
        "command" "commands" (fun entries -> entries);
      merge_map
        ~native_valid:(function
          | Json.Object fields -> (
              match List.assoc_opt "env" fields with
              | None -> true
              | Some (Json.Array items) ->
                  List.for_all
                    (function Json.String _ -> true | _ -> false)
                    items
              | Some _ -> false)
          | _ -> false)
        "provider" "providers" (fun entries ->
          let valid =
            List.filter
              (fun (name, value) ->
                match value with
                | Json.Object fields -> (
                    match List.assoc_opt "options" fields with
                    | Some (Json.Object options) ->
                        let headers_invalid =
                          match List.assoc_opt "headers" options with
                          | Some (Json.Object headers) ->
                              List.exists
                                (fun (_, item) ->
                                  match item with
                                  | Json.String _ -> false
                                  | _ -> true)
                                headers
                          | Some _ -> true
                          | None -> false
                        in
                        let body_invalid =
                          match List.assoc_opt "body" options with
                          | Some (Json.Object _) | None -> false
                          | Some _ -> true
                        in
                        if headers_invalid then
                          diagnose Invalid
                            [ "provider"; name; "options"; "headers" ]
                            "skipped malformed recognized value";
                        if body_invalid then
                          diagnose Invalid
                            [ "provider"; name; "options"; "body" ]
                            "skipped malformed recognized value";
                        not (headers_invalid || body_invalid)
                    | _ ->
                        (match List.assoc_opt "env" fields with
                         | Some (Json.Array items) ->
                             List.for_all
                               (function Json.String _ -> true | _ -> false)
                               items
                         | Some _ -> false
                         | None -> true))
                | _ -> false)
              entries
          in
          let current =
            (* A current-name entry only blocks the retired alias when
               it itself decodes (decodeMap drops malformed entries,
               e.g. a non-string env list). *)
            List.filter_map
              (fun (name, value) ->
                let plausible =
                  match value with
                  | Json.Object fields ->
                      (match List.assoc_opt "env" fields with
                       | Some (Json.Array items) ->
                           List.for_all
                             (function Json.String _ -> true | _ -> false)
                             items
                       | Some _ -> false
                       | None -> true)
                      &&
                      (match List.assoc_opt "models" fields with
                       | Some (Json.Object _) | None -> true
                       | Some _ -> false)
                  | _ -> false
                in
                if provider_id name = name && plausible then Some name
                else None)
              valid
          in
          (* v1/config/migrate.ts migrateStandardProvider: options
             split into settings/headers/body (setCacheKey becomes
             compatibility, enterpriseUrl drops), api becomes
             settings.baseURL, npm becomes package. *)
          let package_specifier npm =
            if
              String.length npm >= 13
              && String.sub npm 0 13 = "@opencode/ai/"
            then npm
            else "aisdk:" ^ npm
          in
          (* v1/config/migrate.ts migrateModel *)
          let migrate_model provider_npm = function
            | Json.Object fields ->
                let get key = List.assoc_opt key fields in
                let provider_fields =
                  match get "provider" with
                  | Some (Json.Object pf) -> pf
                  | _ -> []
                in
                let model_npm =
                  match List.assoc_opt "npm" provider_fields with
                  | Some (Json.String npm) -> Some npm
                  | _ -> None
                in
                let compatible =
                  Option.value model_npm ~default:"" = "@ai-sdk/openai-compatible"
                  || (model_npm = None
                      && provider_npm = Some "@ai-sdk/openai-compatible")
                in
                let compatible_keys =
                  [
                    "apiKey"; "baseURL"; "headers"; "body"; "extraBody";
                    "timeout"; "chunkTimeout"; "headerTimeout"; "disabled";
                    "reasoningEffort"; "textVerbosity"; "user";
                    "strictJsonSchema";
                  ]
                in
                let split options =
                  if compatible then
                    ( List.filter
                        (fun (k, _) -> List.mem k compatible_keys)
                        options,
                      List.filter
                        (fun (k, _) -> not (List.mem k compatible_keys))
                        options )
                  else (options, [])
                in
                let options =
                  match get "options" with
                  | Some (Json.Object options) -> Some options
                  | _ -> None
                in
                let settings, body =
                  match options with
                  | Some options -> split options
                  | None -> ([], [])
                in
                let settings =
                  match List.assoc_opt "api" provider_fields with
                  | Some (Json.String api) ->
                      ("baseURL", Json.String api)
                      :: List.remove_assoc "baseURL" settings
                  | _ -> settings
                in
                let cost_entry fields tier =
                  let cache =
                    Json.Object
                      (List.filter_map
                         (fun (from, into) ->
                           Option.map
                             (fun v -> (into, v))
                             (List.assoc_opt from fields))
                         [ ("cache_read", "read"); ("cache_write", "write") ])
                  in
                  Json.Object
                    ((match tier with
                      | Some tier -> [ ("tier", tier) ]
                      | None -> [])
                    @ List.filter_map
                        (fun key ->
                          Option.map
                            (fun v -> (key, v))
                            (List.assoc_opt key fields))
                        [ "input"; "output" ]
                    @ [ ("cache", cache) ])
                in
                let cost =
                  match get "cost" with
                  | Some (Json.Object cost_fields) ->
                      let tier =
                        match
                          List.assoc_opt "context_over_200k" cost_fields
                        with
                        | Some (Json.Object tier_fields) ->
                            [
                              cost_entry tier_fields
                                (Some
                                   (Json.Object
                                      [
                                        ("type", Json.String "context");
                                        ("size", Json.Number "200000");
                                      ]));
                            ]
                        | _ -> []
                      in
                      Some (Json.Array (cost_entry cost_fields None :: tier))
                  | _ -> None
                in
                let capabilities =
                  let modalities =
                    match get "modalities" with
                    | Some (Json.Object m) -> m
                    | _ -> []
                  in
                  let parts =
                    List.filter_map
                      (fun (from, into, source) ->
                        Option.map
                          (fun v -> (into, v))
                          (List.assoc_opt from source))
                      [
                        ("tool_call", "tools", fields);
                        ("input", "input", modalities);
                        ("output", "output", modalities);
                      ]
                  in
                  if parts = [] then None else Some (Json.Object parts)
                in
                let variants =
                  match get "variants" with
                  | Some (Json.Object variants) ->
                      Some
                        (Json.Array
                           (List.map
                              (fun (id, value) ->
                                let options =
                                  match value with
                                  | Json.Object options ->
                                      List.remove_assoc "disabled" options
                                  | _ -> []
                                in
                                let vsettings, vbody = split options in
                                Json.Object
                                  ([ ("id", Json.String id) ]
                                  @ (if vsettings = [] then []
                                     else
                                       [
                                         ( "settings",
                                           Json.Object vsettings );
                                       ])
                                  @
                                  if vbody = [] then []
                                  else [ ("body", Json.Object vbody) ]))
                              variants))
                  | _ -> None
                in
                let limit =
                  match get "limit" with
                  | Some (Json.Object limit_fields) ->
                      let trunc = function
                        | Json.Number text -> (
                            match float_of_string_opt text with
                            | Some value ->
                                Json.Number
                                  (string_of_int (int_of_float value))
                            | None -> Json.Number text)
                        | value -> value
                      in
                      Some
                        (Json.Object
                           (List.filter_map
                              (fun key ->
                                Option.map
                                  (fun v -> (key, trunc v))
                                  (List.assoc_opt key limit_fields))
                              [ "context"; "input"; "output" ]))
                  | _ -> None
                in
                let kept =
                  List.filter
                    (fun (key, _) ->
                      not
                        (List.mem key
                           [
                             "id"; "tool_call"; "modalities"; "cost";
                             "status"; "provider"; "options"; "variants";
                             "limit"; "interleaved";
                           ]))
                    fields
                in
                let add key value fields =
                  match value with
                  | None -> fields
                  | Some value -> fields @ [ (key, value) ]
                in
                Json.Object
                  (kept
                  |> add "modelID" (get "id")
                  |> add "package"
                       (Option.map
                          (fun npm -> Json.String (package_specifier npm))
                          model_npm)
                  |> add "settings"
                       (if settings = [] then None
                        else Some (Json.Object settings))
                  |> add "body"
                       (if body = [] then None else Some (Json.Object body))
                  |> add "capabilities" capabilities
                  |> add "variants" variants
                  |> add "cost" cost
                  |> add "disabled"
                       (if get "status" = Some (Json.String "deprecated")
                        then Some (Json.Bool true)
                        else None)
                  |> add "limit" limit)
            | value -> value
          in
          let migrate_provider source_id = function
            | Json.Object fields ->
                let options =
                  match List.assoc_opt "options" fields with
                  | Some (Json.Object options) -> options
                  | _ -> []
                in
                let set_cache_key = List.assoc_opt "setCacheKey" options in
                let settings =
                  List.filter
                    (fun (key, _) ->
                      not
                        (List.mem key
                           [ "headers"; "body"; "setCacheKey"; "enterpriseUrl" ]))
                    options
                in
                let settings =
                  match List.assoc_opt "api" fields with
                  | Some (Json.String api)
                    when not (List.mem_assoc "baseURL" settings) ->
                      settings @ [ ("baseURL", Json.String api) ]
                  | _ -> settings
                in
                let kept =
                  List.filter
                    (fun (key, _) ->
                      not (List.mem key [ "options"; "api"; "npm" ]))
                    fields
                in
                let add key value fields =
                  match value with
                  | None -> fields
                  | Some value -> fields @ [ (key, value) ]
                in
                let had_api = List.mem_assoc "api" fields in
                let provider_npm =
                  match List.assoc_opt "npm" fields with
                  | Some (Json.String npm) -> Some npm
                  | _ -> None
                in
                let kept =
                  List.map
                    (fun (key, value) ->
                      if key = "models" then
                        match value with
                        | Json.Object models ->
                            ( key,
                              Json.Object
                                (List.map
                                   (fun (name, model) ->
                                     (name, migrate_model provider_npm model))
                                   models) )
                        | _ -> (key, value)
                      else (key, value))
                    kept
                in
                let fields =
                  kept
                  |> add "package"
                       (Option.map
                          (fun npm -> Json.String (package_specifier npm))
                          provider_npm)
                  |> add "compatibility"
                       (Option.map
                          (fun value ->
                            Json.Object [ ("supportsPromptCacheKey", value) ])
                          set_cache_key)
                  |> add "settings"
                       (if settings = [] then None
                        else Some (Json.Object settings))
                  |> add "headers" (List.assoc_opt "headers" options)
                  |> add "body" (List.assoc_opt "body" options)
                in
                let fields =
                  if source_id = "azure-cognitive-services" then
                    let fields =
                      List.map
                        (fun (key, value) ->
                          if key = "env" then
                            match value with
                            | Json.Array items ->
                                ( key,
                                  Json.Array
                                    (List.filter
                                       (fun item ->
                                         item
                                         <> Json.String
                                              "AZURE_COGNITIVE_SERVICES_RESOURCE_NAME")
                                       items) )
                            | _ -> (key, value)
                          else (key, value))
                        fields
                    in
                    if
                      provider_npm = Some "@ai-sdk/openai-compatible"
                      && not had_api
                    then
                      let settings =
                        match List.assoc_opt "settings" fields with
                        | Some (Json.Object settings) -> settings
                        | _ -> []
                      in
                      ("settings",
                       Json.Object
                         (settings
                         @ [
                             ( "baseURL",
                               Json.String
                                 "https://${AZURE_COGNITIVE_SERVICES_RESOURCE_NAME}.cognitiveservices.azure.com/openai"
                             );
                           ]))
                      :: List.remove_assoc "settings" fields
                    else fields
                  else if source_id = "google-vertex-anthropic" then
                    let package_name =
                      match List.assoc_opt "package" fields with
                      | Some (Json.String package) -> package
                      | _ -> "aisdk:@ai-sdk/google-vertex/anthropic"
                    in
                    fields
                    |> List.remove_assoc "package"
                    |> List.map (fun (key, value) ->
                           if key = "models" then
                             match value with
                             | Json.Object models ->
                                 ( key,
                                   Json.Object
                                     (List.map
                                        (fun (name, model) ->
                                          match model with
                                          | Json.Object model_fields
                                            when not
                                                   (List.mem_assoc "package"
                                                      model_fields) ->
                                              ( name,
                                                Json.Object
                                                  (model_fields
                                                  @ [
                                                      ( "package",
                                                        Json.String
                                                          package_name );
                                                    ]) )
                                          | _ -> (name, model))
                                        models) )
                             | _ -> (key, value)
                           else (key, value))
                  else fields
                in
                Json.Object fields
            | value -> value
          in
          List.filter_map
            (fun (name, value) ->
              let destination = provider_id name in
              if destination <> name && List.mem destination current then
                None
              else Some (destination, migrate_provider name value))
            valid);
      (* agent + mode (mode forces primary) + small_model title agent *)
      let legacy_agents =
        let from name force_primary =
          match get name with
          | Some (Json.Object entries) ->
              List.map
                (fun (agent_name, value) ->
                  let value =
                    match (force_primary, value) with
                    | true, Json.Object agent_fields ->
                        Json.Object
                          (("mode", Json.String "primary")
                          :: List.remove_assoc "mode" agent_fields)
                    | _ -> value
                  in
                  (agent_name, value))
                entries
          | Some _ ->
              diagnose Invalid [ name ] "skipped malformed recognized value";
              []
          | None -> []
        in
        let agents = from "agent" false in
        let agents =
          List.fold_left
            (fun acc (name, value) ->
              (match List.assoc_opt name acc with
               | Some existing when not (Json.equal existing value) ->
                   diagnose Conflict [ "agents"; name ]
                     "retained native value over legacy value"
               | _ -> ());
              (name, value) :: List.remove_assoc name acc)
            agents (from "mode" true)
          |> List.rev
        in
        match get "small_model" with
        | Some (Json.String model) -> (
            match Model_ref.parse model with
            | Ok _ ->
                let title =
                  match List.assoc_opt "title" agents with
                  | Some (Json.Object title_fields)
                    when List.mem_assoc "model" title_fields ->
                      Json.Object title_fields
                  | Some (Json.Object title_fields) ->
                      Json.Object (("model", Json.String model) :: title_fields)
                  | _ -> Json.Object [ ("model", Json.String model) ]
                in
                (("title", title) :: List.remove_assoc "title" agents)
                |> List.rev
            | Error _ ->
                diagnose Unsupported [ "small_model" ]
                  "omitted unsupported legacy model reference";
                agents)
        | Some _ ->
            diagnose Invalid [ "small_model" ]
              "skipped malformed recognized value";
            agents
        | None -> agents
      in
      remove "agent";
      remove "mode";
      remove "small_model";
      let legacy_agent_names = List.map fst legacy_agents in
      let native_agent_names =
        match get "agents" with
        | Some (Json.Object entries) -> List.map fst entries
        | _ -> []
      in
      if legacy_agents <> [] then begin
        let native =
          match get "agents" with
          | Some (Json.Object entries) -> entries
          | _ -> []
        in
        (* Canonical-equal legacy/native duplicates are not conflicts:
           prompt migrates to system and a string model to a selection. *)
        let canonical_agent value =
          match value with
          | Json.Object entries ->
              let entries =
                match
                  (List.assoc_opt "prompt" entries, List.assoc_opt "system" entries)
                with
                | Some prompt, None ->
                    ("system", prompt) :: List.remove_assoc "prompt" entries
                | _ -> entries
              in
              let entries =
                match List.assoc_opt "model" entries with
                | Some (Json.String text) -> (
                    match Model_ref.parse text with
                    | Ok ref ->
                        let selection =
                          Json.Object
                            ([
                               ( "providerID",
                                 Json.String (provider_id ref.Model_ref.provider_id) );
                               ("model", Json.String ref.Model_ref.model_id);
                             ]
                            @
                            match ref.Model_ref.variant with
                            | Some variant ->
                                [ ("variant", Json.String variant) ]
                            | None -> [])
                        in
                        ("model", selection)
                        :: List.remove_assoc "model" entries
                    | Error _ -> entries)
                | _ -> entries
              in
              Json.Object entries
          | _ -> value
        in
        let merged =
          List.fold_left
            (fun acc (name, value) ->
              (match List.assoc_opt name acc with
               | Some existing
                 when not
                        (Json.equal (canonical_agent existing)
                           (canonical_agent value)) ->
                   diagnose Conflict [ "agents"; name ]
                     "retained native value over legacy value"
               | _ -> ());
              if List.mem_assoc name acc then
                List.map
                  (fun (key, item) ->
                    if key = name then (key, value) else (key, item))
                  acc
              else acc @ [ (name, value) ])
            legacy_agents native
        in
        set "agents" (Json.Object merged)
      end;
      (* tools / permission -> permissions, ahead of native rules *)
      let rule action resource effect =
        Json.Object
          [
            ("action", Json.String action);
            ("resource", Json.String resource);
            ("effect", Json.String effect);
          ]
      in
      let valid_effect = function
        | "allow" | "deny" | "ask" -> true
        | _ -> false
      in
      (* JS Object.entries order: canonical integer-index keys
         first, ascending; the rest in insertion order. *)
      let js_order entries =
        let index_key key =
          let len = String.length key in
          if
            len = 0 || len > 10
            || not
                 (String.for_all
                    (fun c -> c >= '0' && c <= '9')
                    key)
            || (len > 1 && key.[0] = '0')
          then None
          else
            match int_of_string_opt key with
            | Some value when value < 4294967295 -> Some value
            | _ -> None
        in
        let indexed, rest =
          List.partition_map
            (fun ((key, _) as entry) ->
              match index_key key with
              | Some index -> Left (index, entry)
              | None -> Right entry)
            entries
        in
        List.map snd
          (List.sort (fun (a, _) (b, _) -> compare a b) indexed)
        @ rest
      in
      let tool_rules =
        match get "tools" with
        | Some (Json.Object entries) ->
            List.filter_map
              (fun (action, value) ->
                match value with
                | Json.Bool enabled ->
                    Some
                      (rule (normalize_action action) "*"
                         (if enabled then "allow" else "deny"))
                | _ ->
                    diagnose Invalid [ "tools"; action ]
                      "skipped malformed recognized value";
                    None)
              (js_order entries)
        | Some _ ->
            diagnose Invalid [ "tools" ] "skipped malformed recognized value";
            []
        | None -> []
      in
      remove "tools";
      let permission_rules =
        match get "permission" with
        | Some (Json.String effect) when valid_effect effect ->
            [ rule "*" "*" effect ]
        | Some (Json.Object entries) ->
            List.concat_map
              (fun (action, value) ->
                match value with
                | Json.String effect when valid_effect effect ->
                    [ rule (normalize_action action) "*" effect ]
                | Json.Object resources ->
                    List.filter_map
                      (fun (index, (resource, effect)) ->
                        match effect with
                        | Json.String effect when valid_effect effect ->
                            Some
                              (rule (normalize_action action) resource effect)
                        | _ ->
                            (* Resource keys can carry secrets; the
                               diagnostic names only the index. *)
                            diagnose Invalid
                              [ "permission"; action; string_of_int index ]
                              "skipped malformed recognized value";
                            None)
                      (List.mapi
                         (fun index item -> (index, item))
                         (js_order resources))
                | _ ->
                    diagnose Invalid [ "permission"; action ]
                      "skipped malformed recognized value";
                    [])
              (js_order entries)
        | Some _ ->
            diagnose Invalid [ "permission" ]
              "skipped malformed recognized value";
            []
        | None -> []
      in
      remove "permission";
      let native_permissions =
        match get "permissions" with
        | Some (Json.Array rules) ->
            List.map
              (fun value ->
                match value with
                | Json.Object rule_fields -> (
                    match List.assoc_opt "action" rule_fields with
                    | Some (Json.String action) ->
                        Json.Object
                          (("action", Json.String (renamed_tool action))
                          :: List.remove_assoc "action" rule_fields)
                    | _ -> value)
                | _ -> value)
              rules
        | Some _ ->
            if tool_rules <> [] || permission_rules <> [] then
              diagnose Invalid [ "permissions" ]
                "skipped malformed recognized value";
            []
        | None -> []
      in
      let permissions = tool_rules @ permission_rules @ native_permissions in
      if permissions <> [] then set "permissions" (Json.Array permissions);
      (* plugin -> plugins: string stays, [package, options] becomes
         {package, options} *)
      let plugin_present =
        (match get "plugin" with Some (Json.Array _) -> true | _ -> false)
        || match get "plugins" with Some (Json.Array _) -> true | _ -> false
      in
      let legacy_plugins =
        match get "plugin" with
        | Some (Json.Array items) ->
            List.filter_map
              (fun (index, item) ->
                match item with
                | Json.String _ -> Some item
                | Json.Array [ Json.String package; (Json.Object _ as options) ] ->
                    Some
                      (Json.Object
                         [ ("package", Json.String package); ("options", options) ])
                | Json.Array [ Json.String package ] ->
                    Some (Json.Object [ ("package", Json.String package) ])
                | _ ->
                    diagnose Invalid [ "plugin"; string_of_int index ]
                      "skipped malformed recognized value";
                    None)
              (List.mapi (fun index item -> (index, item)) items)
        | Some _ ->
            diagnose Invalid [ "plugin" ] "skipped malformed recognized value";
            []
        | None -> []
      in
      remove "plugin";
      let native_plugins =
        match get "plugins" with
        | Some (Json.Array items) -> items
        | Some _ ->
            if legacy_plugins <> [] then
              diagnose Invalid [ "plugins" ]
                "skipped malformed recognized value";
            []
        | None -> []
      in
      if legacy_plugins <> [] || native_plugins <> [] || plugin_present then
        set "plugins" (Json.Array (legacy_plugins @ native_plugins));
      (* skills {paths, urls} -> flat list *)
      (match get "skills" with
       | Some (Json.Object skill_fields) ->
           let list name =
             match List.assoc_opt name skill_fields with
             | Some (Json.Array items) ->
                 List.filter_map
                   (fun (index, item) ->
                     match item with
                     | Json.String _ -> Some item
                     | _ ->
                         diagnose Invalid
                           [ "skills"; name; string_of_int index ]
                           "skipped malformed recognized value";
                         None)
                   (List.mapi (fun index item -> (index, item)) items)
             | Some _ ->
                 diagnose Invalid [ "skills"; name ]
                   "skipped malformed recognized value";
                 []
             | None -> []
           in
           set "skills" (Json.Array (list "paths" @ list "urls"))
       | _ -> ());
      (* --- model selections: provider renames, explicit form --- *)
      let selection_json ?(rename = false) ?variant provider model_id =
        Json.Object
          ([
             ( "providerID",
               Json.String
                 (if rename then provider_id provider else provider) );
             ("model", Json.String model_id);
           ]
          @
          match variant with
          | Some variant when variant <> "" && not (String.contains variant '#') ->
              [ ("variant", Json.String variant) ]
          | _ -> [])
      in
      let normalize_selection ?(rename = false) ?separate_variant value =
        match value with
        | Json.String text -> (
            match Model_ref.parse text with
            | Ok ref ->
                let variant =
                  match ref.Model_ref.variant with
                  | Some _ as embedded -> embedded
                  | None -> separate_variant
                in
                Some
                  (selection_json ~rename ?variant
                     ref.Model_ref.provider_id ref.Model_ref.model_id)
            | Error _ -> None)
        | Json.Object _ -> (
            match
              ( Option.bind (Json.find "providerID" value) Json.as_string,
                Option.bind (Json.find "model" value) Json.as_string )
            with
            | Some provider, Some model
              when provider <> "" && model <> ""
                   && (not (String.contains provider '/'))
                   && (not (String.contains provider '#'))
                   && not (String.contains model '#') -> (
                match Json.find "variant" value with
                | Some (Json.String variant)
                  when variant <> "" && not (String.contains variant '#') ->
                    Some
                      (selection_json ~rename ~variant provider model)
                | Some _ -> None
                | None ->
                    Some
                      (selection_json ~rename ?variant:separate_variant
                         provider model))
            | _ -> None)
        | _ -> None
      in
      (match get "model" with
       | Some value -> (
           match normalize_selection ~rename:true value with
           | Some selection -> set "model" selection
           | None ->
               diagnose Invalid [ "model" ]
                 "skipped malformed recognized value";
               remove "model")
       | None -> ());
      (* --- agent entries: legacy prompt/model/variant/temperature --- *)
      let agent_rules entries =
        (* tools first, permission overrides in place (Object.assign),
           then actions rename to v2 names. *)
        let order = ref [] in
        let by_key = ref [] in
        let put key value =
          if not (List.mem key !order) then order := !order @ [ key ];
          by_key := (key, value) :: List.remove_assoc key !by_key
        in
        (match List.assoc_opt "tools" entries with
         | Some (Json.Object tools) ->
             List.iter
               (fun (tool, enabled) ->
                 match enabled with
                 | Json.Bool enabled ->
                     let key =
                       if tool = "write" || tool = "patch" then "edit"
                       else tool
                     in
                     put key
                       (Json.String (if enabled then "allow" else "deny"))
                 | _ -> ())
               (js_order tools)
         | _ -> ());
        (match List.assoc_opt "permission" entries with
         | Some (Json.Object permissions) ->
             List.iter
               (fun (key, value) -> put key value)
               (js_order permissions)
         | Some (Json.String effect) -> put "*" (Json.String effect)
         | _ -> ());
        List.concat_map
          (fun key ->
            match List.assoc_opt key !by_key with
            | Some (Json.String effect)
              when List.mem effect [ "allow"; "deny"; "ask" ] ->
                [ rule (normalize_action key) "*" effect ]
            | Some (Json.Object resources) ->
                List.filter_map
                  (fun (resource, effect) ->
                    match effect with
                    | Json.String effect
                      when List.mem effect [ "allow"; "deny"; "ask" ] ->
                        Some (rule (normalize_action key) resource effect)
                    | _ -> None)
                  (js_order resources)
            | _ -> [])
          (List.map fst (js_order (List.map (fun k -> (k, Json.Null)) !order)))
      in
      let normalize_agent_entry ~legacy value =
        match value with
        | Json.Object entries ->
            (* Native agents have no variant field: excess, ignored.
               Only legacy migration merges it into the selection. *)
            let separate_variant =
              if legacy then
                Option.bind (List.assoc_opt "variant" entries) Json.as_string
              else None
            in
            let entries = List.remove_assoc "variant" entries in
            let entries =
              match List.assoc_opt "model" entries with
              | Some model -> (
                  match normalize_selection ?separate_variant model with
                  | Some selection ->
                      ("model", selection) :: List.remove_assoc "model" entries
                  | None ->
                      if legacy then List.remove_assoc "model" entries
                      else entries)
              | None -> entries
            in
            let entries =
              if not legacy then entries
              else
              match
                (List.assoc_opt "prompt" entries, List.assoc_opt "system" entries)
              with
              | Some prompt, None ->
                  ("system", prompt) :: List.remove_assoc "prompt" entries
              | Some _, Some _ -> List.remove_assoc "prompt" entries
              | _ -> entries
            in
            let body_fields =
              if not legacy then []
              else
              let options =
                match List.assoc_opt "options" entries with
                | Some (Json.Object fields) -> fields
                | _ -> []
              in
              let known =
                [
                  "name"; "model"; "variant"; "temperature"; "top_p";
                  "prompt"; "system"; "tools"; "disable"; "disabled";
                  "description"; "mode"; "hidden"; "options"; "color";
                  "steps"; "maxSteps"; "permission";
                  "request";
                ]
              in
              let custom =
                List.filter (fun (key, _) -> not (List.mem key known)) entries
              in
              let fields =
                List.fold_left
                  (fun acc (key, value) ->
                    (key, value) :: List.remove_assoc key acc)
                  options custom
              in
              let fields =
                match List.assoc_opt "temperature" entries with
                | Some (Json.Number _ as value) ->
                    ("temperature", value)
                    :: List.remove_assoc "temperature" fields
                | _ -> fields
              in
              match List.assoc_opt "top_p" entries with
              | Some (Json.Number _ as value) ->
                  ("top_p", value) :: List.remove_assoc "top_p" fields
              | _ -> fields
            in
            let entries =
              List.fold_left
                (fun acc key -> List.remove_assoc key acc)
                entries
                [ "temperature"; "top_p"; "options"; "name" ]
            in
            let entries =
              if not legacy then entries
              else
              match List.assoc_opt "disable" entries with
              | Some disabled when List.assoc_opt "disabled" entries = None ->
                  ("disabled", disabled)
                  :: List.remove_assoc "disable" entries
              | Some _ -> List.remove_assoc "disable" entries
              | None -> entries
            in
            let entries =
              if not legacy then entries
              else
              match List.assoc_opt "maxSteps" entries with
              | Some steps when List.assoc_opt "steps" entries = None ->
                  ("steps", steps) :: List.remove_assoc "maxSteps" entries
              | Some _ -> List.remove_assoc "maxSteps" entries
              | None -> entries
            in
            let entries =
              if not legacy then entries
              else
              match List.assoc_opt "color" entries with
              | Some (Json.String color)
                when not (Config.valid_color color) ->
                  (* Legacy named colors migrate to the neutral hex. *)
                  ("color", Json.String "#aaaaaa")
                  :: List.remove_assoc "color" entries
              | _ -> entries
            in
            let rules = if legacy then agent_rules entries else [] in
            let entries =
              List.remove_assoc "tools" (List.remove_assoc "permission" entries)
            in
            let entries =
              let existing =
                (* Legacy agents have no native permissions field:
                   it is an unknown key and lands in request.body
                   via body_fields above, never as rules. *)
                match
                  if legacy then None
                  else List.assoc_opt "permissions" entries
                with
                | Some (Json.Array items) ->
                    List.map
                      (fun item ->
                        match item with
                        | Json.Object rule_fields -> (
                            match List.assoc_opt "action" rule_fields with
                            | Some (Json.String action) ->
                                Json.Object
                                  (("action", Json.String (renamed_tool action))
                                  :: List.remove_assoc "action" rule_fields)
                            | _ -> item)
                        | _ -> item)
                      items
                | _ -> []
              in
              if rules = [] && existing = [] then
                if legacy then List.remove_assoc "permissions" entries
                else entries
              else
                ("permissions", Json.Array (rules @ existing))
                :: List.remove_assoc "permissions" entries
            in
            let entries =
              if body_fields = [] then entries
              else
                let request =
                  match List.assoc_opt "request" entries with
                  | Some (Json.Object fields) -> fields
                  | _ -> []
                in
                let existing_body =
                  match List.assoc_opt "body" request with
                  | Some (Json.Object fields) -> fields
                  | _ -> []
                in
                let body =
                  List.fold_left
                    (fun acc (key, value) ->
                      (key, value) :: List.remove_assoc key acc)
                    body_fields existing_body
                in
                ( "request",
                  Json.Object
                    (("body", Json.Object (List.rev body))
                    :: List.remove_assoc "body" request) )
                :: List.remove_assoc "request" entries
            in
            Json.Object entries
        | _ -> value
      in
      (match get "agents" with
       | Some (Json.Object entries) ->
           set "agents"
             (Json.Object
                (List.map
                   (fun (name, value) ->
                     ( name,
                       normalize_agent_entry
                         ~legacy:
                           (List.mem name legacy_agent_names
                           && not (List.mem name native_agent_names))
                         value ))
                   entries))
       | _ -> ());
      (match get "commands" with
       | Some (Json.Object entries) ->
           set "commands"
             (Json.Object
                (List.map
                   (fun (name, value) ->
                     match value with
                     | Json.Object command -> (
                         let variant =
                           if
                             List.mem name legacy_command_names
                             && not (List.mem name native_command_names)
                           then
                             Option.bind (List.assoc_opt "variant" command)
                               Json.as_string
                           else None
                         in
                         match List.assoc_opt "model" command with
                         | Some model -> (
                             match normalize_selection ?separate_variant:variant model with
                             | Some selection ->
                                 ( name,
                                   Json.Object
                                     (("model", selection)
                                     :: List.remove_assoc "variant"
                                          (List.remove_assoc "model" command)) )
                             | None ->
                                 if List.mem name legacy_command_names then
                                   ( name,
                                     Json.Object
                                       (List.remove_assoc "variant"
                                          (List.remove_assoc "model"
                                             command)) )
                                 else (name, value))
                         | None -> (name, value))
                     | _ -> (name, value))
                   entries))
       | _ -> ());
      (* --- policies: provider lists + experimental + native --- *)
      let policy_actions =
        [
          "provider.use"; "tool.use"; "experimental.tool.auto";
          "experimental.permission.save"; "experimental.server.pair";
          "integration.connect"; "integration.use"; "mcp.use"; "skill.use";
          "plugin.use"; "websearch.use";
        ]
      in
      let normalize_policy path index value =
        match value with
        | Json.Object _ -> (
            match
              ( Option.bind (Json.find "action" value) Json.as_string,
                Option.bind (Json.find "resource" value) Json.as_string,
                Option.bind (Json.find "effect" value) Json.as_string )
            with
            | Some action, Some resource, Some effect
              when List.mem action policy_actions
                   && List.mem effect [ "allow"; "deny" ] ->
                let action, resource =
                  if action = "integration.use" then
                    match String.index_opt resource ':' with
                    | Some colon -> (
                        let prefix = String.sub resource 0 colon in
                        let rest =
                          String.sub resource (colon + 1)
                            (String.length resource - colon - 1)
                        in
                        match prefix with
                        | "mcp" -> ("mcp.use", rest)
                        | "skill" -> ("skill.use", rest)
                        | "plugin" -> ("plugin.use", rest)
                        | _ -> (action, resource))
                    | None -> (action, resource)
                  else (action, resource)
                in
                Some
                  (Json.Object
                     [
                       ("action", Json.String action);
                       ("resource", Json.String resource);
                       ("effect", Json.String effect);
                     ])
            | _ ->
                diagnose Invalid (path @ [ string_of_int index ])
                  "skipped malformed recognized value";
                None)
        | _ ->
            diagnose Invalid (path @ [ string_of_int index ])
              "skipped malformed recognized value";
            None
      in
      let policy_list path = function
        | Some (Json.Array items) ->
            List.filter_map
              (fun (index, item) -> normalize_policy path index item)
              (List.mapi (fun index item -> (index, item)) items)
        | Some _ ->
            diagnose Invalid path "skipped malformed recognized value";
            []
        | None -> []
      in
      let provider_list name =
        match get name with
        | Some (Json.Array items) ->
            let values =
              List.filter_map
                (fun (index, item) ->
                  match item with
                  | Json.String value -> Some (provider_id value)
                  | _ ->
                      diagnose Invalid [ name; string_of_int index ]
                        "skipped malformed recognized value";
                      None)
                (List.mapi (fun index item -> (index, item)) items)
            in
            (true, items <> [], values)
        | Some _ ->
            diagnose Invalid [ name ] "skipped malformed recognized value";
            (* decodeProviderList: present and nonEmpty stay true,
               so enabled_providers still generates the deny. *)
            (true, true, [])
        | None -> (false, false, [])
      in
      let generated_policies =
        let present, non_empty, enabled = provider_list "enabled_providers" in
        let generated =
          if present && ((not non_empty) || enabled <> []) then
            Json.Object
              [
                ("action", Json.String "provider.use");
                ("resource", Json.String "*");
                ("effect", Json.String "deny");
              ]
            :: List.map
                 (fun resource ->
                   Json.Object
                     [
                       ("action", Json.String "provider.use");
                       ("resource", Json.String resource);
                       ("effect", Json.String "allow");
                     ])
                 enabled
          else []
        in
        let _, _, disabled = provider_list "disabled_providers" in
        generated
        @ List.map
            (fun resource ->
              Json.Object
                [
                  ("action", Json.String "provider.use");
                  ("resource", Json.String resource);
                  ("effect", Json.String "deny");
                ])
            disabled
      in
      remove "enabled_providers";
      remove "disabled_providers";
      let experimental_policies_present =
        match get "experimental" with
        | Some (Json.Object experimental) -> (
            match List.assoc_opt "policies" experimental with
            | Some (Json.Array _) -> true
            | _ -> false)
        | _ -> false
      in
      let experimental_policies =
        match get "experimental" with
        | Some (Json.Object experimental) ->
            let policies =
              policy_list [ "experimental"; "policies" ]
                (List.assoc_opt "policies" experimental)
            in
            let remaining = List.remove_assoc "policies" experimental in
            if remaining = [] then remove "experimental"
            else set "experimental" (Json.Object remaining);
            policies
        | _ -> []
      in
      let policies_present =
        (match get "policies" with Some (Json.Array _) -> true | _ -> false)
        || experimental_policies_present
      in
      let native_policies = policy_list [ "policies" ] (get "policies") in
      let all_policies =
        generated_policies @ experimental_policies @ native_policies
      in
      if all_policies <> [] || policies_present then
        set "policies" (Json.Array all_policies)
      else remove "policies";
      (* --- list recovery for instructions / native skills --- *)
      let recover_string_list name =
        match get name with
        | Some (Json.Array items) ->
            set name
              (Json.Array
                 (List.filter_map
                    (fun (index, item) ->
                      match item with
                      | Json.String _ -> Some item
                      | _ ->
                          diagnose Invalid [ name; string_of_int index ]
                            "skipped malformed recognized value";
                          None)
                    (List.mapi (fun index item -> (index, item)) items)))
        | Some _ ->
            diagnose Invalid [ name ] "skipped malformed recognized value";
            remove name
        | None -> ()
      in
      recover_string_list "instructions";
      (match get "skills" with
       | Some (Json.Array _) -> recover_string_list "skills"
       | _ -> ());
      (* Native permission rules recover per item. *)
      (match get "permissions" with
       | Some (Json.Array rules) ->
           let kept =
             List.filter_map
               (fun (index, item) ->
                 match item with
                 | Json.Object _ -> (
                     match
                       ( Option.bind (Json.find "action" item) Json.as_string,
                         Option.bind (Json.find "resource" item) Json.as_string,
                         Option.bind (Json.find "effect" item) Json.as_string )
                     with
                     | Some action, Some resource, Some effect
                       when valid_effect effect ->
                         Some (rule action resource effect)
                     | _ ->
                         diagnose Invalid
                           [ "permissions"; string_of_int index ]
                           "skipped malformed recognized value";
                         None)
                 | _ ->
                     diagnose Invalid [ "permissions"; string_of_int index ]
                       "skipped malformed recognized value";
                     None)
               (List.mapi (fun index item -> (index, item)) rules)
           in
           (* An explicit native array survives even when every
              rule is malformed (normalize.ts: Array.isArray). *)
           set "permissions" (Json.Array kept)
       | Some _ ->
           diagnose Invalid [ "permissions" ]
             "skipped malformed recognized value";
           remove "permissions"
       | None -> ());
      (* Malformed collection roots are omitted, not synthesized. *)
      List.iter
        (fun (name, is_valid) ->
          match get name with
          | Some value when not (is_valid value) ->
              diagnose Invalid [ name ] "skipped malformed recognized value";
              remove name
          | _ -> ())
        [
          ("references", (function Json.Object _ -> true | _ -> false));
          ("commands", (function Json.Object _ -> true | _ -> false));
          ("agents", (function Json.Object _ -> true | _ -> false));
          ("providers", (function Json.Object _ -> true | _ -> false));
        ];
      (* --- compaction leaves --- *)
      (match get "compaction" with
       | Some (Json.Object compaction) ->
           let compaction = ref compaction in
           List.iter
             (fun key ->
               if List.mem_assoc key !compaction then
                 diagnose Unsupported [ "compaction"; key ]
                   "omitted unsupported legacy setting";
               compaction := List.remove_assoc key !compaction)
             [ "tail_turns"; "prune" ];
           (match List.assoc_opt "preserve_recent_tokens" !compaction with
            | Some legacy ->
                let native =
                  match List.assoc_opt "keep" !compaction with
                  | Some (Json.Object keep) -> List.assoc_opt "tokens" keep
                  | _ -> None
                in
                (match native with
                 | Some native when not (Json.equal legacy native) ->
                     diagnose Conflict [ "compaction"; "keep"; "tokens" ]
                       "retained native value over legacy value"
                 | Some _ -> ()
                 | None ->
                     let keep =
                       match List.assoc_opt "keep" !compaction with
                       | Some (Json.Object keep) -> keep
                       | _ -> []
                     in
                     compaction :=
                       ("keep", Json.Object (("tokens", legacy) :: keep))
                       :: List.remove_assoc "keep" !compaction);
                compaction :=
                  List.remove_assoc "preserve_recent_tokens" !compaction
            | None -> ());
           (match List.assoc_opt "reserved" !compaction with
            | Some legacy ->
                (match List.assoc_opt "buffer" !compaction with
                 | Some native ->
                     if not (Json.equal legacy native) then
                       diagnose Conflict [ "compaction"; "buffer" ]
                         "retained native value over legacy value"
                 | None ->
                     compaction := ("buffer", legacy) :: !compaction);
                compaction := List.remove_assoc "reserved" !compaction
            | None -> ());
           (match List.assoc_opt "buffer" !compaction with
            | Some (Json.String text)
              when String.length text > 1
                   && text.[String.length text - 1] = '%' -> (
                let number =
                  float_of_string_opt
                    (String.sub text 0 (String.length text - 1))
                in
                match number with
                | Some value when value > 0. && value < 100. -> ()
                | _ ->
                    diagnose Invalid [ "compaction"; "buffer" ]
                      "skipped malformed recognized value";
                    compaction := List.remove_assoc "buffer" !compaction)
            | _ -> ());
           if !compaction = [] then remove "compaction"
           else set "compaction" (Json.Object !compaction)
       | _ -> ());
      (* --- MCP servers and timeouts --- *)
      let expand_timeout value =
        Json.Object
          [
            ("startup", value); ("catalog", value); ("execution", value);
          ]
      in
      (* schema/mcp.ts TimeoutConfig leaves are PositiveInt. *)
      let valid_timeout_number = function
        | Json.Number text -> (
            match float_of_string_opt text with
            | Some value ->
                value > 0. && Float.is_integer value
            | None -> false)
        | _ -> false
      in
      let normalize_timeout ?(report = true) path value =
        match value with
        | Json.Number _ when valid_timeout_number value ->
            Some (expand_timeout value)
        | Json.Object leaves ->
            let kept = ref [] in
            List.iter
              (fun (key, leaf) ->
                (* excess keys are ignored, leaves recover
                   individually (normalize.ts overlay). *)
                if List.mem key [ "startup"; "catalog"; "execution" ] then
                  if valid_timeout_number leaf then
                    kept := (key, leaf) :: !kept
                  else if report then
                    diagnose Invalid (path @ [ key ])
                      "skipped malformed recognized value")
              leaves;
            (* timeout:{} is a valid empty TimeoutConfig.
               Schema order: startup, catalog, execution. *)
            Some
                (Json.Object
                   (List.filter_map
                      (fun key ->
                        Option.map
                          (fun leaf -> (key, leaf))
                          (List.assoc_opt key !kept))
                      [ "startup"; "catalog"; "execution" ]))
        | _ ->
            if report then
              diagnose Invalid path "skipped malformed recognized value";
            None
      in
      let normalize_oauth server =
        match List.assoc_opt "oauth" server with
        | Some (Json.Object oauth) ->
            let pick snake camel =
              match List.assoc_opt camel oauth with
              | Some _ as value -> value
              | None -> List.assoc_opt snake oauth
            in
            let fields =
              List.filter_map
                (fun (snake, camel) ->
                  Option.map (fun value -> (snake, value)) (pick snake camel))
                [
                  ("client_id", "clientId");
                  ("client_secret", "clientSecret");
                  ("scope", "scope");
                  ("callback_port", "callbackPort");
                  ("redirect_uri", "redirectUri");
                ]
            in
            ("oauth", Json.Object fields) :: List.remove_assoc "oauth" server
        | _ -> server
      in
      let normalize_server name value =
        match value with
        | Json.Object server -> (
            (* migrateMcp: legacy [enabled] becomes [disabled]. *)
            let server =
              match List.assoc_opt "enabled" server with
              | Some (Json.Bool enabled) ->
                  ("disabled", Json.Bool (not enabled))
                  :: List.remove_assoc "enabled" server
              | _ -> server
            in
            let server = normalize_oauth server in
            match List.assoc_opt "timeout" server with
            | Some timeout -> (
                match
                  normalize_timeout ~report:false
                    [ "mcp"; "servers"; name; "timeout" ]
                    timeout
                with
                | Some normalized ->
                    Some
                      (Json.Object
                         (("timeout", normalized)
                         :: List.remove_assoc "timeout" server))
                | None ->
                    diagnose Invalid [ "mcp"; "servers"; name ]
                      "skipped malformed recognized value";
                    None)
            | None -> Some (Json.Object server))
        | _ ->
            diagnose Invalid [ "mcp"; "servers"; name ]
              "skipped malformed recognized value";
            None
      in
      (match get "mcp" with
       | Some (Json.Object mcp) ->
           let is_server value =
             match value with
             | Json.Object fields -> (
                 match List.assoc_opt "type" fields with
                 | Some (Json.String ("local" | "remote")) -> true
                 | _ -> false)
             | _ -> false
           in
           let reserved =
             is_server (Option.value (List.assoc_opt "servers" mcp) ~default:Json.Null)
             || is_server
                  (Option.value (List.assoc_opt "timeout" mcp) ~default:Json.Null)
           in
           let legacy_servers, native_servers, timeout_value =
             if reserved then (mcp, [], None)
             else
               let native =
                 match List.assoc_opt "servers" mcp with
                 | Some (Json.Object entries) -> entries
                 | Some _ ->
                     diagnose Invalid [ "mcp"; "servers" ]
                       "skipped malformed recognized value";
                     []
                 | None -> []
               in
               let legacy =
                 List.filter
                   (fun (key, value) ->
                     if key = "servers" || key = "timeout" then false
                     else
                       match value with
                       | Json.Object fields
                         when (not (List.mem_assoc "type" fields))
                              &&
                              match List.assoc_opt "enabled" fields with
                              | Some (Json.Bool _) -> true
                              | _ -> false ->
                           diagnose Unsupported [ "mcp"; key ]
                             "omitted enabled-only legacy MCP entry";
                           false
                       | _ -> true)
                   mcp
               in
               (legacy, native, List.assoc_opt "timeout" mcp)
           in
           let servers =
             let merged =
               List.fold_left
                 (fun acc (name, value) ->
                   (match List.assoc_opt name acc with
                    | Some existing when not (Json.equal existing value) ->
                        diagnose Conflict [ "mcp"; "servers"; name ]
                          "retained native value over legacy value"
                    | _ -> ());
                   (name, value) :: List.remove_assoc name acc)
                 legacy_servers native_servers
               |> List.rev
             in
             List.filter_map
               (fun (name, value) ->
                 Option.map (fun server -> (name, server))
                   (normalize_server name value))
               merged
           in
           let timeout =
             match timeout_value with
             | Some value -> normalize_timeout [ "mcp"; "timeout" ] value
             | None -> None
           in
           let timeout =
             (* experimental.mcp_timeout bounds execution. *)
             let legacy =
               match get "experimental" with
               | Some (Json.Object experimental) ->
                   List.assoc_opt "mcp_timeout" experimental
               | _ -> None
             in
             let positive_int = function
              | Json.Number text -> (
                  match float_of_string_opt text with
                  | Some value ->
                      value > 0. && value = Float.floor value
                  | None -> false)
              | _ -> false
            in
            match legacy with
            | Some value when not (positive_int value) ->
                diagnose Invalid [ "experimental"; "mcp_timeout" ]
                  "skipped malformed recognized value";
                (match get "experimental" with
                 | Some (Json.Object experimental) ->
                     let remaining =
                       List.remove_assoc "mcp_timeout" experimental
                     in
                     if remaining = [] then remove "experimental"
                     else set "experimental" (Json.Object remaining)
                 | _ -> ());
                timeout
            | Some (Json.Number _ as value) ->
                 (match get "experimental" with
                  | Some (Json.Object experimental) ->
                      let remaining =
                        List.remove_assoc "mcp_timeout" experimental
                      in
                      if remaining = [] then remove "experimental"
                      else set "experimental" (Json.Object remaining)
                  | _ -> ());
                 let leaves =
                   match timeout with
                   | Some (Json.Object leaves) -> leaves
                   | _ -> []
                 in
                 List.iter
                   (fun key ->
                     match List.assoc_opt key leaves with
                     | Some existing when not (Json.equal existing value) ->
                         diagnose Conflict [ "mcp"; "timeout"; key ]
                           "retained native value over legacy value"
                     | _ -> ())
                   [ "catalog"; "execution" ];
                 let leaves =
                   List.fold_left
                     (fun acc key ->
                       if List.mem_assoc key acc then acc
                       else (key, value) :: acc)
                     leaves [ "catalog"; "execution" ]
                 in
                 Some
                   (Json.Object
                      (List.filter_map
                         (fun key ->
                           Option.map
                             (fun leaf -> (key, leaf))
                             (List.assoc_opt key leaves))
                         [ "startup"; "catalog"; "execution" ]))
             | _ -> timeout
           in
           let result =
             (match timeout with
              | Some timeout -> [ ("timeout", timeout) ]
              | None -> [])
             @
             if servers = [] then []
             else [ ("servers", Json.Object servers) ]
           in
           if result = [] && mcp <> [] then remove "mcp"
           else set "mcp" (Json.Object result)
       | None -> (
           (* experimental.mcp_timeout is consumed even without mcp. *)
           match get "experimental" with
           | Some (Json.Object experimental) -> (
               match List.assoc_opt "mcp_timeout" experimental with
               | Some (Json.Number text as value)
                 when (match float_of_string_opt text with
                       | Some n -> n > 0. && n = Float.floor n
                       | None -> false) ->
                   let remaining =
                     List.remove_assoc "mcp_timeout" experimental
                   in
                   if remaining = [] then remove "experimental"
                   else set "experimental" (Json.Object remaining);
                   set "mcp"
                     (Json.Object
                        [
                          ( "timeout",
                            Json.Object
                              [ ("catalog", value); ("execution", value) ]
                          );
                        ])
               | Some _ ->
                   diagnose Invalid [ "experimental"; "mcp_timeout" ]
                     "skipped malformed recognized value";
                   let remaining =
                     List.remove_assoc "mcp_timeout" experimental
                   in
                   if remaining = [] then remove "experimental"
                   else set "experimental" (Json.Object remaining)
               | None -> ())
           | _ -> ())
       | _ -> ());
      (* --- formatter / lsp selection maps (normalizeSelection) --- *)
      (match get "formatter" with
       | Some (Json.Bool _) -> ()
       | Some (Json.Object entries) ->
           let string_list = function
             | Json.Array items ->
                 List.for_all
                   (function Json.String _ -> true | _ -> false)
                   items
             | _ -> false
           in
           let valid_entry = function
             | Json.Object fields ->
                 List.for_all
                   (fun (key, value) ->
                     match key with
                     | "disabled" -> (
                         match value with Json.Bool _ -> true | _ -> false)
                     | "command" | "extensions" -> string_list value
                     | "environment" -> (
                         match value with
                         | Json.Object environment ->
                             List.for_all
                               (function
                                 | _, Json.String _ -> true | _ -> false)
                               environment
                         | _ -> false)
                     | _ -> true)
                   fields
             | _ -> false
           in
           let kept =
             List.filter
               (fun (entry, value) ->
                 if valid_entry value then true
                 else begin
                   diagnose Invalid [ "formatter"; entry ]
                     "skipped malformed recognized value";
                   false
                 end)
               entries
           in
           if entries <> [] && kept = [] then remove "formatter"
           else set "formatter" (Json.Object kept)
       | Some _ ->
           diagnose Invalid [ "formatter" ]
             "skipped malformed recognized value";
           remove "formatter"
       | None -> ());
      (* schema/config/lsp.ts: Info = boolean | record of Entry;
         Entry = {disabled:true} | Server{command:string[],
         extensions?:string[], disabled?:boolean,
         env?:record<string,string>, initialization?:record}.
         normalizeSelection drops malformed entries, and a
         non-boolean non-record value entirely. *)
      (match get "lsp" with
       | Some (Json.Bool _) -> ()
       | Some (Json.Object entries) ->
           let string_list = function
             | Json.Array items ->
                 List.for_all
                   (function Json.String _ -> true | _ -> false)
                   items
             | _ -> false
           in
           let valid_entry = function
             | Json.Object fields ->
                 let disabled_only =
                   fields = [ ("disabled", Json.Bool true) ]
                 in
                 let server =
                   match List.assoc_opt "command" fields with
                   | Some command when string_list command ->
                       List.for_all
                         (fun (key, value) ->
                           match key with
                           | "command" -> true
                           | "extensions" -> string_list value
                           | "disabled" -> (
                               match value with
                               | Json.Bool _ -> true
                               | _ -> false)
                           | "env" -> (
                               match value with
                               | Json.Object env ->
                                   List.for_all
                                     (function
                                       | _, Json.String _ -> true
                                       | _ -> false)
                                     env
                               | _ -> false)
                           | "initialization" -> (
                               match value with
                               | Json.Object _ -> true
                               | _ -> false)
                           | _ -> true)
                         fields
                   | _ -> false
                 in
                 disabled_only || server
             | _ -> false
           in
           let kept =
             List.filter
               (fun (entry, value) ->
                 if valid_entry value then true
                 else begin
                   diagnose Invalid [ "lsp"; entry ]
                     "skipped malformed recognized value";
                   false
                 end)
               entries
           in
           if entries <> [] && kept = [] then remove "lsp"
           else set "lsp" (Json.Object kept)
       | Some _ ->
           diagnose Invalid [ "lsp" ] "skipped malformed recognized value";
           remove "lsp"
       | None -> ());
      (* --- experimental / watcher / identities / roots --- *)
      (match get "experimental" with
       | Some (Json.Object experimental) ->
           let experimental = ref experimental in
           List.iter
             (fun key ->
               if List.mem_assoc key !experimental then
                 diagnose Unsupported [ "experimental"; key ]
                   "omitted unsupported legacy setting";
               experimental := List.remove_assoc key !experimental)
             [ "disable_paste_summary"; "batch_tool"; "openTelemetry";
               "primary_tools"; "continue_loop_on_deny" ];
           List.iter
             (fun key ->
               if List.mem_assoc key !experimental then
                 diagnose Removed [ "experimental"; key ]
                   "Use the top-level automations setting. Automations \
                    are enabled by default.";
               experimental := List.remove_assoc key !experimental)
             [ "automations"; "schedules" ];
           if !experimental = [] then remove "experimental"
           else set "experimental" (Json.Object !experimental)
       | Some _ ->
           diagnose Invalid [ "experimental" ]
             "skipped malformed recognized value";
           remove "experimental"
       | None -> ());
      (match get "watcher" with
       | Some (Json.Object watcher) -> (
           match List.assoc_opt "ignore" watcher with
           | Some (Json.Array items) ->
               let kept =
                 List.filter_map
                   (fun (index, item) ->
                     match item with
                     | Json.String _ -> Some item
                     | _ ->
                         diagnose Invalid
                           [ "watcher"; "ignore"; string_of_int index ]
                           "skipped malformed recognized value";
                         None)
                   (List.mapi (fun index item -> (index, item)) items)
               in
               set "watcher"
                 (Json.Object [ ("ignore", Json.Array kept) ])
           | Some _ ->
               diagnose Invalid [ "watcher"; "ignore" ]
                 "skipped malformed recognized value";
               set "watcher" (Json.Object [])
           | None -> set "watcher" (Json.Object []))
       | Some _ ->
           diagnose Invalid [ "watcher" ]
             "skipped malformed recognized value";
           remove "watcher"
       | None -> ());
      (match get "identities" with
       | Some (Json.Object _) | None -> ()
       | Some _ ->
           diagnose Invalid [ "identities" ]
             "skipped malformed recognized value";
           remove "identities");
      (match get "skills" with
       | Some (Json.Object _) | Some (Json.Array _) | None -> ()
       | Some _ ->
           diagnose Invalid [ "skills" ]
             "skipped malformed recognized value";
           remove "skills");
      (match get "mcp" with
       | Some (Json.Object _) | None -> ()
       | Some _ ->
           diagnose Invalid [ "mcp" ] "skipped malformed recognized value";
           remove "mcp");
      (match get "compaction" with
       | Some (Json.Object compaction) ->
           let nonneg_int = function
             | Json.Number text -> (
                 match float_of_string_opt text with
                 | Some value -> value >= 0. && Float.is_integer value
                 | None -> false)
             | _ -> false
           in
           let percent text =
             (* ^([1-9]\d?(\.\d+)?)%$ *)
             let len = String.length text in
             len >= 2 && text.[len - 1] = '%'
             &&
             let body = String.sub text 0 (len - 1) in
             match String.split_on_char '.' body with
             | [ whole ] ->
                 (String.length whole = 1 || String.length whole = 2)
                 && whole.[0] >= '1' && whole.[0] <= '9'
                 && String.for_all (fun c -> c >= '0' && c <= '9') whole
             | [ whole; frac ] ->
                 (String.length whole = 1 || String.length whole = 2)
                 && whole.[0] >= '1' && whole.[0] <= '9'
                 && String.for_all (fun c -> c >= '0' && c <= '9') whole
                 && frac <> ""
                 && String.for_all (fun c -> c >= '0' && c <= '9') frac
             | _ -> false
           in
           let compaction =
             List.filter_map
               (fun (key, value) ->
                 match key with
                 | "auto" | "background" -> (
                     match value with
                     | Json.Bool _ -> Some (key, value)
                     | _ ->
                         diagnose Invalid [ "compaction"; key ]
                           "skipped malformed recognized value";
                         None)
                 | "keep" -> (
                     match value with
                     | Json.Object keep -> (
                         match List.assoc_opt "tokens" keep with
                         | Some tokens when nonneg_int tokens ->
                             Some ("keep", Json.Object [ ("tokens", tokens) ])
                         | Some _ ->
                             diagnose Invalid
                               [ "compaction"; "keep"; "tokens" ]
                               "skipped malformed recognized value";
                             None
                         | None -> None)
                     | _ ->
                         diagnose Invalid [ "compaction"; "keep" ]
                           "skipped malformed recognized value";
                         None)
                 | "buffer" -> (
                     match value with
                     | Json.String text when percent text -> Some (key, value)
                     | Json.Number _ when nonneg_int value -> Some (key, value)
                     | _ ->
                         diagnose Invalid [ "compaction"; "buffer" ]
                           "skipped malformed recognized value";
                         None)
                 | _ -> None)
               compaction
           in
           if compaction = [] && get "compaction" <> Some (Json.Object [])
           then remove "compaction"
           else set "compaction" (Json.Object compaction)
       | Some _ ->
           diagnose Invalid [ "compaction" ]
             "skipped malformed recognized value";
           remove "compaction"
       | None -> ());
      (* --- nested atomic schemas (schema/config/*.ts): invalid
         leaves drop with a diagnostic, valid siblings stay.
         media/tool_output PositiveInt leaves, websearch
         false|{provider}, worktree {directory non-empty trimmed},
         warming bool|{prompt,interval,duration}, references
         entries string|Git|Local, enterprise {url}. --- *)
      let positive_int = function
        | Json.Number text -> (
            match float_of_string_opt text with
            | Some value ->
                value >= 1. && Float.is_integer value
                && abs_float value <= 9007199254740991.
            | None -> false)
        | _ -> false
      in
      let leaf_filter path spec fields =
        List.filter
          (fun (key, value) ->
            match List.assoc_opt key spec with
            | None -> true
            | Some valid ->
                if valid value then true
                else begin
                  diagnose Invalid (path @ [ key ])
                    "skipped malformed recognized value";
                  false
                end)
          fields
      in
      let bool_leaf = function Json.Bool _ -> true | _ -> false in
      let string_leaf = function Json.String _ -> true | _ -> false in
      (* Atomic native fields (normalize.ts nativeAtomic): decode
         is all-or-nothing per field, unknown keys stripped, one
         diagnostic at the field path. *)
      let duration_millis = function
        | Json.String text -> (
            match String.split_on_char ' ' (String.trim text) with
            | [ number; unit ] -> (
                match float_of_string_opt number with
                | Some value ->
                    let factor =
                      match unit with
                      | "millisecond" | "milliseconds" | "millis" | "ms" ->
                          Some 1.
                      | "second" | "seconds" | "s" -> Some 1000.
                      | "minute" | "minutes" | "m" -> Some 60000.
                      | "hour" | "hours" | "h" -> Some 3600000.
                      | "day" | "days" | "d" -> Some 86400000.
                      | "week" | "weeks" | "w" -> Some 604800000.
                      | _ -> None
                    in
                    Option.map (fun factor -> value *. factor) factor
                | None -> None)
            | _ -> None)
        | _ -> None
      in
      let canonical_duration value =
        match duration_millis value with
        | Some millis when Float.is_integer millis ->
            Some
              (Json.String
                 (Printf.sprintf "%d millis" (int_of_float millis)))
        | Some _ -> Some value
        | None -> None
      in
      (match get "media" with
       | Some (Json.Object media) -> (
           match List.assoc_opt "image" media with
           | Some (Json.Object image) ->
               let valid =
                 List.for_all
                   (fun (key, value) ->
                     match key with
                     | "auto_resize" -> bool_leaf value
                     | "max_width" | "max_height" | "max_base64_bytes" ->
                         positive_int value
                     | _ -> true)
                   image
               in
               if valid then
                 set "media"
                   (Json.Object
                      [ ( "image",
                          Json.Object
                            (List.filter
                               (fun (key, _) ->
                                 List.mem key
                                   [ "auto_resize"; "max_width";
                                     "max_height"; "max_base64_bytes" ])
                               image) ) ])
               else begin
                 diagnose Invalid [ "media" ]
                   "skipped malformed recognized value";
                 remove "media"
               end
           | Some _ ->
               diagnose Invalid [ "media" ]
                 "skipped malformed recognized value";
               remove "media"
           | None -> set "media" (Json.Object []))
       | Some _ ->
           diagnose Invalid [ "media" ] "skipped malformed recognized value";
           remove "media"
       | None -> ());
      (match get "tool_output" with
       | Some (Json.Object fields) ->
           let valid =
             List.for_all
               (fun (key, value) ->
                 match key with
                 | "max_lines" | "max_bytes" -> positive_int value
                 | _ -> true)
               fields
           in
           if valid then
             set "tool_output"
               (Json.Object
                  (List.filter
                     (fun (key, _) ->
                       List.mem key [ "max_lines"; "max_bytes" ])
                     fields))
           else begin
             diagnose Invalid [ "tool_output" ]
               "skipped malformed recognized value";
             remove "tool_output"
           end
       | Some _ ->
           diagnose Invalid [ "tool_output" ]
             "skipped malformed recognized value";
           remove "tool_output"
       | None -> ());
      (match get "websearch" with
       | Some (Json.Bool false) | None -> ()
       | Some (Json.Object fields) -> (
           match List.assoc_opt "provider" fields with
           | Some (Json.String _ as provider) ->
               set "websearch"
                 (Json.Object [ ("provider", provider) ])
           | _ ->
               diagnose Invalid [ "websearch" ]
                 "skipped malformed recognized value";
               remove "websearch")
       | Some _ ->
           diagnose Invalid [ "websearch" ]
             "skipped malformed recognized value";
           remove "websearch");
      (match get "worktree" with
       | Some (Json.Object fields) -> (
           match List.assoc_opt "directory" fields with
           | Some (Json.String directory)
             when String.trim directory <> "" ->
               set "worktree"
                 (Json.Object
                    [ ("directory", Json.String (String.trim directory)) ])
           | _ ->
               diagnose Invalid [ "worktree" ]
                 "skipped malformed recognized value";
               remove "worktree")
       | Some _ ->
           diagnose Invalid [ "worktree" ]
             "skipped malformed recognized value";
           remove "worktree"
       | None -> ());
      (match get "warming" with
       | Some (Json.Bool _) | None -> ()
       | Some (Json.Object fields) ->
           let decoded =
             List.filter_map
               (fun (key, value) ->
                 match key with
                 | "prompt" ->
                     if string_leaf value then Some (key, value) else None
                 | "interval" ->
                     if value = Json.String "auto" then Some (key, value)
                     else
                       Option.map
                         (fun v -> (key, v))
                         (canonical_duration value)
                 | "duration" ->
                     Option.map
                       (fun v -> (key, v))
                       (canonical_duration value)
                 | _ -> Some (key, value))
               fields
           in
           let valid =
             List.for_all
               (fun (key, _) ->
                 List.mem_assoc key decoded
                 || not
                      (List.mem key [ "prompt"; "interval"; "duration" ]))
               fields
           in
           if valid then
             set "warming"
               (Json.Object
                  (List.filter
                     (fun (key, _) ->
                       List.mem key [ "prompt"; "interval"; "duration" ])
                     decoded))
           else begin
             diagnose Invalid [ "warming" ]
               "skipped malformed recognized value";
             remove "warming"
           end
       | Some _ ->
           diagnose Invalid [ "warming" ]
             "skipped malformed recognized value";
           remove "warming");
      (match get "enterprise" with
       | Some (Json.Object fields) -> (
           match List.assoc_opt "url" fields with
           | Some (Json.String _ as url) ->
               set "enterprise" (Json.Object [ ("url", url) ])
           | None -> set "enterprise" (Json.Object [])
           | Some _ ->
               diagnose Invalid [ "enterprise" ]
                 "skipped malformed recognized value";
               remove "enterprise")
       | Some _ ->
           diagnose Invalid [ "enterprise" ]
             "skipped malformed recognized value";
           remove "enterprise"
       | None -> ());
      (* --- entry-level schemas (schema/config/{command,plugin,
         identity,reference}.ts): a malformed entry drops whole
         (not leaf-wise), unknown keys are stripped, and an empty
         collection is kept. Verified against v2.5.1 debug config:
         commands {} / references {} / plugins [] / identities {}
         all survive when every entry is invalid. --- *)
      let keep_keys keys fields =
        List.filter (fun (key, _) -> List.mem key keys) fields
      in
      let optional_string fields key =
        match List.assoc_opt key fields with
        | None | Some (Json.String _) -> true
        | Some _ -> false
      in
      let optional_bool fields key =
        match List.assoc_opt key fields with
        | None | Some (Json.Bool _) -> true
        | Some _ -> false
      in
      let no_chars chars text =
        text <> ""
        && String.for_all (fun c -> not (String.contains chars c)) text
      in
      let selection_ok = function
        | Json.Object fields ->
            (match List.assoc_opt "providerID" fields with
             | Some (Json.String provider) -> no_chars "/#" provider
             | _ -> false)
            && (match List.assoc_opt "model" fields with
                | Some (Json.String model) -> no_chars "#" model
                | _ -> false)
            && (match List.assoc_opt "variant" fields with
                | None -> true
                | Some (Json.String variant) -> no_chars "#" variant
                | Some _ -> false)
        | _ -> false
      in
      (match get "commands" with
       | Some (Json.Object entries) ->
           let kept =
             List.filter_map
               (fun (name, entry) ->
                 match entry with
                 | Json.Object fields
                   when (match List.assoc_opt "template" fields with
                         | Some (Json.String _) -> true
                         | _ -> false)
                        && optional_string fields "description"
                        && optional_string fields "agent"
                        && optional_bool fields "subagent"
                        && optional_bool fields "subtask"
                        && (match List.assoc_opt "model" fields with
                            | None -> true
                            | Some model -> selection_ok model) ->
                     Some
                       ( name,
                         Json.Object
                           (keep_keys
                              [ "template"; "description"; "agent";
                                "model"; "subagent"; "subtask" ]
                              fields) )
                 | _ ->
                     diagnose Invalid [ "commands"; name ]
                       "skipped malformed recognized value";
                     None)
               entries
           in
           set "commands" (Json.Object kept)
       | _ -> ());
      (match get "plugins" with
       | Some (Json.Array items) ->
           let kept =
             List.filter_map
               (fun (index, item) ->
                 match item with
                 | Json.String _ -> Some item
                 | Json.Object fields
                   when (match List.assoc_opt "package" fields with
                         | Some (Json.String _) -> true
                         | _ -> false)
                        && (match List.assoc_opt "options" fields with
                            | None | Some (Json.Object _) -> true
                            | Some _ -> false) ->
                     Some
                       (Json.Object
                          (keep_keys [ "package"; "options" ] fields))
                 | _ ->
                     diagnose Invalid [ "plugins"; string_of_int index ]
                       "skipped malformed recognized value";
                     None)
               (List.mapi (fun index item -> (index, item)) items)
           in
           set "plugins" (Json.Array kept)
       | Some _ ->
           diagnose Invalid [ "plugins" ]
             "skipped malformed recognized value";
           remove "plugins"
       | None -> ());
      (match get "identities" with
       | Some (Json.Object entries) ->
           let required_string fields key =
             match List.assoc_opt key fields with
             | Some (Json.String _) -> true
             | _ -> false
           in
           let kept =
             List.filter_map
               (fun (name, entry) ->
                 let valid =
                   match entry with
                   | Json.Object fields -> (
                       match List.assoc_opt "type" fields with
                       | Some (Json.String "oidc") ->
                           required_string fields "name"
                           && required_string fields "issuer"
                           && required_string fields "client_id"
                           && optional_string fields "client_secret"
                           && optional_string fields "scope"
                           && optional_string fields "redirect_uri"
                           && (match List.assoc_opt "token" fields with
                               | None
                               | Some
                                   (Json.String ("access" | "id")) ->
                                   true
                               | Some _ -> false)
                           && (match
                                 List.assoc_opt "callback_port" fields
                               with
                               | None -> true
                               | Some (Json.Number text) -> (
                                   match float_of_string_opt text with
                                   | Some value ->
                                       Float.is_integer value
                                       && value >= 1. && value <= 65535.
                                   | None -> false)
                               | Some _ -> false)
                       | Some (Json.String "command") ->
                           required_string fields "name"
                           && (match List.assoc_opt "command" fields with
                               | Some (Json.Array items) ->
                                   List.for_all
                                     (function
                                       | Json.String _ -> true
                                       | _ -> false)
                                     items
                               | _ -> false)
                       | _ -> false)
                   | _ -> false
                 in
                 if valid then
                   match entry with
                   | Json.Object fields ->
                       Some
                         ( name,
                           Json.Object
                             (keep_keys
                                [ "type"; "name"; "issuer"; "client_id";
                                  "client_secret"; "scope"; "token";
                                  "callback_port"; "redirect_uri";
                                  "command" ]
                                fields) )
                   | _ -> None
                 else begin
                   diagnose Invalid [ "identities"; name ]
                     "skipped malformed recognized value";
                   None
                 end)
               entries
           in
           set "identities" (Json.Object kept)
       | _ -> ());
      (match get "references" with
       | Some (Json.Object entries) ->
           (* Union order String | Git | Local: an entry with both
              repository and path decodes as Git, path stripped. *)
           let kept =
             List.filter_map
               (fun (name, entry) ->
                 let decoded =
                   match entry with
                   | Json.String _ -> Some entry
                   | Json.Object fields
                     when (match List.assoc_opt "repository" fields with
                           | Some (Json.String _) -> true
                           | _ -> false)
                          && optional_string fields "branch"
                          && optional_string fields "description"
                          && optional_bool fields "hidden" ->
                       Some
                         (Json.Object
                            (keep_keys
                               [ "repository"; "branch"; "description";
                                 "hidden" ]
                               fields))
                   | Json.Object fields
                     when (match List.assoc_opt "path" fields with
                           | Some (Json.String _) -> true
                           | _ -> false)
                          && optional_string fields "description"
                          && optional_bool fields "hidden" ->
                       Some
                         (Json.Object
                            (keep_keys
                               [ "path"; "description"; "hidden" ]
                               fields))
                   | _ -> None
                 in
                 match decoded with
                 | Some value -> Some (name, value)
                 | None ->
                     diagnose Invalid [ "references"; name ]
                       "skipped malformed recognized value";
                     None)
               entries
           in
           set "references" (Json.Object kept)
       | _ -> ());
      (* --- deep schemas: experimental / agents / providers
         (schema/config/{experimental,agent,provider}.ts).
         Invalid leaves drop with a diagnostic, siblings stay;
         unknown keys are kept (StructWithRest / passthrough). --- *)
      let nonneg_int = function
        | Json.Number text -> (
            match float_of_string_opt text with
            | Some value -> value >= 0. && Float.is_integer value
            | None -> false)
        | _ -> false
      in
      let number_leaf = function Json.Number _ -> true | _ -> false in
      let string_array = function
        | Json.Array items ->
            List.for_all (function Json.String _ -> true | _ -> false) items
        | _ -> false
      in
      let string_record = function
        | Json.Object fields ->
            List.for_all
              (fun (_, v) -> match v with Json.String _ -> true | _ -> false)
              fields
        | _ -> false
      in
      let selection_leaf = function
        | Json.String text -> String.contains text '/'
        | Json.Object fields ->
            (match List.assoc_opt "providerID" fields with
             | Some (Json.String _) -> true
             | _ -> false)
            && (match
                  ( List.assoc_opt "modelID" fields,
                    List.assoc_opt "model" fields )
                with
                | Some (Json.String _), _ | _, Some (Json.String _) -> true
                | _ -> false)
        | _ -> false
      in

      (* --- nested deep schemas: settings / compatibility /
         capabilities / variants / realtime / request
         (schema/provider.ts, model.ts, model-compatibility.ts,
         config/provider.ts). Named leaves validated, rest kept. --- *)
      let enum_leaf values = function
        | Json.String text -> List.mem text values
        | _ -> false
      in
      let timeout_leaf = function
        | Json.Number _ | Json.Bool false -> true
        | _ -> false
      in
      let compaction_leaf = function
        | Json.Object fields ->
            enum_leaf [ "summary"; "native" ]
              (Option.value (List.assoc_opt "type" fields)
                 ~default:Json.Null)
        | _ -> false
      in
      let cache_leaf = function
        | Json.Object fields ->
            (match List.assoc_opt "ttl" fields with
             | None -> true
             | Some (Json.String ttl) ->
                 let n = String.length ttl in
                 n >= 2
                 && List.exists
                      (fun suffix ->
                        String.ends_with ~suffix ttl
                        && String.for_all
                             (fun c -> c >= '0' && c <= '9')
                             (String.sub ttl 0 (n - String.length suffix))
                        && n > String.length suffix)
                      [ "ms"; "s"; "m"; "h"; "d" ]
             | Some _ -> false)
            && (match List.assoc_opt "warming" fields with
                | None | Some (Json.Bool _) -> true
                | Some (Json.Object warming) ->
                    (match List.assoc_opt "interval" warming with
                     | None | Some (Json.String _) -> true
                     | Some _ -> false)
                    && (match List.assoc_opt "duration" warming with
                        | None | Some (Json.String _) -> true
                        | Some _ -> false)
                | Some _ -> false)
        | _ -> false
      in
      let tls_leaf = function
        | Json.Object fields ->
            (match List.assoc_opt "cert" fields with
             | Some (Json.String _) -> true
             | _ -> false)
            && (match List.assoc_opt "key" fields with
                | Some (Json.String _) -> true
                | _ -> false)
            && (match List.assoc_opt "passphrase" fields with
                | None | Some (Json.String _) -> true
                | Some _ -> false)
        | _ -> false
      in
      (* Validate named settings leaves in place; [model] settings
         only name compaction/cache/encoding (rest is provider
         options), provider settings also name timeouts/transport/
         tls. Returns filtered fields. *)
      let settings_filter path model fields =
        leaf_filter path
          ((if model then []
            else
              [ ("timeout", timeout_leaf);
                ("headerTimeout", timeout_leaf);
                ("chunkTimeout", timeout_leaf);
                ("transport", enum_leaf [ "http"; "websocket" ]);
                ("tls", tls_leaf) ])
          @ [ ("compaction", compaction_leaf); ("cache", cache_leaf);
              ("encoding", enum_leaf [ "zstd"; "gzip"; "none" ]) ])
          fields
      in
      let compatibility_filter path fields =
        leaf_filter path
          [ ("reasoningField", string_leaf);
            ("requireReasoning", bool_leaf);
            ( "maxTokensField",
              enum_leaf [ "max_completion_tokens"; "max_tokens" ] );
            ("requireFinishReason", bool_leaf);
            ("requireAssistantAfterTool", bool_leaf);
            ("supportsPromptCacheKey", bool_leaf);
            ("streamUsage", bool_leaf);
            ("cacheFormat", enum_leaf [ "anthropic"; "alibaba" ]);
            ("requireSignature", bool_leaf);
            ("supportsThinkingBlockBinding", bool_leaf);
            ("supportsEffortUpdates", bool_leaf);
            ("supportsSystemUpdates", bool_leaf);
            ("mediaInput", enum_leaf [ "assets"; "state"; "root" ]) ]
          fields
      in
      let reasoning_leaf = function
        | Json.Object fields -> (
            match List.assoc_opt "supported" fields with
            | Some (Json.Bool false) -> true
            | Some (Json.Bool true) ->
                (match List.assoc_opt "toggle" fields with
                 | None | Some (Json.Bool _) -> true
                 | Some _ -> false)
                && (match List.assoc_opt "effort" fields with
                    | None -> true
                    | Some value -> string_array value)
                && (match List.assoc_opt "budget" fields with
                    | None -> true
                    | Some (Json.Object budget) ->
                        List.for_all
                          (fun key ->
                            match List.assoc_opt key budget with
                            | None -> true
                            | Some (Json.Number text) ->
                                (match float_of_string_opt text with
                                 | Some value -> Float.is_integer value
                                 | None -> false)
                            | Some _ -> false)
                          [ "min"; "max" ]
                    | Some _ -> false)
            | _ -> false)
        | _ -> false
      in
      let capabilities_filter path fields =
        leaf_filter path
          [ ("tools", bool_leaf);
            ( "freeform",
              function
              | Json.Array items ->
                  List.for_all
                    (enum_leaf [ "text"; "regex"; "lark" ])
                    items
              | _ -> false );
            ("input", string_array); ("output", string_array);
            ("temperature", bool_leaf); ("reasoning", reasoning_leaf) ]
          fields
      in
      let realtime_leaf = function
        | Json.Object fields ->
            (match List.assoc_opt "protocol" fields with
             | Some (Json.String _) -> true
             | _ -> false)
            && (match List.assoc_opt "transports" fields with
                | None -> true
                | Some (Json.Array items) ->
                    List.for_all
                      (enum_leaf [ "webrtc"; "websocket" ])
                      items
                | Some _ -> false)
            && (match List.assoc_opt "auth" fields with
                | None -> true
                | Some value ->
                    enum_leaf [ "ephemeral"; "none"; "direct" ] value)
        | _ -> false
      in
      (* Nested object leaf: filter inside when object, diagnose
         and drop when not. *)
      let nested_filter path key filter fields =
        match List.assoc_opt key fields with
        | Some (Json.Object inner) ->
            (key, Json.Object (filter (path @ [ key ]) inner))
            :: List.remove_assoc key fields
        | Some _ ->
            diagnose Invalid (path @ [ key ])
              "skipped malformed recognized value";
            List.remove_assoc key fields
        | None -> fields
      in
      (match get "experimental" with
       | Some (Json.Object experimental) ->
           let flag_keys =
             [ "portable_shell_scanner"; "codemode_vm"; "session_tools";
               "all_flags"; "part_rows"; "todo"; "media_blob";
               "session_asset"; "artifacts"; "console_watches";
               "model_promotions"; "model_speeds"; "full_codemode";
               "codemode_wait"; "subagent_join"; "codemode_repl";
               "codemode_shell_timeout"; "codemode_agents"; "machines";
               "home_memory"; "project_overlay"; "opencode_api";
               "idle_compaction"; "compaction_jobs"; "sqlite_fts";
               "portkey"; "bifrost"; "gateway_discovery";
               "identity_status"; "browser_stream_tunnel"; "rich_media";
               "mcp_apps"; "no_project"; "sidebar_multi_select";
               "env_secrets" ]
           in
           let generate video = function
             | Json.Bool _ -> true
             | Json.Object fields ->
                 (match List.assoc_opt "model" fields with
                  | None -> true
                  | Some value -> selection_leaf value)
                 && ((not video)
                     || match List.assoc_opt "duration" fields with
                        | None -> true
                        | Some value -> positive_int value)
             | _ -> false
           in
           let known_keys =
             flag_keys
             @ [ "video_generate"; "image_generate"; "subagent_depth";
                 "location_idle_timeout"; "machine_relays" ]
           in
           let experimental =
             leaf_filter [ "experimental" ]
               (List.map (fun k -> (k, bool_leaf)) flag_keys
               @ [ ("video_generate", generate true);
                   ("image_generate", generate false);
                   ("subagent_depth", nonneg_int);
                   ( "location_idle_timeout",
                     fun v ->
                       v = Json.Bool false || duration_millis v <> None );
                   ( "machine_relays",
                     fun v ->
                       v = Json.Bool false
                       || match v with
                          | Json.Array items ->
                              List.for_all
                                (function
                                  | Json.String url ->
                                      String.starts_with ~prefix:"http://" url
                                      || String.starts_with
                                           ~prefix:"https://" url
                                  | _ -> false)
                                items
                          | _ -> false ) ])
               (List.filter
                  (fun (key, _) -> List.mem key known_keys)
                  experimental)
           in
           let experimental =
             List.map
               (fun (key, value) ->
                 if key = "location_idle_timeout" then
                   match canonical_duration value with
                   | Some canonical -> (key, canonical)
                   | None -> (key, value)
                 else (key, value))
               experimental
           in
           if experimental = [] then
             (* explicit {} survives; all-invalid/unknown-only
                does not (normalizeExperimental) *)
             if get "experimental" = Some (Json.Object []) then
               set "experimental" (Json.Object [])
             else remove "experimental"
           else set "experimental" (Json.Object experimental)
       | _ -> ());
      (match get "agents" with
       | Some (Json.Object entries) ->
           let color_leaf = function
             | Json.String text ->
                 String.length text = 7 && text.[0] = '#'
                 && String.for_all
                      (fun c ->
                        (c >= '0' && c <= '9')
                        || (c >= 'a' && c <= 'f')
                        || (c >= 'A' && c <= 'F'))
                      (String.sub text 1 6)
             | _ -> false
           in
           let rules_leaf = function
             | Json.Array items ->
                 List.for_all
                   (function
                     | Json.Object rule_fields -> (
                         match
                           ( List.assoc_opt "action" rule_fields,
                             List.assoc_opt "resource" rule_fields,
                             List.assoc_opt "effect" rule_fields )
                         with
                         | Some (Json.String _), Some (Json.String _),
                           Some (Json.String effect) ->
                             valid_effect effect
                         | _ -> false)
                     | _ -> false)
                   items
             | _ -> false
           in
           let entries =
             List.filter_map
               (fun (name, entry) ->
                 match entry with
                 | Json.Object fields ->
                     (* decodeMap(ConfigAgent.Info): any invalid
                        field drops the whole agent with one
                        diagnostic at the entry path; color alone
                        is caught and dropped silently. Unknown
                        keys are stripped. *)
                     let fields =
                       match List.assoc_opt "color" fields with
                       | Some color when not (color_leaf color) ->
                           List.remove_assoc "color" fields
                       | _ -> fields
                     in
                     let fields =
                       List.filter
                         (fun (key, _) ->
                           List.mem key
                             [ "model"; "request"; "system";
                               "description"; "mode"; "hidden"; "color";
                               "steps"; "disabled"; "permissions" ])
                         fields
                     in
                     let before = !diagnostics in
                     let filtered =
                       leaf_filter [ "agents"; name ]
                         [ ("model", selection_leaf);
                           ("system", string_leaf);
                           ("description", string_leaf);
                           ( "mode",
                             fun v ->
                               List.mem v
                                 [ Json.String "subagent";
                                   Json.String "primary";
                                   Json.String "all" ] );
                           ("hidden", bool_leaf); ("color", color_leaf);
                           ("steps", positive_int);
                           ("disabled", bool_leaf);
                           ("permissions", rules_leaf) ]
                         fields
                       |> nested_filter [ "agents"; name ] "request"
                            (fun path inner ->
                              leaf_filter path
                                [ ("headers", string_record);
                                  ( "body",
                                    function
                                    | Json.Object _ -> true
                                    | _ -> false ) ]
                                (List.filter
                                   (fun (key, _) ->
                                     List.mem key [ "headers"; "body" ])
                                   inner))
                     in
                     if !diagnostics <> before then begin
                       diagnostics := before;
                       diagnose Invalid [ "agents"; name ]
                         "skipped malformed recognized value";
                       None
                     end
                     else
                       let filtered =
                         match List.assoc_opt "permissions" filtered with
                         | Some (Json.Array items) ->
                             ( "permissions",
                               Json.Array
                                 (List.map
                                    (function
                                      | Json.Object rule_fields ->
                                          Json.Object
                                            (List.filter
                                               (fun (key, _) ->
                                                 List.mem key
                                                   [ "action"; "resource";
                                                     "effect" ])
                                               rule_fields)
                                      | item -> item)
                                    items) )
                             :: List.remove_assoc "permissions" filtered
                         | _ -> filtered
                       in
                       Some (name, Json.Object filtered)
                 | _ ->
                     diagnose Invalid [ "agents"; name ]
                       "skipped malformed recognized value";
                     None)
               entries
           in
           set "agents" (Json.Object entries)
       | _ -> ());
      (match get "providers" with
       | Some (Json.Object entries) ->
           let model_entry provider name entry =
             match entry with
             | Json.Object fields ->
                 let fields =
                   List.filter
                     (fun (key, _) ->
                       List.mem key
                         [ "modelID"; "type"; "family"; "name";
                           "releaseDate"; "compatibility"; "package";
                           "realtime"; "settings"; "headers"; "body";
                           "capabilities"; "variants"; "cost"; "disabled";
                           "limit" ])
                     fields
                 in
                 let fields =
                   leaf_filter [ "providers"; provider; "models"; name ]
                     [ ("name", string_leaf); ("package", string_leaf);
                       ("family", string_leaf); ("modelID", string_leaf);
                       ("disabled", bool_leaf);
                       ( "releaseDate",
                         function
                         | Json.String text ->
                             let n = String.length text in
                             (n = 7 || n = 10)
                             && String.for_all
                                  (fun c ->
                                    (c >= '0' && c <= '9') || c = '-')
                                  text
                         | _ -> false );
                       ("headers", string_record);
                       ( "body",
                         function Json.Object _ -> true | _ -> false ) ]
                     fields
                 in
                 let fields =
                   fields
                   |> nested_filter
                        [ "providers"; provider; "models"; name ]
                        "settings" (fun path -> settings_filter path true)
                   |> nested_filter
                        [ "providers"; provider; "models"; name ]
                        "compatibility" compatibility_filter
                   |> nested_filter
                        [ "providers"; provider; "models"; name ]
                        "capabilities" capabilities_filter
                in
                let fields =
                   leaf_filter
                     [ "providers"; provider; "models"; name ]
                     [ ("type", string_leaf); ("realtime", realtime_leaf) ]
                     fields
                in
                let fields =
                   match List.assoc_opt "variants" fields with
                   | Some (Json.Array variants) ->
                       ( "variants",
                         Json.Array
                           (List.filter_map
                              (fun (index, variant) ->
                                match variant with
                                | Json.Object vfields
                                  when (match
                                          List.assoc_opt "id" vfields
                                        with
                                        | Some (Json.String _) -> true
                                        | _ -> false) ->
                                    Some
                                      (Json.Object
                                         (vfields
                                         |> leaf_filter
                                              [ "providers"; provider;
                                                "models"; name; "variants";
                                                string_of_int index ]
                                              [ ("headers", string_record);
                                                ( "body",
                                                  function
                                                  | Json.Object _ -> true
                                                  | _ -> false ) ]
                                         |> nested_filter
                                              [ "providers"; provider;
                                                "models"; name; "variants";
                                                string_of_int index ]
                                              "settings"
                                              (fun path ->
                                                settings_filter path true)))
                                | _ ->
                                    diagnose Invalid
                                      [ "providers"; provider; "models";
                                        name; "variants";
                                        string_of_int index ]
                                      "skipped malformed recognized value";
                                    None)
                              (List.mapi
                                 (fun index v -> (index, v))
                                 variants)) )
                       :: List.remove_assoc "variants" fields
                   | Some (Json.Object variant_fields) ->
                       (* legacy variants {<id>: {<settings>}} migrate
                          to the native array form *)
                       ( "variants",
                         Json.Array
                           (List.map
                              (fun (variant_id, value) ->
                                match value with
                                | Json.Object entry
                                  when List.mem_assoc "settings" entry
                                       || List.mem_assoc "headers" entry
                                       || List.mem_assoc "body" entry ->
                                    Json.Object
                                      (("id", Json.String variant_id)
                                       :: entry)
                                | _ ->
                                    Json.Object
                                      [
                                        ("id", Json.String variant_id);
                                        ("settings", value);
                                      ])
                              variant_fields) )
                       :: List.remove_assoc "variants" fields
                   | Some _ ->
                       diagnose Invalid
                         [ "providers"; provider; "models"; name;
                           "variants" ]
                         "skipped malformed recognized value";
                       List.remove_assoc "variants" fields
                   | None -> fields
                in
                let fields =
                   match List.assoc_opt "limit" fields with
                   | Some (Json.Object limit) ->
                       ( "limit",
                         Json.Object
                           (leaf_filter
                              [ "providers"; provider; "models"; name;
                                "limit" ]
                              [ ("context", nonneg_int);
                                ("input", nonneg_int);
                                ("output", nonneg_int) ]
                              limit) )
                       :: List.remove_assoc "limit" fields
                   | Some _ ->
                       diagnose Invalid
                         [ "providers"; provider; "models"; name; "limit" ]
                         "skipped malformed recognized value";
                       List.remove_assoc "limit" fields
                   | None -> fields
                 in
                 let cost_ok = function
                   | Json.Object cost ->
                       (match List.assoc_opt "input" cost with
                        | Some v -> number_leaf v
                        | None -> false)
                       && (match List.assoc_opt "output" cost with
                          | Some v -> number_leaf v
                          | None -> false)
                   | _ -> false
                 in
                 let fields =
                   match List.assoc_opt "cost" fields with
                   | Some (Json.Array costs) ->
                       if List.for_all cost_ok costs then fields
                       else begin
                         diagnose Invalid
                           [ "providers"; provider; "models"; name; "cost" ]
                           "skipped malformed recognized value";
                         List.remove_assoc "cost" fields
                       end
                   | Some cost ->
                       if cost_ok cost then fields
                       else begin
                         diagnose Invalid
                           [ "providers"; provider; "models"; name; "cost" ]
                           "skipped malformed recognized value";
                         List.remove_assoc "cost" fields
                       end
                   | None -> fields
                 in
                 Some (name, Json.Object fields)
             | _ ->
                 diagnose Invalid [ "providers"; provider; "models"; name ]
                   "skipped malformed recognized value";
                 None
           in
           let entries =
             List.filter_map
               (fun (name, entry) ->
                 match entry with
                 | Json.Object fields ->
                     (* decodeMap(ConfigProvider.Info): any invalid
                        field or model drops the whole provider. *)
                     let before = !diagnostics in
                     let fields =
                       List.filter
                         (fun (key, _) ->
                           List.mem key
                             [ "canonical"; "name"; "env"; "package";
                               "compatibility"; "settings"; "headers";
                               "body"; "identity"; "discovery"; "models" ])
                         fields
                     in
                     let fields =
                       leaf_filter [ "providers"; name ]
                         [ ("canonical", string_leaf);
                           ("name", string_leaf); ("env", string_array);
                           ("package", string_leaf);
                           ("identity", string_leaf);
                           ("headers", string_record);
                           ( "body",
                             function Json.Object _ -> true | _ -> false );
                           ( "discovery",
                             function
                             | Json.Object d ->
                                 (match List.assoc_opt "format" d with
                                  | Some
                                      (Json.String
                                         ("openai" | "openrouter" | "litellm")) ->
                                      true
                                  | _ -> false)
                                 && (match List.assoc_opt "path" d with
                                     | None -> true
                                     | Some (Json.String path) ->
                                         String.length path > 0
                                         && path.[0] = '/'
                                         && not (String.contains path ' ')
                                     | Some _ -> false)
                             | _ -> false ) ]
                         fields
                       |> nested_filter [ "providers"; name ] "settings"
                            (fun path -> settings_filter path false)
                       |> nested_filter [ "providers"; name ]
                            "compatibility" compatibility_filter
                     in
                     let fields =
                       match List.assoc_opt "models" fields with
                       | Some (Json.Object models) ->
                           ( "models",
                             Json.Object
                               (List.filter_map
                                  (fun (mname, mentry) ->
                                    model_entry name mname mentry)
                                  models) )
                           :: List.remove_assoc "models" fields
                       | Some _ ->
                           diagnose Invalid [ "providers"; name; "models" ]
                             "skipped malformed recognized value";
                           List.remove_assoc "models" fields
                       | None -> fields
                     in
                     if !diagnostics <> before then begin
                       diagnostics := before;
                       diagnose Invalid [ "providers"; name ]
                         "skipped malformed recognized value";
                       None
                     end
                     else Some (name, Json.Object fields)
                 | _ ->
                     diagnose Invalid [ "providers"; name ]
                       "skipped malformed recognized value";
                     None)
               entries
           in
           set "providers" (Json.Object entries)
       | _ -> ());
      (* Remaining native scalars decode all-or-nothing
         (normalize.ts nativeAtomic). *)
      List.iter
        (fun (name, valid) ->
          match get name with
          | Some value when not (valid value) ->
              diagnose Invalid [ name ]
                "skipped malformed recognized value";
              remove name
          | _ -> ())
        [
          ("$schema", (function Json.String _ -> true | _ -> false));
          ("shell", (function Json.String _ -> true | _ -> false));
          ("default_agent", (function Json.String _ -> true | _ -> false));
          ("username", (function Json.String _ -> true | _ -> false));
          ("timezone", (function Json.String _ -> true | _ -> false));
          ("automations", (function Json.Bool _ -> true | _ -> false));
        ];
      (* Encoded output carries only Config.Info fields
         (schema/config.ts); unknown top-level keys are stripped
         silently, like onExcessProperty: "ignore". *)
      let info_fields =
        [ "$schema"; "shell"; "model"; "default_agent"; "update";
          "share"; "enterprise"; "username"; "timezone"; "automations";
          "permissions"; "policies"; "agents"; "snapshots"; "watcher";
          "formatter"; "lsp"; "media"; "tool_output"; "mcp";
          "compaction"; "skills"; "commands"; "instructions";
          "references"; "websearch"; "plugins"; "worktree"; "warming";
          "providers"; "identities"; "experimental" ]
      in
      ( Json.Object
          (List.filter (fun (key, _) -> List.mem key info_fields) !fields),
        List.rev !diagnostics )
  | _ ->
      ( Json.Object [],
        [
          {
            Config.kind = Invalid;
            path = [ "$" ];
            message =
              "rejected configuration because its root is not an object";
          };
        ] )

(* --- document parsing (parseInfo) --- *)

let parse_document ?getenv ~home ~dir ~source text =
  let substituted, references = substitute ?getenv ~home ~dir text in
  match Json.parse substituted with
  | Error _ ->
      ( None,
        [
          {
            source;
            diagnostic =
              {
                Config.kind = Config.Invalid;
                path = [ "$" ];
                message = "rejected malformed JSON or JSONC document";
              };
          };
        ],
        references )
  | Ok value -> (
      let normalized, legacy_diagnostics = normalize_legacy value in
      (* A non-object root is rejected outright: no document
         entry at all (parseInfo returns undefined). *)
      match value with
      | Json.Object _ -> (
          match Config.decode normalized with
          | Ok (info, found) ->
              ( Some info,
                List.map
                  (fun diagnostic -> { source; diagnostic })
                  (legacy_diagnostics @ found),
                references )
          | Error found ->
              ( None,
                List.map
                  (fun diagnostic -> { source; diagnostic })
                  (legacy_diagnostics @ found),
                references ))
      | _ ->
          ( None,
            List.map
              (fun diagnostic -> { source; diagnostic })
              legacy_diagnostics,
            references ))

(* fs.readFileStringSafe: NotFound/AccessDenied yield undefined,
   every other error (EISDIR when OPENCODE_CONFIG points at a
   directory) propagates and fails the load. *)
let read_file_safe path =
  try
    let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
    let buf = Buffer.create 4096 in
    let chunk = Bytes.create 8192 in
    let rec go () =
      match Unix.read fd chunk 0 (Bytes.length chunk) with
      | 0 -> ()
      | n -> Buffer.add_subbytes buf chunk 0 n; go ()
    in
    go ();
    Unix.close fd;
    Some (Buffer.contents buf)
  with
  | Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR | Unix.EACCES | Unix.EPERM), _, _) -> None
  | Unix.Unix_error (error, _, _) ->
      raise
        (Sys_error
           (Printf.sprintf "%s: %s" path (Unix.error_message error)))

let load_file ?getenv ~home path =
  match read_file_safe path with
  | None -> (None, [], [])
  | Some text ->
      let info, diagnostics, references =
        parse_document ?getenv ~home ~dir:(Filename.dirname path) ~source:path
          text
      in
      let entry =
        Option.map (fun info -> Document { path = Some path; info }) info
      in
      (entry, diagnostics, path :: references)

(* loadDirectory: opencode.json then opencode.jsonc, then the
   directory entry itself, even when the directory is absent. *)
let load_directory ?getenv ~home directory =
  let entries, diagnostics, references =
    List.fold_left
      (fun (entries, diagnostics, references) name ->
        let entry, found, refs =
          load_file ?getenv ~home (join directory name)
        in
        ( entries @ Option.to_list entry,
          diagnostics @ found,
          references @ refs ))
      ([], [], []) Config_discovery.names
  in
  (entries @ [ Directory directory ], diagnostics, references)

(* FlagResolve for project_overlay only (flag/resolve.ts): env
   OPENCODE_FLAGS override, then the last experimental document,
   then all/all_flags, then the channel default (on in local/dev,
   off in releases). Channel is the embedded latest here. *)
let project_overlay_enabled ?getenv entries =
  let getenv = Option.value getenv ~default:Sys.getenv_opt in
  let overrides = Option.value (getenv "OPENCODE_FLAGS") ~default:"" in
  let env =
    String.split_on_char ',' overrides
    |> List.map String.trim
    |> List.filter (fun item -> item <> "")
    |> List.map (fun item ->
           if item.[0] = '-' then
             (String.sub item 1 (String.length item - 1), false)
           else (item, true))
    |> List.rev
  in
  let experimental_of = function
    | Document { info; _ } -> List.assoc_opt "experimental" info.Config.extra
    | Integration { info; _ } ->
        List.assoc_opt "experimental" info.Config.extra
    | Wellknown { info; _ } ->
        List.assoc_opt "experimental" info.Config.extra
    | Directory _ -> None
  in
  let last_experimental =
    List.fold_left
      (fun acc entry ->
        match experimental_of entry with
        | Some _ as value -> value
        | None -> acc)
      None entries
  in
  let all_flags =
    List.fold_left
      (fun acc entry ->
        match experimental_of entry with
        | Some experimental -> (
            match Json.find "all_flags" experimental with
            | Some (Json.Bool flag) -> flag
            | _ -> acc)
        | None -> acc)
      false entries
  in
  let override =
    match List.assoc_opt "project_overlay" env with
    | Some _ as value -> value
    | None -> if List.assoc_opt "all" env = Some true then Some true else None
  in
  match override with
  | Some enabled -> enabled
  | None -> (
      let configured =
        match last_experimental with
        | Some experimental -> (
            match Json.find "project_overlay" experimental with
            | Some (Json.Bool flag) -> Some flag
            | _ -> None)
        | None -> None
      in
      match configured with
      | Some enabled -> enabled
      | None -> all_flags)

let load ?getenv ?content ~(paths : Global_paths.t)
    ~(sources : Config_discovery.sources) ~start () =
  let home = paths.home in
  let diagnostics = ref [] in
  let references = ref [] in
  let collect (entries, found, refs) =
    diagnostics := !diagnostics @ found;
    references := !references @ refs;
    entries
  in
  let managed =
    match sources.system with
    | Some (directory, true) -> collect (load_directory ?getenv ~home directory)
    | _ -> []
  in
  let managed_policies =
    managed
    |> List.filter_map (function
         | Document { path; info } -> (
             match info.Config.policies with
             | Some _ ->
                 Some
                   (Document
                      {
                        path;
                        info =
                          { Config.empty with Config.policies = info.policies };
                      })
             | None -> None)
         | Integration _ -> None
         | Wellknown _ -> None
         | Directory _ -> None)
    |> List.rev
  in
  let managed_settings =
    List.map
      (function
        | Document { path; info } ->
            Document
              { path; info = { info with Config.policies = None } }
        | Integration _ as entry -> entry
        | Wellknown _ as entry -> entry
        | Directory _ as entry -> entry)
      managed
  in
  let global_entries =
    match sources.global with
    | Some directory -> collect (load_directory ?getenv ~home directory)
    | None -> []
  in
  let explicit =
    match sources.explicit with
    | Some path ->
        collect
          (let entry, found, refs = load_file ?getenv ~home path in
           (Option.to_list entry, found, refs))
    | None -> []
  in
  let direct =
    List.concat_map
      (fun path ->
        collect
          (let entry, found, refs = load_file ?getenv ~home path in
           (Option.to_list entry, found, refs)))
      sources.direct
  in
  let project =
    sources.project
    |> List.filter (fun (_, present) -> present)
    |> List.concat_map (fun (directory, _) ->
           collect (load_directory ?getenv ~home directory))
  in
  let content_entries =
    match content with
    | None -> []
    | Some text ->
        let info, found, refs =
          parse_document ?getenv ~home ~dir:start
            ~source:"OPENCODE_CONFIG_CONTENT" text
        in
        diagnostics := !diagnostics @ found;
        references := !references @ refs;
        Option.to_list
          (Option.map (fun info -> Document { path = None; info }) info)
  in
  (* Project overlay: <global config>/project/<project-id>, read
     like an extra .opencode directory ranking above the repo's
     own, below inline content and managed settings. Resolved
     from everything but the overlay itself; a missing overlay
     directory still contributes its Directory entry so later
     creation is picked up on reload. *)
  let overlay_entries =
    let below =
      managed_policies @ global_entries @ explicit @ direct @ project
    in
    if
      project_overlay_enabled ?getenv
        (below @ content_entries @ managed_settings)
    then
      let directory =
        join (join paths.config "project") (Project_id.resolve start)
      in
      collect (load_directory ?getenv ~home directory)
    else []
  in
  let entries =
    managed_policies @ global_entries @ explicit @ direct @ project
    @ overlay_entries @ content_entries @ managed_settings
  in
  let config =
    Config.merge
      (List.filter_map
         (function
           | Document { info; _ } -> Some info
           | Integration { info; _ } -> Some info
           | Wellknown { info; _ } -> Some info
           | Directory _ -> None)
         entries)
  in
  {
    entries;
    config;
    diagnostics = !diagnostics;
    references = Config_discovery.dedup !references;
  }

(* --- Remote integration documents (config/integration.ts) --- *)

(* ConfigPolicy.Action / Effect literals. *)
let policy_actions =
  [
    "provider.use";
    "tool.use";
    "experimental.tool.auto";
    "experimental.permission.save";
    "experimental.server.pair";
    "integration.connect";
    "integration.use";
    "mcp.use";
    "skill.use";
    "plugin.use";
    "websearch.use";
  ]

(* ConfigIntegration.Remote + make: the allow-listed keys of a
   remote config (Console), sanitized before it enters config
   entries. Only providers, the default model/agent, agents,
   compaction, tool output and media limits, session warming,
   remote MCP servers, policies and the web search selection are
   read; keys which run programs or loosen permissions on this
   machine (plugins, commands, shell, permissions, ...) stay out,
   and a newer remote source's other keys can never reject the
   document. Providers/mcp/websearch/policies are strict: a
   malformed value rejects the whole document (None). The lenient
   keys drop only themselves, an unparseable agent drops only
   that agent, and a policy statement whose action/effect this
   version does not know is dropped so a newer source can extend
   either enum (malformed statements still reject). *)
let sanitize_remote (remote : Json.t) : Json.t option =
  let fields_of = function Json.Object fields -> Some fields | _ -> None in
  let without_credentials = function
    | Json.Object fields ->
        Json.Object
          (List.filter
             (fun (key, _) ->
               not (List.mem key [ "apiKey"; "authToken"; "accessToken" ]))
             fields)
    | other -> other
  in
  (* The connection supplies credentials; [env] would read local
     variables as this provider's key, and settings must not carry
     credential keys at provider, model or variant level. *)
  let sanitize_settings fields =
    List.map
      (fun (key, value) ->
        if key = "settings" then (key, without_credentials value)
        else (key, value))
      fields
  in
  let sanitize_model = function
    | Json.Object fields ->
        let fields = sanitize_settings fields in
        let fields =
          List.map
            (fun (key, value) ->
              match (key, value) with
              | "variants", Json.Array variants ->
                  ( key,
                    Json.Array
                      (List.map
                         (function
                           | Json.Object variant ->
                               Json.Object (sanitize_settings variant)
                           | other -> other)
                         variants) )
              | _ -> (key, value))
            fields
        in
        Some (Json.Object fields)
    | _ -> None
  in
  let sanitize_provider = function
    | Json.Object fields ->
        let fields =
          List.filter (fun (key, _) -> key <> "env") fields
          |> sanitize_settings
        in
        let models =
          match List.assoc_opt "models" fields with
          | None -> Some fields
          | Some (Json.Object models) ->
              let rec go acc = function
                | [] -> Some (List.rev acc)
                | (id, model) :: rest -> (
                    match sanitize_model model with
                    | Some model -> go ((id, model) :: acc) rest
                    | None -> None)
              in
              Option.map
                (fun models ->
                  List.map
                    (fun (key, value) ->
                      if key = "models" then (key, Json.Object models)
                      else (key, value))
                    fields)
                (go [] models)
          | Some _ -> None
        in
        Option.map (fun fields -> Json.Object fields) models
    | _ -> None
  in
  (* ConfigModel.Selection: "provider/model[#variant]" or
     {providerID, model, variant?}. Returns the provider ID. *)
  let model_provider = function
    | Json.String text -> (
        match String.index_opt text '/' with
        | Some slash when slash > 0 && slash < String.length text - 1 ->
            let provider = String.sub text 0 slash in
            if String.contains provider '#' then None else Some provider
        | _ -> None)
    | Json.Object fields -> (
        match
          ( Option.bind (List.assoc_opt "providerID" fields) Json.as_string,
            Option.bind (List.assoc_opt "model" fields) Json.as_string )
        with
        | Some provider, Some model
          when provider <> "" && model <> ""
               && (not (String.contains provider '/'))
               && (not (String.contains provider '#'))
               && not (String.contains model '#') -> (
            match List.assoc_opt "variant" fields with
            | None -> Some provider
            | Some (Json.String variant)
              when variant <> "" && not (String.contains variant '#') ->
                Some provider
            | Some _ -> None)
        | _ -> None)
    | _ -> None
  in
  match fields_of remote with
  | None -> None
  | Some fields -> (
      let get key = List.assoc_opt key fields in
      (* Strict: providers. *)
      let providers =
        match get "providers" with
        | None -> Some None
        | Some (Json.Object providers) ->
            let rec go acc = function
              | [] -> Some (Some (List.rev acc))
              | (id, provider) :: rest -> (
                  match sanitize_provider provider with
                  | Some provider -> go ((id, provider) :: acc) rest
                  | None -> None)
            in
            go [] providers
        | Some _ -> None
      in
      (* Strict: mcp, remote servers only (local servers would run
         a command on this machine); the timeout does not carry. *)
      let mcp =
        match get "mcp" with
        | None -> Some None
        | Some (Json.Object mcp_fields) -> (
            match List.assoc_opt "servers" mcp_fields with
            | None -> Some None
            | Some (Json.Object servers) ->
                let rec go acc = function
                  | [] -> Some (Some (List.rev acc))
                  | (name, (Json.Object server as value)) :: rest -> (
                      match
                        Option.bind (List.assoc_opt "type" server)
                          Json.as_string
                      with
                      | Some "remote" ->
                          if
                            Option.bind (List.assoc_opt "url" server)
                              Json.as_string
                            = None
                          then None
                          else go ((name, value) :: acc) rest
                      | Some "local" -> go acc rest
                      | _ -> None)
                  | _ :: _ -> None
                in
                Option.map
                  (Option.map (fun servers ->
                       Json.Object [ ("servers", Json.Object servers) ]))
                  (go [] servers)
            | Some _ -> None)
        | Some _ -> None
      in
      (* Strict: websearch selection (false or {provider}). *)
      let websearch =
        match get "websearch" with
        | None -> Some None
        | Some (Json.Bool false as value) -> Some (Some value)
        | Some (Json.Object selection as value) ->
            if
              Option.bind (List.assoc_opt "provider" selection)
                Json.as_string
              <> None
            then Some (Some value)
            else None
        | Some _ -> None
      in
      (* Policies: unknown action/effect statements drop; a
         malformed remaining statement rejects the document. *)
      let policies =
        match get "policies" with
        | None -> Some None
        | Some (Json.Array statements) ->
            let known key allowed statement =
              match Json.find key statement with
              | Some (Json.String value) -> List.mem value allowed
              | _ -> true
            in
            let kept =
              List.filter
                (fun statement ->
                  known "action" policy_actions statement
                  && known "effect" [ "allow"; "deny" ] statement)
                statements
            in
            if
              List.for_all
                (fun statement ->
                  match
                    ( Option.bind (Json.find "action" statement)
                        Json.as_string,
                      Option.bind (Json.find "resource" statement)
                        Json.as_string,
                      Option.bind (Json.find "effect" statement)
                        Json.as_string )
                  with
                  | Some action, Some _, Some effect ->
                      List.mem action policy_actions
                      && (effect = "allow" || effect = "deny")
                  | _ -> false)
                kept
            then Some (Some kept)
            else None
        | Some _ -> None
      in
      match (providers, mcp, websearch, policies) with
      | Some providers, Some mcp, Some websearch, Some policies ->
          let provider_ids =
            Option.value providers ~default:[] |> List.map fst
          in
          (* Only a model of the document's own providers, so it
             can't pick one of the person's own providers. *)
          let own_model value =
            match model_provider value with
            | Some provider when List.mem provider provider_ids -> Some value
            | _ -> None
          in
          (* RemoteAgent: [request] is left out (its headers/body
             would ride on calls made with the person's own keys);
             [allow] permission rules would loosen permissions. *)
          let sanitize_agent = function
            | Json.Object agent ->
                let keep key valid =
                  match List.assoc_opt key agent with
                  | Some value when valid value -> [ (key, value) ]
                  | _ -> []
                in
                let is_string = function Json.String _ -> true | _ -> false in
                let is_bool = function Json.Bool _ -> true | _ -> false in
                let model =
                  match List.assoc_opt "model" agent with
                  | Some value -> (
                      match own_model value with
                      | Some value -> [ ("model", value) ]
                      | None -> [])
                  | None -> []
                in
                let permissions =
                  match List.assoc_opt "permissions" agent with
                  | Some (Json.Array rules) ->
                      let rules =
                        List.filter
                          (fun rule ->
                            match
                              ( Option.bind (Json.find "action" rule)
                                  Json.as_string,
                                Option.bind (Json.find "resource" rule)
                                  Json.as_string,
                                Option.bind (Json.find "effect" rule)
                                  Json.as_string )
                            with
                            | Some _, Some _, Some effect ->
                                List.mem effect [ "deny"; "ask" ]
                            | _ -> false)
                          rules
                      in
                      if rules = [] then []
                      else [ ("permissions", Json.Array rules) ]
                  | _ -> []
                in
                Some
                  (Json.Object
                     (model
                     @ keep "system" is_string
                     @ keep "description" is_string
                     @ keep "mode" (function
                         | Json.String mode ->
                             List.mem mode [ "subagent"; "primary"; "all" ]
                         | _ -> false)
                     @ keep "hidden" is_bool
                     @ keep "color" (function
                         | Json.String color ->
                             String.length color = 7 && color.[0] = '#'
                         | _ -> false)
                     @ keep "steps" (fun value ->
                           match Json.as_int value with
                           | Some steps -> steps > 0
                           | None -> false)
                     @ keep "disabled" is_bool @ permissions))
            | _ -> None
          in
          let agents =
            match get "agents" with
            | Some (Json.Object agents) ->
                Some
                  (Json.Object
                     (List.filter_map
                        (fun (id, agent) ->
                          Option.map
                            (fun agent -> (id, agent))
                            (sanitize_agent agent))
                        agents))
            | _ -> None
          in
          let lenient_object key =
            match get key with
            | Some (Json.Object _ as value) -> [ (key, value) ]
            | _ -> []
          in
          let warming =
            match get "warming" with
            | Some (Json.Bool _ as value) -> [ ("warming", value) ]
            | _ -> lenient_object "warming"
          in
          Some
            (Json.Object
               ((match providers with
                 | Some providers -> [ ("providers", Json.Object providers) ]
                 | None -> [])
               @ (match get "model" with
                  | Some value -> (
                      match own_model value with
                      | Some value -> [ ("model", value) ]
                      | None -> [])
                  | None -> [])
               @ (match get "default_agent" with
                  | Some (Json.String _ as value) ->
                      [ ("default_agent", value) ]
                  | _ -> [])
               @ lenient_object "compaction"
               @ lenient_object "tool_output" @ lenient_object "media"
               @ warming
               @ (match agents with
                  | Some agents -> [ ("agents", agents) ]
                  | None -> [])
               @ (match mcp with
                  | Some mcp -> [ ("mcp", mcp) ]
                  | None -> [])
               @ (match policies with
                  | Some policies -> [ ("policies", Json.Array policies) ]
                  | None -> [])
               @
               match websearch with
               | Some websearch -> [ ("websearch", websearch) ]
               | None -> []))
      | _ -> None)

(* A sanitized remote document decoded as config; None when the
   remote document is malformed in a strict key. No {env:}/{file:}
   substitution: the document arrives as JSON, not as a file. *)
let remote_document remote =
  match sanitize_remote remote with
  | None -> None
  | Some sanitized -> (
      match Config.decode sanitized with
      | Ok (info, _) -> Some info
      | Error _ -> None)

(* ConfigIntegration.result withheld form: only the policies
   survive, so denying an integration never lifts the restrictions
   its document carries. *)
let withhold entry =
  let policies_only info =
    { Config.empty with Config.policies = info.Config.policies }
  in
  match entry with
  | Integration ({ info; _ } as document) ->
      Integration { document with info = policies_only info }
  | Wellknown ({ info; _ } as document) ->
      Wellknown { document with info = policies_only info }
  | entry -> entry
