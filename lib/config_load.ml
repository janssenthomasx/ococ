(* Config file loading, mirroring opencode packages/core/src/config.ts
   (load / loadFile / loadDirectory / parseInfo), config/variable.ts
   ({env:VAR} and {file:path} substitution) and the legacy half of
   config/normalize.ts. Linux only: no macOS MDM preferences, no
   Windows registry, no wellknown/integration documents, no project
   overlay, no watching.

   Entry order, lowest to highest priority, as in the original:
   managed policies (system directory, reversed), global directory,
   explicit file, direct files (far to near), project .opencode
   directories (far to near), inline content, managed settings
   (system directory without policies). *)

type entry =
  | Document of { path : string option; info : Config.t }
  | Directory of string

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
            match String.rindex_from_opt text (i - 1) '\n' with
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

(* --- legacy normalization subset (config/normalize.ts) --- *)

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
      let get name = List.assoc_opt name fields in
      let fields = ref fields in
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
       | Some value -> prefer "media" (Some value)
       | None -> ());
      remove "attachment";
      let merge_map legacy_name native_name transform =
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
          | Some (Json.Object entries) -> entries
          | _ -> []
        in
        if legacy <> [] || native <> [] then begin
          let merged =
            List.fold_left
              (fun acc (name, value) ->
                (match List.assoc_opt name acc with
                 | Some existing when not (Json.equal existing value) ->
                     diagnose Conflict [ native_name; name ]
                       "retained native value over legacy value"
                 | _ -> ());
                (name, value) :: List.remove_assoc name acc)
              legacy native
          in
          set native_name (Json.Object (List.rev merged))
        end;
        remove legacy_name
      in
      merge_map "reference" "references" (fun entries -> entries);
      merge_map "command" "commands" (fun entries -> entries);
      merge_map "provider" "providers" (fun entries ->
          List.map (fun (name, value) -> (provider_id name, value)) entries);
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
      if legacy_agents <> [] then begin
        let native =
          match get "agents" with
          | Some (Json.Object entries) -> entries
          | _ -> []
        in
        let merged =
          List.fold_left
            (fun acc (name, value) ->
              (match List.assoc_opt name acc with
               | Some existing when not (Json.equal existing value) ->
                   diagnose Conflict [ "agents"; name ]
                     "retained native value over legacy value"
               | _ -> ());
              (name, value) :: List.remove_assoc name acc)
            legacy_agents native
        in
        set "agents" (Json.Object (List.rev merged))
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
              entries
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
                      (fun (resource, effect) ->
                        match effect with
                        | Json.String effect when valid_effect effect ->
                            Some
                              (rule (normalize_action action) resource effect)
                        | _ ->
                            diagnose Invalid [ "permission"; action ]
                              "skipped malformed recognized value";
                            None)
                      resources
                | _ ->
                    diagnose Invalid [ "permission"; action ]
                      "skipped malformed recognized value";
                    [])
              entries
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
        | _ -> []
      in
      let permissions = tool_rules @ permission_rules @ native_permissions in
      if permissions <> [] then set "permissions" (Json.Array permissions);
      (* plugin -> plugins: string stays, [package, options] becomes
         {package, options} *)
      let legacy_plugins =
        match get "plugin" with
        | Some (Json.Array items) ->
            List.filter_map
              (fun item ->
                match item with
                | Json.String _ -> Some item
                | Json.Array [ Json.String package; options ] ->
                    Some
                      (Json.Object
                         [ ("package", Json.String package); ("options", options) ])
                | Json.Array [ Json.String package ] ->
                    Some (Json.Object [ ("package", Json.String package) ])
                | _ ->
                    diagnose Invalid [ "plugin" ]
                      "skipped malformed recognized value";
                    None)
              items
        | Some _ ->
            diagnose Invalid [ "plugin" ] "skipped malformed recognized value";
            []
        | None -> []
      in
      remove "plugin";
      let native_plugins =
        match get "plugins" with Some (Json.Array items) -> items | _ -> []
      in
      if legacy_plugins <> [] || native_plugins <> [] then
        set "plugins" (Json.Array (legacy_plugins @ native_plugins));
      (* skills {paths, urls} -> flat list *)
      (match get "skills" with
       | Some (Json.Object skill_fields) ->
           let list name =
             match List.assoc_opt name skill_fields with
             | Some (Json.Array items) ->
                 List.filter
                   (function Json.String _ -> true | _ -> false)
                   items
             | _ -> []
           in
           set "skills" (Json.Array (list "paths" @ list "urls"))
       | _ -> ());
      (Json.Object !fields, List.rev !diagnostics)
  | _ -> (value, [])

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

let load_file ?getenv ~home path =
  match read_file path with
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
         | Directory _ -> None)
    |> List.rev
  in
  let managed_settings =
    List.map
      (function
        | Document { path; info } ->
            Document
              { path; info = { info with Config.policies = None } }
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
  let entries =
    managed_policies @ global_entries @ explicit @ direct @ project
    @ content_entries @ managed_settings
  in
  let config =
    Config.merge
      (List.filter_map
         (function Document { info; _ } -> Some info | Directory _ -> None)
         entries)
  in
  {
    entries;
    config;
    diagnostics = !diagnostics;
    references = Config_discovery.dedup !references;
  }
