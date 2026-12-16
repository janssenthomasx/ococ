(* config/plugin/observers.ts + entry-observer.ts: built-in
   single-key config observers. Each reads the domain's entries
   once, applies the selected key to its editor, and reapplies on
   config.updated (the domain reload replays transform editors).
   Effect fibers/subscriptions are expressed as registered
   callbacks; the decisions are the original's. *)

type entry =
  | Document of Config.t
  | Integration_document of Config.t
  | Directory of string

let document config = Document config

let info_of = function
  | Document config | Integration_document config -> Some config
  | Directory _ -> None

(* Config.latest: the last document defining the key wins. *)
let latest pick entries =
  List.fold_left
    (fun acc entry ->
      match Option.bind (info_of entry) pick with
      | Some _ as value -> value
      | None -> acc)
    None entries

let extra key config = List.assoc_opt key config.Config.extra

(* Integration defaults apply only when no higher layer sets the
   key; ordinary files still merge field by field. *)
let layers entries key =
  let last =
    List.fold_left
      (fun acc (index, entry) ->
        match info_of entry with
        | Some config when extra key config <> None -> index
        | _ -> acc)
      (-1)
      (List.mapi (fun i e -> (i, e)) entries)
  in
  entries
  |> List.mapi (fun i e -> (i, e))
  |> List.filter (fun (index, entry) ->
         match entry with
         | Integration_document _ -> index = last
         | _ -> true)
  |> List.map snd

(* entry-observer observe: initial read, subscribe, re-read to
   close the race; refresh reloads only when the selected slice
   changed (deep strict equal), or always without a select. *)
type loaded = { mutable entries : entry list }

let observe ~entries ~subscribe ~reload ?select () =
  let loaded = { entries = entries () } in
  let refresh () =
    let next = entries () in
    let changed =
      match select with
      | None -> true
      | Some select -> select loaded.entries <> select next
    in
    loaded.entries <- next;
    if changed then reload ()
  in
  subscribe refresh;
  loaded.entries <- entries ();
  loaded

(* isDirectorySource: anything at or under <root>/<name> for a
   config directory entry; no file-suffix check. *)
let is_directory_source entries file names =
  List.exists
    (fun entry ->
      match entry with
      | Directory path ->
          List.exists
            (fun name ->
              let root = Filename.concat path name in
              root = file
              || (String.length file > String.length root
                 && String.sub file 0 (String.length root) = root
                 && file.[String.length root] = '/'))
            names
      | _ -> false)
    entries

(* observeSources with the 100ms debounce expressed as a manual
   flush: notify marks pending, flush reloads once. *)
type sources = {
  loaded_documents : string list ref;
  mutable pending : bool;
  reload_sources : unit -> unit;
}

let observe_sources ~entries ~directories ~load ~reload ~subscribe_updated
    ~subscribe_changes =
  let loaded_documents = ref [] in
  let state =
    {
      loaded_documents;
      pending = false;
      reload_sources =
        (fun () ->
          loaded_documents := load ();
          reload ());
    }
  in
  let notify () = state.pending <- true in
  subscribe_changes (fun path ->
      if is_directory_source (entries ()) path directories then notify ());
  subscribe_updated notify;
  loaded_documents := load ();
  state

let flush_sources state =
  if state.pending then begin
    state.pending <- false;
    state.reload_sources ()
  end

(* --- domain observers --- *)

let shell_id = "opencode.config.shell"
let websearch_id = "opencode.config.websearch"
let tool_output_id = "opencode.config.tool-output"
let snapshot_id = "opencode.config.snapshot"
let image_id = "opencode.config.image"
let compaction_id = "opencode.config.compaction"
let location_watcher_id = "opencode.config.location-watcher"
let worktree_id = "opencode.config.worktree"

let apply_shell shell loaded =
  Shell_select.transform shell (fun configure ->
      match latest (fun c -> c.Config.shell) loaded.entries with
      | Some configured -> configure configured
      | None -> ())

let apply_tool_output output loaded =
  Tool_output.transform output (fun limits ->
      match latest (extra "tool_output") loaded.entries with
      | None -> ()
      | Some configured ->
          Tool_output.configure
            ?max_lines:
              (Option.bind (Json.find "max_lines" configured) Json.as_int)
            ?max_bytes:
              (Option.bind (Json.find "max_bytes" configured) Json.as_int)
            limits)

let apply_snapshot snapshot loaded =
  Snapshot.transform snapshot (fun configure ->
      match latest (fun c -> c.Config.snapshots) loaded.entries with
      | Some configured -> configure configured
      | None -> ())

(* WebSearch selection state (websearch.ts default/selection):
   false disables, "random" picks from providers, an id selects
   that provider; unset falls back to the stored KV selection. *)
type websearch_selection = Disabled | Random | Provider of string

type websearch = {
  mutable providers : (string * string) list;
  mutable selection : websearch_selection option;
  mutable transforms : (websearch -> unit) list;
  stored : unit -> websearch_selection option;
}

let websearch_create ?(stored = fun () -> None) () =
  { providers = []; selection = None; transforms = []; stored }

let websearch_reload ws =
  let providers = ws.providers in
  ws.selection <- None;
  List.iter (fun transform -> transform ws) ws.transforms;
  ws.providers <- providers

let websearch_transform ws editor =
  ws.transforms <- ws.transforms @ [ editor ];
  websearch_reload ws

let websearch_add ws id name =
  if not (List.mem_assoc id ws.providers) then
    ws.providers <- ws.providers @ [ (id, name) ]

let websearch_providers ws =
  List.sort (fun (_, a) (_, b) -> String.compare a b) ws.providers

let websearch_selection ws =
  match ws.selection with
  | Some (Disabled | Random) as selection -> selection
  | Some (Provider id) when List.mem_assoc id ws.providers -> ws.selection
  | _ -> ws.stored ()

let websearch_default ws =
  match websearch_selection ws with
  | Some Disabled -> Error "WebSearch.Disabled"
  | Some Random -> Ok (List.nth_opt ws.providers 0)
  | Some (Provider id) ->
      Ok (List.find_opt (fun (provider, _) -> provider = id) ws.providers)
  | None -> Ok None

let websearch_available ws =
  ws.providers <> [] && websearch_selection ws <> Some Disabled

let apply_websearch ws loaded =
  websearch_transform ws (fun editor ->
      match latest (extra "websearch") loaded.entries with
      | Some (Json.Bool false) -> editor.selection <- Some Disabled
      | Some configured -> (
          match
            Option.bind (Json.find "provider" configured) Json.as_string
          with
          | Some "random" -> editor.selection <- Some Random
          | Some provider -> editor.selection <- Some (Provider provider)
          | None -> ())
      | None -> ())

type image_limits = {
  mutable auto_resize : bool option;
  mutable max_width : int option;
  mutable max_height : int option;
  mutable max_base64_bytes : int option;
}

let apply_image limits loaded =
  List.iter
    (fun entry ->
      match Option.bind (info_of entry) (extra "media") with
      | None -> ()
      | Some media -> (
          match Json.find "image" media with
          | None -> ()
          | Some configured ->
              let set field assign =
                Option.iter assign (Json.find field configured)
              in
              set "auto_resize" (fun v ->
                  limits.auto_resize <- Json.as_bool v);
              set "max_width" (fun v -> limits.max_width <- Json.as_int v);
              set "max_height" (fun v -> limits.max_height <- Json.as_int v);
              set "max_base64_bytes" (fun v ->
                  limits.max_base64_bytes <- Json.as_int v)))
    (layers loaded.entries "media")

type compaction_settings = {
  mutable auto : bool option;
  mutable background : bool option;
  mutable buffer : int option;
  mutable keep : int option;
}

let apply_compaction settings loaded =
  List.iter
    (fun entry ->
      match Option.bind (info_of entry) (extra "compaction") with
      | None -> ()
      | Some configured ->
          let set field assign =
            Option.iter assign (Json.find field configured)
          in
          set "auto" (fun v -> settings.auto <- Json.as_bool v);
          set "background" (fun v -> settings.background <- Json.as_bool v);
          set "buffer" (fun v -> settings.buffer <- Json.as_int v);
          (match Json.find "keep" configured with
          | Some keep ->
              Option.iter
                (fun v -> settings.keep <- Json.as_int v)
                (Json.find "tokens" keep)
          | None -> ()))
    (layers loaded.entries "compaction")

let apply_location_watcher ignore loaded =
  List.iter
    (fun entry ->
      match Option.bind (info_of entry) (extra "watcher") with
      | None -> ()
      | Some watcher -> (
          match Json.find "ignore" watcher with
          | Some (Json.Array items) ->
              ignore
                (List.filter_map Json.as_string items)
          | _ -> ()))
    loaded.entries

let apply_worktree ~home ~project_canonical configure loaded =
  List.iter
    (fun entry ->
      match Option.bind (info_of entry) (extra "worktree") with
      | None -> ()
      | Some worktree -> (
          match
            Option.bind (Json.find "directory" worktree) Json.as_string
          with
          | None -> ()
          | Some directory ->
              let resolved =
                if
                  String.length directory >= 2
                  && String.sub directory 0 2 = "~/"
                then
                  Filename.concat home
                    (String.sub directory 2 (String.length directory - 2))
                else if Filename.is_relative directory then
                  Filename.concat project_canonical directory
                else directory
              in
              configure resolved))
    loaded.entries
