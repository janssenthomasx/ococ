(* Config observer registration wiring (config/plugin/observers.ts
   + entry-observer.ts): the built-in single-key observers are
   registered once per location over the loaded config entries and
   reapply on config.updated. This module owns the domain services
   the observers feed (shell selection, tool-output bounds,
   snapshot enablement, websearch selection, image/compaction
   settings, watcher ignores, worktree directory) and the reload
   entry point a config.updated publication drives. *)

type t = {
  shell : Shell_select.t;
  websearch : Config_observers.websearch;
  tool_output : Tool_output.t;
  snapshot : Snapshot.t;
  image_limits : Config_observers.image_limits;
  compaction : Config_observers.compaction_settings;
  watcher_ignore : string list ref;
  worktree_directory : string option ref;
  loaded : Config_observers.loaded;
  subscribers : (unit -> unit) list ref;
  home : string;
  directory : string;
  mutable entries : Config_load.entry list;
  current : Config_load.entry list ref;
}

let observer_entries entries =
  List.map
    (function
      | Config_load.Document { info; _ } -> Config_observers.Document info
      | Config_load.Integration { info; _ } -> Config_observers.Document info
      | Config_load.Wellknown { info; _ } -> Config_observers.Document info
      | Config_load.Directory path -> Config_observers.Directory path)
    entries

let create ~paths ~directory ~project_id ~entries =
  let shell = Shell_select.create () in
  let websearch = Config_observers.websearch_create () in
  let tool_output = Tool_output.create ~data:paths.Global_paths.data () in
  let snapshot =
    Snapshot.create ~directory ~project_directory:directory
      ~data:paths.Global_paths.data ~project_id
      ~vcs_git:(System_prompt.is_git_directory directory)
      ()
  in
  let image_limits : Config_observers.image_limits =
    {
      auto_resize = None;
      max_width = None;
      max_height = None;
      max_base64_bytes = None;
    }
  in
  let compaction : Config_observers.compaction_settings =
    { auto = None; background = None; buffer = None; keep = None }
  in
  let watcher_ignore = ref [] in
  let worktree_directory = ref None in
  let subscribers = ref [] in
  let current = ref entries in
  let apply loaded =
    Config_observers.apply_shell shell loaded;
    Config_observers.apply_websearch websearch loaded;
    Config_observers.apply_tool_output tool_output loaded;
    Config_observers.apply_snapshot snapshot loaded;
    Config_observers.apply_image image_limits loaded;
    Config_observers.apply_compaction compaction loaded;
    Config_observers.apply_location_watcher
      (fun ignore -> watcher_ignore := ignore)
      loaded;
    Config_observers.apply_worktree ~home:paths.Global_paths.home
      ~project_canonical:directory
      (fun resolved -> worktree_directory := Some resolved)
      loaded
  in
  let loaded =
    Config_observers.observe
      ~entries:(fun () -> observer_entries !current)
      ~subscribe:(fun refresh -> subscribers := refresh :: !subscribers)
      ~reload:(fun () -> ())
      ()
  in
  apply loaded;
  (* tool-output.ts cleanupLayer: 7-day retention sweep when the
     service is constructed. *)
  ignore (Tool_output.cleanup tool_output);
  {
    shell;
    websearch;
    tool_output;
    snapshot;
    image_limits;
    compaction;
    watcher_ignore;
    worktree_directory;
    loaded;
    subscribers;
    home = paths.Global_paths.home;
    directory;
    entries;
    current;
  }

(* config.updated: re-read entries, refresh the observer slice and
   reapply every domain editor (each domain reload replays its
   transform editors over the initial state). *)
let reload t entries =
  t.entries <- entries;
  t.current := entries;
  t.loaded.entries <- observer_entries entries;
  Shell_select.reload t.shell;
  Config_observers.websearch_reload t.websearch;
  Tool_output.reload t.tool_output;
  Snapshot.reload t.snapshot;
  Config_observers.apply_image t.image_limits t.loaded;
  Config_observers.apply_compaction t.compaction t.loaded;
  Config_observers.apply_location_watcher
    (fun ignore -> t.watcher_ignore := ignore)
    t.loaded;
  Config_observers.apply_worktree ~home:t.home
    ~project_canonical:t.directory
    (fun resolved -> t.worktree_directory := Some resolved)
    t.loaded;
  List.iter (fun refresh -> refresh ()) !(t.subscribers)
