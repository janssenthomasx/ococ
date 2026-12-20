type toast_variant = Toast_info | Toast_success | Toast_error
let toast_variant_s = function Toast_info -> "info"
  | Toast_success -> "success" | Toast_error -> "error"
type toast = { title:string option; variant:toast_variant;
               duration_ms:int option; message:string }
let toast_s t =
  Printf.sprintf "title=%s variant=%s duration=%s message=%s"
    (Twlog.opt_s t.title) (toast_variant_s t.variant)
    (Twlog.int_opt_s t.duration_ms) (Twlog.esc t.message)
let toast_make ?title ~variant ?duration_ms message =
  let t = { title; variant; duration_ms; message } in
  Twlog.logf "tui_screens.toast_make %s" (toast_s t); t
let toast_error message =
  let t = { title=None; variant=Toast_error; duration_ms=None; message } in
  Twlog.logf "tui_screens.toast_error %s" (toast_s t); t
type goal_view = { text:string; status:string }
let goal_view_s g = Twlog.esc g.text ^ ":" ^ Twlog.esc g.status
type data = { plugin_slot_texts:(string * string * string) list;
  plugin_panel:string option; plugin_entries:Tui_feature.plugin_entry list;
  diff_base:string option; diff_source:string;
  diff_source_detail:string option;
  diff_files:Tui_feature.diff_file list; diff_loading:bool;
  mouse_enabled:bool; session_thinking_show:bool;
  session_grouping_auto:bool; session_verbosity:string;
  session_markdown_source:bool; session_tps:bool; keybinds:string }
let data_s d =
  Printf.sprintf "slot_texts=[%s] panel=%s plugin_entries=[%s] diff_base=%s diff_source=%s diff_detail=%s diff_files=[%s] diff_loading=%s mouse=%s thinking=%s grouping=%s verbosity=%s md_source=%s tps=%s keybinds=%s"
    (String.concat ";" (List.map (fun (a,b,c) ->
       Twlog.esc a^"/"^Twlog.esc b^"/"^Twlog.esc c) d.plugin_slot_texts))
    (Twlog.opt_s d.plugin_panel)
    (String.concat ";" (List.map Tui_feature.plugin_entry_s d.plugin_entries))
    (Twlog.opt_s d.diff_base) (Twlog.esc d.diff_source)
    (Twlog.opt_s d.diff_source_detail)
    (String.concat ";" (List.map Tui_feature.diff_file_s d.diff_files))
    (Twlog.bool_s d.diff_loading) (Twlog.bool_s d.mouse_enabled)
    (Twlog.bool_s d.session_thinking_show)
    (Twlog.bool_s d.session_grouping_auto) (Twlog.esc d.session_verbosity)
    (Twlog.bool_s d.session_markdown_source) (Twlog.bool_s d.session_tps)
    (Twlog.esc d.keybinds)
let default_data = { plugin_slot_texts=[]; plugin_panel=None;
  plugin_entries=[]; diff_base=None; diff_source="working";
  diff_source_detail=None; diff_files=[]; diff_loading=false;
  mouse_enabled=true; session_thinking_show=false;
  session_grouping_auto=true; session_verbosity="normal";
  session_markdown_source=false; session_tps=false; keybinds="default" }
type open_target = Open_session of string | Open_project of string
let open_target_s = function
  | Open_session id -> "session:" ^ Twlog.esc id
  | Open_project id -> "project:" ^ Twlog.esc id
type stash_entry = { stash_id:string; text:string }
type update_action = Update_install | Update_dismiss | Update_later
let update_action_s = function Update_install -> "install"
  | Update_dismiss -> "dismiss" | Update_later -> "later"
type shell_copy = Shell_copy_all | Shell_copy_output
type execute_copy = Execute_copy_all | Execute_copy_output
type export_format = Export_markdown | Export_json
type export_location = Export_temp | Export_project
type export_options = { export_format:export_format;
  export_thinking:bool; export_tools:bool; export_sanitize:bool;
  export_location:export_location }
let export_options_s o =
  Printf.sprintf "format=%s thinking=%s tools=%s sanitize=%s location=%s"
    (match o.export_format with Export_markdown -> "md" | Export_json -> "json")
    (Twlog.bool_s o.export_thinking) (Twlog.bool_s o.export_tools)
    (Twlog.bool_s o.export_sanitize)
    (match o.export_location with Export_temp -> "temp" | Export_project -> "project")
let open_creating_worktree_failed_title = "Creating worktree failed"
let go_url = "https://opencode.ai/go"
type go_upsell_store = { last_seen_at:float option; dont_show:bool }
let go_upsell_store_s s =
  Printf.sprintf "last_seen=%s dont_show=%s"
    (match s.last_seen_at with Some f -> Twlog.float_bits f | None -> "-")
    (Twlog.bool_s s.dont_show)
let go_upsell_store_of_json json =
  let last_seen_at =
    match Json.find "lastSeenAt" json with
    | Some (Json.Number raw) -> float_of_string_opt raw
    | _ -> None in
  let dont_show =
    match Json.find "dontShow" json with
    | Some (Json.Bool b) -> b | _ -> false in
  let store = { last_seen_at; dont_show } in
  Twlog.logf "tui_screens.go_upsell_store_of_json %s -> %s"
    (Twlog.esc (Json.to_string json)) (go_upsell_store_s store);
  store
let go_upsell_store_to_json store =
  let fields =
    (match store.last_seen_at with
     | Some f -> [ ("lastSeenAt", Json.Number (Printf.sprintf "%.17g" f)) ]
     | None -> [])
    @ [ ("dontShow", Json.Bool store.dont_show) ] in
  let json = Json.Object fields in
  Twlog.logf "tui_screens.go_upsell_store_to_json %s -> %s"
    (go_upsell_store_s store) (Twlog.esc (Json.to_string json));
  json
type limit_decision = Skip | Restore_only | Restore_and_offer
let limit_decision_s = function Skip -> "skip"
  | Restore_only -> "restore_only" | Restore_and_offer -> "restore_and_offer"
let limit_restore_decision ~error_type ~input_empty ~mode_normal
    ~dialog_open ~now_ms store =
  let decision =
    if store.dont_show || not input_empty || not mode_normal || dialog_open
    then Skip
    else match store.last_seen_at with
      | Some last when now_ms -. last < 86400000. -> Restore_only
      | _ -> Restore_and_offer in
  Twlog.logf
    "tui_screens.limit_restore_decision error=%s empty=%s normal=%s dialog=%s now=%s store=%s -> %s"
    (Twlog.esc error_type) (Twlog.bool_s input_empty)
    (Twlog.bool_s mode_normal) (Twlog.bool_s dialog_open)
    (Twlog.float_bits now_ms) (go_upsell_store_s store)
    (limit_decision_s decision);
  decision
let format_reset_time ms =
  let result = Printf.sprintf "reset@%.0f" ms in
  Twlog.logf "tui_screens.format_reset_time ms=%s -> %s"
    (Twlog.float_bits ms) (Twlog.esc result);
  result
