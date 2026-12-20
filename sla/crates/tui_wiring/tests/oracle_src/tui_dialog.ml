type model_entry = { provider_id:string; provider_name:string;
  model_id:string; name:string; favorite:bool; favorite_rank:int option;
  detail_text:string option; recent_rank:int option; free:bool }
let model_entry_s m =
  Printf.sprintf "%s/%s name=%s pname=%s fav=%s frank=%s detail=%s rrank=%s free=%s"
    (Twlog.esc m.provider_id) (Twlog.esc m.model_id) (Twlog.esc m.name)
    (Twlog.esc m.provider_name) (Twlog.bool_s m.favorite)
    (Twlog.int_opt_s m.favorite_rank) (Twlog.opt_s m.detail_text)
    (Twlog.int_opt_s m.recent_rank) (Twlog.bool_s m.free)
type session_entry = { id:string; title:string; directory:string;
  project_id:string; subpath:string option; parent_id:string option;
  archived:bool; created_ms:int64; updated_ms:int64;
  footer:string option; gutter:string option }
let session_entry_s e =
  Printf.sprintf "id=%s title=%s dir=%s proj=%s sub=%s parent=%s arch=%s created=%Ld updated=%Ld footer=%s gutter=%s"
    (Twlog.esc e.id) (Twlog.esc e.title) (Twlog.esc e.directory)
    (Twlog.esc e.project_id) (Twlog.opt_s e.subpath)
    (Twlog.opt_s e.parent_id) (Twlog.bool_s e.archived) e.created_ms
    e.updated_ms (Twlog.opt_s e.footer) (Twlog.opt_s e.gutter)
let make_session_entry ~id ~title ~directory ~project_id ?subpath
    ?parent_id ~archived ~created_ms ~updated_ms ?footer ?gutter () =
  let e = { id; title; directory; project_id; subpath; parent_id;
            archived; created_ms; updated_ms; footer; gutter } in
  Twlog.logf "tui_dialog.make_session_entry %s" (session_entry_s e); e
type command = { id:string; title:string; group:string;
  description:string option; shortcut:string; suggested:bool;
  palette:bool; enabled:bool; bind_disabled:bool; layer_mode:string;
  layer_priority:int; layer_enabled:bool; layer_target_active:bool;
  key_only:bool }
let command_s c =
  Printf.sprintf "id=%s title=%s group=%s desc=%s shortcut=%s sugg=%s palette=%s enabled=%s bind_dis=%s layer_mode=%s layer_pri=%d layer_en=%s layer_target=%s key_only=%s"
    (Twlog.esc c.id) (Twlog.esc c.title) (Twlog.esc c.group)
    (Twlog.opt_s c.description) (Twlog.esc c.shortcut)
    (Twlog.bool_s c.suggested) (Twlog.bool_s c.palette)
    (Twlog.bool_s c.enabled) (Twlog.bool_s c.bind_disabled)
    (Twlog.esc c.layer_mode) c.layer_priority
    (Twlog.bool_s c.layer_enabled) (Twlog.bool_s c.layer_target_active)
    (Twlog.bool_s c.key_only)
let make_command ~id ~title ~group ?description ~shortcut ~suggested
    ~palette ~enabled ~bind_disabled ~layer_mode ~layer_priority
    ~layer_enabled ~layer_target_active ~key_only () =
  let c = { id; title; group; description; shortcut; suggested; palette;
            enabled; bind_disabled; layer_mode; layer_priority;
            layer_enabled; layer_target_active; key_only } in
  Twlog.logf "tui_dialog.make_command %s" (command_s c); c
let default_commands =
  [ { id="default.one"; title="Default One"; group="g1"; description=None;
      shortcut=""; suggested=false; palette=true; enabled=true;
      bind_disabled=false; layer_mode=""; layer_priority=0;
      layer_enabled=true; layer_target_active=false; key_only=false } ]
type item = { value:string; title:string; description:string option;
  footer:string option; category:string option; disabled:bool;
  current:bool }
let item_s i =
  Printf.sprintf "value=%s title=%s desc=%s footer=%s cat=%s dis=%s cur=%s"
    (Twlog.esc i.value) (Twlog.esc i.title) (Twlog.opt_s i.description)
    (Twlog.opt_s i.footer) (Twlog.opt_s i.category)
    (Twlog.bool_s i.disabled) (Twlog.bool_s i.current)
let make_item ~value ~title ?description ?footer ?category ~disabled
    ~current () =
  let i = { value; title; description; footer; category; disabled; current } in
  Twlog.logf "tui_dialog.make_item %s" (item_s i); i
type size = Medium | Large | Xlarge
let size_s = function Medium -> "medium" | Large -> "large" | Xlarge -> "xlarge"
type kind = Commands | Models_kind | Other_kind of string
let kind_s = function Commands -> "commands" | Models_kind -> "models"
  | Other_kind s -> "other:" ^ Twlog.esc s
type t = { filter:string; selected:int; options:item list; size:size;
  centered:bool; title:string; title_placeholder:string;
  description:string option; render_filter:bool; hide_list:bool;
  buttons:string list; skip_filter:bool;
  footer_actions:(string * string) list; current:string option;
  kind:kind; theme_name:string; color_enabled:bool }
let dialog_s d =
  Printf.sprintf "title=%s ph=%s desc=%s filter=%s sel=%d options=[%s] size=%s centered=%s render_filter=%s hide_list=%s buttons=[%s] skip_filter=%s footer=[%s] current=%s kind=%s theme=%s color=%s"
    (Twlog.esc d.title) (Twlog.esc d.title_placeholder)
    (Twlog.opt_s d.description) (Twlog.esc d.filter) d.selected
    (String.concat ";" (List.map item_s d.options)) (size_s d.size)
    (Twlog.bool_s d.centered) (Twlog.bool_s d.render_filter)
    (Twlog.bool_s d.hide_list) (Twlog.list_s d.buttons)
    (Twlog.bool_s d.skip_filter)
    (String.concat ";" (List.map (fun (a,b) -> Twlog.esc a^"="^Twlog.esc b) d.footer_actions))
    (Twlog.opt_s d.current) (kind_s d.kind) (Twlog.esc d.theme_name)
    (Twlog.bool_s d.color_enabled)
let create ~theme ~color_enabled ~size ~centered ~kind ~title
    ~title_placeholder ?description ?(render_filter=true)
    ?(hide_list=false) ?(buttons=[]) ?(skip_filter=false)
    ?(footer_actions=[]) ?current options =
  let d = { filter=""; selected=0; options; size; centered; title;
    title_placeholder; description; render_filter; hide_list; buttons;
    skip_filter; footer_actions; current; kind;
    theme_name=theme.Tui_theme.name; color_enabled } in
  Twlog.logf "tui_dialog.create %s" (dialog_s d); d
let visible_options (d : t) =
  (* face: options whose title contains filter (case-sensitive),
     all when skip_filter; logged *)
  let contains hay needle =
    needle = "" ||
    (let n = String.length needle and h = String.length hay in
     let rec go i = i + n <= h && (String.sub hay i n = needle || go (i+1)) in
     go 0) in
  let result =
    if d.skip_filter then d.options
    else List.filter (fun (i : item) -> contains i.title d.filter) d.options in
  Twlog.logf "tui_dialog.visible_options filter=%s -> [%s]"
    (Twlog.esc d.filter)
    (String.concat ";" (List.map (fun i -> Twlog.esc i.value) result));
  result
let selected_option (d : t) =
  let vis = visible_options d in
  let result = List.nth_opt vis d.selected in
  Twlog.logf "tui_dialog.selected_option sel=%d -> %s" d.selected
    (match result with Some i -> Twlog.esc i.value | None -> "-");
  result
type key = Enter | Escape | Tab | Up | Down | Left | Right | Backspace
         | Ctrl_c | Char of string | Other_key of string
let key_s = function
  | Enter -> "enter" | Escape -> "escape" | Tab -> "tab" | Up -> "up"
  | Down -> "down" | Left -> "left" | Right -> "right"
  | Backspace -> "backspace" | Ctrl_c -> "ctrl_c"
  | Char s -> "char:" ^ Twlog.esc s | Other_key s -> "other:" ^ Twlog.esc s
type mouse_kind = Mouse_move | Mouse_down | Mouse_up
let mouse_kind_s = function Mouse_move -> "move" | Mouse_down -> "down"
  | Mouse_up -> "up"
type mouse_action = Mouse_continue | Mouse_close | Mouse_footer of int
                  | Mouse_select of string
let mouse_action_s = function
  | Mouse_continue -> "continue" | Mouse_close -> "close"
  | Mouse_footer i -> "footer:" ^ string_of_int i
  | Mouse_select v -> "select:" ^ Twlog.esc v
let mouse_step ~width ~height d kind ~x ~y =
  let script = Twlog.pop_or "dialog_mouse" "continue" in
  let action =
    if script = "close" then Mouse_close
    else if String.length script > 7 && String.sub script 0 7 = "footer:"
    then Mouse_footer (int_of_string (String.sub script 7 (String.length script - 7)))
    else if String.length script > 7 && String.sub script 0 7 = "select:"
    then Mouse_select (String.sub script 7 (String.length script - 7))
    else Mouse_continue in
  Twlog.logf "tui_dialog.mouse_step w=%d h=%d kind=%s x=%d y=%d dialog=%s -> %s"
    width height (mouse_kind_s kind) x y (dialog_s d) (mouse_action_s action);
  (d, action)
type step_action = Close | Select of string | Continue
let step_action_s = function Close -> "close"
  | Select v -> "select:" ^ Twlog.esc v | Continue -> "continue"
let step_bound keybinds key_string d key =
  let script = Twlog.pop_or "dialog_step" "continue" in
  let action, d =
    if script = "close" then (Close, d)
    else if String.length script > 7 && String.sub script 0 7 = "select:"
    then (Select (String.sub script 7 (String.length script - 7)), d)
    else if String.length script > 7 && String.sub script 0 7 = "filter:"
    then (Continue, { d with filter = String.sub script 7 (String.length script - 7) })
    else (Continue, d) in
  Twlog.logf "tui_dialog.step_bound keybinds=%s key_string=%s key=%s dialog=%s -> %s"
    (Twlog.esc keybinds) (Twlog.opt_s key_string) (key_s key) (dialog_s d)
    (step_action_s action);
  (d, action)
