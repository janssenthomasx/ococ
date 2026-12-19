(* Feature-plugin TUI surfaces, 1:1 semantic port of:
   - feature-plugins/system/diff-viewer.tsx +
     diff-viewer-file-tree-utils.ts (file tree, hunk/file jumps,
     reviewed set, single-patch, source labels)
   - feature-plugins/system/plugins.tsx (entry inventory, footer,
     internal visibility, toggle/update/check affordances)
   - feature-plugins/system/stats.tsx + stats-data.ts (poster:
     big-digit tokens, activity calendar, metrics)
   - routes/home.tsx UpdateNotification slot
   - routes/session/dialog-message.tsx copy text +
     prompt/restore.ts restored prompt + draft-stash append
   - component/terminal-pane.tsx embedded terminal screen
     (cell grid fed by pty output; key presses encoded back)
   Pure data/logic; tui_app owns state/keys/render, tui_wiring
   owns effects (fork/revert/clipboard/plugin/pty). *)

(* ---------- dialog-message copy / prompt restore ---------- *)

(* dialog-message.tsx Copy: user text, assistant text parts joined
   by newline, other messages their text field, else "". *)
let message_copy_text (message : Message.t) =
  match message with
  | Message.User m -> m.text
  | Message.Assistant m ->
      m.content
      |> List.filter_map (function
           | Message.Text { text; _ } -> Some text
           | _ -> None)
      |> String.concat "\n"
  | Message.System m -> m.text
  | Message.Synthetic m -> m.text
  | Message.Skill m -> m.text
  | _ -> ""

(* prompt/restore.ts: a sent user prompt read back for the
   composer. Text is restored verbatim; file/agent mentions ride
   along in the message record (media bytes are re-read by the
   caller when present). *)
let restored_prompt_text (message : Message.t) =
  match message with Message.User m -> Some m.text | _ -> None

(* component/prompt/draft-stash.ts appendPrompt: restored text is
   appended after anything already typed, separated by a blank
   line; empty draft takes the restored text as-is. *)
let append_prompt draft restored =
  if draft = "" then restored
  else if restored = "" then draft
  else draft ^ "\n\n" ^ restored

(* ---------- diff viewer (diff-viewer.tsx) ---------- *)

type diff_file = {
  file : string;
  patch : string;
  additions : int;
  deletions : int;
  status : string; (* added | deleted | modified *)
}

let diff_sources =
  [
    ("branch", "All", "Branch + local changes");
    ("committed", "Committed", "Branch commits only");
    ("working", "Uncommitted", "Local changes only");
    ("turn", "Last turn", "Latest session turn");
  ]

let diff_source_label mode =
  match List.find_opt (fun (id, _, _) -> id = mode) diff_sources with
  | Some (_, label, _) -> label
  | None -> mode

let starts_with s prefix =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

let strip_prefix s prefix =
  if starts_with s prefix then
    String.sub s (String.length prefix) (String.length s - String.length prefix)
  else s

(* Parse a unified diff (git diff output, possibly multi-file)
   into DiffFile records: file from +++ b/<path> (--- a/<path>
   for deletions), status from new/deleted file mode, counts
   from +/- body lines. A bare patch without diff --git headers
   becomes one file named by its +++ line. *)
let parse_patch text =
  let lines = String.split_on_char '\n' text in
  let files = ref [] in
  let current = ref None in
  let flush () =
    match !current with
    | None -> ()
    | Some (file, patch_lines, additions, deletions, status) ->
        if file <> "" || patch_lines <> [] then
          files :=
            {
              file;
              patch = String.concat "\n" (List.rev patch_lines);
              additions;
              deletions;
              status;
            }
            :: !files;
        current := None
  in
  let ensure () =
    match !current with
    | Some _ -> ()
    | None -> current := Some ("", [], 0, 0, "modified")
  in
  let update f =
    ensure ();
    match !current with Some c -> current := Some (f c) | None -> ()
  in
  List.iter
    (fun line ->
      if starts_with line "diff --git " then begin
        flush ();
        current := Some ("", [ line ], 0, 0, "modified")
      end
      else begin
        ensure ();
        update (fun (file, patch, add, del, status) ->
            let file, status =
              if starts_with line "new file mode" then (file, "added")
              else if starts_with line "deleted file mode" then
                (file, "deleted")
              else if starts_with line "+++ " then
                let path = strip_prefix (String.sub line 4 (String.length line - 4)) "b/" in
                if path = "/dev/null" then (file, "deleted") else (path, status)
              else if starts_with line "--- " && file = "" then
                let path = strip_prefix (String.sub line 4 (String.length line - 4)) "a/" in
                if path = "/dev/null" then (file, "added") else (path, status)
              else (file, status)
            in
            let add, del =
              if starts_with line "+" && not (starts_with line "+++") then
                (add + 1, del)
              else if starts_with line "-" && not (starts_with line "---")
              then (add, del + 1)
              else (add, del)
            in
            (file, line :: patch, add, del, status))
      end)
    lines;
  flush ();
  List.rev !files
  |> List.filter (fun f -> f.file <> "" && String.trim f.patch <> "")

(* Hunk header line indexes inside a patch (@@ -a,b +c,d @@). *)
let hunk_starts patch =
  String.split_on_char '\n' patch
  |> List.mapi (fun i line -> (i, line))
  |> List.filter_map (fun (i, line) ->
         if starts_with line "@@ " || starts_with line "@@-" then Some i
         else None)

(* --- file tree (diff-viewer-file-tree-utils.ts) --- *)

type tree_node = {
  id : int;
  name : string;
  parent : int option;
  mutable children : int list;
  depth : int;
  kind : [ `Directory | `File ];
  file_index : int option;
}

type file_tree = { roots : int list; nodes : tree_node array }

type tree_row = {
  row_id : int;
  row_depth : int;
  row_kind : [ `Directory | `File ];
  row_name : string;
  row_file_index : int option;
}

let build_file_tree (files : diff_file list) : file_tree =
  let nodes = ref [] in
  let roots = ref [] in
  let directory_by_path = Hashtbl.create 16 in
  let add_node ~name ~parent ~depth ~kind ~file_index =
    let id = List.length !nodes in
    let node =
      { id; name; parent; children = []; depth; kind; file_index }
    in
    nodes := !nodes @ [ node ];
    (match parent with
     | None -> roots := !roots @ [ id ]
     | Some parent_id ->
         let parent_node = List.nth !nodes parent_id in
         parent_node.children <- parent_node.children @ [ id ]);
    id
  in
  List.iteri
    (fun file_index file ->
      let segments =
        String.split_on_char '/' file.file |> List.filter (fun s -> s <> "")
      in
      match segments with
      | [] -> ()
      | _ ->
          let dirs = List.filteri (fun i _ -> i < List.length segments - 1) segments in
          let parent, depth =
            List.fold_left
              (fun (parent, depth, path) segment ->
                let path = if path = "" then segment else path ^ "/" ^ segment in
                match Hashtbl.find_opt directory_by_path path with
                | Some id -> (Some id, depth + 1, path)
                | None ->
                    let id =
                      add_node ~name:segment ~parent ~depth
                        ~kind:`Directory ~file_index:None
                    in
                    Hashtbl.replace directory_by_path path id;
                    (Some id, depth + 1, path))
              (None, 0, "") dirs
            |> fun (parent, depth, _) -> (parent, depth)
          in
          ignore
            (add_node
               ~name:(List.nth segments (List.length segments - 1))
               ~parent ~depth ~kind:`File ~file_index:(Some file_index)))
    files;
  let nodes = Array.of_list !nodes in
  let compare_nodes left right =
    let a = nodes.(left) and b = nodes.(right) in
    if a.kind <> b.kind then if a.kind = `Directory then -1 else 1
    else
      match String.compare a.name b.name with
      | 0 -> compare left right
      | order -> order
  in
  let roots = List.sort compare_nodes !roots in
  Array.iter
    (fun node -> node.children <- List.sort compare_nodes node.children)
    nodes;
  { roots; nodes }

let rec collapsed_chain tree id =
  let node = tree.nodes.(id) in
  match node.children with
  | [ child ] when tree.nodes.(child).kind = `Directory ->
      node :: collapsed_chain tree child
  | _ -> [ node ]

(* flattenFileTree: single-child directory chains collapse into
   one "a/b/c" row; children show only when expanded (or when no
   expanded set is given). *)
let flatten_file_tree ?expanded tree =
  let rows = ref [] in
  let rec visit id depth =
    let node = tree.nodes.(id) in
    match node.kind with
    | `File ->
        rows :=
          {
            row_id = node.id;
            row_depth = depth;
            row_kind = `File;
            row_name = node.name;
            row_file_index = node.file_index;
          }
          :: !rows
    | `Directory ->
        let chain = collapsed_chain tree id in
        let last = List.nth chain (List.length chain - 1) in
        rows :=
          {
            row_id = node.id;
            row_depth = depth;
            row_kind = `Directory;
            row_name =
              String.concat "/" (List.map (fun n -> n.name) chain);
            row_file_index = node.file_index;
          }
          :: !rows;
        let is_expanded =
          match expanded with
          | None -> true
          | Some set -> List.mem node.id set
        in
        if is_expanded then
          List.iter (fun child -> visit child (depth + 1)) last.children
  in
  List.iter (fun root -> visit root 0) tree.roots;
  List.rev !rows

let all_expanded_directories tree =
  Array.to_list tree.nodes
  |> List.filter (fun node -> node.kind = `Directory)
  |> List.map (fun node -> node.id)

let toggle_directory tree expanded selected =
  match selected with
  | Some id
    when id >= 0 && id < Array.length tree.nodes
         && tree.nodes.(id).kind = `Directory ->
      if List.mem id expanded then List.filter (fun x -> x <> id) expanded
      else id :: expanded
  | _ -> expanded

(* Ancestor directories of a file node (fileTreeFileSelection). *)
let file_parent_directories tree file_index =
  match
    Array.to_list tree.nodes
    |> List.find_opt (fun node ->
           node.kind = `File && node.file_index = Some file_index)
  with
  | None -> []
  | Some node ->
      let rec go acc = function
        | None -> acc
        | Some parent -> go (parent :: acc) tree.nodes.(parent).parent
      in
      go [] node.parent

let ordered_patch_file_indexes rows =
  List.filter_map (fun row -> row.row_file_index) rows

let move_patch_file_index indexes current offset =
  match indexes with
  | [] -> None
  | _ -> (
      let position =
        match current with
        | None -> -1
        | Some current ->
            let rec find i = function
              | [] -> -1
              | x :: _ when x = current -> i
              | _ :: rest -> find (i + 1) rest
            in
            find 0 indexes
      in
      if position = -1 then Some (List.hd indexes)
      else
        Some
          (List.nth indexes
             (max 0 (min (List.length indexes - 1) (position + offset)))))

let show_file_tree enabled file_count = enabled && file_count > 0

(* diff-viewer.tsx layout constants: FILE_TREE_MIN_WIDTH 30,
   FULL_INSET 2, SESSION_PANEL_SPLIT_MIN_WIDTH 108 (64+44);
   narrower full screens use the compact panel layout (no file
   tree, flush cards, footer). Docked panels are always compact;
   the ococ panel is the full-screen route. *)
let diff_full_layout_min_width = 30 + (2 * 2) + (108 / 2)

let diff_compact width = width < diff_full_layout_min_width

let diff_needs_base mode = mode = "branch" || mode = "committed"

(* DiffViewerContent body switch: loading, error, unavailable,
   empty, else the patch list. Error wording splits on whether a
   base is still missing for a base-needing source. *)
type diff_body_state =
  | Diff_loading
  | Diff_error of string
  | Diff_unavailable
  | Diff_empty
  | Diff_files

let diff_body_state ~loading ~mode ~detail ~file_count =
  if loading then Diff_loading
  else if detail = Some "Diff unavailable"
          || detail = Some "Base or diff unavailable"
  then
    Diff_error
      (if diff_needs_base mode && detail <> Some "Diff unavailable"
       then
         "Could not load diff. Choose a base branch from Diff source, \
          or select Uncommitted."
       else "Could not load diff. Reopen the diff viewer to try again.")
  else if mode = "committed" && detail = Some "Base not reported" then
    Diff_unavailable
  else if file_count = 0 then Diff_empty
  else Diff_files

let diff_body_state_text = function
  | Diff_loading -> Some "Loading diff…"
  | Diff_error text -> Some text
  | Diff_unavailable ->
      Some
        "Committed comparison unavailable without base metadata. \
         Choose a base branch from Diff source."
  | Diff_empty -> Some "No changes to show"
  | Diff_files -> None

(* sourceDetail: turn error, working vs HEAD, error, resolving,
   base not reported, vs <base>. *)
let diff_source_detail ~loading ~mode ~detail =
  match mode with
  | "turn" ->
      if detail = Some "Diff unavailable" then detail else None
  | "working" -> Some "vs HEAD"
  | _ ->
      if detail = Some "Base or diff unavailable" then detail
      else if loading then Some "Resolving diff…"
      else detail

(* DiffViewerHelpDialog groups. Each row: shortcut ids (first
   binding of each, joined " / "; a lone id lists all its
   bindings) or a literal, plus the label. Tree/fullscreen rows
   only appear when those surfaces exist; the reviewed row label
   depends on single-patch. *)
type diff_help_row = {
  help_ids : string list;
  help_all_bindings : bool;
  help_literal : string option;
  help_label : string;
}

let diff_help_row ?(all = false) ?literal ids label =
  {
    help_ids = ids;
    help_all_bindings = all;
    help_literal = literal;
    help_label = label;
  }

let diff_help_groups ~single ~tree ~fullscreen =
  [
    ( "Review",
      [
        diff_help_row ~all:true [ "diff.next_file" ] "Next file";
        diff_help_row ~all:true [ "diff.previous_file" ] "Previous file";
        diff_help_row [ "diff.mark_reviewed" ]
          (if single then "Review + next / reopen"
           else "Review + collapse / reopen");
        diff_help_row
          [ "diff.next_hunk"; "diff.previous_hunk" ]
          "Next / previous change";
        diff_help_row ~literal:"right-click" []
          "File menu (heading or tree)";
      ] );
    ( "Scroll",
      [
        diff_help_row [ "diff.down"; "diff.up" ] "Down / up";
        diff_help_row
          [ "diff.half_page.down"; "diff.half_page.up" ]
          "Half page down / up";
        diff_help_row
          [ "diff.page.down"; "diff.page.up" ]
          "Page down / up";
        diff_help_row [ "diff.first"; "diff.last" ] "First / last";
      ] );
    ( "View",
      [
        diff_help_row [ "diff.toggle_view" ] "Split / unified";
        diff_help_row [ "diff.single_patch" ] "All files / single file";
      ]
      @ (if tree then
           [
             diff_help_row [ "diff.toggle_file_tree" ]
               "Show / hide file tree";
           ]
         else [])
      @ [ diff_help_row [ "diff.switch_source" ] "Switch diff source" ]
      @ (if fullscreen then
           [
             diff_help_row [ "diff.toggle_fullscreen" ]
               "Full screen / split view";
           ]
         else [])
      @ [
          diff_help_row ~all:true [ "diff.close" ] "Close diff viewer";
        ] );
  ]

(* Help dialog scroll height: groups of title+rows with a blank
   gap between, capped at terminal height - 6. *)
let diff_help_height ~terminal_height groups =
  let content =
    List.fold_left
      (fun acc (_, rows) -> acc + List.length rows + 2)
      (-1) groups
  in
  max 1 (min (terminal_height - 6) content)

(* Rendered diff body: per visible file a header row (file,
   +additions -deletions, reviewed mark) then patch lines.
   Returns lines plus (file_index, header_line) and
   (file_index, hunk_index, line) anchors for jump navigation,
   mirroring patchNode/hunk node positions. *)
let diff_body_lines ~files ~visible ~reviewed =
  let lines = ref [] in
  let line_count = ref 0 in
  let file_anchors = ref [] in
  let hunk_anchors = ref [] in
  let hunk_count = ref 0 in
  (* counters, not List.length per hunk: that made opening a
     large Review diff O(n^2) (2.6.1 #72027 frame-spike class) *)
  let push line =
    lines := line :: !lines;
    incr line_count
  in
  List.iter
    (fun file_index ->
      match List.nth_opt files file_index with
      | None -> ()
      | Some file ->
          let header_line = !line_count in
          file_anchors := (file_index, header_line) :: !file_anchors;
          push
            (Printf.sprintf "%s%s  +%d -%d"
               (if List.mem file.file reviewed then "✓ " else "")
               file.file file.additions file.deletions);
          let patch_lines = String.split_on_char '\n' file.patch in
          List.iter
            (fun line ->
              if starts_with line "@@ " || starts_with line "@@-" then begin
                hunk_anchors :=
                  (file_index, !hunk_count, !line_count)
                  :: !hunk_anchors;
                incr hunk_count
              end;
              push line)
            patch_lines;
          push "")
    visible;
  ( List.rev !lines,
    List.rev !file_anchors,
    (* renumber hunks per file *)
    let counts = Hashtbl.create 8 in
    List.rev !hunk_anchors
    |> List.map (fun (file_index, _, line) ->
           let n = Option.value (Hashtbl.find_opt counts file_index) ~default:0 in
           Hashtbl.replace counts file_index (n + 1);
           (file_index, n, line)) )

(* jumpRelativeHunk: from the selected hunk when the scroll
   position still matches, else first hunk below / last above
   the viewport top (contentTop = scrollTop + header height 2). *)
let jump_hunk ~anchors ~selected ~scroll_top offset =
  let sorted =
    List.sort (fun (_, _, a) (_, _, b) -> compare a b) anchors
  in
  let selected_index =
    match selected with
    | Some (file_index, hunk_index, selected_scroll)
      when selected_scroll = scroll_top ->
        let rec find i = function
          | [] -> -1
          | (f, h, _) :: _ when f = file_index && h = hunk_index -> i
          | _ :: rest -> find (i + 1) rest
        in
        find 0 sorted
    | _ -> -1
  in
  let content_top = scroll_top + 2 in
  if selected_index <> -1 && selected_index + offset >= 0 then
    List.nth_opt sorted (selected_index + offset)
  else if offset = 1 then
    List.find_opt (fun (_, _, line) -> line > content_top) sorted
  else
    List.rev sorted
    |> List.find_opt (fun (_, _, line) -> line < content_top)

(* Split view (patch-diff.tsx view=split): old/new columns side
   by side. Within a hunk, a run of deletions pairs line-by-line
   with the following run of additions (shorter side blank),
   context lines appear in both columns, file/hunk headers span
   the full width. Columns are half the pane width each. *)
let split_diff_lines ~width lines =
  let half = max 1 ((width - 3) / 2) in
  let pad text =
    let text = Tui.truncate half text in
    text ^ String.make (max 0 (half - Tui.text_width text)) ' '
  in
  let pair left right = pad left ^ " │ " ^ pad right in
  let is_del line =
    starts_with line "-" && not (starts_with line "---")
  in
  let is_add line =
    starts_with line "+" && not (starts_with line "+++")
  in
  let rec go acc = function
    | [] -> List.rev acc
    | line :: rest when is_del line ->
        let rec take pred taken = function
          | l :: tail when pred l -> take pred (l :: taken) tail
          | tail -> (List.rev taken, tail)
        in
        let dels, rest = take is_del [] (line :: rest) in
        let adds, rest = take is_add [] rest in
        let rows =
          List.init (max (List.length dels) (List.length adds)) (fun i ->
              pair
                (Option.value (List.nth_opt dels i) ~default:"")
                (Option.value (List.nth_opt adds i) ~default:""))
        in
        go (List.rev_append rows acc) rest
    | line :: rest when is_add line ->
        let rec take taken = function
          | l :: tail when is_add l -> take (l :: taken) tail
          | tail -> (List.rev taken, tail)
        in
        let adds, rest = take [] (line :: rest) in
        go
          (List.rev_append (List.map (pair "") adds) acc)
          rest
    | line :: rest
      when starts_with line "diff --git" || starts_with line "---"
           || starts_with line "+++" || starts_with line "@@"
           || starts_with line "index " || starts_with line "new file"
           || starts_with line "deleted file" || line = "" ->
        go (line :: acc) rest
    | line :: rest ->
        (* context line: both columns *)
        let text =
          if starts_with line " " then
            String.sub line 1 (String.length line - 1)
          else line
        in
        go (pair text text :: acc) rest
  in
  go [] lines

(* ---------- plugins dialog (plugins.tsx) ---------- *)

type plugin_entry = {
  key : string;
  runtime : [ `Tui | `Server ];
  internal : bool;
  id : string option;
  target : string;
  status : string; (* active | inactive | failed *)
  error : string option;
  error_ref : string option; (* server failed state.ref *)
  version : string option;
  outdated : bool;
  updating : bool;
  local : bool;
  package_target : string option;
}

let plugin_label entry =
  match entry.id with Some id -> id | None -> entry.target

let plugin_is_local_target target =
  starts_with target "file://" || starts_with target "./"
  || starts_with target "../"
  || (String.length target > 0 && target.[0] = '/')

let display_version version =
  let is_hex c =
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
  in
  let length = String.length version in
  if (length = 40 || length = 64) && String.for_all is_hex version then
    String.sub version 0 7
  else version

(* footer(): non-active status, local, package version,
   update available — joined ", ". *)
let plugin_footer entry =
  let details =
    (if entry.status = "active" then [] else [ entry.status ])
    @ (if entry.local then [ "local" ] else [])
    @ (match entry.version with
       | Some version -> [ display_version version ]
       | None -> [])
    @ if entry.outdated then [ "update available" ] else []
  in
  match details with [] -> None | _ -> Some (String.concat ", " details)

let plugin_updatable entry =
  entry.runtime = `Server && entry.package_target <> None && entry.outdated
  && not entry.updating

(* entries(): TUI builtins+external sorted by label, then server
   entries sorted by label. Internal entries hide unless shown
   or failed. *)
let sort_plugin_entries entries =
  let by_label a b = String.compare (plugin_label a) (plugin_label b) in
  let tui = List.filter (fun e -> e.runtime = `Tui) entries in
  let server = List.filter (fun e -> e.runtime = `Server) entries in
  List.sort by_label tui @ List.sort by_label server

let visible_plugin_entries ~show_internal entries =
  List.filter
    (fun entry ->
      show_internal || not entry.internal || entry.status = "failed")
    entries

(* Entries from Plugin.info inventory (plugins.tsx): a package
   with a TUI part gets a TUI row (external list), a package with
   a server part (or failed) gets a Server row; both parts = both
   rows, as the original TUI registry and plugin.list are separate
   inventories over the same packages. *)
let plugin_entries_of_infos (infos : Plugin.info list) =
  infos
  |> List.concat_map (fun (info : Plugin.info) ->
         let target, version, outdated, updating, package_target, local =
           match info.source with
           | Plugin.Package { target; version; outdated; updating } ->
               (target, version, outdated, updating, Some target, false)
           | Plugin.Local path -> (path, None, false, false, None, true)
           | Plugin.Builtin -> ("builtin", None, false, false, None, false)
           | Plugin.Sdk -> ("sdk", None, false, false, None, false)
         in
         let status, error, error_ref =
           match info.state with
           | Plugin.Active -> ("active", None, None)
           | Plugin.Failed { error; ref_ } -> ("failed", Some error, ref_)
         in
         let base =
           {
             key = "";
             runtime = `Server;
             internal = info.source = Plugin.Builtin;
             id = info.id;
             target;
             status;
             error;
             error_ref;
             version;
             outdated;
             updating;
             local;
             package_target;
           }
         in
         let label = match info.id with Some id -> id | None -> target in
         (if info.features.tui then
            [
              {
                base with
                key = "tui:" ^ label;
                runtime = `Tui;
                error_ref = None;
                version = None;
                outdated = false;
                updating = false;
                package_target = None;
              };
            ]
          else [])
         @
         if info.features.server || status = "failed" then
           [ { base with key = "server:" ^ label } ]
         else [])

(* Built-in TUI feature plugins registered by the original
   (feature-plugins/system + home); opencode.plugins itself is
   excluded from its own list. *)
let builtin_tui_plugins =
  [
    "opencode.diff";
    "opencode.stats";
    "opencode.home";
    "opencode.session";
    "opencode.system";
  ]

let builtin_plugin_entries ~active =
  builtin_tui_plugins
  |> List.filter (fun id -> id <> "opencode.plugins")
  |> List.map (fun id ->
         {
           key = "tui:" ^ id;
           runtime = `Tui;
           internal = true;
           id = Some id;
           target = id;
           status = (if List.mem id active then "active" else "inactive");
           error = None;
           error_ref = None;
           version = None;
           outdated = false;
           updating = false;
           local = false;
           package_target = None;
         })

(* ---------- stats poster (stats.tsx / stats-data.ts) ---------- *)

type stats_input = {
  tokens : float;
  streak : int;
  active_days : int;
  sessions : int;
  activity : Stats_debug.activity list;
  range_from_ms : float;
  range_to_ms : float;
}

(* Intl.NumberFormat en-US compact, maximumFractionDigits 1:
   999, 1K, 1.2K, 3.4M, 5.6B, 7.8T (uppercase suffixes). *)
let stats_number value =
  let trim_decimal v =
    let s = Printf.sprintf "%.1f" v in
    if starts_with (String.sub s (max 0 (String.length s - 2)) (min 2 (String.length s))) ".0"
       && String.length s >= 2
       && String.sub s (String.length s - 2) 2 = ".0"
    then String.sub s 0 (String.length s - 2)
    else s
  in
  let abs = abs_float value in
  if abs >= 1e12 then trim_decimal (value /. 1e12) ^ "T"
  else if abs >= 1e9 then trim_decimal (value /. 1e9) ^ "B"
  else if abs >= 1e6 then trim_decimal (value /. 1e6) ^ "M"
  else if abs >= 1e3 then trim_decimal (value /. 1e3) ^ "K"
  else string_of_int (int_of_float (floor (value +. 0.5)))

let digit_rows = function
  | '0' -> Some [ "111"; "101"; "101"; "101"; "111" ]
  | '1' -> Some [ "010"; "110"; "010"; "010"; "111" ]
  | '2' -> Some [ "111"; "001"; "111"; "100"; "111" ]
  | '3' -> Some [ "111"; "001"; "111"; "001"; "111" ]
  | '4' -> Some [ "101"; "101"; "111"; "001"; "001" ]
  | '5' -> Some [ "111"; "100"; "111"; "001"; "111" ]
  | '6' -> Some [ "111"; "100"; "111"; "101"; "111" ]
  | '7' -> Some [ "111"; "001"; "010"; "010"; "010" ]
  | '8' -> Some [ "111"; "101"; "111"; "101"; "111" ]
  | '9' -> Some [ "111"; "101"; "111"; "001"; "111" ]
  | '.' -> Some [ "0"; "0"; "0"; "0"; "1" ]
  | 'K' -> Some [ "101"; "110"; "100"; "110"; "101" ]
  | 'M' -> Some [ "10001"; "11011"; "10101"; "10001"; "10001" ]
  | 'B' -> Some [ "110"; "101"; "110"; "101"; "110" ]
  | 'T' -> Some [ "111"; "010"; "010"; "010"; "010" ]
  | _ -> None

let big_number_lines number =
  let letters =
    List.init (String.length number) (fun i -> digit_rows number.[i])
  in
  if List.exists (fun l -> l = None) letters then None
  else
    let letters = List.map Option.get letters in
    Some
      (List.init 5 (fun row ->
           letters
           |> List.map (fun char ->
                  let cells = List.nth char row in
                  String.concat ""
                    (List.init (String.length cells) (fun i ->
                         if cells.[i] = '1' then "██" else "  ")))
           |> String.concat "  "))

let month_short =
  [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct";
     "Nov"; "Dec" |]

(* Intl.DateTimeFormat en-US {month:short, year:numeric}
   formatRange: "Jan – Dec 2026" / "Dec 2025 – Jan 2026" /
   same month "Jan 2026". *)
let stats_dates ~from_ms ~to_ms =
  let from = Unix.localtime (from_ms /. 1000.) in
  let to_ = Unix.localtime (max from_ms (to_ms -. 1.) /. 1000.) in
  let fy = from.Unix.tm_year + 1900 and ty = to_.Unix.tm_year + 1900 in
  if fy = ty && from.Unix.tm_mon = to_.Unix.tm_mon then
    Printf.sprintf "%s %d" month_short.(from.Unix.tm_mon) fy
  else if fy = ty then
    Printf.sprintf "%s – %s %d" month_short.(from.Unix.tm_mon)
      month_short.(to_.Unix.tm_mon) fy
  else
    Printf.sprintf "%s %d – %s %d" month_short.(from.Unix.tm_mon) fy
      month_short.(to_.Unix.tm_mon) ty

let pad_right text width =
  let w = Tui.text_width text in
  if w >= width then text else text ^ String.make (width - w) ' '

let center_line width text =
  let w = Tui.text_width text in
  if w >= width then text
  else
    let left = (width - w) / 2 in
    String.make left ' ' ^ text ^ String.make (width - w - left) ' '

(* StatsPoster lines at poster width (max 12, min 110,
   terminal width - 8); compact when terminal height < 38
   (logo hidden, gap 1). Logo lines are caller-rendered. *)
let stats_poster_lines ~terminal_width ~terminal_height ~logo_lines stats =
  let width = max 12 (min 110 (terminal_width - 8)) in
  let compact = terminal_height < 38 in
  let gap = if compact then [ "" ] else [ ""; "" ] in
  let number = stats_number stats.tokens in
  let header =
    if width < 44 then [ "opencode / stats"; stats_dates ~from_ms:stats.range_from_ms ~to_ms:stats.range_to_ms ]
    else
      let dates =
        stats_dates ~from_ms:stats.range_from_ms ~to_ms:stats.range_to_ms
      in
      [
        pad_right "opencode / stats"
          (max 0 (width - Tui.text_width dates))
        ^ dates;
      ]
  in
  let large =
    match big_number_lines number with
    | Some lines
      when List.for_all (fun l -> Tui.text_width l <= width) lines ->
        lines
    | _ -> [ number ]
  in
  let calendar =
    Stats_debug.activity_calendar ~activity:stats.activity
      ~from_ms:stats.range_from_ms ~to_ms:stats.range_to_ms
      ~max_weeks:((width - 4) / 2)
  in
  let months_line =
    "    "
    ^ (calendar.months
       |> List.map (fun (label, span) ->
              pad_right
                (if String.length label <= span * 2 then label else "")
                (span * 2))
       |> String.concat "")
  in
  let day_rows =
    [ "M"; "T"; "W"; "T"; "F"; "S"; "S" ]
    |> List.mapi (fun day label ->
           label ^ "   "
           ^ (calendar.weeks
              |> List.map (fun week ->
                     let level = List.nth week day in
                     if level < 0 then "  "
                     else if level = 0 then "· "
                     else "■ ")
              |> String.concat ""))
  in
  let metrics =
    [
      (stats_number (float_of_int stats.streak) ^ " days", "best streak");
      (stats_number (float_of_int stats.active_days), "active days");
      (stats_number (float_of_int stats.sessions), "sessions");
    ]
  in
  let metric_lines =
    let cell = max 1 (width / 3) in
    [
      metrics
      |> List.map (fun (value, _) -> center_line cell value)
      |> String.concat "";
      metrics
      |> List.map (fun (_, label) -> center_line cell label)
      |> String.concat "";
    ]
  in
  header @ gap
  @ (if compact then [] else logo_lines @ gap)
  @ List.map (center_line width) large
  @ [ center_line width "TOKENS" ]
  @ gap
  @ [ center_line width (String.trim months_line) ]
  @ List.map (center_line width) day_rows
  @ (if calendar.clipped then
       [
         center_line width
           (Printf.sprintf "Your last %d weeks"
              (List.length calendar.weeks));
       ]
     else [])
  @ gap @ metric_lines @ gap
  @ [ pad_right "" (max 0 (width - String.length "opencode.ai")) ^ "opencode.ai" ]

(* Aggregate poster input from stored sessions (experimental
   session.stats year-to-date shape): tokens from assistant
   messages, activity steps per local day, streak = longest run
   of active days, sessions = root sessions in range. *)
(* [load_history] materializes a listed (possibly metadata-only)
   session's history for the scan; default is the session itself. *)
let stats_of_sessions ?(load_history = fun session -> Some session) ~from_ms
    ~to_ms (sessions : Session.t list) =
  let tokens = ref 0. in
  let activity = Hashtbl.create 64 in
  let in_range ms =
    let ms = Int64.to_float ms in
    ms >= from_ms && ms < to_ms
  in
  let counted_sessions =
    List.filter
      (fun (s : Session.t) -> s.parentID = None && in_range s.time_created)
      sessions
  in
  List.iter
    (fun (listed : Session.t) ->
      let session = Option.value (load_history listed) ~default:listed in
      List.iter
        (fun message ->
          match message with
          | Message.Assistant m when in_range m.base.time_created ->
              let lt =
                Unix.localtime (Int64.to_float m.base.time_created /. 1000.)
              in
              let day =
                Printf.sprintf "%04d-%02d-%02d" (lt.tm_year + 1900)
                  (lt.tm_mon + 1) lt.tm_mday
              in
              Hashtbl.replace activity day
                (1 + Option.value (Hashtbl.find_opt activity day) ~default:0);
              (match m.tokens with
               | Some t ->
                   tokens :=
                     !tokens +. t.input +. t.output +. t.reasoning
                     +. t.cache_read +. t.cache_write
               | None -> ())
          | _ -> ())
        (Session.history session))
    sessions;
  let days =
    Hashtbl.fold (fun day steps acc -> (day, steps) :: acc) activity []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  let ordinal_of_day day =
    let y = int_of_string (String.sub day 0 4) in
    let m = int_of_string (String.sub day 5 2) in
    let d = int_of_string (String.sub day 8 2) in
    Stats_debug.days_from_civil y m d
  in
  let streak =
    let rec go best run prev = function
      | [] -> max best run
      | (day, _) :: rest ->
          let ordinal = ordinal_of_day day in
          let run = if prev = Some (ordinal - 1) then run + 1 else 1 in
          go (max best run) run (Some ordinal) rest
    in
    go 0 0 None days
  in
  {
    tokens = !tokens;
    streak;
    active_days = List.length days;
    sessions = List.length counted_sessions;
    activity =
      List.map (fun (date, steps) -> { Stats_debug.date; steps }) days;
    range_from_ms = from_ms;
    range_to_ms = to_ms;
  }

(* ---------- home update notification (routes/home.tsx) ---------- *)

type update_notification = {
  kind : [ `Available | `Installed ];
  version : string;
  remote : bool;
}

(* UpdateNotification text: "/update to install vX",
   "/exit restart to use vX", remote available shows
   "remote server update available" (remote installed hidden). *)
let update_notification_text notification =
  if notification.remote then
    match notification.kind with
    | `Available -> Some "remote server update available"
    | `Installed -> None
  else
    Some
      (match notification.kind with
       | `Available -> "/update to install v" ^ notification.version
       | `Installed -> "/exit restart to use v" ^ notification.version)

(* ---------- embedded terminal screen (terminal-pane.tsx) ---------- *)

(* Cell grid fed by pty output. Handles printable UTF-8, CR/LF/
   BS/TAB/BEL, CSI cursor movement/erase/insert/delete lines and
   chars, scroll regions ignored, OSC/DCS/APC strings skipped,
   SGR tracked per cell, OSC 0/2 title captured.
   Scrollback keeps the last [scrollback] lines above the grid. *)
(* cell = text + SGR parameter string ("" = default); the pane
   re-emits SGR runs so program colors survive (terminal-pane.tsx
   theme palette is the terminal default fg/bg) *)
type vt = {
  mutable cols : int;
  mutable rows : int;
  mutable grid : (string * string) array array;
  mutable cx : int;
  mutable cy : int;
  mutable scrollback : string list;
  mutable pending : string;
  mutable sgr : string;
  mutable title : string option;
  (* OSC 4/10/11 palette state: the theme palette written into
     the embedded terminal, child overrides, and query replies
     owed to the pty *)
  mutable palette : Tui_theme.color array option;
  mutable palette_fg : Tui_theme.color option;
  mutable palette_bg : Tui_theme.color option;
  mutable responses : string list;
}

let vt_create ~cols ~rows =
  let cols = max 1 cols and rows = max 1 rows in
  {
    cols;
    rows;
    grid = Array.init rows (fun _ -> Array.make cols (" ", ""));
    sgr = "";
    title = None;
    cx = 0;
    cy = 0;
    scrollback = [];
    pending = "";
    palette = None;
    palette_fg = None;
    palette_bg = None;
    responses = [];
  }

let vt_resize vt ~cols ~rows =
  let cols = max 1 cols and rows = max 1 rows in
  let grid =
    Array.init rows (fun y ->
        Array.init cols (fun x ->
            if y < vt.rows && x < vt.cols then vt.grid.(y).(x) else (" ", "")))
  in
  vt.cols <- cols;
  vt.rows <- rows;
  vt.grid <- grid;
  vt.cx <- min vt.cx (cols - 1);
  vt.cy <- min vt.cy (rows - 1)

let vt_scroll_up vt =
  let top =
    String.concat "" (Array.to_list (Array.map fst vt.grid.(0)))
  in
  vt.scrollback <- vt.scrollback @ [ top ];
  if List.length vt.scrollback > 1000 then
    vt.scrollback <-
      List.filteri (fun i _ -> i >= List.length vt.scrollback - 1000)
        vt.scrollback;
  for y = 0 to vt.rows - 2 do
    vt.grid.(y) <- vt.grid.(y + 1)
  done;
  vt.grid.(vt.rows - 1) <- Array.make vt.cols (" ", "")

let vt_newline vt =
  if vt.cy >= vt.rows - 1 then vt_scroll_up vt else vt.cy <- vt.cy + 1

let vt_put vt text =
  let width = max 1 (Tui.text_width text) in
  if vt.cx + width > vt.cols then begin
    vt.cx <- 0;
    vt_newline vt
  end;
  vt.grid.(vt.cy).(vt.cx) <- (text, vt.sgr);
  for i = 1 to width - 1 do
    if vt.cx + i < vt.cols then vt.grid.(vt.cy).(vt.cx + i) <- ("", vt.sgr)
  done;
  vt.cx <- vt.cx + width;
  if vt.cx >= vt.cols then begin
    vt.cx <- 0;
    vt_newline vt
  end

let vt_erase_line vt from to_ =
  for x = max 0 from to min (vt.cols - 1) to_ do
    vt.grid.(vt.cy).(x) <- (" ", "")
  done

let vt_csi vt params final =
  let nums =
    if params = "" then []
    else
      String.split_on_char ';' params
      |> List.map (fun p ->
             let p =
               String.concat ""
                 (List.filter_map
                    (fun c ->
                      if c >= '0' && c <= '9' then Some (String.make 1 c)
                      else None)
                    (List.init (String.length p) (String.get p)))
             in
             if p = "" then 0 else int_of_string p)
  in
  let arg index default =
    match List.nth_opt nums index with
    | Some n when n > 0 -> n
    | _ -> default
  in
  match final with
  | 'A' -> vt.cy <- max 0 (vt.cy - arg 0 1)
  | 'B' -> vt.cy <- min (vt.rows - 1) (vt.cy + arg 0 1)
  | 'C' -> vt.cx <- min (vt.cols - 1) (vt.cx + arg 0 1)
  | 'D' -> vt.cx <- max 0 (vt.cx - arg 0 1)
  | 'E' ->
      vt.cy <- min (vt.rows - 1) (vt.cy + arg 0 1);
      vt.cx <- 0
  | 'F' ->
      vt.cy <- max 0 (vt.cy - arg 0 1);
      vt.cx <- 0
  | 'G' | '`' -> vt.cx <- min (vt.cols - 1) (arg 0 1 - 1)
  | 'H' | 'f' ->
      vt.cy <- min (vt.rows - 1) (arg 0 1 - 1);
      vt.cx <- min (vt.cols - 1) (arg 1 1 - 1)
  | 'd' -> vt.cy <- min (vt.rows - 1) (arg 0 1 - 1)
  | 'J' -> (
      match arg 0 0 with
      | 0 ->
          vt_erase_line vt vt.cx (vt.cols - 1);
          for y = vt.cy + 1 to vt.rows - 1 do
            vt.grid.(y) <- Array.make vt.cols (" ", "")
          done
      | 1 ->
          vt_erase_line vt 0 vt.cx;
          for y = 0 to vt.cy - 1 do
            vt.grid.(y) <- Array.make vt.cols (" ", "")
          done
      | _ ->
          for y = 0 to vt.rows - 1 do
            vt.grid.(y) <- Array.make vt.cols (" ", "")
          done;
          vt.scrollback <- [])
  | 'K' -> (
      match arg 0 0 with
      | 0 -> vt_erase_line vt vt.cx (vt.cols - 1)
      | 1 -> vt_erase_line vt 0 vt.cx
      | _ -> vt_erase_line vt 0 (vt.cols - 1))
  | 'L' ->
      let n = arg 0 1 in
      for _ = 1 to n do
        for y = vt.rows - 1 downto vt.cy + 1 do
          vt.grid.(y) <- vt.grid.(y - 1)
        done;
        vt.grid.(vt.cy) <- Array.make vt.cols (" ", "")
      done
  | 'M' ->
      let n = arg 0 1 in
      for _ = 1 to n do
        for y = vt.cy to vt.rows - 2 do
          vt.grid.(y) <- vt.grid.(y + 1)
        done;
        vt.grid.(vt.rows - 1) <- Array.make vt.cols (" ", "")
      done
  | 'P' ->
      let n = arg 0 1 in
      for x = vt.cx to vt.cols - 1 do
        vt.grid.(vt.cy).(x) <-
          (if x + n < vt.cols then vt.grid.(vt.cy).(x + n) else (" ", ""))
      done
  | '@' ->
      let n = arg 0 1 in
      for x = vt.cols - 1 downto vt.cx do
        vt.grid.(vt.cy).(x) <-
          (if x - n >= vt.cx then vt.grid.(vt.cy).(x - n) else (" ", ""))
      done
  | 'X' -> vt_erase_line vt vt.cx (vt.cx + arg 0 1 - 1)
  | 'S' ->
      for _ = 1 to arg 0 1 do
        vt_scroll_up vt
      done
  | 'm' ->
      (* SGR: 0/empty resets, otherwise accumulate parameters *)
      if params = "" || params = "0" then vt.sgr <- ""
      else if vt.sgr = "" then vt.sgr <- params
      else vt.sgr <- vt.sgr ^ ";" ^ params
  | 's' -> ()
  | 'u' -> ()
  | _ -> ()

let utf8_length first =
  let code = Char.code first in
  if code < 0x80 then 1
  else if code >= 0xF0 then 4
  else if code >= 0xE0 then 3
  else if code >= 0xC0 then 2
  else 1


(* OSC color spec: #rgb/#rrggbb/#rrrgggbbb, rgb:r/g/b with
   1-4 hex digits per channel *)
let vt_parse_color spec =
  let scale value digits =
    let max = (1 lsl (4 * digits)) - 1 in
    value * 255 / max
  in
  let hex text =
    try Some (int_of_string ("0x" ^ text)) with _ -> None
  in
  if String.length spec > 1 && spec.[0] = '#' then
    let body = String.sub spec 1 (String.length spec - 1) in
    let n = String.length body in
    if n mod 3 = 0 && n >= 3 && n <= 12 then
      let digits = n / 3 in
      match
        ( hex (String.sub body 0 digits),
          hex (String.sub body digits digits),
          hex (String.sub body (2 * digits) digits) )
      with
      | Some r, Some g, Some b ->
          Some
            (Tui_theme.rgb (scale r digits) (scale g digits)
               (scale b digits))
      | _ -> None
    else None
  else if
    String.length spec > 4 && String.sub spec 0 4 = "rgb:"
  then
    match
      String.split_on_char '/'
        (String.sub spec 4 (String.length spec - 4))
    with
    | [ rs; gs; bs ] -> (
        match (hex rs, hex gs, hex bs) with
        | Some r, Some g, Some b ->
            Some
              (Tui_theme.rgb (scale r (String.length rs))
                 (scale g (String.length gs))
                 (scale b (String.length bs)))
        | _ -> None)
    | _ -> None
  else None

let vt_color_reply code index (color : Tui_theme.color) =
  Printf.sprintf "\027]%d;%srgb:%02x%02x/%02x%02x/%02x%02x\027\\" code
    (match index with Some i -> string_of_int i ^ ";" | None -> "")
    (Tui_theme.clamp_channel color.r) (Tui_theme.clamp_channel color.r)
    (Tui_theme.clamp_channel color.g) (Tui_theme.clamp_channel color.g)
    (Tui_theme.clamp_channel color.b) (Tui_theme.clamp_channel color.b)

(* OSC 0/2 title; OSC 4 palette set/query (pairs), OSC 10/11
   foreground/background set/query, OSC 104/110/111 reset *)
let vt_osc vt body =
  match String.split_on_char ';' body with
  | ("0" | "2") :: rest ->
      let title = String.concat ";" rest in
      if title <> "" then vt.title <- Some title
  | "4" :: rest ->
      let palette =
        match vt.palette with
        | Some palette -> palette
        | None ->
            let palette = Array.make 16 (Tui_theme.rgb 0 0 0) in
            vt.palette <- Some palette;
            palette
      in
      let rec pairs = function
        | index :: spec :: rest -> (
            (match int_of_string_opt index with
             | Some index when index >= 0 && index < 16 ->
                 if spec = "?" then
                   vt.responses <-
                     vt.responses
                     @ [ vt_color_reply 4 (Some index) palette.(index) ]
                 else
                   (match vt_parse_color spec with
                    | Some color -> palette.(index) <- color
                    | None -> ())
             | _ -> ());
            pairs rest)
        | _ -> ()
      in
      pairs rest
  | ("10" | "11") as code :: spec :: _ ->
      let is_fg = code = "10" in
      if spec = "?" then
        match if is_fg then vt.palette_fg else vt.palette_bg with
        | Some color ->
            vt.responses <-
              vt.responses
              @ [ vt_color_reply (int_of_string code) None color ]
        | None -> ()
      else
        (match vt_parse_color spec with
         | Some color ->
             if is_fg then vt.palette_fg <- Some color
             else vt.palette_bg <- Some color
         | None -> ())
  | [ "104" ] -> vt.palette <- None
  | "104" :: rest ->
      (match vt.palette with
       | Some palette ->
           List.iter
             (fun index ->
               match int_of_string_opt index with
               | Some index when index >= 0 && index < 16 ->
                   palette.(index) <- Tui_theme.rgb 0 0 0
               | _ -> ())
             rest
       | None -> ())
  | [ "110" ] -> vt.palette_fg <- None
  | [ "111" ] -> vt.palette_bg <- None
  | _ -> ()

(* Write the theme palette into the embedded terminal
   (applyTerminalTheme): OSC bytes feed the VT, not the pty *)
let vt_apply_theme_palette vt theme =
  let palette, fg, bg = Tui_theme.terminal_palette theme in
  vt.palette <- Some (Array.of_list palette);
  vt.palette_fg <- Some fg;
  vt.palette_bg <- Some bg

let vt_palette vt =
  match (vt.palette, vt.palette_fg, vt.palette_bg) with
  | Some palette, Some fg, Some bg -> Some (Array.to_list palette, fg, bg)
  | _ -> None

let vt_drain_responses vt =
  let responses = vt.responses in
  vt.responses <- [];
  String.concat "" responses

let vt_feed vt input =
  let text = vt.pending ^ input in
  vt.pending <- "";
  let n = String.length text in
  let i = ref 0 in
  while !i < n do
    let c = text.[!i] in
    if c = '\027' then begin
      if !i + 1 >= n then begin
        vt.pending <- String.sub text !i (n - !i);
        i := n
      end
      else
        match text.[!i + 1] with
        | '[' ->
            let j = ref (!i + 2) in
            while
              !j < n
              && not (text.[!j] >= '@' && text.[!j] <= '~')
            do
              incr j
            done;
            if !j >= n then begin
              vt.pending <- String.sub text !i (n - !i);
              i := n
            end
            else begin
              vt_csi vt
                (String.sub text (!i + 2) (!j - !i - 2))
                text.[!j];
              i := !j + 1
            end
        | ']' | 'P' | 'X' | '^' | '_' ->
            (* string sequences end at BEL or ST *)
            let j = ref (!i + 2) in
            let stop = ref None in
            while !j < n && !stop = None do
              if text.[!j] = '\007' then stop := Some (!j, !j + 1)
              else if text.[!j] = '\027' && !j + 1 < n && text.[!j + 1] = '\\'
              then stop := Some (!j, !j + 2)
              else incr j
            done;
            (match !stop with
             | Some (body_end, next) ->
                 if text.[!i + 1] = ']' then begin
                   let body =
                     String.sub text (!i + 2)
                       (max 0 (body_end - !i - 2))
                   in
                   vt_osc vt body
                 end;
                 i := next
             | None ->
                 vt.pending <- String.sub text !i (n - !i);
                 i := n)
        | '(' | ')' | '*' | '+' | '-' | '.' | '/' | '#' ->
            if !i + 2 >= n then begin
              vt.pending <- String.sub text !i (n - !i);
              i := n
            end
            else i := !i + 3
        | 'c' ->
            for y = 0 to vt.rows - 1 do
              vt.grid.(y) <- Array.make vt.cols (" ", "")
            done;
            vt.cx <- 0;
            vt.cy <- 0;
            vt.scrollback <- [];
            vt.sgr <- "";
            vt.palette <- None;
            vt.palette_fg <- None;
            vt.palette_bg <- None;
            i := !i + 2
        | 'D' ->
            vt_newline vt;
            i := !i + 2
        | 'E' ->
            vt.cx <- 0;
            vt_newline vt;
            i := !i + 2
        | 'M' ->
            vt.cy <- max 0 (vt.cy - 1);
            i := !i + 2
        | _ -> i := !i + 2
    end
    else if c = '\r' then begin
      vt.cx <- 0;
      incr i
    end
    else if c = '\n' || c = '\011' || c = '\012' then begin
      vt_newline vt;
      incr i
    end
    else if c = '\008' then begin
      vt.cx <- max 0 (vt.cx - 1);
      incr i
    end
    else if c = '\t' then begin
      vt.cx <- min (vt.cols - 1) (((vt.cx / 8) + 1) * 8);
      incr i
    end
    else if Char.code c < 0x20 || c = '\127' then incr i
    else begin
      let length = utf8_length c in
      if !i + length > n then begin
        vt.pending <- String.sub text !i (n - !i);
        i := n
      end
      else begin
        vt_put vt (String.sub text !i length);
        i := !i + length
      end
    end
  done

let vt_lines vt =
  Array.to_list vt.grid
  |> List.map (fun row ->
         let line =
           String.concat "" (Array.to_list (Array.map fst row))
         in
         let rec trim_end i =
           if i > 0 && line.[i - 1] = ' ' then trim_end (i - 1) else i
         in
         String.sub line 0 (trim_end (String.length line)))

let vt_title vt = vt.title

(* Styled lines: SGR runs re-emitted as ANSI, reset at line end
   when a run is open. Plain text equals vt_lines. *)
let vt_styled_lines vt =
  Array.to_list vt.grid
  |> List.map (fun row ->
         let buf = Buffer.create 128 in
         let current = ref "" in
         Array.iter
           (fun (text, sgr) ->
             if sgr <> !current then begin
               Buffer.add_string buf
                 (if sgr = "" then "\027[0m"
                  else "\027[0;" ^ sgr ^ "m");
               current := sgr
             end;
             Buffer.add_string buf text)
           row;
         if !current <> "" then Buffer.add_string buf "\027[0m";
         let line = Buffer.contents buf in
         let plain = String.concat "" (Array.to_list (Array.map fst row)) in
         let rec trim_end i =
           if i > 0 && plain.[i - 1] = ' ' then trim_end (i - 1) else i
         in
         if trim_end (String.length plain) = 0 then "" else line)

(* SGR parameters recolored through the theme terminal palette
   (terminalPalette OSC 4/10/11): ANSI 0-15 become truecolor,
   default fg/bg become the palette foreground/background, other
   attributes and 256/truecolor sequences pass through. *)
let sgr_through_palette palette fg bg sgr =
  let colors = Array.of_list palette in
  let truecolor prefix (c : Tui_theme.color) =
    Printf.sprintf "%s;2;%d;%d;%d" prefix (Tui_theme.clamp_channel c.r)
      (Tui_theme.clamp_channel c.g) (Tui_theme.clamp_channel c.b)
  in
  let params =
    if sgr = "" then []
    else
      String.split_on_char ';' sgr
      |> List.map (fun p -> if p = "" then 0 else int_of_string_opt p |> Option.value ~default:0)
  in
  let rec go acc = function
    | [] -> List.rev acc
    | n :: rest when n >= 30 && n <= 37 ->
        go (truecolor "38" colors.(n - 30) :: acc) rest
    | n :: rest when n >= 90 && n <= 97 ->
        go (truecolor "38" colors.(n - 90 + 8) :: acc) rest
    | n :: rest when n >= 40 && n <= 47 ->
        go (truecolor "48" colors.(n - 40) :: acc) rest
    | n :: rest when n >= 100 && n <= 107 ->
        go (truecolor "48" colors.(n - 100 + 8) :: acc) rest
    | 38 :: 5 :: n :: rest when n < 16 ->
        go (truecolor "38" colors.(n) :: acc) rest
    | 48 :: 5 :: n :: rest when n < 16 ->
        go (truecolor "48" colors.(n) :: acc) rest
    | 38 :: 5 :: n :: rest -> go (Printf.sprintf "38;5;%d" n :: acc) rest
    | 48 :: 5 :: n :: rest -> go (Printf.sprintf "48;5;%d" n :: acc) rest
    | 38 :: 2 :: r :: g :: b :: rest ->
        go
          (Printf.sprintf "38;2;%d;%d;%d" (Tui_theme.clamp_channel r)
             (Tui_theme.clamp_channel g) (Tui_theme.clamp_channel b)
          :: acc)
          rest
    | 48 :: 2 :: r :: g :: b :: rest ->
        go
          (Printf.sprintf "48;2;%d;%d;%d" (Tui_theme.clamp_channel r)
             (Tui_theme.clamp_channel g) (Tui_theme.clamp_channel b)
          :: acc)
          rest
    | 39 :: rest -> go (truecolor "38" fg :: acc) rest
    | 49 :: rest -> go (truecolor "48" bg :: acc) rest
    | n :: rest -> go (string_of_int n :: acc) rest
  in
  String.concat ";" (go [] params)

let vt_styled_lines_palette palette fg bg vt =
  Array.to_list vt.grid
  |> List.map (fun row ->
         let buf = Buffer.create 128 in
         let current = ref "" in
         Array.iter
           (fun (text, sgr) ->
             if sgr <> !current then begin
               Buffer.add_string buf
                 (if sgr = "" then "\027[0m"
                  else
                    "\027[0;" ^ sgr_through_palette palette fg bg sgr
                    ^ "m");
               current := sgr
             end;
             Buffer.add_string buf text)
           row;
         if !current <> "" then Buffer.add_string buf "\027[0m";
         let line = Buffer.contents buf in
         let plain = String.concat "" (Array.to_list (Array.map fst row)) in
         let rec trim_end i =
           if i > 0 && plain.[i - 1] = ' ' then trim_end (i - 1) else i
         in
         if trim_end (String.length plain) = 0 then "" else line)

let vt_cursor vt = (vt.cx, vt.cy)

(* Key press -> bytes for the pty (EmbeddedTerminalRenderable
   handleKeyPress): text as-is, enter CR, ctrl letters control
   codes, alt/meta ESC prefix, arrows CSI, shift+tab CSI Z. *)
let key_to_bytes (event : Notty.Unescape.event) =
  let has mods m = List.mem m mods in
  match event with
  | `Key (`ASCII c, mods) ->
      if has mods `Ctrl then
        let code = Char.code (Char.uppercase_ascii c) - 64 in
        if code >= 0 && code < 32 then String.make 1 (Char.chr code) else ""
      else if has mods `Meta then "\027" ^ String.make 1 c
      else String.make 1 c
  | `Key (`Uchar u, mods) ->
      let buf = Buffer.create 4 in
      Buffer.add_utf_8_uchar buf u;
      let text = Buffer.contents buf in
      if has mods `Meta then "\027" ^ text else text
  | `Key (`Enter, _) -> "\r"
  | `Key (`Escape, _) -> "\027"
  | `Key (`Tab, mods) -> if has mods `Shift then "\027[Z" else "\t"
  | `Key (`Backspace, _) -> "\127"
  | `Key (`Arrow `Up, mods) ->
      if has mods `Meta then "\027[1;3A" else "\027[A"
  | `Key (`Arrow `Down, mods) ->
      if has mods `Meta then "\027[1;3B" else "\027[B"
  | `Key (`Arrow `Right, mods) ->
      if has mods `Meta then "\027[1;3C" else "\027[C"
  | `Key (`Arrow `Left, mods) ->
      if has mods `Meta then "\027[1;3D" else "\027[D"
  | `Key (`Home, _) -> "\027[H"
  | `Key (`End, _) -> "\027[F"
  | `Key (`Page `Up, _) -> "\027[5~"
  | `Key (`Page `Down, _) -> "\027[6~"
  | `Key (`Insert, _) -> "\027[2~"
  | `Key (`Delete, _) -> "\027[3~"
  | `Key (`Function n, _) ->
      if n >= 1 && n <= 4 then
        "\027O" ^ String.make 1 (Char.chr (Char.code 'P' + n - 1))
      else
        let code =
          match n with
          | 5 -> 15 | 6 -> 17 | 7 -> 18 | 8 -> 19 | 9 -> 20 | 10 -> 21
          | 11 -> 23 | 12 -> 24 | _ -> 0
        in
        if code = 0 then "" else Printf.sprintf "\027[%d~" code
  | _ -> ""

(* ---------- JS TUI plugin lifecycle (plugin/context.tsx) ----------
   activate: deactivate first, clear contributions, setup, on
   failure clear contributions and record setup failure; success
   marks active. deactivate: inactive first, run cleanups, clear
   contributions, status inactive. Serialized by caller queue. *)
type tui_plugin_registration = {
  plugin_id : string;
  plugin_active : bool;
  plugin_routes : string list;
  plugin_slots : string list;
  plugin_cleanups : int;
  plugin_setup_error : string option;
}

let tui_plugin_register id =
  {
    plugin_id = id;
    plugin_active = false;
    plugin_routes = [];
    plugin_slots = [];
    plugin_cleanups = 0;
    plugin_setup_error = None;
  }

let tui_plugin_clear_contributions reg =
  { reg with plugin_routes = []; plugin_slots = [] }

let tui_plugin_activate reg ~setup =
  let reg =
    tui_plugin_clear_contributions
      { reg with plugin_active = false; plugin_cleanups = 0 }
  in
  match setup () with
  | Ok (routes, slots, cleanups) ->
      ( {
          reg with
          plugin_active = true;
          plugin_routes = routes;
          plugin_slots = slots;
          plugin_cleanups = cleanups;
          plugin_setup_error = None;
        },
        true )
  | Error message ->
      ( {
          (tui_plugin_clear_contributions reg) with
          plugin_setup_error = Some message;
        },
        false )

let tui_plugin_deactivate reg ~cleanup =
  if not reg.plugin_active then (reg, false)
  else
    let reg = { reg with plugin_active = false; plugin_cleanups = 0 } in
    let result = cleanup () in
    ( tui_plugin_clear_contributions reg,
      match result with Ok () -> true | Error _ -> true )
