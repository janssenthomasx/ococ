(* TUI prompt input editing mirroring opencode's prompt textarea.
   Evidence (original source read as plain text only):
   - packages/tui/src/component/prompt/index.tsx: shell mode entry/exit,
     history previous/next cursor rules, submit/exit words, paste folding
     ([Pasted ~N lines] at >= 3 lines or > 150 chars), clear-prompt draft
     retention (>= 20 trimmed chars), external editor flow.
   - packages/tui/src/component/prompt/autocomplete.tsx: @ reference and
     / command completion, option ordering, select/complete/hide keys,
     empty messages.
   - packages/tui/src/prompt/history.tsx: MAX_HISTORY_ENTRIES = 50,
     consecutive-duplicate suppression, draft save/restore on move.
   - packages/tui/src/prompt/display.ts: mention/slash trigger rules.
   - packages/tui/src/prompt/content.ts: normalizePromptContent.
   - packages/tui/src/editor.ts: $VISUAL/$EDITOR, temp .md file, error
     wording.
   - packages/tui/src/config/keybind.ts: input and prompt bindings bindings.
   Pure state/step like Tui; terminal wiring is the caller's job. Cursor
   and ranges are byte offsets into the UTF-8 text; cursor movement
   and deletion are by grapheme cluster (the original measures editor
   cells/graphemes via OpenTUI), so combining marks, ZWJ emoji and
   flags move/delete as one unit. *)

type mode = Normal | Shell

type pasted = { text : string; label : string; start : int; stop : int }

type mention_kind = File | Agent | Skill | Reference

type mention = {
  kind : mention_kind;
  name : string;
  start : int;
  stop : int;
  text : string; (* "@name" as shown *)
}

(* Inline attachment chip (prompt/attachment.ts): [Image N]/[PDF N]
   virtual text in the composer, uri carried to submit files. *)
type file_chip = {
  uri : string;
  name : string option;
  path : string option;
  label : string;
  start : int;
  stop : int;
}

type history_entry = {
  text : string;
  mode : mode;
  pasted : pasted list;
  mentions : mention list;
  files : file_chip list;
}

let max_history_entries = 50
let draft_retention_min_chars = 20

(* --- autocomplete types (autocomplete.tsx AutocompleteOption) --- *)

type option_kind = OFile | OAgent | OSkill | OReference | OCommand

type completion_option = {
  display : string;
  value : string; (* inserted name/path, without @ or / *)
  description : string option;
  kind : option_kind;
  is_directory : bool;
  aliases : string list;
  queueable : bool; (* server commands *)
  takes_arguments : bool; (* slash commands with arguments *)
  command_id : string option; (* keymap command id (plugin slash) *)
}

let completion_option ?description ?(is_directory = false) ?(aliases = [])
    ?(queueable = false) ?(takes_arguments = false) ?command_id ~kind
    ~display value =
  {
    display;
    value;
    description;
    kind;
    is_directory;
    aliases;
    queueable;
    takes_arguments;
    command_id;
  }

type autocomplete_mode = Reference | Command

type autocomplete = {
  mode : autocomplete_mode;
  index : int; (* byte offset of the @ or / trigger *)
  query : string;
  options : completion_option list;
  selected : int;
}

type candidates = {
  files : completion_option list; (* already fuzzy-ranked by file search *)
  agents : completion_option list;
  skills : completion_option list;
  references : completion_option list;
  commands : completion_option list;
}

let no_candidates =
  { files = []; agents = []; skills = []; references = []; commands = [] }

(* Undo/redo snapshot: OpenTUI restores the deleted chip's extmark
   with its data (prompt/index.tsx syncExtmarksWithPromptParts), so
   a snapshot carries pasted/mention chips, not just text+cursor. *)
type snapshot = {
  snap_text : string;
  snap_cursor : int;
  snap_pasted : pasted list;
  snap_mentions : mention list;
  snap_files : file_chip list;
}

type state = {
  text : string;
  cursor : int;
  anchor : int option; (* selection anchor; cursor is the moving end *)
  mode : mode;
  width : int; (* textarea inner width, for visual-line movement *)
  paste_full : bool; (* config prompt.paste = "full" *)
  pasted : pasted list;
  mentions : mention list;
  files : file_chip list;
  history : history_entry list; (* chronological *)
  history_index : int; (* 0 = draft, negative = into history *)
  draft : history_entry option;
  undo : snapshot list;
  redo : snapshot list;
  autocomplete : autocomplete option;
  dismissed : string option; (* value at which autocomplete was dismissed *)
  goal_col : int option; (* remembered column for up/down *)
}

let create ?(width = 80) ?(paste_full = false) ?(history = []) () =
  {
    text = "";
    cursor = 0;
    anchor = None;
    mode = Normal;
    width = max 1 width;
    paste_full;
    pasted = [];
    mentions = [];
    files = [];
    history;
    history_index = 0;
    draft = None;
    undo = [];
    redo = [];
    autocomplete = None;
    dismissed = None;
    goal_col = None;
  }

let of_text ?width ?paste_full ?history text =
  let s = create ?width ?paste_full ?history () in
  { s with text; cursor = String.length text }

(* --- UTF-8 helpers --- *)

let cp_len s i =
  let c = Char.code s.[i] in
  if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4

let cp_at s i =
  let c = Char.code s.[i] in
  if c < 0x80 then c
  else if c < 0xE0 then ((c land 0x1F) lsl 6) lor (Char.code s.[i + 1] land 0x3F)
  else if c < 0xF0 then
    ((c land 0x0F) lsl 12)
    lor ((Char.code s.[i + 1] land 0x3F) lsl 6)
    lor (Char.code s.[i + 2] land 0x3F)
  else
    ((c land 0x07) lsl 18)
    lor ((Char.code s.[i + 1] land 0x3F) lsl 12)
    lor ((Char.code s.[i + 2] land 0x3F) lsl 6)
    lor (Char.code s.[i + 3] land 0x3F)

let next_cp s i = min (String.length s) (i + cp_len s i)

let prev_cp s i =
  let rec go j = if j <= 0 || Char.code s.[j] land 0xC0 <> 0x80 then j else go (j - 1) in
  go (i - 1)

(* Grapheme-cluster boundaries for cursor movement/deletion.
   Code-point steps landed inside combining sequences, ZWJ emoji
   and regional-indicator flags, so left/backspace split clusters
   (the 2.6.1 non-ASCII input crash class). *)
let prev_grapheme s i =
  let i = max 0 (min i (String.length s)) in
  if i = 0 then 0
  else
    let prefix = String.sub s 0 i in
    match List.rev (Tui_util.graphemes prefix) with
    | [] -> 0
    | last :: _ -> i - String.length last

let next_grapheme s i =
  let i = max 0 (min i (String.length s)) in
  if i >= String.length s then String.length s
  else
    match Tui_util.graphemes (String.sub s i (String.length s - i)) with
    | [] -> String.length s
    | first :: _ -> i + String.length first

let cp_count s =
  let rec go i acc = if i >= String.length s then acc else go (next_cp s i) (acc + 1) in
  go 0 0

(* JS String.length: UTF-16 code units. The original's paste-fold
   (> 150) and draft-retention (>= 20) thresholds measure this,
   so an astral character counts 2, not 1 code point. *)
let utf16_length s =
  let rec go i acc =
    if i >= String.length s then acc
    else go (next_cp s i) (acc + if cp_at s i >= 0x10000 then 2 else 1)
  in
  go 0 0

(* Display width approximation: wide CJK/fullwidth ranges count 2. *)
let cp_width cp =
  if cp = 0x09 then 1
  else if
    (cp >= 0x1100 && cp <= 0x115F)
    || (cp >= 0x2E80 && cp <= 0xA4CF)
    || (cp >= 0xAC00 && cp <= 0xD7A3)
    || (cp >= 0xF900 && cp <= 0xFAFF)
    || (cp >= 0xFE30 && cp <= 0xFE6F)
    || (cp >= 0xFF00 && cp <= 0xFF60)
    || (cp >= 0x20000 && cp <= 0x2FFFD)
  then 2
  else 1

let text_width_range s a b =
  let rec go i acc =
    if i >= b then acc else go (next_cp s i) (acc + cp_width (cp_at s i))
  in
  go a 0

let is_space_cp cp = cp = 0x20 || cp = 0x09 || cp = 0x0A || cp = 0x0D

let is_word_cp cp =
  (cp >= 0x30 && cp <= 0x39)
  || (cp >= 0x41 && cp <= 0x5A)
  || (cp >= 0x61 && cp <= 0x7A)
  || cp = 0x5F || cp >= 0x80

(* --- line geometry --- *)

let line_start s i =
  let rec go j = if j <= 0 || s.[j - 1] = '\n' then j else go (j - 1) in
  go i

let line_end s i =
  let rec go j = if j >= String.length s || s.[j] = '\n' then j else go (j + 1) in
  go i

(* Visual rows: the same soft wrap the renderer uses
   (Tui_util.wrap_rows: word wrap, hard-break long words), so
   up/down movement, rendering and cursor position agree. *)
let visual_rows state = Tui_util.wrap_rows state.width state.text

let visual_row_index state cursor =
  let row, _ = Tui_util.wrap_cursor state.width state.text cursor in
  row

let visual_row state cursor =
  let rows = visual_rows state in
  let index = visual_row_index state cursor in
  match List.nth_opt rows index with
  | Some row -> row
  | None -> (String.length state.text, String.length state.text)

let visual_col state cursor =
  let start, _ = visual_row state cursor in
  text_width_range state.text start cursor

let offset_at_visual_col state row_start row_end col =
  let s = state.text in
  let rec go i acc =
    if i >= row_end || acc >= col then i
    else
      let w = cp_width (cp_at s i) in
      if acc + w > col then i else go (next_cp s i) (acc + w)
  in
  go row_start 0

(* --- range bookkeeping for pasted/mention chips --- *)

(* An edit replacing [a,b) with [len] bytes: chips fully before stay, chips
   after shift, overlapping chips are dropped (their extmark text changed). *)
let adjust_range a b len (start, stop) =
  if stop <= a then Some (start, stop)
  else if start >= b then
    let shift = len - (b - a) in
    Some (start + shift, stop + shift)
  else None

let adjust_chips state a b len =
  let pasted =
    List.filter_map
      (fun (p : pasted) ->
        match adjust_range a b len (p.start, p.stop) with
        | Some (start, stop) -> Some { p with start; stop }
        | None -> None)
      state.pasted
  in
  let mentions =
    List.filter_map
      (fun (m : mention) ->
        match adjust_range a b len (m.start, m.stop) with
        | Some (start, stop) -> Some { m with start; stop }
        | None -> None)
      state.mentions
  in
  let files =
    List.filter_map
      (fun (f : file_chip) ->
        match adjust_range a b len (f.start, f.stop) with
        | Some (start, stop) -> Some { f with start; stop }
        | None -> None)
      state.files
  in
  (pasted, mentions, files)

(* --- core edit --- *)

let selection_range state =
  match state.anchor with
  | None -> None
  | Some anchor ->
      if anchor = state.cursor then None
      else Some (min anchor state.cursor, max anchor state.cursor)

let selected_text state =
  match selection_range state with
  | None -> ""
  | Some (a, b) -> String.sub state.text a (b - a)

let snapshot_of state =
  {
    snap_text = state.text;
    snap_cursor = state.cursor;
    snap_pasted = state.pasted;
    snap_mentions = state.mentions;
    snap_files = state.files;
  }

let replace state a b insert =
  let text =
    String.sub state.text 0 a ^ insert
    ^ String.sub state.text b (String.length state.text - b)
  in
  let pasted, mentions, files = adjust_chips state a b (String.length insert) in
  {
    state with
    text;
    cursor = a + String.length insert;
    anchor = None;
    pasted;
    mentions;
    files;
    undo = snapshot_of state :: state.undo;
    redo = [];
    goal_col = None;
  }

let insert_text state insert =
  match selection_range state with
  | Some (a, b) -> replace state a b insert
  | None -> replace state state.cursor state.cursor insert

let delete_range state a b = if a = b then state else replace state a b ""

(* --- word movement (input.word.forward/backward) --- *)

let word_forward s i =
  let n = String.length s in
  let rec skip_space j =
    if j < n && is_space_cp (cp_at s j) then skip_space (next_cp s j) else j
  in
  let rec skip_word j =
    if j < n && is_word_cp (cp_at s j) then skip_word (next_cp s j) else j
  in
  let rec skip_punct j =
    if j < n && (not (is_space_cp (cp_at s j))) && not (is_word_cp (cp_at s j))
    then skip_punct (next_cp s j)
    else j
  in
  let j = skip_space i in
  if j >= n then n else if is_word_cp (cp_at s j) then skip_word j else skip_punct j

let word_backward s i =
  let rec skip_space j =
    if j > 0 && is_space_cp (cp_at s (prev_cp s j)) then skip_space (prev_cp s j)
    else j
  in
  let rec skip_word j =
    if j > 0 && is_word_cp (cp_at s (prev_cp s j)) then skip_word (prev_cp s j)
    else j
  in
  let rec skip_punct j =
    if
      j > 0
      && (let cp = cp_at s (prev_cp s j) in
          (not (is_space_cp cp)) && not (is_word_cp cp))
    then skip_punct (prev_cp s j)
    else j
  in
  let j = skip_space i in
  if j <= 0 then 0
  else if is_word_cp (cp_at s (prev_cp s j)) then skip_word j
  else skip_punct j

(* --- history (prompt/history.tsx) --- *)

let append_history state (entry : history_entry) =
  let duplicate =
    match List.rev state.history with
    | last :: _ ->
        (* isDuplicateEntry: JSON.stringify of the whole entry *)
        last.text = entry.text && last.mode = entry.mode
        && last.pasted = entry.pasted && last.mentions = entry.mentions
        && last.files = entry.files
    | [] -> false
  in
  if duplicate then { state with history_index = 0; draft = None }
  else
    let history = state.history @ [ entry ] in
    let history =
      let excess = List.length history - max_history_entries in
      if excess > 0 then List.filteri (fun i _ -> i >= excess) history else history
    in
    { state with history; history_index = 0; draft = None }

(* usePromptHistory.move: index 0 is the live draft, -1 the newest entry.
   Moving while the shown entry was edited is refused. *)
let history_move state direction =
  let next = state.history_index + direction in
  if
    next < -List.length state.history || next > 0
    || state.history_index < -List.length state.history
  then None
  else if
    state.history_index < 0
    && state.text <> ""
    && (List.nth state.history
          (List.length state.history + state.history_index))
         .text
       <> state.text
  then None
  else
    let draft =
      if state.history_index = 0 then
        Some
          {
            text = state.text;
            mode = state.mode;
            pasted = state.pasted;
            mentions = state.mentions;
            files = state.files;
          }
      else state.draft
    in
    if next <> 0 then
      let entry =
        List.nth state.history (List.length state.history + next)
      in
      Some (entry, { state with history_index = next; draft })
    else
      match draft with
      | Some entry -> Some (entry, { state with history_index = 0; draft = None })
      | None -> None

let apply_history_entry state (entry : history_entry) cursor_at_end =
  {
    state with
    text = entry.text;
    mode = entry.mode;
    pasted = entry.pasted;
    mentions = entry.mentions;
    files = entry.files;
    cursor = (if cursor_at_end then String.length entry.text else 0);
    anchor = None;
    autocomplete = None;
    goal_col = None;
  }

(* prompt.history.previous: up first moves within the textarea; only at
   offset 0 does it recall history. On the first visual row but not offset
   0, up jumps to offset 0. *)
let history_previous state =
  if state.cursor <> 0 then
    let index = visual_row_index state state.cursor in
    if index = 0 then { state with cursor = 0; anchor = None }
    else
      let col =
        Option.value state.goal_col
          ~default:(visual_col state state.cursor)
      in
      let rs, re = List.nth (visual_rows state) (index - 1) in
      {
        state with
        cursor = offset_at_visual_col state rs re col;
        anchor = None;
        goal_col = Some col;
      }
  else
    match history_move state (-1) with
    | None -> state
    | Some (entry, state) -> apply_history_entry state entry false

let history_next state =
  let len = String.length state.text in
  if state.cursor <> len then
    let rows = visual_rows state in
    let index = visual_row_index state state.cursor in
    if index >= List.length rows - 1 then
      { state with cursor = len; anchor = None }
    else
      let col =
        Option.value state.goal_col
          ~default:(visual_col state state.cursor)
      in
      let rs, re = List.nth rows (index + 1) in
      {
        state with
        cursor = offset_at_visual_col state rs re col;
        anchor = None;
        goal_col = Some col;
      }
  else
    match history_move state 1 with
    | None -> state
    | Some (entry, state) -> apply_history_entry state entry true

(* --- paste (prompt/index.tsx pasteInputText) --- *)

let strip_ansi s =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i < n then
      if s.[i] = '\027' && i + 1 < n && s.[i + 1] = '[' then begin
        let rec skip j =
          if j < n && not (s.[j] >= '@' && s.[j] <= '~') then skip (j + 1)
          else j + 1
        in
        go (skip (i + 2))
      end
      else if
        s.[i] = '\027' && i + 1 < n
        && (s.[i + 1] = 'P' || s.[i + 1] = 'X' || s.[i + 1] = '^'
           || s.[i + 1] = '_')
      then begin
        (* DCS/SOS/PM/APC string sequences end at ST (ESC \\) *)
        let rec skip j =
          if j >= n then n
          else if s.[j] = '\027' && j + 1 < n && s.[j + 1] = '\\' then j + 2
          else skip (j + 1)
        in
        go (skip (i + 2))
      end
      else if s.[i] = '\027' && i + 1 < n && s.[i + 1] = ']' then begin
        let rec skip j =
          if j >= n then n
          else if s.[j] = '\007' then j + 1
          else if s.[j] = '\027' && j + 1 < n && s.[j + 1] = '\\' then j + 2
          else skip (j + 1)
        in
        go (skip (i + 2))
      end
      else if s.[i] = '\027' then begin
        (* nF/Fs escape sequences (e.g. ESC ( B charset, ESC =):
           intermediates 0x20-0x2F then a final 0x30-0x7E *)
        let rec skip j =
          if j < n && s.[j] >= ' ' && s.[j] <= '/' then skip (j + 1) else j
        in
        let j = skip (i + 1) in
        go (if j < n && s.[j] >= '0' && s.[j] <= '~' then j + 1 else j)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

let normalize_newlines s =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i < n then
      if s.[i] = '\r' then begin
        Buffer.add_char buf '\n';
        go (if i + 1 < n && s.[i + 1] = '\n' then i + 2 else i + 1)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

let count_lines s =
  let rec go i acc =
    if i >= String.length s then acc
    else go (i + 1) (if s.[i] = '\n' then acc + 1 else acc)
  in
  go 0 1

let paste state raw =
  let normalized = normalize_newlines (strip_ansi raw) in
  let content = String.trim normalized in
  let line_count = count_lines content in
  if (line_count >= 3 || utf16_length content > 150) && not state.paste_full then
    (* Pasting the same folded text again next to its chip expands it. *)
    let adjacent =
      List.find_opt
        (fun (p : pasted) ->
          (p.stop = state.cursor || p.stop + 1 = state.cursor)
          && p.text = content)
        state.pasted
    in
    match adjacent with
    | Some p ->
        let state = delete_range state p.start p.stop in
        let state = { state with cursor = p.start } in
        insert_text state p.text
    | None ->
        let label = Printf.sprintf "[Pasted ~%d lines]" line_count in
        let start =
          match selection_range state with Some (a, _) -> a | None -> state.cursor
        in
        let state = insert_text state (label ^ " ") in
        {
          state with
          pasted =
            state.pasted
            @ [ { text = content; label; start; stop = start + String.length label } ];
        }
  else insert_text state normalized

(* pasteAttachment: insert [Image N] label + space, chip carries uri *)
let insert_file_chip state ~uri ~name ~path ~label =
  let start =
    match selection_range state with Some (a, _) -> a | None -> state.cursor
  in
  let state = insert_text state (label ^ " ") in
  {
    state with
    files =
      state.files
      @ [ { uri; name; path; label; start; stop = start + String.length label } ];
  }

(* pasteText for SVG: folded chip with [SVG: name] label *)
let insert_pasted_chip state ~text ~label =
  let start =
    match selection_range state with Some (a, _) -> a | None -> state.cursor
  in
  let state = insert_text state (label ^ " ") in
  {
    state with
    pasted =
      state.pasted @ [ { text; label; start; stop = start + String.length label } ];
  }

(* expandTrackedPastedText: submission/editor text with chips expanded. *)
let expanded_text state =
  let ranges =
    List.sort (fun (a : pasted) (b : pasted) -> compare b.start a.start) state.pasted
  in
  List.fold_left
    (fun text (p : pasted) ->
      if p.stop <= String.length text && p.start >= 0 then
        String.sub text 0 p.start ^ p.text
        ^ String.sub text p.stop (String.length text - p.stop)
      else text)
    state.text ranges

(* --- autocomplete triggers (prompt/display.ts) --- *)

let is_ws_byte c = c = ' ' || c = '\t' || c = '\n' || c = '\r'

let mention_trigger text cursor =
  let before = String.sub text 0 cursor in
  let rec find i =
    if i < 0 then None
    else if before.[i] = '@' then Some i
    else find (i - 1)
  in
  match find (String.length before - 1) with
  | None -> None
  | Some index ->
      let query = String.sub before index (String.length before - index) in
      let before_ok = index = 0 || is_ws_byte before.[index - 1] in
      let has_ws =
        let rec go i = i < String.length query && (is_ws_byte query.[i] || go (i + 1)) in
        go 0
      in
      if before_ok && not has_ws then Some index else None

let slash_trigger text cursor =
  let before = String.sub text 0 cursor in
  let rec find i =
    if i < 0 then None
    else if before.[i] <> '/' then find (i - 1)
    else
      let query = String.sub before i (String.length before - i) in
      let before_ok = i = 0 || is_ws_byte before.[i - 1] in
      if not before_ok then find (i - 1)
      else
        let has_ws =
          let rec go j =
            j < String.length query && (is_ws_byte query.[j] || go (j + 1))
          in
          go 0
        in
        let inner_slash =
          String.length query > 1
          && (let rec go j =
                j < String.length query && (query.[j] = '/' || go (j + 1))
              in
              go 1)
        in
        if has_ws || inner_slash then None else Some i
  in
  find (String.length before - 1)

(* prompt/autocomplete.tsx: fuzzysort.go over value (trimEnd),
   description for slash commands only, and aliases joined with a
   space; threshold 0.5 for references, 0 for commands, limit 10;
   a prefix or alias match doubles the score. Frecency (file paths)
   is not carried by completion_option, so that factor is 1. *)
let fuzzy_score query target = Fuzzy.single_score query target

let trim_end s =
  let rec go i =
    if i > 0 && (s.[i - 1] = ' ' || s.[i - 1] = '\t') then go (i - 1) else i
  in
  String.sub s 0 (go (String.length s))

let starts_with prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let matched_alias query (opt : completion_option) =
  if starts_with ("/" ^ query) opt.display then None
  else
    match List.find_opt (fun alias -> alias = query) opt.aliases with
    | Some _ as found -> found
    | None -> List.find_opt (fun alias -> starts_with query alias) opt.aliases

let filter_options mode query options =
  if query = "" then options
  else begin
    let arr = Array.of_list options in
    let threshold = match mode with Reference -> 0.5 | Command -> 0.0 in
    let prefix = match mode with Reference -> "@" | Command -> "/" in
    (* autocomplete.tsx: search and target both strip a #line-range
       suffix; the target is value ?? display (non-file options carry
       no value, so "@agent" / "/command" with the prefix). *)
    let search = Tui_util.strip_file_line_range query in
    let target (opt : completion_option) =
      Tui_util.strip_file_line_range
        (trim_end
           (if starts_with prefix opt.display then opt.display else opt.value))
    in
    Fuzzy.go ~threshold ~limit:10
      ~keys:(fun (opt : completion_option) ->
        [
          Some (target opt);
          (match mode with Command -> opt.description | Reference -> None);
          Some (String.concat " " opt.aliases);
        ])
      ~score_fn:(fun _scores combined index ->
        let opt = arr.(index) in
        if
          starts_with (prefix ^ query) (target opt)
          || matched_alias query opt <> None
        then combined *. 2.0
        else combined)
      search options
    |> List.map (fun i -> arr.(i))
    |> List.map (fun (opt : completion_option) ->
           match matched_alias query opt with
           | None -> opt
           | Some alias ->
               let shown = "/" ^ alias in
               {
                 opt with
                 display =
                   shown
                   ^ String.make
                       (max 0
                          (String.length opt.display - String.length shown))
                       ' ';
               })
  end

(* reference-completion.ts mentionSearchBase: strip a complete
   #start(-end)? suffix and a bare trailing # while typing. *)
let mention_search_base query =
  let base = Tui_util.strip_file_line_range query in
  if String.length base > 1 && String.ends_with ~suffix:"#" base then
    String.sub base 0 (String.length base - 1)
  else base

(* File options come from file.find (limit 20, already fuzzy
   ranked); candidates carry the walked index, so rank here.
   Reference-directory entries (kind OReference in files) only
   surface inside their alias, never in the project listing. *)
let rank_files query files =
  let project =
    List.filter (fun (o : completion_option) -> o.kind <> OReference) files
  in
  let base = mention_search_base query in
  if base = "" then List.filteri (fun i _ -> i < 20) project
  else begin
    let arr = Array.of_list project in
    Fuzzy.go ~limit:20
      ~keys:(fun (opt : completion_option) -> [ Some opt.value ])
      ~score_fn:(fun _scores combined _index -> combined)
      base project
    |> List.map (fun i -> arr.(i))
  end

let with_line_range query options =
  match (Tui_util.parse_file_line_range query).line_range with
  | None -> options
  | Some (start_line, end_line) ->
      let suffix =
        Printf.sprintf "#%d%s" start_line
          (match end_line with
           | None -> "-"
           | Some e when e <> start_line -> Printf.sprintf "-%d" e
           | Some _ -> "")
      in
      List.map
        (fun (opt : completion_option) ->
          if opt.is_directory then opt
          else
            {
              opt with
              value = opt.value ^ suffix;
              display = opt.display ^ suffix;
            })
        options

let take n list = List.filteri (fun i _ -> i < n) list

(* Autocomplete.onInput: slash at offset 0 opens command completion, an @
   trigger opens reference completion; whitespace or moving before the
   trigger hides it. Options: reference = skills, references, agents
   (fuzzy) then files (pre-ranked), capped at 10; command = commands
   sorted by display. *)
let refresh_autocomplete state candidates =
  if state.dismissed = Some state.text then { state with autocomplete = None }
  else
    let state = { state with dismissed = None } in
    (* Autocomplete.onInput: while visible, only whitespace in the
       trigger..cursor span (or cursor at/before the trigger) hides
       it; the mode/index stay, so "@a@b" and "/a/b" keep completing
       instead of re-running trigger detection. Options recompute
       and selection resets (the options effect). Empty search is
       not capped at 10 (only the fuzzysort branch slices). *)
    let options_for mode query =
      match mode with
      | Command ->
          let commands =
            List.sort
              (fun (a : completion_option) (b : completion_option) ->
                String.compare a.display b.display)
              candidates.commands
          in
          if query = "" then commands
          else take 10 (filter_options Command query commands)
      | Reference -> (
          (* reference-completion.ts matchReferenceQuery: exact
             @alias lists only that reference; @alias/... lists
             direct entries inside it (leaf substring, limit 20). *)
          let base = mention_search_base query in
          let exact =
            List.find_opt
              (fun (o : completion_option) -> o.value = base)
              candidates.references
          in
          let nested =
            candidates.references
            |> List.filter (fun (o : completion_option) ->
                   starts_with (o.value ^ "/") base)
            |> List.sort (fun (a : completion_option) b ->
                   compare (String.length b.value) (String.length a.value))
            |> (function [] -> None | first :: _ -> Some first)
          in
          match (exact, nested) with
          | Some reference, _ -> [ reference ]
          | None, Some reference ->
              let subquery =
                String.sub base
                  (String.length reference.value + 1)
                  (String.length base - String.length reference.value - 1)
              in
              let dir, leaf =
                match String.rindex_opt subquery '/' with
                | None -> ("", subquery)
                | Some slash ->
                    ( String.sub subquery 0 slash,
                      String.sub subquery (slash + 1)
                        (String.length subquery - slash - 1) )
              in
              let leaf = String.lowercase_ascii leaf in
              candidates.files
              |> List.filter (fun (o : completion_option) ->
                     o.kind = OReference
                     && starts_with (reference.value ^ "/") o.value)
              |> List.filter (fun (o : completion_option) ->
                     let rest =
                       String.sub o.value
                         (String.length reference.value + 1)
                         (String.length o.value
                         - String.length reference.value - 1)
                     in
                     let rest =
                       if String.ends_with ~suffix:"/" rest then
                         String.sub rest 0 (String.length rest - 1)
                       else rest
                     in
                     let parent, name =
                       match String.rindex_opt rest '/' with
                       | None -> ("", rest)
                       | Some slash ->
                           ( String.sub rest 0 slash,
                             String.sub rest (slash + 1)
                               (String.length rest - slash - 1) )
                     in
                     parent = dir
                     && (leaf = ""
                         || String.lowercase_ascii name
                            |> fun lower ->
                            let rec contains i =
                              i + String.length leaf <= String.length lower
                              && (String.sub lower i (String.length leaf)
                                  = leaf
                                  || contains (i + 1))
                            in
                            contains 0))
              |> take 20 |> with_line_range query
          | None, None ->
              let non_file =
                candidates.skills @ candidates.references @ candidates.agents
              in
              let files = with_line_range query (rank_files query candidates.files) in
              if query = "" then non_file @ files
              else take 10 (filter_options Reference query non_file @ files))
    in
    let span_has_ws index =
      let span = String.sub state.text index (state.cursor - index) in
      let rec go i =
        i < String.length span && (is_ws_byte span.[i] || go (i + 1))
      in
      go 0
    in
    match state.autocomplete with
    | Some ac when state.cursor <= ac.index || span_has_ws ac.index ->
        { state with autocomplete = None }
    | Some ac ->
        let query =
          String.sub state.text (ac.index + 1) (state.cursor - ac.index - 1)
        in
        {
          state with
          autocomplete =
            Some
              {
                ac with
                query;
                options = options_for ac.mode query;
                selected = 0;
              };
        }
    | None ->
        if state.cursor = 0 then { state with autocomplete = None }
        else
          match slash_trigger state.text state.cursor with
          | Some 0 ->
              let query = String.sub state.text 1 (state.cursor - 1) in
              {
                state with
                autocomplete =
                  Some
                    {
                      mode = Command;
                      index = 0;
                      query;
                      options = options_for Command query;
                      selected = 0;
                    };
              }
          | _ -> (
              match mention_trigger state.text state.cursor with
              | None -> { state with autocomplete = None }
              | Some index ->
                  let query =
                    String.sub state.text (index + 1)
                      (state.cursor - index - 1)
                  in
                  {
                    state with
                    autocomplete =
                      Some
                        {
                          mode = Reference;
                          index;
                          query;
                          options = options_for Reference query;
                          selected = 0;
                        };
                  })

let autocomplete_empty_message = function
  | Command -> "No matching commands"
  | Reference -> "No matching files, agents, or references"

let autocomplete_move state direction =
  match state.autocomplete with
  | None -> state
  | Some ac ->
      let count = List.length ac.options in
      if count = 0 then state
      else
        let selected =
          ((ac.selected + direction) mod count + count) mod count
        in
        { state with autocomplete = Some { ac with selected } }

type action =
  | Continue
  | Submit of { text : string; mode : mode; files : file_chip list }
  | Run_command of string (* slash command without arguments *)
  | Open_editor of string (* expanded prompt text for the editor *)
  | Exit

let mention_kind_of_option = function
  | OFile -> File
  | OAgent -> Agent
  | OSkill -> Skill
  | OReference -> Reference
  | OCommand -> File

(* insertPart: replace trigger..cursor with @value, plus a trailing space
   unless one already follows; record the mention chip. *)
let select_reference state ac opt =
  (* insertPart: a skill already attached returns before inserting,
     so the typed "@query" stays and only the popup closes. Agents
     are pushed again (no dedup); a second chip for an attached
     file (references are file parts too) moves the first part's
     mention instead of adding one. *)
  if
    opt.kind = OSkill
    && List.exists
         (fun (m : mention) -> m.kind = Skill && m.name = opt.value)
         state.mentions
  then ({ state with autocomplete = None }, Continue)
  else
    let needs_space =
      state.cursor >= String.length state.text
      || state.text.[state.cursor] <> ' '
    in
    let shown = "@" ^ opt.value in
    let state =
      replace state ac.index state.cursor
        (shown ^ if needs_space then " " else "")
    in
    let mention =
      {
        kind = mention_kind_of_option opt.kind;
        name = opt.value;
        start = ac.index;
        stop = ac.index + String.length shown;
        text = shown;
      }
    in
    let mentions =
      if opt.kind = OFile || opt.kind = OReference then
        let moved = ref false in
        let mentions =
          List.map
            (fun (m : mention) ->
              if
                (not !moved)
                && (m.kind = File || m.kind = Reference)
                && m.name = opt.value
              then begin
                moved := true;
                mention
              end
              else m)
            state.mentions
        in
        if !moved then mentions else mentions @ [ mention ]
      else state.mentions @ [ mention ]
    in
    ({ state with mentions; autocomplete = None }, Continue)

(* insertSlash: delete from line start to cursor, insert "/name ". *)
let insert_slash state name =
  (* insertSlash deletes (0,0)..cursor, not just the line start *)
  let state = replace state 0 state.cursor ("/" ^ name ^ " ") in
  { state with autocomplete = None }

let autocomplete_select state =
  match state.autocomplete with
  | None -> (state, Continue)
  | Some ac -> (
      match
        (if ac.selected < 0 then None
         else List.nth_opt ac.options ac.selected)
      with
      | None -> (state, Continue)
      | Some opt -> (
          match ac.mode with
          | Reference -> select_reference state ac opt
          | Command ->
              if opt.queueable || opt.takes_arguments then
                (insert_slash state opt.value, Continue)
              else
                (* keymap slash command without arguments runs at once;
                   the typed /token is removed first (hide(true)) *)
                let state = delete_range state ac.index state.cursor in
                ({ state with autocomplete = None },
                 Run_command
                   (Option.value opt.command_id ~default:opt.value))))

(* prompt.autocomplete.complete (tab): directories expand in place. *)
let autocomplete_complete state =
  match state.autocomplete with
  | Some ac -> (
      match
        (if ac.selected < 0 then None
         else List.nth_opt ac.options ac.selected)
      with
      | Some opt when opt.is_directory && ac.mode = Reference ->
          let path =
            if String.ends_with ~suffix:"/" opt.value then opt.value
            else if String.ends_with ~suffix:"\\" opt.value then
              String.sub opt.value 0 (String.length opt.value - 1) ^ "/"
            else opt.value ^ "/"
          in
          let state = replace state ac.index state.cursor ("@" ^ path) in
          ({ state with autocomplete = Some { ac with selected = 0 } }, Continue)
      | _ -> autocomplete_select state)
  | None -> (state, Continue)

let autocomplete_hide state remove_token =
  match state.autocomplete with
  | None -> state
  | Some ac ->
      let state =
        if remove_token && ac.mode = Command then
          delete_range state ac.index state.cursor
        else state
      in
      { state with autocomplete = None; dismissed = Some state.text }

(* --- external editor (editor.ts + prompt/index.tsx prompt.editor) --- *)

let editor_command () =
  match Sys.getenv_opt "VISUAL" with
  | Some v when v <> "" -> Some v
  | _ -> (
      match Sys.getenv_opt "EDITOR" with
      | Some v when v <> "" -> Some v
      | _ -> None)

(* normalizePromptContent: a single trailing newline on single-line
   content is the editor's, not the prompt's. *)
let normalize_editor_content content =
  let strip suffix =
    if String.ends_with ~suffix content then
      let body =
        String.sub content 0 (String.length content - String.length suffix)
      in
      if String.contains body '\n' || String.contains body '\r' then content
      else body
    else content
  in
  if String.ends_with ~suffix:"\r\n" content then strip "\r\n"
  else if String.ends_with ~suffix:"\n" content then strip "\n"
  else content

(* After the editor: empty result keeps the prompt; otherwise text is the
   normalized content, pasted chips are gone (expanded before editing),
   mentions realign to their text, cursor at end. *)
let apply_editor_result state = function
  | None -> state
  | Some content ->
      if content = "" then state
      else
        let text = normalize_editor_content content in
        let search_from = ref 0 in
        let mentions =
          List.filter_map
            (fun (m : mention) ->
              let rec find i =
                if i + String.length m.text > String.length text then None
                else if String.sub text i (String.length m.text) = m.text then
                  Some i
                else find (i + 1)
              in
              match find !search_from with
              | None -> None
              | Some start ->
                  search_from := start + String.length m.text;
                  Some { m with start; stop = start + String.length m.text })
            state.mentions
        in
        {
          state with
          text;
          cursor = String.length text;
          anchor = None;
          pasted = [];
          mentions;
          autocomplete = None;
          undo = snapshot_of state :: state.undo;
          redo = [];
        }

(* openEditor: temp <millis>.md, editor split on spaces, inherit stdio,
   suspend/resume around it, exact error wording. *)
let open_editor ?cwd ?(suspend = fun () -> ()) ?(resume = fun () -> ()) value =
  match editor_command () with
  | None -> Error "Set $VISUAL or $EDITOR to open an external editor"
  | Some editor ->
      let file =
        Filename.concat (Filename.get_temp_dir_name ())
          (Printf.sprintf "%d.md" (int_of_float (Unix.gettimeofday () *. 1000.)))
      in
      let write () =
        let oc = open_out_bin file in
        output_string oc value;
        close_out oc
      in
      (try write ()
       with Sys_error message -> raise (Failure message));
      suspend ();
      let result =
        try
          let parts = String.split_on_char ' ' editor |> List.filter (fun p -> p <> "") in
          let argv = Array.of_list (parts @ [ file ]) in
          let pid =
            Unix.create_process_env argv.(0) argv (Unix.environment ())
              Unix.stdin Unix.stdout Unix.stderr
          in
          ignore cwd;
          match Unix.waitpid [] pid with
          | _, Unix.WEXITED 0 ->
              let ic = open_in_bin file in
              let content = really_input_string ic (in_channel_length ic) in
              close_in ic;
              if content = "" then Ok None else Ok (Some content)
          | _, Unix.WEXITED code ->
              Error (Printf.sprintf "Editor exited with code %d" code)
          | _, Unix.WSIGNALED signal ->
              Error (Printf.sprintf "Editor exited with signal %d" signal)
          | _, Unix.WSTOPPED signal ->
              Error (Printf.sprintf "Editor exited with signal %d" signal)
        with Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)
      in
      (try Sys.remove file with Sys_error _ -> ());
      resume ();
      result

(* --- submit / clear --- *)

let reset_composer state =
  {
    state with
    text = "";
    cursor = 0;
    anchor = None;
    pasted = [];
    mentions = [];
    files = [];
    history_index = 0;
    draft = None;
    autocomplete = None;
    goal_col = None;
  }

let submit state =
  if state.autocomplete <> None then (state, Continue)
  else
    let trimmed = String.trim state.text in
    if trimmed = "" then (state, Continue)
    else if trimmed = "exit" || trimmed = "quit" || trimmed = ":q" then
      (state, Exit)
    else
      let entry =
        {
          text = state.text;
          mode = state.mode;
          pasted = state.pasted;
          mentions = state.mentions;
          files = state.files;
        }
      in
      let text = expanded_text state in
      let state = append_history state entry in
      (* a submitted shell command returns to normal mode
         (submitInner setStore("mode", "normal")); resetComposer
         alone keeps the mode, as clearPrompt does *)
      ( { (reset_composer state) with mode = Normal },
        Submit { text; mode = entry.mode; files = entry.files } )

(* prompt.clear (ctrl+c): long drafts are kept in history first. *)
let clear_prompt state =
  (* clearPrompt: trimmed length (JS .length), pasted, files or
     agents retain the draft; a skill-only mention does not *)
  let keep =
    utf16_length (String.trim state.text) >= draft_retention_min_chars
    || state.pasted <> [] || state.files <> []
    || List.exists
         (fun (m : mention) -> m.kind = File || m.kind = Agent || m.kind = Reference)
         state.mentions
  in
  let state =
    if keep then
      append_history state
        {
          text = state.text;
          mode = state.mode;
          pasted = state.pasted;
          mentions = state.mentions;
          files = state.files;
        }
    else state
  in
  reset_composer state

(* --- key step (config/keybind.ts input and prompt bindings) --- *)

type key =
  | Char of string
  | Enter (* input.submit return *)
  | Newline (* input.newline shift+return/ctrl+return/alt+return/ctrl+j *)
  | Left (* left, ctrl+b *)
  | Right (* right, ctrl+f *)
  | Up (* prompt.history.previous / input.move.up *)
  | Down (* prompt.history.next / input.move.down *)
  | Select_left
  | Select_right
  | Select_up
  | Select_down
  | Line_home (* ctrl+a *)
  | Line_end (* ctrl+e *)
  | Select_line_home
  | Select_line_end
  | Visual_line_home (* alt+a *)
  | Visual_line_end (* alt+e *)
  | Select_visual_line_home (* alt+shift+a *)
  | Select_visual_line_end (* alt+shift+e *)
  | Buffer_home
  | Buffer_end
  | Select_buffer_home (* shift+home *)
  | Select_buffer_end (* shift+end *)
  | Select_all (* super+a *)
  | Word_forward (* alt+f, alt+right, ctrl+right *)
  | Word_backward (* alt+b, alt+left, ctrl+left *)
  | Select_word_forward
  | Select_word_backward
  | Backspace (* backspace, shift+backspace *)
  | Delete (* delete, shift+delete; ctrl+d only when text non-empty *)
  | Delete_line (* ctrl+shift+d *)
  | Delete_to_line_end (* ctrl+k *)
  | Delete_to_line_start (* ctrl+u *)
  | Delete_word_forward (* alt+d, alt+delete, ctrl+delete *)
  | Delete_word_backward (* ctrl+w, ctrl+backspace, alt+backspace *)
  | Undo (* ctrl+-, super+z *)
  | Redo (* ctrl+., super+shift+z *)
  | Tab (* prompt.autocomplete.complete *)
  | Ctrl_p (* prompt.autocomplete.prev *)
  | Ctrl_n (* prompt.autocomplete.next *)
  | Escape (* prompt.autocomplete.hide / exit shell mode *)
  | Ctrl_c (* prompt.clear; empty shell exits shell mode *)
  | Paste of string
  | Editor (* prompt.editor <leader>e, slash /editor *)
  | Other

let move_to state cursor select =
  let anchor =
    if select then
      Some (Option.value state.anchor ~default:state.cursor)
    else None
  in
  { state with cursor; anchor; goal_col = None }

let step state key =
  (* Autocomplete layer claims its keys first. *)
  match (state.autocomplete, key) with
  | Some _, (Up | Ctrl_p) -> (autocomplete_move state (-1), Continue)
  | Some _, (Down | Ctrl_n) -> (autocomplete_move state 1, Continue)
  | Some _, Escape -> (autocomplete_hide state false, Continue)
  | Some _, Enter -> autocomplete_select state
  | Some _, Tab -> autocomplete_complete state
  | Some _, Ctrl_c -> (autocomplete_hide state true, Continue)
  | _ -> (
      match key with
      | Char "!" when state.text = "" && state.cursor = 0 && state.mode = Normal ->
          ({ state with mode = Shell }, Continue)
      | Char text -> (insert_text state text, Continue)
      | Paste text -> (paste state text, Continue)
      | Enter -> submit state
      | Newline -> (insert_text state "\n", Continue)
      | Editor -> (state, Open_editor (expanded_text state))
      | Escape ->
          if state.mode = Shell then ({ state with mode = Normal }, Continue)
          else (state, Continue)
      | Ctrl_c ->
          if state.mode = Shell && state.text = "" then
            ({ state with mode = Normal }, Continue)
          else if state.text <> "" then (clear_prompt state, Continue)
          else (state, Continue)
      | Left -> (
          match selection_range state with
          | Some (a, _) -> (move_to state a false, Continue)
          | None ->
              (move_to state (if state.cursor > 0 then prev_grapheme state.text state.cursor else 0) false, Continue))
      | Right -> (
          match selection_range state with
          | Some (_, b) -> (move_to state b false, Continue)
          | None ->
              (move_to state
                 (if state.cursor < String.length state.text then
                    next_grapheme state.text state.cursor
                  else state.cursor)
                 false, Continue))
      | Select_left ->
          (move_to state (if state.cursor > 0 then prev_grapheme state.text state.cursor else 0) true, Continue)
      | Select_right ->
          (move_to state
             (if state.cursor < String.length state.text then
                next_grapheme state.text state.cursor
              else state.cursor)
             true, Continue)
      | Up -> (history_previous state, Continue)
      | Down -> (history_next state, Continue)
      | Select_up ->
          (* input.select.up is a textarea move only; history
             recall is prompt.history.previous (plain up) *)
          let index = visual_row_index state state.cursor in
          if index = 0 then (move_to state 0 true, Continue)
          else
            let col =
              Option.value state.goal_col
                ~default:(visual_col state state.cursor)
            in
            let rs, re = List.nth (visual_rows state) (index - 1) in
            let moved =
              move_to state (offset_at_visual_col state rs re col) true
            in
            ({ moved with goal_col = Some col }, Continue)
      | Select_down ->
          let rows = visual_rows state in
          let index = visual_row_index state state.cursor in
          if index >= List.length rows - 1 then
            (move_to state (String.length state.text) true, Continue)
          else
            let col =
              Option.value state.goal_col
                ~default:(visual_col state state.cursor)
            in
            let rs, re = List.nth rows (index + 1) in
            let moved =
              move_to state (offset_at_visual_col state rs re col) true
            in
            ({ moved with goal_col = Some col }, Continue)
      | Line_home -> (move_to state (line_start state.text state.cursor) false, Continue)
      | Line_end -> (move_to state (line_end state.text state.cursor) false, Continue)
      | Select_line_home ->
          (move_to state (line_start state.text state.cursor) true, Continue)
      | Select_line_end ->
          (move_to state (line_end state.text state.cursor) true, Continue)
      | Visual_line_home ->
          let start, _ = visual_row state state.cursor in
          (move_to state start false, Continue)
      | Visual_line_end ->
          let _, stop = visual_row state state.cursor in
          (move_to state stop false, Continue)
      | Select_visual_line_home ->
          let start, _ = visual_row state state.cursor in
          (move_to state start true, Continue)
      | Select_visual_line_end ->
          let _, stop = visual_row state state.cursor in
          (move_to state stop true, Continue)
      | Buffer_home -> (move_to state 0 false, Continue)
      | Buffer_end -> (move_to state (String.length state.text) false, Continue)
      | Select_buffer_home -> (move_to state 0 true, Continue)
      | Select_buffer_end ->
          (move_to state (String.length state.text) true, Continue)
      | Select_all ->
          ({ state with anchor = Some 0; cursor = String.length state.text }, Continue)
      | Word_forward ->
          (move_to state (word_forward state.text state.cursor) false, Continue)
      | Word_backward ->
          (move_to state (word_backward state.text state.cursor) false, Continue)
      | Select_word_forward ->
          (move_to state (word_forward state.text state.cursor) true, Continue)
      | Select_word_backward ->
          (move_to state (word_backward state.text state.cursor) true, Continue)
      | Backspace ->
          if state.mode = Shell && state.cursor = 0 && selection_range state = None
          then ({ state with mode = Normal }, Continue)
          else
            let state =
              match selection_range state with
              | Some (a, b) -> delete_range state a b
              | None ->
                  if state.cursor > 0 then
                    delete_range state (prev_grapheme state.text state.cursor) state.cursor
                  else state
            in
            (state, Continue)
      | Delete ->
          let state =
            match selection_range state with
            | Some (a, b) -> delete_range state a b
            | None ->
                if state.cursor < String.length state.text then
                  delete_range state state.cursor (next_grapheme state.text state.cursor)
                else state
          in
          (state, Continue)
      | Delete_line ->
          let a = line_start state.text state.cursor in
          let b = line_end state.text state.cursor in
          let b = if b < String.length state.text then b + 1 else b in
          let a = if b = String.length state.text && a > 0 then a - 1 else a in
          (delete_range state a b, Continue)
      | Delete_to_line_end ->
          (delete_range state state.cursor (line_end state.text state.cursor), Continue)
      | Delete_to_line_start ->
          (delete_range state (line_start state.text state.cursor) state.cursor, Continue)
      | Delete_word_forward ->
          (delete_range state state.cursor (word_forward state.text state.cursor), Continue)
      | Delete_word_backward ->
          (delete_range state (word_backward state.text state.cursor) state.cursor, Continue)
      | Undo -> (
          match state.undo with
          | [] -> (state, Continue)
          | snap :: undo ->
              ( {
                  state with
                  text = snap.snap_text;
                  cursor = snap.snap_cursor;
                  pasted = snap.snap_pasted;
                  mentions = snap.snap_mentions;
                  files = snap.snap_files;
                  anchor = None;
                  undo;
                  redo = snapshot_of state :: state.redo;
                  autocomplete = None;
                },
                Continue ))
      | Redo -> (
          match state.redo with
          | [] -> (state, Continue)
          | snap :: redo ->
              ( {
                  state with
                  text = snap.snap_text;
                  cursor = snap.snap_cursor;
                  pasted = snap.snap_pasted;
                  mentions = snap.snap_mentions;
                  files = snap.snap_files;
                  anchor = None;
                  redo;
                  undo = snapshot_of state :: state.undo;
                  autocomplete = None;
                },
                Continue ))
      | Tab | Ctrl_p | Ctrl_n | Other -> (state, Continue))

(* After a text-changing key the caller refreshes autocomplete with fresh
   candidates (Autocomplete.onInput); this is the combined convenience. *)
let step_with_candidates state candidates key =
  let state, action = step state key in
  let state =
    match key with
    | Char _ | Backspace | Delete | Delete_word_backward | Delete_word_forward
    | Delete_line | Delete_to_line_end | Delete_to_line_start | Newline
    | Paste _ ->
        refresh_autocomplete state candidates
    | _ -> state
  in
  (state, action)
