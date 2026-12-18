(* TUI message rendering mirroring opencode's session transcript.
   Evidence (original source read as plain text only):
   - routes/session/message-parts.tsx: ReasoningPart/TextPart/
     InlineToolRow (paddingLeft 3, INLINE_TOOL_ICON_WIDTH 2),
     reasoning header Thinking/Thought, [REDACTED] stripping.
   - routes/session/index.tsx: UserMessage (left SplitBorder "┃",
     background.raised.base, padding 1/2, skill/file chips),
     AssistantFooter (Titlecase agent, " · model", " · duration",
     " · interrupted", "Error: ..."), SessionSwitchMessageV2,
     SessionNoticeMessageV2, ToolPart dispatch and per-tool
     icon/pending/label wording, BlockTool, Shell/Write/Edit blocks.
   - component/spinner.tsx + spinner-frames.ts: braille frames,
     80ms interval, animations-off fallback "⋯".
   - component/patch-diff.tsx + Edit: unified/split (auto split
     when width > 120), hunk headers, diff theme tokens.
   - component/prompt/index.tsx: esc interrupt hint, armed state
     "again to interrupt" (second esc within 5s interrupts).
   - context/local.tsx: agent color = categorical scale step 400
     (new designs) by visible-agent index; context/thinking.ts
     reasoningSummary; util/duration.ts Locale.duration.
   Rendering is pure lines so it is testable without a terminal;
   [color:false] yields the plain visible text. *)

type thinking_mode = Show | Hide
type markdown_mode = Rendered | Source
type diff_view = Auto | Unified | Split
(* config diffs.wrap (config/index.tsx): "word" default, "none" truncates *)
type diff_wrap = Wrap_word | Wrap_none

(* component/spinner-frames.ts, verbatim; interval 80ms. *)
let spinner_frames =
  [ "⠋"; "⠙"; "⠹"; "⠸"; "⠼"; "⠴"; "⠦"; "⠧"; "⠇"; "⠏" ]

let spinner_interval_ms = 80

let spinner_frame frame =
  List.nth spinner_frames
    (((frame mod List.length spinner_frames) + List.length spinner_frames)
    mod List.length spinner_frames)

(* --- small helpers --- *)

(* Tail-recursive list ops for transcript-sized lists: a single
   2MB assistant text is ~34k rendered lines, and stdlib
   map_tail/concat_map/@ recurse per element -- on a 1MB stack
   (low-spec ulimit / thread stacks) that overflowed the TUI. *)
let map_tail = Tui_util.map_tail

let concat_map_tail f xs =
  let rec go acc = function
    | [] -> List.rev acc
    | x :: rest -> go (List.rev_append (f x) acc) rest
  in
  go [] xs

let concat_tail xss =
  let rec go acc = function
    | [] -> List.rev acc
    | xs :: rest -> go (List.rev_append xs acc) rest
  in
  go [] xss

let append_tail xs ys = List.rev_append (List.rev xs) ys

let filter_map_tail f xs =
  let rec go acc = function
    | [] -> List.rev acc
    | x :: rest -> (
        match f x with
        | Some y -> go (y :: acc) rest
        | None -> go acc rest)
  in
  go [] xs

let filteri_tail f xs =
  let rec go i acc = function
    | [] -> List.rev acc
    | x :: rest -> go (i + 1) (if f i x then x :: acc else acc) rest
  in
  go 0 [] xs

let mapi_tail f xs =
  let rec go i acc = function
    | [] -> List.rev acc
    | x :: rest -> go (i + 1) (f i x :: acc) rest
  in
  go 0 [] xs

let trim = String.trim

let starts_with prefix s =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let replace_all ~pattern ~with_ s =
  let n = String.length pattern in
  if n = 0 then s
  else
    let buf = Buffer.create (String.length s) in
    let rec go i =
      if i >= String.length s then ()
      else if i + n <= String.length s && String.sub s i n = pattern then begin
        Buffer.add_string buf with_;
        go (i + n)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    in
    go 0;
    Buffer.contents buf

(* util/locale.ts titlecase: /\b\w/g upper-cased. *)
let titlecase s =
  let buf = Bytes.of_string s in
  let word = ref false in
  for i = 0 to Bytes.length buf - 1 do
    let c = Bytes.get buf i in
    let is_word =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
      || (c >= '0' && c <= '9') || c = '_'
    in
    if is_word && not !word then Bytes.set buf i (Char.uppercase_ascii c);
    word := is_word
  done;
  Bytes.to_string buf

(* @opencode/util duration, verbatim thresholds/formats. *)
let duration_ms input =
  if input < 1000 then Printf.sprintf "%dms" input
  else if input < 60000 then Printf.sprintf "%.1fs" (float_of_int input /. 1000.)
  else if input < 3600000 then
    Printf.sprintf "%dm %ds" (input / 60000) (input mod 60000 / 1000)
  else if input < 86400000 then
    Printf.sprintf "%dh %dm" (input / 3600000) (input mod 3600000 / 60000)
  else Printf.sprintf "%dd %dh" (input / 86400000) (input mod 86400000 / 3600000)

(* util/session-turn.ts: duration from the prompt that started the
   turn to completion; tokensPerSecond over streamed windows with
   the hidden-reasoning and decode-rate guards. *)
let turn_input_index messages end_index legacy =
  let rec go index input =
    if index < 0 then input
    else
      match List.nth messages index with
      | Message.Idle _ -> input
      | Message.User _ | Message.Synthetic _ ->
          if legacy then index else go (index - 1) index
      | _ -> go (index - 1) input
  in
  go (end_index - 1) (-1)

let turn_legacy messages =
  not (List.exists (function Message.Idle _ -> true | _ -> false) messages)

let turn_duration messages (message : Message.t) =
  match message with
  | Message.Assistant { time_completed = Some completed; base; _ } ->
      let index =
        let rec find i = function
          | [] -> List.length messages
          | item :: rest ->
              if Message.id item = base.id then i else find (i + 1) rest
        in
        find 0 messages
      in
      let input_index =
        turn_input_index messages index (turn_legacy messages)
      in
      let start =
        if input_index >= 0 then
          Message.time_created (List.nth messages input_index)
        else base.time_created
      in
      let duration = Int64.to_int (Int64.sub completed start) in
      if duration > 0 then Some duration else None
  | _ -> None

let turn_tokens_per_second messages (message : Message.t) =
  let index =
    let rec find i = function
      | [] -> List.length messages
      | item :: rest ->
          if Message.id item = Message.id message then i
          else find (i + 1) rest
    in
    find 0 messages
  in
  let end_index = if index >= List.length messages then List.length messages else index + 1 in
  let start = turn_input_index messages end_index (turn_legacy messages) in
  let steps =
    messages
    |> filteri_tail (fun i _ -> i > start && i < end_index)
    |> filter_map_tail (function
         | Message.Assistant _ as step -> Some step
         | _ -> None)
  in
  let step_tokens = function
    | Message.Assistant { tokens = Some tokens; _ } ->
        tokens.Message.output +. tokens.Message.reasoning
    | _ -> 0.
  in
  let hidden_reasoning = function
    | Message.Assistant { tokens = Some tokens; content; _ }
      when tokens.Message.reasoning > 0. ->
        let streamed =
          List.fold_left
            (fun total part ->
              match part with
              | Message.Reasoning { text; _ } ->
                  total + String.length text
              | _ -> total)
            0 content
        in
        float_of_int streamed < tokens.Message.reasoning *. 0.5
    | _ -> false
  in
  let durations =
    filter_map_tail
      (function
        | Message.Assistant
            { base; time_first_token; time_streamed = Some streamed; _ }
          as step ->
            let request =
              max 0 (Int64.to_int (Int64.sub streamed base.time_created))
            in
            Some
              (match time_first_token with
               | None -> request
               | Some _ when hidden_reasoning step -> request
               | Some first ->
                   let decode =
                     max 0 (Int64.to_int (Int64.sub streamed first))
                   in
                   if step_tokens step > float_of_int decode /. 1000. *. 3000.
                   then request
                   else decode)
        | _ -> None)
      steps
  in
  if steps = [] || List.length durations <> List.length steps then None
  else
    let output =
      List.fold_left (fun total step -> total +. step_tokens step) 0. steps
    in
    let total = List.fold_left ( + ) 0 durations in
    if output <= 0. || total <= 0 then None
    else Some (output /. (float_of_int total /. 1000.))

(* One pass over history: id -> (duration, tokensPerSecond) for
   every assistant message, same SessionTurn semantics with
   incremental per-turn aggregates (long-session frame cost). *)
let turn_metrics_cache :
    (Message.t list * (string, int option * float option) Hashtbl.t) option
    ref =
  ref None

let turn_metrics_map_uncached messages =
  let map = Hashtbl.create 64 in
  let legacy = turn_legacy messages in
  let input_time = ref None in
  let output_sum = ref 0. in
  let duration_sum = ref 0 in
  let all_streamed = ref true in
  let step_count = ref 0 in
  let reset () =
    output_sum := 0.;
    duration_sum := 0;
    all_streamed := true;
    step_count := 0
  in
  List.iter
    (fun message ->
      match message with
      | Message.Idle _ ->
          if not legacy then begin
            input_time := None;
            reset ()
          end
      | Message.User _ | Message.Synthetic _ ->
          input_time := Some (Message.time_created message);
          reset ()
      | Message.Assistant
          {
            base;
            tokens;
            content;
            time_first_token;
            time_streamed;
            time_completed;
            _;
          } ->
          incr step_count;
          let step_tokens =
            match tokens with
            | Some tokens -> tokens.Message.output +. tokens.Message.reasoning
            | None -> 0.
          in
          output_sum := !output_sum +. step_tokens;
          (match time_streamed with
           | None -> all_streamed := false
           | Some streamed ->
               let request =
                 max 0 (Int64.to_int (Int64.sub streamed base.time_created))
               in
               let hidden =
                 match tokens with
                 | Some tokens when tokens.Message.reasoning > 0. ->
                     let streamed_chars =
                       List.fold_left
                         (fun total part ->
                           match part with
                           | Message.Reasoning { text; _ } ->
                               total + String.length text
                           | _ -> total)
                         0 content
                     in
                     float_of_int streamed_chars
                     < tokens.Message.reasoning *. 0.5
                 | _ -> false
               in
               let duration =
                 match time_first_token with
                 | None -> request
                 | Some _ when hidden -> request
                 | Some first ->
                     let decode =
                       max 0
                         (Int64.to_int (Int64.sub streamed first))
                     in
                     if
                       step_tokens
                       > float_of_int decode /. 1000. *. 3000.
                     then request
                     else decode
               in
               duration_sum := !duration_sum + duration);
          let duration =
            match time_completed with
            | Some completed ->
                let start =
                  Option.value !input_time ~default:base.time_created
                in
                let value = Int64.to_int (Int64.sub completed start) in
                if value > 0 then Some value else None
            | None -> None
          in
          let tps =
            if
              (not !all_streamed) || !output_sum <= 0.
              || !duration_sum <= 0
            then None
            else
              Some (!output_sum /. (float_of_int !duration_sum /. 1000.))
          in
          Hashtbl.replace map (Message.id message) (duration, tps)
      | _ -> ())
    messages;
  map

(* Small multi-entry cache: tab switches alternate between two
   histories, and a single-entry cache recomputed the whole
   metrics pass on every switch. Keyed by list identity plus a
   cheap shape (length, first/last id) so a reloaded equal
   history also hits; metrics only depend on ids/times/tokens,
   and a same-shape different history would need identical
   first/last ids, which session ids make impossible in
   practice. Bounded to 8 histories. *)
let turn_metrics_cache_multi :
    (string * (string, int option * float option) Hashtbl.t) list ref =
  ref []

let turn_metrics_map messages =
  match !turn_metrics_cache with
  | Some (cached, map) when cached == messages -> map
  | _ -> (
      let shape =
        match messages with
        | [] -> "0"
        | first :: _ ->
            let digest =
              List.fold_left
                (fun acc message ->
                  acc lxor Hashtbl.hash (Message.id message)
                  lxor Int64.to_int (Message.time_created message))
                0 messages
            in
            Printf.sprintf "%d|%s|%s|%d" (List.length messages)
              (Message.id first)
              (Message.id (List.hd (List.rev messages)))
              digest
      in
      match List.assoc_opt shape !turn_metrics_cache_multi with
      | Some map ->
          turn_metrics_cache := Some (messages, map);
          map
      | None ->
          let map = turn_metrics_map_uncached messages in
          turn_metrics_cache := Some (messages, map);
          turn_metrics_cache_multi :=
            (shape, map)
            :: (let rec take n = function
                  | [] -> []
                  | _ when n <= 0 -> []
                  | x :: rest -> x :: take (n - 1) rest
                in
                take 7 !turn_metrics_cache_multi);
          map)

let styled ~color theme = Tui_theme.style ~enabled:color ~fg:theme

(* Word-wrap plain text to [width] code points, preserving explicit
   newlines; over-long words are hard-split. *)
let wrap width text =
  let width = max 1 width in
  let split_long word =
    let rec go s acc =
      if Tui.text_width s <= width then List.rev (s :: acc)
      else
        let head = Tui.truncate width s in
        go
          (String.sub s (String.length head)
             (String.length s - String.length head))
          (head :: acc)
    in
    if word = "" then [ "" ] else go word []
  in
  String.split_on_char '\n' text
  |> concat_map_tail (fun line ->
         if line = "" then [ "" ]
         else
           let words = String.split_on_char ' ' line in
           (* incremental candidate width: re-measuring the whole
              candidate per word is O(n^2) on a long streaming
              paragraph *)
           let rec build current current_w acc = function
             | [] -> List.rev (current :: acc)
             | word :: rest ->
                 let word_w = Tui.text_width word in
                 let candidate_w =
                   if current = "" then word_w
                   else current_w + 1 + word_w
                 in
                 if candidate_w <= width then
                   build
                     (if current = "" then word
                      else current ^ " " ^ word)
                     candidate_w acc rest
                 else if word_w > width then
                   let chunks = split_long word in
                   let head = List.rev (List.tl (List.rev chunks)) in
                   let last = List.nth chunks (List.length chunks - 1) in
                   build last (Tui.text_width last)
                     (List.rev_append head (current :: acc))
                     rest
                 else build word word_w (current :: acc) rest
           in
           build "" 0 [] words
           |> List.filter (fun l -> l <> "" || line = ""))

let pad_to width visible rendered =
  rendered ^ String.make (max 0 (width - Tui.text_width visible)) ' '

(* context/local.tsx agent color: categorical[step 400] by index. *)
let agent_color theme index =
  let scales = theme.Tui_theme.categorical in
  let scale = List.nth scales (abs index mod List.length scales) in
  Tui_theme.hue_get scale 400

(* --- spinner / interrupt hint --- *)

let spinner_line ?(color = true) ?(theme = Tui_theme.default)
    ?(animations = true) ?(frame = 0) ?fg label =
  let fg = Option.value fg ~default:theme.Tui_theme.text_muted in
  let glyph = if animations then spinner_frame frame else "⋯" in
  let text = if label = "" then glyph else glyph ^ " " ^ label in
  styled ~color fg text

(* component/prompt/index.tsx InterruptHint: "esc interrupt",
   armed (first esc, 5s window) "esc again to interrupt". *)
(* ui/spinner.ts Knight Rider "blocks": width 8, bidirectional,
   holdStart 30, holdEnd 9, interval 40ms, trail 6, inactive
   \u{2b1d} / active \u{25a0}, agent color (prompt/index.tsx
   spinnerDef, marginLeft 1, gap 1 before esc interrupt) *)
let knight_rider_width = 8
let knight_rider_total_frames = 8 + 9 + 7 + 30

(* ui/spinner.ts getScannerState + calculateColorIndex +
   deriveTrailColors/deriveInactiveColor, with prompt/index.tsx
   inactiveFactor 0.6 and minAlpha 0.3: hold shifts the trail
   index by holdProgress (trail fades out), trail alpha is 1,
   0.9 with 1.15 bloom, then 0.65^(i-1); inactive alpha is
   0.6 * fadeFactor (hold: linear to minAlpha, movement: linear
   from minAlpha). Alpha composites over background.base. *)
let knight_rider_state frame =
  let f =
    ((frame mod knight_rider_total_frames) + knight_rider_total_frames)
    mod knight_rider_total_frames
  in
  if f < 8 then (f, true, false, 0, 0, f, 8)
  else if f < 17 then (7, true, true, f - 8, 9, 0, 0)
  else if f < 24 then (6 - (f - 17), false, false, 0, 0, f - 17, 7)
  else (0, false, true, f - 24, 30, 0, 0)

let knight_rider_position frame =
  let pos, forward, _, _, _, _, _ = knight_rider_state frame in
  (pos, forward)

let knight_rider_line ?(color = true) ?(theme = Tui_theme.default)
    ?(animations = true) ?(frame = 0) ?fg () =
  if not animations then styled ~color theme.Tui_theme.text_muted "[\u{22ef}]"
  else
    let fg = Option.value fg ~default:(agent_color theme 0) in
    let pos, forward, holding, hold_progress, hold_total, move_progress,
        move_total =
      knight_rider_state frame
    in
    let fade =
      if holding && hold_total > 0 then
        max 0.3 (1. -. (float_of_int hold_progress /. float_of_int hold_total *. 0.7))
      else if (not holding) && move_total > 0 then
        0.3
        +. (float_of_int move_progress
            /. float_of_int (max 1 (move_total - 1))
            *. 0.7)
      else 1.
    in
    let composite alpha brightness =
      let bright channel =
        min 255 (int_of_float (Float.round (float_of_int channel *. brightness)))
      in
      Tui_theme.tint theme.Tui_theme.background_base
        (Tui_theme.rgb (bright fg.r) (bright fg.g) (bright fg.b))
        alpha
    in
    List.init knight_rider_width (fun i ->
        let dist = if forward then pos - i else i - pos in
        let index = if holding then dist + hold_progress else dist in
        if index >= 0 && index < 6 then
          let alpha, brightness =
            if index = 0 then (1., 1.)
            else if index = 1 then (0.9, 1.15)
            else (Float.pow 0.65 (float_of_int (index - 1)), 1.)
          in
          styled ~color (composite alpha brightness) "\u{25a0}"
        else styled ~color (composite (0.6 *. fade) 1.) "\u{2b1d}")
    |> String.concat ""

let interrupt_hint ?(color = true) ?(theme = Tui_theme.default) ~armed () =
  let warning = theme.Tui_theme.text_feedback_warning.base in
  if armed then
    styled ~color warning "esc"
    ^ " " ^ styled ~color warning "again to interrupt"
  else
    styled ~color theme.Tui_theme.text_base "esc"
    ^ " " ^ styled ~color theme.Tui_theme.text_muted "interrupt"

(* --- markdown (basic styles, markdown theme tokens) --- *)

(* Inline spans: **strong**, *emphasis* / _emphasis_, `code`,
   [text](url). In rendered mode markers are concealed, as the
   original <markdown conceal> does; source mode keeps them. *)
let inline_markdown ~color ~theme ~mode ~base_fg text =
  let md = theme.Tui_theme.markdown in
  let render_span ?(italic = false) fg bold s =
    Tui_theme.style ~enabled:color ~fg ~bold ~italic s
  in
  let buf = Buffer.create (String.length text * 2) in
  let n = String.length text in
  let find_from pat start =
    let m = String.length pat in
    let rec matches i j =
      j >= m || (text.[i + j] = pat.[j] && matches i (j + 1))
    in
    let rec go i =
      if i + m > n then None
      else if matches i 0 then Some i
      else go (i + 1)
    in
    go start
  in
  let plain start stop =
    if stop > start then
      Buffer.add_string buf
        (render_span base_fg false (String.sub text start (stop - start)))
  in
  let rec go i =
    if i >= n then ()
    else if text.[i] = '*' && i + 1 < n && text.[i + 1] = '*' then
      match find_from "**" (i + 2) with
      | Some j when j > i + 2 ->
          let inner = String.sub text (i + 2) (j - i - 2) in
          Buffer.add_string buf
            (render_span md.strong true
               (match mode with Rendered -> inner | Source -> "**" ^ inner ^ "**"));
          go (j + 2)
      | _ ->
          plain i (i + 1);
          go (i + 1)
    else if text.[i] = '*' || text.[i] = '_' then
      let marker = String.make 1 text.[i] in
      match find_from marker (i + 1) with
      | Some j when j > i + 1 ->
          let inner = String.sub text (i + 1) (j - i - 1) in
          Buffer.add_string buf
            (render_span ~italic:true md.emphasis false
               (match mode with
                | Rendered -> inner
                | Source -> marker ^ inner ^ marker));
          go (j + 1)
      | _ ->
          plain i (i + 1);
          go (i + 1)
    else if text.[i] = '`' then
      match find_from "`" (i + 1) with
      | Some j when j > i + 1 ->
          let inner = String.sub text (i + 1) (j - i - 1) in
          Buffer.add_string buf
            (render_span md.code false
               (match mode with Rendered -> inner | Source -> "`" ^ inner ^ "`"));
          go (j + 1)
      | _ ->
          plain i (i + 1);
          go (i + 1)
    else if text.[i] = '[' then
      match (find_from "](" i, find_from ")" i) with
      | Some j, Some k when k > j + 2 ->
          let label = String.sub text (i + 1) (j - i - 1) in
          let url = String.sub text (j + 2) (k - j - 2) in
          (match mode with
           | Rendered ->
               Buffer.add_string buf (render_span md.link_text false label);
               Buffer.add_string buf
                 (render_span md.link false (" (" ^ url ^ ")"))
           | Source ->
               Buffer.add_string buf
                 (render_span md.link_text false ("[" ^ label ^ "]"));
               Buffer.add_string buf
                 (render_span md.link false ("(" ^ url ^ ")")));
          go (k + 1)
      | _ ->
          plain i (i + 1);
          go (i + 1)
    else begin
      (* consume a plain run up to the next marker *)
      let rec stop j =
        if j >= n then j
        else
          match text.[j] with
          | '*' | '_' | '`' | '[' -> j
          | _ -> stop (j + 1)
      in
      let j = max (i + 1) (stop i) in
      plain i j;
      go j
    end
  in
  go 0;
  Buffer.contents buf

(* Syntax highlight for fenced code (theme.syntax tokens; the
   original renders tree-sitter captures through the same token
   colors). Single-line tokenizer: comments, strings, numbers,
   keywords, function calls, capitalized types, operators and
   punctuation; plain identifiers keep markdown.code_block. *)
let syntax_keywords =
  [
    "let"; "in"; "fun"; "function"; "return"; "if"; "then"; "else";
    "match"; "with"; "module"; "type"; "const"; "var"; "class";
    "import"; "from"; "export"; "new"; "for"; "while"; "do"; "done";
    "begin"; "end"; "try"; "exception"; "raise"; "async"; "await";
    "yield"; "switch"; "case"; "break"; "continue"; "def"; "elif";
    "pass"; "lambda"; "fn"; "pub"; "struct"; "impl"; "enum"; "trait";
    "package"; "go"; "defer"; "select"; "interface"; "extends";
    "public"; "private"; "static"; "void"; "int"; "string"; "bool";
    "true"; "false"; "null"; "nil"; "None"; "Some"; "of"; "and"; "or";
    "not"; "when"; "val"; "rec"; "mutable"; "ref"; "open"; "include";
  ]

let syntax_line ~color ~theme line =
  let syn = theme.Tui_theme.syntax in
  let md = theme.Tui_theme.markdown in
  let buf = Buffer.create (String.length line * 2) in
  let emit fg text =
    if text <> "" then
      Buffer.add_string buf (Tui_theme.style ~enabled:color ~fg text)
  in
  let n = String.length line in
  let is_ident_start c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
  in
  let is_ident c = is_ident_start c || (c >= '0' && c <= '9') || c = '\''
  in
  let rec go i =
    if i < n then
      let c = line.[i] in
      if
        (c = '/' && i + 1 < n && line.[i + 1] = '/')
        || (c = '#' && (i = 0 || line.[i - 1] = ' '))
        || (c = '(' && i + 1 < n && line.[i + 1] = '*')
      then emit syn.comment (String.sub line i (n - i))
      else if c = '"' || c = '\'' || c = '`' then begin
        let rec stop j =
          if j >= n then n
          else if line.[j] = '\\' then stop (j + 2)
          else if line.[j] = c then j + 1
          else stop (j + 1)
        in
        let j = stop (i + 1) in
        emit syn.string_ (String.sub line i (j - i));
        go j
      end
      else if c >= '0' && c <= '9' then begin
        let rec stop j =
          if
            j < n
            && ((line.[j] >= '0' && line.[j] <= '9')
               || line.[j] = '.' || line.[j] = 'x' || line.[j] = 'X'
               || (line.[j] >= 'a' && line.[j] <= 'f')
               || (line.[j] >= 'A' && line.[j] <= 'F')
               || line.[j] = '_')
          then stop (j + 1)
          else j
        in
        let j = stop i in
        emit syn.number (String.sub line i (j - i));
        go j
      end
      else if is_ident_start c then begin
        let rec stop j =
          if j < n && is_ident line.[j] then stop (j + 1) else j
        in
        let j = stop i in
        let word = String.sub line i (j - i) in
        let fg =
          if List.mem word syntax_keywords then syn.keyword
          else if c >= 'A' && c <= 'Z' then syn.type_
          else if j < n && line.[j] = '(' then syn.function_
          else if j < n && line.[j] = ':' then syn.variable
          else md.code_block
        in
        emit fg word;
        go j
      end
      else if String.contains "+-*/%=<>!&|?:~^" c then begin
        emit syn.operator (String.make 1 c);
        go (i + 1)
      end
      else if String.contains "()[]{};,. " c then begin
        emit syn.punctuation (String.make 1 c);
        go (i + 1)
      end
      else begin
        emit md.code_block (String.make 1 c);
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

let heading_level line =
  let rec count i =
    if i < String.length line && line.[i] = '#' then count (i + 1) else i
  in
  let level = count 0 in
  if level >= 1 && level <= 6 && String.length line > level && line.[level] = ' '
  then Some (level, trim (String.sub line level (String.length line - level)))
  else None

let is_hr line =
  let t = trim line in
  t = "---" || t = "***" || t = "___"
  || (String.length t > 3
      && (starts_with "---" t || starts_with "***" t))

let list_item line =
  let t = line in
  let indent =
    let rec go i =
      if i < String.length t && t.[i] = ' ' then go (i + 1) else i
    in
    go 0
  in
  let rest = String.sub t indent (String.length t - indent) in
  if starts_with "- " rest || starts_with "* " rest || starts_with "+ " rest
  then Some (indent, `Bullet, String.sub rest 2 (String.length rest - 2))
  else
    let rec digits i =
      if i < String.length rest && rest.[i] >= '0' && rest.[i] <= '9' then
        digits (i + 1)
      else i
    in
    let d = digits 0 in
    if
      d > 0 && d + 1 < String.length rest
      && (rest.[d] = '.' || rest.[d] = ')') && rest.[d + 1] = ' '
    then
      Some
        ( indent,
          `Number (String.sub rest 0 (d + 1)),
          String.sub rest (d + 2) (String.length rest - d - 2) )
    else None

(* Block markdown: headings, blockquote, hr, lists, fenced code,
   paragraphs. [fg] overrides the base text color (reasoning body
   renders in text.muted). *)
(* Per-source-line render cache: block rendering is line-local
   apart from fence state, so a streaming reply reuses every
   completed line and only re-renders the growing tail line.
   Bounded: LRU eviction past 16384 entries / 8MB. *)
type markdown_line_entry = {
  ml_theme : Tui_theme.t;
  ml_lines : string list;
  ml_fence : bool;
}

(* Bounded caches evict least-recently-used first.
   Clearing the whole table past a bound (the old behavior)
   cliffs long sessions: once history exceeds the bound every
   frame misses everywhere and re-renders all markdown.
   Bounds are in BYTES as well as entries: entry-count caps
   alone let a few huge tool results pin hundreds of MB of
   rendered lines (memory red line: RSS must stay far under
   1G on low-spec machines). *)
type 'a cache_node = {
  cn_key : string;
  mutable cn_value : 'a;
  mutable cn_size : int;
  mutable cn_prev : 'a cache_node option;
  mutable cn_next : 'a cache_node option;
}

type 'a bounded_cache = {
  bc_table : (string, 'a cache_node) Hashtbl.t;
  mutable bc_head : 'a cache_node option; (* most recent *)
  mutable bc_tail : 'a cache_node option; (* eviction end *)
  bc_entry_cap : int;
  bc_byte_cap : int;
  bc_size_of : 'a -> int;
  mutable bc_bytes : int;
}

let lines_bytes lines =
  List.fold_left (fun acc line -> acc + String.length line + 32) 64 lines

let bounded_cache ~entry_cap ~byte_cap ~size_of =
  {
    bc_table = Hashtbl.create 256;
    bc_head = None;
    bc_tail = None;
    bc_entry_cap = entry_cap;
    bc_byte_cap = byte_cap;
    bc_size_of = size_of;
    bc_bytes = 0;
  }

let cache_unlink cache node =
  (match node.cn_prev with
   | Some prev -> prev.cn_next <- node.cn_next
   | None -> cache.bc_head <- node.cn_next);
  (match node.cn_next with
   | Some next -> next.cn_prev <- node.cn_prev
   | None -> cache.bc_tail <- node.cn_prev);
  node.cn_prev <- None;
  node.cn_next <- None

let cache_push_head cache node =
  node.cn_prev <- None;
  node.cn_next <- cache.bc_head;
  (match cache.bc_head with
   | Some head -> head.cn_prev <- Some node
   | None -> cache.bc_tail <- Some node);
  cache.bc_head <- Some node

(* LRU: a hit promotes to head, so the visible/recent transcript
   window survives eviction and only cold history re-renders.
   FIFO evicted whatever was rendered first -- exactly the lines
   a long session scrolls back to. *)
let cache_find cache key =
  match Hashtbl.find_opt cache.bc_table key with
  | None -> None
  | Some node ->
      if cache.bc_head != Some node then begin
        cache_unlink cache node;
        cache_push_head cache node
      end;
      Some node.cn_value

let cache_put cache key value =
  let size = cache.bc_size_of value + String.length key + 64 in
  (* A single huge entry (2MB assistant text renders to many MB
     of ANSI lines) must not flush the whole cache and then pin
     itself: skip caching past a quarter of the byte cap. It
     re-renders on demand; everything else stays cached. *)
  if size > cache.bc_byte_cap / 4 then begin
    match Hashtbl.find_opt cache.bc_table key with
    | Some node ->
        cache_unlink cache node;
        Hashtbl.remove cache.bc_table key;
        cache.bc_bytes <- cache.bc_bytes - node.cn_size
    | None -> ()
  end
  else begin
    (match Hashtbl.find_opt cache.bc_table key with
     | Some node ->
         cache.bc_bytes <- cache.bc_bytes - node.cn_size + size;
         node.cn_value <- value;
         node.cn_size <- size;
         if cache.bc_head != Some node then begin
           cache_unlink cache node;
           cache_push_head cache node
         end
     | None ->
         let node =
           {
             cn_key = key;
             cn_value = value;
             cn_size = size;
             cn_prev = None;
             cn_next = None;
           }
         in
         Hashtbl.replace cache.bc_table key node;
         cache_push_head cache node;
         cache.bc_bytes <- cache.bc_bytes + size);
    while
      (Hashtbl.length cache.bc_table > cache.bc_entry_cap
      || cache.bc_bytes > cache.bc_byte_cap)
      && cache.bc_tail <> None
    do
      match cache.bc_tail with
      | Some node ->
          cache_unlink cache node;
          Hashtbl.remove cache.bc_table node.cn_key;
          cache.bc_bytes <- cache.bc_bytes - node.cn_size
      | None -> ()
    done
  end

let cache_stats cache =
  (Hashtbl.length cache.bc_table, cache.bc_bytes, cache.bc_byte_cap)

let markdown_line_cache =
  bounded_cache ~entry_cap:16384 ~byte_cap:(8 * 1024 * 1024)
    ~size_of:(fun entry -> lines_bytes entry.ml_lines)

let markdown_lines ?(color = true) ?(theme = Tui_theme.default)
    ?(mode = Rendered) ?fg ~width text =
  let md = theme.Tui_theme.markdown in
  let base_fg = Option.value fg ~default:md.text in
  let width = max 1 width in
  let key_prefix =
    Printf.sprintf "%d|%b|%s|%s|" width color
      (match mode with Rendered -> "r" | Source -> "s")
      (match fg with
       | Some c -> Printf.sprintf "%d,%d,%d" c.Tui_theme.r c.g c.b
       | None -> "-")
  in
  let lines = String.split_on_char '\n' text in
  let rec go in_fence acc = function
    | [] -> List.rev acc
    | line :: rest ->
        let cache_key =
          key_prefix ^ (if in_fence then "1|" else "0|") ^ line
        in
        (match cache_find markdown_line_cache cache_key with
         | Some entry when entry.ml_theme == theme ->
             go entry.ml_fence (List.rev_append entry.ml_lines acc) rest
         | _ ->
             let before = List.length acc in
             ignore before;
             go_uncached in_fence acc line rest cache_key)
  and go_uncached in_fence acc line rest cache_key =
        let finish next_fence rendered =
          if String.length line <= 1024 then
            cache_put markdown_line_cache cache_key
            { ml_theme = theme; ml_lines = rendered; ml_fence = next_fence };
          go next_fence (List.rev_append rendered acc) rest
        in
        let t = trim line in
        if starts_with "```" t then
          (* fence line itself is concealed in rendered mode *)
          finish (not in_fence)
            (match mode with
             | Rendered -> []
             | Source -> [ styled ~color md.code line ])
        else if in_fence then
          finish in_fence
            [ syntax_line ~color ~theme (Tui.truncate width line) ]
        else if t = "" then finish false [ "" ]
        else
          match heading_level line with
          | Some (_, heading) ->
              let shown =
                match mode with Rendered -> heading | Source -> line
              in
              let wrapped = wrap width shown in
              finish false
                (map_tail
                   (fun l ->
                     Tui_theme.style ~enabled:color ~fg:md.heading
                       ~bold:true l)
                   wrapped)
          | None ->
              if is_hr line then
                finish false
                  [
                    styled ~color md.horizontal_rule
                      (String.concat ""
                         (List.init (min width 3) (fun _ -> "─")));
                  ]
              else if starts_with "> " t || t = ">" then
                let inner =
                  if t = ">" then ""
                  else String.sub t 2 (String.length t - 2)
                in
                let shown =
                  match mode with Rendered -> inner | Source -> t
                in
                let wrapped = wrap (max 1 (width - 2)) shown in
                finish false
                  (map_tail
                     (fun l ->
                       styled ~color md.block_quote "│ "
                       ^ inline_markdown ~color ~theme ~mode
                           ~base_fg:md.block_quote l)
                     wrapped)
              else
                match list_item line with
                | Some (indent, kind, item) ->
                    let marker, marker_fg =
                      match kind with
                      | `Bullet -> ("- ", md.list_item)
                      | `Number label -> (label ^ " ", md.list_enumeration)
                    in
                    let prefix = String.make indent ' ' in
                    let avail =
                      max 1 (width - indent - Tui.text_width marker)
                    in
                    let wrapped = wrap avail item in
                    let rendered =
                      mapi_tail
                        (fun i l ->
                          if i = 0 then
                            prefix ^ styled ~color marker_fg marker
                            ^ inline_markdown ~color ~theme ~mode ~base_fg l
                          else
                            prefix
                            ^ String.make (Tui.text_width marker) ' '
                            ^ inline_markdown ~color ~theme ~mode ~base_fg l)
                        wrapped
                    in
                    finish false rendered
                | None ->
                    let wrapped = wrap width line in
                    finish false
                      (map_tail
                         (inline_markdown ~color ~theme ~mode ~base_fg)
                         wrapped)
  in
  go false [] lines

(* --- diff (component/patch-diff.tsx, Edit view rules) --- *)

type diff_row =
  | Hunk of string
  | Added of int * string
  | Removed of int * string
  | Context of int * int * string
  | Meta of string

let parse_diff patch =
  let old_no = ref 0 and new_no = ref 0 in
  (* remaining old/new rows in the current hunk: a bare empty
     line inside a hunk is a blank context line (opentui counts
     it, util/diff splitRows), while the empty tail after the
     final newline is not a row *)
  let old_left = ref 0 and new_left = ref 0 in
  String.split_on_char '\n' patch
  |> filter_map_tail (fun line ->
         if starts_with "@@ " line || starts_with "@@-" line then begin
           (* @@ -a,b +c,d @@ (counts default to 1) *)
           let scan marker =
             match String.index_opt line marker with
             | None -> (0, 1)
             | Some i ->
                 let rec digits j acc =
                   if j < String.length line && line.[j] >= '0'
                      && line.[j] <= '9'
                   then digits (j + 1) ((acc * 10) + Char.code line.[j] - 48)
                   else (acc, j)
                 in
                 let start, j = digits (i + 1) 0 in
                 if j < String.length line && line.[j] = ',' then
                   (start, fst (digits (j + 1) 0))
                 else (start, 1)
           in
           let old_start, old_count = scan '-' in
           let new_start, new_count = scan '+' in
           old_no := old_start;
           new_no := new_start;
           old_left := old_count;
           new_left := new_count;
           Some (Hunk line)
         end
         else if
           (* file headers are not diff rows: DiffRenderable
              renders hunks only *)
           starts_with "+++ " line || starts_with "--- " line
           || starts_with "diff --git " line
           || starts_with "index " line
           || starts_with "new file" line
           || starts_with "deleted file" line
           || starts_with "old mode" line || starts_with "new mode" line
           || starts_with "similarity " line
           || starts_with "rename " line || starts_with "copy " line
           || starts_with "Binary files" line
           || starts_with "\\ " line
         then None
         else if starts_with "+" line then begin
           let row = Added (!new_no, String.sub line 1 (String.length line - 1)) in
           incr new_no;
           decr new_left;
           Some row
         end
         else if starts_with "-" line then begin
           let row =
             Removed (!old_no, String.sub line 1 (String.length line - 1))
           in
           incr old_no;
           decr old_left;
           Some row
         end
         else if line = "" && !old_left <= 0 && !new_left <= 0 then None
         else begin
           let text =
             if starts_with " " line then
               String.sub line 1 (String.length line - 1)
             else line
           in
           let row = Context (!old_no, !new_no, text) in
           incr old_no;
           incr new_no;
           decr old_left;
           decr new_left;
           Some row
         end)

let diff_lines ?(color = true) ?(theme = Tui_theme.default) ?(view = Auto)
    ?(wrap = Wrap_word) ~width patch =
  let d = theme.Tui_theme.diff in
  let view =
    match view with
    | Auto -> if width > 120 then Split else Unified
    | v -> v
  in
  let rows = parse_diff patch in
  let max_no =
    List.fold_left
      (fun acc row ->
        match row with
        | Added (n, _) | Removed (n, _) -> max acc n
        | Context (a, b, _) -> max acc (max a b)
        | Hunk _ | Meta _ -> acc)
      1 rows
  in
  let digits = String.length (string_of_int max_no) in
  let gutter no bg =
    let label =
      if no <= 0 then String.make digits ' '
      else Printf.sprintf "%*d" digits no
    in
    Tui_theme.style ~enabled:color ~fg:d.line_number_text ~bg
      (" " ^ label ^ " ")
  in
  (* wrapMode="word": break at spaces, hard-break over-long words,
     preserve leading indentation (wrap_rows ranges); "none" is
     the old single truncated row *)
  let segments avail text =
    if avail <= 0 then [ "" ]
    else
      match wrap with
      | Wrap_none -> [ Tui.truncate avail text ]
      | Wrap_word ->
          Tui_util.wrap_rows avail text
          |> map_tail (fun (start, stop) ->
                 let seg = String.sub text start (stop - start) in
                 (* break space stays at row end in wrap_rows; the
                    rendered row is padded anyway *)
                 let len = ref (String.length seg) in
                 while !len > 0 && seg.[!len - 1] = ' ' do
                   decr len
                 done;
                 if !len = String.length seg then seg
                 else String.sub seg 0 !len)
  in
  (* one logical row -> visual rows; wrapped continuations keep
     the row background with a blank gutter and blank sign *)
  let unified_rows row =
    let body no text fg bg sign sign_fg line_bg =
      let avail = max 0 (width - digits - 3) in
      segments avail text
      |> List.mapi (fun i visible ->
             let first = i = 0 in
             gutter (if first then no else 0) line_bg
             ^ Tui_theme.style ~enabled:color ~fg:sign_fg ~bg
                 (if first then sign else " ")
             ^ pad_to avail visible
                 (Tui_theme.style ~enabled:color ~fg ~bg visible))
    in
    match row with
    | Hunk header ->
        (* patch-diff: hunk header row on lineNumberBg, " " prefix;
           the first hunk header is part of the diff body. *)
        let visible = Tui.truncate width (" " ^ header) in
        [
          pad_to width visible
            (Tui_theme.style ~enabled:color ~fg:d.text_hunk_header
               ~bg:d.background_context visible);
        ]
    | Meta line -> [ styled ~color d.text_context (Tui.truncate width line) ]
    | Added (no, text) ->
        body no text d.text_added d.background_added "+"
          d.highlight_added d.line_number_background_added
    | Removed (no, text) ->
        body no text d.text_removed d.background_removed "-"
          d.highlight_removed d.line_number_background_removed
    | Context (_, no, text) ->
        body no text d.text_context d.background_context " "
          d.text_context d.background_context
  in
  match view with
  | Unified | Auto -> concat_map_tail unified_rows rows
  | Split ->
      (* Pair consecutive removed/added runs side by side. Each
         cell wraps independently; the pair is as tall as the
         taller cell, the shorter side blank below. *)
      let half = max 10 (width / 2) in
      let cell_rows sign text fg bg sign_fg no line_bg =
        let avail = max 0 (half - digits - 3) in
        segments avail text
        |> List.mapi (fun i visible ->
               let first = i = 0 in
               let shown_sign = if first then sign else " " in
               (* gutter (digits+2) + sign + avail = half exactly;
                  an outer pad_to half double-padded short cells *)
               gutter (if first then no else 0) line_bg
               ^ Tui_theme.style ~enabled:color ~fg:sign_fg ~bg
                   shown_sign
               ^ pad_to avail visible
                   (Tui_theme.style ~enabled:color ~fg ~bg visible))
      in
      let empty_cell =
        pad_to half (String.make half ' ')
          (Tui_theme.style ~enabled:color ~bg:d.background_context
             (String.make half ' '))
      in
      let join_cells left right =
        let count = max (List.length left) (List.length right) in
        List.init count (fun i ->
            Option.value (List.nth_opt left i) ~default:empty_cell
            ^ Option.value (List.nth_opt right i) ~default:empty_cell)
      in
      let context_cell no text =
        cell_rows " " text d.text_context d.background_context
          d.text_context no d.background_context
      in
      let rec go acc = function
        | [] -> List.rev acc
        | (Removed _ | Added _) :: _ as rows ->
            let rec take removed added = function
              | Removed (no, text) :: rest ->
                  take ((no, text) :: removed) added rest
              | Added (no, text) :: rest ->
                  take removed ((no, text) :: added) rest
              | rest -> (List.rev removed, List.rev added, rest)
            in
            let removed, added, rest = take [] [] rows in
            let count = max (List.length removed) (List.length added) in
            let paired =
              List.init count (fun i ->
                  let left =
                    match List.nth_opt removed i with
                    | Some (no, text) ->
                        cell_rows "-" text d.text_removed
                          d.background_removed d.highlight_removed no
                          d.line_number_background_removed
                    | None -> [ empty_cell ]
                  in
                  let right =
                    match List.nth_opt added i with
                    | Some (no, text) ->
                        cell_rows "+" text d.text_added d.background_added
                          d.highlight_added no
                          d.line_number_background_added
                    | None -> [ empty_cell ]
                  in
                  join_cells left right)
              |> concat_tail
            in
            go (List.rev_append paired acc) rest
        | Context (old_no, new_no, text) :: rest ->
            (* context appears in both columns, each with its
               own line number *)
            go
              (List.rev_append
                 (join_cells (context_cell old_no text)
                    (context_cell new_no text))
                 acc)
              rest
        | row :: rest -> go (List.rev_append (unified_rows row) acc) rest
      in
      go [] rows

(* --- message parts --- *)

let indent3 lines = map_tail (fun l -> "   " ^ l) lines

let text_part_lines ?(color = true) ?(theme = Tui_theme.default)
    ?(mode = Rendered) ~width text =
  let text = trim text in
  if text = "" then []
  else
    indent3
      (markdown_lines ~color ~theme ~mode ~width:(max 1 (width - 3)) text)

(* message-parts.tsx reasoningContent *)
let reasoning_content text = trim (replace_all ~pattern:"[REDACTED]" ~with_:"" text)

(* context/thinking.ts reasoningSummary *)
let reasoning_summary text =
  let content = trim text in
  if starts_with "**" content then
    match
      let rec find i =
        if i + 1 >= String.length content then None
        else if content.[i] = '*' && content.[i + 1] = '*' then Some i
        else if content.[i] = '\n' then None
        else find (i + 1)
      in
      find 2
    with
    | Some j when j > 2 ->
        let after = String.sub content (j + 2) (String.length content - j - 2) in
        if after = "" || starts_with "\n\n" after || starts_with "\r\n\r\n" after
        then
          ( Some (trim (String.sub content 2 (j - 2))),
            (* body is trimEnd only: leading indentation is markdown *)
            let body =
              if starts_with "\r\n\r\n" after then
                String.sub after 4 (String.length after - 4)
              else if starts_with "\n\n" after then
                String.sub after 2 (String.length after - 2)
              else after
            in
            let len = ref (String.length body) in
            while
              !len > 0
              && (body.[!len - 1] = ' ' || body.[!len - 1] = '\t'
                 || body.[!len - 1] = '\n' || body.[!len - 1] = '\r')
            do
              decr len
            done;
            String.sub body 0 !len )
        else (None, content)
    | _ -> (None, content)
  else (None, content)

let reasoning_part_lines ?(color = true) ?(theme = Tui_theme.default)
    ?(thinking = Show) ?(expanded = false) ?(markdown = Rendered)
    ?(animations = true) ?(frame = 0) ?message_completed ?message_created
    ~width (part : Message.assistant_content) =
  match part with
  | Message.Reasoning { text; time_created; time_completed; _ } ->
      let content = reasoning_content text in
      if content = "" then []
      else
        let done_ = time_completed <> None || message_completed <> None in
        let duration =
          let end_ =
            match time_completed with
            | Some _ as v -> v
            | None -> message_completed
          in
          let start =
            match time_created with
            | Some _ as v -> v
            | None -> message_created
          in
          match (end_, start) with
          | Some e, Some s -> Some (max 0 (Int64.to_int (Int64.sub e s)))
          | _ -> None
        in
        let title, _body = reasoning_summary content in
        let minimal = thinking = Hide in
        let open_ = (not minimal) || expanded in
        let warning = theme.Tui_theme.text_feedback_warning.base in
        (* open header fg is warning at 0.6 alpha *)
        let header_fg =
          if open_ then
            Tui_theme.tint theme.Tui_theme.background_base warning 0.6
          else warning
        in
        let header =
          if not done_ then
            spinner_line ~color ~theme ~animations ~frame ~fg:header_fg
              (match (minimal && not expanded, title) with
               | true, Some t -> "Thinking: " ^ t
               | _ -> "Thinking")
          else
            let toggle = if minimal then if open_ then "- " else "+ " else "" in
            let shown_title = if minimal && not expanded then title else None in
            let suffix =
              match (shown_title, duration) with
              | None, None -> ""
              | Some t, None -> ": " ^ t
              | None, Some d -> ": " ^ duration_ms d
              | Some t, Some d -> ": " ^ t ^ " · " ^ duration_ms d
            in
            styled ~color header_fg (toggle ^ "Thought" ^ suffix)
        in
        let border_fg =
          Tui_theme.decrease theme theme.Tui_theme.background_base 1
        in
        let header_line =
          if open_ then
            "   " ^ styled ~color border_fg "┃" ^ " " ^ header
          else "   " ^ header
        in
        if not open_ then [ header_line ]
        else
          let body_pad = if minimal then 3 else 1 in
          let body_width = max 1 (width - 3 - 1 - body_pad) in
          let body =
            markdown_lines ~color ~theme ~mode:markdown
              ~fg:theme.Tui_theme.text_muted ~width:body_width content
            |> map_tail (fun l ->
                   "   " ^ styled ~color border_fg "┃"
                   ^ String.make body_pad ' ' ^ l)
          in
          header_line :: "" :: body
  | _ -> []

(* routes/session/group-view.tsx reasoning group (thinkingMode hide,
   the config default): consecutive reasoning parts collapse to one
   InlineToolRow "+ Thought[: latest title][ · N steps][ · duration]";
   while streaming a spinner "Thinking[: title]". Click expands
   (expanded_reasoning). Empty-content parts are dropped, as
   reasoningContent-gated thoughts are. *)
let reasoning_group_lines ?(color = true) ?(theme = Tui_theme.default)
    ?(animations = true) ?(frame = 0) ?message_completed ?message_created
    ~width parts =
  ignore width;
  let thoughts =
    filter_map_tail
      (function
        | Message.Reasoning { text; time_created; time_completed; _ } ->
            let content = reasoning_content text in
            if content = "" then None
            else Some (content, time_created, time_completed)
        | _ -> None)
      parts
  in
  match thoughts with
  | [] -> []
  | _ ->
      let completed =
        message_completed <> None
        || List.for_all (fun (_, _, tc) -> tc <> None) thoughts
      in
      let latest_title =
        List.fold_left
          (fun acc (content, _, tc) ->
            match fst (reasoning_summary content) with
            | Some _ as title -> title
            | None ->
                if tc <> None || message_completed <> None then None
                else acc)
          None thoughts
      in
      let duration =
        List.fold_left
          (fun total (_, created, completed_at) ->
            match (created, completed_at) with
            | Some s, Some e ->
                total + max 0 (Int64.to_int (Int64.sub e s))
            | _ -> total)
          0 thoughts
      in
      ignore message_created;
      let warning = theme.Tui_theme.text_feedback_warning.base in
      if not completed then
        [
          "   "
          ^ spinner_line ~color ~theme ~animations ~frame
              ~fg:theme.Tui_theme.text_base
              (match latest_title with
               | Some title -> "Thinking: " ^ title
               | None -> "Thinking");
        ]
      else
        let fg = Tui_theme.tint theme.Tui_theme.background_base warning 0.6 in
        let label =
          "Thought"
          ^ (match latest_title with
             | Some title -> ": " ^ title
             | None -> "")
          ^ (if List.length thoughts > 1 then
               Printf.sprintf " · %d steps" (List.length thoughts)
             else "")
          ^ (if duration > 0 then " · " ^ duration_ms duration else "")
        in
        [ "   " ^ styled ~color fg ("+ " ^ label) ]

(* --- tool parts --- *)

let json_string fields key =
  match List.assoc_opt key fields with
  | Some (Message.String s) -> Some s
  | _ -> None

let json_number fields key =
  match List.assoc_opt key fields with
  | Some (Message.Int i) -> Some (float_of_int i)
  | Some (Message.Float f) -> Some f
  | _ -> None

let tool_input = function
  | Message.Streaming _ -> []
  | Message.Running { input; _ } -> input
  | Message.Completed { input; _ } -> input
  | Message.Error { input; _ } -> input

let tool_metadata = function
  | Message.Streaming _ -> []
  | Message.Running { metadata; _ } -> metadata
  | Message.Completed { metadata; _ } -> Option.value metadata ~default:[]
  | Message.Error { metadata; _ } -> Option.value metadata ~default:[]

let tool_output = function
  | Message.Streaming _ -> None
  | Message.Running _ -> Some ""
  | Message.Completed { content; _ } ->
      Some
        (content
        |> map_tail (function
             | Message.ToolText { text } -> text
             | Message.ToolFile { uri; name; _ } ->
                 Option.value name ~default:uri)
        |> String.concat "\n")
  | Message.Error { content; _ } ->
      Some
        (Option.value content ~default:[]
        |> map_tail (function
             | Message.ToolText { text } -> text
             | Message.ToolFile { uri; name; _ } ->
                 Option.value name ~default:uri)
        |> String.concat "\n")

(* util/tool-display.ts canonicalToolName + toolDisplay set *)
let canonical_tool_name = function
  | "bash" -> "shell"
  | "task" -> "subagent"
  | "apply_patch" -> "patch"
  | name -> name

let tool_display name =
  match canonical_tool_name name with
  | ("shell" | "glob" | "read" | "grep" | "webfetch" | "websearch" | "write"
    | "edit" | "subagent" | "execute" | "patch" | "todowrite" | "question"
    | "skill") as display ->
      display
  | _ -> "generic"

let denied_error message =
  contains message "QuestionRejectedError"
  || contains message "rejected permission"
  || contains message "specified a rule"
  || contains message "user dismissed"

let strikethrough ~color text =
  if color then "\027[9m" ^ text ^ Tui_theme.reset else text

(* InlineToolRow: paddingLeft 3, icon in a 2-cell column, pending
   spinner until complete/failed, expanded error indented by the
   icon width. *)
let inline_tool_row ?(color = true) ?(theme = Tui_theme.default)
    ?(animations = true) ?(frame = 0) ?(spinner = false) ?(failed = false)
    ?(denied = false) ?error ?(error_expanded = false) ~icon ~pending
    ~complete label =
  let muted = theme.Tui_theme.text_muted in
  let error_fg = theme.Tui_theme.text_feedback_error.base in
  let fg = if failed then error_fg else muted in
  let decorate text =
    let text = styled ~color fg text in
    if denied then strikethrough ~color text else text
  in
  let row =
    if spinner then
      "   "
      ^ spinner_line ~color ~theme ~animations ~frame ~fg label
    else if complete || failed then
      "   " ^ decorate icon ^ " " ^ decorate label
    else
      "   "
      ^ spinner_line ~color ~theme ~animations ~frame ~fg pending
  in
  match (failed, error_expanded, error) with
  | true, true, Some message ->
      row
      :: (String.split_on_char '\n' message
         |> map_tail (fun l -> "     " ^ styled ~color error_fg l))
  | _ -> [ row ]

(* BlockTool: left border, raised background, padding 1 vertical /
   2 horizontal, optional "# Title" or "label path" header. *)
let block_tool_lines ?(color = true) ?(theme = Tui_theme.default) ~width
    ?header ?(header_fg) body =
  let bg = theme.Tui_theme.background_raised_base in
  let inner = max 1 (width - 1 - 4) in
  let line visible rendered =
    styled ~color theme.Tui_theme.background_base "┃"
    ^ Tui_theme.style ~enabled:color ~bg
        ("  " ^ rendered
        ^ String.make (max 0 (inner - Tui.text_width visible)) ' ' ^ "  ")
  in
  let blank = line "" "" in
  let header_lines =
    match header with
    | None -> []
    | Some text ->
        let fg = Option.value header_fg ~default:theme.Tui_theme.text_muted in
        [ line (Tui.truncate inner text)
            (Tui_theme.style ~enabled:color ~fg ~bg (Tui.truncate inner text)) ]
  in
  let body_lines =
    map_tail
      (fun (visible, rendered) -> line visible rendered)
      body
  in
  blank :: append_tail header_lines (append_tail body_lines [ blank ])

let plain_body ~color ~theme ?fg lines =
  let fg = Option.value fg ~default:theme.Tui_theme.text_base in
  map_tail (fun l -> (l, styled ~color fg l)) lines

let collapse_output output max_lines =
  let lines = String.split_on_char '\n' output in
  if List.length lines <= max_lines then lines
  else
    let visible = filteri_tail (fun i _ -> i < max_lines) lines in
    mapi_tail
      (fun i l -> if i = max_lines - 1 then l ^ "…" else l)
      visible

let metadata_files metadata =
  match List.assoc_opt "files" metadata with
  | Some (Message.Array items) ->
      items
      |> filter_map_tail (function
           | Message.Object fields ->
               let patch = json_string fields "patch" in
               let path =
                 match json_string fields "relativePath" with
                 | Some _ as v -> v
                 | None -> json_string fields "path"
               in
               (match (patch, path) with
                | Some p, path -> Some (path, p)
                | None, _ -> None)
           | _ -> None)
  | _ -> []

let tool_part_lines ?(color = true) ?(theme = Tui_theme.default)
    ?(animations = true) ?(frame = 0) ?(error_expanded = false)
    ?(diff_view = Auto) ?(diff_wrap = Wrap_word) ~width
    (part : Message.assistant_content) =
  (* Edit view: config diffs.view, auto = split when the full
     session width > 120 (routes/session/index.tsx), not the
     diff pane width *)
  let diff_view =
    match diff_view with
    | Auto -> if width > 120 then Split else Unified
    | view -> view
  in
  match part with
  | Message.Tool { name; state; _ } ->
      let input = tool_input state in
      let metadata = tool_metadata state in
      let status = Message.tool_state_status state in
      let error_message =
        match state with
        | Message.Error { error; _ } -> Some error.message
        | _ -> None
      in
      let denied =
        match error_message with Some m -> denied_error m | None -> false
      in
      let failed = error_message <> None && not denied in
      let output = Option.value (tool_output state) ~default:"" in
      let row ~icon ~pending ~complete ?(spinner = false) label =
        inline_tool_row ~color ~theme ~animations ~frame ~spinner ~failed
          ~denied ?error:error_message ~error_expanded ~icon ~pending
          ~complete label
      in
      let str key = json_string input key in
      let opt = Option.value ~default:"" in
      (match tool_display name with
       | "shell" ->
           let command = str "command" in
           let workdir = str "workdir" in
           let running = status = "running" in
           let body =
             match command with
             | None ->
                 [
                   ( "Writing command…",
                     if running || status = "streaming" then
                       spinner_line ~color ~theme ~animations ~frame
                         ~fg:theme.Tui_theme.text_base "Writing command…"
                     else
                       styled ~color theme.Tui_theme.text_muted
                         "Writing command…" );
                 ]
             | Some command ->
                 let prefix =
                   match workdir with
                   | Some dir when dir <> "" && dir <> "." ->
                       "cd " ^ dir ^ " && "
                   | _ -> ""
                 in
                 let shown =
                   (if running then "" else "$ ") ^ prefix ^ command
                 in
                 let command_lines =
                   wrap (max 1 (width - 7)) shown
                   |> filteri_tail (fun i _ -> i < 2)
                   |> mapi_tail (fun i l ->
                          ( l,
                            if running && i = 0 then
                              spinner_line ~color ~theme ~animations ~frame
                                ~fg:theme.Tui_theme.text_base l
                            else styled ~color theme.Tui_theme.text_base l ))
                 in
                 let out = trim output in
                 let output_lines =
                   if out = "" then []
                   else
                     collapse_output out 10
                     |> plain_body ~color ~theme
                          ~fg:theme.Tui_theme.text_muted
                 in
                 append_tail command_lines output_lines
           in
           let body =
             match (failed, error_message) with
             | true, Some message ->
                 body
                 |> fun lines ->
                 append_tail lines
                   (plain_body ~color ~theme
                      ~fg:theme.Tui_theme.text_feedback_error.base
                      (String.split_on_char '\n' message))
             | _ -> body
           in
           block_tool_lines ~color ~theme ~width body
       | "read" ->
           let path = str "path" in
           let range =
             match (json_number input "offset", json_number input "limit") with
             | None, None -> ""
             | offset, limit ->
                 let start =
                   match offset with Some o when o <> 0. -> int_of_float o | _ -> 1
                 in
                 Printf.sprintf ":%d-%s" start
                   (match limit with
                    | Some l when l <> 0. ->
                        string_of_int (start + int_of_float l - 1)
                    | _ -> "")
           in
           row ~icon:"→" ~pending:"Reading file…" ~complete:(path <> None)
             ~spinner:(status = "running")
             ("Read " ^ opt path ^ range)
       | "glob" ->
           let pattern = str "pattern" in
           let count = json_number metadata "count" in
           row ~icon:"✱" ~pending:"Finding files…"
             ~complete:(pattern <> None)
             (Printf.sprintf "Glob \"%s\" %s%s" (opt pattern)
                (match str "path" with
                 | Some p -> "in " ^ p ^ " "
                 | None -> "")
                (match count with
                 | Some c ->
                     Printf.sprintf "(%d %s)" (int_of_float c)
                       (if c = 1. then "match" else "matches")
                 | None -> ""))
       | "grep" ->
           let pattern = str "pattern" in
           let matches = json_number metadata "matches" in
           row ~icon:"✱" ~pending:"Searching content…"
             ~complete:(pattern <> None)
             (Printf.sprintf "Grep \"%s\" %s%s" (opt pattern)
                (match str "path" with
                 | Some p -> "in " ^ p ^ " "
                 | None -> "")
                (match matches with
                 | Some c ->
                     Printf.sprintf "(%d %s)" (int_of_float c)
                       (if c = 1. then "match" else "matches")
                 | None -> ""))
       | "webfetch" ->
           row ~icon:"%" ~pending:"Fetching from the web…"
             ~complete:(str "url" <> None)
             ("WebFetch " ^ opt (str "url"))
       | "websearch" ->
           let provider = json_string metadata "provider" in
           row ~icon:"◈" ~pending:"Searching web…"
             ~complete:(str "query" <> None)
             (Printf.sprintf "%s \"%s\""
                (match provider with
                 | Some p -> "Web Search via " ^ p
                 | None -> "Web Search")
                (opt (str "query")))
       | "write" ->
           if status = "completed" then
             let code = opt (str "content") in
             let code_lines =
               String.split_on_char '\n' code
               |> mapi_tail (fun i l ->
                      let no = Printf.sprintf "%3d " (i + 1) in
                      ( no ^ l,
                        styled ~color theme.Tui_theme.text_muted no
                        ^ styled ~color theme.Tui_theme.text_base l ))
             in
             block_tool_lines ~color ~theme ~width
               ~header:("# Wrote " ^ opt (str "path"))
               code_lines
           else
             row ~icon:"←" ~pending:"Preparing write…"
               ~complete:(str "path" <> None)
               ("Write " ^ opt (str "path"))
       | "edit" -> (
           match metadata_files metadata with
           | (path, patch) :: _ ->
               let shown_path =
                 match path with Some p -> p | None -> opt (str "path")
               in
               let diff =
                 diff_lines ~color ~theme ~view:diff_view ~wrap:diff_wrap
                   ~width:(max 1 (width - 7)) patch
                 |> map_tail (fun l -> ("", l))
               in
               (* visible width already accounted inside diff_lines *)
               let diff =
                 map_tail
                   (fun (_, l) ->
                     ( String.make (min (width - 5) (width - 5)) ' ', l ))
                   diff
               in
               block_tool_lines ~color ~theme ~width
                 ~header:("← Edit " ^ shown_path)
                 diff
           | [] ->
               let header =
                 match str "path" with
                 | Some p -> "← Edit " ^ p
                 | None -> "# Preparing edit…"
               in
               block_tool_lines ~color ~theme ~width ~header [])
       | "patch" -> (
           match metadata_files metadata with
           | [] ->
               let header =
                 if status = "error" then "# Patch failed" else "Patching"
               in
               block_tool_lines ~color ~theme ~width ~header
                 ~header_fg:
                   (if status = "error" then
                      theme.Tui_theme.text_feedback_error.base
                    else theme.Tui_theme.text_muted)
                 []
           | files ->
               files
               |> concat_map_tail (fun (path, patch) ->
                      let diff =
                        diff_lines ~color ~theme ~view:diff_view ~wrap:diff_wrap
                          ~width:(max 1 (width - 7)) patch
                        |> map_tail (fun l ->
                               (String.make (max 0 (width - 5)) ' ', l))
                      in
                      block_tool_lines ~color ~theme ~width
                        ~header:("← Patched " ^ opt path)
                        diff))
       | "subagent" ->
           let description = str "description" in
           let continuation = str "sessionID" <> None in
           let running = status = "running" in
           let icon =
             if running then "│"
             else if continuation then "↳"
             else if status = "completed" then "✓"
             else "│"
           in
           let agent =
             match str "agent" with
             | Some _ as v -> v
             | None -> str "subagent_type"
           in
           row ~icon ~pending:"Delegating…" ~complete:(description <> None)
             ~spinner:running
             (Printf.sprintf "%s — %s"
                (if continuation then "Continue subagent"
                 else titlecase (Option.value agent ~default:"General")
                      ^ " Subagent")
                (Option.value description ~default:"Subagent"))
       | "execute" ->
           (* Execute: the row, one summary row per inner call from
              metadata.toolCalls, then one block per change in
              metadata.files (live from progress while running,
              final from the settled metadata). *)
           let has_error =
             failed
             || List.assoc_opt "error" metadata = Some (Message.Bool true)
           in
           let icon =
             if has_error then "✗"
             else if status = "completed" then "✓"
             else "│"
           in
           let calls =
             match List.assoc_opt "toolCalls" metadata with
             | Some (Message.Array items) ->
                 filter_map_tail
                   (function
                     | Message.Object fields -> (
                         match
                           ( json_string fields "tool",
                             json_string fields "status" )
                         with
                         | Some tool,
                           Some
                             (("running" | "completed" | "error"
                              | "interrupted") as call_status) ->
                             let args =
                               match List.assoc_opt "input" fields with
                               | Some (Message.Object input) ->
                                   input
                                   |> filter_map_tail
                                        (fun (key, value) ->
                                          match value with
                                          | Message.String v ->
                                              Some (key ^ "=" ^ v)
                                          | Message.Int i ->
                                              Some
                                                (key ^ "="
                                                ^ string_of_int i)
                                          | Message.Float f ->
                                              Some
                                                (key ^ "="
                                                ^ string_of_float f)
                                          | Message.Bool b ->
                                              Some
                                                (key ^ "="
                                                ^ string_of_bool b)
                                          | _ -> None)
                               | _ -> []
                             in
                             Some
                               ( tool
                                 ^ (if args = [] then ""
                                    else
                                      " ["
                                      ^ String.concat ", " args
                                      ^ "]")
                                 |> replace_all ~pattern:"\n"
                                      ~with_:" ",
                                 call_status )
                         | _ -> None)
                     | _ -> None)
                   items
             | _ -> []
           in
           let call_rows =
             map_tail
               (fun (summary, call_status) ->
                 let fg =
                   if call_status = "error" then
                     theme.Tui_theme.text_feedback_error.base
                   else theme.Tui_theme.text_muted
                 in
                 "   "
                 ^ styled ~color fg
                     ((if call_status = "error" then "✗" else "›")
                     ^ " "
                     ^ Tui.truncate (max 1 (width - 5)) summary))
               calls
           in
           let changes =
             match List.assoc_opt "files" metadata with
             | Some (Message.Array items) ->
                 filter_map_tail
                   (function
                     | Message.Object fields -> (
                         match
                           ( json_string fields "file",
                             json_string fields "status" )
                         with
                         | Some file,
                           Some (("added" | "deleted" | "modified") as st) ->
                             Some
                               ( file,
                                 st,
                                 Option.value
                                   (json_string fields "patch")
                                   ~default:"",
                                 json_number fields "additions",
                                 json_number fields "deletions" )
                         | _ -> None)
                     | _ -> None)
                   items
             | _ -> []
           in
           let file_blocks =
             changes
             |> concat_map_tail (fun (file, st, patch, additions, deletions) ->
                    let label =
                      match st with
                      | "added" -> "# Created"
                      | "deleted" -> "# Deleted"
                      | _ -> "← Patched"
                    in
                    let body =
                      if st <> "deleted" && contains patch "@@" then
                        diff_lines ~color ~theme ~view:diff_view ~wrap:diff_wrap
                          ~width:(max 1 (width - 7)) patch
                        |> map_tail (fun l ->
                               (String.make (max 0 (width - 5)) ' ', l))
                      else
                        let additions =
                          Option.value additions ~default:0.
                        in
                        let deletions =
                          Option.value deletions ~default:0.
                        in
                        if additions = 0. && deletions = 0. then []
                        else
                          let counts =
                            (if additions > 0. then
                               Printf.sprintf "+%d" (int_of_float additions)
                             else "")
                            ^ (if additions > 0. && deletions > 0. then " "
                               else "")
                            ^ (if deletions > 0. then
                                 Printf.sprintf "-%d"
                                   (int_of_float deletions)
                               else "")
                            ^ if additions +. deletions = 1. then " line"
                              else " lines"
                          in
                          plain_body ~color ~theme [ counts ]
                    in
                    "" :: block_tool_lines ~color ~theme ~width
                            ~header:(label ^ " " ^ file) body)
           in
           row ~icon ~pending:"execute" ~complete:true
             ~spinner:(status = "streaming" || status = "running")
             "execute"
           |> fun rows -> append_tail rows (append_tail call_rows file_blocks)
       | "todowrite" -> (
           let todos =
             match List.assoc_opt "todos" input with
             | Some (Message.Array items) ->
                 items
                 |> filter_map_tail (function
                      | Message.Object fields ->
                          (match json_string fields "content" with
                           | Some content ->
                               Some
                                 ( content,
                                   Option.value
                                     (json_string fields "status")
                                     ~default:"pending" )
                           | None -> None)
                      | _ -> None)
             | _ -> []
           in
           if status = "completed" && todos <> [] then
             (* util/todo.ts todoMarker *)
             let marker = function
               | "completed" -> "[✓]"
               | "in_progress" -> "[•]"
               | "cancelled" -> "[-]"
               | _ -> "[ ]"
             in
             block_tool_lines ~color ~theme ~width ~header:"# Todos"
               (todos
               |> map_tail (fun (content, todo_status) ->
                      let fg =
                        match todo_status with
                        | "in_progress" ->
                            theme.Tui_theme.text_feedback_warning.base
                        | "cancelled" -> theme.Tui_theme.text_faint
                        | _ -> theme.Tui_theme.text_muted
                      in
                      let label = marker todo_status ^ " " ^ content in
                      ( label,
                        let rendered = styled ~color fg label in
                        if todo_status = "cancelled" then
                          strikethrough ~color rendered
                        else rendered )))
           else
             row ~icon:"⚙" ~pending:"Updating todos…"
               ~complete:(status = "completed" || status = "error")
               (if status = "error" then "Todo update failed"
                else "Cleared todos"))
       | "question" ->
           let count =
             match List.assoc_opt "questions" input with
             | Some (Message.Array items) -> List.length items
             | _ -> 0
           in
           row ~icon:"→" ~pending:"Asking questions…"
             ~complete:(count > 0)
             (Printf.sprintf "Asked %d question%s" count
                (if count <> 1 then "s" else ""))
       | "skill" ->
           let name =
             match json_string metadata "name" with
             | Some _ as v -> v
             | None -> str "id"
           in
           row ~icon:"→" ~pending:"Loading skill…" ~complete:(name <> None)
             (Printf.sprintf "Skill \"%s\"" (opt name))
       | _ ->
           (* GenericTool: summary tool [k=v, ...], pending is the
              tool name, spinner while streaming/running. *)
           let args =
             input
             |> filter_map_tail (fun (key, value) ->
                    match value with
                    | Message.String s -> Some (key ^ "=" ^ s)
                    | Message.Int i -> Some (key ^ "=" ^ string_of_int i)
                    | Message.Float f ->
                        Some
                          (key ^ "="
                          ^ (if f = Float.round f then
                               string_of_int (int_of_float f)
                             else string_of_float f))
                    | Message.Bool b -> Some (key ^ "=" ^ string_of_bool b)
                    | _ -> None)
           in
           let summary =
             name
             ^ (if args = [] then ""
                else " [" ^ String.concat ", " args ^ "]")
           in
           let summary =
             replace_all ~pattern:"\n" ~with_:" " summary
           in
           row
             ~icon:(if status = "error" then "✗" else "✓")
             ~pending:name ~complete:(status = "completed")
             ~spinner:(status = "streaming" || status = "running")
             summary)
  | _ -> []

(* --- whole messages --- *)

let chip ~color ~theme ~label ~value =
  let accent =
    Tui_theme.hue_get theme.Tui_theme.hue.accent
      (match theme.Tui_theme.mode with Tui_theme.Light -> 300 | Dark -> 200)
  in
  Tui_theme.style ~enabled:color ~fg:theme.Tui_theme.background_raised_base
    ~bg:accent ~bold:true (" " ^ label ^ " ")
  ^ Tui_theme.style ~enabled:color ~fg:theme.Tui_theme.text_muted
      ~bg:
        (Tui_theme.decrease theme theme.Tui_theme.background_raised_base 1)
      (" " ^ value ^ " ")

let user_lines ?(color = true) ?(theme = Tui_theme.default)
    ?(agent_index = 0) ?(pending = false) ~width (message : Message.t) =
  match message with
  | Message.User { text; files; skills; _ } ->
      let files = Option.value files ~default:[] in
      let skills = Option.value skills ~default:[] in
      if trim text = "" && files = [] && skills = [] then []
      else
        let bg = theme.Tui_theme.background_raised_base in
        let border_fg =
          if pending then theme.Tui_theme.border_base
          else agent_color theme agent_index
        in
        let inner = max 1 (width - 1 - 4) in
        let line visible rendered =
          styled ~color border_fg "┃"
          ^ Tui_theme.style ~enabled:color ~bg
              ("  " ^ rendered
              ^ String.make (max 0 (inner - Tui.text_width visible)) ' '
              ^ "  ")
        in
        let text_lines =
          if trim text = "" then []
          else
            wrap inner text
            |> map_tail (fun l ->
                   line l
                     (Tui_theme.style ~enabled:color
                        ~fg:theme.Tui_theme.text_base ~bg l))
        in
        let skill_chips =
          skills
          |> filter_map_tail (function
               | Message.Object fields -> json_string fields "name"
               | _ -> None)
          |> map_tail (fun name ->
                 let visible = " skill  " ^ name ^ " " in
                 line visible
                   (chip ~color ~theme ~label:"skill" ~value:name))
        in
        let file_chips =
          files
          |> filter_map_tail (function
               | Message.Object fields ->
                   let mime = Option.value (json_string fields "mime") ~default:"" in
                   let label =
                     if mime = "application/x-directory" then "dir" else "file"
                   in
                   let name =
                     match json_string fields "name" with
                     | Some _ as v -> v
                     | None -> (
                         match List.assoc_opt "source" fields with
                         | Some (Message.Object source) ->
                             json_string source "uri"
                         | _ -> Some "attachment")
                   in
                   Option.map (fun name -> (label, name)) name
               | _ -> None)
          |> map_tail (fun (label, name) ->
                 let visible = " " ^ label ^ "  " ^ name ^ " " in
                 line visible (chip ~color ~theme ~label ~value:name))
        in
        let blank = line "" "" in
        blank :: append_tail text_lines (append_tail skill_chips (append_tail file_chips [ blank ]))
  | _ -> []

(* Copy affordance at the end of an assistant answer (user
   request, not in the original): a muted copy glyph that
   flips to a check after a click copies the message text. *)
type copy_icon = [ `Copy | `Check ]

let assistant_footer_lines ?(color = true) ?(theme = Tui_theme.default)
    ?(agent_index = 0) ?model_name ?duration ?tokens_per_second
    ?copy_icon ~width (message : Message.t) =
  match message with
  | Message.Assistant { base = msg_base; agent; model; error; _ } ->
      let interrupted =
        match error with
        | Some e -> e.message = "Step interrupted"
        | None -> false
      in
      let error_lines =
        match error with
        | Some e when not interrupted && e.type_ = "provider.free-limit" ->
            (* FreeLimitNotice (routes/session/index.tsx) *)
            let muted = styled ~color theme.Tui_theme.text_muted in
            let base = styled ~color theme.Tui_theme.text_base in
            [
              "   "
              ^ muted
                  ("You've used today's free messages."
                  ^
                  match e.retryAfterMs with
                  | Some retry ->
                      " They reset at "
                      ^ Tui_screens.format_reset_time
                          (Int64.to_float msg_base.Message.time_created
                          +. float_of_int retry)
                      ^ "."
                  | None -> "");
              "   " ^ muted "Upgrade to OpenCode Go \u{2192} "
              ^ base "/connect" ^ muted " \u{00b7} Switch model \u{2192} "
              ^ base "/models";
              "";
            ]
        | Some e when not interrupted ->
            [ "   "
              ^ styled ~color theme.Tui_theme.text_feedback_error.base
                  ("Error: " ^ e.message);
              "" ]
        | _ -> []
      in
      let agent_fg =
        if error <> None then theme.Tui_theme.text_muted
        else agent_color theme agent_index
      in
      let model_label =
        Option.value model_name
          ~default:(model.providerID ^ "/" ^ model.id)
      in
      let muted = styled ~color theme.Tui_theme.text_muted in
      let footer =
        "   " ^ styled ~color agent_fg (titlecase agent)
        ^ (if width >= 28 then muted (" · " ^ model_label) else "")
        ^ (match duration with
           | Some d when width < 28 || width >= 36 ->
               muted (" · " ^ duration_ms d)
           | _ -> "")
        ^ (match tokens_per_second with
           | Some value -> muted (Printf.sprintf " · %.1f tok/s" value)
           | None -> "")
        ^ (if interrupted then muted " · interrupted" else "")
        ^ (match copy_icon with
           | Some `Copy -> muted " \u{29c9}"
           | Some `Check ->
               styled ~color theme.Tui_theme.text_feedback_success.base
                 " \u{2713}"
           | None -> "")
      in
      append_tail error_lines [ footer ]
  | _ -> []

(* config session.thinking defaults to "hide"
   (routes/session/index.tsx thinkingMode) *)
let reasoning_group_key message_id index =
  message_id ^ ":" ^ string_of_int index

let message_lines ?(color = true) ?(theme = Tui_theme.default)
    ?(thinking = Hide) ?(tps = true) ?(expanded_reasoning = false)
    ?(expanded_groups = []) ?(markdown = Rendered)
    ?(animations = true) ?(frame = 0) ?(agent_index = 0) ?model_name
    ?duration ?tokens_per_second ?copy_icon ?diff_view ?diff_wrap ~width (message : Message.t) =
  match message with
  | Message.User _ -> user_lines ~color ~theme ~agent_index ~width message
  | Message.Assistant { content; base; time_completed; _ } ->
      let rec render index acc = function
        | [] -> concat_tail (List.rev acc)
        | Message.Reasoning _ :: _ as rest
          when thinking = Hide && not expanded_reasoning ->
            let rec take group = function
              | (Message.Reasoning _ as part) :: tail ->
                  take (part :: group) tail
              | tail -> (List.rev group, tail)
            in
            let group, tail = take [] rest in
            let expanded =
              List.mem (reasoning_group_key base.id index) expanded_groups
            in
            let lines =
              if expanded then
                concat_map_tail
                  (fun part ->
                    reasoning_part_lines ~color ~theme ~thinking
                      ~expanded:true ~markdown ~animations ~frame
                      ?message_completed:time_completed
                      ~message_created:base.time_created ~width part)
                  group
              else
                reasoning_group_lines ~color ~theme ~animations ~frame
                  ?message_completed:time_completed
                  ~message_created:base.time_created ~width group
            in
            render (index + List.length group) (lines :: acc) tail
        | Message.Text { text; _ } :: tail ->
            render (index + 1)
              (text_part_lines ~color ~theme ~mode:markdown ~width text
              :: acc)
              tail
        | (Message.Reasoning _ as part) :: tail ->
            render (index + 1)
              (reasoning_part_lines ~color ~theme ~thinking
                 ~expanded:expanded_reasoning ~markdown ~animations ~frame
                 ?message_completed:time_completed
                 ~message_created:base.time_created ~width part
              :: acc)
              tail
        | (Message.Tool _ as part) :: tail ->
            render (index + 1)
              (tool_part_lines ~color ~theme ~animations ~frame ?diff_view ?diff_wrap ~width part
              :: acc)
              tail
        | Message.Compaction_part _ :: tail -> render (index + 1) acc tail
      in
      let parts = render 0 [] content in
      let duration =
        match (duration, time_completed) with
        | Some _ as d, _ -> d
        | None, Some completed ->
            Some
              (max 0
                 (Int64.to_int
                    (Int64.sub completed base.time_created)))
        | None, None -> None
      in
      append_tail parts
        (append_tail
           (if parts = [] then [] else [ "" ])
           (assistant_footer_lines ~color ~theme ~agent_index ?model_name
          ?tokens_per_second:
            (if tps then tokens_per_second else None)
          ?duration ?copy_icon ~width message))
  | Message.AgentSelected { agent; previous; _ } ->
      let text =
        match previous with
        | Some prev when prev <> agent ->
            Printf.sprintf "Switched agent from %s to %s" (titlecase prev)
              (titlecase agent)
        | _ -> "Switched agent to " ^ titlecase agent
      in
      [ "   " ^ styled ~color theme.Tui_theme.text_muted text ]
  | Message.ModelSelected { model; previous; _ } ->
      (* util/model.ts switchLabel (no catalog name available here) *)
      let text =
        match previous with
        | Some prev
          when prev.Message.providerID = model.Message.providerID
               && prev.Message.id = model.Message.id ->
            "Switched variant to "
            ^ Option.value model.Message.variant ~default:"default"
        | _ ->
            "Switched model to " ^ model.Message.providerID ^ "/"
            ^ model.Message.id
            ^ (match model.Message.variant with
               | Some v -> "/" ^ v
               | None -> "")
      in
      [ "   " ^ styled ~color theme.Tui_theme.text_muted text ]
  | Message.System { description; _ } ->
      let text = Option.value description ~default:"Instructions updated" in
      inline_tool_row ~color ~theme ~icon:"◈" ~pending:"Notice"
        ~complete:true text
  | Message.Synthetic { description; _ } ->
      let text = Option.value description ~default:"" in
      if text = "" then []
      else
        inline_tool_row ~color ~theme ~icon:"◈" ~pending:"Notice"
          ~complete:true text
  | Message.Idle { error; _ } -> (
      match error with
      | Some e ->
          [ "   "
            ^ styled ~color theme.Tui_theme.text_feedback_error.base
                ("Error: " ^ e.message) ]
      | None -> [])
  | Message.LocationSwitched { location; _ } ->
      (* SessionSwitchMessageV2 location branch: paddingLeft 3,
         muted arrow label, info-colored directory *)
      [
        "   "
        ^ styled ~color theme.Tui_theme.text_muted
            "\xe2\x86\xb3 Moved to "
        ^ styled ~color theme.Tui_theme.text_feedback_info.base
            location.directory;
      ]
  | Message.Skill { name; _ } ->
      (* SessionSkillMessage: InlineToolRow icon ->, muted *)
      inline_tool_row ~color ~theme ~icon:"\xe2\x86\x92" ~pending:"Skill"
        ~complete:true ("Skill " ^ name)
  | Message.Shell { command; status; exit; output; _ } ->
      (* ShellMessage -> ShellDisplay: command block, output
         collapsed, status error line *)
      let running = status = "running" in
      let error =
        if status = "killed" then Some "Command cancelled"
        else if status = "timeout" then Some "Command timed out"
        else
          match exit with
          | Some code when code <> 0. ->
              Some
                (Printf.sprintf "Command exited with code %s"
                   (if Float.is_integer code then
                      string_of_int (int_of_float code)
                    else string_of_float code))
          | _ -> None
      in
      let shown = (if running then "" else "$ ") ^ command in
      let command_lines =
        wrap (max 1 (width - 7)) shown
        |> filteri_tail (fun i _ -> i < 2)
        |> map_tail (fun l ->
               ( l,
                 if running then
                   spinner_line ~color ~theme ~animations ~frame
                     ~fg:theme.Tui_theme.text_base l
                 else styled ~color theme.Tui_theme.text_base l ))
      in
      let out =
        trim
          (match output with Some o -> o.output | None -> "")
      in
      let output_lines =
        if out = "" then []
        else
          collapse_output out 10
          |> plain_body ~color ~theme ~fg:theme.Tui_theme.text_muted
      in
      let error_lines =
        match error with
        | None -> []
        | Some message ->
            plain_body ~color ~theme
              ~fg:theme.Tui_theme.text_feedback_error.base
              [ message ]
      in
      block_tool_lines ~color ~theme ~width
        (append_tail (append_tail command_lines output_lines) error_lines)
  | Message.Compaction { status; _ } -> (
      match status with
      | Message.Compaction_running _ ->
          inline_tool_row ~color ~theme ~icon:"◈" ~pending:"Compaction"
            ~complete:false "Compaction"
      | Message.Compaction_completed _ ->
          inline_tool_row ~color ~theme ~icon:"◈" ~pending:"Compaction"
            ~complete:true "Compaction"
      | Message.Compaction_failed { error; _ } ->
          [ "   "
            ^ styled ~color theme.Tui_theme.text_feedback_error.base
                ("Error: " ^ error.message) ])

(* Reasoning group keys in transcript order (group-view.tsx
   disclosure ids): one per consecutive reasoning run, merging
   runs that continue across an assistant-message boundary with
   nothing between them (grouping/session.ts adjacent thoughts). *)
let reasoning_group_keys messages =
  let keys = ref [] in
  let prev_open = ref false in
  List.iter
    (fun message ->
      match message with
      | Message.Assistant { content; base; _ } ->
          List.iteri
            (fun index part ->
              match part with
              | Message.Reasoning { text; _ } ->
                  if reasoning_content text = "" then ()
                  else if not !prev_open then begin
                    keys := reasoning_group_key base.id index :: !keys;
                    prev_open := true
                  end
              | _ -> prev_open := false)
            content
      | _ -> prev_open := false)
    messages;
  List.rev !keys

(* Completed-message render cache: history messages are immutable
   and physically identical across frames, so their laid-out
   lines (markdown parse + wrap + syntax highlight) are computed
   once per (message, width, display params, theme). Messages
   with frame-dependent content (running/streaming tools,
   unfinished reasoning, running shell/compaction) bypass it so
   spinners keep animating. Bounded: LRU eviction past 8192
   entries / 24MB (clear-all cliffed long sessions). Render
   caches total 32MB, down from 48MB. *)
type message_cache_entry = {
  (* Content fingerprint, not physical identity: switching tabs
     reloads sessions from the store, so equal messages arrive as
     fresh objects and a physical check missed every entry,
     re-rendering the whole history (markdown included) on every
     tab switch back. Completed messages are immutable, so a
     digest of the marshaled value is a sound equality check. *)
  mutable cached_message : Message.t;
  cached_fingerprint : string;
  cached_theme : Tui_theme.t;
  cached_params : string;
  cached_metric : int option * float option;
  cached_lines : string list;
}

let message_cache =
  bounded_cache ~entry_cap:8192 ~byte_cap:(24 * 1024 * 1024)
    ~size_of:(fun entry -> lines_bytes entry.cached_lines)

let message_static = function
  | Message.Assistant { content; time_completed; _ } ->
      List.for_all
        (function
          | Message.Tool { state; _ } -> (
              match state with
              | Message.Completed _ | Message.Error _ -> true
              | Message.Streaming _ | Message.Running _ -> false)
          | Message.Reasoning { time_completed = tc; _ } ->
              tc <> None || time_completed <> None
          | Message.Text _ | Message.Compaction_part _ -> true)
        content
  | Message.Shell { status; _ } -> status <> "running"
  | Message.Compaction { status; _ } -> (
      match status with Message.Compaction_running _ -> false | _ -> true)
  | _ -> true

let message_cache_id = Message.id

(* Per-message rendered chunks (separator blank line not
   included); windowed rendering slices these so a frame only
   concatenates visible lines, not the whole history. *)
let message_chunks_tagged ?color ?theme ?thinking ?(tps = true)
    ?expanded_reasoning
    ?(expanded_groups = []) ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?(copy_icons = false) ?copied_id ?diff_view ?diff_wrap ~width messages =
  let thinking_mode = Option.value thinking ~default:Hide in
  (* Global grouping: an assistant message ending in reasoning
     followed by one starting with reasoning is one group; render
     the merged run once (in the first message) and drop the
     continuation run from the next. *)
  let rec merge acc = function
    | Message.Assistant a :: (Message.Assistant b :: rest as tail)
      when thinking_mode = Hide
           && (match List.rev a.content with
               | Message.Reasoning _ :: _ -> true
               | _ -> false)
           && (match b.content with
               | Message.Reasoning _ :: _ -> true
               | _ -> false) ->
        let rec take group = function
          | (Message.Reasoning _ as part) :: tail -> take (part :: group) tail
          | tail -> (List.rev group, tail)
        in
        let group, b_rest = take [] b.content in
        let merged =
          Message.Assistant { a with content = append_tail a.content group }
        in
        let b' = Message.Assistant { b with content = b_rest } in
        ignore tail;
        merge acc (merged :: b' :: rest)
    | message :: rest -> merge (message :: acc) rest
    | [] -> List.rev acc
  in
  let messages =
    if thinking_mode <> Hide then messages
    else
      let rec needs_merge = function
        | Message.Assistant a :: (Message.Assistant b :: _ as tail) ->
            ((match List.rev a.content with
              | Message.Reasoning _ :: _ -> true
              | _ -> false)
            && (match b.content with
                | Message.Reasoning _ :: _ -> true
                | _ -> false))
            || needs_merge tail
        | _ :: tail -> needs_merge tail
        | [] -> false
      in
      if needs_merge messages then merge [] messages else messages
  in
  let theme_value = Option.value theme ~default:Tui_theme.default in
  let params =
    Printf.sprintf "%d|%b|%s|%b|%b|%s|%s|%b|%d|%s|%s" width
      (Option.value color ~default:true)
      (match thinking_mode with Show -> "show" | Hide -> "hide")
      tps
      (Option.value expanded_reasoning ~default:false)
      (String.concat "," expanded_groups)
      (match markdown with Some Source -> "source" | _ -> "rendered")
      (Option.value animations ~default:true)
      (Option.value agent_index ~default:0)
      (Option.value model_name ~default:"")
      (match duration with Some d -> string_of_int d | None -> "")
      ^ "|"
      ^ (match diff_view with
         | Some Split -> "split"
         | Some Unified -> "unified"
         | _ -> "auto")
      ^ "|"
      ^ (match diff_wrap with Some Wrap_none -> "nowrap" | _ -> "wrap")
  in
  let metrics = turn_metrics_map messages in
  let metric_of message =
    Option.value (Hashtbl.find_opt metrics (Message.id message))
      ~default:(None, None)
  in
  let copy_icon_of message =
    if not copy_icons then None
    else
      match message with
      | Message.Assistant _ ->
          Some
            (if copied_id = Some (Message.id message) then `Check
             else `Copy)
      | _ -> None
  in
  let render_one message =
    let metric_duration, tokens_per_second = metric_of message in
    let duration =
      match duration with
      | Some _ as duration -> duration
      | None -> metric_duration
    in
    message_lines ?color ?theme ?thinking ~tps ?expanded_reasoning
      ~expanded_groups ?markdown ?animations ?frame ?agent_index
      ?model_name ?duration ?tokens_per_second
      ?copy_icon:(copy_icon_of message) ?diff_view ?diff_wrap ~width message
  in
  messages
  |> map_tail (fun message ->
         let metric = metric_of message in
         (* the copy/check glyph is part of the cached lines, so
            its state joins the per-message cache params *)
         let params =
           params
           ^ (match copy_icon_of message with
              | Some `Copy -> "|copy"
              | Some `Check -> "|check"
              | None -> "")
         in
         let lines =
           if not (message_static message) then render_one message
           else begin
             (* params in the key: metrics (no copy icons) and
                body (copy icons) alternate every frame, and a
                single entry per message made each call evict
                and re-render the whole history *)
             let key = message_cache_id message ^ "|" ^ params in
             (* physical hit first (steady-state frames pay
                nothing); fingerprint only when the object is
                fresh, i.e. right after a tab switch reload *)
             let fingerprint_of () =
               Digest.string (Marshal.to_string message [])
             in
             match cache_find message_cache key with
             | Some entry
               when (entry.cached_message == message
                    || entry.cached_fingerprint = fingerprint_of ())
                    && entry.cached_theme == theme_value
                    && entry.cached_params = params
                    && entry.cached_metric = metric ->
                 entry.cached_message <- message;
                 entry.cached_lines
             | _ ->
                 let lines = render_one message in
                 cache_put message_cache key
                   {
                     cached_message = message;
                     cached_fingerprint = fingerprint_of ();
                     cached_theme = theme_value;
                     cached_params = params;
                     cached_metric = metric;
                     cached_lines = lines;
                   };
                 lines
           end
         in
         (message, lines))

let message_chunks ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ~width messages =
  message_chunks_tagged ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ~width messages
  |> map_tail snd

(* (message id, footer row) for every assistant chunk, rows
   0-based within the history body (each chunk followed by one
   blank separator). The app layer maps a click on the copy
   glyph back to its message with this. *)
let assistant_footer_rows ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?diff_view ?diff_wrap ~width messages =
  let chunks =
    message_chunks_tagged ?color ?theme ?thinking ?tps ?expanded_reasoning
      ?expanded_groups ?markdown ?animations ?frame ?agent_index
      ?model_name ?duration ~copy_icons:true ?diff_view ?diff_wrap ~width messages
  in
  let _, rows =
    List.fold_left
      (fun (start, acc) (message, lines) ->
        let acc =
          match message with
          | Message.Assistant _ when lines <> [] ->
              (Message.id message, start + List.length lines - 1) :: acc
          | _ -> acc
        in
        (start + List.length lines + 1, acc))
      (0, []) chunks
  in
  List.rev rows

let render_messages ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ~width messages =
  message_chunks ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ~width messages
  |> concat_map_tail (fun lines -> append_tail lines [ "" ])

(* Window over the chunk stream (each chunk followed by one
   blank separator line): returns (total_lines, offset_used,
   visible_lines). [offset] None sticks to the bottom. Only
   visible lines are concatenated; off-screen chunks cost one
   cache lookup + length each. *)
let render_messages_window ?color ?theme ?thinking ?tps
    ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ~width ~height ~offset
    messages =
  let chunks =
    message_chunks ?color ?theme ?thinking ?tps ?expanded_reasoning
      ?expanded_groups ?markdown ?animations ?frame ?agent_index
      ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ~width messages
  in
  let total =
    List.fold_left (fun acc lines -> acc + List.length lines + 1) 0 chunks
  in
  let height = max 0 height in
  let max_offset = max 0 (total - height) in
  let offset =
    match offset with
    | None -> max_offset
    | Some offset -> max 0 (min offset max_offset)
  in
  let rec slice pos remaining acc = function
    | [] -> List.rev acc
    | lines :: rest ->
        let chunk_len = List.length lines + 1 in
        if remaining <= 0 then List.rev acc
        else if pos + chunk_len <= offset then
          slice (pos + chunk_len) remaining acc rest
        else begin
          let skip = max 0 (offset - pos) in
          let take = min remaining (chunk_len - skip) in
          let visible =
            (* drop/take stop early: filtering a 34k-line chunk
               per frame to keep 40 rows is pure churn *)
            let rec drop n = function
              | [] -> []
              | _ :: rest when n > 0 -> drop (n - 1) rest
              | xs -> xs
            in
            let from_lines =
              Tui_util.take_tail take (drop skip lines)
            in
            if skip + take > List.length lines
               && List.length from_lines < take
            then append_tail from_lines [ "" ]
            else from_lines
          in
          slice (pos + chunk_len) (remaining - take)
            (List.rev_append visible acc) rest
        end
  in
  (total, offset, slice 0 height [] chunks)
