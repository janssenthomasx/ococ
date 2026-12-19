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

(* config session.verbosity (grouping/session.ts Verbosity):
   low wraps every run of tools/thoughts in one activity summary,
   medium shows exploration/reasoning/instruction groups folded,
   high opens exploration/instruction groups by default.
   Default low (defaultVerbosity). *)
type verbosity = Low | Medium | High

(* config session.grouping: auto groups exploration tools
   (read/glob/grep/webfetch/websearch), none shows them
   individually. Default auto (grouping !== "none"). *)
type grouping_mode = Grouping_auto | Grouping_none

let verbosity_of_string = function
  | "medium" -> Medium
  | "high" -> High
  | _ -> Low

let string_of_verbosity = function
  | Low -> "low"
  | Medium -> "medium"
  | High -> "high"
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
          (* session-turn.ts inputIndex: marker-era turns anchor
             on the first input after idle; a steer does not reset
             duration/tps aggregation. Legacy histories (no idle
             marker) anchor on the most recent input. *)
          if legacy || !input_time = None then begin
            input_time := Some (Message.time_created message);
            reset ()
          end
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
    ?(animations = not (Gc_policy.minimal_ui ())) ?(frame = 0) ?fg label =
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
    ?(animations = not (Gc_policy.minimal_ui ())) ?(frame = 0) ?fg () =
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

(* --- markdown (markdown theme tokens, generateSyntax scopes) --- *)

(* visible width of a styled string (ANSI SGR sequences are
   zero-width) *)
let visible_width s =
  let n = String.length s in
  let buf = Buffer.create n in
  let rec go i =
    if i < n then
      if s.[i] = '\027' && i + 1 < n && s.[i + 1] = '[' then begin
        let rec stop j =
          if j >= n then n
          else if s.[j] >= '@' && s.[j] <= '~' then j + 1
          else stop (j + 1)
        in
        go (stop (i + 2))
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
  in
  go 0;
  Tui.text_width (Buffer.contents buf)

(* ANSI-aware word wrap: [s] is already inline-rendered (styled
   spans are self-contained SGR..reset), so wrap by visible width
   -- the original wraps the concealed text, not the markdown
   source. A split inside a styled span closes it with reset and
   reopens the same SGR on the next line. Over-long words are
   hard-split. *)
let wrap_styled width s =
  let width = max 1 width in
  let n = String.length s in
  (* Segment representation: a word is a contiguous slice of [s]
     partitioned into SGR sequences and plain text runs, each
     referenced by (offset, length) into [s] -- no per-character
     atoms. The atom list this replaces allocated a tuple, a
     one-character string and a cons cell per character (~110
     bytes/char retained): wrapping a 2MB paragraph allocated
     885MB and peaked at 275MB RSS. Words are processed as they
     are scanned, so only the current word's segments and the
     output lines are live. Output is byte-identical to the
     atom version. *)
  (* width of one codepoint as [Tui.text_width] of the single
     character: ZWJ/keycap/regional-indicator take the grapheme
     path and measure 2 even alone *)
  let char_width cp =
    if cp = 0x200D || cp = 0x20E3 || (cp >= 0x1F1E6 && cp <= 0x1F1FF)
    then 2
    else Tui_util.cp_width cp
  in
  (* ASCII fast path: [Tui_util.decode] allocates a tuple and
     two closures per call, which dominated allocation once the
     atoms were gone. Width matches [cp_width] below 0x80
     (CR/LF measure 1, other controls 0). *)
  let ascii_width b =
    if b = 0 || (b < 0x20 && b <> 0x0D && b <> 0x0A) || b = 0x7F then 0
    else 1
  in
  let step_ref = ref 1 in
  let cw_ref = ref 1 in
  let decode_at i =
    let b = Char.code s.[i] in
    if b < 0x80 then begin
      step_ref := 1;
      cw_ref := ascii_width b
    end
    else begin
      let cp, step = Tui_util.decode s i in
      step_ref := max 1 step;
      cw_ref := char_width cp
    end
  in
  let lines = ref [] in
  let cur_buf = Buffer.create 128 in
  let cur_set = ref false in
  let cur_w = ref 0 in
  let push_line () =
    if !cur_set then lines := Buffer.contents cur_buf :: !lines;
    Buffer.clear cur_buf;
    cur_set := false;
    cur_w := 0
  in
  (* hard-split one word's segments into chunks of <= width
     visible columns, carrying the active SGR across chunks.
     Segments are (is_sgr, offset, length, visible width) in
     reverse order. *)
  let split_word ~first segs_rev =
    let chunks = ref [] in
    let buf = Buffer.create 128 in
    let buf_set = ref false in
    let chunk_w = ref 0 in
    let limit = ref first in
    let active = ref None in
    let close_chunk () =
      (match !active with
       | Some _ -> Buffer.add_string buf "\027[0m"
       | None -> ());
      chunks := Buffer.contents buf :: !chunks;
      Buffer.clear buf;
      buf_set := false;
      chunk_w := 0;
      match !active with
      | Some (off, len) ->
          Buffer.add_substring buf s off len;
          buf_set := true
      | None -> ()
    in
    List.iter
      (fun (is_sgr, off, len, w) ->
        if is_sgr then begin
          if len = 4 && String.sub s off len = "\027[0m" then
            active := None
          else active := Some (off, len);
          Buffer.add_substring buf s off len;
          buf_set := true
        end
        else if !chunk_w + w <= !limit then begin
          Buffer.add_substring buf s off len;
          buf_set := true;
          chunk_w := !chunk_w + w
        end
        else begin
          (* scan the run character by character, batching the
             bytes between chunk breaks into single substrings *)
          let stop = off + len in
          let slice = ref off in
          let i = ref off in
          while !i < stop do
            decode_at !i;
            let step = !step_ref in
            let cw = !cw_ref in
            if !chunk_w + cw > !limit && !chunk_w > 0 then begin
              if !i > !slice then
                Buffer.add_substring buf s !slice (!i - !slice);
              buf_set := true;
              close_chunk ();
              limit := width;
              slice := !i
            end;
            chunk_w := !chunk_w + cw;
            i := !i + step
          done;
          if stop > !slice then begin
            Buffer.add_substring buf s !slice (stop - !slice);
            buf_set := true
          end
        end)
      (List.rev segs_rev);
    if !buf_set then chunks := Buffer.contents buf :: !chunks;
    List.rev !chunks
  in
  let contains_url start len =
    let stop = start + len - 3 in
    let rec go i =
      i <= stop
      && ((s.[i] = ':' && s.[i + 1] = '/' && s.[i + 2] = '/') || go (i + 1))
    in
    go start
  in
  let saw_word = ref false in
  let process_word start len w segs_rev =
    saw_word := true;
    if
      w > width
      || (!cur_set && !cur_w + 1 + w > width && contains_url start len)
    then begin
      (* a long word (or URL) fills the rest of the current
         line before breaking, as the original wrap does *)
      let first =
        if not !cur_set then width else max 1 (width - !cur_w - 1)
      in
      let chunks = split_word ~first segs_rev in
      match chunks with
      | [] -> ()
      | head :: tail ->
          if not !cur_set then lines := head :: !lines
          else begin
            Buffer.add_char cur_buf ' ';
            Buffer.add_string cur_buf head;
            lines := Buffer.contents cur_buf :: !lines;
            Buffer.clear cur_buf;
            cur_set := false;
            cur_w := 0
          end;
          (match List.rev tail with
           | [] ->
               cur_set := false;
               cur_w := 0
           | last :: rest_rev ->
               List.iter (fun c -> lines := c :: !lines) (List.rev rest_rev);
               Buffer.clear cur_buf;
               Buffer.add_string cur_buf last;
               cur_set := true;
               cur_w := visible_width last)
    end
    else if not !cur_set then begin
      Buffer.add_substring cur_buf s start len;
      cur_set := true;
      cur_w := w
    end
    else if !cur_w + 1 + w <= width then begin
      Buffer.add_char cur_buf ' ';
      Buffer.add_substring cur_buf s start len;
      cur_w := !cur_w + 1 + w
    end
    else begin
      push_line ();
      Buffer.add_substring cur_buf s start len;
      cur_set := true;
      cur_w := w
    end
  in
  (* scan: split into words on visible spaces; a run of spaces
     is one separator, as in [wrap] *)
  let segs = ref [] in
  let word_start = ref 0 in
  let word_end = ref 0 in
  let word_w = ref 0 in
  let run_start = ref (-1) in
  let run_w = ref 0 in
  let flush_run upto =
    if !run_start >= 0 then begin
      if upto > !run_start then
        segs := (false, !run_start, upto - !run_start, !run_w) :: !segs;
      run_start := -1;
      run_w := 0
    end
  in
  let flush_word () =
    if !segs <> [] then begin
      process_word !word_start (!word_end - !word_start) !word_w !segs;
      segs := [];
      word_w := 0
    end
  in
  let rec scan i =
    if i < n then
      if s.[i] = '\027' && i + 1 < n && s.[i + 1] = '[' then begin
        let rec stop j =
          if j >= n then n
          else if s.[j] >= '@' && s.[j] <= '~' then j + 1
          else stop (j + 1)
        in
        let j = stop (i + 2) in
        flush_run i;
        if !segs = [] then word_start := i;
        segs := (true, i, j - i, 0) :: !segs;
        word_end := j;
        scan j
      end
      else if s.[i] = ' ' then begin
        flush_run i;
        flush_word ();
        scan (i + 1)
      end
      else begin
        decode_at i;
        let step = !step_ref in
        if !run_start < 0 then begin
          run_start := i;
          if !segs = [] then word_start := i
        end;
        let cw = !cw_ref in
        run_w := !run_w + cw;
        word_w := !word_w + cw;
        word_end := min n (i + step);
        scan (i + step)
      end
  in
  scan 0;
  flush_run n;
  flush_word ();
  if not !saw_word then [ "" ]
  else begin
    push_line ();
    List.rev !lines
  end

(* Inline spans, mirroring the tree-sitter markdown captures the
   original <markdown conceal> renders (theme syntax.ts rules):
   markup.strong (strong color, bold), markup.italic (emphasis,
   italic), markup.raw.inline (code), markup.link.label (linkText,
   underline) + markup.link.url (link, underline) with the
   parentheses in plain text, markup.strikethrough (text.muted),
   image label/url (imageText/image). Rendered mode conceals the
   markers; source mode keeps them. Spans nest recursively. *)
let rec inline_markdown ?(bold_base = false) ?(underline_base = false)
    ?(italic_base = false) ?(_refs = []) ~color ~theme ~mode ~base_fg text =
  let md = theme.Tui_theme.markdown in
  let span ?(bold = bold_base) ?(italic = italic_base)
      ?(underline = underline_base) fg s =
    Tui_theme.style ~enabled:color ~fg ~bold ~italic ~underline s
  in
  (* nested span context: inner plain text takes the outer span's
     color/attributes, so a reset inside cannot strip them *)
  let nested fg ~bold ~italic ~underline inner =
    inline_markdown ~bold_base:bold ~italic_base:italic
      ~underline_base:underline ~color ~theme ~mode ~base_fg:fg inner
  in
  let n = String.length text in
  let is_space c = c = ' ' || c = '\t' in
  let is_punct c =
    String.contains "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~" c
  in
  (* find closing delimiter [delim] at/after [start] whose inner
     text is non-empty and does not end in whitespace (flanking);
     escaped delimiters do not close *)
  let find_close delim start =
    let m = String.length delim in
    let rec matches i j =
      j >= m || (text.[i + j] = delim.[j] && matches i (j + 1))
    in
    let rec go i =
      if i + m > n then None
      else if text.[i] = '\\' && i + 1 < n && is_punct text.[i + 1] then
        go (i + 2)
      else if
        matches i 0 && i > start && not (is_space text.[i - 1])
        (* a single * closer must not be half of a ** pair *)
        && not (delim = "*" && i + 1 < n && text.[i + 1] = '*')
        && not (delim = "*" && i > 0 && text.[i - 1] = '*')
      then Some i
      else go (i + 1)
    in
    go start
  in
  (* [label](url "title") starting at the '[' index [i]; returns
     (label, url, index past ')') *)
  let parse_link i =
    let rec label_end j depth =
      if j >= n then None
      else if text.[j] = '\\' && j + 1 < n then label_end (j + 2) depth
      else if text.[j] = '[' then label_end (j + 1) (depth + 1)
      else if text.[j] = ']' then
        if depth = 0 then Some j else label_end (j + 1) (depth - 1)
      else label_end (j + 1) depth
    in
    match label_end (i + 1) 0 with
    | Some j when j + 1 < n && text.[j + 1] = '(' -> (
        let rec url_end k depth =
          if k >= n then None
          else if text.[k] = '\\' && k + 1 < n then url_end (k + 2) depth
          else if text.[k] = '(' then url_end (k + 1) (depth + 1)
          else if text.[k] = ')' then
            if depth = 0 then Some k else url_end (k + 1) (depth - 1)
          else url_end (k + 1) depth
        in
        match url_end (j + 2) 0 with
        | Some k ->
            let inside = trim (String.sub text (j + 2) (k - j - 2)) in
            (* strip an optional "title" / 'title' / (title) suffix *)
            let url =
              let len = String.length inside in
              if len > 0 && inside.[0] = '<' then
                match String.index_opt inside '>' with
                | Some e -> String.sub inside 1 (e - 1)
                | None -> inside
              else
                match String.index_opt inside ' ' with
                | Some e -> String.sub inside 0 e
                | None -> inside
            in
            Some (String.sub text (i + 1) (j - i - 1), url, k + 1)
        | None -> None)
    | _ -> None
  in

  (* bracket span starting at i: (label, after) *)
  let bracket i =
    let rec go j d = if j>=n then None else if text.[j]='\\'&&j+1<n then go (j+2) d else if text.[j]='[' then go (j+1) (d+1) else if text.[j]=']' then if d=0 then Some j else go (j+1) (d-1) else go (j+1) d in
    match go (i+1) 0 with Some j -> Some (String.sub text (i+1) (j-i-1), j+1) | None -> None in
  let entity_at i =
    let table=[("&nbsp;","");("&lt;","<");("&gt;",">");("&amp;","&");("&quot;","\"");("&ensp;"," ");("&emsp;"," ")] in
    List.find_map (fun (e,r) -> let m=String.length e in if i+m<=n && String.sub text i m=e then Some (r,i+m) else None) table in
  let bare_autolink i =
    let starts pre = let m=String.length pre in i+m<=n && String.sub text i m=pre in
    let is_url = starts "https://"||starts "http://"||starts "ftp://"||starts "www." in
    let email_end =
      if is_url then None else
      let rec go j = if j<n && (let c=text.[j] in (c>='a'&&c<='z')||(c>='A'&&c<='Z')||(c>='0'&&c<='9')||String.contains "._%+-" c) then go (j+1) else j in
      let j=go i in
      if j>i && j<n && text.[j]='@' then
        let rec dom k = if k<n && (let c=text.[k] in (c>='a'&&c<='z')||(c>='A'&&c<='Z')||(c>='0'&&c<='9')||c='-'||c='.') then dom (k+1) else k in
        let k=dom (j+1) in let d=String.sub text (j+1) (k-j-1) in
        if contains d "." && d.[0]<>'.' && d.[String.length d-1]<>'.' then Some k else None
      else None in
    match email_end with Some k -> Some k | None ->
    if not is_url then None else
    let rec go j = if j<n && not (String.contains " \t<>\"'" text.[j]) then go (j+1) else j in
    let j=ref (go i) in
    let count c = let r=ref 0 in for k=i to !j-1 do if text.[k]=c then incr r done; !r in
    while !j>i && (String.contains "?!.,:*_~" text.[!j-1] || (text.[!j-1]=')' && count ')' > count '(') || (text.[!j-1]=']' && count ']' > count '[')) do decr j done;
    if starts "www." && not (contains (String.sub text (i+4) (max 0 (!j-i-4))) ".") then None
    else if !j>i+4 then Some !j else None in
  let rec render buf start stop =
    let plain i j =
      if j > i then
        Buffer.add_string buf (span base_fg (String.sub text i (j - i)))
    in
    let rec go i =
      if i >= stop then ()
      else
        let c = text.[i] in
        if c = '\\' && i + 1 < stop && is_punct text.[i + 1] then begin
          (* backslash escape: rendered shows the punctuation *)
          (match mode with
           | Rendered -> plain (i + 1) (i + 2)
           | Source -> plain i (i + 2));
          go (i + 2)
        end
        else if c = '`' then begin
          let rec ticks j =
            if j < stop && text.[j] = '`' then ticks (j + 1) else j
          in
          let open_end = ticks i in
          let count = open_end - i in
          let delim = String.make count '`' in
          match find_close delim open_end with
          | Some j when j + count <= stop ->
              let inner = String.sub text open_end (j - open_end) in
              let inner =
                (* one leading+trailing space stripped when both
                   present and the content is not all spaces *)
                let len = String.length inner in
                if
                  len > 2 && inner.[0] = ' ' && inner.[len - 1] = ' '
                  && trim inner <> ""
                then String.sub inner 1 (len - 2)
                else inner
              in
              Buffer.add_string buf
                (span md.code
                   (match mode with
                    | Rendered -> inner
                    | Source -> delim ^ inner ^ delim));
              go (j + count)
          | _ ->
              plain i open_end;
              go open_end
        end
        else if c = '&' && entity_at i <> None then begin
          match entity_at i with
          | Some (rep, after) when after <= stop ->
              Buffer.add_string buf
                (span theme.Tui_theme.syntax.string_
                   (match mode with Rendered -> rep | Source -> String.sub text i (after - i)));
              go after
          | _ -> plain i (i + 1); go (i + 1)
        end
        else if
          (* reference / collapsed / shortcut link, image ref:
             conceal brackets + label (markdown_inline query) *)
          (c = '[' || (c = '!' && i + 1 < stop && text.[i + 1] = '['))
          && parse_link (if c = '!' then i + 1 else i) = None
          && bracket (if c = '!' then i + 1 else i) <> None
        then begin
          let img = c = '!' in
          let open_i = if img then i + 1 else i in
          match bracket open_i with
          | Some (label, after) when after <= stop ->
              let full =
                if after < stop && text.[after] = '[' then
                  match bracket after with
                  | Some (lab2, after2) when after2 <= stop ->
                      if trim label = "" then None
                      else Some (lab2, after2)
                  | _ -> None
                else if after < stop && text.[after] = ':' then
                  (* definition line: [label]: shown verbatim *)
                  Some ("\000def", after)
                else if trim label = "" then None
                else Some ("", after)
              in
              (match full with
               | Some (lab2, after2) ->
                   (match mode with
                    | Rendered ->
                        if lab2 = "\000def" then
                          Buffer.add_string buf
                            (span ~underline:true md.link_text
                               ("[" ^ label ^ "]"))
                        else if img then begin
                          Buffer.add_string buf (span ~underline:true md.link_text label);
                          if lab2 <> "" then
                            Buffer.add_string buf
                              (span ~underline:true md.link_text
                                 ("[" ^ lab2 ^ "]"))
                        end else begin
                          let lb = Buffer.create 32 in
                          render lb (open_i + 1) (open_i + 1 + String.length label);
                          Buffer.add_string buf (span ~underline:true md.link_text (Buffer.contents lb))
                        end
                    | Source ->
                        Buffer.add_string buf (span ~underline:true md.link_text (String.sub text i (after2 - i))));
                   go after2
               | None -> plain i (i + 1); go (i + 1))
          | _ -> plain i (i + 1); go (i + 1)
        end
        else if
          (* GFM bare autolink at a word boundary *)
          ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z'))
          && (i = start || String.contains " \t(*_~" text.[i - 1])
          && bare_autolink i <> None
        then begin
          match bare_autolink i with
          | Some j when j <= stop ->
              Buffer.add_string buf
                (span ~underline:true md.link (String.sub text i (j - i)));
              go j
          | _ -> plain i (i + 1); go (i + 1)
        end
        else if
          c = '!' && i + 1 < stop && text.[i + 1] = '['
          && parse_link (i + 1) <> None
        then begin
          match parse_link (i + 1) with
          | Some (label, url, after) when after <= stop ->
              (match mode with
               | Rendered ->
                   Buffer.add_string buf
                     (span ~underline:true md.link_text label)
               | Source ->
                   Buffer.add_string buf
                     (span ~underline:true md.link_text ("![" ^ label ^ "]"));
                   Buffer.add_string buf
                     (span ~underline:true md.link ("(" ^ url ^ ")")));
              go after
          | _ ->
              plain i (i + 1);
              go (i + 1)
        end
        else if c = '[' && parse_link i <> None then begin
          match parse_link i with
          | Some (label, url, after) when after <= stop ->
              (match mode with
               | Rendered ->
                   let label_buf = Buffer.create 32 in
                   render label_buf (i + 1) (i + 1 + String.length label);
                   Buffer.add_string buf
                     (span ~underline:true md.link_text
                        (Buffer.contents label_buf));
                   Buffer.add_string buf (span base_fg " (");
                   Buffer.add_string buf (span ~underline:true md.link url);
                   Buffer.add_string buf (span base_fg ")")
               | Source ->
                   Buffer.add_string buf
                     (span ~underline:true md.link_text ("[" ^ label ^ "]"));
                   Buffer.add_string buf
                     (span ~underline:true md.link ("(" ^ url ^ ")")));
              go after
          | _ ->
              plain i (i + 1);
              go (i + 1)
        end
        else if c = '<' then begin
          (* uri/email autolink (CommonMark), else raw HTML token
             verbatim (no markdown parsing inside), else plain *)
          let close = String.index_from_opt text i '>' in
          let valid_autolink inner =
            if contains inner " " || contains inner "\t" then false
            else
              match String.index_opt inner ':' with
              | Some k ->
                  k >= 2 && k <= 32
                  && (let c0 = inner.[0] in (c0 >= 'a' && c0 <= 'z') || (c0 >= 'A' && c0 <= 'Z'))
                  && String.for_all (fun c -> (c>='a'&&c<='z')||(c>='A'&&c<='Z')||(c>='0'&&c<='9')||c='+'||c='.'||c='-') (String.sub inner 0 k)
              | None ->
                  contains inner "@"
                  && String.for_all (fun c -> not (String.contains "<>()[]\\,;:\"" c)) inner
          in
          match close with
          | Some j when j < stop && j > i + 1 && valid_autolink (String.sub text (i+1) (j-i-1)) ->
              let url = String.sub text (i + 1) (j - i - 1) in
              Buffer.add_string buf
                (span ~underline:true md.link
                   (match mode with Rendered -> url | Source -> "<" ^ url ^ ">"));
              go (j + 1)
          | _ ->
              (* raw HTML: comment / tag with quoted attrs / PI / CDATA *)
              let html_end =
                if i + 3 < stop && String.sub text i 4 = "<!--" then
                  let rec find k = if k + 2 >= stop then None else if String.sub text k 3 = "-->" then Some (k + 3) else find (k + 1) in
                  find (i + 4)
                else if i + 1 < stop && (let c1 = text.[i+1] in (c1>='a'&&c1<='z')||(c1>='A'&&c1<='Z')||c1='/'||c1='!'||c1='?') then
                  let rec scan k q =
                    if k >= stop then None
                    else match q with
                      | Some qc -> if text.[k] = qc then scan (k+1) None else scan (k+1) q
                      | None -> if text.[k] = '"' || text.[k] = '\'' then scan (k+1) (Some text.[k]) else if text.[k] = '>' then Some (k+1) else scan (k+1) None
                  in scan (i+1) None
                else None
              in
              (match html_end with
               | Some j -> plain i j; go j
               | None -> plain i (i + 1); go (i + 1))
        end
        else if
          (c = '*' || c = '_') && i + 2 < stop && text.[i + 1] = c
          && text.[i + 2] = c && not (is_space text.[i + 3])
          && i + 3 < stop
        then begin
          (* ***strong emphasis*** *)
          let delim = String.make 3 c in
          match find_close delim (i + 3) with
          | Some j when j + 3 <= stop ->
              (match mode with
               | Rendered ->
                   Buffer.add_string buf
                     (nested md.strong ~bold:true ~italic:true
                        ~underline:underline_base
                        (String.sub text (i + 3) (j - i - 3)))
               | Source ->
                   Buffer.add_string buf
                     (span ~bold:true ~italic:true md.strong
                        (String.sub text i (j + 3 - i))));
              go (j + 3)
          | _ ->
              plain i (i + 1);
              go (i + 1)
        end
        else if
          (c = '*' || c = '_') && i + 1 < stop && text.[i + 1] = c
          && i + 2 < stop && not (is_space text.[i + 2])
        then begin
          let delim = String.make 2 c in
          match find_close delim (i + 2) with
          | Some j when j + 2 <= stop ->
              (match mode with
               | Rendered ->
                   Buffer.add_string buf
                     (nested md.strong ~bold:true ~italic:italic_base
                        ~underline:underline_base
                        (String.sub text (i + 2) (j - i - 2)))
               | Source ->
                   Buffer.add_string buf
                     (span ~bold:true md.strong
                        (String.sub text i (j + 2 - i))));
              go (j + 2)
          | _ ->
              plain i (i + 1);
              go (i + 1)
        end
        else if
          c = '~' && i + 1 < stop && text.[i + 1] = '~' && i + 2 < stop
          && not (is_space text.[i + 2])
        then begin
          match find_close "~~" (i + 2) with
          | Some j when j + 2 <= stop ->
              (match mode with
               | Rendered ->
                   Buffer.add_string buf
                     (nested theme.Tui_theme.text_muted ~bold:bold_base
                        ~italic:italic_base ~underline:underline_base
                        (String.sub text (i + 2) (j - i - 2)))
               | Source ->
                   Buffer.add_string buf
                     (span theme.Tui_theme.text_muted
                        (String.sub text i (j + 2 - i))));
              go (j + 2)
          | _ ->
              plain i (i + 1);
              go (i + 1)
        end
        else if
          (c = '*' || c = '_') && i + 1 < stop
          && not (is_space text.[i + 1])
          (* intraword underscore is not emphasis: a_b_c *)
          && not
               (c = '_' && i > start
               && ((text.[i - 1] >= 'a' && text.[i - 1] <= 'z')
                  || (text.[i - 1] >= 'A' && text.[i - 1] <= 'Z')
                  || (text.[i - 1] >= '0' && text.[i - 1] <= '9')))
        then begin
          let delim = String.make 1 c in
          match find_close delim (i + 1) with
          | Some j
            when j + 1 <= stop
                 && not
                      (c = '_' && j + 1 < stop
                      && ((text.[j + 1] >= 'a' && text.[j + 1] <= 'z')
                         || (text.[j + 1] >= 'A' && text.[j + 1] <= 'Z')
                         || (text.[j + 1] >= '0' && text.[j + 1] <= '9'))) ->
              (match mode with
               | Rendered ->
                   Buffer.add_string buf
                     (nested md.emphasis ~bold:bold_base ~italic:true
                        ~underline:underline_base
                        (String.sub text (i + 1) (j - i - 1)))
               | Source ->
                   Buffer.add_string buf
                     (span ~italic:true md.emphasis
                        (String.sub text i (j + 1 - i))));
              go (j + 1)
          | _ ->
              plain i (i + 1);
              go (i + 1)
        end
        else begin
          let rec stop_at j =
            if j >= stop then j
            else if
              j > i
              && ((text.[j] >= 'a' && text.[j] <= 'z')
                 || (text.[j] >= 'A' && text.[j] <= 'Z'))
              && String.contains " \t(*_~" text.[j - 1]
              && bare_autolink j <> None
            then j
            else
              match text.[j] with
              | '*' | '_' | '`' | '[' | '<' | '~' | '\\' | '!' | '&' -> j
              | _ -> stop_at (j + 1)
          in
          let j = max (i + 1) (stop_at i) in
          plain i j;
          go j
        end
    in
    go start
  in
  let buf = Buffer.create (n * 2) in
  render buf 0 n;
  Buffer.contents buf

(* Syntax highlight for fenced code (theme.syntax tokens through
   the generateSyntax scope rules, theme/src/tui/syntax.ts):
   comment italic, keyword italic (import/export/from upright),
   variable/parameter/property/method-call in variable color,
   function definition in function color, type/module/class in
   type color, builtin types/variables in feedback.error,
   boolean/constant in number color, operators and delimiters in
   operator color, brackets in punctuation color. The original
   uses tree-sitter captures; this is a single-line tokenizer
   approximating the same scopes. *)
let syntax_keywords =
  [
    "let"; "in"; "fun"; "function"; "return"; "if"; "then"; "else";
    "match"; "with"; "module"; "type"; "const"; "var"; "class";
    "new"; "for"; "while"; "do"; "done"; "begin"; "end"; "try";
    "exception"; "raise"; "async"; "await"; "yield"; "switch";
    "case"; "break"; "continue"; "def"; "elif"; "pass"; "lambda";
    "fn"; "pub"; "struct"; "impl"; "enum"; "trait"; "package";
    "go"; "defer"; "select"; "interface"; "extends"; "public";
    "private"; "static"; "of"; "and"; "or"; "not"; "when"; "val";
    "rec"; "mutable"; "ref"; "open"; "include"; "typeof";
    "instanceof"; "void"; "delete"; "in"; "is"; "as"; "where";
    "guard"; "defer"; "fallthrough"; "goto"; "sizeof"; "using";
    "namespace"; "template"; "typename"; "virtual"; "override";
    "final"; "abstract"; "readonly"; "declare"; "keyof"; "infer";
    "satisfies"; "asserts"; "get"; "set"; "constructor";
  ]

(* keyword.import / keyword.export: keyword color, not italic *)
let syntax_import_keywords =
  [ "import"; "from"; "export"; "require"; "use"; "mod"; "extern" ]

(* type.builtin / variable.builtin: feedback.error *)
let syntax_builtins =
  [
    "string"; "number"; "boolean"; "any"; "unknown"; "never";
    "object"; "symbol"; "bigint"; "undefined"; "this"; "self";
    "super"; "console"; "Math"; "JSON"; "Promise"; "Array";
    "Object"; "String"; "Number"; "Boolean"; "Error"; "Map";
    "Set"; "Date"; "RegExp"; "globalThis"; "process"; "Buffer";
    "int"; "float"; "double"; "char"; "bool"; "long"; "short";
    "unsigned"; "size_t"; "i32"; "i64"; "u32"; "u64"; "f32";
    "f64"; "usize"; "isize"; "str"; "String"; "Vec"; "Option";
    "Result"; "Some"; "None"; "Ok"; "Err";
  ]

(* boolean / constant: number color *)
let syntax_constants =
  [
    "true"; "false"; "null"; "nil"; "True"; "False"; "None";
    "undefined"; "NaN"; "Infinity";
  ]

(* Fence info string -> canonical language (opentui <code
   filetype>: tree-sitter grammar chosen by the fence language;
   no/unknown language renders plain code-block text). *)
let normalize_syntax_lang = function
  | None -> None
  | Some raw ->
      let raw =
        match String.split_on_char ' ' (trim raw) with
        | first :: _ -> String.lowercase_ascii first
        | [] -> ""
      in
      let raw =
        match String.split_on_char '{' raw with
        | first :: _ -> first
        | [] -> raw
      in
      (match raw with
       | "" | "text" | "txt" | "plain" | "plaintext" | "none" -> None
       | "ts" | "tsx" | "typescript" -> Some "typescript"
       | "js" | "jsx" | "javascript" | "mjs" | "cjs" -> Some "javascript"
       | "py" | "python" | "python3" -> Some "python"
       | "sh" | "bash" | "zsh" | "shell" | "console" | "fish" -> Some "bash"
       | "ps1" | "powershell" | "pwsh" -> Some "powershell"
       | "yml" | "yaml" -> Some "yaml"
       | "json" | "jsonc" | "json5" -> Some raw
       | "md" | "markdown" | "mdx" -> Some "markdown"
       | "diff" | "patch" -> Some "diff"
       | "rs" | "rust" -> Some "rust"
       | "ml" | "ocaml" -> Some "ocaml"
       | "rb" | "ruby" -> Some "ruby"
       | "golang" | "go" -> Some "go"
       | "c" | "h" -> Some "c"
       | "cpp" | "c++" | "cc" | "cxx" | "hpp" -> Some "cpp"
       | "cs" | "csharp" -> Some "csharp"
       | "kt" | "kotlin" -> Some "kotlin"
       | "html" | "xml" | "svg" | "vue" | "svelte" -> Some "html"
       | "css" | "scss" | "less" -> Some raw
       | "sql" | "mysql" | "postgres" | "postgresql" | "sqlite" -> Some "sql"
       | "toml" | "ini" | "conf" | "dockerfile" | "makefile" | "make"
       | "lua" | "haskell" | "hs" | "java" | "php" | "swift" | "scala"
       | "r" | "julia" | "elixir" | "erlang" | "perl" | "vim" | "graphql"
       | "proto" | "protobuf" | "zig" | "nim" | "dart" | "groovy" ->
           Some raw
       | _ -> None)

let syntax_lang_keywords = function
  | Some "python" ->
      [ "and"; "as"; "assert"; "async"; "await"; "break"; "class";
        "continue"; "def"; "del"; "elif"; "else"; "except"; "finally";
        "for"; "from"; "global"; "if"; "import"; "in"; "is"; "lambda";
        "nonlocal"; "not"; "or"; "pass"; "raise"; "return"; "try";
        "while"; "with"; "yield"; "match"; "case" ]
  | Some ("bash" | "powershell") ->
      [ "if"; "then"; "else"; "elif"; "fi"; "for"; "while"; "until";
        "do"; "done"; "case"; "esac"; "function"; "return"; "local";
        "export"; "in"; "select"; "time"; "coproc" ]
  | Some ("javascript" | "typescript") ->
      [ "async"; "await"; "break"; "case"; "catch"; "class"; "const";
        "continue"; "debugger"; "default"; "delete"; "do"; "else";
        "export"; "extends"; "finally"; "for"; "function"; "if";
        "import"; "in"; "instanceof"; "let"; "new"; "of"; "return";
        "static"; "super"; "switch"; "this"; "throw"; "try"; "typeof";
        "var"; "void"; "while"; "yield"; "interface"; "type"; "enum";
        "namespace"; "declare"; "readonly"; "abstract"; "implements";
        "keyof"; "infer"; "satisfies"; "as"; "is"; "get"; "set" ]
  | Some "go" ->
      [ "break"; "case"; "chan"; "const"; "continue"; "default"; "defer";
        "else"; "fallthrough"; "for"; "func"; "go"; "goto"; "if";
        "import"; "interface"; "map"; "package"; "range"; "return";
        "select"; "struct"; "switch"; "type"; "var" ]
  | Some "rust" ->
      [ "as"; "async"; "await"; "break"; "const"; "continue"; "crate";
        "dyn"; "else"; "enum"; "extern"; "fn"; "for"; "if"; "impl";
        "in"; "let"; "loop"; "match"; "mod"; "move"; "mut"; "pub";
        "ref"; "return"; "self"; "static"; "struct"; "super"; "trait";
        "type"; "unsafe"; "use"; "where"; "while" ]
  | Some "ocaml" ->
      [ "and"; "as"; "assert"; "begin"; "class"; "constraint"; "do";
        "done"; "downto"; "else"; "end"; "exception"; "external";
        "for"; "fun"; "function"; "functor"; "if"; "in"; "include";
        "inherit"; "initializer"; "lazy"; "let"; "match"; "method";
        "module"; "mutable"; "new"; "nonrec"; "object"; "of"; "open";
        "or"; "private"; "rec"; "sig"; "struct"; "then"; "to"; "try";
        "type"; "val"; "virtual"; "when"; "while"; "with" ]
  | Some "sql" ->
      [ "select"; "from"; "where"; "insert"; "into"; "update"; "delete";
        "create"; "table"; "drop"; "alter"; "join"; "left"; "right";
        "inner"; "outer"; "on"; "group"; "by"; "order"; "limit";
        "offset"; "having"; "union"; "all"; "distinct"; "as"; "and";
        "or"; "not"; "null"; "primary"; "key"; "values"; "set";
        "case"; "when"; "then"; "else"; "end"; "between"; "like";
        "in"; "is"; "exists"; "index"; "view"; "begin"; "commit";
        "rollback"; "transaction" ]
  | Some "ruby" ->
      [ "alias"; "and"; "begin"; "break"; "case"; "class"; "def";
        "defined"; "do"; "else"; "elsif"; "end"; "ensure"; "for"; "if";
        "in"; "module"; "next"; "not"; "or"; "redo"; "rescue"; "retry";
        "return"; "self"; "super"; "then"; "undef"; "unless"; "until";
        "when"; "while"; "yield"; "require"; "attr_accessor" ]
  | Some "lua" ->
      [ "and"; "break"; "do"; "else"; "elseif"; "end"; "for";
        "function"; "goto"; "if"; "in"; "local"; "not"; "or"; "repeat";
        "return"; "then"; "until"; "while" ]
  | Some ("c" | "cpp" | "java" | "csharp" | "kotlin" | "swift"
         | "scala" | "php" | "dart" | "groovy" | "zig") ->
      syntax_keywords
  | Some _ -> syntax_keywords
  | None -> []

let rec syntax_line ?lang ~color ~theme line =
  let lang = normalize_syntax_lang lang in
  let syn = theme.Tui_theme.syntax in
  let md = theme.Tui_theme.markdown in
  let error_fg = theme.Tui_theme.text_feedback_error.base in
  let buf = Buffer.create (String.length line * 2) in
  let emit ?(bold = false) ?(italic = false) fg text =
    if text <> "" then
      Buffer.add_string buf
        (Tui_theme.style ~enabled:color ~fg ~bold ~italic text)
  in
  let n = String.length line in
  let is_ident_start c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c = '$'
    || Char.code c >= 0x80
  in
  let is_ident c = is_ident_start c || (c >= '0' && c <= '9') || c = '\''
  in
  (* previous significant word, for function-definition names *)
  let prev_word = ref "" in
  let prev_char = ref ' ' in
  let keywords = syntax_lang_keywords lang in
  let hash_comment =
    match lang with
    | Some
        ("python" | "bash" | "powershell" | "ruby" | "perl" | "yaml"
        | "toml" | "r" | "julia" | "elixir" | "makefile" | "make"
        | "dockerfile" | "ini" | "conf" | "vim") ->
        true
    | _ -> false
  in
  let slash_comment =
    match lang with
    | Some
        ("javascript" | "typescript" | "java" | "c" | "cpp" | "go"
        | "rust" | "php" | "swift" | "kotlin" | "scala" | "csharp"
        | "scss" | "less" | "jsonc" | "json5" | "dart" | "groovy"
        | "zig" | "proto" | "protobuf") ->
        true
    | _ -> false
  in
  let dash_comment =
    match lang with Some ("sql" | "lua" | "haskell" | "hs") -> true | _ -> false
  in
  let block_comment =
    match lang with
    | Some
        ("javascript" | "typescript" | "java" | "c" | "cpp" | "go"
        | "rust" | "php" | "swift" | "kotlin" | "scala" | "csharp"
        | "css" | "scss" | "less" | "sql" | "jsonc" | "json5" | "dart"
        | "groovy" | "zig" | "proto" | "protobuf") ->
        true
    | _ -> false
  in
  (* whole-line languages: diff hunks, markdown source, plain *)
  let whole_line =
    match lang with
    | None -> Some (md.code_block, false)
    | Some "diff" ->
        if starts_with "@@" line then
          Some (theme.Tui_theme.text_feedback_info.base, true)
        else if
          starts_with "diff " line || starts_with "index " line
          || starts_with "--- " line || starts_with "+++ " line
          || starts_with "Binary " line
        then Some (theme.Tui_theme.text_muted, true)
        else if starts_with "+" line then
          Some (theme.Tui_theme.text_feedback_success.base, false)
        else if starts_with "-" line then
          Some (theme.Tui_theme.text_feedback_error.base, false)
        else Some (md.code_block, false)
    | Some "markdown" ->
        let t = trim line in
        if starts_with "#" t then Some (md.heading, true)
        else if starts_with "```" t || starts_with "~~~" t then
          Some (theme.Tui_theme.text_muted, false)
        else if starts_with ">" t then Some (md.block_quote, false)
        else None
    | _ -> None
  in
  let rec go i =
    if i < n then
      let c = line.[i] in
      if
        (slash_comment && c = '/' && i + 1 < n && line.[i + 1] = '/')
        || (hash_comment && c = '#'
           && (i = 0 || line.[i - 1] = ' ' || line.[i - 1] = '\t'
              || lang = Some "bash"))
        || (dash_comment && c = '-' && i + 1 < n && line.[i + 1] = '-'
           && (i + 2 >= n || line.[i + 2] = ' ' || lang = Some "sql"))
        || (lang = Some "html" && c = '<'
           && starts_with "<!--" (String.sub line i (min 4 (n - i))))
      then
        let text = String.sub line i (n - i) in
        let fg, bold =
          if contains text "FIXME" || contains text "XXX" then
            (theme.Tui_theme.text_feedback_error.base, true)
          else if contains text "TODO" || contains text "HACK" then
            (theme.Tui_theme.text_feedback_warning.base, true)
          else if contains text "NOTE" then
            (theme.Tui_theme.text_feedback_info.base, true)
          else (syn.comment, false)
        in
        emit ~italic:true ~bold fg text
      else if block_comment && c = '/' && i + 1 < n && line.[i + 1] = '*' then begin
        let rec stop j =
          if j + 1 >= n then n
          else if line.[j] = '*' && line.[j + 1] = '/' then j + 2
          else stop (j + 1)
        in
        let j = stop (i + 2) in
        emit ~italic:true syn.comment (String.sub line i (j - i));
        prev_char := '/';
        go j
      end
      else if lang = Some "ocaml" && c = '(' && i + 1 < n && line.[i + 1] = '*' then begin
        let rec stop j =
          if j + 1 >= n then n
          else if line.[j] = '*' && line.[j + 1] = ')' then j + 2
          else stop (j + 1)
        in
        let j = stop (i + 2) in
        emit ~italic:true syn.comment (String.sub line i (j - i));
        prev_char := ')';
        go j
      end
      else if c = '"' || c = '\'' then begin
        let rec stop j =
          if j >= n then n
          else if line.[j] = '\\' then stop (j + 2)
          else if line.[j] = c then j + 1
          else stop (j + 1)
        in
        let j = stop (i + 1) in
        (* json/yaml/toml key string: property color, not string *)
        let string_fg =
          let rec after k =
            if k < n && (line.[k] = ' ' || line.[k] = '\t') then after (k + 1)
            else k
          in
          let k = after j in
          if
            (match lang with
             | Some ("json" | "jsonc" | "json5" | "yaml" | "toml") -> true
             | _ -> false)
            && k < n && (line.[k] = ':' || line.[k] = '=')
          then syn.variable
          else syn.string_
        in
        (* string.escape: keyword color inside the string *)
        let rec esc k =
          if k < j then
            if line.[k] = '\\' && k + 1 < j then begin
              emit syn.keyword (String.sub line k 2);
              esc (k + 2)
            end else begin
              let rec run m =
                if m < j && line.[m] <> '\\' then run (m + 1) else m
              in
              let m = run k in
              emit string_fg (String.sub line k (m - k));
              esc m
            end
        in
        esc i;
        prev_word := "";
        prev_char := c;
        go j
      end
      else if c = '`' && (lang = Some "javascript" || lang = Some "typescript") then begin
        (* template literal: string color, ${...} interpolation
           delimiters in operator color, inner code highlighted *)
        let rec scan j =
          if j >= n then begin
            emit syn.string_ (String.sub line i (n - i));
            n
          end
          else if line.[j] = '\\' then scan (j + 2)
          else if line.[j] = '`' then begin
            emit syn.string_ (String.sub line i (j + 1 - i));
            j + 1
          end
          else if line.[j] = '$' && j + 1 < n && line.[j + 1] = '{' then begin
            emit syn.string_ (String.sub line i (j - i));
            emit syn.operator "${";
            let rec depth k d =
              if k >= n then n
              else if line.[k] = '{' then depth (k + 1) (d + 1)
              else if line.[k] = '}' then
                if d = 1 then k else depth (k + 1) (d - 1)
              else depth (k + 1) d
            in
            let k = depth (j + 2) 1 in
            Buffer.add_string buf
              (syntax_line ?lang ~color ~theme
                 (String.sub line (j + 2) (k - j - 2)));
            if k < n then emit syn.operator "}";
            (* resume the literal after the interpolation *)
            let rest_start = min n (k + 1) in
            let rec scan2 m =
              if m >= n then begin
                emit syn.string_ (String.sub line rest_start (n - rest_start));
                n
              end
              else if line.[m] = '\\' then scan2 (m + 2)
              else if line.[m] = '`' then begin
                emit syn.string_
                  (String.sub line rest_start (m + 1 - rest_start));
                m + 1
              end
              else if line.[m] = '$' && m + 1 < n && line.[m + 1] = '{'
              then begin
                emit syn.string_
                  (String.sub line rest_start (m - rest_start));
                emit syn.operator "${";
                let k2 = depth (m + 2) 1 in
                Buffer.add_string buf
                  (syntax_line ?lang ~color ~theme
                     (String.sub line (m + 2) (k2 - m - 2)));
                if k2 < n then emit syn.operator "}";
                let rs = min n (k2 + 1) in
                let rec scan3 p =
                  if p >= n then begin
                    emit syn.string_ (String.sub line rs (n - rs));
                    n
                  end
                  else if line.[p] = '\\' then scan3 (p + 2)
                  else if line.[p] = '`' then begin
                    emit syn.string_ (String.sub line rs (p + 1 - rs));
                    p + 1
                  end
                  else scan3 (p + 1)
                in
                scan3 rs
              end
              else scan2 (m + 1)
            in
            scan2 rest_start
          end
          else scan (j + 1)
        in
        let j = scan (i + 1) in
        prev_word := "";
        prev_char := '`';
        go j
      end
      else if
        c >= '0' && c <= '9'
        || (c = '.' && i + 1 < n && line.[i + 1] >= '0'
           && line.[i + 1] <= '9' && !prev_char <> '.')
      then begin
        let rec stop j =
          if
            j < n
            && ((line.[j] >= '0' && line.[j] <= '9')
               || line.[j] = '.' || line.[j] = 'x' || line.[j] = 'X'
               || line.[j] = 'b' || line.[j] = 'o'
               || (line.[j] >= 'a' && line.[j] <= 'f')
               || (line.[j] >= 'A' && line.[j] <= 'F')
               || line.[j] = '_'
               || ((line.[j] = 'e' || line.[j] = 'E')
                  && j + 1 < n
                  && ((line.[j + 1] >= '0' && line.[j + 1] <= '9')
                     || line.[j + 1] = '+' || line.[j + 1] = '-'))
               || ((line.[j] = '+' || line.[j] = '-')
                  && j > i && (line.[j - 1] = 'e' || line.[j - 1] = 'E')))
          then stop (j + 1)
          else j
        in
        let j = stop i in
        (* a trailing '.' is member access, not part of the number *)
        let j = if j > i && line.[j - 1] = '.' then j - 1 else j in
        emit syn.number (String.sub line i (j - i));
        prev_word := "";
        prev_char := '0';
        go j
      end
      else if is_ident_start c then begin
        let rec stop j =
          if j < n && is_ident line.[j] then stop (j + 1) else j
        in
        let j = stop i in
        let word = String.sub line i (j - i) in
        let next_nonspace =
          let rec f k =
            if k < n && (line.[k] = ' ' || line.[k] = '\t') then f (k + 1)
            else if k < n then Some line.[k]
            else None
          in
          f j
        in
        let word_key =
          if lang = Some "sql" then String.lowercase_ascii word else word
        in
        let fg, italic, bold =
          if
            List.mem word_key
              [ "import"; "from"; "export"; "require"; "use"; "mod";
                "extern"; "package"; "include"; "open" ]
            && List.mem word_key keywords
          then (syn.keyword, false, false)
          else if
            List.mem word
              (match lang with
               | Some "python" -> [ "True"; "False"; "None" ]
               | Some ("json" | "jsonc" | "json5" | "javascript"
                      | "typescript") ->
                   [ "true"; "false"; "null"; "undefined"; "NaN";
                     "Infinity" ]
               | Some "ocaml" -> [ "true"; "false" ]
               | Some "ruby" -> [ "true"; "false"; "nil" ]
               | Some "lua" -> [ "true"; "false"; "nil" ]
               | Some "sql" -> []
               | _ -> syntax_constants)
            || (lang = Some "sql"
               && List.mem word_key [ "true"; "false"; "null" ])
          then (syn.number, false, false)
          else if
            (match lang with
             | Some ("javascript" | "typescript" | "java" | "c" | "cpp"
                    | "csharp" | "kotlin" | "swift" | "scala" | "go"
                    | "rust") ->
                 List.mem word syntax_builtins
             | Some "python" ->
                 List.mem word
                   [ "print"; "len"; "range"; "str"; "int"; "float";
                     "bool"; "list"; "dict"; "set"; "tuple"; "type";
                     "isinstance"; "super"; "self" ]
             | Some "ocaml" ->
                 List.mem word
                   [ "int"; "float"; "bool"; "char"; "string"; "unit";
                     "list"; "array"; "option"; "Some"; "None"; "Ok";
                     "Error" ]
             | _ -> false)
          then (error_fg, false, false)
          else if
            List.mem word_key [ "function"; "fn"; "def"; "func" ]
            && List.mem word_key keywords
          then (syn.function_, false, false)
          else if
            List.mem word_key
              [ "class"; "struct"; "enum"; "interface"; "trait";
                "type"; "impl"; "module"; "namespace" ]
            && List.mem word_key keywords
          then (syn.type_, true, true)
          else if List.mem word_key keywords then
            (syn.keyword, true, false)
          else if
            List.mem !prev_word
              [ "function"; "fn"; "def"; "func"; "class"; "struct"; "enum";
                "interface"; "trait"; "module"; "namespace"; "type" ]
          then
            if List.mem !prev_word [ "function"; "fn"; "def"; "func" ] then
              (syn.function_, false, false)
            else (syn.type_, false, true)
          else if !prev_char = '.' then (syn.variable, false, false)
          else if c >= 'A' && c <= 'Z' then (syn.type_, false, false)
          else if next_nonspace = Some ':' && !prev_char <> '?' then
            (syn.variable, false, false)
          else (syn.variable, false, false)
        in
        emit ~italic ~bold fg word;
        prev_word := word;
        prev_char := 'a';
        go j
      end
      else if
        c = '@' && i + 1 < n && is_ident_start line.[i + 1]
        && (match lang with
            | Some ("python" | "java" | "javascript" | "typescript"
                   | "csharp" | "kotlin" | "swift" | "scala" | "php"
                   | "rust") ->
                true
            | _ -> false)
      then begin
        (* attribute/annotation: feedback.warning *)
        let rec stop j =
          if j < n && is_ident line.[j] then stop (j + 1) else j
        in
        let j = stop (i + 1) in
        emit theme.Tui_theme.text_feedback_warning.base
          (String.sub line i (j - i));
        prev_word := "";
        prev_char := '@';
        go j
      end
      else if
        c = '$' && i + 1 < n
        && (is_ident_start line.[i + 1] || line.[i + 1] = '{')
        && (match lang with
            | Some ("bash" | "powershell" | "php" | "perl"
                   | "javascript" | "typescript" | "yaml" | "toml"
                   | "makefile" | "make" | "dockerfile") ->
                true
            | _ -> false)
      then begin
        let j =
          if line.[i + 1] = '{' then
            match String.index_from_opt line i '}' with
            | Some k -> k + 1
            | None -> n
          else
            let rec stop j =
              if j < n && is_ident line.[j] then stop (j + 1) else j
            in
            stop (i + 1)
        in
        emit syn.variable (String.sub line i (j - i));
        prev_word := "";
        prev_char := '$';
        go j
      end
      else if
        c = '<' && i + 1 < n
        && (is_ident_start line.[i + 1] || line.[i + 1] = '/')
        && contains line ">"
        && (match lang with
            | Some ("html" | "javascript" | "typescript" | "markdown") ->
                true
            | _ -> false)
      then begin
        (* tag: feedback.error, tag.attribute keyword, delimiters
           operator, attribute values string *)
        let rec scan j =
          if j < n && line.[j] <> '>' then
            if line.[j] = '"' || line.[j] = '\'' then begin
              let q = line.[j] in
              let rec stop k =
                if k >= n then n
                else if line.[k] = q then k + 1
                else stop (k + 1)
              in
              let k = stop (j + 1) in
              emit syn.string_ (String.sub line j (k - j));
              scan k
            end else if is_ident_start line.[j] then begin
              let rec stop k =
                if k < n && (is_ident line.[k] || line.[k] = '-') then
                  stop (k + 1)
                else k
              in
              let k = stop j in
              let word = String.sub line j (k - j) in
              let after =
                let rec f m =
                  if m < n && line.[m] = ' ' then f (m + 1) else m
                in
                f k
              in
              if after < n && line.[after] = '=' then
                emit syn.keyword word
              else
                emit theme.Tui_theme.text_feedback_error.base word;
              scan k
            end else begin
              emit syn.operator (String.make 1 line.[j]);
              scan (j + 1)
            end
          else j
        in
        emit syn.operator "<";
        let j = scan (i + 1) in
        if j < n then emit syn.operator ">";
        prev_word := "";
        prev_char := '>';
        go (min n (j + 1))
      end
      else if String.contains "+-*/%=<>!&|?:~^@" c then begin
        (* operator run: =>, ==, &&, ->, ::, ... *)
        let rec stop j =
          if j < n && String.contains "+-*/%=<>!&|?:~^" line.[j] then
            stop (j + 1)
          else j
        in
        let j = if c = '@' then i + 1 else stop i in
        emit syn.operator (String.sub line i (j - i));
        prev_word := "";
        prev_char := c;
        go j
      end
      else if String.contains ",;." c then begin
        emit syn.operator (String.make 1 c);
        prev_word := "";
        prev_char := c;
        go (i + 1)
      end
      else if String.contains "()[]{}" c then begin
        emit syn.punctuation (String.make 1 c);
        prev_word := "";
        prev_char := c;
        go (i + 1)
      end
      else begin
        emit md.code_block (String.make 1 c);
        if c <> ' ' && c <> '\t' then begin
          prev_word := "";
          prev_char := c
        end;
        go (i + 1)
      end
  in
  (match whole_line with
   | Some (fg, bold) -> emit ~bold fg line
   | None -> go 0);
  Buffer.contents buf

let heading_level line =
  let indent =
    let rec go i =
      if i < String.length line && line.[i] = ' ' && i < 3 then go (i + 1)
      else i
    in
    go 0
  in
  let rec count i =
    if i < String.length line && line.[i] = '#' then count (i + 1) else i
  in
  let level = count indent - indent in
  if
    level >= 1 && level <= 6
    && (String.length line = indent + level
       || line.[indent + level] = ' '
       || line.[indent + level] = '\t')
  then
    let raw =
      trim
        (String.sub line (indent + level)
           (String.length line - indent - level))
    in
    (* closing sequence of #'s is concealed *)
    let raw =
      let len = String.length raw in
      let rec hashes i =
        if i >= 0 && raw.[i] = '#' then hashes (i - 1) else i
      in
      let e = hashes (len - 1) in
      if e < len - 1 && e >= 0 && raw.[e] = ' ' then trim (String.sub raw 0 e)
      else raw
    in
    Some (level, raw)
  else None

(* thematic break: ---, ***, ___, - - -, * * * (3+ of the same
   marker, spaces allowed between) *)
let is_hr line =
  let t = trim line in
  let n = String.length t in
  if n < 3 then false
  else
    let marker = t.[0] in
    if marker <> '-' && marker <> '*' && marker <> '_' then false
    else
      let rec go i count =
        if i >= n then count >= 3
        else if t.[i] = marker then go (i + 1) (count + 1)
        else if t.[i] = ' ' || t.[i] = '\t' then go (i + 1) count
        else false
      in
      go 0 0

(* setext heading underline: === (h1) / --- (h2) under a paragraph *)
let setext_level line =
  let t = trim line in
  let n = String.length t in
  if n = 0 then None
  else if t.[0] = '=' && String.for_all (fun c -> c = '=') t then Some 1
  else if t.[0] = '-' && String.for_all (fun c -> c = '-') t then Some 2
  else None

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
  then Some (indent, `Bullet rest.[0], String.sub rest 2 (String.length rest - 2))
  else
    let rec digits i =
      if i < String.length rest && rest.[i] >= '0' && rest.[i] <= '9' then
        digits (i + 1)
      else i
    in
    let d = digits 0 in
    if
      d > 0 && d <= 9 && d + 1 < String.length rest
      && (rest.[d] = '.' || rest.[d] = ')') && rest.[d + 1] = ' '
    then
      Some
        ( indent,
          `Number (String.sub rest 0 (d + 1)),
          String.sub rest (d + 2) (String.length rest - d - 2) )
    else None

(* --- GFM table (tableOptions style:"grid", cellPaddingX:1,
   borderColor: theme.border.base) --- *)

type table_align = Align_left | Align_center | Align_right

(* split a table row into cells on unescaped pipes outside code
   spans; leading/trailing pipe optional *)
let split_table_row line =
  let t = trim line in
  let n = String.length t in
  let cells = ref [] in
  let buf = Buffer.create 32 in
  let rec go i in_code =
    if i >= n then begin
      cells := Buffer.contents buf :: !cells
    end
    else if t.[i] = '\\' && i + 1 < n && t.[i + 1] = '|' then begin
      Buffer.add_string buf "\\|";
      go (i + 2) in_code
    end
    else if t.[i] = '`' then begin
      Buffer.add_char buf '`';
      go (i + 1) (not in_code)
    end
    else if t.[i] = '|' && not in_code then begin
      cells := Buffer.contents buf :: !cells;
      Buffer.clear buf;
      go (i + 1) in_code
    end
    else begin
      Buffer.add_char buf t.[i];
      go (i + 1) in_code
    end
  in
  go 0 false;
  let cells = List.rev !cells in
  let cells =
    match cells with
    | first :: rest when trim first = "" && starts_with "|" t -> rest
    | _ -> cells
  in
  let cells =
    match List.rev cells with
    | last :: rest
      when trim last = "" && n > 0 && t.[n - 1] = '|'
           && not (n > 1 && t.[n - 2] = '\\') ->
        List.rev rest
    | _ -> cells
  in
  map_tail trim cells

(* delimiter row | --- | :---: | ---: | -> alignments *)
let table_delimiter line =
  if not (contains line "-") then None
  else
    let cells = split_table_row line in
    let parse cell =
      let c = trim cell in
      let len = String.length c in
      if len = 0 then None
      else
        let left = c.[0] = ':' in
        let right = len > 1 && c.[len - 1] = ':' in
        let core =
          String.sub c (if left then 1 else 0)
            (len - (if left then 1 else 0) - if right then 1 else 0)
        in
        if core <> "" && String.for_all (fun ch -> ch = '-') core then
          Some
            (if left && right then Align_center
             else if right then Align_right
             else Align_left)
        else None
    in
    let rec go acc = function
      | [] -> Some (List.rev acc)
      | cell :: rest -> (
          match parse cell with
          | Some a -> go (a :: acc) rest
          | None -> None)
    in
    match cells with [] -> None | _ -> go [] cells

let render_table ~color ~theme ~mode ~base_fg ~width header aligns rows =
  let md = theme.Tui_theme.markdown in
  let cols = List.length aligns in
  let normalize cells =
    let rec go i acc = function
      | [] -> if i >= cols then List.rev acc else go (i + 1) ("" :: acc) []
      | cell :: rest ->
          if i >= cols then List.rev acc else go (i + 1) (cell :: acc) rest
    in
    go 0 [] cells
  in
  let header = normalize header in
  let rows = map_tail normalize rows in
  let plain cell =
    inline_markdown ~color:false ~theme ~mode ~base_fg cell
  in
  let natural =
    Array.init cols (fun i ->
        List.fold_left
          (fun acc row -> max acc (Tui.text_width (plain (List.nth row i))))
          (Tui.text_width (plain (List.nth header i)))
          rows)
  in
  (* inner column width includes cellPaddingX 1 on both sides;
     the grid fills the available width: extra space is shared
     equally (first columns take the remainder), a too-wide table
     shrinks columns proportionally to their natural width *)
  let borders = cols + 1 in
  let available = max (cols * 3 + borders) width in
  let inner_total = available - borders in
  let natural_inner =
    Array.map (fun w -> w + 2) natural
  in
  let natural_total = Array.fold_left ( + ) 0 natural_inner in
  let inner =
    if natural_total <= inner_total then begin
      let extra = inner_total - natural_total in
      let share = extra / cols and rem = extra mod cols in
      Array.mapi
        (fun i w -> w + share + if i < rem then 1 else 0)
        natural_inner
    end
    else begin
      let scaled =
        Array.map
          (fun w -> max 3 (w * inner_total / natural_total))
          natural_inner
      in
      (* fix rounding drift on the widest columns *)
      let total = ref (Array.fold_left ( + ) 0 scaled) in
      let guard = ref 0 in
      while !total > inner_total && !guard < 10000 do
        incr guard;
        let widest = ref 0 in
        Array.iteri
          (fun i w -> if w > scaled.(!widest) then widest := i)
          scaled;
        if scaled.(!widest) > 3 then begin
          scaled.(!widest) <- scaled.(!widest) - 1;
          decr total
        end
        else total := inner_total
      done;
      let guard = ref 0 in
      while !total < inner_total && !guard < 10000 do
        incr guard;
        let widest = ref 0 in
        Array.iteri
          (fun i w -> if w > scaled.(!widest) then widest := i)
          scaled;
        scaled.(!widest) <- scaled.(!widest) + 1;
        incr total
      done;
      scaled
    end
  in
  let border_fg = theme.Tui_theme.border_base in
  let border_line left mid right =
    styled ~color border_fg
      (left
      ^ String.concat mid
          (Array.to_list
             (Array.map
                (fun w -> String.concat "" (List.init w (fun _ -> "─")))
                inner))
      ^ right)
  in
  let render_row ~header_row cells =
    let wrapped_cells =
      mapi_tail
        (fun i cell ->
          let content_w = max 1 (inner.(i) - 2) in
          let rendered =
            if header_row then
              inline_markdown ~bold_base:true ~color ~theme ~mode
                ~base_fg:md.heading cell
            else inline_markdown ~color ~theme ~mode ~base_fg cell
          in
          wrap_styled content_w rendered)
        cells
    in
    let height =
      List.fold_left (fun acc l -> max acc (List.length l)) 1 wrapped_cells
    in
    List.init height (fun r ->
        let parts =
          mapi_tail
            (fun i lines ->
              let content_w = max 1 (inner.(i) - 2) in
              let text =
                if r < List.length lines then List.nth lines r else ""
              in
              let visible = visible_width text in
              let pad = max 0 (content_w - visible) in
              let left_pad, right_pad =
                match List.nth aligns i with
                | Align_left -> (0, pad)
                | Align_right -> (pad, 0)
                | Align_center -> (pad / 2, pad - pad / 2)
              in
              " " ^ String.make left_pad ' ' ^ text
              ^ String.make right_pad ' ' ^ " ")
            wrapped_cells
        in
        styled ~color border_fg "│"
        ^ String.concat (styled ~color border_fg "│") parts
        ^ styled ~color border_fg "│")
  in
  let separator = border_line "├" "┼" "┤" in
  [ border_line "┌" "┬" "┐" ]
  @ render_row ~header_row:true header
  @ concat_map_tail
      (fun row -> separator :: render_row ~header_row:false row)
      rows
  @ [ border_line "└" "┴" "┘" ]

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
  mutable cn_ref : bool;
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

(* Clock/second-chance LRU: a hit only sets the referenced
   flag (no relink, no allocation -- promoting on every hit
   relinked the whole history list every frame and allocated
   option blocks per message). Eviction gives referenced nodes
   a second chance by moving them to the head and clearing the
   flag, so the visible/recent transcript window survives and
   only cold history re-renders. *)
let cache_find cache key =
  match Hashtbl.find_opt cache.bc_table key with
  | None -> None
  | Some node ->
      node.cn_ref <- true;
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
         node.cn_ref <- true
     | None ->
         let node =
           {
             cn_key = key;
             cn_value = value;
             cn_size = size;
             cn_prev = None;
             cn_next = None;
             cn_ref = true;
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
      | Some node when node.cn_ref && cache.bc_head != Some node ->
          (* second chance: referenced since last sweep *)
          node.cn_ref <- false;
          cache_unlink cache node;
          cache_push_head cache node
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
  bounded_cache ~entry_cap:16384
    ~byte_cap:
      (Gc_policy.by_tier ~full:8192 ~t128:3072 ~t64:1024 ~t32:384 ()
      * 1024)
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
  (* fence state: (marker char, opening run length, info-string
     language); the language selects the syntax grammar, as
     opentui markdown passes it to <code filetype> *)
  let fence_open line =
    let t = trim line in
    let n = String.length t in
    if n >= 3 && (t.[0] = '`' || t.[0] = '~') then
      let rec run i =
        if i < n && t.[i] = t.[0] then run (i + 1) else i
      in
      let count = run 0 in
      (* a backtick fence's info string may not contain backticks *)
      if count >= 3 && not (t.[0] = '`' && contains (String.sub t count (n - count)) "`")
      then
        let info = trim (String.sub t count (n - count)) in
        Some (t.[0], count, if info = "" then None else Some info)
      else None
    else None
  in
  let fence_close (marker, count, _lang) line =
    let t = trim line in
    let n = String.length t in
    n >= count
    && String.for_all (fun c -> c = marker) t
  in
  let heading_lines level heading =
    let shown =
      match mode with
      | Rendered ->
          inline_markdown ~bold_base:true             ~underline_base:(level = 1) ~color ~theme ~mode
            ~base_fg:md.heading heading
      | Source ->
          Tui_theme.style ~enabled:color ~fg:md.heading ~bold:true
            ~underline:(level = 1)
            (String.make level '#' ^ " " ^ heading)
    in
    wrap_styled width shown
  in
  (* state: fence, previous line blank (indented code / setext),
     last paragraph (source, rendered line count) for setext *)
  (* HTML block (CommonMark types 1/2/6): verbatim source until
     blank line (type 6) or closing marker (pre/script/style/
     textarea/comment); markdown inside is not parsed *)
  let html_block_tags =
    [ "address"; "article"; "aside"; "base"; "basefont"; "blockquote";
      "body"; "caption"; "center"; "col"; "colgroup"; "dd"; "details";
      "dialog"; "dir"; "div"; "dl"; "dt"; "fieldset"; "figcaption";
      "figure"; "footer"; "form"; "frame"; "frameset"; "h1"; "h2"; "h3";
      "h4"; "h5"; "h6"; "head"; "header"; "hr"; "html"; "iframe";
      "legend"; "li"; "link"; "main"; "menu"; "menuitem"; "nav";
      "noframes"; "ol"; "optgroup"; "option"; "p"; "param"; "section";
      "source"; "summary"; "table"; "tbody"; "td"; "tfoot"; "th";
      "thead"; "title"; "tr"; "track"; "ul" ]
  in
  let html_block_start line =
    let t = trim line in
    let lower = String.lowercase_ascii t in
    if starts_with "<!--" t then
      if contains t "-->" then None else Some "-->"
    else if
      List.exists
        (fun tag ->
          starts_with ("<" ^ tag) lower || starts_with ("</" ^ tag) lower)
        [ "pre"; "script"; "style"; "textarea" ]
    then
      let tag =
        List.find
          (fun tag ->
            starts_with ("<" ^ tag) lower || starts_with ("</" ^ tag) lower)
          [ "pre"; "script"; "style"; "textarea" ]
      in
      if contains lower ("</" ^ tag) then None else Some ("</" ^ tag)
    else if
      List.exists
        (fun tag ->
          let open_ = "<" ^ tag and close = "</" ^ tag in
          (starts_with open_ lower
           && (String.length lower = String.length open_
               || String.contains " \t/>"
                    lower.[String.length open_]))
          || starts_with close lower)
        html_block_tags
    then Some ""
    else None
  in
  (* Paragraph soft-wrap reflow (CommonMark/opentui markdown):
     consecutive paragraph lines are one paragraph -- soft line
     breaks become spaces and the whole paragraph wraps at the
     width, instead of each source line wrapping on its own.
     Hard breaks (trailing backslash / two spaces) keep their
     line boundary. Source mode stays verbatim per line. *)
  let is_ref_def line =
    let t = trim line in
    starts_with "[" t && contains t "]:"
  in
  let is_para_line line =
    let t = trim line in
    t <> "" && fence_open line = None && heading_level line = None
    && not (is_hr line) && list_item line = None
    && setext_level line = None && not (starts_with ">" t)
    && not (is_ref_def line)
  in
  let is_table_start line rest =
    contains line "|"
    &&
    match rest with
    | delim :: _ -> (
        match table_delimiter delim with
        | Some aligns ->
            List.length (split_table_row line) = List.length aligns
        | None -> false)
    | [] -> false
  in
  let hard_break line =
    let len = String.length line in
    (len >= 2 && line.[len - 1] = ' ' && line.[len - 2] = ' ')
    || (len >= 1 && line.[len - 1] = '\\'
       && not (len >= 2 && line.[len - 2] = '\\'))
  in
  let para_segment_text lines =
    lines
    |> map_tail (fun line ->
           let t = trim line in
           let len = String.length t in
           if len >= 1 && t.[len - 1] = '\\'
              && not (len >= 2 && t.[len - 2] = '\\')
           then trim (String.sub t 0 (len - 1))
           else t)
    |> List.filter (fun t -> t <> "")
    |> String.concat " "
  in
  let render_paragraph lines =
    (* split at hard breaks, reflow each segment. Rendered
       segments go through the same bounded line cache as single
       lines: a completed paragraph is immutable, and re-running
       inline_markdown + wrap_styled over the merged paragraph on
       every frame was the dominant allocation source in long
       transcripts (tens of MB per frame, GC pressure spikes on
       send/stream). Returns lines plus the joined segment text
       (setext source) so callers do not recompute it. *)
    let rec segments acc cur = function
      | [] -> List.rev (List.rev cur :: acc)
      | line :: rest ->
          if hard_break line then
            segments (List.rev (line :: cur) :: acc) [] rest
          else segments acc (line :: cur) rest
    in
    let rendered_segments =
      map_tail
        (fun segment ->
          let text = para_segment_text segment in
          if text = "" then (text, [])
          else
            let cache_key = key_prefix ^ "para|" ^ text in
            match cache_find markdown_line_cache cache_key with
            | Some entry when entry.ml_theme == theme -> (text, entry.ml_lines)
            | _ ->
                let rendered =
                  wrap_styled width
                    (inline_markdown ~color ~theme ~mode ~base_fg text)
                in
                if String.length text <= 262144 then
                  cache_put markdown_line_cache cache_key
                    { ml_theme = theme; ml_lines = rendered; ml_fence = false };
                (text, rendered))
        (segments [] [] lines)
    in
    ( concat_map_tail snd rendered_segments,
      String.concat " "
        (List.filter (fun t -> t <> "") (map_tail fst rendered_segments)) )
  in
  let rec go_html terminator acc = function
    | [] -> List.rev acc
    | line :: rest ->
        if terminator = "" && trim line = "" then
          go None true None ("" :: acc) rest
        else
          let rendered = styled ~color base_fg (Tui.truncate width line) in
          if terminator <> "" && contains (String.lowercase_ascii line) terminator
          then go None false None (rendered :: acc) rest
          else go_html terminator (rendered :: acc) rest
  and go fence prev_blank last_para acc = function
    | [] -> List.rev acc
    | line :: rest -> (
        match fence with
        | Some f ->
            if fence_close f line then
              go None false None
                (List.rev_append
                   (match mode with
                    | Rendered -> []
                    | Source -> [ styled ~color md.code line ])
                   acc)
                rest
            else
              let _, _, lang = f in
              go fence false None
                (syntax_line ?lang ~color ~theme (Tui.truncate width line)
                 :: acc)
                rest
        | None when prev_blank && html_block_start line <> None -> (
            match html_block_start line with
            | Some terminator ->
                let rendered =
                  styled ~color base_fg (Tui.truncate width line)
                in
                if
                  terminator <> ""
                  && contains (String.lowercase_ascii line) terminator
                then go None false None (rendered :: acc) rest
                else go_html terminator (rendered :: acc) rest
            | None -> go_line prev_blank acc line rest)
        | None
          when mode = Rendered && is_para_line line
               && not (prev_blank && starts_with "    " line)
               && not (is_table_start line rest)
               &&
               (match rest with
                | next :: next_rest ->
                    is_para_line next
                    && not (is_table_start next next_rest)
                | [] -> false) ->
            let rec collect acc = function
              | next :: next_rest
                when is_para_line next
                     && not (is_table_start next next_rest) ->
                  collect (next :: acc) next_rest
              | remaining -> (List.rev acc, remaining)
            in
            let para_lines, remaining = collect [ line ] rest in
            let rendered, para_text = render_paragraph para_lines in
            go None false
              (Some (para_text, List.length rendered))
              (List.rev_append rendered acc) remaining
        | None -> (
            (* GFM table: header row + delimiter row *)
            let table =
              if contains line "|" then
                match rest with
                | delim :: _ -> (
                    match table_delimiter delim with
                    | Some aligns
                      when List.length (split_table_row line)
                           = List.length aligns ->
                        Some aligns
                    | _ -> None)
                | [] -> None
              else None
            in
            match table with
            | Some aligns ->
                let rec collect rows = function
                  | row :: tl
                    when trim row <> "" && fence_open row = None
                         && heading_level row = None && not (is_hr row) ->
                      collect (split_table_row row :: rows) tl
                  | remaining -> (List.rev rows, remaining)
                in
                let rows, remaining =
                  match rest with
                  | _delim :: tl -> collect [] tl
                  | [] -> ([], [])
                in
                let rendered =
                  render_table ~color ~theme ~mode ~base_fg ~width
                    (split_table_row line) aligns rows
                in
                go None false None (List.rev_append rendered acc) remaining
            | None -> (
                match (setext_level line, last_para) with
                | Some level, Some (para_source, para_count)
                  when not prev_blank ->
                    (* replace the paragraph rendering with a heading *)
                    let rec drop k = function
                      | _ :: tl when k > 0 -> drop (k - 1) tl
                      | l -> l
                    in
                    let acc = drop para_count acc in
                    go None false None
                      (List.rev_append (heading_lines level para_source) acc)
                      rest
                | _ ->
                    go_line prev_blank acc line rest)))
  and go_line prev_blank acc line rest =
    let cache_key = key_prefix ^ (if prev_blank then "b|" else "0|") ^ line in
    match cache_find markdown_line_cache cache_key with
    | Some entry when entry.ml_theme == theme ->
        (* cached entry's fence flag: a fence opener line renders
           to [] / source line and flips state; reconstruct it *)
        let fence = fence_open line in
        let blank = trim line = "" in
        let para =
          if
            fence = None && not blank && heading_level line = None
            && not (is_hr line) && list_item line = None
            && not (starts_with ">" (trim line))
          then Some (trim line, List.length entry.ml_lines)
          else None
        in
        go fence blank para (List.rev_append entry.ml_lines acc) rest
    | _ ->
        let finish fence blank para rendered =
          if String.length line <= 1024 && fence = None then
            cache_put markdown_line_cache cache_key
              { ml_theme = theme; ml_lines = rendered; ml_fence = false };
          go fence blank para (List.rev_append rendered acc) rest
        in
        let t = trim line in
        match fence_open line with
        | Some f ->
            finish (Some f) false None
              (match mode with
               | Rendered -> []
               | Source -> [ styled ~color md.code line ])
        | None ->
            if t = "" then finish None true None [ "" ]
            else
              match heading_level line with
              | Some (level, heading) ->
                  finish None false None (heading_lines level heading)
              | None ->
                  if is_hr line then
                    (* thematic break spans the full width in the
                       base text color (fixture U.4c) *)
                    finish None false None
                      [
                        styled ~color base_fg
                          (String.concat ""
                             (List.init width (fun _ -> "─")));
                      ]
                  else if starts_with ">" t then
                    let rec levels s =
                      if starts_with ">" s then
                        let inner =
                          trim (String.sub s 1 (String.length s - 1))
                        in
                        let depth, text = levels inner in
                        (depth + 1, text)
                      else (0, s)
                    in
                    let depth, inner = levels t in
                    let prefix =
                      String.concat ""
                        (List.init depth (fun _ -> "│ "))
                    in
                    let shown =
                      match mode with
                      | Rendered ->
                          inline_markdown ~italic_base:true ~color ~theme
                            ~mode ~base_fg:md.block_quote inner
                      | Source ->
                          inline_markdown ~italic_base:true ~color ~theme
                            ~mode ~base_fg:md.block_quote t
                    in
                    let avail = max 1 (width - Tui.text_width prefix) in
                    let wrapped = wrap_styled avail shown in
                    finish None false None
                      (map_tail
                         (fun l ->
                           styled ~color md.block_quote prefix ^ l)
                         wrapped)
                  else
                    match list_item line with
                    | Some (indent, kind, item) ->
                        let marker =
                          match kind with
                          | `Bullet c -> String.make 1 c ^ " "
                          | `Number label -> label ^ " "
                        in
                        (* task list: - [ ] / - [x]; unchecked in
                           text.muted, checked in feedback.success
                           (markup.list.unchecked/checked) *)
                        let task, item =
                          if
                            (match kind with `Bullet _ -> true | `Number _ -> false) && String.length item >= 4
                            && item.[0] = '[' && item.[2] = ']'
                            && item.[3] = ' '
                            && (item.[1] = ' ' || item.[1] = 'x'
                               || item.[1] = 'X')
                          then
                            ( Some item.[1],
                              String.sub item 4 (String.length item - 4) )
                          else (None, item)
                        in
                        let prefix = String.make indent ' ' in
                        let task_text, task_w =
                          match task with
                          | Some ' ' ->
                              ( styled ~color theme.Tui_theme.text_muted
                                  "[ ] ",
                                4 )
                          | Some _ ->
                              ( styled ~color
                                  theme.Tui_theme.text_feedback_success
                                    .base "[x] ",
                                4 )
                          | None -> ("", 0)
                        in
                        let avail =
                          max 1
                            (width - indent - Tui.text_width marker - task_w)
                        in
                        let wrapped =
                          wrap_styled avail
                            (inline_markdown ~color ~theme ~mode ~base_fg
                               item)
                        in
                        let rendered =
                          mapi_tail
                            (fun i l ->
                              if i = 0 then
                                prefix
                                ^ styled ~color md.list_item marker
                                ^ task_text ^ l
                              else
                                prefix
                                ^ String.make
                                    (Tui.text_width marker + task_w)
                                    ' '
                                ^ l)
                            wrapped
                        in
                        finish None false None rendered
                    | None ->
                        if
                          prev_blank && starts_with "    " line
                          && t <> ""
                        then
                          (* indented code block *)
                          finish None false None
                            [
                              syntax_line ~color ~theme
                                (Tui.truncate width
                                   (String.sub line 4
                                      (String.length line - 4)));
                            ]
                        else
                          let line =
                            (* hard break: trailing backslash concealed *)
                            let len = String.length line in
                            if
                              mode = Rendered && len >= 1
                              && line.[len - 1] = '\\'
                              && not (len >= 2 && line.[len - 2] = '\\')
                            then String.sub line 0 (len - 1)
                            else line
                          in
                          let rendered =
                            wrap_styled width
                              (inline_markdown ~color ~theme ~mode
                                 ~base_fg line)
                          in
                          finish None false
                            (Some (t, List.length rendered))
                            rendered
  in
  go None true None [] lines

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
  let rows =
    (* patch-diff.tsx: only hunks after the first get a header
       row; DiffRenderable does not render @@ itself *)
    let seen_hunk = ref false in
    parse_diff patch
    |> List.filter (function
         | Hunk _ ->
             if !seen_hunk then true
             else begin
               seen_hunk := true;
               false
             end
         | _ -> true)
  in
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
let reasoning_content text =
  (* message-parts.tsx: only the first [REDACTED] is stripped *)
  let pattern = "[REDACTED]" in
  let plen = String.length pattern and tlen = String.length text in
  let rec find i =
    if i + plen > tlen then None
    else if String.sub text i plen = pattern then Some i
    else find (i + 1)
  in
  trim
    (match find 0 with
     | None -> text
     | Some i ->
         String.sub text 0 i
         ^ String.sub text (i + plen) (tlen - i - plen))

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
    ?(animations = not (Gc_policy.minimal_ui ())) ?(frame = 0) ?message_completed ?message_created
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
    ?(animations = not (Gc_policy.minimal_ui ())) ?(frame = 0) ?message_completed ?message_created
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
    ?(animations = not (Gc_policy.minimal_ui ())) ?(frame = 0) ?(spinner = false) ?(failed = false)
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
  (* util/collapse-tool-output.ts: overflow keeps the tail,
     prefixed with "(N earlier lines)" *)
  let lines = String.split_on_char '\n' output in
  let total = List.length lines in
  if total <= max_lines then lines
  else
    let keep = max 1 (max_lines - 1) in
    let earlier = total - keep in
    Printf.sprintf "(%d earlier line%s)" earlier
      (if earlier = 1 then "" else "s")
    :: filteri_tail (fun i _ -> i >= earlier) lines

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
    ?(animations = not (Gc_policy.minimal_ui ())) ?(frame = 0) ?(error_expanded = false)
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
                     (* ShellDisplay box gap=1 *)
                     ("", "")
                     :: (collapse_output out 10
                         |> plain_body ~color ~theme
                              ~fg:theme.Tui_theme.text_muted)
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
       | "question" -> (
           (* Question: with metadata.answers, a "# Questions"
              block of muted question + base answer per item *)
           let questions =
             match List.assoc_opt "questions" input with
             | Some (Message.Array items) ->
                 List.map
                   (function
                     | Message.Object fields ->
                         Option.value
                           (json_string fields "question")
                           ~default:""
                     | _ -> "")
                   items
             | _ -> []
           in
           let answers =
             match List.assoc_opt "answers" metadata with
             | Some (Message.Array items) ->
                 Some
                   (List.map
                      (function
                        | Message.Array values ->
                            List.filter_map
                              (function
                                | Message.String value -> Some value
                                | _ -> None)
                              values
                        | Message.String value -> [ value ]
                        | _ -> [])
                      items)
             | _ -> None
           in
           match answers with
           | Some answers ->
               let body =
                 questions
                 |> List.mapi (fun index question ->
                        let answer =
                          match List.nth_opt answers index with
                          | Some (_ :: _ as values) ->
                              String.concat ", " values
                          | _ -> "(no answer)"
                        in
                        (if index = 0 then [] else [ ("", "") ])
                        @ [
                            ( question,
                              styled ~color theme.Tui_theme.text_muted
                                question );
                            ( answer,
                              styled ~color theme.Tui_theme.text_base
                                answer );
                          ])
                 |> concat_tail
               in
               block_tool_lines ~color ~theme ~width
                 (( "# Questions",
                    styled ~color theme.Tui_theme.text_base
                      "# Questions" )
                  :: ("", "") :: body)
           | None ->
               let count = List.length questions in
               row ~icon:"→" ~pending:"Asking questions…"
                 ~complete:(count > 0)
                 (Printf.sprintf "Asked %d question%s" count
                    (if count <> 1 then "s" else "")))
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
  | Message.Assistant
      { base = msg_base; agent; model; error; retry; _ } ->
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
        | Some e when not interrupted && retry = None ->
            [ "   "
              ^ styled ~color theme.Tui_theme.text_feedback_error.base
                  ("Error: "
                  ^ if e.message = "" then "Unknown error" else e.message);
              "" ]
        | _ -> []
      in
      let retry_lines =
        match retry with
        | Some retry ->
            let seconds =
              max 0
                (Int64.to_int
                   (Int64.div
                      (Int64.sub retry.at (Message.now_ms ()))
                      1000L))
            in
            [
              "   "
              ^ styled ~color
                  theme.Tui_theme.text_feedback_warning.base
                  (Printf.sprintf
                     "\u{26a0} %s \u{00b7} attempt %d \u{00b7} %s"
                     (if seconds > 0 then
                        Printf.sprintf "Retrying in %ds" seconds
                      else "Retry due")
                     retry.attempt retry.error.message);
              "";
            ]
        | None -> []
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
      append_tail (append_tail error_lines retry_lines) [ footer ]
  | _ -> []

(* config session.thinking defaults to "hide"
   (routes/session/index.tsx thinkingMode) *)
let reasoning_group_key message_id index =
  message_id ^ ":" ^ string_of_int index

let message_lines_flat ?(color = true) ?(theme = Tui_theme.default)
    ?(thinking = Hide) ?(tps = true) ?(expanded_reasoning = false)
    ?(expanded_groups = []) ?(markdown = Rendered)
    ?(animations = not (Gc_policy.minimal_ui ())) ?(frame = 0) ?(agent_index = 0) ?model_name
    ?duration ?tokens_per_second ?copy_icon ?diff_view ?diff_wrap
    ?(pending = false) ~width (message : Message.t) =
  match message with
  | Message.User _ ->
      user_lines ~color ~theme ~agent_index ~pending ~width message
  | Message.Assistant
      { content; base; time_completed; finish; error; retry; _ } ->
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
      (* rows.ts: footer row only for terminal steps
         (finish not tool-calls/unknown, or error) or retry *)
      let terminal =
        error <> None
        || match finish with
           | Some ("tool-calls" | "unknown") -> false
           | Some _ -> true
           | None -> false
      in
      if terminal || retry <> None then
        append_tail parts
          (append_tail
             (if parts = [] then [] else [ "" ])
             (assistant_footer_lines ~color ~theme ~agent_index
                ?model_name
                ?tokens_per_second:
                  (if tps then tokens_per_second else None)
                ?duration ?copy_icon ~width message))
      else parts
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
  | Message.Synthetic { base; description; _ } ->
      (* SessionNoticeMessageV2: background completions render
         "↳ Shell finished · <command>" (info; error red,
         cancelled warning), other synthetics the Notice row. *)
      let metadata = Option.value base.Message.metadata ~default:[] in
      let meta key =
        match List.assoc_opt key metadata with
        | Some (Message.String value) -> Some value
        | _ -> None
      in
      let text = Option.value description ~default:"" in
      (match meta "source" with
       | Some (("subagent" | "shell" | "codemode") as source) ->
           let state = meta "state" in
           let actor =
             match source with
             | "shell" -> "Shell"
             | "codemode" -> "Script"
             | _ -> titlecase (Option.value (meta "agent") ~default:"Subagent")
           in
           let status =
             match state with
             | Some "completed" -> "finished"
             | Some "error" -> "failed"
             | Some other -> other
             | None -> "finished"
           in
           let heading =
             (if state = Some "completed" || state = None then "↳ " else "! ")
             ^ actor ^ " " ^ status
           in
           let description =
             match source with
             | "codemode" -> Option.value (meta "jobID") ~default:""
             | "shell" ->
                 text |> String.split_on_char '\n'
                 |> List.map trim |> List.filter (fun l -> l <> "")
                 |> String.concat " "
             | _ -> text
           in
           let suffix =
             if description = "" then ""
             else
               Tui.truncate
                 (max 0 (width - 3 - Tui.text_width heading))
                 (" · " ^ description)
           in
           let fg =
             match state with
             | Some "error" -> theme.Tui_theme.text_feedback_error.base
             | Some "cancelled" -> theme.Tui_theme.text_feedback_warning.base
             | _ -> theme.Tui_theme.text_feedback_info.base
           in
           [
             "   " ^ styled ~color fg heading
             ^ styled ~color theme.Tui_theme.text_muted suffix;
           ]
       | _ ->
           if text = "" then []
           else
             inline_tool_row ~color ~theme
               ~icon:(if meta "source" = Some "goal" then "◎" else "◈")
               ~pending:"Notice" ~complete:true text)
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
          ("", "")
          :: (collapse_output out 10
              |> plain_body ~color ~theme ~fg:theme.Tui_theme.text_muted)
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
  | Message.Compaction { status; _ } ->
      (* CompactionMessage: centered divider with label, usage,
         then the summary markdown (paddingLeft 3) *)
      let cancelled, failed, label, summary, tokens =
        match status with
        | Message.Compaction_running { summary } ->
            (false, false, "Compaction", summary, None)
        | Message.Compaction_completed
            { summary; tokens; native_messages; _ } ->
            ( false,
              false,
              (if native_messages <> None then "Provider compaction"
               else "Compaction"),
              summary,
              tokens )
        | Message.Compaction_failed { error; tokens; _ } ->
            let cancelled = error.type_ = "aborted" in
            ( cancelled,
              not cancelled,
              "Compaction",
              (if cancelled then "" else error.message),
              tokens )
      in
      let usage =
        match (status, tokens) with
        | Message.Compaction_running _, _ | _, None -> ""
        | _, Some tokens ->
            let input =
              tokens.Message.input +. tokens.cache_read
              +. tokens.cache_write
            in
            let output = tokens.output +. tokens.reasoning in
            if input +. output <= 0. then ""
            else
              Printf.sprintf " \u{00b7} %d in \u{00b7} %d out"
                (int_of_float input) (int_of_float output)
      in
      let icon =
        match status with
        | Message.Compaction_running _ -> "⋯ "
        | Message.Compaction_failed _ when failed -> "✗ "
        | _ -> ""
      in
      let center =
        " " ^ icon ^ label
        ^ (if cancelled then " \u{00b7} cancelled" else "")
        ^ usage ^ " "
      in
      let fg =
        if failed then theme.Tui_theme.text_feedback_error.base
        else theme.Tui_theme.text_muted
      in
      let side = max 0 ((width - Tui.text_width center) / 2) in
      let divider =
        styled ~color fg
          (String.concat ""
             (List.init side (fun _ -> "─"))
          ^ center
          ^ String.concat ""
              (List.init
                 (max 0 (width - side - Tui.text_width center))
                 (fun _ -> "─")))
      in
      let summary = trim summary in
      if summary = "" then [ divider ]
      else
        divider :: ""
        :: indent3
             (markdown_lines ~color ~theme
                ~width:(max 1 (width - 3)) summary)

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

(* --- transcript grouping / verbosity projection
   (routes/session/grouping/session.ts + group-view.tsx +
   activity-summary.ts + rows.ts reduceSessionRows) ---
   Entries flatten across messages: adjacent reasoning groups,
   exploration tools (read/glob/grep/webfetch/websearch) group,
   instruction loads group, and low verbosity wraps every run of
   tools/thoughts/instructions in one activity summary. Text and
   question tools always stand alone and close the run. *)

type group_kind = GActivity | GReasoning | GExploration | GInstructions

type transcript_entry = {
  te_message : Message.t;
  te_part_index : int;
  te_part : Message.assistant_content option;
  te_footer : bool;
}

type transcript_node =
  | TEntry of transcript_entry
  | TGroup of {
      kind : group_kind;
      children : transcript_node list;
      completed : bool;
      key : string;
    }

let exploration_tool name =
  match String.lowercase_ascii name with
  | "read" | "glob" | "grep" | "webfetch" | "websearch" -> true
  | _ -> false

(* grouping/session.ts instructionPaths: synthetic message
   metadata.instruction.paths *)
let instruction_paths_of_message = function
  | Message.Synthetic { base; _ } -> (
      match base.Message.metadata with
      | Some metadata -> (
          match List.assoc_opt "instruction" metadata with
          | Some (Message.Object fields) -> (
              match List.assoc_opt "paths" fields with
              | Some (Message.Array items) ->
                  filter_map_tail
                    (function Message.String path -> Some path | _ -> None)
                    items
              | _ -> [])
          | _ -> [])
      | None -> [])
  | _ -> []

let part_group_path ~verbosity (part : Message.assistant_content) =
  match part with
  | Message.Text _ | Message.Compaction_part _ -> []
  | Message.Tool { name; _ }
    when String.lowercase_ascii name = "question" ->
      []
  | Message.Reasoning _ ->
      if verbosity = Low then [ GActivity; GReasoning ] else [ GReasoning ]
  | Message.Tool { name; _ } when exploration_tool name ->
      if verbosity = Low then [ GActivity; GExploration ]
      else [ GExploration ]
  | Message.Tool _ -> if verbosity = Low then [ GActivity ] else []

let entries_of_messages ~verbosity messages =
  let entries = ref [] in
  let push entry path = entries := (entry, path) :: !entries in
  List.iter
    (fun message ->
      match message with
      | Message.Assistant { content; finish; error; retry; _ } ->
          List.iteri
            (fun index part ->
              let skip =
                match part with
                | Message.Text { text; _ } -> trim text = ""
                | Message.Reasoning { text; _ } -> trim text = ""
                | Message.Compaction_part _ -> true
                | Message.Tool _ -> false
              in
              if not skip then
                push
                  {
                    te_message = message;
                    te_part_index = index;
                    te_part = Some part;
                    te_footer = false;
                  }
                  (part_group_path ~verbosity part))
            content;
          let terminal =
            error <> None
            || match finish with
               | Some ("tool-calls" | "unknown") -> false
               | Some _ -> true
               | None -> false
          in
          if terminal || retry <> None then
            push
              {
                te_message = message;
                te_part_index = -1;
                te_part = None;
                te_footer = true;
              }
              []
      | Message.Synthetic { description; _ } ->
          (* rows.ts: synthetic without a description is dropped *)
          let described =
            match description with
            | Some text -> trim text <> ""
            | None -> false
          in
          if described then
            let path =
              if instruction_paths_of_message message = [] then []
              else if verbosity = Low then [ GActivity; GInstructions ]
              else [ GInstructions ]
            in
            push
              {
                te_message = message;
                te_part_index = -1;
                te_part = None;
                te_footer = false;
              }
              path
      | _ ->
          push
            {
              te_message = message;
              te_part_index = -1;
              te_part = None;
              te_footer = false;
            }
            [])
    messages;
  List.rev !entries

(* anchors.ts groupID: [first ref, kind, level] -- disclosure
   state does not carry across verbosity levels *)
let group_key_of ~level kind entry =
  let base =
    Message.id entry.te_message ^ ":" ^ string_of_int entry.te_part_index
  in
  match kind with
  | GReasoning -> if level = 0 then base else "reasoning:" ^ base
  | GActivity -> "activity:" ^ base
  | GExploration -> "exploration:" ^ base
  | GInstructions -> "instructions:" ^ Message.id entry.te_message

(* Tail-recursive: recursion depth must not scale with history
   length. The previous non-tail form overflowed the stack on
   very long transcripts (200k entries -> Stack overflow; on a
   thread with a smaller stack that can surface as a segfault at
   the C boundary). Group nesting depth is bounded by the path
   length (<= 2), so only the sibling walk needed the loop. *)
let rec build_nodes ?(level = 0) entries =
  let rec loop acc = function
    | [] -> List.rev acc
    | (entry, []) :: rest -> loop (TEntry entry :: acc) rest
    | (entry, kind :: _) :: _ as entries ->
        let rec take acc = function
          | (e, k :: path) :: rest when k = kind ->
              take ((e, path) :: acc) rest
          | rest -> (List.rev acc, rest)
        in
        let group, rest = take [] entries in
        let children = build_nodes ~level:(level + 1) group in
        let completed =
          rest <> []
          ||
          kind = GReasoning
          && List.for_all
               (fun (e, _) ->
                 match e.te_part with
                 | Some (Message.Reasoning { time_completed; _ }) ->
                     time_completed <> None
                 | _ -> false)
               group
        in
        loop
          (TGroup
             { kind; children; completed; key = group_key_of ~level kind entry }
           :: acc)
          rest
  in
  loop [] entries

let rec node_entries = function
  | TEntry entry -> [ entry ]
  | TGroup { children; _ } -> concat_map_tail node_entries children

type render_ctx = {
  rc_color : bool;
  rc_theme : Tui_theme.t;
  rc_thinking : thinking_mode;
  rc_tps : bool;
  rc_expanded_reasoning : bool;
  rc_expanded_groups : string list;
  rc_markdown : markdown_mode;
  rc_animations : bool;
  rc_frame : int;
  rc_agent_index : int;
  rc_model_name : string option;
  rc_duration : int option;
  rc_copy_icons : bool;
  rc_copied_id : string option;
  rc_diff_view : diff_view option;
  rc_diff_wrap : diff_wrap option;
  rc_pending : bool;
  rc_width : int;
  rc_verbosity : verbosity;
  rc_grouping : grouping_mode;
  rc_metrics : (string, int option * float option) Hashtbl.t;
}

let group_expanded ctx kind key =
  let default =
    ctx.rc_verbosity = High
    && (kind = GExploration || kind = GInstructions)
  in
  default <> List.mem key ctx.rc_expanded_groups

let message_completed_of = function
  | Message.Assistant { time_completed; _ } -> time_completed
  | _ -> None

let render_entry ctx entry =
  let color = ctx.rc_color and theme = ctx.rc_theme and width = ctx.rc_width in
  if entry.te_footer then
    let message = entry.te_message in
    let metric_duration, tokens_per_second =
      Option.value
        (Hashtbl.find_opt ctx.rc_metrics (Message.id message))
        ~default:(None, None)
    in
    let duration =
      match ctx.rc_duration with
      | Some _ as d -> d
      | None -> (
          match metric_duration with
          | Some _ as d -> d
          | None -> (
              match message with
              | Message.Assistant { base; time_completed = Some done_; _ } ->
                  Some
                    (max 0
                       (Int64.to_int (Int64.sub done_ base.Message.time_created)))
              | _ -> None))
    in
    let copy_icon =
      if not ctx.rc_copy_icons then None
      else
        Some
          (if ctx.rc_copied_id = Some (Message.id message) then `Check
           else `Copy)
    in
    assistant_footer_lines ~color ~theme ~agent_index:ctx.rc_agent_index
      ?model_name:ctx.rc_model_name ?duration
      ?tokens_per_second:(if ctx.rc_tps then tokens_per_second else None)
      ?copy_icon ~width message
  else
    match entry.te_part with
    | Some (Message.Text { text; _ }) ->
        text_part_lines ~color ~theme ~mode:ctx.rc_markdown ~width text
    | Some (Message.Reasoning _ as part) ->
        reasoning_part_lines ~color ~theme ~thinking:ctx.rc_thinking
          ~expanded:ctx.rc_expanded_reasoning ~markdown:ctx.rc_markdown
          ~animations:ctx.rc_animations ~frame:ctx.rc_frame
          ?message_completed:(message_completed_of entry.te_message)
          ~message_created:(Message.time_created entry.te_message)
          ~width part
    | Some (Message.Tool _ as part) ->
        tool_part_lines ~color ~theme ~animations:ctx.rc_animations
          ~frame:ctx.rc_frame ?diff_view:ctx.rc_diff_view
          ?diff_wrap:ctx.rc_diff_wrap ~width part
    | _ ->
        message_lines_flat ~color ~theme ~thinking:ctx.rc_thinking
          ~tps:ctx.rc_tps ~expanded_reasoning:ctx.rc_expanded_reasoning
          ~expanded_groups:ctx.rc_expanded_groups ~markdown:ctx.rc_markdown
          ~animations:ctx.rc_animations ~frame:ctx.rc_frame
          ~agent_index:ctx.rc_agent_index ?model_name:ctx.rc_model_name
          ?duration:ctx.rc_duration ?diff_view:ctx.rc_diff_view
          ?diff_wrap:ctx.rc_diff_wrap ~pending:ctx.rc_pending ~width
          entry.te_message

(* activity-summary.ts activitySummary + busyLabel *)
let tool_is_active (part : Message.assistant_content) =
  match part with
  | Message.Tool { state; _ } -> (
      match state with
      | Message.Streaming _ | Message.Running _ -> true
      | Message.Completed _ | Message.Error _ -> false)
  | _ -> false

let busy_label (part : Message.assistant_content) =
  match part with
  | Message.Reasoning _ -> "Thinking\u{2026}"
  | Message.Tool { name; state; _ } ->
      let canonical = canonical_tool_name name in
      let noun =
        if canonical = "shell" then "command"
        else if canonical = "execute" then "code"
        else canonical
      in
      (match state with
       | Message.Streaming _ -> "Preparing "
       | _ -> "Running ")
      ^ noun ^ "\u{2026}"
  | _ -> ""

let activity_summary entries closed =
  let command = ref 0 and edit = ref 0 and thought = ref 0 in
  let read = ref 0 and tool = ref 0 in
  let files = ref [] in
  let active = ref false in
  let first_active = ref None in
  List.iter
    (fun entry ->
      List.iter
        (fun path ->
          if not (List.mem path !files) then files := path :: !files)
        (instruction_paths_of_message entry.te_message);
      match entry.te_part with
      | Some (Message.Reasoning { text; time_completed; _ }) ->
          let is_active =
            (not closed) && time_completed = None
            && message_completed_of entry.te_message = None
          in
          if is_active then begin
            active := true;
            if !first_active = None then first_active := entry.te_part
          end
          else if reasoning_content text <> "" then incr thought
      | Some (Message.Tool { name; state; _ } as part) ->
          let is_active = tool_is_active part in
          if is_active then begin
            active := true;
            if !first_active = None then first_active := entry.te_part
          end;
          let canonical = canonical_tool_name name in
          if canonical = "execute" then begin
            let metadata =
              match state with
              | Message.Streaming _ -> []
              | Message.Running { metadata; _ } -> metadata
              | Message.Completed { metadata; _ } ->
                  Option.value metadata ~default:[]
              | Message.Error { metadata; _ } ->
                  Option.value metadata ~default:[]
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
                          | Some tool_name, Some status
                            when status <> "running" ->
                              Some tool_name
                          | _ -> None)
                      | _ -> None)
                    items
              | _ -> []
            in
            List.iter
              (fun tool_name ->
                if canonical_tool_name tool_name = "read" then incr read
                else incr tool)
              calls;
            if calls = [] && not is_active then incr tool
          end
          else if not is_active then
            if canonical = "shell" then incr command
            else if canonical = "read" then incr read
            else if
              canonical = "edit" || canonical = "write"
              || canonical = "patch"
            then incr edit
            else incr tool
      | _ -> ())
    entries;
  let counts =
    [
      ("command", !command);
      ("edit", !edit);
      ("thought", !thought);
      ("read", !read);
      ("tool", !tool);
      ("instruction", List.length !files);
    ]
  in
  let label =
    counts
    |> List.filter (fun (_, count) -> count > 0)
    |> List.map (fun (name, count) ->
           Printf.sprintf "%d %s%s" count name
             (if count = 1 then "" else "s"))
    |> String.concat ", "
  in
  let label =
    if label <> "" then label
    else
      match !first_active with
      | Some part -> busy_label part
      | None -> ""
  in
  (label, !active)

(* group-view.tsx exploration label: Explored/Exploring counts by
   display name, insertion order *)
let exploration_label entries completed =
  let counts = ref [] in
  List.iter
    (fun entry ->
      match entry.te_part with
      | Some (Message.Tool { name; _ }) ->
          let display = tool_display name in
          let label =
            match display with
            | "grep" | "glob" | "websearch" -> "search"
            | "webfetch" -> "fetch"
            | other -> other
          in
          let rec bump = function
            | [] -> [ (label, 1) ]
            | (name, count) :: rest when name = label ->
                (name, count + 1) :: rest
            | item :: rest -> item :: bump rest
          in
          counts := bump !counts
      | _ -> ())
    entries;
  let names =
    List.map
      (fun (name, count) ->
        Printf.sprintf "%d %s" count
          (if count = 1 then name
           else if name = "search" || name = "fetch" then name ^ "es"
           else name ^ "s"))
      !counts
  in
  (if completed then "Explored: " else "Exploring: ")
  ^ String.concat ", " names

let rec render_node ctx node =
  match node with
  | TEntry entry -> (render_entry ctx entry, [])
  | TGroup { kind; children; completed; key } -> (
      let entries = concat_map_tail node_entries children in
      let expanded = group_expanded ctx kind key in
      let render_children () =
        let lines, summaries =
          List.fold_left
            (fun (lines, summaries) child ->
              let child_lines, child_summaries = render_node ctx child in
              let offset = List.length lines in
              ( append_tail lines child_lines,
                append_tail summaries
                  (List.map
                     (fun (k, o) -> (k, o + offset))
                     child_summaries) ))
            ([], []) children
        in
        (lines, summaries)
      in
      match kind with
      | GReasoning ->
          if ctx.rc_thinking = Show then render_children ()
          else
            let parts =
              filter_map_tail (fun entry -> entry.te_part) entries
            in
            let thoughts =
              List.filter
                (function
                  | Message.Reasoning { text; _ } ->
                      reasoning_content text <> ""
                  | _ -> false)
                parts
            in
            if thoughts = [] then ([], [])
            else if not expanded && not ctx.rc_expanded_reasoning then
              let message_completed =
                if completed then Some 0L else None
              in
              ( reasoning_group_lines ~color:ctx.rc_color
                  ~theme:ctx.rc_theme ~animations:ctx.rc_animations
                  ~frame:ctx.rc_frame ?message_completed
                  ~width:ctx.rc_width parts,
                [ (key, 0) ] )
            else
              (* expanded: "- Thought..." row, bodies in a
                 paddingLeft-3 box (group-view.tsx) *)
              let message_completed =
                if completed then Some 0L else None
              in
              let header =
                reasoning_group_lines ~color:ctx.rc_color
                  ~theme:ctx.rc_theme ~animations:ctx.rc_animations
                  ~frame:ctx.rc_frame ?message_completed
                  ~width:ctx.rc_width parts
                |> List.map (fun line ->
                       (* swap the collapsed + for the expanded - *)
                       let rec swap i =
                         if i + 2 > String.length line then line
                         else if String.sub line i 2 = "+ " then
                           String.sub line 0 i ^ "- "
                           ^ String.sub line (i + 2)
                               (String.length line - i - 2)
                         else swap (i + 1)
                       in
                       swap 0)
              in
              let bodies =
                concat_map_tail
                  (fun entry ->
                    match entry.te_part with
                    | Some (Message.Reasoning { text; time_completed; _ }) ->
                        let content = reasoning_content text in
                        if content = "" then []
                        else
                          let border_fg =
                            Tui_theme.decrease ctx.rc_theme
                              ctx.rc_theme.Tui_theme.background_base 1
                          in
                          ""
                          :: (markdown_lines ~color:ctx.rc_color
                                ~theme:ctx.rc_theme ~mode:ctx.rc_markdown
                                ~fg:ctx.rc_theme.Tui_theme.text_muted
                                ~width:(max 1 (ctx.rc_width - 8)) content
                              |> map_tail (fun line ->
                                     "      "
                                     ^ styled ~color:ctx.rc_color border_fg
                                         "\u{2503}"
                                     ^ " " ^ line))
                          |> fun lines ->
                          ignore time_completed;
                          lines
                    | _ -> [])
                  entries
              in
              (append_tail header bodies, [ (key, 0) ])
      | GExploration ->
          let tools =
            List.filter
              (fun entry ->
                match entry.te_part with
                | Some (Message.Tool _) -> true
                | _ -> false)
              entries
          in
          if tools = [] then ([], [])
          else if ctx.rc_grouping = Grouping_none then render_children ()
          else
            let all_done =
              List.for_all
                (fun entry ->
                  match entry.te_part with
                  | Some (Message.Tool { time_completed; _ }) ->
                      time_completed <> None
                  | _ -> true)
                tools
            in
            let done_ = completed || all_done in
            let label = exploration_label entries done_ in
            let row =
              inline_tool_row ~color:ctx.rc_color ~theme:ctx.rc_theme
                ~animations:ctx.rc_animations ~frame:ctx.rc_frame
                ~spinner:(not done_)
                ~icon:(if done_ then "\u{2192}" else "\u{2731}")
                ~pending:label ~complete:done_ label
            in
            if expanded then
              let child_lines, child_summaries = render_children () in
              ( append_tail row child_lines,
                (key, 0)
                :: List.map
                     (fun (k, o) -> (k, o + List.length row))
                     child_summaries )
            else (row, [ (key, 0) ])
      | GInstructions ->
          let files =
            List.fold_left
              (fun acc entry ->
                List.fold_left
                  (fun acc path ->
                    if List.mem path acc then acc else path :: acc)
                  acc
                  (instruction_paths_of_message entry.te_message))
              [] entries
          in
          let count = List.length files in
          if count = 0 then render_children ()
          else
            let label =
              Printf.sprintf "Instructions: %d %s" count
                (if count = 1 then "file" else "files")
            in
            let row =
              inline_tool_row ~color:ctx.rc_color ~theme:ctx.rc_theme
                ~icon:"\u{25c8}" ~pending:"" ~complete:true label
            in
            if expanded then
              let child_lines, child_summaries = render_children () in
              ( append_tail row child_lines,
                (key, 0)
                :: List.map
                     (fun (k, o) -> (k, o + List.length row))
                     child_summaries )
            else (row, [ (key, 0) ])
      | GActivity ->
          let label, active = activity_summary entries completed in
          if label = "" then ([], [])
          else
            let row =
              inline_tool_row ~color:ctx.rc_color ~theme:ctx.rc_theme
                ~animations:ctx.rc_animations ~frame:ctx.rc_frame
                ~spinner:((not expanded) && active)
                ~icon:(if expanded then "\u{2212}" else "+")
                ~pending:label ~complete:true label
            in
            if expanded then
              (* box gap 1 marginTop 1 between summary and each
                 child group/entry *)
              let child_blocks =
                List.map (render_node ctx) children
                |> List.filter (fun (lines, _) -> lines <> [])
              in
              let lines, summaries =
                List.fold_left
                  (fun (lines, summaries) (child_lines, child_summaries) ->
                    let offset = List.length lines + 1 in
                    ( append_tail lines ("" :: child_lines),
                      append_tail summaries
                        (List.map
                           (fun (k, o) -> (k, o + offset))
                           child_summaries) ))
                  (row, [ (key, 0) ]) child_blocks
              in
              (lines, summaries)
            else (row, [ (key, 0) ]))

(* Render the projection into per-message chunks (summary lines
   land in the chunk of the group's first entry; a footer keeps
   its blank separator when its chunk already has lines).
   Returns chunks in message order plus summary rows as
   (key, chunk_index, offset_in_chunk). *)
let render_projection ctx messages =
  let entries = entries_of_messages ~verbosity:ctx.rc_verbosity messages in
  let nodes = build_nodes entries in
  let chunk_of_message =
    let table = Hashtbl.create 64 in
    List.iteri
      (fun index message -> Hashtbl.replace table (Message.id message) index)
      messages;
    fun message ->
      Option.value (Hashtbl.find_opt table (Message.id message)) ~default:0
  in
  let chunks = Array.make (List.length messages) [] in
  let summaries = ref [] in
  List.iter
    (fun node ->
      let lines, node_summaries = render_node ctx node in
      if lines <> [] then begin
        let first_entry =
          match node_entries node with
          | entry :: _ -> entry
          | [] -> assert false
        in
        let chunk_index = chunk_of_message first_entry.te_message in
        let lines =
          if first_entry.te_footer && chunks.(chunk_index) <> [] then
            "" :: lines
          else lines
        in
        let offset = List.length chunks.(chunk_index) in
        chunks.(chunk_index) <- append_tail chunks.(chunk_index) lines;
        List.iter
          (fun (key, line_offset) ->
            summaries :=
              (key, chunk_index, offset + line_offset) :: !summaries)
          node_summaries
      end)
    nodes;
  (Array.to_list chunks, List.rev !summaries)

let make_render_ctx ?(color = true) ?(theme = Tui_theme.default)
    ?(thinking = Hide) ?(tps = true) ?(expanded_reasoning = false)
    ?(expanded_groups = []) ?(markdown = Rendered) ?(animations = not (Gc_policy.minimal_ui ()))
    ?(frame = 0) ?(agent_index = 0) ?model_name ?duration
    ?(copy_icons = false) ?copied_id ?diff_view ?diff_wrap ?(pending = false)
    ?(verbosity = Low) ?(grouping = Grouping_auto) ~width messages =
  {
    rc_color = color;
    rc_theme = theme;
    rc_thinking = thinking;
    rc_tps = tps;
    rc_expanded_reasoning = expanded_reasoning;
    rc_expanded_groups = expanded_groups;
    rc_markdown = markdown;
    rc_animations = animations;
    rc_frame = frame;
    rc_agent_index = agent_index;
    rc_model_name = model_name;
    rc_duration = duration;
    rc_copy_icons = copy_icons;
    rc_copied_id = copied_id;
    rc_diff_view = diff_view;
    rc_diff_wrap = diff_wrap;
    rc_pending = pending;
    rc_width = width;
    rc_verbosity = verbosity;
    rc_grouping = grouping;
    rc_metrics = turn_metrics_map messages;
  }

let message_lines ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
    ?duration ?tokens_per_second ?copy_icon ?diff_view ?diff_wrap ?pending
    ?verbosity ?grouping ~width (message : Message.t) =
  let ctx =
    make_render_ctx ?color ?theme ?thinking ?tps ?expanded_reasoning
      ?expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
      ?duration ~copy_icons:(copy_icon <> None)
      ?copied_id:
        (match copy_icon with
         | Some `Check -> Some (Message.id message)
         | _ -> None)
      ?diff_view ?diff_wrap ?pending ?verbosity ?grouping ~width [ message ]
  in
  let ctx =
    match tokens_per_second with
    | None -> ctx
    | Some value ->
        let metrics = Hashtbl.copy ctx.rc_metrics in
        let duration, _ =
          Option.value
            (Hashtbl.find_opt metrics (Message.id message))
            ~default:(None, None)
        in
        Hashtbl.replace metrics (Message.id message) (duration, Some value);
        { ctx with rc_metrics = metrics }
  in
  match render_projection ctx [ message ] with
  | [ lines ], _ -> lines
  | _ -> []

(* History-body height of one message chunk: its lines plus one
   blank separator. An empty chunk (every part folded into a
   group owned by an earlier message) contributes nothing --
   the original renders one row per group/entry with a single
   marginTop gap (SessionRowView), so grouped messages must not
   each leave a blank line behind or the next row (e.g. a
   Running command summary) floats far below its group. *)
let chunk_height lines =
  match lines with [] -> 0 | _ -> List.length lines + 1

(* Summary rows in history-body coordinates (each non-empty chunk
   followed by one blank separator): (group key, row). The app
   maps a click on a summary row back to its disclosure key. *)
let group_summary_rows ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
    ?duration ?diff_view ?diff_wrap ?verbosity ?grouping ~width messages =
  let ctx =
    make_render_ctx ?color ?theme ?thinking ?tps ?expanded_reasoning
      ?expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
      ?duration ?diff_view ?diff_wrap ?verbosity ?grouping ~width messages
  in
  let chunks, summaries = render_projection ctx messages in
  let starts =
    let _, starts =
      List.fold_left
        (fun (offset, acc) lines ->
          (offset + chunk_height lines, offset :: acc))
        (0, []) chunks
    in
    Array.of_list (List.rev starts)
  in
  List.map
    (fun (key, chunk_index, offset) -> (key, starts.(chunk_index) + offset))
    summaries


(* Completed-message render cache: history messages are immutable
   and physically identical across frames, so their laid-out
   lines (markdown parse + wrap + syntax highlight) are computed
   once per (message, width, display params, theme). Messages
   with frame-dependent content (running/streaming tools,
   unfinished reasoning, running shell/compaction) bypass it so
   spinners keep animating. Bounded: LRU eviction past 65536
   entries / 48MB (clear-all cliffed long sessions; the caps
   must stay above realistic history length or every frame
   re-renders the evicted tail -- measured 862MB of allocation
   per frame at 60k messages when the caps thrashed, which is
   exactly the send/stream GC spike that kills the process
   under a tight memory limit). *)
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
  cached_context : string;
  cached_metric : int option * float option;
  cached_lines : string list;
}

let message_cache =
  (* low-memory mode: 16 MB; past it LRU eviction re-renders
     only the evicted (least recently drawn) messages *)
  bounded_cache ~entry_cap:65536
    ~byte_cap:
      (* 32 tier: 1 MB -- with height_cache only the visible
         messages' lines are asked for each frame *)
      (Gc_policy.by_tier ~full:(48 * 1024) ~t128:(16 * 1024) ~t64:(6 * 1024)
         ~t32:1024 ()
      * 1024)
    ~size_of:(fun entry -> lines_bytes entry.cached_lines)

let dbg_miss = ref 0
let dbg_dynamic = ref 0
let dbg_miss_bytes = ref 0

(* Per-message row count, kept apart from the rendered lines: the
   windowed body (render_messages_window) needs every chunk's
   height for the scroll total but the lines of the visible ones
   only. With a transcript larger than the line cache (2 MB at
   --mem 32) the line cache thrashed and every frame, the 1 s idle
   tick included, re-rendered the whole history (~100 ms a frame,
   7-11 % idle CPU, first key after idle ~100-140 ms). Heights are
   a few words per message; validated like the line cache. *)
type height_entry = {
  mutable h_message : Message.t;
  h_fingerprint : string;
  h_theme : Tui_theme.t;
  h_params : string;
  h_context : string;
  h_metric : int option * float option;
  h_height : int;
}

(* --mem 64 and below only, where the line cache is small enough
   to thrash on a long transcript. Larger tiers keep the eager path:
   their line cache holds realistic histories, and the lazy chunks
   cost a few words per message per frame (60k-message history:
   22 -> 53 MB allocated per frame, test_memfix). *)
let windowed_heights = lazy (Gc_policy.tight ())

let height_cache =
  (* params/context strings are shared with the frame, not owned:
     ~ record + node + key + digest per entry *)
  bounded_cache ~entry_cap:65536
    ~byte_cap:(Gc_policy.by_tier ~full:4096 ~t128:4096 ~t64:2048 ~t32:1024 () * 1024)
    ~size_of:(fun _ -> 120)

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
(* Projection structure cache: history lists are physically
   stable across frames (Session.history cache), so nodes/chunk
   assignment/signatures are built once per (messages, verbosity).
   Disclosure state rides in the per-chunk cache params. *)
let projection_cache :
    (Message.t list * verbosity * transcript_node list array * string array
     * bool array)
    option
    ref =
  ref None

let message_chunks_lazy ?color ?theme ?thinking ?(tps = true)
    ?expanded_reasoning
    ?(expanded_groups = []) ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?(copy_icons = false) ?copied_id ?diff_view ?diff_wrap
    ?(verbosity = Low) ?(grouping = Grouping_auto) ~width messages =
  let thinking_mode = Option.value thinking ~default:Hide in
  let theme_value = Option.value theme ~default:Tui_theme.default in
  let ctx =
    make_render_ctx ?color ?theme ?thinking ~tps ?expanded_reasoning
      ~expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
      ?duration ~copy_icons ?copied_id ?diff_view ?diff_wrap ~verbosity
      ~grouping ~width messages
  in
  let params =
    Printf.sprintf "%d|%b|%s|%b|%b|%s|%s|%b|%d|%s|%s|%s|%s" width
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
      (string_of_verbosity verbosity)
      (match grouping with Grouping_auto -> "auto" | Grouping_none -> "none")
    ^ "|"
    ^ (match diff_view with
       | Some Split -> "split"
       | Some Unified -> "unified"
       | _ -> "auto")
    ^ "|"
    ^ (match diff_wrap with Some Wrap_none -> "nowrap" | _ -> "wrap")
  in
  let metric_of message =
    Option.value
      (Hashtbl.find_opt ctx.rc_metrics (Message.id message))
      ~default:(None, None)
  in
  let copy_state_of message =
    if not copy_icons then ""
    else
      match message with
      | Message.Assistant _ ->
          if copied_id = Some (Message.id message) then "|check" else "|copy"
      | _ -> ""
  in
  (* Params variants are frame constants: concatenating params
     per message per frame allocated a fresh string for every
     history entry. The cache key carries width + copy-state
     only -- the rest of params/context/metric/theme are
     validated against the stored entry. Width must be in the
     key: with a bare-id key, switching width overwrote the
     entry, so returning to a seen width (resize, sidebar
     toggle) re-rendered the whole history (stutter R3). The
     cache is in-memory only and stays under its existing
     65536-entry / 48MB caps, now split across widths. *)
  let params_copy = params ^ "|copy" in
  let params_check = params ^ "|check" in
  let params_of message =
    match copy_state_of message with
    | "|copy" -> params_copy
    | "|check" -> params_check
    | _ -> params
  in
  (* Projection nodes assigned to the chunk of their first entry;
     a chunk's lines also depend on grouped neighbours, so the
     cache signature covers every node touching the chunk. *)
  let chunk_index_of =
    let table = Hashtbl.create 64 in
    List.iteri
      (fun index message -> Hashtbl.replace table (Message.id message) index)
      messages;
    fun message ->
      Option.value (Hashtbl.find_opt table (Message.id message)) ~default:0
  in
  let entry_signature entry =
    let part_sig =
      match entry.te_part with
      | Some (Message.Tool { id; name; state; time_completed; _ }) ->
          Printf.sprintf "tool:%s:%s:%s:%b" id name
            (Message.tool_state_status state)
            (time_completed <> None)
      | Some (Message.Reasoning { text; time_completed; _ }) ->
          Printf.sprintf "reasoning:%b:%s" (time_completed <> None)
            (Option.value (fst (reasoning_summary (reasoning_content text)))
               ~default:"")
      | Some (Message.Text _) -> "text"
      | _ -> "message"
    in
    Printf.sprintf "%s:%d:%b:%s:%s" (Message.id entry.te_message)
      entry.te_part_index entry.te_footer part_sig
      (String.concat "," (instruction_paths_of_message entry.te_message))
  in
  let node_signature node =
    match node with
    | TEntry entry -> "entry:" ^ entry_signature entry
    | TGroup { kind; children; completed; key } ->
        let kind_name =
          match kind with
          | GActivity -> "activity"
          | GReasoning -> "reasoning"
          | GExploration -> "exploration"
          | GInstructions -> "instructions"
        in
        Printf.sprintf "group:%s:%s:%b:%s" kind_name key completed
          (concat_map_tail node_entries children
           |> map_tail entry_signature |> String.concat ";")
  in
  let chunk_nodes, chunk_signatures, chunk_static =
    match !projection_cache with
    | Some (cached_messages, cached_verbosity, nodes, signatures, static)
      when cached_messages == messages && cached_verbosity = verbosity
           && Array.length nodes = List.length messages ->
        (nodes, signatures, static)
    | _ ->
        let entries = entries_of_messages ~verbosity messages in
        let nodes = build_nodes entries in
        let chunk_nodes = Array.make (List.length messages) [] in
        let chunk_signatures = Array.make (List.length messages) [] in
        let chunk_static = Array.make (List.length messages) true in
        List.iter
          (fun node ->
            match node with
            | TEntry entry ->
                let owner = chunk_index_of entry.te_message in
                chunk_nodes.(owner) <- node :: chunk_nodes.(owner);
                if not (message_static entry.te_message) then
                  chunk_static.(owner) <- false
            | TGroup _ ->
                let node_entries_list = node_entries node in
                (match node_entries_list with
                 | [] -> ()
                 | first :: _ ->
                     let owner = chunk_index_of first.te_message in
                     chunk_nodes.(owner) <- node :: chunk_nodes.(owner);
                     let signature = node_signature node in
                     let static =
                       List.for_all
                         (fun entry -> message_static entry.te_message)
                         node_entries_list
                     in
                     let touched =
                       List.fold_left
                         (fun acc entry ->
                           let index = chunk_index_of entry.te_message in
                           if List.mem index acc then acc else index :: acc)
                         [] node_entries_list
                     in
                     List.iter
                       (fun index ->
                         chunk_signatures.(index) <-
                           signature :: chunk_signatures.(index);
                         if not static then chunk_static.(index) <- false)
                       touched))
          nodes;
        Array.iteri
          (fun index nodes -> chunk_nodes.(index) <- List.rev nodes)
          chunk_nodes;
        (* Join contexts once at build time: re-concatenating the
           signature list for every message on every frame was
           pure allocation churn proportional to history length. *)
        let chunk_contexts =
          Array.map
            (fun signatures -> String.concat "|" (List.rev signatures))
            chunk_signatures
        in
        projection_cache :=
          Some
            (messages, verbosity, chunk_nodes, chunk_contexts, chunk_static);
        (chunk_nodes, chunk_contexts, chunk_static)
  in
  let rec chunks_loop index acc = function
    | [] -> List.rev acc
    | message :: rest ->
      let metric = metric_of message in
      let params = params_of message in
      let context = chunk_signatures.(index) in
      let render_chunk () =
        let lines = ref [] in
        List.iter
          (fun node ->
            let node_lines, _ = render_node ctx node in
            if node_lines <> [] then begin
              let first_entry =
                match node_entries node with
                | entry :: _ -> entry
                | [] -> assert false
              in
              let node_lines =
                if first_entry.te_footer && !lines <> [] then
                  "" :: node_lines
                else node_lines
              in
              lines := append_tail !lines node_lines
            end)
          chunk_nodes.(index);
        !lines
      in
      (* one (message, height, lines) block per chunk, built
         directly in each branch (no intermediate tuples: the
         60k-message frame budget in test_memfix) *)
      let entry =
        if not chunk_static.(index) then begin
          incr dbg_dynamic;
          let lines = render_chunk () in
          (message, chunk_height lines, Lazy.from_val lines)
        end
        else begin
          let key =
            message_cache_id message ^ "|" ^ string_of_int width
            ^ copy_state_of message
          in
          let fingerprint_of () =
            Digest.string (Marshal.to_string message [])
          in
          if not (Lazy.force windowed_heights) then begin
            (* the original eager path, kept allocation-for-allocation *)
            let lines =
              match cache_find message_cache key with
              | Some entry
                when (entry.cached_message == message
                     || entry.cached_fingerprint = fingerprint_of ())
                     && entry.cached_theme == theme_value
                     && entry.cached_params = params
                     && entry.cached_context = context
                     && entry.cached_metric = metric ->
                  entry.cached_message <- message;
                  entry.cached_lines
              | _ ->
                  incr dbg_miss;
                  let lines = render_chunk () in
                  cache_put message_cache key
                    {
                      cached_message = message;
                      cached_fingerprint = fingerprint_of ();
                      cached_theme = theme_value;
                      cached_params = params;
                      cached_context = context;
                      cached_metric = metric;
                      cached_lines = lines;
                    };
                  lines
            in
            (message, chunk_height lines, Lazy.from_val lines)
          end
          else begin
            let render_and_cache () =
              incr dbg_miss;
              let lines = render_chunk () in
              dbg_miss_bytes := !dbg_miss_bytes + lines_bytes lines;
              let fingerprint = fingerprint_of () in
              cache_put message_cache key
                {
                  cached_message = message;
                  cached_fingerprint = fingerprint;
                  cached_theme = theme_value;
                  cached_params = params;
                  cached_context = context;
                  cached_metric = metric;
                  cached_lines = lines;
                };
              (lines, fingerprint)
            in
            let line_entry () =
              match cache_find message_cache key with
              | Some entry
                when (entry.cached_message == message
                     || entry.cached_fingerprint = fingerprint_of ())
                     && entry.cached_theme == theme_value
                     && entry.cached_params = params
                     && entry.cached_context = context
                     && entry.cached_metric = metric ->
                  entry.cached_message <- message;
                  Some entry
              | _ -> None
            in
            (* lines from the line cache (or rendered and cached),
               with the fingerprint they were validated/stored under *)
            let lines_now () =
              match line_entry () with
              | Some entry -> (entry.cached_lines, entry.cached_fingerprint)
              | None -> render_and_cache ()
            in
            match cache_find height_cache key with
            | Some entry
              when (entry.h_message == message
                   || entry.h_fingerprint = fingerprint_of ())
                   && entry.h_theme == theme_value
                   && entry.h_params = params
                   && entry.h_context = context
                   && entry.h_metric = metric ->
                entry.h_message <- message;
                (message, entry.h_height, lazy (fst (lines_now ())))
            | _ ->
                let lines, fingerprint = lines_now () in
                let height = chunk_height lines in
                cache_put height_cache key
                  {
                    h_message = message;
                    h_fingerprint = fingerprint;
                    h_theme = theme_value;
                    h_params = params;
                    h_context = context;
                    h_metric = metric;
                    h_height = height;
                  };
                (message, height, Lazy.from_val lines)
          end
        end
      in
      chunks_loop (index + 1) (entry :: acc) rest
  in
  chunks_loop 0 [] messages

let message_chunks_tagged ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap
    ?verbosity ?grouping ~width messages =
  message_chunks_lazy ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap
    ?verbosity ?grouping ~width messages
  |> map_tail (fun (message, _, lines) -> (message, Lazy.force lines))

let message_chunks ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap
    ?verbosity ?grouping ~width messages =
  message_chunks_lazy ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap
    ?verbosity ?grouping ~width messages
  |> map_tail (fun (_, _, lines) -> Lazy.force lines)

(* (message id, footer row) for every assistant chunk, rows
   0-based within the history body (each non-empty chunk followed
   by one blank separator). The app layer maps a click on the
   copy glyph back to its message with this. *)
let assistant_footer_rows ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?diff_view ?diff_wrap ?verbosity ?grouping ~width
    messages =
  let chunks =
    message_chunks_lazy ?color ?theme ?thinking ?tps ?expanded_reasoning
      ?expanded_groups ?markdown ?animations ?frame ?agent_index
      ?model_name ?duration ~copy_icons:true ?diff_view ?diff_wrap ?verbosity
      ?grouping ~width messages
  in
  (* chunk_height = lines + 1 separator, so the last line of a
     non-empty chunk is at start + height - 2; no lines needed *)
  let _, rows =
    List.fold_left
      (fun (start, acc) (message, height, _) ->
        let acc =
          match message with
          | Message.Assistant _ when height > 0 ->
              (Message.id message, start + height - 2) :: acc
          | _ -> acc
        in
        (start + height, acc))
      (0, []) chunks
  in
  List.rev rows

let render_messages ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap
    ?verbosity ?grouping ~width messages =
  message_chunks ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap
    ?verbosity ?grouping ~width messages
  |> concat_map_tail (function
       | [] -> []
       | lines -> append_tail lines [ "" ])


(* Window over the chunk stream (each non-empty chunk followed
   by one blank separator line): returns (total_lines, offset_used,
   visible_lines). [offset] None sticks to the bottom. Only
   visible lines are concatenated; off-screen chunks cost one
   cache lookup + length each. *)
let render_messages_window ?color ?theme ?thinking ?tps
    ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index
    ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap
    ?verbosity ?grouping ~width ~height ~offset messages =
  (* heights for all, lines only for the chunks the window shows *)
  let chunks =
    message_chunks_lazy ?color ?theme ?thinking ?tps ?expanded_reasoning
      ?expanded_groups ?markdown ?animations ?frame ?agent_index
      ?model_name ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap
      ?verbosity ?grouping ~width messages
  in
  let total =
    List.fold_left (fun acc (_, height, _) -> acc + height) 0 chunks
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
    | (_, chunk_len, lines) :: rest ->
        if remaining <= 0 then List.rev acc
        else if pos + chunk_len <= offset then
          slice (pos + chunk_len) remaining acc rest
        else begin
          let lines = Lazy.force lines in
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
