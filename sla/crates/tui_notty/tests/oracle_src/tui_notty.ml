(* notty adapter for the opencode TUI. Interface semantics are 1:1
   opencode (docs/TUI.md); notty is only the rendering/input engine
   (docs/NOTTY-SPIKE.md). Layout, keybindings and theme stay in
   lib/tui.ml, lib/tui_dialog.ml and lib/tui_theme.ml: this module
   turns their render lines into notty images and notty events into
   their key types, and owns the Term run loop (alternate screen,
   resize, mouse, bracketed paste). *)

(* --- render lines -> notty image --- *)

(* Tui_theme.style emits one combined SGR sequence per styled
   segment (ESC[1;38;2;..;48;2;..m text ESC[0m); parse them back
   into notty attributes so the theme colors survive the trip
   through render lines. Segments nest (an outer bg wrap around
   inner fg segments, each ending in reset), so every non-reset
   sequence pushes the current attribute and a reset pops back
   to it; only the outermost reset clears. The earlier heuristic
   pushed only when text preceded the sequence, so the second
   adjacent segment's reset cleared the outer bg and the rest of
   the row fell back to the terminal default background -- dark
   ghost bands trailing the logo/prompt rows. Dim/strikethrough
   have no notty style and are dropped. Unknown sequences are
   dropped too. *)
let clamp_channel v = max 0 (min 255 v)

(* SGR parameter list from a raw CSI body. Tool/shell output in
   the transcript carries its own ANSI (apt/dpkg truecolor and
   256-color, colon subparameter form 38:2::r:g:b); a
   non-numeric channel used to parse as the -1 sentinel and
   reach Notty.A.rgb_888, crashing the TUI with channel out of
   range. Colon color forms normalize to semicolon form here;
   channels clamp in attr_of_sgr. *)
let parse_sgr_params raw =
  let num p =
    if p = "" then 0
    else Option.value (int_of_string_opt p) ~default:(-1)
  in
  String.split_on_char ';' raw
  |> List.concat_map (fun segment ->
         if String.contains segment ':' then
           match String.split_on_char ':' segment |> List.map num with
           | [ (38 | 48) as kind; 2; _colorspace; r; g; b ] ->
               [ kind; 2; r; g; b ]
           | [ (38 | 48) as kind; 2; r; g; b ] -> [ kind; 2; r; g; b ]
           | [ (38 | 48) as kind; 5; n ] -> [ kind; 5; n ]
           | parts -> parts
         else [ num segment ])

(* Tracked SGR state (not a bare Notty.A.attr) so the renderer
   knows whether a segment carries a background at all: cells
   without one take the frame's default background (the theme
   background.base the original paints full-screen) instead of
   the terminal's own default, which showed through as ghost
   bands wherever a row's padding lost its bg. *)
type sgr_state = {
  sgr_fg : Notty.A.color option;
  sgr_bg : Notty.A.color option;
  sgr_bold : bool;
  sgr_italic : bool;
  sgr_underline : bool;
  sgr_blink : bool;
  sgr_reverse : bool;
}

let sgr_empty =
  {
    sgr_fg = None;
    sgr_bg = None;
    sgr_bold = false;
    sgr_italic = false;
    sgr_underline = false;
    sgr_blink = false;
    sgr_reverse = false;
  }

let attr_of_sgr_state ?default_bg state =
  let attr = Notty.A.empty in
  let attr =
    match state.sgr_fg with
    | Some color -> Notty.A.(attr ++ fg color)
    | None -> attr
  in
  let attr =
    match (state.sgr_bg, default_bg) with
    | Some color, _ -> Notty.A.(attr ++ bg color)
    | None, Some color -> Notty.A.(attr ++ bg color)
    | None, None -> attr
  in
  let attr =
    if state.sgr_bold then Notty.A.(attr ++ st bold) else attr
  in
  let attr =
    if state.sgr_italic then Notty.A.(attr ++ st italic) else attr
  in
  let attr =
    if state.sgr_underline then Notty.A.(attr ++ st underline)
    else attr
  in
  let attr =
    if state.sgr_blink then Notty.A.(attr ++ st blink) else attr
  in
  if state.sgr_reverse then Notty.A.(attr ++ st reverse) else attr

let sgr_apply current params =
  let ansi_color n =
    let c = Tui_themes.ansi_to_rgba (clamp_channel n) in
    Notty.A.rgb_888 ~r:c.Tui_theme.r ~g:c.g ~b:c.b
  in
  let rgb r g b =
    Notty.A.rgb_888 ~r:(clamp_channel r) ~g:(clamp_channel g)
      ~b:(clamp_channel b)
  in
  let rec go state = function
    | [] -> state
    | 0 :: rest -> go sgr_empty rest
    | 1 :: rest -> go { state with sgr_bold = true } rest
    | 2 :: rest -> go state rest (* dim: no notty equivalent *)
    | 3 :: rest -> go { state with sgr_italic = true } rest
    | 4 :: rest -> go { state with sgr_underline = true } rest
    | 5 :: rest -> go { state with sgr_blink = true } rest
    | 7 :: rest -> go { state with sgr_reverse = true } rest
    | 9 :: rest -> go state rest (* strikethrough: no notty style *)
    | 22 :: rest -> go { state with sgr_bold = false } rest
    | 23 :: rest -> go { state with sgr_italic = false } rest
    | 24 :: rest -> go { state with sgr_underline = false } rest
    | 25 :: rest -> go { state with sgr_blink = false } rest
    | 27 :: rest -> go { state with sgr_reverse = false } rest
    | 39 :: rest -> go { state with sgr_fg = None } rest
    | 49 :: rest -> go { state with sgr_bg = None } rest
    | 38 :: 2 :: r :: g :: b :: rest ->
        go { state with sgr_fg = Some (rgb r g b) } rest
    | 48 :: 2 :: r :: g :: b :: rest ->
        go { state with sgr_bg = Some (rgb r g b) } rest
    | 38 :: 5 :: n :: rest ->
        go { state with sgr_fg = Some (ansi_color n) } rest
    | 48 :: 5 :: n :: rest ->
        go { state with sgr_bg = Some (ansi_color n) } rest
    | n :: rest when n >= 30 && n <= 37 ->
        go { state with sgr_fg = Some (ansi_color (n - 30)) } rest
    | n :: rest when n >= 40 && n <= 47 ->
        go { state with sgr_bg = Some (ansi_color (n - 40)) } rest
    | n :: rest when n >= 90 && n <= 97 ->
        go { state with sgr_fg = Some (ansi_color (n - 90 + 8)) } rest
    | n :: rest when n >= 100 && n <= 107 ->
        go { state with sgr_bg = Some (ansi_color (n - 100 + 8)) } rest
    | _ :: rest -> go state rest
  in
  go current params

(* notty rejects control characters (tab included) with
   Invalid_argument, and render lines can carry them from tool
   output, paths (du-style "1.9G\t/path"), shell output or pasted
   text. Expand tabs to the next multiple-of-8 stop (the VT tab
   rule tui_feature uses) and drop other C0/C1 controls before
   any segment reaches Notty.I.string. Column tracking counts
   code points of the visible text so far in this line. *)
let sanitize_segment ~col text =
  (* notty also rejects malformed UTF-8: a lone lead byte (half a
     streamed Chinese character cut by a byte budget) raised
     Invalid_argument and killed the TUI. Legalize first: invalid
     bytes become U+FFFD, a truncated tail sequence is dropped
     until its remaining bytes arrive. *)
  let text = Tui_util.utf8_sanitize text in
  let buf = Buffer.create (String.length text + 8) in
  let col = ref col in
  let i = ref 0 in
  let n = String.length text in
  while !i < n do
    let c = text.[!i] in
    if c = '\t' then begin
      let spaces = 8 - (!col mod 8) in
      Buffer.add_string buf (String.make spaces ' ');
      col := !col + spaces;
      incr i
    end
    else if Char.code c < 0x20 || c = '\127' then incr i
    else if Char.code c >= 0xc2 && Char.code c < 0xe0 && !i + 1 < n
            && Char.code text.[!i + 1] >= 0x80
            && Char.code text.[!i + 1] < 0xa0 then
      (* C1 control encoded as UTF-8 (U+0080..U+009F): drop *)
      i := !i + 2
    else begin
      (* copy one UTF-8 code point *)
      let len =
        if Char.code c < 0x80 then 1
        else if Char.code c < 0xe0 then 2
        else if Char.code c < 0xf0 then 3
        else 4
      in
      let len = min len (n - !i) in
      Buffer.add_substring buf text !i len;
      col := !col + 1;
      i := !i + len
    end
  done;
  (Buffer.contents buf, !col)

(* Balanced pairwise concatenation: Notty.I.vcat/hcat pair up
   neighbours with a non-tail-recursive accum, so a frame with
   tens of thousands of lines (absurd terminal height, long
   panel) overflowed the stack in List.map/accum before a cell
   was drawn. Pairing iteratively keeps both the construction
   and the resulting image tree at log depth. *)
let cat_balanced empty join images =
  let rec pair acc = function
    | [] -> List.rev acc
    | [ x ] -> List.rev (x :: acc)
    | a :: b :: rest -> pair (join a b :: acc) rest
  in
  let rec go = function
    | [] -> empty
    | [ x ] -> x
    | xs -> go (pair [] xs)
  in
  go images

let vcat_balanced images =
  cat_balanced Notty.I.empty Notty.I.( <-> ) images

let hcat_balanced images =
  cat_balanced Notty.I.empty Notty.I.( <|> ) images

(* [default_bg] paints cells whose segment carries no bg (plain
   padding, unstyled text) with the frame background instead of
   the terminal default. *)
let image_of_line_uncached ?default_bg line =
  let len = String.length line in
  let col = ref 0 in
  let segments = ref [] in
  let state = ref sgr_empty in
  (* Nested Tui_theme.style composition: an outer style wraps
     inner styled segments, each opening with one combined SGR
     sequence and ending in reset, and the outer style continues
     after them (prompt bg around metadata segments, then bg
     padding; home background.base around the whole row). Every
     non-reset sequence therefore pushes the current state and a
     reset pops back to it; only the outermost reset clears.
     Adjacent segments (reset immediately followed by the next
     segment's sequence) keep the outer bg this way -- the old
     push-only-after-text heuristic lost it on the second
     segment, leaving the rest of the row on the terminal
     default background (ghost bands). *)
  let state_stack = ref [] in
  let start = ref 0 in
  let flush upto =
    if upto > !start then begin
      let text, next_col =
        sanitize_segment ~col:!col
          (String.sub line !start (upto - !start))
      in
      col := next_col;
      if text <> "" then
        segments :=
          Notty.I.string (attr_of_sgr_state ?default_bg !state) text
          :: !segments
    end
  in
  let rec scan i =
    if i < len then
      if line.[i] = '\027' && i + 1 < len && line.[i + 1] = '[' then begin
        let rec find_m j =
          if j >= len then None
          else if line.[j] = 'm' then Some j
          else find_m (j + 1)
        in
        match find_m (i + 2) with
        | Some j ->
            flush i;
            let params =
              parse_sgr_params (String.sub line (i + 2) (j - i - 2))
            in
            (if params = [ 0 ] then
               match !state_stack with
               | outer :: rest ->
                   state := outer;
                   state_stack := rest
               | [] -> state := sgr_empty
             else if
               (* Attribute toggles are orthogonal to the styled-
                  segment nesting: the selection highlight layer
                  emits bare 7m/27m inside whatever segment it
                  crosses, and tool output emits bare off-codes.
                  Pushing them made the segment's closing 0m pop
                  back to the pre-27m state, resurrecting reverse
                  video over every following segment -- the
                  transcript selection painted the sidebar layer.
                  Apply toggles to the current state and every
                  stacked outer state, without pushing, so a later
                  pop cannot resurrect a cleared attribute and a
                  set one survives the pop (highlight re-emits 7m
                  after each escape, but the stack must agree). *)
               params <> []
               && List.for_all
                    (fun p ->
                      List.mem p [ 7; 22; 23; 24; 25; 27; 39; 49 ])
                    params
             then begin
               state := sgr_apply !state params;
               state_stack :=
                 List.map
                   (fun outer -> sgr_apply outer params)
                   !state_stack
             end
             else begin
               state_stack := !state :: !state_stack;
               state := sgr_apply !state params
             end);
            start := j + 1;
            scan (j + 1)
        | None -> scan (i + 1)
      end
      else scan (i + 1)
  in
  scan 0;
  flush len;
  match List.rev !segments with
  | [] -> Notty.I.empty
  | images -> hcat_balanced images

(* Per-line image cache: at 60fps streaming most rows (history,
   sidebar, padding) are byte-identical to the previous frame,
   but every frame re-parsed their ANSI into notty segments.
   Images are immutable, so sharing is safe. Bounded: clear at
   4096 entries (a few screens of distinct rows); long lines
   bypass so one huge row cannot pin the table. *)
let line_image_cache :
    (string, Notty.A.color option * Notty.I.t) Hashtbl.t =
  Hashtbl.create 1024

let image_of_line ?default_bg line =
  if String.length line > 4096 then image_of_line_uncached ?default_bg line
  else
    match Hashtbl.find_opt line_image_cache line with
    | Some (cached_bg, image) when cached_bg = default_bg -> image
    | _ ->
        let image = image_of_line_uncached ?default_bg line in
        (* evict half instead of clear-all: switching between two
           long sessions alternates two row sets, and clear-all
           made every switch re-parse every row's ANSI *)
        if Hashtbl.length line_image_cache >= 4096 then begin
          let drop = ref 2048 in
          Hashtbl.filter_map_inplace
            (fun _ value ->
              if !drop > 0 then begin
                decr drop;
                None
              end
              else Some value)
            line_image_cache
        end;
        Hashtbl.replace line_image_cache line (default_bg, image);
        image

let notty_color (c : Tui_theme.color) =
  Notty.A.rgb_888 ~r:(clamp_channel c.r) ~g:(clamp_channel c.g)
    ~b:(clamp_channel c.b)


(* --- hyperlinks (ui/link.tsx) ---
   opentui marks every cell of an <a href> with its URL and emits
   OSC 8; notty cells carry no hyperlink, so the app layer
   resolves clicks from the rendered text (urlRanges) and the
   OSC 8 sequence is available for line-based output. *)

(* urlRanges: scheme URLs up to whitespace or angle/quote
   delimiters, sentence punctuation and closing brackets trimmed
   from the end; unparseable dropped. Byte ranges returned. *)
let url_ranges text =
  let n = String.length text in
  let starts_with i prefix =
    let m = String.length prefix in
    i + m <= n && String.sub text i m = prefix
  in
  let is_url_char c =
    not
      (c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '<'
       || c = '>' || c = '"' || c = '\'' || c = '`')
  in
  let is_trim c =
    c = ')' || c = ',' || c = '.' || c = ';' || c = ':' || c = '!'
    || c = '?' || c = ']'
  in
  let rec scan i acc =
    if i >= n then List.rev acc
    else if starts_with i "http://" || starts_with i "https://" then
      let rec extend j =
        if j < n && is_url_char text.[j] then extend (j + 1) else j
      in
      let raw_end = extend i in
      let rec trim j =
        if j > i && is_trim text.[j - 1] then trim (j - 1) else j
      in
      let stop = trim raw_end in
      let href = String.sub text i (stop - i) in
      (* URL.canParse: a host must follow the scheme *)
      let host_start =
        if starts_with i "https://" then i + 8 else i + 7
      in
      if stop > host_start then
        scan raw_end ((i, stop, href) :: acc)
      else scan raw_end acc
    else scan (i + 1) acc
  in
  scan 0 []

(* OSC 8 hyperlink sequence around display text *)
let osc8 ~href text =
  "\027]8;;" ^ href ^ "\027\\" ^ text ^ "\027]8;;\027\\"

(* clickedLink over plain rendered lines: the URL whose range
   covers cell (x, y), if any. A wrapped link resolves on any
   row it occupies because each row's text carries its segment
   only when the URL itself is printed there. *)
let link_at_lines lines ~x ~y =
  match (if y < 0 then None else List.nth_opt lines y) with
  | None -> None
  | Some line ->
      url_ranges line
      |> List.find_map (fun (start, stop, href) ->
             let col_start =
               Tui.text_width (String.sub line 0 start)
             in
             let col_stop =
               col_start
               + Tui.text_width (String.sub line start (stop - start))
             in
             if x >= col_start && x < col_stop then Some href
             else None)

(* A frame image covers its full rectangle: rows shorter than
   [width] (or than the widest row) and missing rows under
   [height] are filled with [default_bg] spaces, never notty
   void -- void cells are transparent in Term.image diffing, so
   the previous frame showed through as ghost residue wherever
   a row shrank (dialog close, prompt narrowing, resize). *)
let image_of_lines ?default_bg ?width ?height lines =
  let images =
    Tui_util.map_tail (image_of_line ?default_bg) lines
  in
  let width =
    match width with
    | Some width -> max 0 width
    | None ->
        List.fold_left
          (fun acc image -> max acc (Notty.I.width image))
          0 images
  in
  let fill_attr =
    match default_bg with
    | Some color -> Notty.A.(empty ++ bg color)
    | None -> Notty.A.empty
  in
  let images =
    Tui_util.map_tail
      (fun image ->
        let missing = width - Notty.I.width image in
        if missing <= 0 then image
        else
          Notty.I.(image <|> char fill_attr ' ' missing 1))
      images
  in
  let image = vcat_balanced images in
  match height with
  | Some frame_height when Notty.I.height image < frame_height ->
      let missing = frame_height - Notty.I.height image in
      let fill = Notty.I.char fill_attr ' ' width missing in
      Notty.I.(image <-> fill)
  | _ -> image

(* Dialog backdrop: rgba(0,0,0,150) over the base (ui/dialog.tsx).
   notty cells have no alpha, so scale every truecolor fg/bg in
   the ANSI base lines by (255-150)/255 before parsing them back.
   Segments without an explicit color take the dimmed frame
   background, where the original darkens the default
   background too. *)
let dim_channel c = clamp_channel c * (255 - 150) / 255

let dim_color (c : Tui_theme.color) : Tui_theme.color =
  {
    c with
    r = dim_channel c.r;
    g = dim_channel c.g;
    b = dim_channel c.b;
  }

let dim_line line =
  let len = String.length line in
  let buf = Buffer.create (len + 16) in
  let rec scan i =
    if i < len then
      if line.[i] = '\027' && i + 1 < len && line.[i + 1] = '[' then begin
        let rec find_m j =
          if j >= len then None
          else if line.[j] = 'm' then Some j
          else find_m (j + 1)
        in
        match find_m (i + 2) with
        | Some j ->
            let params =
              parse_sgr_params (String.sub line (i + 2) (j - i - 2))
            in
            let rec dim = function
              | (38 | 48) as kind :: 2 :: r :: g :: b :: rest ->
                  kind :: 2 :: dim_channel r :: dim_channel g
                  :: dim_channel b :: dim rest
              | p :: rest -> p :: dim rest
              | [] -> []
            in
            Buffer.add_string buf "\027[";
            Buffer.add_string buf
              (String.concat ";" (List.map string_of_int (dim params)));
            Buffer.add_char buf 'm';
            scan (j + 1)
        | None ->
            Buffer.add_char buf line.[i];
            scan (i + 1)
      end
      else begin
        Buffer.add_char buf line.[i];
        scan (i + 1)
      end
  in
  scan 0;
  Buffer.contents buf

(* Dimmed backdrop rows repeat verbatim across dialog frames
   (only the spinner/footer row changes); memoize per line so a
   static dialog does not re-allocate the whole dimmed screen
   every frame. Bounded: clear past 1024 rows / long rows are
   not retained. Frame output bytes are unchanged (span diff
   already emits 0 for a static dialog). *)
let dim_cache : (string, string) Hashtbl.t = Hashtbl.create 256

let dim_line_cached line =
  match Hashtbl.find_opt dim_cache line with
  | Some dimmed -> dimmed
  | None ->
      let dimmed = dim_line line in
      if String.length line <= 4096 then begin
        if Hashtbl.length dim_cache >= 1024 then Hashtbl.clear dim_cache;
        Hashtbl.replace dim_cache line dimmed
      end;
      dimmed

let dim_lines lines = Tui_util.map_tail dim_line_cached lines

let dim_image_of_lines ?default_bg ?width ?height lines =
  let default_bg =
    Option.map
      (fun (c : Tui_theme.color) -> notty_color (dim_color c))
      default_bg
  in
  image_of_lines ?default_bg ?width ?height (dim_lines lines)

let image_of_state ~width ~height state =
  image_of_lines
    ~default_bg:(notty_color state.Tui.theme.background_base)
    ~width ~height
    (Tui.render_lines ~width ~height state)

let image_of_dialog ~width ~height dialog =
  image_of_lines
    ~default_bg:(notty_color dialog.Tui_dialog.theme.background_base)
    ~width ~height
    (Tui_dialog.render_lines ~width ~height dialog)

(* Render an image to a string; used by tests to diff against the
   pure render lines exactly as the spike did. *)
let render_to_string ?(cap = Notty.Cap.dumb) ~width ~height image =
  let buf = Buffer.create 4096 in
  Notty.Render.to_buffer buf cap (0, 0) (width, height) image;
  Buffer.contents buf

(* --- frame diff renderer ---

   Notty_unix.Term.image is a whole-screen repaint on every draw:
   Render.to_buffer emits every row, and each row begins with
   SGR-reset + erase-to-EOL, so the terminal first clears the row
   to its own default background and only then paints the cells.
   On a fast GPU terminal (Windows Terminal under WSL, ~59fps
   measured) that is invisible; on GNOME Terminal/VTE under native
   Ubuntu the intermediate cleared bands show as dark ghost lines
   jumping around the logo/prompt, and processing ~20KB of
   truecolor repaint per frame at 220x60 drags the loop to a few
   fps. The original renderer (OpenTUI) diffs cells and wraps the
   frame in DEC synchronized output (mode 2026) where supported.

   Mirror that here at row granularity: render each row to its
   ANSI string, emit only changed rows (cursor-addressed, no
   erase-to-EOL anywhere), in one write, wrapped in synchronized
   output where the capability policy below allows it. An
   unchanged frame emits nothing at all. *)
(* DEC 2026 synchronized output, following the original
   renderer's "auto" policy (OpenTUI >= 0.8, verified against
   the v2.5.1 binary in a pty): at startup it sends a capability
   query batch -- DECRQM for modes 1016/2027/2031/1004/2004/2026,
   XTGETTCAP RGB/Tc, XTVERSION, kitty keyboard/graphics queries
   -- terminated by DA1, and applies replies whenever they
   arrive. Frames are wrapped by default; the wrapper is
   removed in a remote session (SSH/mosh env) once the terminal
   has answered without reporting mode 2026, and inside a
   multiplexer (tmux/screen/Zellij), whose own answer does not
   describe the client terminal. A partial implementation (web
   terminals in particular) buffers the frame waiting for the
   sync-end and shows a black screen for seconds, and a chunk
   boundary inside the buffered frame leaks escape tails as
   text, so here an answered terminal that did not report 2026
   never gets the wrapper, local or remote -- one step stricter
   than the original, which keeps wrapping locally. Before any
   answer, only terminals known to implement it are wrapped.
   OPENCODE_SYNC_OUTPUT=1/0 overrides either way; the row diff
   alone prevents ghosting everywhere else. *)
let env_set name =
  match Sys.getenv_opt name with Some "" | None -> false | Some _ -> true

let term_name () = Option.value (Sys.getenv_opt "TERM") ~default:""

let term_has prefix =
  let term = term_name () in
  String.length term >= String.length prefix
  && String.sub term 0 (String.length prefix) = prefix

let remote_session () =
  env_set "SSH_CONNECTION" || env_set "SSH_CLIENT" || env_set "SSH_TTY"
  || env_set "MOSH_CONNECTION"

let multiplexer_session () =
  env_set "TMUX" || env_set "STY" || env_set "ZELLIJ"
  || term_has "tmux" || term_has "screen" || term_has "zellij"

(* Capability replies, fed by the input decoder below. [reported]
   is the DECRQM 2026 answer (mode recognized), [answered] turns
   true on the DA1 reply that terminates the query batch (or on
   the DECRQM reply itself). *)
let sync_reported : bool option ref = ref None
let caps_answered = ref false

(* Replies to the rest of the startup batch, recorded as they
   arrive: DECRPM mode support (1016 SGR pixel mouse, 2027
   grapheme clustering, 2031 color-scheme notifications, 1004
   focus tracking, 2004 bracketed paste), XTGETTCAP RGB/Tc and
   XTVERSION (truecolor), kitty keyboard flags and graphics.
   Focus (CSI I/O) and color-scheme reports (CSI ?997;Ps n)
   are consumed here too so they never reach the key decoder. *)
let caps_modes : (int, bool) Hashtbl.t = Hashtbl.create 8
let caps_mode_supported mode =
  Hashtbl.find_opt caps_modes mode |> Option.value ~default:false

let truecolor_reported = ref false
let terminal_version : string option ref = ref None
let kitty_keyboard_flags : int option ref = ref None
let kitty_graphics_reported = ref false
let terminal_focused = ref true

(* Focus-in after switching away (web terminal tab remount)
   can land on a cleared screen at the same size: the row
   diff would emit nothing and the pending question options
   stay gone. Flag a full repaint for the next draw. *)
let focus_repaint_pending = ref false

let take_focus_repaint () =
  let pending = !focus_repaint_pending in
  focus_repaint_pending := false;
  pending
let color_scheme_reported : int option ref = ref None

let note_caps_mode mode ps =
  let supported = ps <> 0 in
  Hashtbl.replace caps_modes mode supported;
  caps_answered := true;
  if mode = 2026 then sync_reported := Some supported

let note_sync_reported supported =
  sync_reported := Some supported;
  caps_answered := true

let note_caps_answered () = caps_answered := true

let hex_decode text =
  let value c =
    if c >= '0' && c <= '9' then Char.code c - Char.code '0'
    else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
    else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
    else -1
  in
  let buf = Buffer.create (String.length text / 2) in
  let rec go i =
    if i + 1 < String.length text then begin
      let hi = value text.[i] and lo = value text.[i + 1] in
      if hi >= 0 && lo >= 0 then
        Buffer.add_char buf (Char.chr ((hi * 16) + lo));
      go (i + 2)
    end
  in
  go 0;
  Buffer.contents buf

(* DCS 1 + r <hex key> = <hex value> ; ... : RGB or Tc present
   means 24-bit color. *)
let note_xtgettcap body =
  caps_answered := true;
  if String.length body > 3 && String.sub body 0 3 = "1+r" then
    String.sub body 3 (String.length body - 3)
    |> String.split_on_char ';'
    |> List.iter (fun entry ->
           let key =
             match String.index_opt entry '=' with
             | Some i -> String.sub entry 0 i
             | None -> entry
           in
           match hex_decode key with
           | "RGB" | "Tc" -> truecolor_reported := true
           | _ -> ())

(* DCS > | <name> <version>: the terminals the original trusts
   for truecolor by name. *)
let note_xtversion body =
  caps_answered := true;
  if String.length body > 2 && String.sub body 0 2 = ">|" then begin
    let name = String.sub body 2 (String.length body - 2) in
    terminal_version := Some name;
    let lower = String.lowercase_ascii name in
    let contains sub =
      let n = String.length lower and m = String.length sub in
      let rec go i =
        i + m <= n && (String.sub lower i m = sub || go (i + 1))
      in
      go 0
    in
    if
      List.exists contains
        [ "kitty"; "ghostty"; "wezterm"; "foot"; "xterm"; "iterm";
          "tmux"; "contour"; "rio"; "alacritty"; "tabby" ]
    then truecolor_reported := true
  end

(* Startup capability query batch, as the original sends it:
   DECRQM 1016/2027/2031/1004/2004/2026, XTGETTCAP RGB/Tc,
   XTVERSION, kitty keyboard + graphics queries, DA1 last as
   the terminator every terminal answers. Replies are consumed
   by the input decoder whenever they arrive. *)
let caps_query =
  "\027[?1016$p\027[?2027$p\027[?2031$p\027[?1004$p\027[?2004$p\
   \027[?2026$p"
  ^ "\027P+q524742;5463\027\\"
  ^ "\027[>q"
  ^ "\027[?u"
  ^ "\027_Gi=31,s=1,v=1,a=q,t=d,f=24;AAAA\027\\"
  ^ "\027[c"

let synchronized_output () =
  match Sys.getenv_opt "OPENCODE_SYNC_OUTPUT" with
  | Some ("1" | "true") -> true
  | Some ("0" | "false") -> false
  | _ ->
      if multiplexer_session () then false
      else
        match !sync_reported with
        | Some supported -> supported
        | None ->
            if !caps_answered then false
            else
              List.exists term_has
                [ "xterm-kitty"; "wezterm"; "xterm-ghostty"; "foot";
                  "contour"; "rio"; "tabby" ]
              || env_set "KITTY_WINDOW_ID" || env_set "WEZTERM_PANE"
              || env_set "GHOSTTY_RESOURCES_DIR" || env_set "WT_SESSION"
              || (match Sys.getenv_opt "TERM_PROGRAM" with
                 | Some ("iTerm.app" | "WezTerm" | "ghostty" | "vscode") ->
                     true
                 | _ -> false)

(* Drop SGR sequences identical to the last one emitted: notty
   restates the full truecolor style at every run and row start,
   which is roughly a third of a full frame's bytes. Cursor moves
   do not reset SGR, so a repeat anywhere later is a no-op. On a
   slow web terminal those bytes are frame time. *)
(* Truecolor detection following the original: COLORTERM
   truecolor/24bit or OPENTUI_FORCE_TRUECOLOR=1/true enables
   24-bit output in every mode; inside GNU Screen neither a reply
   nor COLORTERM enables it (Screen drops 24-bit colors unless
   its truecolor setting is on), so Screen stays 256-color. In a
   remote session only the color-depth keys describe the far
   endpoint, so TERM_PROGRAM and friends are ignored there. The
   original also enables rgb from XTGETTCAP RGB/Tc and XTVERSION
   replies (kitty/Ghostty/WezTerm/foot/XTerm/iTerm2/tmux); the
   local heuristics below cover the same terminals by name.
   Without truecolor, quantize SGR to the xterm cube/gray ramp:
   ESC[38;5;244m is half the bytes of ESC[38;2;128;128;128m, and
   a full tab-switch frame carries hundreds of them. *)
let truecolor_terminal () =
  if
    match Sys.getenv_opt "OPENTUI_FORCE_TRUECOLOR" with
    | Some ("1" | "true") -> true
    | _ -> false
  then true
  else if (env_set "STY" || term_has "screen") && not (env_set "TMUX") then
    false
  else if !truecolor_reported then true
  else
    match Sys.getenv_opt "COLORTERM" with
    | Some ("truecolor" | "24bit" | "yes") -> true
    | _ ->
        if remote_session () then false
        else
          List.exists term_has
            [ "xterm-kitty"; "xterm-ghostty"; "wezterm"; "foot";
              "alacritty"; "contour"; "rio"; "tabby"; "mintty" ]
          || env_set "KITTY_WINDOW_ID" || env_set "WEZTERM_PANE"
          || env_set "GHOSTTY_RESOURCES_DIR" || env_set "WT_SESSION"
          || env_set "ALACRITTY_WINDOW_ID" || env_set "ALACRITTY_SOCKET"
          || (match Sys.getenv_opt "TERM_PROGRAM" with
             | Some
                 ("iTerm.app" | "WezTerm" | "ghostty" | "vscode"
                 | "WarpTerminal" | "Tabby") ->
                 true
             | _ -> false)

let quantize_component v =
  if v < 48 then 0 else if v < 115 then 1 else (v - 35) / 40

let quantize_rgb r g b =
  if r = g && g = b && r > 8 && r < 248 then 232 + ((r - 8) / 10)
  else
    16 + (36 * quantize_component r) + (6 * quantize_component g)
    + quantize_component b

let quantize_sgr seq =
  if truecolor_terminal () then seq
  else
    let body = String.sub seq 2 (String.length seq - 3) in
    let parts = String.split_on_char ';' body in
    let rec go = function
      | ("38" | "48") as kind :: "2" :: r :: g :: b :: rest ->
          let n =
            quantize_rgb (int_of_string r) (int_of_string g)
              (int_of_string b)
          in
          kind :: "5" :: string_of_int n :: go rest
      | part :: rest -> part :: go rest
      | [] -> []
    in
    try "\027[" ^ String.concat ";" (go parts) ^ "m" with _ -> seq

let dedup_sgr text =
  let len = String.length text in
  let buf = Buffer.create len in
  let last = ref "" in
  let rec go i =
    if i < len then
      if text.[i] = '\027' && i + 1 < len && text.[i + 1] = '[' then begin
        let rec skip j =
          if j < len then
            let c = Char.code text.[j] in
            if c >= 0x40 && c <= 0x7E then j + 1 else skip (j + 1)
          else j
        in
        let stop = skip (i + 2) in
        let seq = String.sub text i (stop - i) in
        let seq =
          if stop > i + 2 && text.[stop - 1] = 'm' then quantize_sgr seq
          else seq
        in
        if stop > i + 2 && text.[stop - 1] = 'm' then begin
          if seq <> !last then begin
            Buffer.add_string buf seq;
            last := seq
          end
        end
        else Buffer.add_string buf seq;
        go stop
      end
      else begin
        Buffer.add_char buf text.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

type frame_diff = {
  mutable prev_rows : string array;
  mutable prev_size : int * int;
  mutable prev_cursor : (int * int) option;
  mutable prev_cursor_style : int option;
  mutable force_full : bool;
}

let create_frame_diff () =
  {
    prev_rows = [||];
    prev_size = (0, 0);
    prev_cursor = None;
    prev_cursor_style = None;
    force_full = true;
  }

let invalidate_frame diff = diff.force_full <- true

(* Render.line puts erase (SGR reset + ESC[K) before the final
   text run of every row; that clear-to-default-bg is the ghost
   band. The row paints the full frame width, so the erase is
   never needed. *)
let strip_erase row =
  let len = String.length row in
  let buf = Buffer.create len in
  let rec go i =
    if i < len then
      if
        i + 2 < len
        && row.[i] = '\027' && row.[i + 1] = '[' && row.[i + 2] = 'K'
      then go (i + 3)
      else begin
        Buffer.add_char buf row.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

let frame_rows ~width ~height image =
  let buf = Buffer.create (width * 4) in
  Array.init height (fun y ->
      Buffer.clear buf;
      Notty.Render.to_buffer buf Notty.Cap.ansi (0, y) (width, 1) image;
      strip_erase (Buffer.contents buf))

(* Span diff within a changed row: a typed character changes one
   cell of a 160-wide row, but repainting the whole row ships
   ~350 bytes of padding spaces and truecolor SGR runs to the
   terminal every keystroke -- on VTE (native Ubuntu) that byte
   volume, not the ~1ms render, is what makes typing feel heavy.
   Tokenize old/new rows (escape sequences are zero-width style
   tokens, other tokens are single codepoints), find the common
   prefix/suffix, and repaint only the span between them. Both
   rows paint the full frame width, so equal prefix/suffix widths
   imply equal span widths: the suffix already on screen stays
   correctly placed. Style state at the span start is restored by
   replaying the prefix escape tokens. Fall back to the full row
   when token widths do not sum to the frame width (grapheme
   clusters split per codepoint) or when the span ends with a
   style change that would restyle the suffix. *)
type row_token = { text : string; cells : int; escape : bool }

let row_tokens row =
  let len = String.length row in
  let rec go i acc =
    if i >= len then List.rev acc
    else if row.[i] = '\027' && i + 1 < len && row.[i + 1] = '[' then begin
      let rec skip j =
        if j < len then
          let c = Char.code row.[j] in
          if c >= 0x40 && c <= 0x7E then j + 1 else skip (j + 1)
        else j
      in
      let stop = skip (i + 2) in
      go stop
        ({ text = String.sub row i (stop - i); cells = 0; escape = true }
         :: acc)
    end
    else begin
      let lead = Char.code row.[i] in
      let size =
        if lead < 0x80 then 1
        else if lead >= 0xF0 then 4
        else if lead >= 0xE0 then 3
        else if lead >= 0xC0 then 2
        else 1
      in
      let size = min size (len - i) in
      let text = String.sub row i size in
      go (i + size)
        ({ text; cells = Tui_util.grapheme_width text; escape = false }
         :: acc)
    end
  in
  go 0 []

(* Cell-level diff within a changed row, as the original
   renderer does: parse both rows into cells (text + absolute
   SGR state; a wide glyph occupies its cell plus a
   continuation), then emit only the runs of differing cells,
   cursor-addressed, merging runs separated by a gap shorter
   than a cursor move. Two edits at opposite ends of a wide
   row no longer repaint everything between them. Falls back
   to the full row when token widths do not sum to the frame
   width (grapheme clusters split per codepoint). *)
type row_cell = { ctext : string; cstyle : string; cwide : bool }

let row_cells row width =
  let tokens = row_tokens row in
  let cells = Array.make width { ctext = " "; cstyle = ""; cwide = false } in
  let style = ref "" in
  let x = ref 0 in
  let ok = ref true in
  List.iter
    (fun token ->
      if token.escape then style := token.text
      else if token.cells = 0 then begin
        (* combining mark: attach to the previous cell *)
        if !x > 0 then
          let prev = cells.(!x - 1) in
          cells.(!x - 1) <- { prev with ctext = prev.ctext ^ token.text }
        else ok := false
      end
      else if !x + token.cells > width then ok := false
      else begin
        cells.(!x) <-
          { ctext = token.text; cstyle = !style; cwide = token.cells > 1 };
        if token.cells > 1 then
          cells.(!x + 1) <-
            { ctext = ""; cstyle = !style; cwide = true };
        x := !x + token.cells
      end)
    tokens;
  if !ok && !x = width then Some cells else None

let row_span_output ~width ~y prev row =
  let full_row () = Printf.sprintf "\027[%d;1H" (y + 1) ^ row in
  match (row_cells prev width, row_cells row width) with
  | Some prev_cells, Some cells ->
      let changed x =
        prev_cells.(x).ctext <> cells.(x).ctext
        || prev_cells.(x).cstyle <> cells.(x).cstyle
      in
      (* runs of changed cells; merge across an unchanged gap
         of at most 4 cells (cheaper than a cursor move) *)
      let runs = ref [] in
      let x = ref 0 in
      while !x < width do
        if changed !x then begin
          let start = !x in
          let stop = ref (!x + 1) in
          let gap = ref 0 in
          while !stop < width && !gap <= 4 do
            if changed !stop then gap := 0 else incr gap;
            incr stop
          done;
          let stop = !stop - !gap in
          (* never split a wide glyph at a run edge *)
          let start =
            if start > 0 && cells.(start).ctext = "" then start - 1
            else start
          in
          let stop =
            if stop < width && cells.(stop).ctext = "" then stop + 1
            else stop
          in
          runs := (start, stop) :: !runs;
          x := stop
        end
        else incr x
      done;
      (match List.rev !runs with
      | [] -> ""
      | runs ->
          let buf = Buffer.create 256 in
          List.iter
            (fun (start, stop) ->
              Buffer.add_string buf
                (Printf.sprintf "\027[%d;%dH" (y + 1) (start + 1));
              let style = ref "" in
              for x = start to stop - 1 do
                let cell = cells.(x) in
                if cell.ctext <> "" then begin
                  if cell.cstyle <> !style then begin
                    Buffer.add_string buf cell.cstyle;
                    style := cell.cstyle
                  end;
                  Buffer.add_string buf cell.ctext
                end
              done;
              (* restore the style of the unchanged suffix *)
              if stop < width && cells.(stop).cstyle <> !style then
                Buffer.add_string buf cells.(stop).cstyle)
            runs;
          let output = Buffer.contents buf in
          if String.length output < String.length row then output
          else full_row ())
  | _ -> full_row ()

let diff_frame_output ?cursor_style diff ~width ~height image ~cursor =
  let rows = frame_rows ~width ~height image in
  let full =
    diff.force_full || diff.prev_size <> (width, height)
    || Array.length diff.prev_rows <> height
  in
  let changed =
    let acc = ref [] in
    for y = height - 1 downto 0 do
      if full || diff.prev_rows.(y) <> rows.(y) then acc := y :: !acc
    done;
    !acc
  in
  if
    changed = [] && cursor = diff.prev_cursor
    && cursor_style = diff.prev_cursor_style && not full
  then ""
  else begin
    let buf = Buffer.create 4096 in
    let sync = synchronized_output () in
    if sync then Buffer.add_string buf "\027[?2026h";
    Buffer.add_string buf "\027[?25l";
    List.iter
      (fun y ->
        if full then begin
          Buffer.add_string buf (Printf.sprintf "\027[%d;1H" (y + 1));
          Buffer.add_string buf rows.(y)
        end
        else
          Buffer.add_string buf
            (row_span_output ~width ~y diff.prev_rows.(y) rows.(y)))
      changed;
    (match cursor with
    | Some (x, y) ->
        (* DECSCUSR: config cursor style/blinking (default
           block blinking = 1); without it the shape is
           whatever the terminal was left in *)
        (match cursor_style with
         | Some style ->
             Buffer.add_string buf (Printf.sprintf "\027[%d q" style)
         | None -> ());
        Buffer.add_string buf
          (Printf.sprintf "\027[%d;%dH\027[?25h" (y + 1) (x + 1))
    | None -> Buffer.add_string buf "\027[?25l");
    if sync then Buffer.add_string buf "\027[?2026l";
    diff.prev_rows <- rows;
    diff.prev_size <- (width, height);
    diff.prev_cursor <- cursor;
    diff.prev_cursor_style <- cursor_style;
    diff.force_full <- false;
    dedup_sgr (Buffer.contents buf)
  end

(* One frame, one write loop: a partial Unix.write of a large
   frame truncates it mid-row and leaves the rest as ghost
   residue until the next repaint. *)
let write_frame text =
  if text <> "" then
    try
      let bytes = Bytes.of_string text in
      let rec go offset =
        if offset < Bytes.length bytes then
          let written =
            Unix.write Unix.stdout bytes offset
              (Bytes.length bytes - offset)
          in
          if written > 0 then go (offset + written)
      in
      go 0
    with Unix.Unix_error _ -> ()

(* --- notty events -> Tui / Tui_dialog keys --- *)

let has_mod mods m = List.mem m mods

let utf8_of_uchar u =
  let buf = Buffer.create 4 in
  Buffer.add_utf_8_uchar buf u;
  Buffer.contents buf

(* CR/LF normalization (docs/NOTTY-SPIKE.md): notty reports the
   return key (CR) as ASCII 'M' + ctrl and ctrl+j (LF) as `Enter.
   Original opencode: return submits (input.submit), ctrl+j inserts
   a newline (input.newline), so CR maps to Tui.Enter and LF to a
   literal newline character appended to the input.

   This only works if the tty does not translate CR to NL first:
   notty's Term.create clears icanon/echo but leaves ICRNL on, so
   on a default terminal the return key arrived as LF (`Enter) and
   was inserted as a newline instead of submitting. create_term
   clears icrnl/inlcr/igncr before Term.create (as lib/tui.ml and
   lib/mini.ml already do for their raw modes) and release_term
   restores the original settings after Term.release. *)
let saved_tc : Unix.terminal_io option ref = ref None

let disable_cr_translation () =
  try
    let tc = Unix.tcgetattr Unix.stdin in
    if !saved_tc = None then saved_tc := Some tc;
    Unix.tcsetattr Unix.stdin Unix.TCSANOW
      { tc with c_icrnl = false; c_inlcr = false; c_igncr = false }
  with Unix.Unix_error _ -> ()

(* notty enables 1002 (button-event) only, so plain mouse moves
   never arrive and hover states (tab highlight + close glyph,
   footer/toast hover) are dead. opentui tracks any-event (1003);
   enable it ourselves and decode the move reports below. *)
let write_stdout_early text =
  try
    let bytes = Bytes.of_string text in
    ignore (Unix.write Unix.stdout bytes 0 (Bytes.length bytes))
  with Unix.Unix_error _ -> ()

(* Terminal-mode restore on every exit path. The original's exit
   sequence (captured from the v2.5.1 binary in a pty) turns off
   mouse tracking (1003/1002/1000/1006), bracketed paste (2004)
   and the alternate screen (1049), resets the cursor style and
   shows the cursor. Ours additionally pops the kitty keyboard
   stack and clears the modes notty enables (1005/1015) plus
   focus (1004) and synchronized output (2026), so a crash or
   kill mid-turn cannot leave the shell eating SGR mouse reports
   (35;52;24M...) at the prompt. Emitted on normal release, from
   at_exit (uncaught exception / exit), and from a C signal
   handler for SIGINT/SIGTERM/SIGHUP/SIGQUIT and crash signals
   (SIGSEGV/SIGABRT/SIGBUS/SIGFPE), where OCaml handlers never
   run. The C handler is armed only while a term is active, so
   editor suspend and non-TUI commands are unaffected. *)
let restore_sequence =
  "\027[<u"
  ^ "\027[?1003l\027[?1002l\027[?1000l\027[?1005l\027[?1015l\
     \027[?1006l"
  ^ "\027[?2004l\027[?1004l\027[?2026l\027[?1049l"
  ^ "\027[0 q\027[?25h\027[0m"

external term_restore_install : string -> unit
  = "ocaml_term_restore_install"

external term_restore_set_active : bool -> unit
  = "ocaml_term_restore_set_active"

let term_active = ref false
let restore_installed = ref false

let install_term_restore () =
  if not !restore_installed then begin
    restore_installed := true;
    (* Capture the pre-TUI termios before raw mode is set. *)
    (try term_restore_install restore_sequence with _ -> ());
    at_exit (fun () ->
        if !term_active then begin
          term_active := false;
          write_stdout_early restore_sequence
        end)
  end

let create_term ?(mouse = true) () =
  install_term_restore ();
  disable_cr_translation ();
  let term = Notty_unix.Term.create ~mouse ~bpaste:true () in
  if mouse then write_stdout_early "\027[?1003h";
  term_active := true;
  (try term_restore_set_active true with _ -> ());
  term

let release_term term =
  term_active := false;
  (try term_restore_set_active false with _ -> ());
  write_stdout_early restore_sequence;
  Notty_unix.Term.release term;
  match !saved_tc with
  | Some tc ->
      saved_tc := None;
      (try Unix.tcsetattr Unix.stdin Unix.TCSANOW tc
       with Unix.Unix_error _ -> ())
  | None -> ()

(* After an external editor suspend (release_term), re-apply the
   CR setting before refreshing, or Enter breaks again. *)
let resume_term term =
  disable_cr_translation ();
  Notty_unix.Term.refresh term;
  write_stdout_early "\027[?1003h";
  term_active := true;
  try term_restore_set_active true with _ -> ()

(* Plain return only: CR arrives as ASCII 'M' + ctrl alone.
   Modified return (shift/ctrl/alt+return, input.newline) is
   mapped to `Enter by the kitty decoder below, like ctrl+j
   (LF). *)
let is_return = function
  | `Key (`ASCII ('M' | 'm'), mods) -> mods = [ `Ctrl ]
  | _ -> false

let is_newline = function `Key (`Enter, _) -> true | _ -> false

let is_ctrl letter = function
  | `Key (`ASCII c, mods) ->
      has_mod mods `Ctrl && Char.lowercase_ascii c = letter
  | _ -> false

let is_shift_tab = function
  | `Key (`Tab, mods) -> has_mod mods `Shift
  | _ -> false

(* Plain text of a key event, if it is text input: ASCII/Uchar with
   no ctrl/meta (shift alone is fine, the character already carries
   its case). *)
let text_of_event = function
  | `Key (`ASCII c, mods)
    when (not (has_mod mods `Ctrl)) && not (has_mod mods `Meta) ->
      Some (String.make 1 c)
  | `Key (`Uchar u, mods)
    when (not (has_mod mods `Ctrl)) && not (has_mod mods `Meta) ->
      Some (utf8_of_uchar u)
  | _ -> None

let tui_key_of_event (event : Notty.Unescape.event) : Tui.key option =
  match event with
  | `Mouse _ | `Paste _ -> None
  | `Key _ ->
      if is_return event then Some Tui.Enter
      else if is_newline event then Some (Tui.Char "\n")
      else if is_ctrl 'c' event then Some Tui.Ctrl_c
      else if is_ctrl 'd' event then Some Tui.Ctrl_d
      else if is_ctrl 'l' event then Some Tui.Ctrl_l
      else
        match event with
        | `Key (`Escape, []) -> Some Tui.Escape
        | `Key (`Backspace, _) -> Some Tui.Backspace
        | _ -> (
            match text_of_event event with
            | Some text -> Some (Tui.Char text)
            | None -> Some Tui.Other)

(* Dialog keys (config/keybind.ts dialog.select bindings): ctrl+p prev,
   ctrl+n next, arrows, pageup/pagedown, home/end, return submit,
   esc/ctrl+c close, typing filters. LF is not submit here. *)
let dialog_key_of_event (event : Notty.Unescape.event) : Tui_dialog.key =
  if is_return event then Tui_dialog.Enter
  else if is_ctrl 'p' event then Tui_dialog.Ctrl_p
  else if is_ctrl 'n' event then Tui_dialog.Ctrl_n
  else if is_ctrl 'c' event then Tui_dialog.Ctrl_c
  else if is_ctrl 'r' event then Tui_dialog.Ctrl_r
  else if is_ctrl 'd' event then Tui_dialog.Ctrl_d
  else
    match event with
    | `Key (`Tab, _) -> Tui_dialog.Tab
    | `Key (`Escape, []) -> Tui_dialog.Escape
    | `Key (`Arrow `Up, _) -> Tui_dialog.Up
    | `Key (`Arrow `Down, _) -> Tui_dialog.Down
    | `Key (`Arrow `Left, _) -> Tui_dialog.Left
    | `Key (`Arrow `Right, _) -> Tui_dialog.Right
    | `Key (`Page `Up, _) -> Tui_dialog.Page_up
    | `Key (`Page `Down, _) -> Tui_dialog.Page_down
    | `Key (`Home, _) -> Tui_dialog.Home
    | `Key (`End, _) -> Tui_dialog.End
    | `Key (`Backspace, _) -> Tui_dialog.Backspace
    | _ -> (
        match text_of_event event with
        | Some text -> Tui_dialog.Char text
        | None -> Tui_dialog.Other)

(* Key as Tui_dialog.global_step expects it outside a dialog:
   ctrl+p opens the palette, ctrl+x is the leader Char "\024",
   the following character selects the leader command. *)
let global_key_of_event (event : Notty.Unescape.event) : Tui_dialog.key =
  if is_ctrl 'p' event then Tui_dialog.Ctrl_p
  else if is_ctrl 'x' event then Tui_dialog.Char "\024"
  else dialog_key_of_event event

(* --- application state: TUI + optional dialog + leader --- *)

type app = {
  tui : Tui.state;
  dialog : Tui_dialog.state option;
  leader : Tui_dialog.leader_state;
  width : int;
  height : int;
  pasting : bool;
  mouse : (int * int) option;
}

type app_action =
  | Continue
  | Exit
  | Submit of string
  | Command of string

type term_event =
  [ Notty.Unescape.event
  | `Resize of (int * int)
  | `End
  | `Hover of (int * int)
    (* SGR button-35 motion: no button held. Distinct from
       notty Drag (button held) so hover can never start a
       text selection / tab drag / scrollbar drag. *) ]

let create_app ?(width = 80) ?(height = 24) tui =
  let width, height = Tui_util.clamp_terminal_size width height in
  {
    tui;
    dialog = None;
    leader = Tui_dialog.Idle;
    width;
    height;
    pasting = false;
    mouse = None;
  }

let image_of_app app =
  match app.dialog with
  | Some dialog -> image_of_dialog ~width:app.width ~height:app.height dialog
  | None -> image_of_state ~width:app.width ~height:app.height app.tui

let command_action = function
  | "app.exit" -> Exit
  | command -> Command command

let step_app app (event : term_event) =
  match event with
  | `Resize (width, height) ->
      ({ app with width = max 1 width; height = max 1 height }, Continue)
  | `End -> (app, Exit)
  | `Mouse (_, pos, _) -> ({ app with mouse = Some pos }, Continue)
  | `Hover pos -> ({ app with mouse = Some pos }, Continue)
  | `Paste `Start -> ({ app with pasting = true }, Continue)
  | `Paste `End -> ({ app with pasting = false }, Continue)
  | `Key _ as event ->
      if app.pasting then begin
        (* Bracketed paste: literal text, no keybinding or submit
           interpretation; return/newline paste as newline chars. *)
        let text =
          if is_return event || is_newline event then Some "\n"
          else text_of_event event
        in
        match (app.dialog, text) with
        | Some dialog, Some text ->
            let dialog, _ =
              Tui_dialog.step dialog (Tui_dialog.Char text)
            in
            ({ app with dialog = Some dialog }, Continue)
        | None, Some text ->
            let tui, _ = Tui.step app.tui (Tui.Char text) in
            ({ app with tui }, Continue)
        | _, None -> (app, Continue)
      end
      else
        match app.dialog with
        | Some dialog ->
            let dialog, action =
              Tui_dialog.step dialog (dialog_key_of_event event)
            in
            (match action with
             | Tui_dialog.Continue ->
                 ({ app with dialog = Some dialog }, Continue)
             | Tui_dialog.Close -> ({ app with dialog = None }, Continue)
             | Tui_dialog.Select command ->
                 ({ app with dialog = None }, command_action command))
        | None ->
            let leader, global =
              Tui_dialog.global_step app.leader (global_key_of_event event)
            in
            (match global with
             | Tui_dialog.Open_palette ->
                 let dialog =
                   Tui_dialog.command_palette ~theme:app.tui.theme
                     ~color_enabled:app.tui.color_enabled ()
                 in
                 ({ app with dialog = Some dialog; leader }, Continue)
             | Tui_dialog.Leader_armed -> ({ app with leader }, Continue)
             | Tui_dialog.Run_command command ->
                 ({ app with leader }, command_action command)
             | Tui_dialog.Noop ->
                 if (match app.leader with Tui_dialog.Leader_pending _ -> true | Idle -> false) then
                   (* unknown leader sequence: swallowed, as in the
                      original leader handling *)
                   ({ app with leader }, Continue)
                 else if is_shift_tab event then
                   (* agent.cycle *)
                   (app, Command "agent.cycle")
                 else
                   match tui_key_of_event event with
                   | None -> (app, Continue)
                   | Some key ->
                       let tui, action = Tui.step app.tui key in
                       let action =
                         match action with
                         | Tui.Continue -> Continue
                         | Tui.Exit -> Exit
                         | Tui.Submit text -> Submit text
                       in
                       ({ app with tui }, action))

(* Cursor cell (0-based) in the prompt input, mirroring Tui.run:
   prompt input row is height-3 (1-based), column after the border
   and padding plus the input width. Hidden while a dialog is open. *)
let cursor_of_app app =
  match app.dialog with
  | Some _ -> None
  | None ->
      let padding = if app.width < 44 then 1 else 2 in
      let x =
        padding + 1
        + (if app.tui.input = "" then 0 else Tui.text_width app.tui.input)
      in
      Some (min x (max 0 (app.width - 1)), max 0 (app.height - 5))

(* --- Term run loop --- *)

let run ?agent ?model ?provider ?variant ?directory ?theme ?color_enabled
    ?(on_command = fun _ -> true) ?(on_submit = fun _ -> ()) session =
  let directory =
    match directory with Some d -> d | None -> Sys.getcwd ()
  in
  if not (Unix.isatty Unix.stdin) then begin
    (* Non-terminal stdin: accept lines as submissions, no screen
       control, same as Tui.run. *)
    let rec lines () =
      match input_line stdin with
      | exception End_of_file -> 0
      | line ->
          let text = String.trim line in
          if text <> "" then begin
            Session.add_user session text;
            on_submit text
          end;
          lines ()
    in
    lines ()
  end
  else begin
    let tui =
      Tui.create ?agent ?model ?provider ?variant ~directory ?theme
        ?color_enabled session
    in
    (* Term.create enters the alternate screen, hides the cursor,
       enables mouse + bracketed paste and SIGWINCH resize events;
       release restores everything. *)
    let term =
      create_term ()
    in
    let width, height = Notty_unix.Term.size term in
    let app = ref (create_app ~width ~height tui) in
    let cleanup () = release_term term in
    (try
       let rec loop () =
         Notty_unix.Term.image term (image_of_app !app);
         Notty_unix.Term.cursor term (cursor_of_app !app);
         let event = Notty_unix.Term.event term in
         let next, action = step_app !app (event :> term_event) in
         app := next;
         match action with
         | Exit -> ()
         | Continue -> loop ()
         | Submit text ->
             on_submit text;
             loop ()
         | Command command -> if on_command command then loop ()
       in
       loop ()
     with e ->
       cleanup ();
       raise e);
    cleanup ();
    0
  end

(* --- kitty keyboard protocol (CSI u) ---
   opentui enables progressive enhancement and parses CSI
   codepoint;modifiers:event u sequences; notty's Unescape
   discards them, so keys like ctrl+enter, shift+tab variants,
   super-modified or release events were lost. This decoder
   intercepts CSI-u (and CSI 1;mod:event letter/tilde forms)
   before notty and maps them back to the same Unescape events
   the rest of the TUI consumes: return is ASCII 'M' + ctrl
   (is_return), tab/escape/backspace are specials, modifiers
   shift=1 alt=2 ctrl=4 super=8 hyper=16 meta=32 (wire value
   is 1 + bitmask). Release events (type 3) are dropped, as
   opentui key handlers only act on press/repeat. *)

let kitty_mods wire =
  let bits = max 0 (wire - 1) in
  (if bits land 1 <> 0 then [ `Shift ] else [])
  @ (if bits land 2 <> 0 then [ `Meta ] else [])
  @ (if bits land 4 <> 0 then [ `Ctrl ] else [])
  @ if bits land (8 + 16 + 32) <> 0 then [ `Meta ] else []

let kitty_key_event codepoint mods : Notty.Unescape.event option =
  let mods = kitty_mods mods in
  let has m = List.mem m mods in
  match codepoint with
  | 27 -> Some (`Key (`Escape, mods))
  | 13 ->
      (* return: plain submits (legacy CR shape), any modifier
         is input.newline (shift/ctrl/alt+return) *)
      if mods = [] then Some (`Key (`ASCII 'M', [ `Ctrl ]))
      else Some (`Key (`Enter, mods))
  | 9 -> Some (`Key (`Tab, mods))
  | 127 -> Some (`Key (`Backspace, mods))
  | 57399 -> Some (`Key (`ASCII '0', mods)) (* kp_0 *)
  | _ when codepoint >= 57400 && codepoint <= 57408 ->
      Some (`Key (`ASCII (Char.chr (Char.code '1' + codepoint - 57400)), mods))
  | 57409 -> Some (`Key (`ASCII '.', mods))
  | 57410 -> Some (`Key (`ASCII '/', mods))
  | 57411 -> Some (`Key (`ASCII '*', mods))
  | 57412 -> Some (`Key (`ASCII '-', mods))
  | 57413 -> Some (`Key (`ASCII '+', mods))
  | 57414 ->
      if mods = [] then Some (`Key (`ASCII 'M', [ `Ctrl ]))
      else Some (`Key (`Enter, mods)) (* kp_enter *)
  | 57415 -> Some (`Key (`ASCII '=', mods))
  | 57416 -> Some (`Key (`ASCII ',', mods))
  | 57344 -> Some (`Key (`Escape, mods))
  | 57345 -> Some (`Key (`Enter, mods))
  | 57346 -> Some (`Key (`Tab, mods))
  | 57347 -> Some (`Key (`Backspace, mods))
  | 57348 -> Some (`Key (`Insert, mods))
  | 57349 -> Some (`Key (`Delete, mods))
  | 57350 -> Some (`Key (`Arrow `Left, mods))
  | 57351 -> Some (`Key (`Arrow `Right, mods))
  | 57352 -> Some (`Key (`Arrow `Up, mods))
  | 57353 -> Some (`Key (`Arrow `Down, mods))
  | 57354 -> Some (`Key (`Page `Up, mods))
  | 57355 -> Some (`Key (`Page `Down, mods))
  | 57356 -> Some (`Key (`Home, mods))
  | 57357 -> Some (`Key (`End, mods))
  | _ when codepoint >= 57364 && codepoint <= 57398 ->
      Some (`Key (`Function (codepoint - 57363), mods))
  | _ when codepoint >= 32 && codepoint < 127 ->
      let c = Char.chr codepoint in
      (* shift already applied by the terminal for printable
         keys in disambiguate mode; ctrl letters keep the
         notty convention (uppercase ASCII + ctrl) *)
      if has `Ctrl then
        Some (`Key (`ASCII (Char.uppercase_ascii c), mods))
      else Some (`Key (`ASCII c, List.filter (fun m -> m <> `Shift) mods))
  | _ when codepoint > 127 && Uchar.is_valid codepoint ->
      Some (`Key (`Uchar (Uchar.of_int codepoint), mods))
  | _ -> None

(* Parse one CSI sequence body (between ESC [ and the final
   byte). Returns Some event for kitty forms, None to let
   notty handle the raw bytes. *)
let parse_kitty_csi body final : Notty.Unescape.event option =
  let fields =
    String.split_on_char ';' body
    |> List.map (fun field ->
           String.split_on_char ':' field
           |> List.map (fun part ->
                  if part = "" then 0
                  else int_of_string_opt part |> Option.value ~default:(-1)))
  in
  let field index sub =
    match List.nth_opt fields index with
    | Some parts -> (
        match List.nth_opt parts sub with Some n -> n | None -> 0)
    | None -> 0
  in
  let event_type = field 1 1 in
  if event_type = 3 then Some (`Key (`ASCII '\000', [])) (* release: dropped by caller *)
  else if final = 'u' then
    let codepoint = field 0 0 in
    let mods = match field 1 0 with 0 -> 1 | n -> n in
    (* shifted codepoint (field 0 sub 1) wins for printable
       shift keys when present *)
    let codepoint =
      match field 0 1 with
      | shifted when shifted > 0 && codepoint >= 32 && codepoint < 127 ->
          shifted
      | _ -> codepoint
    in
    kitty_key_event codepoint mods
  else if
    List.mem final [ 'A'; 'B'; 'C'; 'D'; 'E'; 'F'; 'H'; 'P'; 'Q'; 'R'; 'S'; 'Z' ]
    && (String.contains body ':' || field 0 0 = 1)
  then
    let mods = kitty_mods (match field 1 0 with 0 -> 1 | n -> n) in
    let key =
      match final with
      | 'A' -> Some (`Arrow `Up)
      | 'B' -> Some (`Arrow `Down)
      | 'C' -> Some (`Arrow `Right)
      | 'D' -> Some (`Arrow `Left)
      | 'E' -> None
      | 'F' -> Some `End
      | 'H' -> Some `Home
      | 'P' -> Some (`Function 1)
      | 'Q' -> Some (`Function 2)
      | 'R' -> Some (`Function 3)
      | 'S' -> Some (`Function 4)
      | 'Z' -> Some `Tab
      | _ -> None
    in
    Option.map
      (fun key ->
        `Key
          ( key,
            if final = 'Z' && not (List.mem `Shift mods) then
              `Shift :: mods
            else mods ))
      key
  else if final = '~' && String.contains body ':' then
    let mods = kitty_mods (match field 1 0 with 0 -> 1 | n -> n) in
    let key =
      match field 0 0 with
      | 2 -> Some `Insert
      | 3 -> Some `Delete
      | 5 -> Some (`Page `Up)
      | 6 -> Some (`Page `Down)
      | 7 -> Some `Home
      | 8 -> Some `End
      | 11 -> Some (`Function 1)
      | 12 -> Some (`Function 2)
      | 13 -> Some (`Function 3)
      | 14 -> Some (`Function 4)
      | 15 -> Some (`Function 5)
      | 17 -> Some (`Function 6)
      | 18 -> Some (`Function 7)
      | 19 -> Some (`Function 8)
      | 20 -> Some (`Function 9)
      | 21 -> Some (`Function 10)
      | 23 -> Some (`Function 11)
      | 24 -> Some (`Function 12)
      | _ -> None
    in
    Option.map (fun key -> `Key (key, mods)) key
  else None

let is_release_sentinel = function
  | `Key (`ASCII '\000', []) -> true
  | _ -> false

(* Incremental input decoder: kitty CSI sequences are extracted
   from the byte stream, everything else feeds notty's
   Unescape filter unchanged (mouse, paste, legacy keys). *)
type input_decoder = {
  filter : Notty.Unescape.t;
  mutable pending : string;
  mutable queue : term_event list;
}

let create_input_decoder () =
  { filter = Notty.Unescape.create (); pending = ""; queue = [] }

let decoder_enqueue decoder event =
  decoder.queue <- decoder.queue @ [ event ]

(* Any-event tracking (1003) floods motion reports; only the
   latest hover position matters. Replace a trailing queued
   Hover instead of appending, so a motion burst in one read
   becomes one event (and queue append stays O(1)-ish). *)
let decoder_enqueue_hover decoder pos =
  let rec replace_last = function
    | [] -> [ `Hover pos ]
    | [ `Hover _ ] -> [ `Hover pos ]
    | event :: rest -> event :: replace_last rest
  in
  decoder.queue <- replace_last decoder.queue

let decoder_feed decoder bytes =
  let text = decoder.pending ^ bytes in
  decoder.pending <- "";
  let n = String.length text in
  let i = ref 0 in
  let plain_start = ref 0 in
  let flush_plain upto =
    if upto > !plain_start then begin
      let chunk = String.sub text !plain_start (upto - !plain_start) in
      Notty.Unescape.input decoder.filter (Bytes.of_string chunk) 0
        (String.length chunk);
      (* drain immediately so plain and kitty events keep
         their arrival order in one queue *)
      let rec drain () =
        match Notty.Unescape.next decoder.filter with
        | `Await -> ()
        | `End ->
            decoder_enqueue decoder
              (`Key (`ASCII '\004', [ `Ctrl ]))
        | #Notty.Unescape.event as event ->
            decoder_enqueue decoder (event :> term_event);
            drain ()
      in
      drain ()
    end
  in
  while !i < n do
    (* ESC ESC in one read is Alt+Escape (one event), as in the
       original's input parser: the double-esc interrupt needs
       two independent presses, so a same-read pair must not
       arm+fire. Let notty decode the pair as meta-escape. *)
    if
      text.[!i] = '\027' && !i + 1 < n
      && (text.[!i + 1] = 'P' || text.[!i + 1] = '_')
    then begin
      (* DCS (XTGETTCAP/XTVERSION replies) and APC (kitty
         graphics reply), ST-terminated; consume so the reply
         bytes never reach the key decoder. An unterminated
         tail waits in pending for the rest of the reply. *)
      let kind = text.[!i + 1] in
      let rec find_st j =
        if j + 1 >= n then None
        else if text.[j] = '\027' && text.[j + 1] = '\\' then Some j
        else find_st (j + 1)
      in
      match find_st (!i + 2) with
      | None ->
          flush_plain !i;
          decoder.pending <- String.sub text !i (n - !i);
          plain_start := n;
          i := n
      | Some stop ->
          flush_plain !i;
          let body = String.sub text (!i + 2) (stop - !i - 2) in
          if kind = 'P' then begin
            if
              String.length body > 2
              && (String.sub body 0 3 = "1+r"
                 || String.sub body 0 3 = "0+r")
            then note_xtgettcap body
            else note_xtversion body
          end
          else if String.length body > 0 && body.[0] = 'G' then begin
            kitty_graphics_reported := true;
            caps_answered := true
          end;
          i := stop + 2;
          plain_start := !i
    end
    else if
      text.[!i] = '\027' && !i + 1 < n && text.[!i + 1] = '['
    then begin
      let j = ref (!i + 2) in
      while !j < n && not (text.[!j] >= '@' && text.[!j] <= '~') do
        incr j
      done;
      if !j >= n then begin
        flush_plain !i;
        decoder.pending <- String.sub text !i (n - !i);
        plain_start := n;
        i := n
      end
      else begin
        let body = String.sub text (!i + 2) (!j - !i - 2) in
        (* Terminal capability replies to the startup query batch
           (see caps_query): DECRPM mode reports and the DA1
           terminator. Consume them here so they never reach the
           key decoder as garbage input. *)
        let is_caps_reply =
          let blen = String.length body in
          if body = "" && (text.[!j] = 'I' || text.[!j] = 'O') then begin
            (* focus in/out (mode 1004) *)
            terminal_focused := text.[!j] = 'I';
            if text.[!j] = 'I' then focus_repaint_pending := true;
            true
          end
          else if blen > 0 && body.[0] = '?' then
            if text.[!j] = 'c' then begin
              note_caps_answered ();
              true
            end
            else if text.[!j] = 'u' then begin
              (* kitty keyboard flags reply CSI ? flags u *)
              kitty_keyboard_flags :=
                int_of_string_opt (String.sub body 1 (blen - 1));
              caps_answered := true;
              true
            end
            else if text.[!j] = 'n' then begin
              (* color-scheme report CSI ?997;1/2 n *)
              (match
                 String.split_on_char ';'
                   (String.sub body 1 (blen - 1))
               with
              | [ "997"; ps ] ->
                  color_scheme_reported := int_of_string_opt ps
              | _ -> ());
              true
            end
            else if
              text.[!j] = 'y' && blen > 1 && body.[blen - 1] = '$'
            then begin
              (match
                 String.split_on_char ';'
                   (String.sub body 1 (blen - 2))
               with
              | [ mode; ps ] -> (
                  (* 0 = not recognized, 1/2 = set/reset,
                     3/4 = permanently set/reset *)
                  match (int_of_string_opt mode, int_of_string_opt ps)
                  with
                  | Some mode, Some ps -> note_caps_mode mode ps
                  | _ -> note_caps_answered ())
              | _ -> note_caps_answered ());
              true
            end
            else false
          else false
        in
        if is_caps_reply then begin
          flush_plain !i;
          i := !j + 1;
          plain_start := !i
        end
        else if
          String.length body > 0 && body.[0] = '<'
          && (text.[!j] = 'M' || text.[!j] = 'm')
        then begin
          (* SGR mouse: notty drops no-button motion (button 35),
             which is exactly the hover move opentui reports.
             Map it to Hover, NOT Drag: Drag means a button is
             held, and conflating them made plain mouse movement
             after a click start a text selection (stale press
             anchor) and repaint per motion report. Other
             buttons keep notty decoding. *)
          let fields =
            String.split_on_char ';'
              (String.sub body 1 (String.length body - 1))
            |> List.map int_of_string_opt
          in
          match fields with
          | [ Some button; Some x; Some y ]
            when button land 32 <> 0 && button land 3 = 3
                 && button land 64 = 0 ->
              flush_plain !i;
              decoder_enqueue_hover decoder (x - 1, y - 1);
              i := !j + 1;
              plain_start := !i
          | _ -> i := !j + 1
        end
        else
        match parse_kitty_csi body text.[!j] with
        | Some event ->
            flush_plain !i;
            if not (is_release_sentinel event) then
              decoder_enqueue decoder (event :> term_event);
            i := !j + 1;
            plain_start := !i
        | None -> i := !j + 1
      end
    end
    else incr i
  done;
  flush_plain n;
  (* a lone trailing ESC may be the start of a kitty sequence
     split across reads; hold it briefly via pending only when
     it is the whole tail and more bytes may follow — notty
     would otherwise emit Escape immediately. Legacy alt keys
     arrive in one read, so only hold a single trailing ESC. *)
  if n > 0 && text.[n - 1] = '\027' && decoder.pending = "" then
    ()

let decoder_next decoder =
  match decoder.queue with
  | event :: rest ->
      decoder.queue <- rest;
      Some event
  | [] -> (
      match Notty.Unescape.next decoder.filter with
      | `Await -> None
      | `End -> Some (`Key (`ASCII '\004', [ `Ctrl ]))
      | #Notty.Unescape.event as event -> Some (event :> term_event))

let decoder_pending decoder =
  decoder.queue <> [] || Notty.Unescape.pending decoder.filter

(* Push kitty progressive-enhancement flags (disambiguate +
   report event types) on term creation, pop on release.
   Terminals without support ignore both. *)
let kitty_push = "\027[>3u"
let kitty_pop = "\027[<u"

let write_stdout text =
  try
    let bytes = Bytes.of_string text in
    ignore (Unix.write Unix.stdout bytes 0 (Bytes.length bytes))
  with Unix.Unix_error _ -> ()

(* Blocking event reader over stdin with SIGWINCH resize,
   replacing Notty_unix.Term.event so kitty sequences survive.

   Resize must register through Term.Winch.add, never
   Sys.set_signal: Term.create installs its own SIGWINCH handler
   that updates the terminal machine's size (Term.size and the
   render dimension), and replacing the global handler silently
   freezes both at the startup size, so the TUI never follows
   the window. Winch.add chains into notty's handler table, so
   the term size updates and this reader is notified with the
   fresh winsize in the same delivery. *)
type input_reader = {
  decoder : input_decoder;
  mutable resized : bool;
  mutable pending_size : (int * int) option;
  mutable last_size : int * int;
  mutable unwinch : (unit -> unit) option;
}

let create_input_reader term =
  let reader =
    {
      decoder = create_input_decoder ();
      resized = false;
      pending_size = None;
      last_size = Notty_unix.Term.size term;
      unwinch = None;
    }
  in
  (try
     let `Revert revert =
       Notty_unix.Term.Winch.add Unix.stdout (fun size ->
           reader.pending_size <- Some size;
           reader.resized <- true)
     in
     reader.unwinch <- Some revert
   with _ -> ());
  write_stdout (kitty_push ^ caps_query);
  reader

let release_input_reader reader =
  (match reader.unwinch with
  | Some revert ->
      reader.unwinch <- None;
      (try revert () with _ -> ())
  | None -> ());
  write_stdout kitty_pop

(* Current tty size straight from the kernel, falling back to
   the term's tracked size. Polled as a safety net so a resize
   is still picked up on the idle timeout even if a SIGWINCH
   delivery was coalesced or missed. *)
let current_size term =
  match Notty_unix.winsize Unix.stdout with
  | Some size -> size
  | None -> Notty_unix.Term.size term

(* Consume a pending resize: [Some (`Resize size)] when the
   size actually changed since the last one reported. *)
let take_resize reader term : term_event option =
  let size =
    match reader.pending_size with
    | Some size -> size
    | None -> current_size term
  in
  reader.resized <- false;
  reader.pending_size <- None;
  if size <> reader.last_size then begin
    reader.last_size <- size;
    Some (`Resize size)
  end
  else None

let reader_pending reader =
  decoder_pending reader.decoder || reader.resized
  ||
  (match Notty_unix.winsize Unix.stdout with
   | Some size -> size <> reader.last_size
   | None -> false)
  ||
  (* stdin readable: without this the mid-turn poller never
     consumes terminal input at all (esc/mouse sat in the tty
     buffer until the turn ended) *)
  (try
     match Unix.select [ Unix.stdin ] [] [] 0. with
     | [], _, _ -> false
     | _ -> true
   with Unix.Unix_error _ -> false)

let reader_event ?timeout reader term : term_event option =
  let rec loop deadline =
    match decoder_next reader.decoder with
    | Some event -> Some event
    | None -> (
        match take_resize reader term with
        | Some _ as resize -> resize
        | None ->
            let wait =
              match deadline with
              | None -> -1.
              | Some deadline ->
                  max 0. (deadline -. Unix.gettimeofday ())
            in
            if wait = 0. && deadline <> None then None
            else
              match Unix.select [ Unix.stdin ] [] [] wait with
              | [], _, _ ->
                  (* idle timeout: re-check the size before
                     reporting nothing, so a missed SIGWINCH
                     still reflows within one idle tick *)
                  take_resize reader term
              | _ ->
                  let buffer = Bytes.create 8192 in
                  let count =
                    try Unix.read Unix.stdin buffer 0 8192
                    with Unix.Unix_error _ -> 0
                  in
                  if count = 0 then Some `End
                  else begin
                    decoder_feed reader.decoder
                      (Bytes.sub_string buffer 0 count);
                    loop deadline
                  end
              | exception Unix.Unix_error (Unix.EINTR, _, _) ->
                  (* SIGWINCH interrupts the select; loop back
                     to take_resize at the top *)
                  loop deadline)
  in
  let deadline =
    Option.map (fun timeout -> Unix.gettimeofday () +. timeout) timeout
  in
  loop deadline
