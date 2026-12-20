(* Stub for lib/tui_message.ml: verbatim wrap / knight-rider /
   interrupt-hint / agent_color, with the message rendering
   delegates replaced by the descriptor face the SLA port
   implements (TODO(G324) in tui_live.sla). The window contract
   (chunk_height, slice, blank append) is the real one. *)

type thinking_mode = Show | Hide

type markdown_mode = Rendered | Source

type verbosity = Low | Medium | High

type grouping_mode = Grouping_auto | Grouping_none

let verbosity_of_string = function
  | "medium" -> Medium
  | "high" -> High
  | _ -> Low

type diff_view = Auto | Unified | Split

type diff_wrap = Wrap_word | Wrap_none

let styled ~color theme = Tui_theme.style ~enabled:color ~fg:theme

let concat_map_tail f xs = List.concat_map f xs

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

(* context/local.tsx agent color: categorical[step 400] by index. *)
let agent_color theme index =
  let scales = theme.Tui_theme.categorical in
  let scale = List.nth scales (abs index mod List.length scales) in
  Tui_theme.hue_get scale 400

let knight_rider_width = 8
let knight_rider_total_frames = 8 + 9 + 7 + 30

let knight_rider_state frame =
  let f =
    ((frame mod knight_rider_total_frames) + knight_rider_total_frames)
    mod knight_rider_total_frames
  in
  if f < 8 then (f, true, false, 0, 0, f, 8)
  else if f < 17 then (7, true, true, f - 8, 9, 0, 0)
  else if f < 24 then (6 - (f - 17), false, false, 0, 0, f - 17, 7)
  else (0, false, true, f - 24, 30, 0, 0)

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

(* --- descriptor rendering delegates --- *)

let quote s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '"' then Buffer.add_string buf "\\\""
      else if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code < 32 || code >= 127 then
        Buffer.add_string buf (Printf.sprintf "\\%03d" code)
      else Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let bits_s f = Int64.to_string (Int64.bits_of_float f)

let opt_i64_s = function
  | Some n -> Int64.to_string n
  | None -> "-"

let opt_int_s = function Some n -> string_of_int n | None -> "-"
let opt_str_s = function Some s -> s | None -> "-"

let rec json_desc (j : Message.json) =
  match j with
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int n -> string_of_int n
  | Message.Float f -> "f" ^ bits_s f
  | Message.String s -> quote s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_desc items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> k ^ ":" ^ json_desc v) fields)
      ^ "}"

let fields_desc (fields : (string * Message.json) list option) =
  match fields with
  | None -> "-"
  | Some fields ->
      "["
      ^ String.concat ";"
          (List.map (fun (k, v) -> k ^ "=" ^ json_desc v) fields)
      ^ "]"

let fields_desc_list (fields : (string * Message.json) list) =
  fields_desc (Some fields)

let error_desc (e : Message.error) =
  "err{" ^ e.type_ ^ "," ^ quote e.message ^ ",st=" ^ opt_int_s e.status
  ^ ",ra=" ^ opt_int_s e.retryAfterMs ^ "}"

let tool_content_desc (c : Message.tool_content) =
  match c with
  | Message.ToolText { text } -> "text:" ^ quote text
  | Message.ToolFile { uri; mime; name } ->
      "file:" ^ quote uri ^ "," ^ quote mime ^ "," ^ opt_str_s name

let tool_contents_desc cs =
  "[" ^ String.concat ";" (List.map tool_content_desc cs) ^ "]"

let content_desc (c : Message.assistant_content) =
  match c with
  | Message.Text { text; native } ->
      "TEXT " ^ quote text ^ " nat=" ^ fields_desc native
  | Message.Reasoning { text; native; time_created; time_completed } ->
      "RSN tc=" ^ opt_i64_s time_created ^ " tcomp="
      ^ opt_i64_s time_completed ^ " " ^ quote text ^ " nat="
      ^ fields_desc native
  | Message.Compaction_part { provider; id; encrypted; text } ->
      "CMP prov=" ^ provider ^ " id=" ^ opt_str_s id ^ " enc="
      ^ (match encrypted with Some v -> quote v | None -> "-")
      ^ " text="
      ^ (match text with Some v -> quote v | None -> "-")
  | Message.Tool
      { id; name; executed; native; state; time_created; time_ran; time_completed } ->
      let head =
        "TOOL id=" ^ id ^ " name=" ^ name ^ " exec="
        ^ (match executed with
           | Some b -> if b then "1" else "0"
           | None -> "-")
        ^ " nat=" ^ fields_desc native
      in
      let state_s =
        match state with
        | Message.Streaming { input } -> " streaming:" ^ quote input
        | Message.Running { input; metadata; data } ->
            " running:in=" ^ fields_desc_list input ^ " meta="
            ^ fields_desc_list metadata ^ " data="
            ^ (match data with Some j -> json_desc j | None -> "-")
        | Message.Completed { input; content; metadata } ->
            " completed:in=" ^ fields_desc_list input ^ " content="
            ^ tool_contents_desc content ^ " meta=" ^ fields_desc metadata
        | Message.Error { input; error; content; metadata } ->
            " error:in=" ^ fields_desc_list input ^ " " ^ error_desc error
            ^ " content="
            ^ (match content with
               | Some cs -> tool_contents_desc cs
               | None -> "-")
            ^ " meta=" ^ fields_desc metadata
      in
      head ^ state_s ^ " tc=" ^ Int64.to_string time_created ^ " tran="
      ^ opt_i64_s time_ran ^ " tcomp=" ^ opt_i64_s time_completed

let tokens_desc (t : Message.tokens) =
  "TOK in=" ^ bits_s t.input ^ " out=" ^ bits_s t.output ^ " rsn="
  ^ bits_s t.reasoning ^ " cr=" ^ bits_s t.cache_read ^ " cw="
  ^ bits_s t.cache_write

let message_desc_lines (m : Message.t) =
  match m with
  | Message.User { base; text; _ } ->
      [
        "USER id=" ^ base.id ^ " tc=" ^ Int64.to_string base.time_created
        ^ " text=" ^ quote text;
      ]
  | Message.Assistant
      {
        base;
        agent;
        model;
        content;
        finish;
        rawFinish;
        cost;
        tokens;
        error;
        time_first_token;
        time_streamed;
        time_completed;
        _;
      } ->
      let head =
        "ASST id=" ^ base.id ^ " tc=" ^ Int64.to_string base.time_created
        ^ " agent=" ^ agent ^ " model=" ^ Message.model_ref_to_string model
        ^ " finish=" ^ opt_str_s finish ^ " raw=" ^ opt_str_s rawFinish
        ^ " cost="
        ^ (match cost with Some f -> bits_s f | None -> "-")
        ^ " err="
        ^ (match error with Some e -> error_desc e | None -> "-")
        ^ " tft=" ^ opt_i64_s time_first_token ^ " ts="
        ^ opt_i64_s time_streamed ^ " tcomp=" ^ opt_i64_s time_completed
      in
      head
      :: ((match tokens with Some t -> [ tokens_desc t ] | None -> [])
         @ List.map content_desc content)
  | _ -> [ "OTHER" ]

type ctx = {
  color : bool;
  theme : Tui_theme.t;
  width : int;
  frame : int;
  thinking : thinking_mode;
  verbosity : verbosity;
  grouping : grouping_mode;
  markdown : markdown_mode;
  tps : bool;
  model_name : string option;
  expanded_groups : string list;
  diff_view : diff_view option;
  diff_wrap : diff_wrap option;
  copy_icons : bool;
  copied_id : string option;
}

let ctx_line ctx =
  "CTX w=" ^ string_of_int ctx.width ^ " f=" ^ string_of_int ctx.frame
  ^ " th=" ^ (match ctx.thinking with Show -> "show" | Hide -> "hide")
  ^ " vb="
  ^ (match ctx.verbosity with
     | Low -> "low"
     | Medium -> "medium"
     | High -> "high")
  ^ " gr="
  ^ (match ctx.grouping with Grouping_auto -> "auto" | Grouping_none -> "none")
  ^ " md="
  ^ (match ctx.markdown with Rendered -> "rendered" | Source -> "source")
  ^ " tps=" ^ (if ctx.tps then "1" else "0")
  ^ " mn=" ^ opt_str_s ctx.model_name
  ^ " col=" ^ (if ctx.color then "1" else "0")
  ^ " thm=" ^ ctx.theme.name
  ^ " dv="
  ^ (match ctx.diff_view with
     | None -> "-"
     | Some Unified -> "unified"
     | Some Split -> "split"
     | Some Auto -> "auto")
  ^ " dw="
  ^ (match ctx.diff_wrap with
     | None -> "-"
     | Some Wrap_none -> "none"
     | Some Wrap_word -> "word")
  ^ " ci=" ^ (if ctx.copy_icons then "1" else "0")
  ^ " cp=" ^ opt_str_s ctx.copied_id
  ^ " eg=" ^ String.concat "," ctx.expanded_groups

let chunk ctx message =
  ctx_line ctx
  :: List.concat_map (wrap ctx.width) (message_desc_lines message)

let make_ctx ?(color = true) ?(theme = Tui_theme.default) ?(thinking = Hide)
    ?(tps = true) ?(expanded_groups = []) ?(markdown = Rendered)
    ?(frame = 0) ?model_name ?(copy_icons = false) ?copied_id ?diff_view
    ?diff_wrap ?(verbosity = Low) ?(grouping = Grouping_auto) ~width () =
  {
    color;
    theme;
    width;
    frame;
    thinking;
    verbosity;
    grouping;
    markdown;
    tps;
    model_name;
    expanded_groups;
    diff_view;
    diff_wrap;
    copy_icons;
    copied_id;
  }

let message_lines ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
    ?duration ?tokens_per_second ?copy_icon ?diff_view ?diff_wrap ?pending
    ?verbosity ?grouping ~width (message : Message.t) =
  ignore expanded_reasoning;
  ignore animations;
  ignore agent_index;
  ignore duration;
  ignore tokens_per_second;
  ignore pending;
  let ctx =
    make_ctx ?color ?theme ?thinking ?tps ?expanded_groups ?markdown ?frame
      ?model_name
      ~copy_icons:(copy_icon <> None)
      ?copied_id:
        (match copy_icon with
         | Some `Check -> Some (Message.id message)
         | _ -> None)
      ?diff_view ?diff_wrap ?verbosity ?grouping ~width ()
  in
  chunk ctx message

let message_chunks ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
    ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ?verbosity
    ?grouping ~width messages =
  ignore expanded_reasoning;
  ignore animations;
  ignore agent_index;
  ignore duration;
  let ctx =
    make_ctx ?color ?theme ?thinking ?tps ?expanded_groups ?markdown ?frame
      ?model_name ?copy_icons ?copied_id ?diff_view ?diff_wrap ?verbosity
      ?grouping ~width ()
  in
  List.map (chunk ctx) messages

let append_tail xs ys = xs @ ys

let render_messages ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
    ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ?verbosity
    ?grouping ~width messages =
  message_chunks ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
    ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ?verbosity
    ?grouping ~width messages
  |> concat_map_tail (function
       | [] -> []
       | lines -> append_tail lines [ "" ])

let chunk_height lines =
  match lines with [] -> 0 | _ -> List.length lines + 1

let render_messages_window ?color ?theme ?thinking ?tps ?expanded_reasoning
    ?expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
    ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ?verbosity
    ?grouping ~width ~height ~offset messages =
  let chunks =
    message_chunks ?color ?theme ?thinking ?tps ?expanded_reasoning
      ?expanded_groups ?markdown ?animations ?frame ?agent_index ?model_name
      ?duration ?copy_icons ?copied_id ?diff_view ?diff_wrap ?verbosity
      ?grouping ~width messages
  in
  let total =
    List.fold_left (fun acc lines -> acc + chunk_height lines) 0 chunks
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
        let chunk_len = chunk_height lines in
        if remaining <= 0 then List.rev acc
        else if pos + chunk_len <= offset then
          slice (pos + chunk_len) remaining acc rest
        else begin
          let skip = max 0 (offset - pos) in
          let take = min remaining (chunk_len - skip) in
          let visible =
            let rec drop n = function
              | [] -> []
              | _ :: rest when n > 0 -> drop (n - 1) rest
              | xs -> xs
            in
            let from_lines = Tui_util.take_tail take (drop skip lines) in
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
