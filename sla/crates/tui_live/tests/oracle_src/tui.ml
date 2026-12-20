(* Stub for lib/tui.ml: verbatim state/create/pure helpers, with
   the shell rendering delegates replaced by the descriptor face
   the SLA port implements (TODO(G324) in tui_live.sla). *)

type mode = Normal | Shell

type state = {
  session : Session.t;
  input : string;
  mode : mode;
  agent : string;
  model : string;
  provider : string;
  model_label : string;
  provider_label : string;
  variant : string option;
  directory : string;
  placeholder_index : int;
  theme : Tui_theme.t;
  color_enabled : bool;
  thinking_show : bool;
  session_grouping_auto : bool;
  session_verbosity : string;
  session_markdown_source : bool;
  tps_show : bool;
  agent_color_override : string option;
  agent_index : int;
  auto : bool;
  context_limit : int option;
}

let create ?(agent = "build") ?(model = "") ?(provider = "")
    ?(model_label = "") ?(provider_label = "") ?variant
    ?(directory = "") ?(theme = Tui_theme.default) ?(color_enabled = true)
    ?(thinking_show = false) ?(session_grouping_auto = true)
    ?(session_verbosity = "low") ?(session_markdown_source = false)
    ?(tps_show = true) ?agent_color_override
    ?agent_index
    ?(auto = false) ?context_limit session =
  {
    session;
    input = "";
    mode = Normal;
    agent;
    model;
    provider;
    model_label;
    provider_label;
    variant;
    directory;
    placeholder_index = !Seam.placeholder_index;
    theme;
    color_enabled;
    thinking_show;
    session_grouping_auto;
    session_verbosity;
    session_markdown_source;
    tps_show;
    agent_color_override;
    agent_index =
      Option.value agent_index
        ~default:(match agent with "plan" -> 1 | _ -> 0);
    auto;
    context_limit;
  }

let text_width = Tui_util.string_width

let truncate width s =
  if text_width s <= width then s else Tui_util.take_width s width

let pad width s =
  let s = truncate width s in
  s ^ String.make (max 0 (width - text_width s)) ' '

let drop_last_char s =
  match List.rev (Tui_util.graphemes s) with
  | [] -> s
  | last :: _ -> String.sub s 0 (String.length s - String.length last)

let agent_color state =
  match state.agent_color_override with
  | Some hex -> (
      match Tui_theme.of_hex hex with
      | color -> color
      | exception Invalid_argument _ ->
          let scales = state.theme.categorical in
          Tui_theme.hue_get
            (List.nth scales (state.agent_index mod List.length scales))
            400)
  | None ->
      let scales = state.theme.categorical in
      Tui_theme.hue_get
        (List.nth scales (state.agent_index mod List.length scales))
        400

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

let mode_code = function Normal -> 0 | Shell -> 1

let render_lines ?color ~width ~height state =
  let width, height = Tui_util.clamp_terminal_size width height in
  let color = Option.value color ~default:state.color_enabled in
  let total = max height 1 in
  let line =
    "SHELL w=" ^ string_of_int width ^ " h=" ^ string_of_int height
    ^ " col=" ^ (if color then "1" else "0")
    ^ " agent=" ^ state.agent ^ " model=" ^ state.model
    ^ " prov=" ^ state.provider ^ " input=" ^ quote state.input
    ^ " mode=" ^ string_of_int (mode_code state.mode)
    ^ " sess=" ^ Session.id state.session
    ^ " cnt=" ^ string_of_int (List.length state.session.messages_rev)
  in
  line :: List.init (total - 1) (fun _ -> pad width "")

let prompt_lines ?color ~width state =
  let color = Option.value color ~default:state.color_enabled in
  let line =
    "PROMPT w=" ^ string_of_int width
    ^ " col=" ^ (if color then "1" else "0")
    ^ " input=" ^ quote state.input ^ " agent=" ^ state.agent
    ^ " model=" ^ state.model
    ^ " mode=" ^ string_of_int (mode_code state.mode)
  in
  [ line; pad width "" ]

let footer_line ?color ~width state =
  let color = Option.value color ~default:state.color_enabled in
  "FOOTER w=" ^ string_of_int width
  ^ " col=" ^ (if color then "1" else "0")
  ^ " agent=" ^ state.agent ^ " model=" ^ state.model
  ^ " sess=" ^ Session.id state.session
  ^ " cnt=" ^ string_of_int (List.length state.session.messages_rev)
