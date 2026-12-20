type t = { agent:string; model:string; provider:string;
  agent_color_override:string option; agent_index:int;
  model_label:string option; provider_label:string option;
  variant:string option; directory:string; theme:Tui_theme.t;
  color_enabled:bool; auto:bool; context_limit:int option;
  thinking_show:bool; session_grouping_auto:bool;
  session_verbosity:string; session_markdown_source:bool; tps_show:bool;
  session:Session.t }
let t_s t =
  Printf.sprintf "agent=%s model=%s provider=%s color_override=%s agent_index=%d model_label=%s provider_label=%s variant=%s dir=%s theme=%s color=%s auto=%s ctx_limit=%s thinking=%s grouping=%s verbosity=%s md_source=%s tps=%s session=%s"
    (Twlog.esc t.agent) (Twlog.esc t.model) (Twlog.esc t.provider)
    (Twlog.opt_s t.agent_color_override) t.agent_index
    (Twlog.opt_s t.model_label) (Twlog.opt_s t.provider_label)
    (Twlog.opt_s t.variant) (Twlog.esc t.directory)
    (Twlog.esc t.theme.Tui_theme.name) (Twlog.bool_s t.color_enabled)
    (Twlog.bool_s t.auto) (Twlog.int_opt_s t.context_limit)
    (Twlog.bool_s t.thinking_show) (Twlog.bool_s t.session_grouping_auto)
    (Twlog.esc t.session_verbosity)
    (Twlog.bool_s t.session_markdown_source) (Twlog.bool_s t.tps_show)
    (Twlog.esc t.session.Session.id)
let create ~agent ?model ?provider ?agent_color_override ~agent_index
    ?model_label ?provider_label ?variant ~directory ~theme
    ?color_enabled ~auto ?context_limit ~thinking_show
    ~session_grouping_auto ~session_verbosity ~session_markdown_source
    ~tps_show session =
  let t = { agent; model=Option.value model ~default:"";
    provider=Option.value provider ~default:""; agent_color_override;
    agent_index; model_label; provider_label; variant; directory; theme;
    color_enabled=Option.value color_enabled
      ~default:(Twlog.get_flag "color_default"); auto; context_limit;
    thinking_show; session_grouping_auto; session_verbosity;
    session_markdown_source; tps_show; session } in
  Twlog.logf "tui.create %s" (t_s t); t
let git_branch dir =
  let result =
    match Twlog.pop "git_branch" with
    | Some "-" -> None
    | Some branch -> Some branch
    | None -> None in
  Twlog.logf "tui.git_branch dir=%s -> %s" (Twlog.esc dir)
    (Twlog.opt_s result);
  result
