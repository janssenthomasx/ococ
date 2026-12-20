(* Differential oracle for tui: compiles the real lib/tui.ml
   with verbatim lib/tui_theme.ml, lib/tui_util.ml,
   lib/session.ml, lib/message.ml, lib/json.ml and a scripted
   Notty_unix.winsize surface (oracle_src/), builds a fixed
   filesystem fixture under /tmp/ae5-tui-oracle and dumps
   placeholder/label/logo/prompt/footer/message/render/step/
   terminal_size/read_key results; the SLA harness mirrors it
   case for case over the host table for the same tree.
   Modes: no args = main dump; lines1..3 = Tui.run over piped
   stdin (script feeds it); tty1..3 = Tui.run over a pty
   (script drives it and normalizes the capture). *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)
let raw label value = Printf.printf "%s=%s\n" label value
let bool b = if b then "1" else "0"
let opt = function None -> "-" | Some s -> esc s
let strs items = String.concat "," (List.map esc items)

let exc_name = function
  | Invalid_argument m -> "Invalid_argument:" ^ m
  | Failure m -> "Failure:" ^ m
  | Not_found -> "Not_found"
  | Division_by_zero -> "Division_by_zero"
  | End_of_file -> "End_of_file"
  | Unix.Unix_error (err, _, _) ->
      "Unix_error:"
      ^ (match err with
         | Unix.ENOTTY -> "ENOTTY"
         | _ -> Unix.error_message err)
  | e -> Printexc.to_string e

let attempt_str label f =
  line label (try f () with e -> "EXC:" ^ exc_name e)

let attempt_lines label f =
  match (try Ok (f ()) with e -> Error e) with
  | Ok lines ->
      List.iteri
        (fun i l -> line (Printf.sprintf "%s.%d" label i) l)
        lines;
      raw (label ^ ".count") (string_of_int (List.length lines))
  | Error e -> line label ("EXC:" ^ exc_name e)

let color_text (c : Tui_theme.color) =
  Printf.sprintf "%d,%d,%d,%d" c.r c.g c.b c.a

let attempt_color label f =
  raw label (try color_text (f ()) with e -> "EXC:" ^ esc (exc_name e))

(* ---------- filesystem fixture ---------- *)

let root = "/tmp/ae5-tui-oracle"

let mkdir_p path =
  let rec go p =
    if p <> "" && p <> "/" && not (Sys.file_exists p) then begin
      go (Filename.dirname p);
      Unix.mkdir p 0o755
    end
  in
  go path

let write_file path content =
  mkdir_p (Filename.dirname path);
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let build_fixture () =
  ignore (Sys.command ("rm -rf " ^ root));
  mkdir_p root;
  let w rel content = write_file (root ^ "/" ^ rel) content in
  let d rel = mkdir_p (root ^ "/" ^ rel) in
  w "proj/.git/HEAD" "ref: refs/heads/main\n";
  d "proj/sub/deep";
  w "proj/README" "hi\n";
  w "detached/.git/HEAD" "abc123\n";
  w "emptyhead/.git/HEAD" "";
  w "nonl/.git/HEAD" "ref: refs/heads/feature/x";
  w "crlf/.git/HEAD" "ref: refs/heads/crlf\r\n";
  w "exactprefix/.git/HEAD" "ref: refs/heads/\n";
  w "spacebranch/.git/HEAD" "ref: refs/heads/my branch\n";
  w "realgit/HEAD" "ref: refs/heads/wt\n";
  w "worktree/.git" "gitdir: ../realgit\n";
  w "worktree_abs/.git" ("gitdir: " ^ root ^ "/realgit\n");
  w "worktree_bad/.git" "hello\n";
  w "worktree_empty/.git" "";
  w "worktree_nodir/.git" "gitdir: ../missing\n";
  w "worktree_dot/.git" "gitdir: ./../realgit\n";
  w "outer/.git/HEAD" "ref: refs/heads/outer\n";
  d "outer/inner/.git";
  d "outer/inner/sub";
  d "nogit/sub";
  (* deep chain: .git in deep/d1, start 32 and 33 levels below *)
  let deep = ref (root ^ "/deep") in
  for i = 1 to 40 do
    deep := !deep ^ "/d" ^ string_of_int i;
    mkdir_p !deep
  done;
  w "deep/d1/.git/HEAD" "ref: refs/heads/deep\n";
  Unix.symlink "proj" (root ^ "/linkproj");
  d "linkgit";
  Unix.symlink "../proj/.git" (root ^ "/linkgit/.git");
  d "broken";
  Unix.symlink "../missing" (root ^ "/broken/.git");
  d "filelink";
  Unix.symlink "../proj/.git/HEAD" (root ^ "/filelink/.git")

let deep_dir n =
  let buf = Buffer.create 64 in
  Buffer.add_string buf (root ^ "/deep");
  for i = 1 to n do
    Buffer.add_string buf ("/d" ^ string_of_int i)
  done;
  Buffer.contents buf

(* ---------- builders ---------- *)

let msg_counter = ref 0

let next_id () =
  incr msg_counter;
  "msg_test" ^ string_of_int !msg_counter

let fresh_session () =
  Session.create
    ~location:{ Session.directory = "/"; workspaceID = None }
    "ses_test"

let add session message = ignore (Session.add_message session message)

let user_msg text = Message.user ~id:(next_id ()) text

let assistant_msg ?tokens content =
  Message.assistant ~id:(next_id ()) ~agent:"build"
    ~model:{ Message.id = "m"; providerID = "p"; variant = None }
    ?tokens content

let text_part text = Message.Text { text; native = None }

let reasoning_part text =
  Message.Reasoning
    { text; native = None; time_created = None; time_completed = None }

let tokens ?(input = 0.) ?(output = 0.) ?(reasoning = 0.)
    ?(cache_read = 0.) ?(cache_write = 0.) () : Message.tokens =
  { input; output; reasoning; cache_read; cache_write }

let base () : Message.base =
  { id = next_id (); metadata = None; time_created = 0L }

let mk_state ?(session = fresh_session ()) ?(agent = "build")
    ?(model = "") ?(provider = "") ?(model_label = "")
    ?(provider_label = "") ?variant ?(directory = "")
    ?(theme = Tui_theme.default) ?(color_enabled = true)
    ?(thinking_show = false) ?(grouping = true)
    ?(verbosity = "low") ?(markdown = false) ?(tps = true)
    ?override ?agent_index ?(auto = false) ?context_limit
    ?(input = "") ?(mode = Tui.Normal) ?(placeholder = 0) () =
  {
    (Tui.create ~agent ~model ~provider ~model_label ~provider_label
       ?variant ~directory ~theme ~color_enabled ~thinking_show
       ~session_grouping_auto:grouping ~session_verbosity:verbosity
       ~session_markdown_source:markdown ~tps_show:tps
       ?agent_color_override:override ?agent_index ~auto ?context_limit
       session) with
    Tui.input;
    mode;
    placeholder_index = placeholder;
  }

let state_summary (s : Tui.state) =
  Printf.sprintf "mode=%s input=%s placeholder=%d count=%d texts=%s"
    (match s.mode with Tui.Normal -> "normal" | Tui.Shell -> "shell")
    (esc s.input) s.placeholder_index
    (Session.count s.session)
    (strs (List.map Message.text_of (Session.history s.session)))

let action_text = function
  | Tui.Continue -> "continue"
  | Tui.Exit -> "exit"
  | Tui.Submit text -> "submit:" ^ esc text

(* ---------- main dump ---------- *)

let main_dump () =
  build_fixture ();
  Unix.chdir root;
  Unix.putenv "HOME" "/home/tester";
  (* A. constants, placeholders, hints, labels *)
  raw "normal_placeholders" (strs Tui.normal_placeholders);
  raw "shell_placeholders" (strs Tui.shell_placeholders);
  line "footer_hints" Tui.footer_hints;
  List.iter
    (fun w ->
      line
        (Printf.sprintf "shell_footer_hints.%d" w)
        (Tui.shell_footer_hints w))
    [ -1; 0; 43; 44; 45; 100 ];
  List.iter
    (fun idx ->
      attempt_str
        (Printf.sprintf "placeholder.normal.%d" idx)
        (fun () -> Tui.placeholder_text (mk_state ~placeholder:idx ()));
      attempt_str
        (Printf.sprintf "placeholder.shell.%d" idx)
        (fun () ->
          Tui.placeholder_text
            (mk_state ~placeholder:idx ~mode:Tui.Shell ())))
    [ 0; 1; 2; 3; 1000; -1; -3; 4611686018427387903 ];
  List.iteri
    (fun i agent ->
      line
        (Printf.sprintf "titlecase.%d" i)
        (Tui.titlecase agent);
      line
        (Printf.sprintf "agent_label.%d" i)
        (Tui.agent_label (mk_state ~agent ())))
    [
      "build"; "plan"; "my-agent"; "my_agent"; "a b"; "2fa"; "ABC";
      "a1b2"; "-x-"; "héllo"; ""; "a.b_c d"; "\tx"; "a__b"; "9lives";
      "already Title"; "Üser";
    ];
  let label_cases =
    [
      ("", "", "", "");
      ("big-pickle", "", "", "");
      ("big-pickle", "opencode", "", "");
      ("big-pickle", "opencode", "Big Pickle", "OpenCode");
      ("", "opencode", "Big Pickle", "OpenCode");
      ("m", "", "", "ProvLabel");
    ]
  in
  List.iteri
    (fun i (model, provider, model_label, provider_label) ->
      let s = mk_state ~model ~provider ~model_label ~provider_label () in
      line (Printf.sprintf "model_label.%d" i) (Tui.model_label s);
      line (Printf.sprintf "provider_label.%d" i) (Tui.provider_label s);
      line (Printf.sprintf "metadata_line.%d" i) (Tui.metadata_line s))
    label_cases;
  line "metadata_line.shell"
    (Tui.metadata_line
       (mk_state ~mode:Tui.Shell ~model:"m" ~provider:"p" ()));
  line "metadata_line.auto"
    (Tui.metadata_line (mk_state ~auto:true ~model:"m" ~provider:"p" ()));
  line "metadata_line.auto_nomodel"
    (Tui.metadata_line (mk_state ~auto:true ()));
  line "metadata_line.variant"
    (Tui.metadata_line
       (mk_state ~model:"m" ~provider:"p" ~variant:"high" ()));
  line "metadata_line.variant_nomodel"
    (Tui.metadata_line (mk_state ~variant:"high" ()));
  line "metadata_line.variant_empty"
    (Tui.metadata_line (mk_state ~model:"m" ~variant:"" ()));
  (* B. agent_color, create, styled *)
  List.iter
    (fun idx ->
      attempt_color
        (Printf.sprintf "agent_color.idx.%d" idx)
        (fun () -> Tui.agent_color (mk_state ~agent_index:idx ())))
    [ 0; 1; 2; 3; 4; 5; 9; -1; -5; 100 ];
  List.iteri
    (fun i hex ->
      attempt_color
        (Printf.sprintf "agent_color.override.%d" i)
        (fun () -> Tui.agent_color (mk_state ~override:hex ())))
    [
      "#abc"; "#abcd"; "#aabbcc"; "#aabbccdd"; "transparent"; "#ABCDEF";
      "red"; "#ab"; "#abcde"; "#ggg"; ""; "#12345g"; " #aabbcc";
    ];
  attempt_color "agent_color.light"
    (fun () ->
      Tui.agent_color
        (mk_state ~theme:Tui_theme.opencode_light ~agent_index:2 ()));
  let empty_cat =
    { Tui_theme.default with categorical = [] }
  in
  attempt_color "agent_color.empty_cat"
    (fun () -> Tui.agent_color (mk_state ~theme:empty_cat ()));
  attempt_color "agent_color.empty_cat_override_ok"
    (fun () ->
      Tui.agent_color (mk_state ~theme:empty_cat ~override:"#112233" ()));
  attempt_color "agent_color.empty_cat_override_bad"
    (fun () ->
      Tui.agent_color (mk_state ~theme:empty_cat ~override:"bad" ()));
  let no400 =
    {
      Tui_theme.default with
      categorical = [ [ (100, Tui_theme.rgb 1 2 3) ] ];
    }
  in
  attempt_color "agent_color.no400"
    (fun () -> Tui.agent_color (mk_state ~theme:no400 ()));
  let created = Tui.create (fresh_session ()) in
  raw "create.defaults"
    (Printf.sprintf
       "agent=%s model=%s provider=%s input=%s mode=%s dir=%s color=%s \
        thinking=%s grouping=%s verbosity=%s markdown=%s tps=%s \
        agent_index=%d auto=%s placeholder_in_range=%s variant=%s \
        override=%s context=%s"
       (esc created.agent) (esc created.model) (esc created.provider)
       (esc created.input)
       (match created.mode with Tui.Normal -> "normal" | Tui.Shell -> "shell")
       (esc created.directory) (bool created.color_enabled)
       (bool created.thinking_show) (bool created.session_grouping_auto)
       (esc created.session_verbosity)
       (bool created.session_markdown_source) (bool created.tps_show)
       created.agent_index (bool created.auto)
       (bool (created.placeholder_index >= 0
              && created.placeholder_index < 1000))
       (opt created.variant) (opt created.agent_color_override)
       (match created.context_limit with
        | None -> "-"
        | Some n -> string_of_int n));
  let created_plan = Tui.create ~agent:"plan" (fresh_session ()) in
  raw "create.plan_index" (string_of_int created_plan.agent_index);
  let created_full =
    Tui.create ~agent:"custom" ~model:"m" ~provider:"p"
      ~model_label:"M" ~provider_label:"P" ~variant:"v"
      ~directory:"/d" ~theme:Tui_theme.opencode_light
      ~color_enabled:false ~thinking_show:true
      ~session_grouping_auto:false ~session_verbosity:"high"
      ~session_markdown_source:true ~tps_show:false
      ~agent_color_override:"#010203" ~agent_index:7 ~auto:true
      ~context_limit:12345 (fresh_session ())
  in
  raw "create.full"
    (Printf.sprintf
       "agent=%s model=%s provider=%s ml=%s pl=%s variant=%s dir=%s \
        theme=%s color=%s thinking=%s grouping=%s verbosity=%s \
        markdown=%s tps=%s override=%s agent_index=%d auto=%s context=%s"
       (esc created_full.agent) (esc created_full.model)
       (esc created_full.provider) (esc created_full.model_label)
       (esc created_full.provider_label) (opt created_full.variant)
       (esc created_full.directory) (esc created_full.theme.name)
       (bool created_full.color_enabled)
       (bool created_full.thinking_show)
       (bool created_full.session_grouping_auto)
       (esc created_full.session_verbosity)
       (bool created_full.session_markdown_source)
       (bool created_full.tps_show)
       (opt created_full.agent_color_override)
       created_full.agent_index (bool created_full.auto)
       (match created_full.context_limit with
        | None -> "-"
        | Some n -> string_of_int n));
  let styled_state = mk_state () in
  let styled_nocolor = mk_state ~color_enabled:false () in
  line "styled.fg"
    (Tui.styled styled_state ~fg:(Tui_theme.rgb 10 20 30) "hi");
  line "styled.fg_bg_bold"
    (Tui.styled styled_state ~fg:(Tui_theme.rgb 10 20 30)
       ~bg:(Tui_theme.rgb 1 2 3) ~bold:true "hi");
  line "styled.state_off"
    (Tui.styled styled_nocolor ~fg:(Tui_theme.rgb 10 20 30) "hi");
  line "styled.override_on"
    (Tui.styled ~color:true styled_nocolor
       ~fg:(Tui_theme.rgb 10 20 30) "hi");
  line "styled.override_off"
    (Tui.styled ~color:false styled_state
       ~fg:(Tui_theme.rgb 10 20 30) "hi");
  line "styled.transparent_fg"
    (Tui.styled styled_state ~fg:Tui_theme.transparent "hi");
  line "styled.empty"
    (Tui.styled styled_state ~fg:(Tui_theme.rgb 10 20 30) "");
  line "styled.no_params" (Tui.styled styled_state "hi");
  line "styled.bold_only" (Tui.styled styled_state ~bold:true "hi");
  (* C. text_width / truncate / pad / center *)
  let width_cases =
    [
      ""; "hello"; "héllo"; "你好世界"; "a你b"; "e\xcc\x81";
      "\xf0\x9f\x98\x80"; (* 😀 *)
      "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7";
      (* family ZWJ *)
      "\xf0\x9f\x87\xba\xf0\x9f\x87\xb8"; (* flag US *)
      "1\xe2\x83\xa3"; (* keycap *)
      "\xe2\x9d\xa4\xef\xb8\x8f"; (* heart VS16 *)
      "\xe2\x9d\xa4"; (* heart text *)
      "\x1b[38;2;1;2;3mred\x1b[0m";
      "\x1b]8;;http://x\007 link \x1b]8;;\007";
      "a\tb"; "a\x01b"; "\xff\xfe"; "a\xe2\x82"; "█▀▀█";
      "┃ ┃"; "…"; "·"; "\xcc\x81\xcc\x81"; "a\xe2\x80\x8db";
      "\xf0\x9f\x91\x8d\xf0\x9f\x8f\xbd"; (* thumbs up + skin tone *)
      "ᄀᅠ"; "가"; "\xe0\xa4\x95\xe0\xa5\x8d\xe0\xa4\xb7";
      (* Indic conjunct *)
    ]
  in
  List.iteri
    (fun i s ->
      raw (Printf.sprintf "text_width.%d" i)
        (string_of_int (Tui.text_width s));
      List.iter
        (fun w ->
          line (Printf.sprintf "truncate.%d.%d" i w) (Tui.truncate w s);
          line (Printf.sprintf "pad.%d.%d" i w) (Tui.pad w s);
          line (Printf.sprintf "center.%d.%d" i w) (Tui.center w s))
        [ -1; 0; 1; 2; 5; 10 ])
    width_cases;
  (* D. logo *)
  raw "logo_left" (strs Tui.logo_left);
  raw "logo_right" (strs Tui.logo_right);
  raw "logo_lines" (strs Tui.logo_lines);
  raw "go_right" (strs Tui.go_right);
  List.iteri
    (fun i segment ->
      attempt_str
        (Printf.sprintf "logo_segment.left.%d" i)
        (fun () ->
          Tui.logo_segment styled_state
            styled_state.theme.text_muted false segment);
      attempt_str
        (Printf.sprintf "logo_segment.right.%d" i)
        (fun () ->
          Tui.logo_segment styled_state
            styled_state.theme.text_base true segment);
      attempt_str
        (Printf.sprintf "logo_segment.nocolor.%d" i)
        (fun () ->
          Tui.logo_segment ~color:false styled_state
            styled_state.theme.text_base true segment))
    (Tui.logo_left @ Tui.logo_right);
  List.iteri
    (fun i segment ->
      attempt_str
        (Printf.sprintf "logo_segment.custom.%d" i)
        (fun () ->
          Tui.logo_segment styled_state
            (Tui_theme.rgb 200 100 50) true segment))
    [ "_^~,aZ"; ""; "___"; "a\xe2\x82"; "\xf8\x88\x80"; "x\xc3"; ",,^^~~__" ];
  List.iter
    (fun w ->
      List.iter
        (fun idx ->
          attempt_str
            (Printf.sprintf "logo_line.%d.%d" w idx)
            (fun () -> Tui.logo_line ~width:w styled_state idx))
        [ 0; 1; 2; 3 ])
    [ 0; 10; 21; 22; 43; 44; 75; 80 ];
  List.iter
    (fun idx ->
      attempt_str
        (Printf.sprintf "logo_line.badidx.%d" idx)
        (fun () -> Tui.logo_line ~width:80 styled_state idx))
    [ -1; 4; 100 ];
  line "logo_line.nocolor"
    (Tui.logo_line ~color:false ~width:80 styled_state 1);
  List.iter
    (fun (w, h) ->
      attempt_lines
        (Printf.sprintf "logo_block.%dx%d" w h)
        (fun () -> Tui.logo_block ~width:w ~height:h styled_state))
    [
      (80, 24); (44, 12); (43, 12); (22, 12); (21, 12); (10, 12);
      (0, 12); (80, 11); (80, 0); (30, 20); (21, 100);
    ];
  attempt_lines "logo_block.nocolor"
    (fun () -> Tui.logo_block ~color:false ~width:43 ~height:12 styled_state);
  (* E. metadata_segments / prompt_lines *)
  let segment_cases =
    [
      mk_state ();
      mk_state ~mode:Tui.Shell ();
      mk_state ~model:"m" ();
      mk_state ~model:"m" ~provider:"p" ();
      mk_state ~model:"m" ~provider:"p" ~model_label:"M"
        ~provider_label:"P" ~variant:"high" ~auto:true ();
      mk_state ~variant:"v" ();
      mk_state ~override:"#010203" ~model:"m" ();
    ]
  in
  List.iteri
    (fun i s ->
      attempt_str
        (Printf.sprintf "metadata_segments.%d" i)
        (fun () -> Tui.metadata_segments s);
      attempt_str
        (Printf.sprintf "metadata_segments.nocolor.%d" i)
        (fun () -> Tui.metadata_segments ~color:false s))
    segment_cases;
  attempt_str "metadata_segments.empty_cat"
    (fun () -> Tui.metadata_segments (mk_state ~theme:empty_cat ()));
  let prompt_cases =
    [
      (80, mk_state ~model:"m" ~provider:"p" ());
      (44, mk_state ~model:"m" ~provider:"p" ~variant:"high" ());
      (43, mk_state ~model:"m" ~provider:"p" ());
      (21, mk_state ());
      (10, mk_state ());
      (2, mk_state ());
      (1, mk_state ());
      (0, mk_state ());
      (80, mk_state ~mode:Tui.Shell ());
      (30, mk_state ~mode:Tui.Shell ());
      (80, mk_state ~input:"hello world" ());
      (20, mk_state ~input:"hello world this is a long input line" ());
      (20, mk_state ~input:"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" ());
      (20, mk_state ~input:"line one\nline two" ());
      (20, mk_state ~input:"你好世界你好世界你好" ());
      (20, mk_state ~input:"word " ());
      (44, mk_state ~input:"!" ~mode:Tui.Shell ());
      (80, mk_state ~placeholder:1 ());
      (80, mk_state ~placeholder:2 ~mode:Tui.Shell ());
      ( 30,
        mk_state ~model:"a-very-long-model-name-here"
          ~provider:"provider" ~variant:"variant" () );
      (80, mk_state ~auto:true ~model:"m" ~provider:"p" ());
    ]
  in
  List.iteri
    (fun i (w, s) ->
      attempt_lines
        (Printf.sprintf "prompt_lines.%d" i)
        (fun () -> Tui.prompt_lines ~width:w s);
      attempt_lines
        (Printf.sprintf "prompt_lines.nocolor.%d" i)
        (fun () -> Tui.prompt_lines ~color:false ~width:w s))
    prompt_cases;
  attempt_lines "prompt_lines.empty_cat"
    (fun () -> Tui.prompt_lines ~width:80 (mk_state ~theme:empty_cat ()));
  attempt_lines "prompt_lines.bad_placeholder"
    (fun () -> Tui.prompt_lines ~width:80 (mk_state ~placeholder:(-1) ()));
  (* F. git_branch + footer *)
  let git_cases =
    [
      root ^ "/proj"; root ^ "/proj/sub"; root ^ "/proj/sub/deep";
      root ^ "/proj/"; root ^ "/proj//sub//"; root ^ "/detached";
      root ^ "/emptyhead"; root ^ "/nonl"; root ^ "/crlf";
      root ^ "/exactprefix"; root ^ "/spacebranch";
      root ^ "/worktree"; root ^ "/worktree_abs";
      root ^ "/worktree_bad"; root ^ "/worktree_empty";
      root ^ "/worktree_nodir"; root ^ "/worktree_dot";
      root ^ "/outer/inner/sub"; root ^ "/outer";
      root ^ "/nogit/sub"; root ^ "/linkproj";
      root ^ "/linkproj/sub"; root ^ "/linkgit";
      root ^ "/broken"; root ^ "/filelink";
      root ^ "/proj/README"; deep_dir 33; deep_dir 34; deep_dir 40;
      ""; "/"; "."; "proj"; "proj/sub"; "nogit"; "..";
      root; root ^ "/missing/deep";
    ]
  in
  List.iteri
    (fun i dir ->
      raw (Printf.sprintf "git_branch.%d" i) (opt (Tui.git_branch dir)))
    git_cases;
  let footer_cases =
    [
      (80, mk_state ());
      (44, mk_state ());
      (43, mk_state ());
      (10, mk_state ());
      (80, mk_state ~mode:Tui.Shell ());
      (43, mk_state ~mode:Tui.Shell ());
      (80, mk_state ~directory:"/home/tester/proj" ());
      (80, mk_state ~directory:"/home/tester" ());
      (80, mk_state ~directory:"/home/tester2/proj" ());
      (80, mk_state ~directory:"/etc" ());
      (80, mk_state ~directory:(root ^ "/proj") ());
      (80, mk_state ~directory:(root ^ "/proj/sub") ());
      (30, mk_state ~directory:(root ^ "/proj") ());
      (10, mk_state ~directory:(root ^ "/proj") ());
      (80, mk_state ~directory:"relative/path" ());
      (80, mk_state ~directory:"C:\\Users\\tester\\proj" ());
    ]
  in
  List.iteri
    (fun i (w, s) ->
      attempt_str
        (Printf.sprintf "footer.%d" i)
        (fun () -> Tui.footer_line ~width:w s);
      attempt_str
        (Printf.sprintf "footer.nocolor.%d" i)
        (fun () -> Tui.footer_line ~color:false ~width:w s))
    footer_cases;
  Unix.putenv "HOME" "";
  line "footer.home_empty"
    (Tui.footer_line ~width:80
       (mk_state ~directory:"/home/tester/proj" ()));
  Unix.putenv "HOME" "/home/tester";
  let usage_state ?context_limit messages =
    let session = fresh_session () in
    List.iter (add session) messages;
    mk_state ~session ?context_limit ()
  in
  let usage_cases =
    [
      ("none", usage_state []);
      ("user_only", usage_state [ user_msg "hi" ]);
      ( "assistant_no_tokens",
        usage_state [ assistant_msg [ text_part "hi" ] ] );
      ( "zero",
        usage_state
          [ assistant_msg ~tokens:(tokens ()) [ text_part "hi" ] ] );
      ( "negative",
        usage_state
          [
            assistant_msg ~tokens:(tokens ~input:(-50.) ())
              [ text_part "hi" ];
          ] );
      ( "fractional",
        usage_state
          [
            assistant_msg
              ~tokens:(tokens ~input:100.6 ~output:0.6 ())
              [ text_part "hi" ];
          ] );
      ( "sum_all",
        usage_state
          [
            assistant_msg
              ~tokens:
                (tokens ~input:10. ~output:20. ~reasoning:30.
                   ~cache_read:40. ~cache_write:50. ())
              [ text_part "hi" ];
          ] );
      ( "last_with_tokens",
        usage_state
          [
            assistant_msg ~tokens:(tokens ~input:500. ())
              [ text_part "a" ];
            assistant_msg [ text_part "b" ];
            user_msg "c";
          ] );
      ( "newest_wins",
        usage_state
          [
            assistant_msg ~tokens:(tokens ~input:500. ())
              [ text_part "a" ];
            assistant_msg ~tokens:(tokens ~input:700. ())
              [ text_part "b" ];
          ] );
      ( "nan",
        usage_state
          [
            assistant_msg ~tokens:(tokens ~input:nan ())
              [ text_part "hi" ];
          ] );
      ( "inf",
        usage_state
          [
            assistant_msg ~tokens:(tokens ~input:infinity ())
              [ text_part "hi" ];
          ] );
      ( "huge",
        usage_state
          [
            assistant_msg ~tokens:(tokens ~input:1e19 ())
              [ text_part "hi" ];
          ] );
      ( "five_e18",
        usage_state
          [
            assistant_msg ~tokens:(tokens ~input:5e18 ())
              [ text_part "hi" ];
          ] );
      ( "four_e18",
        usage_state
          [
            assistant_msg ~tokens:(tokens ~input:4e18 ())
              [ text_part "hi" ];
          ] );
      ( "shell_mode",
        {
          (usage_state
             [
               assistant_msg ~tokens:(tokens ~input:500. ())
                 [ text_part "hi" ];
             ])
          with
          Tui.mode = Tui.Shell
        } );
    ]
  in
  List.iter
    (fun (label, s) ->
      List.iter
        (fun w ->
          line
            (Printf.sprintf "footer_usage.%s.%d" label w)
            (Tui.footer_line ~width:w s))
        [ 80; 43 ])
    usage_cases;
  List.iter
    (fun amount ->
      let s =
        usage_state
          [
            assistant_msg
              ~tokens:(tokens ~input:(float_of_int amount) ())
              [ text_part "hi" ];
          ]
      in
      line
        (Printf.sprintf "footer_locale.%d" amount)
        (Tui.footer_line ~width:80 s))
    [
      1; 999; 1000; 1025; 1250; 1350; 9999; 10000; 999499; 999500;
      999949; 999950; 1000000; 1025000; 1234567; 1500000; 999999999;
    ];
  List.iteri
    (fun i (amount, limit) ->
      let s =
        usage_state ~context_limit:limit
          [
            assistant_msg
              ~tokens:(tokens ~input:(float_of_int amount) ())
              [ text_part "hi" ];
          ]
      in
      line
        (Printf.sprintf "footer_percent.%d" i)
        (Tui.footer_line ~width:80 s))
    [
      (500, 1000); (1, 8); (3, 8); (125, 1000); (2000, 1000);
      (500, 0); (500, -10); (500, 3); (1, 3); (2, 3);
    ];
  (* G. message_lines + render *)
  let rich_session () =
    let session = fresh_session () in
    add session (user_msg "hello there");
    add session
      (assistant_msg
         [
           text_part "general ";
           reasoning_part "secret";
           text_part "kenobi";
         ]);
    add session (Message.system "sys note");
    add session (Message.synthetic "synth");
    add session
      (Message.Skill
         { base = base (); skill = "s"; name = "n"; text = "skill text" });
    add session (Message.idle "completed");
    add session
      (Message.AgentSelected
         { base = base (); agent = "plan"; previous = Some "build" });
    add session
      (Message.model_selected
         { Message.id = "m2"; providerID = "p"; variant = None });
    add session
      (Message.Compaction
         {
           base = base ();
           reason = "manual";
           status = Message.Compaction_running { summary = "sum" };
         });
    add session
      (Message.LocationSwitched
         {
           base = base ();
           location = { Message.directory = "/x"; workspaceID = None };
           projectID = None;
           subpath = None;
           previous = None;
         });
    add session
      (Message.Shell
         {
           base = base ();
           shellID = "sh1";
           command = "ls";
           status = "exited";
           exit = Some 0.;
           output = None;
           time_completed = None;
         });
    session
  in
  let rich = rich_session () in
  List.iter
    (fun w ->
      attempt_lines
        (Printf.sprintf "message_lines.rich.%d" w)
        (fun () ->
          Tui.message_lines ~width:w (mk_state ~session:rich ())))
    [ 80; 20; 5; 2; 1; 0; -3 ];
  attempt_lines "message_lines.rich.nocolor"
    (fun () ->
      Tui.message_lines ~color:false ~width:40
        (mk_state ~session:rich ()));
  let multiline = fresh_session () in
  add multiline (user_msg "first\nsecond\n");
  add multiline (user_msg "");
  add multiline
    (assistant_msg [ text_part "a very long assistant line that wraps" ]);
  attempt_lines "message_lines.multiline"
    (fun () ->
      Tui.message_lines ~width:24 (mk_state ~session:multiline ()));
  attempt_lines "message_lines.empty"
    (fun () -> Tui.message_lines ~width:80 (mk_state ()));
  let render_cases =
    [
      (80, 24, mk_state ~model:"m" ~provider:"p" ());
      (40, 20, mk_state ());
      (20, 10, mk_state ());
      (10, 5, mk_state ());
      (44, 12, mk_state ());
      (43, 12, mk_state ());
      (21, 12, mk_state ());
      (80, 24, mk_state ~session:rich ~model:"m" ~provider:"p" ());
      (40, 15, mk_state ~session:rich ());
      (80, 10, mk_state ~session:rich ~input:"draft" ());
      (80, 24, mk_state ~mode:Tui.Shell ~directory:(root ^ "/proj") ());
      (1, 1, mk_state ());
      (0, 0, mk_state ());
      (-5, -2, mk_state ());
      (80, 3, mk_state ~session:rich ());
    ]
  in
  List.iteri
    (fun i (w, h, s) ->
      attempt_lines
        (Printf.sprintf "render_lines.%d" i)
        (fun () -> Tui.render_lines ~width:w ~height:h s);
      attempt_lines
        (Printf.sprintf "render_lines.nocolor.%d" i)
        (fun () -> Tui.render_lines ~color:false ~width:w ~height:h s);
      attempt_str
        (Printf.sprintf "render.%d" i)
        (fun () -> Tui.render ~width:w ~height:h s))
    render_cases;
  (let lines =
     Tui.render_lines ~color:false ~width:3000 ~height:2000 (mk_state ())
   in
   raw "render.clamp.count" (string_of_int (List.length lines));
   raw "render.clamp.first_len"
     (string_of_int (String.length (List.hd lines)));
   raw "render.clamp.last_len"
     (string_of_int (String.length (List.nth lines (List.length lines - 1)))));
  attempt_lines "render.empty_cat"
    (fun () ->
      Tui.render_lines ~width:80 ~height:24
        (mk_state ~theme:empty_cat ()));
  (* H. drop_last_char + step *)
  List.iteri
    (fun i s ->
      attempt_str
        (Printf.sprintf "drop_last_char.%d" i)
        (fun () -> Tui.drop_last_char s))
    [
      ""; "a"; "ab"; "a\xe4\xbd\xa0"; "\xe4\xbd\xa0\xe5\xa5\xbd";
      "e\xcc\x81x"; "e\xcc\x81";
      "\xf0\x9f\x87\xba\xf0\x9f\x87\xb8";
      "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9";
      "\xff"; "a\xff"; "\xff\xff"; "abc ";
    ];
  let step_case label state key =
    match (try Ok (Tui.step state key) with e -> Error e) with
    | Ok (next, action) ->
        raw label
          (action_text action ^ " | " ^ state_summary next
           ^ " | orig_count="
           ^ string_of_int (Session.count state.session))
    | Error e -> line label ("EXC:" ^ exc_name e)
  in
  step_case "step.ctrl_c" (mk_state ~input:"x" ()) Tui.Ctrl_c;
  step_case "step.ctrl_d" (mk_state ~mode:Tui.Shell ()) Tui.Ctrl_d;
  step_case "step.escape_shell"
    (mk_state ~mode:Tui.Shell ~input:"ls" ()) Tui.Escape;
  step_case "step.escape_normal" (mk_state ~input:"x" ()) Tui.Escape;
  step_case "step.enter_empty" (mk_state ()) Tui.Enter;
  step_case "step.enter_spaces" (mk_state ~input:"   " ()) Tui.Enter;
  step_case "step.enter_submit"
    (mk_state ~input:"  hello world  " ~placeholder:5 ()) Tui.Enter;
  step_case "step.enter_shell"
    (mk_state ~mode:Tui.Shell ~input:"ls -la" ()) Tui.Enter;
  step_case "step.backspace_empty" (mk_state ()) Tui.Backspace;
  step_case "step.backspace"
    (mk_state ~input:"hello" ()) Tui.Backspace;
  step_case "step.backspace_wide"
    (mk_state ~input:"a\xe4\xbd\xa0" ()) Tui.Backspace;
  step_case "step.backspace_invalid"
    (mk_state ~input:"\xff" ()) Tui.Backspace;
  step_case "step.ctrl_l" (mk_state ~input:"x" ()) Tui.Ctrl_l;
  step_case "step.bang_empty" (mk_state ()) (Tui.Char "!");
  step_case "step.bang_nonempty" (mk_state ~input:"x" ()) (Tui.Char "!");
  step_case "step.bang_shell"
    (mk_state ~mode:Tui.Shell ()) (Tui.Char "!");
  step_case "step.char" (mk_state ~input:"he" ()) (Tui.Char "llo");
  step_case "step.char_empty" (mk_state ~input:"he" ()) (Tui.Char "");
  step_case "step.char_wide"
    (mk_state ()) (Tui.Char "\xe4\xbd\xa0");
  step_case "step.other" (mk_state ~input:"x" ()) Tui.Other;
  (* sequential script *)
  let seq_state = ref (mk_state ~placeholder:0 ()) in
  List.iteri
    (fun i key ->
      let next, action = Tui.step !seq_state key in
      seq_state := next;
      raw
        (Printf.sprintf "step.seq.%d" i)
        (action_text action ^ " | " ^ state_summary next))
    [
      Tui.Char "h"; Tui.Char "i"; Tui.Backspace; Tui.Char "ey";
      Tui.Enter; Tui.Char "!"; Tui.Char "ls"; Tui.Enter; Tui.Escape;
      Tui.Char "next"; Tui.Ctrl_c;
    ];
  attempt_lines "step.seq.render"
    (fun () -> Tui.render_lines ~color:false ~width:40 ~height:12 !seq_state);
  (* I. terminal_size + read_key *)
  let size_case label winsize columns lines_env =
    Notty_unix.scripted := winsize;
    Unix.putenv "COLUMNS" columns;
    Unix.putenv "LINES" lines_env;
    let w, h = Tui.terminal_size () in
    raw label (Printf.sprintf "%dx%d" w h)
  in
  size_case "terminal_size.winsize" (Some (100, 40)) "80" "24";
  size_case "terminal_size.winsize_clamp" (Some (5000, 3000)) "80" "24";
  size_case "terminal_size.winsize_zero_w" (Some (0, 40)) "90" "30";
  size_case "terminal_size.winsize_zero_h" (Some (100, 0)) "90" "30";
  size_case "terminal_size.winsize_neg" (Some (-5, -5)) "90" "30";
  size_case "terminal_size.env" None "90" "30";
  size_case "terminal_size.env_empty" None "" "";
  size_case "terminal_size.env_bad" None "abc" "24x";
  size_case "terminal_size.env_hex" None "0x50" "0o30";
  size_case "terminal_size.env_underscore" None "8_0" "2_4";
  size_case "terminal_size.env_sign" None "+80" "-24";
  size_case "terminal_size.env_space" None " 80" "24 ";
  size_case "terminal_size.env_huge" None "999999999999999999999" "24";
  size_case "terminal_size.env_max" None "4611686018427387903" "24";
  size_case "terminal_size.env_over" None "4611686018427387904" "24";
  size_case "terminal_size.env_negmax" None "-4611686018427387904" "24";
  size_case "terminal_size.env_zero" None "0" "0";
  Notty_unix.scripted := None;
  let key_text = function
    | Tui.Char s -> "char:" ^ esc s
    | Tui.Enter -> "enter"
    | Tui.Backspace -> "backspace"
    | Tui.Ctrl_c -> "ctrl_c"
    | Tui.Ctrl_d -> "ctrl_d"
    | Tui.Ctrl_l -> "ctrl_l"
    | Tui.Escape -> "escape"
    | Tui.Other -> "other"
  in
  let read_keys_case label bytes count =
    let r, w = Unix.pipe () in
    ignore (Unix.write w (Bytes.of_string bytes) 0 (String.length bytes));
    Unix.close w;
    let keys = ref [] in
    for _ = 1 to count do
      keys := key_text (Tui.read_key r) :: !keys
    done;
    Unix.close r;
    raw label (String.concat "," (List.rev !keys))
  in
  read_keys_case "read_key.ascii" "abc" 4;
  read_keys_case "read_key.controls" "\x03\x04\x0c\r\n\x7f\x08\x1b" 9;
  read_keys_case "read_key.utf8" "\xc3\xa9\xe4\xbd\xa0\xf0\x9f\x98\x80" 4;
  read_keys_case "read_key.truncated2" "\xc3" 2;
  read_keys_case "read_key.truncated3" "\xe4\xbd" 2;
  read_keys_case "read_key.truncated4" "\xf0\x9f\x98" 2;
  read_keys_case "read_key.invalid_lead" "\xf8\x88\x80\x80" 2;
  read_keys_case "read_key.continuation" "\x80\x80" 2;
  read_keys_case "read_key.empty" "" 1;
  read_keys_case "read_key.tab" "\tx" 2;
  flush stdout

(* ---------- run modes (script-driven) ---------- *)

let run_summary session =
  Printf.sprintf "count=%d\ntexts=%s\n" (Session.count session)
    (strs (List.map Message.text_of (Session.history session)))

let lines_mode n =
  build_fixture ();
  Unix.chdir root;
  let session = fresh_session () in
  let code =
    match n with
    | 1 -> Tui.run ~agent:"build" ~model:"m" session
    | 2 -> Tui.run ~directory:(root ^ "/proj") session
    | _ -> Tui.run session
  in
  Printf.printf "code=%d\n%s" code (run_summary session);
  flush stdout

let tty_mode n =
  build_fixture ();
  Unix.chdir root;
  Unix.putenv "HOME" "/home/tester";
  let session = fresh_session () in
  (try
     let code =
       match n with
       | 1 ->
           Tui.run ~agent:"build" ~model:"big-pickle"
             ~provider:"opencode" ~variant:"high"
             ~directory:(root ^ "/proj") session
       | 2 ->
           Tui.run ~color_enabled:false
             ~directory:(root ^ "/proj") session
       | _ ->
           Tui.run
             ~theme:{ Tui_theme.default with categorical = [] }
             ~directory:(root ^ "/proj") session
     in
     Printf.printf "\ncode=%d\n" code
   with e -> Printf.printf "\nEXC:%s\n" (exc_name e));
  print_string (run_summary session);
  flush stdout

let () =
  match Sys.argv with
  | [| _; "lines1" |] -> lines_mode 1
  | [| _; "lines2" |] -> lines_mode 2
  | [| _; "lines3" |] -> lines_mode 3
  | [| _; "tty1" |] -> tty_mode 1
  | [| _; "tty2" |] -> tty_mode 2
  | [| _; "tty3" |] -> tty_mode 3
  | _ -> main_dump ()
