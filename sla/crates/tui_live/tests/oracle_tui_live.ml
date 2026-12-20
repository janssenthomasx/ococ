(* Differential oracle for the tui_live SLA port. Drives the
   real lib/tui_live.ml (with lib/message.ml, lib/session.ml,
   lib/turn.ml, lib/tui_theme.ml, lib/tui_util.ml and verbatim
   stubs) through the same scripted cases as
   tui_live_harness.sla, printing identical normalized lines. *)

let p s = print_endline s
let quote = Tui_message.quote
let i64s = Int64.to_string
let bits_s f = Int64.to_string (Int64.bits_of_float f)
let b01 b = if b then "1" else "0"

let opt_i64 = function Some n -> Int64.to_string n | None -> "-"
let opt_int = function Some n -> string_of_int n | None -> "-"
let opt_q = function Some s -> quote s | None -> "-"
let opt_s = function Some s -> s | None -> "-"

let bits_opt = function Some f -> bits_s f | None -> "-"

let lines_print tag lines =
  p (tag ^ " n=" ^ string_of_int (List.length lines));
  List.iter (fun line -> p ("  " ^ quote line)) lines

let csv_q items = "[" ^ String.concat ";" (List.map quote items) ^ "]"
let csv_s items = String.concat "," items

let mode_code = function Tui.Normal -> 0 | Tui.Shell -> 1

let leader_code = function
  | Tui_dialog.Idle -> 0
  | Tui_dialog.Leader_pending f -> int_of_float f

let state_desc (st : Tui_live.state) =
  let tui = st.app.tui in
  "ST ph=" ^ (match st.phase with Tui_live.Running -> "1" | Idle -> "0")
  ^ " fr=" ^ string_of_int st.frame
  ^ " st=" ^ bits_opt st.started_at
  ^ " ar=" ^ bits_opt st.interrupt_armed_at
  ^ " perm=" ^ (if st.permission <> None then "1" else "0")
  ^ " le=" ^ opt_q st.last_error
  ^ " tses="
  ^ (match st.turn_session with
     | Some s -> Session.id s
     | None -> "-")
  ^ " tag=" ^ st.turn_agent
  ^ " tmod=" ^ Message.model_ref_to_string st.turn_model
  ^ " aw=" ^ string_of_int st.app.width
  ^ " ah=" ^ string_of_int st.app.height
  ^ " inp=" ^ quote tui.input
  ^ " mode=" ^ string_of_int (mode_code tui.mode)
  ^ " ses=" ^ Session.id tui.session
  ^ " dlg="
  ^ (match st.app.dialog with Some d -> d.id | None -> "-")
  ^ " lead=" ^ string_of_int (leader_code st.app.leader)
  ^ " past=" ^ b01 st.app.pasting
  ^ " mou="
  ^ (match st.app.mouse with
     | Some (x, y) -> string_of_int x ^ "," ^ string_of_int y
     | None -> "-")
  ^ " ag=" ^ tui.agent ^ " mdl=" ^ tui.model ^ " prov=" ^ tui.provider
  ^ " mlab=" ^ quote tui.model_label
  ^ " plab=" ^ quote tui.provider_label
  ^ " var=" ^ opt_q tui.variant
  ^ " dir=" ^ quote tui.directory
  ^ " thm=" ^ tui.theme.name
  ^ " col=" ^ b01 tui.color_enabled
  ^ " thk=" ^ b01 tui.thinking_show
  ^ " grp=" ^ b01 tui.session_grouping_auto
  ^ " vrb=" ^ quote tui.session_verbosity
  ^ " mds=" ^ b01 tui.session_markdown_source
  ^ " tps=" ^ b01 tui.tps_show
  ^ " aco=" ^ opt_q tui.agent_color_override
  ^ " aidx=" ^ string_of_int tui.agent_index
  ^ " auto=" ^ b01 tui.auto
  ^ " cl=" ^ opt_int tui.context_limit
  ^ " phi=" ^ string_of_int tui.placeholder_index
  ^ " erg=" ^ csv_s st.expanded_reasoning_groups

let sess_print tag session =
  let hist = Session.history session in
  p
    (tag ^ " SES id=" ^ Session.id session ^ " par="
    ^ opt_s session.Session.parentID
    ^ " proj=" ^ session.Session.projectID
    ^ " dir=" ^ quote session.Session.location.directory
    ^ " ws=" ^ opt_q session.Session.location.workspaceID
    ^ " tc=" ^ i64s session.Session.time_created
    ^ " tu=" ^ i64s session.Session.time_updated
    ^ " n=" ^ string_of_int (List.length hist));
  List.iter
    (fun m ->
      List.iter
        (fun line -> p ("  " ^ line))
        (Tui_message.message_desc_lines m))
    hist

let action_desc = function
  | Tui_live.Continue -> "CONT"
  | Tui_live.Exit -> "EXIT"
  | Tui_live.Submit s -> "SUB " ^ quote s
  | Tui_live.Command s -> "CMD " ^ quote s
  | Tui_live.Interrupt -> "INTR"
  | Tui_live.Permission_reply r ->
      "REPLY ses=" ^ r.session_id ^ " req=" ^ r.request_id ^ " dec="
      ^ Permission.reply_to_string r.decision
      ^ " msg=" ^ opt_q r.message

let stage_code = function
  | Mini_service.Permission -> 0
  | Mini_service.Always -> 1
  | Mini_service.Reject_stage -> 2

let option_code = function
  | Mini_service.Once -> 0
  | Mini_service.Always_option -> 1
  | Mini_service.Reject_option -> 2
  | Mini_service.Confirm -> 3
  | Mini_service.Cancel -> 4

let perm_desc (st : Tui_live.state) =
  match st.permission with
  | None -> "PERM none"
  | Some pending ->
      let f = pending.footer in
      "PERM stg=" ^ string_of_int (stage_code f.stage)
      ^ " sel=" ^ string_of_int (option_code f.selected)
      ^ " msg=" ^ quote f.message
      ^ " exp=" ^ b01 pending.expanded
      ^ " ca=" ^ b01 f.can_always
      ^ " sub=" ^ b01 f.submitting
      ^ " rid=" ^ f.request_id ^ " sid=" ^ f.session_id
      ^ " act=" ^ pending.request.action

let pres_desc (icon, title, lines) =
  "PRES icon=" ^ quote icon ^ " title=" ^ quote title ^ " lines="
  ^ csv_q lines

let opt_str_print tag v = p (tag ^ " " ^ opt_q v)

let cursor_desc = function
  | None -> "CUR none"
  | Some (x, y) -> "CUR " ^ string_of_int x ^ "," ^ string_of_int y

let color_desc (c : Tui_theme.color) =
  "rgb(" ^ string_of_int c.r ^ "," ^ string_of_int c.g ^ ","
  ^ string_of_int c.b ^ "," ^ string_of_int c.a ^ ")"

(* ---------- builders ---------- *)

let reset_seam () =
  Seam.now_ms_ref := 1000L;
  Seam.now_f_ref := 100.0;
  Seam.msg_counter := 0;
  Seam.ses_counter := 0;
  Seam.placeholder_index := 0;
  Seam.isatty_flag := false;
  Seam.term_w := 80;
  Seam.term_h := 24;
  Seam.input_lines := [];
  Seam.term_events := [];
  Seam.pendings := [];
  Seam.app_script := [];
  Seam.reset_draws ();
  Tui_live.set_structured_error None

let set_now now_ms now_f =
  Seam.now_ms_ref := Int64.of_int now_ms;
  Seam.now_f_ref := now_f

let mk_session id parent =
  Session.create ?parentID:parent ~projectID:"proj"
    ~location:{ Session.directory = "/work"; workspaceID = None }
    id

let mk_session_ws id parent ws =
  Session.create ?parentID:parent ~projectID:"proj2"
    ~location:{ Session.directory = "/else"; workspaceID = Some ws }
    id

let mk_state session =
  Tui_live.create
    (Tui.create ~model:"m1" ~provider:"p1" ~directory:"/work" session)

let begin_turn st now_ms now_f =
  set_now now_ms now_f;
  Tui_live.begin_turn ~now:now_f st "prompt"

let feed st now_ms payload =
  Seam.now_ms_ref := Int64.of_int now_ms;
  match Turn.decode payload with
  | None ->
      p "DECODE-NONE";
      st
  | Some event -> Tui_live.on_turn_event st event

let live_print tag st =
  match Tui_live.live_message st with
  | None -> p (tag ^ " LIVE none")
  | Some m ->
      p (tag ^ " LIVE");
      List.iter
        (fun line -> p ("  " ^ line))
        (Tui_message.message_desc_lines m)

(* json / event payload builders *)

let jstr s = Message.String s
let jint n = Message.Int n
let jbool b = Message.Bool b
let jfloat f = Message.Float f
let jobj fields = Message.Object fields
let jarr items = Message.Array items

let ev_step_start index =
  jobj [ ("type", jstr "step-start"); ("index", jint index) ]

let ev_text_start id =
  jobj [ ("type", jstr "text-start"); ("id", jstr id) ]

let ev_text_delta id text =
  jobj
    [ ("type", jstr "text-delta"); ("id", jstr id); ("text", jstr text) ]

let ev_text_delta_nat id text nat =
  jobj
    [
      ("type", jstr "text-delta");
      ("id", jstr id);
      ("text", jstr text);
      ("native", jobj nat);
    ]

let ev_text_end id = jobj [ ("type", jstr "text-end"); ("id", jstr id) ]

let ev_text_end_t id text =
  jobj [ ("type", jstr "text-end"); ("id", jstr id); ("text", jstr text) ]

let ev_rsn_start id =
  jobj [ ("type", jstr "reasoning-start"); ("id", jstr id) ]

let ev_rsn_delta id text =
  jobj
    [ ("type", jstr "reasoning-delta"); ("id", jstr id); ("text", jstr text) ]

let ev_rsn_end id = jobj [ ("type", jstr "reasoning-end"); ("id", jstr id) ]

let ev_rsn_end_t id text =
  jobj
    [ ("type", jstr "reasoning-end"); ("id", jstr id); ("text", jstr text) ]

let ev_tis id name =
  jobj
    [
      ("type", jstr "tool-input-start"); ("id", jstr id); ("name", jstr name);
    ]

let ev_tis_pe id name pe =
  jobj
    [
      ("type", jstr "tool-input-start");
      ("id", jstr id);
      ("name", jstr name);
      ("providerExecuted", jbool pe);
    ]

let ev_tid id name text =
  jobj
    [
      ("type", jstr "tool-input-delta");
      ("id", jstr id);
      ("name", jstr name);
      ("text", jstr text);
    ]

let ev_tie id name =
  jobj
    [ ("type", jstr "tool-input-end"); ("id", jstr id); ("name", jstr name) ]

let ev_tie_err id name raw =
  jobj
    [
      ("type", jstr "tool-input-error");
      ("id", jstr id);
      ("name", jstr name);
      ("raw", jstr raw);
    ]

let ev_tool_call id name input =
  jobj
    [
      ("type", jstr "tool-call");
      ("id", jstr id);
      ("name", jstr name);
      ("input", input);
    ]

let ev_tool_result id name result =
  jobj
    [
      ("type", jstr "tool-result");
      ("id", jstr id);
      ("name", jstr name);
      ("result", result);
    ]

let ev_tool_result_meta id name result meta =
  jobj
    [
      ("type", jstr "tool-result");
      ("id", jstr id);
      ("name", jstr name);
      ("result", result);
      ("metadata", jobj meta);
    ]

let ev_tool_progress id meta =
  jobj
    [
      ("type", jstr "tool-progress");
      ("id", jstr id);
      ("metadata", jobj meta);
    ]

let j_usage_full () =
  jobj
    [
      ("contextTokens", jint 1000);
      ("inputTokens", jint 120);
      ("outputTokens", jint 30);
      ("nonCachedInputTokens", jint 100);
      ("cacheReadInputTokens", jint 20);
      ("cacheWriteInputTokens", jint 5);
      ("reasoningTokens", jint 7);
    ]

let j_usage_cost () =
  let cost =
    jobj [ ("usd", jfloat 0.25); ("source", jstr "provider") ]
  in
  jobj
    [
      ("contextTokens", jint 1000);
      ("inputTokens", jint 120);
      ("outputTokens", jint 30);
      ("nonCachedInputTokens", jint 100);
      ("cacheReadInputTokens", jint 20);
      ("cacheWriteInputTokens", jint 5);
      ("reasoningTokens", jint 7);
      ("totalTokens", jint 150);
      ("cost", cost);
    ]

let ev_finish reason =
  jobj [ ("type", jstr "finish"); ("reason", jstr reason) ]

let ev_finish_u reason usage =
  jobj
    [ ("type", jstr "finish"); ("reason", jstr reason); ("usage", usage) ]

let ev_finish_full reason detail raw usage =
  jobj
    [
      ("type", jstr "finish");
      ("reason", jstr reason);
      ("detail", jstr detail);
      ("raw", jstr raw);
      ("usage", usage);
    ]

let ev_finish_detail reason detail =
  jobj
    [
      ("type", jstr "finish");
      ("reason", jstr reason);
      ("detail", jstr detail);
    ]

let ev_step_finish index reason usage =
  jobj
    [
      ("type", jstr "step-finish");
      ("index", jint index);
      ("reason", jstr reason);
      ("usage", usage);
    ]

let ev_compaction_enc provider id enc =
  jobj
    [
      ("type", jstr "compaction");
      ("provider", jstr provider);
      ("id", jstr id);
      ("encrypted", jstr enc);
    ]

let ev_compaction_sum provider text =
  jobj
    [
      ("type", jstr "compaction");
      ("provider", jstr provider);
      ("text", jstr text);
    ]

let ev_compaction_null provider =
  jobj
    [
      ("type", jstr "compaction");
      ("provider", jstr provider);
      ("text", Message.Null);
    ]

let ev_raw data = jobj [ ("type", jstr "raw"); ("data", data) ]

let ev_unknown () = jobj [ ("type", jstr "future-thing") ]

(* content builders *)

let c_text text = Message.Text { text; native = None }

let c_text_nat text nat = Message.Text { text; native = Some nat }

let c_rsn text tc tcomp =
  Message.Reasoning
    { text; native = None; time_created = tc; time_completed = tcomp }

let c_cmp provider id encrypted text =
  Message.Compaction_part { provider; id; encrypted; text }

let tc_text s = Message.ToolText { text = s }

let tc_file uri mime name = Message.ToolFile { uri; mime; name }

let c_tool_stream id name input tc =
  Message.Tool
    {
      id;
      name;
      executed = None;
      native = None;
      state = Message.Streaming { input };
      time_created = Int64.of_int tc;
      time_ran = None;
      time_completed = None;
    }

let c_tool_run id name input meta tc tran =
  Message.Tool
    {
      id;
      name;
      executed = Some true;
      native = None;
      state = Message.Running { input; metadata = meta; data = None };
      time_created = Int64.of_int tc;
      time_ran = Some (Int64.of_int tran);
      time_completed = None;
    }

let c_tool_done id name input contents meta tc tran tcomp =
  Message.Tool
    {
      id;
      name;
      executed = Some false;
      native = None;
      state = Message.Completed { input; content = contents; metadata = meta };
      time_created = Int64.of_int tc;
      time_ran = Some (Int64.of_int tran);
      time_completed = Some (Int64.of_int tcomp);
    }

let c_tool_err id name input err contents meta tc tcomp =
  Message.Tool
    {
      id;
      name;
      executed = None;
      native = None;
      state =
        Message.Error
          { input; error = err; content = contents; metadata = meta };
      time_created = Int64.of_int tc;
      time_ran = None;
      time_completed = Some (Int64.of_int tcomp);
    }

let h_model = { Message.id = "m1"; providerID = "p1"; variant = None }

let h_asst agent model content tc =
  Message.assistant ~time_created:(Int64.of_int tc) ~agent ~model content

(* permission builders *)

let h_req_full id action resources save metadata metadata_json tool_input files
    =
  {
    Permission.id;
    session_id = "ses1";
    action;
    resources;
    save;
    source = None;
    message = None;
    required = false;
    metadata;
    metadata_json;
    tool_name = None;
    tool_input;
    scope = None;
    files;
  }

let h_req id action = h_req_full id action [] None [] None None None

let perm_state session req =
  Tui_live.request_permission (mk_state session) req

let stage_of_code = function
  | 1 -> Mini_service.Always
  | 2 -> Mini_service.Reject_stage
  | _ -> Mini_service.Permission

let option_of_code = function
  | 1 -> Mini_service.Always_option
  | 2 -> Mini_service.Reject_option
  | 3 -> Mini_service.Confirm
  | 4 -> Mini_service.Cancel
  | _ -> Mini_service.Once

let set_perm st stage selected message expanded =
  match st.Tui_live.permission with
  | None -> st
  | Some pending ->
      {
        st with
        permission =
          Some
            {
              pending with
              footer =
                {
                  pending.footer with
                  stage = stage_of_code stage;
                  selected = option_of_code selected;
                  message;
                };
              expanded;
            };
      }

(* key event builders *)

let m0 : Seam.mods = []
let m_shift : Seam.mods = [ `Shift ]
let m_ctrl : Seam.mods = [ `Ctrl ]
let m_meta : Seam.mods = [ `Meta ]
let m_ctrl_shift : Seam.mods = [ `Ctrl; `Shift ]

let k_esc : Seam.term_event = `Key (`Escape, [])
let k_esc_mods mods : Seam.term_event = `Key (`Escape, mods)
let k_bs : Seam.term_event = `Key (`Backspace, [])
let k_tab mods : Seam.term_event = `Key (`Tab, mods)
let k_enter : Seam.term_event = `Key (`Enter, [])

let k_ascii c mods : Seam.term_event = `Key (`ASCII (Char.chr c), mods)

let k_ret : Seam.term_event = `Key (`ASCII 'M', [ `Ctrl ])

let k_uchar cp mods : Seam.term_event =
  `Key (`Uchar (Uchar.of_int cp), mods)

let k_arrow dir : Seam.term_event =
  `Key
    ( `Arrow
        (match dir with
         | 0 -> `Left
         | 1 -> `Right
         | 2 -> `Up
         | _ -> `Down),
      [] )

let k_page dir : Seam.term_event =
  `Key (`Page (if dir = 0 then `Up else `Down), [])

let k_home : Seam.term_event = `Key (`Home, [])
let k_end : Seam.term_event = `Key (`End, [])
let k_other : Seam.term_event = `Key (`Function 1, [])

(* ---------- sections: create / lifecycle ---------- *)

let sec_create () =
  p "== create";
  reset_seam ();
  Seam.placeholder_index := 7;
  let ses = mk_session "ses1" None in
  let st = mk_state ses in
  p ("c1 " ^ state_desc st);
  p ("c1 run=" ^ b01 (Tui_live.is_running st));
  p ("c1 await=" ^ b01 (Tui_live.awaiting_permission st));
  p ("c1 model_ref=" ^ Message.model_ref_to_string (Tui_live.model_ref st));
  let rq = Tui_live.request_of_prompt st "hello world" in
  p
    ("c1 req ses=" ^ rq.session_id ^ " prompt=" ^ quote rq.prompt
   ^ " agent=" ^ rq.agent ^ " model="
    ^ Message.model_ref_to_string rq.model
    ^ " sidx=" ^ string_of_int 0);
  let tui2 =
    Tui.create ~agent:"plan" ~model:"m1" ~provider:"p1"
      ~model_label:"Big Model" ~provider_label:"Prov" ~variant:"fast"
      ~directory:"/work" ses
  in
  let st2 = Tui_live.create tui2 in
  p ("c2 " ^ state_desc st2);
  let tui3 =
    Tui.create ~agent:"plan" ~model:"m1" ~provider:"p1" ~directory:"/work"
      ~theme:Tui_theme.opencode_light ~color_enabled:false
      ~thinking_show:true ~session_grouping_auto:false
      ~session_verbosity:"high" ~session_markdown_source:true
      ~tps_show:false ~agent_color_override:"#12ab34" ~agent_index:5
      ~auto:true ~context_limit:200000 ses
  in
  let st3 = Tui_live.create tui3 in
  p ("c3 " ^ state_desc st3);
  let tui4 =
    Tui.create ~model:"m1" ~provider:"p1" ~directory:"/work" ses
  in
  let st4 = Tui_live.create ~width:0 ~height:0 tui4 in
  p ("c4 " ^ state_desc st4);
  let tui5 =
    Tui.create ~model:"m1" ~provider:"p1" ~directory:"/work" ses
  in
  let st5 = Tui_live.create ~width:5000 ~height:2000 tui5 in
  p ("c5 " ^ state_desc st5);
  let app6 = Tui_notty.create_app ~width:33 ~height:9 tui2 in
  let st6 = Tui_live.of_app app6 in
  p ("c6 " ^ state_desc st6);
  let st7 =
    {
      st2 with
      app = { st2.app with tui = { st2.app.tui with Tui.input = "changed" } };
      frame = 9;
    }
  in
  p ("c7a " ^ state_desc st2);
  p ("c7b " ^ state_desc st7)

let sec_lifecycle () =
  p "== lifecycle";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let st = ref (mk_state ses) in
  st := feed !st 1100 (ev_text_delta "t1" "ghost");
  live_print "l0" !st;
  p ("l0 started=" ^ opt_i64 (Tui_live.started_ms !st));
  p ("l0 dur=" ^ opt_int (Tui_live.duration_ms ~now:101.5 !st));
  let st', fin = Tui_live.finish_turn !st in
  st := st';
  opt_str_print "l0 finish" fin;
  p ("l0 " ^ state_desc !st);
  st := begin_turn !st 2000 100.25;
  p ("l1 " ^ state_desc !st);
  p ("l1 started=" ^ opt_i64 (Tui_live.started_ms !st));
  p ("l1 dur0=" ^ opt_int (Tui_live.duration_ms ~now:100.25 !st));
  p ("l1 dur1=" ^ opt_int (Tui_live.duration_ms ~now:101.5 !st));
  p ("l1 dur2=" ^ opt_int (Tui_live.duration_ms ~now:99.0 !st));
  p ("l1 run=" ^ b01 (Tui_live.is_running !st));
  st := feed !st 2100 (ev_step_start 0);
  st := feed !st 2200 (ev_rsn_start "r1");
  st := feed !st 2300 (ev_rsn_delta "r1" "thinking ");
  st := feed !st 2400 (ev_rsn_delta "r1" "hard");
  st := feed !st 2500 (ev_text_start "t1");
  st := feed !st 2600 (ev_text_delta "t1" "Hello");
  live_print "l2" !st;
  st :=
    feed !st 2700
      (ev_text_delta_nat "t1" " world"
         [ ("sig", jstr "abc"); ("n", jint 3) ]);
  st := feed !st 2800 (ev_rsn_end "r1");
  st := feed !st 2900 (ev_text_end "t1");
  live_print "l3" !st;
  live_print "l4" !st;
  st := feed !st 2950 (ev_unknown ());
  live_print "l5" !st;
  st := feed !st 3000 (ev_finish_u "stop" (j_usage_cost ()));
  set_now 3100 103.0;
  let st', fin = Tui_live.finish_turn !st in
  st := st';
  opt_str_print "l6 finish" fin;
  p ("l6 " ^ state_desc !st);
  sess_print "l6" ses;
  live_print "l6" !st;
  p ("l6 started=" ^ opt_i64 (Tui_live.started_ms !st));
  p ("l6 dur=" ^ opt_int (Tui_live.duration_ms ~now:105.0 !st))

let sec_finish () =
  p "== finish";
  reset_seam ();
  let ses = mk_session "ses1" None in
  (* f1 *)
  let st = ref (mk_state ses) in
  st := begin_turn !st 2000 100.0;
  st := feed !st 2100 (ev_text_delta "t1" "partial");
  st := feed !st 2200 (ev_tis "c1" "read");
  st := feed !st 2300 (ev_tid "c1" "read" "{\"pa");
  st :=
    feed !st 2400
      (ev_tool_call "c2" "shell" (jobj [ ("command", jstr "ls") ]));
  st := feed !st 2500 (ev_tool_progress "c2" [ ("pid", jint 42) ]);
  set_now 2600 101.0;
  let st', fin = Tui_live.finish_turn !st in
  st := st';
  opt_str_print "f1 finish" fin;
  p ("f1 " ^ state_desc !st);
  sess_print "f1" ses;
  (* f2 *)
  let st2 = ref (mk_state ses) in
  st2 := begin_turn !st2 3000 102.0;
  st2 := feed !st2 3100 (ev_text_delta "t1" "oops");
  st2 :=
    feed !st2 3200
      (ev_finish_full "error" "model exploded" "ERR_RAW" (j_usage_full ()));
  set_now 3300 103.0;
  let st', fin = Tui_live.finish_turn !st2 in
  st2 := st';
  opt_str_print "f2 finish" fin;
  p ("f2 " ^ state_desc !st2);
  sess_print "f2" ses;
  (* f3 *)
  let st3 = ref (mk_state ses) in
  st3 := begin_turn !st3 4000 104.0;
  st3 := feed !st3 4100 (ev_finish "error");
  set_now 4200 105.0;
  let st', fin = Tui_live.finish_turn !st3 in
  st3 := st';
  opt_str_print "f3 finish" fin;
  p ("f3 " ^ state_desc !st3);
  sess_print "f3" ses;
  (* f4 *)
  let reasons = [ "length"; "tool-calls"; "content-filter"; "weird-reason" ] in
  List.iteri
    (fun ri reason ->
      let stx = ref (mk_state ses) in
      stx := begin_turn !stx (5000 + ri * 100) 106.0;
      stx := feed !stx (5100 + ri * 100) (ev_text_delta "t1" reason);
      stx := feed !stx (5200 + ri * 100) (ev_finish reason);
      set_now (5300 + ri * 100) 107.0;
      let _, fin = Tui_live.finish_turn !stx in
      opt_str_print ("f4." ^ string_of_int ri) fin)
    reasons;
  sess_print "f4" ses;
  (* f5 *)
  let st5 = ref (mk_state ses) in
  st5 := begin_turn !st5 6000 108.0;
  st5 :=
    feed !st5 6100
      (ev_tool_call "c1" "read" (jobj [ ("path", jstr "/a.txt") ]));
  let res1 =
    jobj [ ("output", jstr "file body"); ("lines", jint 3) ]
  in
  st5 :=
    feed !st5 6200
      (ev_tool_result_meta "c1" "read" res1 [ ("truncated", jbool false) ]);
  st5 :=
    feed !st5 6300
      (ev_tool_call "c2" "shell" (jobj [ ("command", jstr "false") ]));
  let res2 = jobj [ ("error", jstr "exit 1"); ("code", jint 1) ] in
  st5 := feed !st5 6400 (ev_tool_result "c2" "shell" res2);
  st5 := feed !st5 6500 (ev_step_finish 0 "tool-calls" (j_usage_cost ()));
  st5 := feed !st5 6600 (ev_text_delta "t2" "done");
  st5 := feed !st5 6700 (ev_finish "stop");
  set_now 6800 109.0;
  let _, fin = Tui_live.finish_turn !st5 in
  opt_str_print "f5 finish" fin;
  sess_print "f5" ses;
  (* f6 *)
  let st6 = ref (mk_state ses) in
  st6 := begin_turn !st6 7000 110.0;
  st6 := feed !st6 7100 (ev_compaction_enc "openai" "cmp1" "ENC==");
  st6 := feed !st6 7200 (ev_compaction_sum "anthropic" "summary text");
  st6 := feed !st6 7300 (ev_compaction_null "anthropic");
  st6 := feed !st6 7400 (ev_raw (jobj [ ("x", jint 1) ]));
  st6 := feed !st6 7500 (ev_tis_pe "c9" "webfetch" true);
  st6 := feed !st6 7600 (ev_tie_err "c9" "webfetch" "{bad json");
  st6 := feed !st6 7700 (ev_finish "stop");
  set_now 7800 111.0;
  let _, fin = Tui_live.finish_turn !st6 in
  opt_str_print "f6 finish" fin;
  sess_print "f6" ses

let sec_fail () =
  p "== fail";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let st = ref (mk_state ses) in
  set_now 2000 100.0;
  let st', r = Tui_live.fail_turn !st "boom" in
  st := st';
  opt_str_print "x0 fail" r;
  p ("x0 " ^ state_desc !st);
  sess_print "x0" ses;
  st := begin_turn !st 2100 101.0;
  st := feed !st 2200 (ev_tis "c1" "read");
  st :=
    feed !st 2300
      (ev_tool_call "c2" "shell" (jobj [ ("command", jstr "sleep 9") ]));
  st :=
    feed !st 2400
      (ev_tool_call "c3" "glob" (jobj [ ("pattern", jstr "*.ml") ]));
  st := feed !st 2500 (ev_tool_result "c3" "glob" (jstr "a.ml"));
  set_now 2600 102.0;
  let st', r = Tui_live.fail_turn !st "net down" in
  st := st';
  opt_str_print "x1 fail" r;
  p ("x1 " ^ state_desc !st);
  sess_print "x1" ses;
  Tui_live.set_structured_error
    (Some
       {
         Message.type_ = "provider.quota";
         message = "quota hit";
         status = Some 429;
         retryAfterMs = Some 60000;
       });
  st := begin_turn !st 3000 103.0;
  st := feed !st 3100 (ev_text_delta "t1" "hi");
  set_now 3200 104.0;
  let st', r = Tui_live.fail_turn !st "quota hit" in
  st := st';
  opt_str_print "x2 fail" r;
  sess_print "x2" ses;
  Tui_live.set_structured_error
    (Some
       {
         Message.type_ = "provider.auth";
         message = "other";
         status = Some 401;
         retryAfterMs = None;
       });
  st := begin_turn !st 4000 105.0;
  set_now 4100 106.0;
  let st', r = Tui_live.fail_turn !st "different" in
  st := st';
  opt_str_print "x3 fail" r;
  sess_print "x3" ses;
  st := begin_turn !st 5000 107.0;
  set_now 5100 108.0;
  let st', r = Tui_live.fail_turn !st "other" in
  st := st';
  opt_str_print "x4 fail" r;
  sess_print "x4" ses;
  Tui_live.set_structured_error
    (Some
       {
         Message.type_ = "provider.internal";
         message = "srv";
         status = Some 500;
         retryAfterMs = Some 5;
       });
  Tui_live.set_structured_error None;
  st := begin_turn !st 6000 109.0;
  set_now 6100 110.0;
  let st', r = Tui_live.fail_turn !st "srv" in
  st := st';
  opt_str_print "x5 fail" r;
  sess_print "x5" ses;
  st := begin_turn !st 7000 111.0;
  set_now 7100 112.0;
  let st', r = Tui_live.fail_turn !st "429 FreeUsageLimitError: slow down" in
  st := st';
  opt_str_print "x6 fail" r;
  sess_print "x6" ses;
  st := begin_turn !st 8000 113.0;
  set_now 8100 114.0;
  let st', r = Tui_live.fail_turn !st "Free usage limit reached for today" in
  st := st';
  opt_str_print "x7 fail" r;
  sess_print "x7" ses;
  Tui_live.set_structured_error
    (Some
       {
         Message.type_ = "provider.transport";
         message = "parked";
         status = None;
         retryAfterMs = None;
       });
  let st', r = Tui_live.fail_turn !st "parked" in
  st := st';
  opt_str_print "x8 fail" r;
  st := begin_turn !st 9000 115.0;
  set_now 9100 116.0;
  let st', r = Tui_live.fail_turn !st "parked" in
  st := st';
  opt_str_print "x9 fail" r;
  sess_print "x9" ses

let sec_interrupt () =
  p "== interrupt";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let st = ref (mk_state ses) in
  set_now 2000 100.0;
  st := Tui_live.interrupt_turn !st;
  p ("i0 " ^ state_desc !st);
  sess_print "i0" ses;
  st := begin_turn !st 2100 101.0;
  st := feed !st 2200 (ev_text_delta "t1" "work");
  st := feed !st 2300 (ev_tis "c1" "edit");
  st := Tui_live.request_permission !st (h_req "per1" "edit");
  p ("i1 await=" ^ b01 (Tui_live.awaiting_permission !st));
  set_now 2400 102.0;
  st := Tui_live.interrupt_turn !st;
  p ("i1 " ^ state_desc !st);
  p ("i1 " ^ perm_desc !st);
  sess_print "i1" ses

let sec_settle_target () =
  p "== settle-target";
  reset_seam ();
  let ses_a = mk_session "sesA" None in
  let ses_b = mk_session_ws "sesB" (Some "sesA") "ws9" in
  let st = ref (mk_state ses_a) in
  st := begin_turn !st 2000 100.0;
  st := feed !st 2100 (ev_text_delta "t1" "for A");
  st :=
    {
      !st with
      app =
        {
          !st.app with
          tui =
            {
              !st.app.tui with
              Tui.session = ses_b;
              agent = "plan";
              model = "m2";
              provider = "p2";
              variant = Some "v2";
            };
        };
    };
  live_print "s1" !st;
  st := feed !st 2200 (ev_finish "stop");
  set_now 2300 101.0;
  let st', fin = Tui_live.finish_turn !st in
  st := st';
  opt_str_print "s1 finish" fin;
  p ("s1 " ^ state_desc !st);
  sess_print "s1A" ses_a;
  sess_print "s1B" ses_b;
  st := begin_turn !st 3000 102.0;
  st := feed !st 3100 (ev_text_delta "t1" "for B");
  st := feed !st 3200 (ev_finish "stop");
  set_now 3300 103.0;
  let st', fin = Tui_live.finish_turn !st in
  st := st';
  opt_str_print "s2 finish" fin;
  sess_print "s2A" ses_a;
  sess_print "s2B" ses_b;
  Seam.now_ms_ref := 4242L;
  ignore
    (Session.add_message ses_a
       (Message.user ~id:"msg_gen2" ~time_created:9999L "replaced"));
  sess_print "s3A" ses_a

let pres_case tag req =
  p (tag ^ " " ^ pres_desc (Tui_live.permission_presentation req))

let sec_presentation_a () =
  p "== presentation";
  reset_seam ();
  pres_case "p01"
    (h_req_full "r1" "edit" [ "/res" ] None [] None
       (Some
          (jobj
             [
               ("path", jstr "/p1");
               ("filePath", jstr "/p2");
               ("filepath", jstr "/p3");
             ]))
       None);
  pres_case "p02"
    (h_req_full "r2" "edit" [ "/res" ] None [] None
       (Some (jobj [ ("filePath", jstr "/p2"); ("filepath", jstr "/p3") ]))
       None);
  pres_case "p03"
    (h_req_full "r3" "edit" [ "/res" ] None [] None
       (Some (jobj [ ("filepath", jstr "/p3") ]))
       None);
  pres_case "p04"
    (h_req_full "r4" "edit" [ "/res" ] None [] None None None);
  pres_case "p05" (h_req "r5" "edit");
  pres_case "p06"
    (h_req_full "r6" "edit" [ "/res" ] None [] None
       (Some (jobj [ ("path", jint 7) ]))
       None);
  pres_case "p07"
    (h_req_full "r7" "edit" [] None [] None
       (Some (jobj [ ("path", jstr "/first"); ("path", jstr "/second") ]))
       None);
  pres_case "p08"
    (h_req_full "r8" "read" [ "/f.txt" ] None [] None None None);
  pres_case "p09" (h_req "r9" "read");
  pres_case "p10"
    (h_req_full "r10" "list" [] None [] None
       (Some (jobj [ ("path", jstr "/dir") ]))
       None);
  pres_case "p11"
    (h_req_full "r11" "glob" [ "*.ml" ] None [] None
       (Some (jobj [ ("pattern", jstr "src/**") ]))
       None);
  pres_case "p12"
    (h_req_full "r12" "grep" [ "needle" ] None [] None None None)

let sec_presentation_b () =
  reset_seam ();
  pres_case "p13" (h_req "r13" "grep");
  pres_case "p14"
    (h_req_full "r14" "bash" [] None [] None
       (Some (jobj [ ("command", jstr "ls -la") ]))
       None);
  pres_case "p15"
    (h_req_full "r15" "shell" [ "git status"; "git diff" ] None [] None
       (Some (jobj [ ("command", jstr "") ]))
       None);
  pres_case "p16" (h_req "r16" "shell");
  pres_case "p17"
    (h_req_full "r17" "task" [] None [] None
       (Some
          (jobj
             [
               ("agent", jstr "explore");
               ("description", jstr "find files");
             ]))
       None);
  pres_case "p18"
    (h_req_full "r18" "subagent" [] None [] None
       (Some (jobj [ ("subagent_type", jstr "plan") ]))
       None);
  pres_case "p19" (h_req "r19" "task");
  pres_case "p20"
    (h_req_full "r20" "webfetch" [] None
       [ ("url", "https://meta.example") ]
       None
       (Some (jobj [ ("url", jstr "https://field.example") ]))
       None);
  pres_case "p21"
    (h_req_full "r21" "webfetch" [] None
       [ ("url", "https://meta.example") ]
       None None None);
  pres_case "p22"
    (h_req_full "r22" "webfetch" [] None []
       (Some [ ("url", jstr "https://json.example") ])
       None None)

let sec_presentation_c () =
  reset_seam ();
  pres_case "p23"
    (h_req_full "r23" "webfetch" [] None []
       (Some [ ("url", jint 9) ])
       None None);
  pres_case "p24" (h_req "r24" "webfetch");
  pres_case "p25"
    (h_req_full "r25" "websearch" [] None
       [ ("query", "ocaml"); ("provider", "exa") ]
       None None None);
  pres_case "p26"
    (h_req_full "r26" "websearch" [] None [ ("provider", "exa") ] None None
       None);
  pres_case "p27" (h_req "r27" "websearch");
  pres_case "p28"
    (h_req_full "r28" "lsp" [] None [] None
       (Some
          (jobj [ ("operation", jstr "hover"); ("path", jstr "/x.ml") ]))
       None);
  pres_case "p29"
    (h_req_full "r29" "lsp" [] None [] None
       (Some (jobj [ ("path", jstr "/x.ml") ]))
       None);
  pres_case "p30" (h_req "r30" "lsp");
  pres_case "p31"
    (h_req_full "r31" "external_directory" [ "/ext/*"; "/ext/sub/*" ] None
       [ ("parentDir", "/ext/*") ]
       None None None);
  pres_case "p32"
    (h_req_full "r32" "external_directory" [ "/a/b/" ] None
       [ ("filepath", "/a/b//*") ]
       None None None);
  pres_case "p33"
    (h_req_full "r33" "external_directory" [ "/*" ] None [] None None None);
  pres_case "p34"
    (h_req_full "r34" "external_directory" [ "C:\\ext\\*" ] None [] None None
       None);
  pres_case "p35"
    (h_req_full "r35" "external_directory" [ "/plain/dir" ] None [] None None
       None);
  pres_case "p36" (h_req "r36" "external_directory");
  pres_case "p37"
    (h_req_full "r37" "artifact_publish" [] None
       [
         ("title", "Report");
         ("destination", "web");
         ("visibility", "public");
       ]
       None None None);
  pres_case "p38" (h_req "r38" "artifact_publish");
  pres_case "p39" (h_req "r39" "doom_loop");
  pres_case "p40" (h_req "r40" "apply_patch");
  pres_case "p41" (h_req "r41" "mystery_tool");
  pres_case "p42"
    (h_req_full "r42" "read" [ "/res" ] None [] None (Some (jstr "nope")) None);
  pres_case "p43"
    (h_req_full "r43" "webfetch" [] None
       [ ("url", "https://meta.example") ]
       (Some [ ("url", jstr "https://json.example") ])
       None None)

let opts_desc opts =
  "[" ^ String.concat "," (List.map string_of_int (List.map option_code opts)) ^ "]"

let sec_options () =
  p "== options";
  reset_seam ();
  let r_none = h_req "r1" "edit" in
  let r_empty =
    h_req_full "r2" "edit" [] (Some []) [] None None None
  in
  let r_save =
    h_req_full "r3" "edit" [] (Some [ "/a/*" ]) [] None None None
  in
  p ("o1 of_none=" ^ opts_desc (Tui_live.permission_options_of r_none));
  p ("o1 of_empty=" ^ opts_desc (Tui_live.permission_options_of r_empty));
  p ("o1 of_save=" ^ opts_desc (Tui_live.permission_options_of r_save));
  let f0 = Mini_service.permission_create r_save in
  p ("o2 create_save ca=" ^ b01 f0.can_always);
  let f0b = Mini_service.permission_create r_empty in
  p ("o2 create_empty ca=" ^ b01 f0b.can_always);
  let f0c = Mini_service.permission_create r_none in
  p ("o2 create_none ca=" ^ b01 f0c.can_always);
  let f1 = { f0 with stage = Mini_service.Always } in
  p ("o3 for_always=" ^ opts_desc (Tui_live.permission_options_for f1 r_save));
  let f2 = { f0 with stage = Mini_service.Reject_stage } in
  p ("o3 for_reject=" ^ opts_desc (Tui_live.permission_options_for f2 r_save));
  p ("o3 for_perm=" ^ opts_desc (Tui_live.permission_options_for f0 r_none));
  List.iteri
    (fun li option ->
      p
        ("o4 label" ^ string_of_int li ^ "="
        ^ quote (Mini_service.permission_label option)))
    [
      Mini_service.Once;
      Mini_service.Always_option;
      Mini_service.Reject_option;
      Mini_service.Confirm;
      Mini_service.Cancel;
    ];
  p
    ("o5 star="
    ^ csv_q (Mini_service.permission_always_lines ~action:"edit" ~save:[ "*" ]));
  p
    ("o5 empty="
    ^ csv_q (Mini_service.permission_always_lines ~action:"edit" ~save:[]));
  p
    ("o5 two="
    ^ csv_q
        (Mini_service.permission_always_lines ~action:"shell"
           ~save:[ "git *"; "ls" ]));
  let rep_cases =
    [
      None;
      Some "";
      Some "   ";
      Some "  hi there  ";
      Some "\t\nx\r\n";
      Some "\012 y \012";
    ]
  in
  List.iteri
    (fun ci msg ->
      let rep = Mini_service.make_reply f0 Permission.Reject msg in
      p
        ("o6." ^ string_of_int ci ^ " ses=" ^ rep.session_id ^ " req="
       ^ rep.request_id ^ " dec="
        ^ Permission.reply_to_string rep.decision
        ^ " msg=" ^ opt_q rep.message))
    rep_cases

let diff_case tag req =
  match Tui_live.permission_edit_diff req with
  | Some d -> p (tag ^ " DIFF " ^ quote d)
  | None -> p (tag ^ " DIFF none")

let sec_edit_diff () =
  p "== edit-diff";
  reset_seam ();
  let f_patch =
    jarr [ jobj [ ("patch", jstr "PATCH"); ("diff", jstr "DIFF") ] ]
  in
  diff_case "d01"
    (h_req_full "r1" "edit" [] None [] None
       (Some (jobj [ ("patchText", jstr "PT") ]))
       (Some f_patch));
  let f_diff = jarr [ jobj [ ("diff", jstr "DIFF") ] ] in
  diff_case "d02"
    (h_req_full "r2" "edit" [] None [] None None (Some f_diff));
  let f_empty_patch =
    jarr [ jobj [ ("patch", jstr ""); ("diff", jstr "DIFF") ] ]
  in
  diff_case "d03"
    (h_req_full "r3" "edit" [] None [] None None (Some f_empty_patch));
  let f_both_empty =
    jarr [ jobj [ ("patch", jstr ""); ("diff", jstr "") ] ]
  in
  diff_case "d04"
    (h_req_full "r4" "edit" [] None [] None
       (Some (jobj [ ("patchText", jstr "PT") ]))
       (Some f_both_empty));
  diff_case "d05"
    (h_req_full "r5" "edit" [] None [] None
       (Some (jobj [ ("patchText", jstr "PT") ]))
       (Some (jarr [])));
  diff_case "d06"
    (h_req_full "r6" "edit" [] None [] None
       (Some (jobj [ ("patchText", jstr "PT") ]))
       (Some (jobj [ ("patch", jstr "P") ])));
  diff_case "d07"
    (h_req_full "r7" "edit" [] None [] None
       (Some (jobj [ ("patchText", jstr "PT") ]))
       (Some (jarr [ jstr "x" ])));
  diff_case "d08"
    (h_req_full "r8" "edit" [] None [] None
       (Some (jobj [ ("patchText", jstr "") ]))
       None);
  diff_case "d09"
    (h_req_full "r9" "edit" [] None [] None
       (Some (jobj [ ("patchText", jint 3) ]))
       None);
  diff_case "d10" (h_req "r10" "edit");
  let f_two =
    jarr
      [
        jobj [ ("diff", jstr "FIRST") ];
        jobj [ ("patch", jstr "SECOND") ];
      ]
  in
  diff_case "d11"
    (h_req_full "r11" "edit" [] None [] None None (Some f_two));
  let f_nonstring =
    jarr [ jobj [ ("patch", jint 1); ("diff", jstr "DIFF") ] ]
  in
  diff_case "d12"
    (h_req_full "r12" "edit" [] None [] None None (Some f_nonstring))

let pl_case tag ses req stage selected message expanded width color_opt
    diff_view diff_wrap =
  let st = set_perm (perm_state ses req) stage selected message expanded in
  lines_print tag
    (Tui_live.permission_lines ?color:color_opt ~diff_view
       ~diff_wrap:
         (if diff_wrap = 1 then Tui_message.Wrap_none
          else Tui_message.Wrap_word)
       ~width st)

let edit_req id diff =
  let files = jarr [ jobj [ ("patch", jstr diff) ] ] in
  h_req_full id "edit" [ "/f.txt" ] None [] None
    (Some (jobj [ ("path", jstr "/f.txt") ]))
    (Some files)

let sec_perm_lines_a () =
  p "== perm-lines-a";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let read_req =
    h_req_full "r1" "read" [ "/some/file.txt" ] None [] None None None
  in
  pl_case "pl01" ses read_req 0 0 "" false 80 None "auto" 0;
  pl_case "pl02" ses read_req 0 0 "" false 40 (Some false) "auto" 0;
  let shell_req =
    h_req_full "r2" "shell" [] None [] None
      (Some
         (jobj
            [
              ( "command",
                jstr
                  "git commit -m 'a fairly long commit message that should \
                   wrap across the permission body width'" );
            ]))
      None
  in
  pl_case "pl03" ses shell_req 0 0 "" false 60 None "auto" 0;
  let bash_req =
    h_req_full "r3" "bash" [ "ls -la"; "pwd" ] None [] None None None
  in
  pl_case "pl04" ses bash_req 0 2 "" false 80 None "auto" 0;
  let diff_basic =
    "diff --git a/f b/f\nindex 123..456\n--- a/f\n+++ b/f\n@@ -1,3 +1,4 \
     @@\n ctx\n-old\n+new\n+added\n"
  in
  pl_case "pl05" ses (edit_req "r5" diff_basic) 0 0 "" false 80 None "unified" 0;
  pl_case "pl06" ses (edit_req "r6" diff_basic) 0 0 "" false 80 None "split" 0;
  pl_case "pl07" ses (edit_req "r7" diff_basic) 0 0 "" false 121 None "auto" 0;
  pl_case "pl08" ses (edit_req "r8" diff_basic) 0 0 "" false 120 None "auto" 0;
  let diff_hunks =
    "@@ -10,2 +20,2 @@\n-a\n+b\n@@ -30 +40 @@\n c\n@@-5,1+6,1@@\n-d\n+e\n"
  in
  pl_case "pl09" ses (edit_req "r9" diff_hunks) 0 0 "" false 80 None "unified" 0;
  let diff_bad = "@@ -x +y @@\n-a\n@@ -1,3 +1,4\n+b\n@@ --5,1 +-3,1 @@\n ctx\n" in
  pl_case "pl10" ses (edit_req "r10" diff_bad) 0 0 "" false 80 None "unified" 0;
  let diff_overflow =
    "@@ -99999999999999999999 +1 @@\n-a\n+b\n@@ -4611686018427387902 +1 \
     @@\n c\n@@ -4611686018427387904 +1 @@\n d\n"
  in
  pl_case "pl11" ses (edit_req "r11" diff_overflow) 0 0 "" false 80 None
    "unified" 0;
  let diff_big = "@@ -1000,1 +2000,1 @@\n-x\n+y\n" in
  pl_case "pl12" ses (edit_req "r12" diff_big) 0 0 "" false 100 None "split" 0;
  let diff_long =
    "@@ -1,2 +1,2 @@\n-removed line also quite long with several words \
     inside it for wrapping purposes here\n+this is a very long added line \
     with many words to wrap around the body width indeed yes\n"
  in
  pl_case "pl13" ses (edit_req "r13" diff_long) 0 0 "" false 60 None "unified" 0;
  pl_case "pl14" ses (edit_req "r14" diff_long) 0 0 "" false 60 None "unified" 1;
  let diff_many =
    "@@ -1,20 +1,20 @@\n l01\n l02\n l03\n l04\n l05\n l06\n l07\n l08\n \
     l09\n l10\n l11\n l12\n l13\n l14\n l15\n l16\n l17\n l18\n l19\n l20\n"
  in
  pl_case "pl15" ses (edit_req "r15" diff_many) 0 0 "" false 80 None "unified" 0;
  pl_case "pl16" ses (edit_req "r16" diff_many) 0 0 "" true 80 None "unified" 0;
  pl_case "pl17" ses (h_req "r17" "edit") 0 0 "" false 80 None "auto" 0;
  let diff_meta =
    "new file mode 100644\ndeleted file mode 100644\n--- a\n+++ b\n@@ -0,0 \
     +1 @@\n+only\n"
  in
  pl_case "pl18" ses (edit_req "r18" diff_meta) 0 0 "" false 80 None "unified" 0;
  let diff_cr = "@@ -1,1 +1,1 @@\r\n-old\r\n+new\r\n" in
  pl_case "pl19" ses (edit_req "r19" diff_cr) 0 0 "" false 80 None "unified" 0;
  let diff_ctx =
    "@@ -1,3 +1,3 @@\ncontext without space\n  indented context\n\ttab line\n"
  in
  pl_case "pl20" ses (edit_req "r20" diff_ctx) 0 0 "" false 80 None "unified" 0;
  let diff_empty = "@@ -1,3 +1,3 @@\n+\n-\n \n" in
  pl_case "pl21" ses (edit_req "r21" diff_empty) 0 0 "" false 80 None "unified" 0

let sec_perm_lines_b () =
  p "== perm-lines-b";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let diff_unicode =
    "@@ -1,2 +1,2 @@\n-emoji test line\n+你好世界这是一个长行需要换行处理继续更多文字\n"
  in
  pl_case "pl22" ses (edit_req "r22" diff_unicode) 0 0 "" false 50 None
    "unified" 0;
  let save_req =
    h_req_full "r23" "edit" [ "/a/x" ] (Some [ "/a/*"; "/b/*" ]) [] None
      (Some (jobj [ ("path", jstr "/a/x") ]))
      None
  in
  pl_case "pl23" ses save_req 0 1 "" false 80 None "auto" 0;
  let star_req =
    h_req_full "r24" "shell" [] (Some [ "*" ]) [] None None None
  in
  pl_case "pl24" ses star_req 1 3 "" false 80 None "auto" 0;
  pl_case "pl25" ses star_req 1 4 "" false 50 None "auto" 0;
  let read_req =
    h_req_full "r26" "read" [ "/f.txt" ] None [] None None None
  in
  pl_case "pl26" ses read_req 2 2 "no way" false 80 None "auto" 0;
  pl_case "pl27" ses read_req 2 2 "" false 80 None "auto" 0;
  pl_case "pl28" ses read_req 2 2
    "this is a very long rejection message that exceeds the width" false 40
    None "auto" 0;
  let ext_req =
    h_req_full "r29" "external_directory" [ "/ext/*"; "/ext/sub/*" ] None
      [ ("parentDir", "/ext/*") ]
      None None None
  in
  pl_case "pl29" ses ext_req 0 0 "" false 80 None "auto" 0;
  pl_case "pl30" ses (h_req "r30" "external_directory") 0 0 "" false 80 None
    "auto" 0;
  pl_case "pl31" ses read_req 0 0 "" false 9 None "auto" 0;
  let diff_basic =
    "diff --git a/f b/f\nindex 123..456\n--- a/f\n+++ b/f\n@@ -1,3 +1,4 \
     @@\n ctx\n-old\n+new\n+added\n"
  in
  pl_case "pl32" ses (edit_req "r32" diff_basic) 0 0 "" false 10 None "unified" 0;
  let many_res = List.init 12 (fun i -> "cmd" ^ string_of_int (i + 1)) in
  let many_req =
    h_req_full "r33" "shell" many_res None [] None None None
  in
  pl_case "pl33" ses many_req 0 0 "" false 80 None "auto" 0;
  pl_case "pl34" ses many_req 0 0 "" true 80 None "auto" 0;
  pl_case "pl35" ses (edit_req "r35" diff_basic) 0 0 "" false 80 (Some false)
    "unified" 0;
  pl_case "pl36" ses read_req 0 2 "" false 80 None "auto" 0;
  pl_case "pl37" ses (edit_req "r37" diff_basic) 0 0 "" false 121 None "weird" 0;
  let long_path_req =
    h_req_full "r38" "read"
      [ "/a/very/long/path/that/keeps/going/on/and/on/file.txt" ]
      None [] None None None
  in
  pl_case "pl38" ses long_path_req 0 0 "" false 30 None "auto" 0;
  let sub_req =
    h_req_full "r39" "task" [] None [] None
      (Some
         (jobj
            [
              ("agent", jstr "explore");
              ("description", jstr "search the codebase for the needle");
            ]))
      None
  in
  pl_case "pl39" ses sub_req 0 0 "" false 80 None "auto" 0;
  pl_case "pl40" ses (h_req "r40" "doom_loop") 0 0 "" false 80 None "auto" 0;
  let diff_uneven =
    "@@ -1,5 +1,5 @@\n-d1\n-d2\n-d3\n+a1\n ctx\n-d4\n+a2\n+a3\n+a4\n"
  in
  pl_case "pl41" ses (edit_req "r41" diff_uneven) 0 0 "" false 100 None "split" 0;
  let diff_splitwrap =
    "@@ -1,2 +1,2 @@\n-a deleted line with quite a few words in it to \
     wrap\n+an added line with quite a few words in it to wrap\n"
  in
  pl_case "pl42" ses (edit_req "r42" diff_splitwrap) 0 0 "" false 80 None
    "split" 0;
  let st_none = mk_state ses in
  lines_print "pl43"
    (Tui_live.permission_lines ~diff_view:"auto"
       ~diff_wrap:Tui_message.Wrap_word ~width:80 st_none);
  let tui_light =
    Tui.create ~model:"m1" ~provider:"p1" ~directory:"/work"
      ~theme:Tui_theme.opencode_light ses
  in
  let st_light =
    Tui_live.request_permission (Tui_live.create tui_light)
      (edit_req "r44" diff_basic)
  in
  lines_print "pl44"
    (Tui_live.permission_lines ~diff_view:"unified"
       ~diff_wrap:Tui_message.Wrap_word ~width:80 st_light)

let opt_code_s = function
  | Some o -> string_of_int (option_code o)
  | None -> "-"

let sec_option_at () =
  p "== option-at";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let req3 =
    h_req_full "r1" "edit" [] (Some [ "/a/*" ]) [] None None None
  in
  let st = ref (perm_state ses req3) in
  List.iter
    (fun x ->
      p
        ("oa3 x=" ^ string_of_int x ^ " -> "
        ^ opt_code_s (Tui_live.permission_option_at ~width:80 !st x)))
    [ -1; 0; 2; 3; 14; 15; 16; 29; 30; 31; 38; 39; 100 ];
  let st2 = perm_state ses (h_req "r2" "read") in
  List.iter
    (fun x ->
      p
        ("oa2 x=" ^ string_of_int x ^ " -> "
        ^ opt_code_s (Tui_live.permission_option_at ~width:80 st2 x)))
    [ 3; 14; 15; 16; 23; 24 ];
  st := set_perm !st 1 3 "" false;
  List.iter
    (fun x ->
      p
        ("oaA x=" ^ string_of_int x ^ " -> "
        ^ opt_code_s (Tui_live.permission_option_at ~width:80 !st x)))
    [ 3; 11; 12; 13; 20; 21 ];
  st := set_perm !st 2 2 "" false;
  p ("oaR -> " ^ opt_code_s (Tui_live.permission_option_at ~width:80 !st 5));
  let st_none = mk_state ses in
  p
    ("oaN -> "
    ^ opt_code_s (Tui_live.permission_option_at ~width:80 st_none 5));
  st := set_perm !st 2 2 "ab" false;
  st := Tui_live.permission_paste !st "x\ny\rz";
  p ("pa1 " ^ perm_desc !st);
  st := set_perm !st 0 0 "ab" false;
  st := Tui_live.permission_paste !st "zzz";
  p ("pa2 " ^ perm_desc !st);
  let st_none = Tui_live.permission_paste st_none "zzz" in
  p ("pa3 " ^ perm_desc st_none);
  st := Tui_live.permission_select !st Mini_service.Cancel;
  p ("pa4 " ^ perm_desc !st);
  let st_none = Tui_live.permission_select st_none Mini_service.Always_option in
  p ("pa5 " ^ perm_desc st_none)

let step tag st event =
  let st', a = Tui_live.step_permission st event in
  p (tag ^ " " ^ action_desc a ^ " | " ^ perm_desc st');
  st'

let sec_step_permission_a () =
  p "== step-permission-a";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let req =
    h_req_full "r1" "edit" [] (Some [ "/a/*" ]) [] None None None
  in
  let st = ref (perm_state ses req) in
  st := step "sp01" !st (k_arrow 1);
  st := step "sp02" !st (k_arrow 1);
  st := step "sp03" !st (k_arrow 1);
  st := step "sp04" !st (k_arrow 0);
  st := step "sp05" !st (k_ascii 104 m0);
  st := step "sp06" !st (k_ascii 108 m0);
  st := step "sp07" !st (k_tab m0);
  st := step "sp08" !st (k_tab m_shift);
  st := step "sp09" !st (k_uchar 104 m0);
  st := step "sp10" !st (k_ascii 72 m_shift);
  st := step "sp11" !st (k_arrow 2);
  st := step "sp12" !st k_other;
  st := set_perm !st 0 0 "" false;
  st := step "sp13" !st k_ret;
  let st2 = ref (set_perm (perm_state ses req) 0 1 "" false) in
  st2 := step "sp14" !st2 k_ret;
  let st3 = ref (set_perm (perm_state ses req) 0 2 "" false) in
  st3 := step "sp15" !st3 k_ret;
  let st4 = ref (set_perm (perm_state ses req) 0 3 "" false) in
  st4 := step "sp16" !st4 k_ret;
  st4 := set_perm !st4 0 4 "" false;
  st4 := step "sp17" !st4 (k_arrow 1);
  st4 := set_perm !st4 0 4 "" false;
  st4 := step "sp18" !st4 (k_arrow 0);
  let st5 = ref (set_perm (perm_state ses req) 1 3 "" false) in
  st5 := step "sp19" !st5 (k_arrow 1);
  st5 := step "sp20" !st5 k_ret;
  st5 := set_perm !st5 1 3 "" false;
  st5 := step "sp21" !st5 k_ret;
  let st6 = ref (perm_state ses req) in
  st6 := step "sp22" !st6 (k_ascii 102 m_ctrl);
  st6 := step "sp23" !st6 (k_ascii 99 m_ctrl);
  st6 := step "sp24" !st6 (k_ascii 99 m_ctrl);
  let st7 = ref (set_perm (perm_state ses req) 0 0 "" true) in
  st7 := step "sp25" !st7 k_esc;
  st7 := set_perm !st7 1 3 "" false;
  st7 := step "sp26" !st7 (k_esc_mods m_shift);
  st7 := set_perm !st7 0 0 "" false;
  st7 := step "sp27" !st7 k_esc;
  let st8 = ref (set_perm (perm_state ses req) 1 4 "" false) in
  st8 := step "sp28" !st8 (k_ascii 100 m_ctrl);
  let st9 = ref (perm_state ses req) in
  st9 := step "sp29" !st9 (k_ascii 67 m_ctrl_shift);
  let st_none = mk_state ses in
  ignore (step "sp30" st_none k_ret);
  let st10 = ref (perm_state ses (h_req "r2" "read")) in
  st10 := step "sp31" !st10 (k_arrow 1);
  st10 := step "sp32" !st10 (k_arrow 1);
  st10 := step "sp33" !st10 (k_arrow 0)

let sec_step_permission_b () =
  p "== step-permission-b";
  reset_seam ();
  let _ses = mk_session "ses1" None in
  let child = mk_session "sesC" (Some "ses1") in
  let req =
    h_req_full "r1" "edit" [] (Some [ "/a/*" ]) [] None None None
  in
  let st = ref (set_perm (perm_state child req) 0 2 "" false) in
  st := step "sq01" !st k_ret;
  st := step "sq02" !st (k_ascii 104 m0);
  st := step "sq03" !st (k_ascii 105 m0);
  st := step "sq04" !st (k_uchar 233 m0);
  st := step "sq05" !st k_bs;
  st := step "sq06" !st k_bs;
  st := step "sq07" !st (k_arrow 1);
  st := step "sq08" !st k_enter;
  st := step "sq09" !st (k_ascii 102 m_ctrl);
  st := step "sq10" !st k_ret;
  let st2 =
    ref (set_perm (perm_state child req) 2 2 "  do it differently  " false)
  in
  st2 := step "sq11" !st2 k_ret;
  let st3 = ref (set_perm (perm_state child req) 2 2 "   " false) in
  st3 := step "sq12" !st3 k_ret;
  let st4 = ref (set_perm (perm_state child req) 2 2 "draft" false) in
  st4 := step "sq13" !st4 (k_ascii 99 m_ctrl);
  st4 := step "sq14" !st4 (k_ascii 100 m_ctrl);
  let st5 = ref (set_perm (perm_state child req) 2 2 "draft" false) in
  st5 := step "sq15" !st5 (k_esc_mods m_meta);
  let st6 = ref (perm_state child req) in
  st6 := set_perm !st6 2 2 "e\u{301}" false;
  st6 := step "sq16" !st6 k_bs;
  st6 := set_perm !st6 2 2 "\u{1f468}\u{200d}\u{1f469}\u{200d}\u{1f467}" false;
  st6 := step "sq17" !st6 k_bs;
  st6 := set_perm !st6 2 2 ("x" ^ "\u{1f1fa}\u{1f1f8}") false;
  st6 := step "sq18" !st6 k_bs;
  st6 := step "sq19" !st6 k_bs;
  st6 := step "sq20" !st6 k_bs;
  st6 := step "sq21" !st6 k_bs;
  let st7 = ref (perm_state child req) in
  st7 := step "sq22" !st7 (k_ascii 99 m_ctrl);
  let st8 = ref (perm_state child req) in
  st8 := step "sq23" !st8 k_esc;
  let st9 = ref (set_perm (perm_state child req) 2 2 "msg" false) in
  st9 := step "sq24" !st9 (k_ascii 77 m0);
  st9 := step "sq25" !st9 (k_ascii 109 m_ctrl)

let app_entry0 : Seam.app_entry =
  {
    action_kind = 0;
    text = "";
    set_input = false;
    input = "";
    set_mode = -1;
    dialog_kind = 0;
    dialog_id = "";
    dialog_lines = [];
    leader = -1;
  }

let script_push kind text =
  Seam.app_script :=
    !Seam.app_script @ [ { app_entry0 with action_kind = kind; text } ]

let term tag st event now =
  let st', a = Tui_live.step_term_event ~now st event in
  p (tag ^ " " ^ action_desc a ^ " | " ^ state_desc st');
  st'

let ev_resize w h : Seam.term_event = `Resize (w, h)
let ev_mouse x y : Seam.term_event = `Mouse (`Press 0, (x, y), [])
let ev_hover x y : Seam.term_event = `Hover (x, y)
let ev_paste_start : Seam.term_event = `Paste `Start
let ev_paste_end : Seam.term_event = `Paste `End
let ev_end : Seam.term_event = `End

let sec_step_term_a () =
  p "== step-term-a";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let st = ref (mk_state ses) in
  st := term "st01" !st k_esc 100.0;
  script_push 2 "hello";
  set_now 2000 100.0;
  st := term "st02" !st k_enter 100.0;
  script_push 2 "again";
  st := term "st03" !st k_enter 100.5;
  st := term "st04" !st k_esc 101.0;
  st := term "st05" !st k_esc 105.5;
  let st2 = ref (begin_turn (mk_state ses) 2000 100.0) in
  st2 := term "st06" !st2 k_esc 101.0;
  st2 := term "st07" !st2 k_esc 106.0;
  let st3 = ref (begin_turn (mk_state ses) 2000 100.0) in
  st3 := term "st08" !st3 k_esc 101.0;
  st3 := term "st09" !st3 k_esc 106.5;
  st3 := term "st10" !st3 k_esc 107.0;
  let st4 = ref (begin_turn (mk_state ses) 2000 100.0) in
  st4 := term "st11" !st4 (k_esc_mods m_shift) 101.0;
  let st5 = ref (mk_state ses) in
  script_push 3 "theme";
  st5 := term "st12" !st5 k_other 100.0;
  script_push 1 "";
  st5 := term "st13" !st5 k_other 100.0;
  let st6 = ref (mk_state ses) in
  st6 := term "st14" !st6 (ev_resize 0 0) 100.0;
  st6 := term "st15" !st6 (ev_resize 120 40) 100.0;
  st6 := term "st16" !st6 (ev_mouse 5 7) 100.0;
  st6 := term "st17" !st6 (ev_hover 1 2) 100.0;
  st6 := term "st18" !st6 ev_paste_start 100.0;
  st6 := term "st19" !st6 ev_paste_end 100.0;
  st6 := term "st20" !st6 ev_end 100.0

let sec_step_term_b () =
  p "== step-term-b";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let req =
    h_req_full "r1" "edit" [] (Some [ "/a/*" ]) [] None None None
  in
  let st = ref (perm_state ses req) in
  st := term "st21" !st (k_arrow 1) 100.0;
  st := term "st22" !st (ev_resize 90 30) 100.0;
  st := term "st23" !st (ev_mouse 1 1) 100.0;
  st := term "st24" !st ev_end 100.0;
  st := term "st25" !st ev_paste_start 100.0;
  st := begin_turn !st 2000 100.0;
  st := term "st26" !st k_esc 101.0;
  let st2 = ref (mk_state ses) in
  Seam.app_script :=
    !Seam.app_script
    @ [
        {
          app_entry0 with
          set_input = true;
          input = "typed";
          set_mode = 1;
          dialog_kind = 2;
          dialog_id = "dlg1";
          dialog_lines = [ "line1"; "line2" ];
          leader = 2;
        };
      ];
  st2 := term "st27" !st2 (k_ascii 97 m0) 100.0;
  Seam.app_script :=
    !Seam.app_script
    @ [ { app_entry0 with set_mode = 0; dialog_kind = 1; leader = 0 } ];
  st2 := term "st28" !st2 (k_ascii 98 m0) 100.0;
  st2 := term "st29" !st2 (k_ascii 99 m0) 100.0;
  let st3 = ref (mk_state ses) in
  st3 := Tui_live.tick ~now:100.0 !st3;
  p ("tk01 " ^ state_desc !st3);
  st3 := begin_turn !st3 2000 100.0;
  st3 := Tui_live.tick ~now:100.5 !st3;
  p ("tk02 " ^ state_desc !st3);
  st3 := Tui_live.tick ~now:101.0 !st3;
  p ("tk03 " ^ state_desc !st3);
  st3 := term "tk04" !st3 k_esc 102.0;
  st3 := Tui_live.tick ~now:107.0 !st3;
  p ("tk05 " ^ state_desc !st3);
  st3 := Tui_live.tick ~now:107.5 !st3;
  p ("tk06 " ^ state_desc !st3);
  let st4 =
    ref { (mk_state ses) with interrupt_armed_at = Some 100.0 }
  in
  st4 := Tui_live.tick ~now:200.0 !st4;
  p ("tk07 " ^ state_desc !st4)

let hist_state ses =
  set_now 1000 100.0;
  Session.add_user ses "first question";
  let content =
    [
      c_rsn "thinking hard" (Some 1100L) (Some 1200L);
      c_text "answer one";
      c_tool_done "t1" "read"
        [ ("path", jstr "/x") ]
        [ tc_text "file body" ]
        (Some [ ("lines", jint 3) ])
        1300 1350 1400;
    ]
  in
  Seam.now_ms_ref := 1500L;
  ignore
    (Session.add_message ses (h_asst "build" h_model content 1500));
  set_now 1600 100.0;
  Session.add_user ses "second question";
  mk_state ses

let dv_of_code = function
  | Some 1 -> Some Tui_message.Unified
  | Some 2 -> Some Tui_message.Split
  | Some _ -> Some Tui_message.Auto
  | None -> None

let dw_of_code = function
  | Some 1 -> Some Tui_message.Wrap_none
  | Some _ -> Some Tui_message.Wrap_word
  | None -> None

let sec_transcript () =
  p "== transcript";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let st_home = mk_state ses in
  lines_print "tr01"
    (Tui_live.transcript_lines ~width:80 ~height:24 st_home);
  lines_print "tr02"
    (Tui_live.transcript_lines ~width:80 ~height:6 st_home);
  lines_print "tr03"
    (Tui_live.transcript_lines ~width:80 ~height:3 st_home);
  p
    ("tr04 total="
    ^ string_of_int (Tui_live.transcript_total ~width:80 ~height:24 st_home));
  let st = hist_state ses in
  lines_print "tr05" (Tui_live.transcript_lines ~width:80 ~height:24 st);
  p
    ("tr06 total="
    ^ string_of_int (Tui_live.transcript_total ~width:80 ~height:24 st));
  let tui2 =
    Tui.create ~model:"m1" ~provider:"p1" ~model_label:"GPT-5"
      ~directory:"/work" ~thinking_show:true ~session_grouping_auto:false
      ~session_verbosity:"medium" ~session_markdown_source:true
      ~tps_show:false ses
  in
  let st2 = Tui_live.create tui2 in
  lines_print "tr07"
    (Tui_live.transcript_lines
       ?diff_view:(dv_of_code (Some 2))
       ?diff_wrap:(dw_of_code (Some 1))
       ~width:80 ~height:24 st2);
  let tui3 =
    Tui.create ~model:"m1" ~provider:"p1" ~directory:"/work"
      ~session_verbosity:"high" ses
  in
  let st3 = Tui_live.create tui3 in
  lines_print "tr08"
    (Tui_live.transcript_lines ~color:false
       ?diff_view:(dv_of_code (Some 1))
       ?diff_wrap:(dw_of_code (Some 0))
       ~width:80 ~height:24 st3);
  let tui4 =
    Tui.create ~model:"m1" ~provider:"p1" ~directory:"/work"
      ~session_verbosity:"weird" ses
  in
  let st4 = Tui_live.create tui4 in
  lines_print "tr09"
    (Tui_live.transcript_lines
       ?diff_view:(dv_of_code (Some 0))
       ~width:80 ~height:24 st4);
  let st5 =
    { (mk_state ses) with expanded_reasoning_groups = [ "g1"; "g2" ] }
  in
  lines_print "tr10" (Tui_live.transcript_lines ~width:80 ~height:24 st5);
  let st6 = ref (begin_turn (mk_state ses) 2000 100.0) in
  st6 := feed !st6 2100 (ev_text_start "x1");
  st6 := feed !st6 2200 (ev_text_delta "x1" "streaming answer");
  st6 := { !st6 with frame = 7 };
  lines_print "tr11" (Tui_live.transcript_lines ~width:80 ~height:24 !st6);
  p
    ("tr12 total="
    ^ string_of_int (Tui_live.transcript_total ~width:80 ~height:24 !st6));
  lines_print "tr13" (Tui_live.transcript_lines ~width:80 ~height:5 st);
  lines_print "tr14" (Tui_live.transcript_lines ~width:1 ~height:24 st);
  lines_print "tr15" (Tui_live.transcript_lines ~width:0 ~height:24 st)

let sec_body_window () =
  p "== body-window";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let st = hist_state ses in
  lines_print "bw01"
    (Tui_live.transcript_body_window ~width:80 ~height:10 ~offset:None st);
  lines_print "bw02"
    (Tui_live.transcript_body_window ~width:80 ~height:10 ~offset:(Some 0) st);
  lines_print "bw03"
    (Tui_live.transcript_body_window ~width:80 ~height:10 ~offset:(Some 3) st);
  lines_print "bw04"
    (Tui_live.transcript_body_window ~width:80 ~height:10 ~offset:(Some 999)
       st);
  lines_print "bw05"
    (Tui_live.transcript_body_window ~width:80 ~height:0 ~offset:None st);
  lines_print "bw06"
    (Tui_live.transcript_body_window ~width:80 ~height:100 ~offset:None st);
  let pending2 = [ "PENDING-1"; "PENDING-2" ] in
  lines_print "bw07"
    (Tui_live.transcript_body_window ~pending_lines:pending2 ~width:80
       ~height:10 ~offset:None st);
  lines_print "bw08"
    (Tui_live.transcript_body_window ~copied_id:"msg_gen2"
       ~pending_lines:pending2 ~width:80 ~height:10 ~offset:(Some 0) st);
  let st6 = ref (begin_turn (mk_state ses) 2000 100.0) in
  st6 := feed !st6 2100 (ev_text_start "x1");
  st6 := feed !st6 2200 (ev_text_delta "x1" "live text");
  st6 := { !st6 with frame = 7 };
  lines_print "bw09"
    (Tui_live.transcript_body_window ~width:80 ~height:10 ~offset:None !st6);
  lines_print "bw10"
    (Tui_live.transcript_body_window ~pending_lines:pending2 ~width:80
       ~height:3 ~offset:(Some 2) !st6);
  let ses2 = mk_session "ses2" None in
  let st_home = mk_state ses2 in
  lines_print "bw11"
    (Tui_live.transcript_body_window ~width:80 ~height:10 ~offset:None st_home)

let sec_render_a () =
  p "== render-a";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let st = hist_state ses in
  lines_print "rn01" (Tui_live.render_lines ~width:80 ~height:24 st);
  lines_print "rn02" (Tui_live.render_lines ~color:false ~width:80 ~height:24 st);
  lines_print "rn03" (Tui_live.render_lines ~width:40 ~height:10 st);
  let ses2 = mk_session "ses2" None in
  let st_home = mk_state ses2 in
  lines_print "rn04" (Tui_live.render_lines ~width:80 ~height:24 st_home);
  let st_dlg =
    {
      (mk_state ses) with
      app =
        {
          (mk_state ses).app with
          dialog =
            Some
              {
                Tui_dialog.id = "dlg1";
                lines = [ "dialog line one"; "dialog line two" ];
              };
        };
    }
  in
  lines_print "rn05" (Tui_live.render_lines ~width:80 ~height:24 st_dlg);
  lines_print "rn06" (Tui_live.render_lines ~width:30 ~height:2 st_dlg);
  let st_perm =
    perm_state ses
      (h_req_full "r1" "read" [ "/f.txt" ] None [] None None None)
  in
  lines_print "rn07" (Tui_live.render_lines ~width:80 ~height:24 st_perm);
  List.iter
    (fun frame ->
      let st_r = { (begin_turn (mk_state ses) 2000 100.0) with frame } in
      lines_print
        ("rnF" ^ string_of_int frame)
        (Tui_live.render_lines ~width:80 ~height:24 st_r))
    [ 0; 1; 7; 8; 16; 17; 23; 24; 30; 53; 54; 55; -1 ];
  let st_armed =
    {
      (begin_turn (mk_state ses) 2000 100.0) with
      interrupt_armed_at = Some 101.0;
    }
  in
  lines_print "rn08" (Tui_live.render_lines ~width:80 ~height:24 st_armed);
  lines_print "rn09"
    (Tui_live.render_lines ~color:false ~width:80 ~height:24 st_armed);
  lines_print "rn10" (Tui_live.render_lines ~width:2500 ~height:30 st);
  lines_print "rn11" (Tui_live.render_lines ~width:80 ~height:1 st);
  lines_print "rn12" (Tui_live.render_lines ~width:80 ~height:0 st);
  let img = Tui_live.image_of_state st in
  p
    ("rn13 IMG bg=" ^ color_desc img.bg ^ " w=" ^ string_of_int img.width
   ^ " h=" ^ string_of_int img.height);
  lines_print "rn13" img.lines;
  let img2 = Tui_live.image_of_state st_home in
  p
    ("rn14 IMG bg=" ^ color_desc img2.bg ^ " w=" ^ string_of_int img2.width
   ^ " h=" ^ string_of_int img2.height);
  lines_print "rn14" img2.lines

let sec_render_b () =
  p "== render-b";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let st = ref (mk_state ses) in
  let set_tui f = st := { !st with app = { !st.app with tui = f !st.app.tui } } in
  let set_app f = st := { !st with app = f !st.app } in
  p ("cu01 " ^ cursor_desc (Tui_live.cursor_of_state !st));
  set_tui (fun t -> { t with Tui.input = "hello" });
  p ("cu02 " ^ cursor_desc (Tui_live.cursor_of_state !st));
  set_tui (fun t -> { t with Tui.input = "你好" });
  p ("cu03 " ^ cursor_desc (Tui_live.cursor_of_state !st));
  set_app (fun a -> { a with width = 43 });
  set_tui (fun t -> { t with Tui.input = "ab" });
  p ("cu04 " ^ cursor_desc (Tui_live.cursor_of_state !st));
  set_app (fun a -> { a with width = 44 });
  p ("cu05 " ^ cursor_desc (Tui_live.cursor_of_state !st));
  set_app (fun a -> { a with height = 3 });
  p ("cu06 " ^ cursor_desc (Tui_live.cursor_of_state !st));
  set_app (fun a -> { a with width = 10; height = 24 });
  set_tui (fun t -> { t with Tui.input = "0123456789abcdef" });
  p ("cu07 " ^ cursor_desc (Tui_live.cursor_of_state !st));
  set_app (fun a ->
      { a with dialog = Some { Tui_dialog.id = "d"; lines = [] } });
  p ("cu08 " ^ cursor_desc (Tui_live.cursor_of_state !st));
  set_app (fun a -> { a with dialog = None });
  st := Tui_live.request_permission !st (h_req "r1" "read");
  p ("cu09 " ^ cursor_desc (Tui_live.cursor_of_state !st));
  let ac_cases =
    [
      None;
      Some "#ff0000";
      Some "#abc";
      Some "#abcd";
      Some "#aabbccdd";
      Some "transparent";
      Some "#xyz";
      Some "red";
      Some "";
    ]
  in
  List.iteri
    (fun ai override ->
      let tui =
        Tui.create ~model:"m1" ~provider:"p1" ~directory:"/work"
          ?agent_color_override:override ses
      in
      p
        ("ac" ^ string_of_int ai ^ " " ^ color_desc (Tui.agent_color tui)))
    ac_cases;
  List.iter
    (fun idx ->
      let tui =
        Tui.create ~model:"m1" ~provider:"p1" ~directory:"/work"
          ~agent_index:idx ses
      in
      p ("acI" ^ string_of_int idx ^ " " ^ color_desc (Tui.agent_color tui)))
    [ 0; 1; 2; 3; 4; 7 ];
  let tui_l =
    Tui.create ~model:"m1" ~provider:"p1" ~directory:"/work"
      ~theme:Tui_theme.opencode_light ses
  in
  p ("acL " ^ color_desc (Tui.agent_color tui_l));
  let fg = Tui.agent_color !st.app.tui in
  List.iter
    (fun frame ->
      p
        ("kr" ^ string_of_int frame ^ " "
        ^ quote
            (Tui_message.knight_rider_line ~color:true
               ~theme:Tui_theme.default ~frame ~fg ())))
    [
      0; 1; 2; 7; 8; 9; 16; 17; 24; 25; 26; 32; 33; 40; 41; 48; 49; 53; 54;
      55; 108; -1; -2;
    ];
  let fg_l = Tui.agent_color tui_l in
  p
    ("krL "
    ^ quote
        (Tui_message.knight_rider_line ~color:true
           ~theme:Tui_theme.opencode_light ~frame:3 ~fg:fg_l ()));
  p
    ("krN "
    ^ quote
        (Tui_message.knight_rider_line ~color:false ~theme:Tui_theme.default
           ~frame:3 ~fg ()));
  p
    ("ih1 "
    ^ quote
        (Tui_message.interrupt_hint ~color:true ~theme:Tui_theme.default
           ~armed:false ()));
  p
    ("ih2 "
    ^ quote
        (Tui_message.interrupt_hint ~color:true ~theme:Tui_theme.default
           ~armed:true ()));
  p
    ("ih3 "
    ^ quote
        (Tui_message.interrupt_hint ~color:false ~theme:Tui_theme.default
           ~armed:true ()))

(* ---------- drive / transport / run ---------- *)

type dstep =
  | SNow of int
  | SJson of Message.json
  | SAsk of Permission.request

type dscript = { steps : dstep list; kind : int; msg : string }

let req_desc (r : Tui_live.request) =
  "ses=" ^ r.session_id ^ " prompt=" ^ quote r.prompt ^ " agent=" ^ r.agent
  ^ " model=" ^ Message.model_ref_to_string r.model

let drive_print tag st result renders settled request ask_log =
  let ok, err =
    match result with Ok () -> (true, "") | Error m -> (false, m)
  in
  p
    (tag ^ " DRIVE ok=" ^ b01 ok ^ " err=" ^ quote err ^ " renders="
   ^ string_of_int renders ^ " settled=" ^ settled ^ " req="
    ^ (match request with Some r -> req_desc r | None -> "-")
    ^ " asklog=" ^ csv_s ask_log);
  p (tag ^ " " ^ state_desc st)

let run_drive ~polls ~asks ~draw st prompt script =
  let renders = ref 0 in
  let state_ref = ref st in
  let ask_log = ref [] in
  let settled = ref "" in
  let request_ref = ref None in
  let polls = ref polls in
  let asks = ref asks in
  let poll () =
    match !polls with
    | [] -> false
    | x :: rest ->
        polls := rest;
        x
  in
  let do_draw s =
    if draw then begin
      let img = Tui_live.image_of_state s in
      Seam.draws := !Seam.draws + 1;
      Seam.last_lines := img.lines;
      Seam.last_cursor := Tui_live.cursor_of_state s
    end
  in
  let on_render s =
    state_ref := s;
    incr renders;
    do_draw s
  in
  let transport request on_event ask =
    request_ref := Some request;
    List.iter
      (fun step ->
        match step with
        | SNow n -> Seam.now_ms_ref := Int64.of_int n
        | SJson payload -> (
            match Turn.decode payload with
            | Some event -> on_event event
            | None ->
                incr renders;
                do_draw !state_ref;
                if poll () then raise Tui_live.Interrupted)
        | SAsk req ->
            let decision, message = ask req in
            ask_log :=
              !ask_log
              @ [
                  req.id ^ "->" ^ Permission.reply_to_string decision ^ ":"
                  ^ opt_s message;
                ])
      script.steps;
    match script.kind with
    | 1 -> Error script.msg
    | 2 -> raise Tui_live.Interrupted
    | 3 -> raise Provider_transport.Interrupted_stream
    | _ -> Ok ()
  in
  let ask _req =
    match !asks with
    | [] -> (Permission.Reject, None)
    | a :: rest ->
        asks := rest;
        a
  in
  set_now 2000 100.0;
  let st', result =
    Tui_live.drive ~on_render ~ask ~poll_interrupt:(fun _ -> poll ())
      ~on_settle:(fun s -> settled := Session.id s)
      ~transport st prompt
  in
  (st', result, !renders, !settled, !request_ref, !ask_log)

let sec_drive_a () =
  p "== drive-a";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let sc1 =
    {
      steps =
        [
          SNow 2000;
          SJson (ev_text_start "x1");
          SNow 2100;
          SJson (ev_text_delta "x1" "hi there");
          SJson (ev_text_end "x1");
          SNow 2200;
          SJson (ev_finish "stop");
        ];
      kind = 0;
      msg = "";
    }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:false (mk_state ses) "prompt one" sc1
  in
  drive_print "dv01" st result renders settled request ask_log;
  sess_print "dv01" ses;
  let sc2 =
    {
      steps =
        [
          SNow 2000;
          SJson (ev_text_start "x1");
          SJson (ev_text_delta "x1" "partial");
        ];
      kind = 1;
      msg = "network down";
    }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:false (mk_state ses) "prompt two" sc2
  in
  drive_print "dv02" st result renders settled request ask_log;
  let sc3 =
    {
      steps =
        [ SNow 2000; SJson (ev_finish_detail "error" "quota exhausted") ];
      kind = 0;
      msg = "";
    }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:false (mk_state ses) "prompt three"
      sc3
  in
  drive_print "dv03" st result renders settled request ask_log;
  let sc4 =
    { steps = [ SNow 2000; SJson (ev_text_start "x1") ]; kind = 0; msg = "" }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:false (mk_state ses) "prompt four" sc4
  in
  drive_print "dv04" st result renders settled request ask_log;
  let sc5 =
    {
      steps =
        [
          SNow 2000;
          SJson (ev_text_start "x1");
          SJson (ev_text_delta "x1" "before interrupt");
          SJson (ev_text_delta "x1" "after");
        ];
      kind = 0;
      msg = "";
    }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[ false; true ] ~asks:[] ~draw:false (mk_state ses)
      "prompt five" sc5
  in
  drive_print "dv05" st result renders settled request ask_log;
  sess_print "dv05" ses;
  let sc6 =
    { steps = [ SNow 2000; SJson (ev_text_start "x1") ]; kind = 3; msg = "" }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:false (mk_state ses) "prompt six" sc6
  in
  drive_print "dv06" st result renders settled request ask_log;
  let sc7 =
    { steps = [ SNow 2000; SJson (ev_text_start "x1") ]; kind = 2; msg = "" }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:false (mk_state ses) "prompt seven"
      sc7
  in
  drive_print "dv07" st result renders settled request ask_log;
  sess_print "dv07" ses

let sec_drive_b () =
  p "== drive-b";
  reset_seam ();
  let ses = mk_session "ses1" None in
  let sc8 =
    {
      steps =
        [
          SNow 2000;
          SAsk (h_req "rq1" "edit");
          SAsk (h_req "rq2" "shell");
          SAsk (h_req "rq3" "read");
          SJson (ev_finish "stop");
        ];
      kind = 0;
      msg = "";
    }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[]
      ~asks:
        [
          (Permission.Once, None);
          (Permission.Always, None);
          (Permission.Reject, Some "not now");
        ]
      ~draw:false (mk_state ses) "prompt eight" sc8
  in
  drive_print "dv08" st result renders settled request ask_log;
  let sc9 =
    {
      steps =
        [ SNow 2000; SAsk (h_req "rq9" "edit"); SJson (ev_finish "stop") ];
      kind = 0;
      msg = "";
    }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:false (mk_state ses) "prompt nine" sc9
  in
  drive_print "dv09" st result renders settled request ask_log;
  let sc10 =
    {
      steps =
        [
          SNow 2000;
          SJson (ev_text_start "x1");
          SJson (ev_text_delta "x1" "drawn");
          SJson (ev_finish "stop");
        ];
      kind = 0;
      msg = "";
    }
  in
  Seam.reset_draws ();
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:true (mk_state ses) "prompt ten" sc10
  in
  drive_print "dv10" st result renders settled request ask_log;
  p ("dv10 draws=" ^ string_of_int !Seam.draws);
  lines_print "dv10last" !Seam.last_lines;
  p ("dv10cursor " ^ cursor_desc !Seam.last_cursor);
  let sc11 =
    {
      steps =
        [
          SNow 2000;
          SJson (ev_unknown ());
          SJson (ev_tis "t1" "read");
          SJson (ev_tid "t1" "read" "{\"pa");
          SJson (ev_tie "t1" "read");
          SNow 2100;
          SJson (ev_tool_result "t1" "read" (jstr "ok"));
          SJson (ev_finish_u "stop" (j_usage_full ()));
        ];
      kind = 0;
      msg = "";
    }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:false (mk_state ses) "prompt eleven"
      sc11
  in
  drive_print "dv11" st result renders settled request ask_log;
  sess_print "dv11" ses;
  let sc12 =
    {
      steps =
        [
          SNow 2000;
          SJson (ev_text_start "x1");
          SJson (ev_text_delta "x1" "direct");
          SJson (ev_finish "stop");
        ];
      kind = 0;
      msg = "";
    }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:false (mk_state ses) "prompt twelve"
      sc12
  in
  drive_print "dv12" st result renders settled request ask_log;
  let ses_b = mk_session "sesB" None in
  let st13 =
    {
      (mk_state ses) with
      app = { (mk_state ses).app with tui = { (mk_state ses).app.tui with Tui.session = ses_b } };
    }
  in
  let sc13 =
    {
      steps =
        [
          SNow 2000;
          SJson (ev_text_start "x1");
          SJson (ev_finish "stop");
        ];
      kind = 0;
      msg = "";
    }
  in
  let st, result, renders, settled, request, ask_log =
    run_drive ~polls:[] ~asks:[] ~draw:false st13 "prompt thirteen" sc13
  in
  drive_print "dv13" st result renders settled request ask_log;
  sess_print "dv13A" ses;
  sess_print "dv13B" ses_b

let mk_perr message problem status retry_after_ms : Provider_transport.error =
  {
    message;
    problem;
    status;
    code = None;
    retry_after_ms;
    retryable = false;
    scope = None;
    timeout_ms = None;
    headers = [];
    body = None;
    http = None;
    cause = None;
    delivery = None;
    operation = None;
  }

let tp_case tag ses stream_ok perr =
  let st = ref (mk_state ses) in
  let request = Tui_live.request_of_prompt !st "tp prompt" in
  let built = ref "" in
  let build (req : Tui_live.request) =
    let b =
      "BUILD sess=" ^ req.session_id ^ " agent=" ^ req.agent ^ " model="
      ^ Message.model_ref_to_string req.model ^ " prompt=" ^ quote req.prompt
    in
    built := b;
    b
  in
  let stream _built ~on_event =
    ignore on_event;
    if stream_ok then Ok () else Error perr
  in
  let result =
    Tui_live.transport_of_provider ~build ~stream request (fun _ -> ())
      (fun _ -> (Permission.Reject, None))
  in
  let ok, err =
    match result with Ok () -> (true, "") | Error m -> (false, m)
  in
  p
    (tag ^ " TP ok=" ^ b01 ok ^ " err=" ^ quote err ^ " built="
   ^ quote !built);
  if not stream_ok then begin
    st := begin_turn !st 2000 100.0;
    set_now 2000 100.0;
    let st', _ = Tui_live.fail_turn !st perr.message in
    st := st';
    sess_print tag ses
  end

let sec_transport () =
  p "== transport";
  reset_seam ();
  let ses = mk_session "ses1" None in
  tp_case "tp01" ses true (mk_perr "" "" None None);
  tp_case "tp02" ses false (mk_perr "quota hit" "quota" (Some 429) (Some 5000));
  tp_case "tp03" ses false (mk_perr "bad key" "auth" (Some 401) (Some 1000));
  tp_case "tp04" ses false (mk_perr "weird failure" "weird" None None);
  tp_case "tp05" ses false
    (mk_perr "slow down" "rate-limit" (Some 429) (Some 2000));
  tp_case "tp05b" ses false
    (mk_perr "boom" "internal" (Some 500) (Some 300));
  tp_case "tp06" ses false
    (mk_perr "denied" "provider.auth" (Some 403) (Some 50));
  tp_case "tp06b" ses false (mk_perr "stopped" "aborted" None None);
  List.iteri
    (fun pi problem ->
      tp_case
        ("tp07." ^ string_of_int pi)
        ses false
        (mk_perr ("m" ^ string_of_int pi) problem None None))
    [
      "provider-configuration";
      "timeout";
      "unknown-provider";
      "context-overflow";
      "content-filter";
      "invalid-output";
      "unsupported";
      "compaction.failed";
      "tool.broken";
      "output-limit";
    ]

type run_opts = {
  agent : string option;
  model : string option;
  provider : string option;
  variant : string option;
  directory : string option;
  theme : Tui_theme.t option;
  color : bool option;
}

let default_run_opts =
  {
    agent = None;
    model = Some "m1";
    provider = Some "p1";
    variant = None;
    directory = None;
    theme = None;
    color = None;
  }

type run_case_spec = {
  isatty : bool;
  input_lines : string list;
  term_events : Seam.term_event list;
  pendings : bool list;
  app_entries : Seam.app_entry list;
  commands : bool list;
  scripts : dscript list;
  asks : (Permission.reply * string option) list;
  opts : run_opts;
}

let sess_desc_lines session =
  let hist = Session.history session in
  (Session.id session ^ "|"
  ^ opt_s session.Session.parentID ^ "|" ^ session.Session.projectID ^ "|"
  ^ session.Session.location.directory ^ "|"
  ^ opt_s session.Session.location.workspaceID ^ "|"
  ^ i64s session.Session.time_created ^ "|"
  ^ i64s session.Session.time_updated)
  :: List.concat_map Tui_message.message_desc_lines hist

let run_transport scripts asks drive_count sessions request on_event ask =
  incr drive_count;
  if
    not
      (List.exists
         (fun s -> Session.id s = Session.id request.Tui_live.session)
         !sessions)
  then sessions := !sessions @ [ request.Tui_live.session ];
  let script =
    match !scripts with
    | [] -> { steps = []; kind = 0; msg = "" }
    | s :: rest ->
        scripts := rest;
        s
  in
  List.iter
    (fun step ->
      match step with
      | SNow n -> Seam.now_ms_ref := Int64.of_int n
      | SJson payload -> (
          match Turn.decode payload with
          | Some event -> on_event event
          | None -> ())
      | SAsk req -> ignore (ask req))
    script.steps;
  ignore asks;
  match script.kind with
  | 1 -> Error script.msg
  | 2 -> raise Tui_live.Interrupted
  | 3 -> raise Provider_transport.Interrupted_stream
  | _ -> Ok ()

let install_case case =
  Seam.input_lines := case.input_lines;
  Seam.term_events := case.term_events;
  Seam.pendings := case.pendings;
  Seam.app_script := case.app_entries;
  Seam.isatty_flag := case.isatty;
  Seam.reset_draws ()

let real_run case session =
  install_case case;
  let scripts = ref case.scripts in
  let drive_count = ref 0 in
  let sessions = ref [ session ] in
  let commands = ref case.commands in
  let transport request on_event ask =
    run_transport scripts case.asks drive_count sessions request on_event ask
  in
  let on_command _ =
    match !commands with
    | [] -> true
    | c :: rest ->
        commands := rest;
        c
  in
  let code =
    try
      Tui_live.run ?agent:case.opts.agent ?model:case.opts.model
        ?provider:case.opts.provider ?variant:case.opts.variant
        ?directory:case.opts.directory ?theme:case.opts.theme
        ?color_enabled:case.opts.color ~on_command ~transport session
    with Seam.Exhausted -> 0
  in
  (code, !drive_count, !sessions, !Seam.draws, !Seam.last_lines,
   !Seam.last_cursor)

let mirror_run case session =
  install_case case;
  let scripts = ref case.scripts in
  let asks = ref case.asks in
  let drive_count = ref 0 in
  let sessions = ref [ session ] in
  let transport request on_event ask =
    run_transport scripts case.asks drive_count sessions request on_event ask
  in
  let ask _req =
    match !asks with
    | [] -> (Permission.Reject, None)
    | a :: rest ->
        asks := rest;
        a
  in
  let directory = Option.value case.opts.directory ~default:(Seam.getcwd ()) in
  let mk_tui () =
    Tui.create ?agent:case.opts.agent ?model:case.opts.model
      ?provider:case.opts.provider ?variant:case.opts.variant ~directory
      ?theme:case.opts.theme ?color_enabled:case.opts.color session
  in
  if not case.isatty then begin
    let st = ref (Tui_live.create (mk_tui ())) in
    let session = ref session in
    let rec lines () =
      match Seam.input_line () with
      | exception End_of_file -> 0
      | line ->
          let text = String.trim line in
          if text = "/clear" || text = "/new" then begin
            let fresh =
              Session.create_new ~projectID:!session.Session.projectID
                ~location:!session.Session.location ()
            in
            sessions := !sessions @ [ fresh ];
            session := fresh;
            st :=
              Tui_live.create
                { !st.app.tui with Tui.session = fresh; input = "" }
          end
          else if text <> "" then begin
            Session.add_user !session text;
            let next, _ = Tui_live.drive ~ask ~transport !st text in
            st := next
          end;
          lines ()
    in
    let code = lines () in
    (code, !st, !drive_count, !sessions)
  end
  else begin
    let st =
      ref
        (Tui_live.create ~width:!Seam.term_w ~height:!Seam.term_h (mk_tui ()))
    in
    let commands = ref case.commands in
    let draw () =
      let img = Tui_live.image_of_state !st in
      Seam.draws := !Seam.draws + 1;
      Seam.last_lines := img.lines;
      Seam.last_cursor := Tui_live.cursor_of_state !st
    in
    let rec loop () =
      draw ();
      match Seam.next_term_event () with
      | exception Seam.Exhausted -> ()
      | event ->
          let next, action = Tui_live.step_term_event !st event in
          st := next;
          (match action with
           | Tui_live.Exit -> ()
           | Tui_live.Continue | Tui_live.Interrupt
           | Tui_live.Permission_reply _ ->
               loop ()
           | Tui_live.Command _ ->
               let cont =
                 match !commands with
                 | [] -> true
                 | c :: rest ->
                     commands := rest;
                     c
               in
               if cont then loop ()
           | Tui_live.Submit prompt ->
               let poll_interrupt _ =
                 if Seam.next_pending () then begin
                   let event = Seam.next_term_event () in
                   let next, action = Tui_live.step_term_event !st event in
                   st := next;
                   action = Tui_live.Interrupt
                 end
                 else false
               in
               let next, _ =
                 Tui_live.drive
                   ~on_render:(fun s ->
                     st := s;
                     draw ())
                   ~ask ~poll_interrupt ~transport !st prompt
               in
               st := next;
               loop ())
    in
    loop ();
    (0, !st, !drive_count, !sessions)
  end

let run_case tag mk_session_fn case =
  reset_seam ();
  set_now 1000 100.0;
  let ses_real = mk_session_fn () in
  let rcode, rdrives, rsessions, rdraws, rlast, rcursor =
    real_run case ses_real
  in
  Seam.msg_counter := 0;
  Seam.ses_counter := 0;
  set_now 1000 100.0;
  Tui_live.set_structured_error None;
  let ses_mirror = mk_session_fn () in
  let mcode, mst, mdrives, msessions = mirror_run case ses_mirror in
  let rdescs = List.map sess_desc_lines rsessions in
  let mdescs = List.map sess_desc_lines msessions in
  if
    rcode <> mcode || rdrives <> mdrives || rdraws <> !Seam.draws
    || rlast <> !Seam.last_lines || rcursor <> !Seam.last_cursor
    || rdescs <> mdescs
  then begin
    prerr_endline ("RUN MISMATCH " ^ tag);
    exit 1
  end;
  p
    (tag ^ " RUN rc=" ^ string_of_int mcode ^ " drives="
   ^ string_of_int mdrives ^ " draws=" ^ string_of_int !Seam.draws);
  p (tag ^ " " ^ state_desc mst);
  lines_print (tag ^ "last") !Seam.last_lines;
  p (tag ^ "cursor " ^ cursor_desc !Seam.last_cursor);
  List.iteri
    (fun i s -> sess_print (tag ^ "s" ^ string_of_int i) s)
    msessions

let entry kind text = { app_entry0 with action_kind = kind; text }

let fin_script now =
  { steps = [ SNow now; SJson (ev_finish "stop") ]; kind = 0; msg = "" }

let sec_run_nontty () =
  p "== run-nontty";
  run_case "run01"
    (fun () -> mk_session "ses1" None)
    {
      isatty = false;
      input_lines = [ ""; "  hello world  "; "   "; "/clear"; "after clear" ];
      term_events = [];
      pendings = [];
      app_entries = [];
      commands = [];
      scripts = [ fin_script 2000; fin_script 3000 ];
      asks = [];
      opts = default_run_opts;
    };
  run_case "run02"
    (fun () -> mk_session_ws "ses_existing" None "ws1")
    {
      isatty = false;
      input_lines = [ "/new"; "in new session" ];
      term_events = [];
      pendings = [];
      app_entries = [];
      commands = [];
      scripts = [ fin_script 2000 ];
      asks = [];
      opts =
        {
          agent = Some "plan";
          model = Some "m1";
          provider = Some "p1";
          variant = Some "fast";
          directory = Some "/elsewhere";
          theme = Some Tui_theme.opencode_light;
          color = Some false;
        };
    };
  run_case "run03"
    (fun () -> mk_session "ses1" None)
    {
      isatty = false;
      input_lines = [];
      term_events = [];
      pendings = [];
      app_entries = [];
      commands = [];
      scripts = [];
      asks = [];
      opts = default_run_opts;
    };
  run_case "run04"
    (fun () -> mk_session "ses1" None)
    {
      isatty = false;
      input_lines = [ "  /clear  "; "/clear now" ];
      term_events = [];
      pendings = [];
      app_entries = [];
      commands = [];
      scripts = [ fin_script 2000 ];
      asks = [];
      opts = default_run_opts;
    };
  run_case "run05"
    (fun () -> mk_session "ses1" None)
    {
      isatty = false;
      input_lines = [ "will fail"; "second prompt" ];
      term_events = [];
      pendings = [];
      app_entries = [];
      commands = [];
      scripts =
        [
          { steps = [ SNow 2000 ]; kind = 1; msg = "boom" };
          fin_script 3000;
        ];
      asks = [];
      opts = default_run_opts;
    }

let sec_run_tty () =
  p "== run-tty";
  run_case "run10"
    (fun () -> mk_session "ses1" None)
    {
      isatty = true;
      input_lines = [];
      term_events = [ k_enter; ev_end ];
      pendings = [];
      app_entries = [ entry 2 "tty prompt" ];
      commands = [];
      scripts =
        [
          {
            steps =
              [
                SNow 2000;
                SJson (ev_text_start "x1");
                SJson (ev_finish "stop");
              ];
            kind = 0;
            msg = "";
          };
        ];
      asks = [];
      opts = default_run_opts;
    };
  run_case "run11"
    (fun () -> mk_session "ses1" None)
    {
      isatty = true;
      input_lines = [];
      term_events = [ k_other; k_other ];
      pendings = [];
      app_entries = [ entry 3 "theme"; entry 3 "quit" ];
      commands = [ true; false ];
      scripts = [];
      asks = [];
      opts = default_run_opts;
    };
  run_case "run12"
    (fun () -> mk_session "ses1" None)
    {
      isatty = true;
      input_lines = [];
      term_events = [ ev_resize 100 30; k_other ];
      pendings = [];
      app_entries = [ entry 1 "" ];
      commands = [];
      scripts = [];
      asks = [];
      opts = default_run_opts;
    };
  run_case "run13"
    (fun () -> mk_session "ses1" None)
    {
      isatty = true;
      input_lines = [];
      term_events = [ k_enter; k_esc; k_esc; ev_end ];
      pendings = [ false; true; true ];
      app_entries = [ entry 2 "interrupt me" ];
      commands = [];
      scripts =
        [
          {
            steps =
              [
                SNow 2000;
                SJson (ev_text_start "x1");
                SJson (ev_text_delta "x1" "working");
                SJson (ev_finish "stop");
              ];
            kind = 0;
            msg = "";
          };
        ];
      asks = [];
      opts = default_run_opts;
    };
  run_case "run14"
    (fun () -> mk_session "ses1" None)
    {
      isatty = true;
      input_lines = [];
      term_events = [];
      pendings = [];
      app_entries = [];
      commands = [];
      scripts = [];
      asks = [];
      opts = default_run_opts;
    };
  run_case "run15"
    (fun () -> mk_session "ses1" None)
    {
      isatty = true;
      input_lines = [];
      term_events = [ k_enter; ev_end ];
      pendings = [];
      app_entries = [ entry 2 "needs perm" ];
      commands = [];
      scripts =
        [
          {
            steps =
              [
                SNow 2000;
                SAsk (h_req "rq15" "edit");
                SJson (ev_finish "stop");
              ];
            kind = 0;
            msg = "";
          };
        ];
      asks = [ (Permission.Once, None) ];
      opts = default_run_opts;
    }

let () =
  sec_create ();
  sec_lifecycle ();
  sec_finish ();
  sec_fail ();
  sec_interrupt ();
  sec_settle_target ();
  sec_presentation_a ();
  sec_presentation_b ();
  sec_presentation_c ();
  sec_options ();
  sec_edit_diff ();
  sec_perm_lines_a ();
  sec_perm_lines_b ();
  sec_option_at ();
  sec_step_permission_a ();
  sec_step_permission_b ();
  sec_step_term_a ();
  sec_step_term_b ();
  sec_transcript ();
  sec_body_window ();
  sec_render_a ();
  sec_render_b ();
  sec_drive_a ();
  sec_drive_b ();
  sec_transport ();
  sec_run_nontty ();
  sec_run_tty ();
  p "== done"
