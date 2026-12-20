(* Differential oracle for mini_service: runs the real
   lib/mini_service.ml (copies in oracle_src/, with real
   model_ref/tui_theme/fuzzy and narrow host stubs) and prints
   one line per case; the SLA harness mirrors it. *)
module M = Mini_service

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\027' -> Buffer.add_string buf "\\e"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let opt = function None -> "-" | Some s -> esc s
let bool b = if b then "1" else "0"
let strs xs = "[" ^ String.concat "," (List.map esc xs) ^ "]"

let model_opt = function
  | None -> "-"
  | Some (r : Model_ref.t) ->
      esc r.provider_id ^ "/" ^ esc r.model_id
      ^ (match r.variant with None -> "" | Some v -> "#" ^ esc v)

let color (c : Tui_theme.color) =
  Printf.sprintf "%d,%d,%d,%d" c.r c.g c.b c.a

let () = Printf.printf "== take_last/trim/lower ==\n"

let () =
  List.iter
    (fun (limit, xs) ->
      Printf.printf "take_last %d %s = %s\n" limit (strs xs)
        (strs (M.take_last limit xs)))
    [
      (0, []); (0, [ "a" ]); (1, [ "a"; "b" ]); (2, [ "a"; "b" ]);
      (5, [ "a"; "b" ]); (-1, [ "a"; "b" ]); (2, [ "a"; "b"; "c"; "d" ]);
    ];
  List.iter
    (fun s ->
      Printf.printf "trim %s = %s lower = %s\n" (esc s) (esc (M.trim s))
        (esc (M.lower s)))
    [ ""; "  x  "; "\t\n\r\012y\012 "; "AbC xYz"; "no-trim" ]

(* ---------- resolve_target ---------- *)

let sess id ?title ~directory ?parent_id ?(archived = false) ?agent ?model
    time_updated : M.session_info =
  {
    id;
    title;
    directory;
    parent_id;
    archived;
    agent;
    model;
    time_updated;
  }

let sessions =
  [
    sess "s1" ~title:"First" ~directory:"/a" ~agent:"build"
      ~model:(Model_ref.make ~provider_id:"p1" ~model_id:"m1" ~variant:"v1" ())
      100L;
    sess "s2" ~directory:"/a" 300L;
    sess "s3" ~directory:"/a" ~parent_id:"s1" 400L;
    sess "s4" ~directory:"/a" ~archived:true 500L;
    sess "s5" ~directory:"/b" 600L;
    sess "s6" ~title:"Six" ~directory:"/a" 300L;
    sess "s7" ~directory:"/a"
      ~model:(Model_ref.make ~provider_id:"p2" ~model_id:"m2" ())
      200L;
  ]

let show_target label = function
  | Error e -> Printf.printf "target %s error %s\n" label (esc e)
  | Ok (t : M.target) ->
      Printf.printf
        "target %s sid=%s create=%s fork=%s resume=%s dir=%s model=%s \
         agent=%s title=%s\n"
        label (opt t.session_id) (opt t.create_id) (opt t.fork_from)
        (bool t.resume) (esc t.directory) (model_opt t.model) (opt t.agent)
        (opt t.title)

let () =
  Printf.printf "== resolve_target ==\n";
  let req_model =
    Model_ref.make ~provider_id:"px" ~model_id:"mx" ~variant:"vx" ()
  in
  show_target "plain" (M.resolve_target ~sessions ~directory:"/a" ());
  show_target "plain-model-agent"
    (M.resolve_target ~sessions ~directory:"/a" ~model:req_model
       ~agent:"plan" ());
  show_target "continue" (M.resolve_target ~sessions ~directory:"/a" ~continue_:true ());
  show_target "continue-b" (M.resolve_target ~sessions ~directory:"/b" ~continue_:true ());
  show_target "continue-none"
    (M.resolve_target ~sessions ~directory:"/zzz" ~continue_:true ());
  show_target "continue-empty"
    (M.resolve_target ~sessions:[] ~directory:"/a" ~continue_:true ());
  show_target "continue-fork"
    (M.resolve_target ~sessions ~directory:"/a" ~continue_:true ~fork:true ());
  show_target "continue-override"
    (M.resolve_target ~sessions ~directory:"/a" ~continue_:true
       ~model:req_model ~agent:"plan" ());
  show_target "by-id" (M.resolve_target ~sessions ~directory:"/x" ~session_id:"s1" ());
  show_target "by-id-fork"
    (M.resolve_target ~sessions ~directory:"/x" ~session_id:"s1" ~fork:true ());
  show_target "by-id-override"
    (M.resolve_target ~sessions ~directory:"/x" ~session_id:"s7"
       ~model:req_model ~agent:"plan" ());
  show_target "by-id-child"
    (M.resolve_target ~sessions ~directory:"/x" ~session_id:"s3" ());
  show_target "missing" (M.resolve_target ~sessions ~directory:"/x" ~session_id:"nope" ());
  show_target "missing-fork"
    (M.resolve_target ~sessions ~directory:"/x" ~session_id:"nope" ~fork:true ());
  show_target "missing-model"
    (M.resolve_target ~sessions ~directory:"/x" ~session_id:"nope"
       ~model:req_model ~agent:"plan" ())

(* ---------- replay_data ---------- *)

let kind_str = function
  | Mini.User -> "user"
  | Mini.Assistant -> "assistant"
  | Mini.Reasoning -> "reasoning"
  | Mini.Tool -> "tool"
  | Mini.System -> "system"
  | Mini.Error_entry -> "error"
  | Mini.Summary -> "summary"

let () =
  Printf.printf "== replay_data ==\n";
  let cases =
    [
      (0, 0, 0, None);
      (0, 1, 1, Some { Message.id = "m1"; providerID = "p1"; variant = Some "v1" });
      (2, 2, 2, Some { Message.id = "m2"; providerID = "p2"; variant = None });
      (1, 0, 2, None);
      (0, 2, 0, Some { Message.id = ""; providerID = ""; variant = Some "" });
    ]
  in
  List.iteri
    (fun i (tag, count, hist_tag, model) ->
      let session = { Session.model; count_value = count; hist_tag } in
      let data = M.replay_data ~options:{ Mini.tag } session in
      Printf.printf "replay %d first=%s entries=[%s] history=%s model=%s variant=%s\n"
        i (bool data.first)
        (String.concat ","
           (List.map
              (fun (e : Mini.entry) -> kind_str e.kind ^ ":" ^ esc e.text)
              data.entries))
        (strs data.history) (model_opt data.model) (opt data.variant))
    cases

(* ---------- queue ---------- *)

let chip uri : Tui_input.file_chip =
  { uri; name = Some "n"; path = None; label = "lab"; start = 1; stop = 5 }

let show_prompt (p : M.prompt) =
  Printf.sprintf "%s|shell=%s|file=%s|files=[%s]|del=%s|skill=%s|mid=%s|at=%s"
    (esc p.text) (bool p.shell) (bool p.has_file)
    (String.concat "," (List.map (fun (c : Tui_input.file_chip) -> esc c.uri) p.files))
    (match p.delivery with None -> "-" | Some d -> M.delivery_to_string d)
    (bool p.skill_command) (opt p.message_id)
    (match p.admitted_at with None -> "-" | Some t -> Int64.to_string t)

let decision_str = function
  | M.Ignore -> "ignore"
  | M.Close -> "close"
  | M.Admit d -> "admit:" ^ M.delivery_to_string d
  | M.Enqueue -> "enqueue"

let show_queue label (state : M.queue_state) =
  Printf.printf "queue %s active=%s queued=[%s] closed=%s\n" label
    (match state.active with None -> "-" | Some p -> show_prompt p)
    (String.concat ";" (List.map show_prompt state.queued))
    (bool state.closed)

let () =
  Printf.printf "== queue ==\n";
  Printf.printf "delivery %s %s cannot=%s undo=%s\n"
    (M.delivery_to_string M.Queue) (M.delivery_to_string M.Steer)
    (esc M.cannot_queue_status) (esc M.undo_queued_shell_status);
  let prompts =
    [
      ("plain", M.prompt "hello" );
      ("empty", M.prompt "");
      ("spaces", M.prompt "   ");
      ("empty-file", M.prompt ~files:[ chip "file:///a" ] "");
      ("empty-hasfile", M.prompt ~has_file:true "");
      ("empty-nofile-flag", M.prompt ~has_file:false ~files:[ chip "f" ] "");
      ("shell", M.prompt ~shell:true "ls");
      ("shell-empty", M.prompt ~shell:true "");
      ("shell-exit", M.prompt ~shell:true "/exit");
      ("exit", M.prompt "/exit");
      ("quit-spaces", M.prompt "  /QUIT ");
      ("colon-q", M.prompt ":q");
      ("new", M.prompt "/new");
      ("compact", M.prompt " /Compact\t");
      ("settings", M.prompt "/settings");
      ("skill", M.prompt ~skill_command:true "/skill x");
      ("steer", M.prompt ~delivery:M.Steer "go");
      ("queued-del", M.prompt ~delivery:M.Queue "go");
      ("full", M.prompt ~files:[ chip "u1"; chip "u2" ] ~message_id:"msg1"
          ~admitted_at:42L "with files");
    ]
  in
  List.iter
    (fun (label, p) ->
      Printf.printf "prompt %s %s can_queue=%s drain=%s local=%s\n" label
        (show_prompt p) (bool (M.can_queue p)) (esc (M.drain_status p))
        (bool (M.is_local_command p.text)))
    prompts;
  let active_plain = { M.empty_queue with active = Some (M.prompt "running") } in
  let active_shell =
    { M.empty_queue with active = Some (M.prompt ~shell:true "sh") }
  in
  let queued_local =
    {
      active_plain with
      queued = [ M.prompt "/new"; M.prompt "later" ];
    }
  in
  let queued_shell_local =
    {
      active_plain with
      queued = [ M.prompt ~shell:true "/new" ];
    }
  in
  let closed = { active_plain with closed = true } in
  let states =
    [
      ("empty", M.empty_queue);
      ("active", active_plain);
      ("active-shell", active_shell);
      ("queued-local", queued_local);
      ("queued-shell-local", queued_shell_local);
      ("closed", closed);
    ]
  in
  List.iter
    (fun (slabel, state) ->
      List.iter
        (fun (plabel, p) ->
          Printf.printf "decision %s/%s %s\n" slabel plabel
            (decision_str (M.submit_decision state p)))
        prompts)
    states;
  (* submit / drain / finish / close sequence *)
  let st = ref M.empty_queue in
  let step label p =
    let next, decision = M.submit !st p in
    st := next;
    Printf.printf "submit %s %s\n" label (decision_str decision);
    show_queue label !st
  in
  step "a" (M.prompt "first");
  step "b" (M.prompt "second");
  step "c" (M.prompt "/exit");
  step "d" (M.prompt "");
  let drain label =
    let next, head = M.drain_next !st in
    st := next;
    Printf.printf "drain %s %s\n" label
      (match head with
       | None -> "-"
       | Some (p, status) -> show_prompt p ^ " status=" ^ esc status);
    show_queue label !st
  in
  drain "1";
  step "e" (M.prompt "third");
  step "f" (M.prompt "/new");
  drain "2";
  drain "3";
  st := M.finish_active !st;
  show_queue "finished" !st;
  drain "4";
  drain "5";
  let st2, abort = M.close_queue !st in
  Printf.printf "close abort=%s\n" (bool abort);
  show_queue "closed" st2;
  let st3, head3 = M.drain_next st2 in
  Printf.printf "drain-closed %s\n"
    (match head3 with None -> "-" | Some _ -> "some");
  show_queue "closed2" st3;
  let shell_state =
    {
      M.empty_queue with
      active = Some (M.prompt ~shell:true "sh");
      queued = [ M.prompt "x" ];
    }
  in
  let st4, abort4 = M.close_queue shell_state in
  Printf.printf "close-shell abort=%s\n" (bool abort4);
  show_queue "closed-shell" st4;
  let _, abort5 = M.close_queue M.empty_queue in
  Printf.printf "close-empty abort=%s\n" (bool abort5)

let () =
  Printf.printf "== queued prompts ==\n";
  let qp id text delivery : M.queued_prompt =
    {
      message_id = id;
      text;
      delivery;
      admitted_at = 7L;
      files = [ chip ("file://" ^ id) ];
    }
  in
  let queued = [ qp "a" "one" M.Queue; qp "b" "two" M.Steer; qp "a" "dup" M.Queue ] in
  let show_qp label xs =
    Printf.printf "qp %s label=%s [%s]\n" label
      (opt (M.pending_label xs))
      (String.concat ";"
         (List.map
            (fun (q : M.queued_prompt) ->
              esc q.message_id ^ ":" ^ esc q.text ^ ":"
              ^ M.delivery_to_string q.delivery ^ ":"
              ^ Int64.to_string q.admitted_at ^ ":["
              ^ String.concat ","
                  (List.map (fun (c : Tui_input.file_chip) -> esc c.uri) q.files)
              ^ "]")
            xs))
  in
  show_qp "orig" queued;
  show_qp "empty" [];
  show_qp "cancel-a" (M.queued_action queued M.Cancel_prompt "a");
  show_qp "cancel-zzz" (M.queued_action queued M.Cancel_prompt "zzz");
  show_qp "steer-b" (M.queued_action queued M.Steer_prompt "b");
  show_qp "queue-b" (M.queued_action queued M.Queue_prompt "b");
  show_qp "steer-a" (M.queued_action queued M.Steer_prompt "a");
  show_qp "steer-none" (M.queued_action [] M.Steer_prompt "a")

(* ---------- permission ---------- *)

let stage_str = function
  | M.Permission -> "permission"
  | M.Always -> "always"
  | M.Reject_stage -> "reject"

let option_str = function
  | M.Once -> "once"
  | M.Always_option -> "always"
  | M.Reject_option -> "reject"
  | M.Confirm -> "confirm"
  | M.Cancel -> "cancel"

let show_perm label (s : M.permission_state) =
  Printf.printf
    "perm %s req=%s sess=%s stage=%s sel=%s msg=%s submitting=%s can_always=%s options=[%s]\n"
    label (esc s.request_id) (esc s.session_id) (stage_str s.stage)
    (option_str s.selected) (esc s.message) (bool s.submitting)
    (bool s.can_always)
    (String.concat "," (List.map option_str (M.permission_options_of_state s)))

let reply_str = function
  | None -> "-"
  | Some (r : M.permission_reply) ->
      esc r.session_id ^ "/" ^ esc r.request_id ^ ":"
      ^ (match r.decision with
         | Permission.Once -> "once"
         | Permission.Always -> "always"
         | Permission.Reject -> "reject")
      ^ ":" ^ opt r.message

let () =
  Printf.printf "== permission ==\n";
  List.iter
    (fun stage ->
      Printf.printf "perm-options %s [%s]\n" (stage_str stage)
        (String.concat "," (List.map option_str (M.permission_options stage))))
    [ M.Permission; M.Always; M.Reject_stage ];
  List.iter
    (fun o ->
      Printf.printf "perm-label %s %s\n" (option_str o)
        (esc (M.permission_label o)))
    [ M.Once; M.Always_option; M.Reject_option; M.Confirm; M.Cancel ];
  List.iter
    (fun (action, save) ->
      Printf.printf "always-lines %s %s = %s\n" (esc action) (strs save)
        (strs (M.permission_always_lines ~action ~save)))
    [
      ("bash", [ "*" ]); ("bash", []); ("edit", [ "src/*"; "docs/*" ]);
      ("edit", [ "*"; "x" ]); ("", [ "*" ]);
    ];
  let mk save =
    M.permission_create { Permission.id = "per1"; session_id = "ses1"; save }
  in
  let states =
    [
      ("save-none", mk None);
      ("save-empty", mk (Some []));
      ("save-one", mk (Some [ "*" ]));
      ("save-many", mk (Some [ "a"; "b" ]));
    ]
  in
  List.iter (fun (label, s) -> show_perm label s) states;
  let base = mk (Some [ "*" ]) in
  let no_always = mk None in
  List.iter
    (fun dir ->
      show_perm (Printf.sprintf "shift%+d" dir) (M.permission_shift base dir);
      show_perm (Printf.sprintf "shift-na%+d" dir)
        (M.permission_shift no_always dir))
    [ 1; -1; 2; -2; 3; 0; 5 ];
  let always_stage = { base with stage = M.Always; selected = M.Confirm } in
  List.iter
    (fun dir ->
      show_perm (Printf.sprintf "shift-always%+d" dir)
        (M.permission_shift always_stage dir))
    [ 1; -1; 2 ];
  let reject_stage =
    { base with stage = M.Reject_stage; selected = M.Reject_option }
  in
  show_perm "shift-reject" (M.permission_shift reject_stage 1);
  let weird_sel = { base with selected = M.Cancel } in
  show_perm "shift-weird" (M.permission_shift weird_sel 1);
  show_perm "shift-weird-neg" (M.permission_shift weird_sel (-1));
  (* run transitions *)
  let run label state option =
    let next, reply = M.permission_run state option in
    show_perm label next;
    Printf.printf "perm-run %s reply=%s\n" label (reply_str reply)
  in
  List.iter
    (fun o -> run ("run-" ^ option_str o) base o)
    [ M.Once; M.Always_option; M.Reject_option; M.Confirm; M.Cancel ];
  List.iter
    (fun o -> run ("run-always-" ^ option_str o) always_stage o)
    [ M.Once; M.Always_option; M.Reject_option; M.Confirm; M.Cancel ];
  List.iter
    (fun o -> run ("run-reject-" ^ option_str o) reject_stage o)
    [ M.Once; M.Confirm; M.Cancel ];
  run "run-submitting" { base with submitting = true } M.Once;
  run "run-submitting-always"
    { always_stage with submitting = true } M.Confirm;
  (* reject / cancel / escape *)
  List.iter
    (fun (label, s) ->
      Printf.printf "perm-reject %s %s\n" label
        (reply_str (M.permission_reject s));
      show_perm (label ^ "-cancel") (M.permission_cancel s);
      show_perm (label ^ "-escape") (M.permission_escape s))
    [
      ("base", base);
      ("msg", { base with message = "  no way  " });
      ("msg-empty", { base with message = "   " });
      ("always", always_stage);
      ("reject", reject_stage);
      ("submitting", { base with submitting = true; message = "x" });
    ];
  (* make_reply message trimming *)
  List.iter
    (fun msg ->
      Printf.printf "make-reply %s %s\n" (opt msg)
        (reply_str (Some (M.make_reply base Permission.Once msg))))
    [ None; Some ""; Some "  "; Some " hi "; Some "a b" ]

(* ---------- form ---------- *)

let float_str f =
  if Float.is_nan f then "nan"
  else if f = Float.infinity then "inf"
  else if f = Float.neg_infinity then "-inf"
  else Int64.to_string (Int64.bits_of_float f)

let value_str = function
  | M.Str s -> "s:" ^ esc s
  | M.Num n -> "n:" ^ float_str n
  | M.Bool b -> "b:" ^ bool b
  | M.Str_list xs -> "l:" ^ strs xs

let answers_str xs =
  "[" ^ String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ value_str v) xs) ^ "]"

let show_form_state label (s : M.form_state) =
  Printf.printf
    "form-state %s id=%s field=%d answers=%s custom=[%s] sel=%d editing=%s ready=%s submitting=%s error=%s\n"
    label (esc s.form_id) s.field (answers_str s.answers)
    (String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) s.custom_text))
    s.selected (bool s.editing) (strs s.external_ready) (bool s.submitting)
    (esc s.error)

let opt_field id key ty = M.form_field ~key ty |> fun f -> { f with title = Some id }

let form1 : M.form =
  {
    id = "form1";
    session_id = "ses1";
    fields =
      [
        M.form_field ~key:"name" ~title:"Name" ~required:true
          ~min_length:2 ~max_length:5 ~placeholder:"Your name" M.F_string;
        M.form_field ~key:"age" ~title:"Age" M.F_integer;
        M.form_field ~key:"score" M.F_number;
        M.form_field ~key:"ok" ~title:"OK?" ~default:(M.Bool true) M.F_boolean;
        M.form_field ~key:"color" ~title:"Color"
          ~options:
            [
              { M.value = "red"; label = "Red"; description = Some "warm" };
              { M.value = "blue"; label = "Blue"; description = None };
            ]
          ~default:(M.Str "blue") M.F_string;
        M.form_field ~key:"tags" ~title:"Tags" ~custom:true
          ~options:
            [
              { M.value = "a"; label = "A"; description = None };
              { M.value = "b"; label = "B"; description = Some "bee" };
              { M.value = "c"; label = "C"; description = None };
            ]
          ~default:(M.Str_list [ "a" ]) M.F_multiselect;
        M.form_field ~key:"ext" ~url:"https://example.com" M.F_external;
      ];
  }

let form_custom_default : M.form =
  {
    id = "form2";
    session_id = "ses2";
    fields =
      [
        M.form_field ~key:"pick" ~custom:true
          ~options:
            [ { M.value = "x"; label = "X"; description = None } ]
          ~default:(M.Str "mine") M.F_string;
        M.form_field ~key:"plain" ~default:(M.Str "dflt") M.F_string;
      ];
  }

let form_empty : M.form = { id = "form0"; session_id = "ses0"; fields = [] }

let () =
  Printf.printf "== form basics ==\n";
  let fields =
    [
      ("name", List.nth form1.fields 0);
      ("age", List.nth form1.fields 1);
      ("score", List.nth form1.fields 2);
      ("ok", List.nth form1.fields 3);
      ("color", List.nth form1.fields 4);
      ("tags", List.nth form1.fields 5);
      ("ext", List.nth form1.fields 6);
      ("pick", List.nth form_custom_default.fields 0);
      ("unknown", M.form_field ~key:"u" (M.F_unknown "date"));
      ("ext-title", M.form_field ~key:"e" ~title:"T" ~url:"http://x" M.F_external);
      ("ext-nourl", M.form_field ~key:"e2" M.F_external);
    ]
  in
  List.iter
    (fun (label, f) ->
      Printf.printf "field %s label=%s textual=%s custom=%s placeholder=%s rows=[%s]\n"
        label (esc (M.form_label f))
        (bool (M.form_textual (Some f))) (bool (M.form_custom (Some f)))
        (esc (M.form_placeholder (Some f)))
        (String.concat ";"
           (List.map
              (fun (r : M.form_row) ->
                value_str r.value ^ "|" ^ esc r.label ^ "|" ^ opt r.description)
              (M.form_rows (Some f)))))
    fields;
  Printf.printf "field none textual=%s custom=%s placeholder=%s rows=%d selected=%d\n"
    (bool (M.form_textual None)) (bool (M.form_custom None))
    (esc (M.form_placeholder None))
    (List.length (M.form_rows None))
    (M.form_selected None (Some (M.Str "x")));
  (* form_selected *)
  let sel_cases =
    [
      ("color-red", List.nth form1.fields 4, Some (M.Str "red"));
      ("color-blue", List.nth form1.fields 4, Some (M.Str "blue"));
      ("color-other", List.nth form1.fields 4, Some (M.Str "green"));
      ("color-none", List.nth form1.fields 4, None);
      ("color-num", List.nth form1.fields 4, Some (M.Num 1.));
      ("pick-custom", List.nth form_custom_default.fields 0, Some (M.Str "mine"));
      ("pick-x", List.nth form_custom_default.fields 0, Some (M.Str "x"));
      ("ok-true", List.nth form1.fields 3, Some (M.Bool true));
      ("ok-false", List.nth form1.fields 3, Some (M.Bool false));
      ("ok-str", List.nth form1.fields 3, Some (M.Str "yes"));
      ("tags-list", List.nth form1.fields 5, Some (M.Str_list [ "a" ]));
      ("tags-str", List.nth form1.fields 5, Some (M.Str "b"));
      ("name-str", List.nth form1.fields 0, Some (M.Str "bob"));
    ]
  in
  List.iter
    (fun (label, f, v) ->
      Printf.printf "selected %s %d\n" label (M.form_selected (Some f) v))
    sel_cases;
  (* create / sync / unsupported / single / current / confirm *)
  show_form_state "create1" (M.form_create form1);
  show_form_state "create2" (M.form_create form_custom_default);
  show_form_state "create0" (M.form_create form_empty);
  let st1 = M.form_create form1 in
  show_form_state "sync-same" (M.form_sync st1 form1);
  show_form_state "sync-diff" (M.form_sync st1 form_custom_default);
  let unsupported_cases =
    [
      ("empty", form_empty);
      ("ok", form1);
      ( "conditional",
        {
          form_empty with
          fields = [ M.form_field ~key:"a" ~conditional:true M.F_string ];
        } );
      ( "pattern",
        {
          form_empty with
          fields = [ M.form_field ~key:"a" ~pattern:"^x" M.F_string ];
        } );
      ( "pattern-number",
        {
          form_empty with
          fields = [ M.form_field ~key:"a" ~pattern:"^x" M.F_number ];
        } );
      ( "unknown",
        {
          form_empty with
          fields = [ M.form_field ~key:"a" (M.F_unknown "date") ];
        } );
      ( "second-unknown",
        {
          form_empty with
          fields =
            [
              M.form_field ~key:"a" M.F_string;
              M.form_field ~key:"b" (M.F_unknown "file");
            ];
        } );
      ( "cond-after-unknown",
        {
          form_empty with
          fields =
            [
              M.form_field ~key:"a" (M.F_unknown "file");
              M.form_field ~key:"b" ~conditional:true M.F_string;
            ];
        } );
    ]
  in
  List.iter
    (fun (label, f) ->
      Printf.printf "unsupported %s %s single=%s\n" label
        (opt (M.form_unsupported f)) (bool (M.form_single f)))
    unsupported_cases;
  List.iter
    (fun ty ->
      let f =
        { form_empty with fields = [ M.form_field ~key:"a" ty ] }
      in
      Printf.printf "single-one %s\n" (bool (M.form_single f)))
    [ M.F_string; M.F_number; M.F_integer; M.F_boolean; M.F_multiselect;
      M.F_external; M.F_unknown "x" ];
  List.iter
    (fun idx ->
      let s = { st1 with field = idx } in
      Printf.printf "current %d %s confirm=%s\n" idx
        (match M.form_current form1 s with
         | None -> "-"
         | Some f -> esc f.key)
        (bool (M.form_confirm form1 s)))
    [ -1; 0; 3; 6; 7; 100 ]

let () =
  Printf.printf "== form move/set/pick ==\n";
  let st = M.form_create form1 in
  (* move on color field (index 4, 2 rows, no custom) *)
  let at idx sel = { st with field = idx; selected = sel; error = "err" } in
  List.iter
    (fun (idx, sel, dir) ->
      show_form_state
        (Printf.sprintf "move-%d-%d-%+d" idx sel dir)
        (M.form_move (at idx sel) form1 dir))
    [
      (4, 0, 1); (4, 1, 1); (4, 0, -1); (4, 1, -1); (4, 0, 5);
      (5, 0, 1); (5, 3, 1); (5, 0, -1); (5, 2, 2);
      (0, 0, 1); (3, 0, 1); (3, 1, 1); (6, 0, 1); (7, 0, 1);
      (4, 5, 1); (4, -3, 1);
    ];
  List.iter
    (fun idx ->
      show_form_state (Printf.sprintf "set-field-%d" idx)
        (M.form_set_field { st with error = "err" } form1 idx))
    [ -5; -1; 0; 1; 4; 6; 7; 100 ];
  (* toggle_multiselect *)
  List.iter
    (fun (label, cur, v) ->
      Printf.printf "toggle %s %s\n" label
        (strs (M.toggle_multiselect cur v)))
    [
      ("none", None, "a");
      ("empty", Some (M.Str_list []), "a");
      ("add", Some (M.Str_list [ "a" ]), "b");
      ("remove", Some (M.Str_list [ "a"; "b"; "a" ]), "a");
      ("wrong-type", Some (M.Str "a"), "a");
      ("bool", Some (M.Bool true), "x");
    ];
  (* pick *)
  let pick label form state = show_form_state label (M.form_pick state form) in
  pick "pick-color" form1 (at 4 0);
  pick "pick-color-blue" form1 (at 4 1);
  pick "pick-color-oob" form1 (at 4 5);
  pick "pick-color-neg" form1 (at 4 (-1));
  pick "pick-bool" form1 (at 3 1);
  pick "pick-tags-add" form1 (at 5 1);
  pick "pick-tags-remove" form1 (at 5 0);
  pick "pick-tags-custom" form1 (at 5 3);
  pick "pick-name-textual" form1 (at 0 0);
  pick "pick-age-textual" form1 (at 1 0);
  pick "pick-ext" form1 (at 6 0);
  pick "pick-confirm" form1 (at 7 0);
  let single_bool : M.form =
    {
      id = "fs";
      session_id = "ss";
      fields = [ M.form_field ~key:"ok" M.F_boolean ];
    }
  in
  pick "pick-single-bool" single_bool
    { (M.form_create single_bool) with selected = 1 };
  let single_pick : M.form =
    {
      id = "fp";
      session_id = "sp";
      fields =
        [
          M.form_field ~key:"c" ~custom:true
            ~options:[ { M.value = "x"; label = "X"; description = None } ]
            M.F_string;
        ];
    }
  in
  pick "pick-single-custom-row" single_pick
    { (M.form_create single_pick) with selected = 1 };
  pick "pick-single-x" single_pick
    { (M.form_create single_pick) with selected = 0 }

let () =
  Printf.printf "== form validate ==\n";
  let name = List.nth form1.fields 0 in
  let age = List.nth form1.fields 1 in
  let score = List.nth form1.fields 2 in
  let color = List.nth form1.fields 4 in
  let tags = List.nth form1.fields 5 in
  let req_tags = { tags with required = true } in
  let opt_name = { name with required = false } in
  let cases =
    [
      ("name-none", name, None);
      ("name-empty", name, Some (M.Str ""));
      ("name-short", name, Some (M.Str "a"));
      ("name-ok", name, Some (M.Str "bob"));
      ("name-long", name, Some (M.Str "bobbyy"));
      ("name-num", name, Some (M.Num 3.));
      ("name-bool", name, Some (M.Bool true));
      ("name-list", name, Some (M.Str_list [ "a" ]));
      ("optname-none", opt_name, None);
      ("optname-empty", opt_name, Some (M.Str ""));
      ("age-int", age, Some (M.Num 42.));
      ("age-frac", age, Some (M.Num 4.5));
      ("age-neg-frac", age, Some (M.Num (-4.5)));
      ("age-nan", age, Some (M.Num Float.nan));
      ("age-inf", age, Some (M.Num Float.infinity));
      ("age-neg-inf", age, Some (M.Num Float.neg_infinity));
      ("age-str", age, Some (M.Str "42"));
      ("age-none", age, None);
      ("score-frac", score, Some (M.Num 4.5));
      ("score-nan", score, Some (M.Num Float.nan));
      ("score-str", score, Some (M.Str "x"));
      ("color-red", color, Some (M.Str "red"));
      ("color-green", color, Some (M.Str "green"));
      ("color-empty", color, Some (M.Str ""));
      ("tags-empty", tags, Some (M.Str_list []));
      ("tags-req-empty", req_tags, Some (M.Str_list []));
      ("tags-req-none", req_tags, None);
      ("tags-req-one", req_tags, Some (M.Str_list [ "a" ]));
      ("bool-any", List.nth form1.fields 3, Some (M.Str "x"));
      ("ext-any", List.nth form1.fields 6, None);
      ("unknown-any", M.form_field ~key:"u" (M.F_unknown "d"), Some (M.Num 1.));
    ]
  in
  List.iter
    (fun (label, f, v) ->
      Printf.printf "validate-value %s %s\n" label
        (opt (M.form_validate_value f v)))
    cases;
  let custom_color = { color with custom = true } in
  Printf.printf "validate-value color-custom-green %s\n"
    (opt (M.form_validate_value custom_color (Some (M.Str "green"))));
  (* whole-form validate / answer / reply *)
  let st = M.form_create form1 in
  Printf.printf "validate create1 %s answer=%s reply=%s\n"
    (opt (M.form_validate form1 st))
    (match M.form_answer form1 st with None -> "-" | Some a -> answers_str a)
    (match M.form_reply form1 st with
     | None -> "-"
     | Some r -> esc r.session_id ^ "/" ^ esc r.form_id ^ answers_str r.answer);
  let filled =
    {
      st with
      answers =
        [
          ("name", M.Str "bob");
          ("age", M.Num 42.);
          ("ext", M.Bool true);
          ("extra", M.Str "ignored");
        ];
    }
  in
  Printf.printf "validate filled %s answer=%s\n"
    (opt (M.form_validate form1 filled))
    (match M.form_answer form1 filled with
     | None -> "-"
     | Some a -> answers_str a);
  let bad_name = { filled with answers = [ ("name", M.Str "a"); ("ext", M.Bool true) ] } in
  Printf.printf "validate bad-name %s\n" (opt (M.form_validate form1 bad_name));
  let no_ext = { filled with answers = [ ("name", M.Str "bob") ] } in
  Printf.printf "validate no-ext %s\n" (opt (M.form_validate form1 no_ext));
  let ext_false =
    { filled with answers = [ ("name", M.Str "bob"); ("ext", M.Bool false) ] }
  in
  Printf.printf "validate ext-false %s\n" (opt (M.form_validate form1 ext_false));
  let ext_str =
    { filled with answers = [ ("name", M.Str "bob"); ("ext", M.Str "yes") ] }
  in
  Printf.printf "validate ext-str %s\n" (opt (M.form_validate form1 ext_str));
  Printf.printf "validate empty-form %s answer=%s\n"
    (opt (M.form_validate form_empty (M.form_create form_empty)))
    (match M.form_answer form_empty (M.form_create form_empty) with
     | None -> "-"
     | Some a -> answers_str a);
  let dup_answers =
    {
      st with
      answers =
        [ ("name", M.Str "first"); ("name", M.Str "second"); ("ext", M.Bool true) ];
    }
  in
  Printf.printf "validate dup %s answer=%s\n"
    (opt (M.form_validate form1 dup_answers))
    (match M.form_answer form1 dup_answers with
     | None -> "-"
     | Some a -> answers_str a)

let () =
  Printf.printf "== form commit/acknowledge ==\n";
  let st = M.form_create form1 in
  let at idx = { st with field = idx; editing = true; submitting = true } in
  let commit label form state text =
    show_form_state label (M.form_commit_input state form text)
  in
  commit "commit-name" form1 (at 0) "  bob ";
  commit "commit-name-short" form1 (at 0) " a ";
  commit "commit-name-empty" form1 (at 0) "   ";
  commit "commit-age" form1 (at 1) "42";
  commit "commit-age-frac" form1 (at 1) "4.5";
  commit "commit-age-text" form1 (at 1) "abc";
  commit "commit-age-empty" form1 (at 1) "";
  commit "commit-score" form1 (at 2) "1.5e3";
  commit "commit-score-hex" form1 (at 2) "0x1p4";
  commit "commit-score-inf" form1 (at 2) "inf";
  commit "commit-score-neg-inf" form1 (at 2) "-Infinity";
  commit "commit-score-nan" form1 (at 2) "nan";
  commit "commit-score-underscore" form1 (at 2) "1_000.5";
  commit "commit-score-plus" form1 (at 2) "+2.5";
  commit "commit-score-dot" form1 (at 2) ".5";
  commit "commit-score-trailing-dot" form1 (at 2) "5.";
  commit "commit-score-junk" form1 (at 2) "5x";
  commit "commit-score-hex-nop" form1 (at 2) "0x10";
  commit "commit-bool" form1 (at 3) "yes";
  commit "commit-color" form1 (at 4) "red";
  commit "commit-color-bad" form1 (at 4) "green";
  commit "commit-tags-add" form1 (at 5) "b";
  commit "commit-tags-remove" form1 (at 5) "a";
  commit "commit-tags-empty" form1 (at 5) "";
  commit "commit-tags-custom" form1 (at 5) "mine";
  commit "commit-ext" form1 (at 6) "done";
  commit "commit-confirm" form1 (at 7) "x";
  let req_tags_form : M.form =
    {
      id = "ft";
      session_id = "st";
      fields =
        [
          M.form_field ~key:"tags" ~required:true ~custom:true
            ~options:[ { M.value = "a"; label = "A"; description = None } ]
            M.F_multiselect;
        ];
    }
  in
  commit "commit-tags-req-empty" req_tags_form
    (M.form_create req_tags_form) "";
  commit "commit-tags-req-add" req_tags_form
    (M.form_create req_tags_form) "a";
  (* acknowledge *)
  let ack label form state = show_form_state label (M.form_acknowledge state form) in
  ack "ack-not-ready" form1 (at 6);
  ack "ack-ready" form1 { (at 6) with external_ready = [ "ext" ] };
  ack "ack-wrong-field" form1 { (at 0) with external_ready = [ "name" ] };
  ack "ack-confirm" form1 { (at 7) with external_ready = [ "ext" ] };
  let single_ext : M.form =
    {
      id = "fe";
      session_id = "se";
      fields = [ M.form_field ~key:"ext" ~url:"http://x" M.F_external ];
    }
  in
  ack "ack-single" single_ext
    { (M.form_create single_ext) with external_ready = [ "ext" ] };
  (* blocker view *)
  let perm = M.permission_create { Permission.id = "p"; session_id = "s"; save = None } in
  let view_str label view =
    Printf.printf "blocker %s status=%s\n" label (esc (M.blocker_status view))
  in
  view_str "none" (M.pick_blocker_view ());
  view_str "perm" (M.pick_blocker_view ~permission:perm ());
  view_str "form" (M.pick_blocker_view ~form:st ());
  view_str "both" (M.pick_blocker_view ~permission:perm ~form:st ())

(* ---------- menus / variants ---------- *)

let show_menu label items =
  Printf.printf "menu %s [%s]\n" label
    (String.concat ";"
       (List.map
          (fun (i : M.menu_item) ->
            esc i.display ^ "|" ^ opt i.description ^ "|" ^ esc i.category
            ^ "|" ^ opt i.footer ^ "|" ^ bool i.current ^ "|"
            ^ esc i.keywords ^ "|" ^ esc i.value)
          items))

let agents : Agent.info list =
  [
    { id = "build"; name = "Build"; description = Some "primary agent";
      mode = Agent.Primary; hidden = false };
    { id = "plan"; name = "Plan"; description = None;
      mode = Agent.Primary; hidden = false };
    { id = "explore"; name = "Explore"; description = Some "search";
      mode = Agent.Subagent; hidden = false };
    { id = "general"; name = "General"; description = None;
      mode = Agent.All; hidden = false };
    { id = "secret"; name = "Secret"; description = Some "hidden";
      mode = Agent.All; hidden = true };
    { id = "hidden-sub"; name = "HS"; description = None;
      mode = Agent.Subagent; hidden = true };
  ]

let providers : M.catalog_provider list =
  [
    {
      id = "openai";
      name = "OpenAI";
      models =
        [
          { id = "gpt-x"; name = "GPT X"; cost_input = Some 1.5;
            status = "active"; variants = [ "high" ] };
          { id = "gpt-old"; name = "GPT Old"; cost_input = Some 0.;
            status = "deprecated"; variants = [] };
          { id = "gpt-x2"; name = "GPT X"; cost_input = None;
            status = "active"; variants = [] };
        ];
    };
    {
      id = "opencode";
      name = "OpenCode";
      models =
        [
          { id = "free-1"; name = "Free One"; cost_input = Some 0.;
            status = "active"; variants = [] };
          { id = "paid"; name = "paid"; cost_input = Some 2.;
            status = "beta"; variants = [] };
          { id = "negzero"; name = "Neg Zero"; cost_input = Some (-0.);
            status = "active"; variants = [] };
        ];
    };
    {
      id = "anthropic";
      name = "Anthropic";
      models =
        [
          { id = "claude"; name = "Claude"; cost_input = Some 0.;
            status = "active"; variants = [ "max" ] };
        ];
    };
    { id = "empty"; name = "Empty"; models = [] };
  ]

let () =
  Printf.printf "== menus ==\n";
  show_menu "agent-none" (M.agent_menu ~current:None agents);
  show_menu "agent-build" (M.agent_menu ~current:(Some "build") agents);
  show_menu "agent-explore" (M.agent_menu ~current:(Some "explore") agents);
  show_menu "agent-empty" (M.agent_menu ~current:None []);
  let item =
    M.menu_item ~display:"D" ~value:"v" ()
  in
  show_menu "item-defaults" [ item ];
  show_menu "item-full"
    [
      M.menu_item ~display:"D" ~value:"v" ~description:"desc"
        ~category:"cat" ~footer:"foot" ~current:true ~keywords:"kw" ();
    ];
  show_menu "model-none" (M.model_menu ~current:None providers);
  show_menu "model-current"
    (M.model_menu
       ~current:
         (Some (Model_ref.make ~provider_id:"opencode" ~model_id:"free-1" ()))
       providers);
  show_menu "model-current-deprecated"
    (M.model_menu
       ~current:
         (Some (Model_ref.make ~provider_id:"openai" ~model_id:"gpt-old" ()))
       providers);
  show_menu "model-empty" (M.model_menu ~current:None []);
  Printf.printf "model-menu-empty %s %s\n"
    (esc (M.model_menu_empty ~loaded:true))
    (esc (M.model_menu_empty ~loaded:false));
  show_menu "variant-none" (M.variant_menu ~current:None [ "low"; "high" ]);
  show_menu "variant-high" (M.variant_menu ~current:(Some "high") [ "low"; "high" ]);
  show_menu "variant-empty" (M.variant_menu ~current:None []);
  show_menu "variant-default-name"
    (M.variant_menu ~current:(Some "default") [ "default"; "low" ]);
  Printf.printf "footer rows=%d compact=%d\n" M.footer_menu_rows
    M.footer_compact_width;
  (* variant normalize/cycle/resolve *)
  List.iter
    (fun v ->
      Printf.printf "normalize %s = %s\n" (opt v)
        (opt (M.normalize_variant v)))
    [ None; Some "default"; Some "Default"; Some "high"; Some "" ];
  let cycle_cases =
    [
      (None, []); (None, [ "default" ]); (None, [ "low"; "high" ]);
      (Some "default", [ "low"; "high" ]);
      (Some "low", [ "low"; "high" ]);
      (Some "high", [ "low"; "high" ]);
      (Some "mid", [ "low"; "high" ]);
      (Some "low", [ "default"; "low"; "default"; "high" ]);
      (None, [ "only" ]); (Some "only", [ "only" ]);
    ]
  in
  List.iter
    (fun (cur, variants) ->
      Printf.printf "cycle %s %s = %s\n" (opt cur) (strs variants)
        (opt (M.cycle_variant cur variants)))
    cycle_cases;
  let resolve_cases =
    [
      (Some "high", Some "low", Some "low", [ "low"; "high" ]);
      (Some "default", Some "low", None, [ "low" ]);
      (None, Some "low", Some "high", [ "low"; "high" ]);
      (None, Some "mid", Some "high", [ "low"; "high" ]);
      (None, None, Some "high", [ "low"; "high" ]);
      (None, Some "default", Some "high", [ "high" ]);
      (None, Some "anything", None, []);
      (None, None, Some "anything", []);
      (None, None, None, [ "low" ]);
      (Some "unlisted", None, None, [ "low" ]);
    ]
  in
  List.iter
    (fun (input, session, saved, variants) ->
      Printf.printf "resolve-variant %s %s %s %s = %s\n" (opt input)
        (opt session) (opt saved) (strs variants)
        (opt (M.resolve_variant ~input ~session ~saved ~variants)))
    resolve_cases;
  (* format_model_label *)
  List.iter
    (fun (r, variant) ->
      Printf.printf "model-label %s %s = %s\n" (model_opt (Some r))
        (opt variant)
        (esc (M.format_model_label ~providers r variant)))
    [
      (Model_ref.make ~provider_id:"openai" ~model_id:"gpt-x" (), None);
      (Model_ref.make ~provider_id:"openai" ~model_id:"gpt-x" (), Some "high");
      (Model_ref.make ~provider_id:"openai" ~model_id:"unknown" (), None);
      (Model_ref.make ~provider_id:"nope" ~model_id:"m" (), Some "v");
      (Model_ref.make ~provider_id:"empty" ~model_id:"m" (), None);
    ];
  (* menu state *)
  let show_menu_state label (s : M.menu_state) =
    Printf.printf "menu-state %s sel=%d offset=%d limit=%d\n" label s.selected
      s.offset s.limit
  in
  show_menu_state "create" (M.menu_create ());
  show_menu_state "create-3" (M.menu_create ~limit:3 ());
  show_menu_state "create-0" (M.menu_create ~limit:0 ());
  show_menu_state "create-neg" (M.menu_create ~limit:(-2) ());
  let ms sel offset limit : M.menu_state = { selected = sel; offset; limit } in
  List.iter
    (fun (label, state, count) ->
      show_menu_state ("reconcile-" ^ label) (M.menu_reconcile state count))
    [
      ("empty", ms 0 0 8, 0); ("neg-count", ms 3 2 8, -1);
      ("clamp-high", ms 20 0 8, 10); ("clamp-neg", ms (-3) 0 8, 10);
      ("offset-up", ms 2 5 8, 20); ("offset-down", ms 15 0 8, 20);
      ("offset-same", ms 5 2 8, 20); ("offset-neg", ms 0 (-4) 8, 20);
      ("exact-end", ms 7 0 8, 20); ("past-end", ms 8 0 8, 20);
    ];
  List.iter
    (fun (label, state, count, dir) ->
      show_menu_state ("move-" ^ label) (M.menu_move state count dir))
    [
      ("down", ms 0 0 8, 20, 1); ("up-at-top", ms 0 0 8, 20, -1);
      ("down-at-end", ms 19 12 8, 20, 1); ("jump", ms 0 0 8, 20, 15);
      ("jump-back", ms 15 8 8, 20, -20); ("empty", ms 0 0 8, 0, 1);
      ("scroll", ms 7 0 8, 20, 1); ("scroll-up", ms 8 1 8, 20, -1);
    ];
  let items = M.variant_menu ~current:None
      [ "a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"; "i"; "j" ] in
  List.iter
    (fun (label, state) ->
      show_menu ("visible-" ^ label) (M.menu_visible state items))
    [ ("top", ms 0 0 8); ("mid", ms 5 3 4); ("past", ms 0 20 8);
      ("neg-offset", ms 0 (-2) 4); ("all", ms 0 0 100) ]

(* ---------- mentions ---------- *)

let show_candidates label xs =
  Printf.printf "candidates %s [%s]\n" label
    (String.concat ";"
       (List.map
          (fun (c : M.mention_candidate) ->
            (match c.kind with
             | M.Mention_agent -> "agent"
             | M.Mention_file -> "file"
             | M.Mention_reference -> "ref")
            ^ "|" ^ esc c.display ^ "|" ^ esc c.value ^ "|"
            ^ opt c.description ^ "|" ^ bool c.directory ^ "|" ^ opt c.mime)
          xs))

let references : M.reference list =
  [
    { name = "docs"; description = Some "Documentation"; source = "src1" };
    { name = "src"; description = None; source = "src2" };
    { name = "test"; description = Some ""; source = "src3" };
  ]

let files = [ "src/main.ml"; "src/"; "README.md"; ""; "a b.txt" ]

let () =
  Printf.printf "== mentions ==\n";
  List.iter
    (fun (text, cursor) ->
      Printf.printf "mention-query %s %d = %s\n" (esc text) cursor
        (match M.mention_query text cursor with
         | None -> "-"
         | Some (index, query) -> Printf.sprintf "%d:%s" index (esc query)))
    [
      ("", 0); ("hello", 5); ("@ag", 3); ("hi @ag", 6); ("hi @ag rest", 6);
      ("hi @ag rest", 11); ("a@b", 3); ("@a @b", 5); ("@a @b", 2);
      ("x\t@y", 4); ("x\n@y", 4); ("x\r@y", 4); ("@", 1); ("hi @", 4);
      ("@a b", 2); ("@a b", 4); ("@@x", 3); (" @x", 3); ("@x", 100);
      ("hi @ag", 3); ("hi @ag", 4);
    ];
  show_candidates "agents" (M.agent_mentions agents);
  show_candidates "files" (M.file_mentions files);
  show_candidates "refs" (M.reference_mentions references);
  List.iter
    (fun (q, t) ->
      Printf.printf "fuzzy-match %s %s = %s\n" (esc q) (esc t)
        (bool (M.fuzzy_match q t)))
    [
      ("", "abc"); ("a", ""); ("abc", "abc"); ("ac", "abc");
      ("ca", "abc"); ("ABC", "abc"); ("exp", "Explore");
      ("xyz", "abc"); ("a b", "a x b"); ("ab", "a b");
      ("caf", "café"); ("cafe", "café");
    ];
  List.iter
    (fun query ->
      show_candidates ("mention-candidates-" ^ query)
        (M.mention_candidates ~query ~agents ~files ~references))
    [ ""; "e"; "ex"; "gen"; "doc"; "s"; "xyz"; "a"; "te"; "e x" ];
  let cand value : M.mention_candidate =
    {
      kind = M.Mention_file;
      display = "@" ^ value;
      value;
      description = None;
      directory = false;
      mime = Some "text/plain";
    }
  in
  List.iter
    (fun (text, cursor, value) ->
      let next, at = M.apply_mention text cursor (cand value) in
      Printf.printf "apply-mention %s %d %s = %s %d\n" (esc text) cursor
        (esc value) (esc next) at)
    [
      ("hi @ag rest", 6, "agent1");
      ("@x", 2, "file.txt");
      ("no mention", 5, "x");
      ("hi @", 4, "y");
      ("a@b", 3, "z");
      ("@a @b end", 5, "second");
    ]

(* ---------- theme ---------- *)

let show_theme label (t : M.mini_theme) =
  Printf.printf
    "theme %s bg=%s ast=%s afbg=%s aft=%s fft=%s fffbg=%s ffft=%s sel=%s run=%s q=%s perm=%s ok=%s link=%s cat=[%s] warn=%s err=%s muted=%s text=%s shade=%s surface=%s pane=%s border=%s line=%s esys=%s euser=%s easst=%s ereas=%s etool=%s eerr=%s sl=%s sr=%s sls=%s\n"
    label (color t.background) (color t.action_secondary_text)
    (color t.action_focused_bg) (color t.action_focused_text)
    (color t.formfield_text) (color t.formfield_focused_bg)
    (color t.formfield_focused_text) (color t.selection) (color t.running)
    (color t.question) (color t.permission_color) (color t.success)
    (color t.link)
    (String.concat ";" (List.map color t.categorical))
    (color t.warning) (color t.error_color) (color t.muted) (color t.text)
    (color t.shade) (color t.surface) (color t.pane) (color t.border)
    (color t.line) (color t.entry_system) (color t.entry_user)
    (color t.entry_assistant) (color t.entry_reasoning) (color t.entry_tool)
    (color t.entry_error) (color t.splash_left) (color t.splash_right)
    (color t.splash_left_shadow)

let () =
  Printf.printf "== theme ==\n";
  show_theme "default" M.default_theme;
  show_theme "dark" (M.theme_of_tui Tui_theme.opencode_dark);
  show_theme "light" (M.theme_of_tui Tui_theme.opencode_light);
  show_theme "mono-light" (M.mono_theme Tui_theme.Light);
  show_theme "mono-dark" (M.mono_theme Tui_theme.Dark);
  let theme = M.default_theme in
  List.iter
    (fun kind ->
      Printf.printf "entry-color %s %s\n" (kind_str kind)
        (color (M.entry_color theme kind)))
    [ Mini.User; Mini.Assistant; Mini.Reasoning; Mini.Tool; Mini.System;
      Mini.Error_entry; Mini.Summary ];
  List.iter
    (fun (label, enabled) ->
      List.iter
        (fun kind ->
          Printf.printf "paint-entry %s %s %s\n" label (kind_str kind)
            (esc (M.paint_entry ~enabled theme { Mini.kind; text = "x" } "line")))
        [ Mini.User; Mini.Assistant; Mini.Error_entry ];
      Printf.printf "paint-menu %s sel=%s unsel=%s\n" label
        (esc (M.paint_menu_item ~enabled theme ~selected:true "row"))
        (esc (M.paint_menu_item ~enabled theme ~selected:false "row"));
      let perm =
        M.permission_create { Permission.id = "p"; session_id = "s"; save = None }
      in
      let form_state = M.form_create form1 in
      Printf.printf "paint-status %s prompt=%s perm=%s form=%s\n" label
        (esc (M.paint_status ~enabled theme M.Prompt_view "st"))
        (esc (M.paint_status ~enabled theme (M.Permission_view perm) "st"))
        (esc (M.paint_status ~enabled theme (M.Form_view form_state) "st"));
      Printf.printf "paint-rail %s %s empty=%s\n" label
        (esc (M.paint_prompt_rail ~enabled theme "|"))
        (esc (M.paint_prompt_rail ~enabled theme "")))
    [ ("enabled", true); ("disabled", false) ];
  let mono = M.mono_theme Tui_theme.Dark in
  Printf.printf "paint-mono %s %s\n"
    (esc (M.paint_menu_item mono ~selected:true "row"))
    (esc (M.paint_entry mono { Mini.kind = Mini.User; text = "x" } "hi"))
