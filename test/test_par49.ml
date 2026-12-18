(* par49: unconnected surfaces vs original v2.5.1.
   - routes/session/location-missing.tsx recovery screen
   - component/session-tabs.tsx TabContextMenu + Recently closed
   - routes/session Pending steer dialog
   - routes/session CompactionQueued divider
   - feature-plugins/prompt/btw.tsx /btw prompt dialog *)

open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_par49: " ^ name)

let contains needle lines =
  List.exists
    (fun line ->
      let n = String.length needle and m = String.length line in
      let rec go i =
        i + n <= m && (String.sub line i n = needle || go (i + 1))
      in
      go 0)
    lines

let count needle lines =
  List.fold_left
    (fun acc line ->
      let n = String.length needle and m = String.length line in
      let rec go i =
        i + n <= m && (String.sub line i n = needle || go (i + 1))
      in
      if go 0 then acc + 1 else acc)
    0 lines

let session_with ?location title text =
  let session = Session.create_new ~title ?location () in
  Session.add_user session text;
  session

let state_of ?(width = 120) ?(height = 36) session =
  let tui =
    Tui.create ~agent:"build" ~model:"m0" ~provider:"p0"
      ~directory:session.Session.location.directory
      ~color_enabled:false session
  in
  Tui_app.create ~width ~height tui

let lines state =
  Tui_app.render_lines ~color:false ~width:(Tui_app.width state)
    ~height:(Tui_app.height state) state

let key event state = Tui_app.step_term_event state event
let enter = `Key (`ASCII 'M', [ `Ctrl ])
let esc = `Key (`Escape, [])

let type_text state text =
  String.fold_left
    (fun state c -> fst (key (`Key (`ASCII c, [])) state))
    state text

let mouse kind x y state =
  Tui_app.step_term_event state (`Mouse (kind, (x, y), []))

let () =
  (* --- /btw prompt dialog --- *)
  let session = session_with "Alpha" "first question" in
  let state = state_of session in
  let state, action = Tui_app.submit_prompt state "/btw" in
  check "btw empty continues" (action = Tui_app.Continue);
  check "btw prompt title" (contains "/btw" (lines state));
  check "btw prompt placeholder" (contains "Ask anything" (lines state));
  let state = type_text state "why sky" in
  let state, action = key enter state in
  check "btw submit command" (action = Tui_app.Command "btw:why sky");
  check "btw answer panel" (contains "why sky" (lines state));
  (* esc cancels without a command *)
  let state = state_of session in
  let state, _ = Tui_app.dispatch_command state "session.aside" in
  check "aside keybind opens prompt"
    (contains "Ask anything" (lines state));
  let state, action = key esc state in
  check "btw esc closes" (state.panel = None && action = Tui_app.Continue);
  (* inline question skips the prompt, trimmed *)
  let state = state_of session in
  let _state, action = Tui_app.submit_prompt state "/btw  hello  " in
  check "btw inline trimmed" (action = Tui_app.Command "btw:hello");
  (* home route: Open a session first *)
  let home = Session.create_new () in
  let state = state_of home in
  let state, action = Tui_app.dispatch_command state "session.aside" in
  check "btw home toast"
    (action = Tui_app.Continue
    && contains "Open a session first" (lines state));

  (* --- compaction queued divider --- *)
  let session = session_with "Alpha" "first question" in
  let state = state_of session in
  let state, action = Tui_app.dispatch_command state "session.compact" in
  check "compact dispatches directly"
    (action = Tui_app.Command "session.compact" && state.panel = None);
  check "queued divider shown"
    (count "Compaction queued" (lines state) = 1);
  let state, action = Tui_app.dispatch_command state "session.compact" in
  check "compact duplicate suppressed" (action = Tui_app.Continue);
  check "queued divider still one"
    (count "Compaction queued" (lines state) = 1);
  (* running compaction message replaces the divider *)
  ignore (Session.add_message session
    (Message.Compaction
       {
         base = Message.base ();
         status = Message.Compaction_running { summary = "" };
         reason = "manual";
       }));
  check "running replaces queued"
    (not (contains "Compaction queued" (lines state)));

  (* --- session location unavailable --- *)
  let gone = "/tmp/par49-gone-" ^ string_of_int (Unix.getpid ()) in
  let session =
    session_with
      ~location:{ Session.directory = gone; workspaceID = None }
      "Alpha" "first question"
  in
  let state = state_of session in
  let rendered = lines state in
  check "location title"
    (contains "Session location unavailable" rendered);
  check "location directory" (contains gone rendered);
  check "location body"
    (contains "Choose another directory to continue this session."
       rendered);
  check "location action" (contains "Choose directory" rendered);
  check "location enter hint" (contains "enter confirm" rendered);
  (* typing never reaches the composer *)
  let state2, _ = key (`Key (`ASCII 'x', [])) state in
  check "location typing consumed" (state2.input.Tui_input.text = "");
  (* enter opens Workspaces in recovery mode *)
  let state3, _ = key enter state in
  check "location enter opens workspaces"
    (state3.dialog <> None && state3.Tui_app.workspace_recovery);
  check "workspaces dialog title" (contains "Worktrees" (lines state3));
  (* existing directory: no recovery screen *)
  let session = session_with "Alpha" "first question" in
  let state = state_of session in
  check "valid location no recovery"
    (not (contains "Session location unavailable" (lines state)));

  (* --- tab context menu --- *)
  let a = session_with "Alpha" "first question" in
  let b = session_with "Beta" "second question" in
  let state = state_of a in
  let state =
    {
      state with
      Tui_app.tabs =
        Tui_sidebar.create_tabs
          [
            Tui_sidebar.make_tab ~title:"Alpha" (Session.id a);
            Tui_sidebar.make_tab ~title:"Beta" (Session.id b);
          ]
          (Session.id a);
    }
  in
  (* right-click first tab *)
  let state, _ = mouse (`Press `Right) 5 0 state in
  let rendered = lines state in
  check "tab menu new" (contains "New session" rendered);
  check "tab menu rename" (contains "Rename" rendered);
  check "tab menu copy id" (contains "Copy session ID" rendered);
  check "tab menu close" (contains "Close" rendered);
  check "tab menu no recently"
    (not (contains "Recently closed tabs" rendered));
  (* esc closes *)
  let state, _ = key esc state in
  check "tab menu esc" (state.Tui_app.tab_menu = None);
  (* copy session ID action: menu rows start at y=1, copy is row 3 *)
  let state, _ = mouse (`Press `Right) 5 0 state in
  let state, _ = mouse (`Press `Left) 5 3 state in
  let state, action = mouse `Release 5 3 state in
  check "tab menu copy action"
    (action = Tui_app.Copy_selection (Session.id a));
  check "tab menu copy toast"
    (contains "Session ID copied to clipboard" (lines state));
  (* close action records recently closed *)
  let state, _ = mouse (`Press `Right) 5 0 state in
  let state, _ = mouse (`Press `Left) 5 4 state in
  let state, action = mouse `Release 5 4 state in
  check "tab menu close action"
    (action = Tui_app.Command ("session.tab.closed:" ^ Session.id a));
  check "closed recorded"
    (List.length state.tabs.Tui_sidebar.closed = 1);
  (* right-click the + add tab: Recently closed list *)
  let add_x =
    let rec find x =
      if x >= 120 then failwith "add tab not found"
      else if Tui_sidebar.add_at_horizontal ~width:120 state.tabs x
      then x
      else find (x + 1)
    in
    find 0
  in
  let state, _ = mouse (`Press `Right) add_x 0 state in
  let rendered = lines state in
  check "recently header" (contains "Recently closed tabs" rendered);
  check "recently lists alpha" (contains "Alpha" rendered);
  (* reopen Alpha: header row y=1, entry y=2 *)
  let state, _ = mouse (`Press `Left) add_x 2 state in
  let state, action = mouse `Release add_x 2 state in
  check "recently reopen action"
    (action = Tui_app.Activate_session (Session.id a));
  check "recently reopened tab"
    (List.exists
       (fun (tab : Tui_sidebar.tab) -> tab.session_id = Session.id a)
       state.tabs.Tui_sidebar.tabs);
  check "recently stack consumed"
    (state.tabs.Tui_sidebar.closed = []);
  (* empty recently closed *)
  let add_x =
    let rec find x =
      if x >= 120 then failwith "add tab not found"
      else if Tui_sidebar.add_at_horizontal ~width:120 state.tabs x
      then x
      else find (x + 1)
    in
    find 0
  in
  let state, _ = mouse (`Press `Right) add_x 0 state in
  check "recently empty"
    (contains "No recently closed tabs" (lines state));
  let state, _ = mouse (`Press `Left) 0 20 state in
  check "menu outside click closes" (state.Tui_app.tab_menu = None);

  (* --- pending steer dialog --- *)
  let updates = ref [] in
  Tui_app.set_pending_hooks
    ~admit:(fun _ -> ())
    ~update:(fun _session_id pending_id action ->
      updates := (pending_id, action) :: !updates);
  let session = session_with "Alpha" "first question" in
  let state = state_of session in
  let state, _ = Tui_app.submit_prompt state "do the thing" in
  let state, _ = Tui_app.submit_prompt state "steer this please" in
  check "steer pending"
    (match state.queued with
     | [ entry ] -> entry.pending_delivery = Tui_app.Steer
     | _ -> false);
  let pending_id = (List.hd state.queued).pending_id in
  (* click the steer row *)
  let rendered = lines state in
  let row =
    rendered
    |> List.mapi (fun i line -> (i, line))
    |> List.filter (fun (_, line) -> contains "steer this please" [ line ])
    |> List.rev |> List.hd |> fst
  in
  let state, _ = mouse (`Press `Left) 10 row state in
  let state, _ = mouse `Release 10 row state in
  let rendered = lines state in
  check "pending steer dialog"
    (match state.dialog with
     | Some (Tui_app.Pending_steer, dialog) ->
         dialog.Tui_dialog.title = "Pending steer"
     | _ -> false);
  check "pending steer options"
    (contains "Move to queue" rendered && contains "Delete" rendered);
  (* select Move to queue *)
  let state, _ = Tui_app.select_dialog state Tui_app.Pending_steer "queue" in
  check "steer moved to queue"
    (match state.queued with
     | [ entry ] -> entry.pending_delivery = Tui_app.Queue
     | _ -> false);
  check "queue update hook" (!updates = [ (pending_id, `Queue) ]);
  (* delete path *)
  let state =
    {
      state with
      queued =
        List.map
          (fun entry ->
            { entry with Tui_app.pending_delivery = Tui_app.Steer })
          state.queued;
      pending_steer_target = Some pending_id;
    }
  in
  let state, _ =
    Tui_app.select_dialog state Tui_app.Pending_steer "cancel"
  in
  check "steer deleted" (state.queued = []);
  check "cancel update hook"
    (!updates = [ (pending_id, `Cancel); (pending_id, `Queue) ]);
  print_endline "test_par49 ok"
