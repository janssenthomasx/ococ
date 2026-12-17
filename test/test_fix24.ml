(* Batch24 fix24 regressions for the census5 full-run failures:
   - DiffBaseDialog navigation must not re-search/replace options
     (only a filter change does, DiffBaseDialog onFilter), so the
     moved selection survives and Enter picks it.
   - Typing in DiffBaseDialog still re-searches via
     diff_branch_search.
   - System prompt carries the question guidance when the
     question tool is advertised. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("fix24: " ^ name)

let () =
  let session = Session.create_new () in
  let branches = [ "main"; "origin/dev"; "feature/x" ] in
  let screens =
    {
      Tui_screens.default_data with
      diff_branches = branches;
      diff_source = "branch";
      diff_source_detail = Some "vs main";
      diff_branch_search =
        (fun search ->
          Ok
            (List.filter
            (fun name ->
               search = ""
               || System_prompt.contains name search)
             branches));
    }
  in
  let tui =
    Tui.create ~agent:"build" ~model:"big-pickle" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state =
    Tui_app.create ~width:120 ~height:40 tui
    |> fun state -> Tui_app.set_screens state screens
  in
  let state = Tui_app.open_dialog state Tui_app.Diff_base in
  let state = Tui_app.tick ~now:(Unix.gettimeofday () +. 1.) state in
  let selected state =
    match state.Tui_app.dialog with
    | Some (_, dialog) ->
        Option.map
          (fun (item : Tui_dialog.item) -> item.value)
          (Tui_dialog.selected_option dialog)
    | None -> None
  in
  check "initial selection is current base" (selected state = Some "main");
  (* Down navigation: filter unchanged, options/selection move. *)
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Down, []))
  in
  check "down moves selection" (selected state = Some "origin/dev");
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Down, []))
  in
  check "down again" (selected state = Some "feature/x");
  let state, _ = Tui_app.step_term_event state (`Key (`Arrow `Up, [])) in
  check "up moves back" (selected state = Some "origin/dev");
  (* Enter picks the navigated branch. *)
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  check "enter picks origin/dev"
    (action = Tui_app.Command "diff.base:origin/dev");
  check "diff_base recorded" (state.screens.diff_base = Some "origin/dev");
  (* Typing re-searches: filter "feature" leaves one branch. *)
  let state = Tui_app.open_dialog state Tui_app.Diff_base in
  let state = Tui_app.tick ~now:(Unix.gettimeofday () +. 1.) state in
  let type_text state text =
    String.fold_left
      (fun state c ->
        fst (Tui_app.step_term_event state (`Key (`ASCII c, []))))
      state text
  in
  let state = type_text state "feature" in
  let state = Tui_app.tick ~now:(Unix.gettimeofday () +. 1.) state in
  let state = Tui_app.tick ~now:(Unix.gettimeofday () +. 2.) state in
  check "filter re-searches" (selected state = Some "feature/x");
  (match state.Tui_app.dialog with
   | Some (_, dialog) ->
       check "filter narrows options"
         (List.map (fun (item : Tui_dialog.item) -> item.value)
            dialog.options
          = [ "feature/x" ])
   | None -> check "dialog open" false);
  (* Question guidance follows the advertised tool set. *)
  let baseline = System_prompt.make [ "read"; "question" ] in
  check "question guidance present"
    (System_prompt.contains baseline "use the `question` tool");
  let bare = System_prompt.make [ "read" ] in
  check "question guidance absent without tool"
    (not (System_prompt.contains bare "use the `question` tool"));
  print_endline "test_fix24 ok"
