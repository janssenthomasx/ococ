(* par101: selection/media/markdown long tail.
   Original v2.5.1: opentui selection is renderer-global
   (util/selection.ts copy on release; dialog.tsx selection
   release copies and must not dismiss; only selectable=false
   renderables excluded), markdown is CommonMark (paragraph
   soft breaks reflow, fence info string selects the code
   grammar via <code filetype>). *)
open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_par101: " ^ name)

let contains h n =
  let lh = String.length h and ln = String.length n in
  let rec go i = i + ln <= lh && (String.sub h i ln = n || go (i + 1)) in
  ln = 0 || go 0

let join = String.concat "\n"
let md ?(width = 60) t = Tui_message.markdown_lines ~color:false ~width t
let mdc t = join (Tui_message.markdown_lines ~color:true ~width:60 t)

let fg_seq ?(italic = false) ?(bold = false) (c : Tui_theme.color) =
  "\027["
  ^ (if bold then "1;" else "")
  ^ (if italic then "3;" else "")
  ^ Printf.sprintf "38;2;%d;%d;%d" c.r c.g c.b
  ^ "m"

let () =
  (* --- paragraph soft-wrap reflow --- *)
  let r = md ~width:20 "alpha bravo\ncharlie delta echo" in
  check "soft break reflows"
    (r = [ "alpha bravo charlie"; "delta echo" ]);
  let r = md ~width:20 "alpha bravo charlie\ndelta echo foxtrot\ngolf" in
  check "three lines reflow"
    (r = [ "alpha bravo charlie"; "delta echo foxtrot"; "golf" ]);
  (* hard breaks keep the boundary *)
  let r = md ~width:20 "alpha bravo\\\ncharlie delta" in
  check "backslash hard break"
    (r = [ "alpha bravo"; "charlie delta" ]);
  let r = md ~width:20 "alpha bravo  \ncharlie delta" in
  check "two-space hard break"
    (r = [ "alpha bravo"; "charlie delta" ]);
  (* inline span across a soft break *)
  let r = join (md ~width:40 "**alpha\nbravo** rest") in
  check "bold across soft break"
    (contains r "alpha bravo rest" && not (contains r "**"));
  (* setext heading over a reflowed paragraph *)
  let r = join (md ~width:40 "alpha bravo\ncharlie\n===") in
  check "setext multi-line" (contains r "alpha bravo charlie");
  (* list / heading interrupt, not joined *)
  let r = md ~width:40 "alpha bravo\n- charlie delta" in
  check "list interrupts"
    (List.length r = 2 && contains (join r) "- charlie delta");
  let r = md ~width:40 "alpha bravo\n\ncharlie delta" in
  check "blank separates"
    (r = [ "alpha bravo"; ""; "charlie delta" ]);
  (* source mode stays verbatim per line *)
  let r =
    Tui_message.markdown_lines ~color:false
      ~mode:Tui_message.Source ~width:20 "alpha bravo\ncharlie delta echo"
  in
  check "source verbatim"
    (r = [ "alpha bravo"; "charlie delta echo" ]);

  (* --- fence language reaches syntax_line --- *)
  let theme = Tui_theme.default in
  let syn = theme.Tui_theme.syntax in
  let py = mdc "```python\n# note\nlet = 1\ndef f():\n```" in
  check "python hash comment"
    (contains py (fg_seq ~italic:true syn.comment ^ "# note"));
  check "python let not keyword"
    (not (contains py (fg_seq ~italic:true syn.keyword ^ "let")));
  check "python def function"
    (contains py (fg_seq syn.function_ ^ "def"));
  let ml = mdc "```ocaml\n# note\nlet x = 1 (* c *)\n```" in
  check "ocaml hash not comment"
    (not (contains ml (fg_seq ~italic:true syn.comment ^ "# note")));
  check "ocaml let keyword"
    (contains ml (fg_seq ~italic:true syn.keyword ^ "let"));
  check "ocaml block comment"
    (contains ml (fg_seq ~italic:true syn.comment ^ "(* c *)"));
  let js = mdc "```ts\n// note\n#field = 1\n```" in
  check "ts slash comment"
    (contains js (fg_seq ~italic:true syn.comment ^ "// note"));
  check "ts hash not comment"
    (not (contains js (fg_seq ~italic:true syn.comment ^ "#field")));
  let json = mdc "```json\n{\"key\": \"value\", \"n\": 42}\n```" in
  check "json key property color"
    (contains json (fg_seq syn.variable ^ "\"key\""));
  check "json value string color"
    (contains json (fg_seq syn.string_ ^ "\"value\""));
  let diff = mdc "```diff\n@@ -1 +1 @@\n-old line\n+new line\n```" in
  check "diff hunk info"
    (contains diff
       (fg_seq ~bold:true theme.Tui_theme.text_feedback_info.base
       ^ "@@ -1 +1 @@"));
  check "diff add success"
    (contains diff
       (fg_seq theme.Tui_theme.text_feedback_success.base ^ "+new line"));
  check "diff del error"
    (contains diff
       (fg_seq theme.Tui_theme.text_feedback_error.base ^ "-old line"));
  let plain = mdc "```\nlet x = 1\n```" in
  check "no-lang fence plain"
    (contains plain
       (fg_seq theme.Tui_theme.markdown.code_block ^ "let x = 1")
    && not (contains plain (fg_seq ~italic:true syn.keyword ^ "let")));
  let unknown = mdc "```nosuchlang\nlet x = 1\n```" in
  check "unknown-lang fence plain"
    (contains unknown
       (fg_seq theme.Tui_theme.markdown.code_block ^ "let x = 1"));

  (* --- selection helpers --- *)
  let make_state ~width ~height body =
    let session = Session.create_new ~title:"par101" () in
    Session.add_user session "question";
    ignore
      (Session.add_message session
         (Message.assistant_text ~agent:"build"
            ~model:
              { Message.id = "m"; providerID = "test"; variant = None }
            body));
    let tui =
      Tui.create ~model:"m" ~provider:"test" ~directory:"/tmp/proj"
        ~color_enabled:false session
    in
    Tui_app.create ~width ~height tui
  in
  let mouse kind x y = `Mouse (kind, (x, y), []) in
  let step ~now st ev = Tui_app.step_term_event ~now st ev in
  let find_word ~width ~height st word =
    let lines =
      Tui_app.render_lines ~color:false ~width ~height st
    in
    let rec go y = function
      | [] -> failwith ("word not visible: " ^ word)
      | line :: rest -> (
          let rec search i =
            if i + String.length word > String.length line then None
            else if String.sub line i (String.length word) = word
            then Some (Tui.text_width (String.sub line 0 i), y)
            else search (i + 1)
          in
          match search 0 with
          | Some cell -> cell
          | None -> go (y + 1) rest)
    in
    go 0 lines
  in
  let click ~now st x y =
    let st, _ = step ~now st (mouse (`Press `Left) x y) in
    step ~now:(now +. 0.01) st (mouse `Release x y)
  in

  (* --- copy after autoscroll includes off-viewport part --- *)
  let body =
    List.init 60 (fun i ->
        Printf.sprintf "- row%02d delta echo foxtrot" i)
    |> String.concat "\n"
  in
  let st = make_state ~width:100 ~height:24 body in
  let st = { st with Tui_app.transcript_offset = Some 0 } in
  let x, y = find_word ~width:100 ~height:24 st "row02" in
  let st, _ = step ~now:1000. st (mouse (`Press `Left) x y) in
  let st, _ = step ~now:1000.05 st (mouse `Drag x (y + 3)) in
  check "selecting" st.Tui_app.text_selecting;
  (* pointer below the transcript viewport arms autoscroll *)
  let st, _ = step ~now:1000.1 st (mouse `Drag x 23) in
  check "autoscroll armed" (st.Tui_app.sel_autoscroll <> None);
  let st =
    let rec ticks st now n =
      if n = 0 then st
      else ticks (Tui_app.tick ~now st) (now +. 0.06) (n - 1)
    in
    ticks st 1000.2 40
  in
  (* anchor scrolled off the top of the viewport *)
  (match st.Tui_app.text_selection with
   | Some ((_, ay), _) -> check "anchor off-viewport" (ay < 0)
   | None -> check "anchor off-viewport" false);
  let _st, action = step ~now:1003. st (mouse `Release x 23) in
  (match action with
   | Tui_app.Copy_selection text ->
       check "copy includes off-viewport anchor row"
         (contains text "row02");
       check "copy includes rows past first viewport"
         (contains text "row30" || contains text "row40");
       check "copy spans more than a viewport"
         (List.length (String.split_on_char '\n' text) > 20)
   | _ -> check "autoscroll release copies" false);

  (* --- multi-click in dialog --- *)
  let st = make_state ~width:120 ~height:36 "hello world" in
  let st, _ = Tui_app.dispatch_command st "command.palette.show" in
  check "palette open" (st.Tui_app.dialog <> None);
  let x, y = find_word ~width:120 ~height:36 st "Search" in
  let st, _ = click ~now:2000. st (x + 2) y in
  let st, action = click ~now:2000.2 st (x + 2) y in
  (match action with
   | Tui_app.Copy_selection text ->
       check "dialog double-click copies word" (text = "Search")
   | _ -> check "dialog double-click copies word" false);
  check "dialog stays open after selection copy"
    (st.Tui_app.dialog <> None);
  let _st, action = click ~now:2000.4 st (x + 2) y in
  (match action with
   | Tui_app.Copy_selection text ->
       check "dialog triple-click copies line"
         (contains text "Search" && String.length text > 6)
   | _ -> check "dialog triple-click copies line" false);

  (* --- multi-click in diff viewer --- *)
  let st = make_state ~width:120 ~height:40 "hello world" in
  let st =
    {
      st with
      Tui_app.screens =
        {
          st.Tui_app.screens with
          Tui_screens.diff_files =
            [
              {
                Tui_feature.file = "src/alpha.ml";
                patch = "@@ -1 +1 @@\n-oldvalue\n+newvalue\n";
                additions = 1;
                deletions = 1;
                status = "modified";
              };
            ];
        };
    }
  in
  let st, _ = Tui_app.dispatch_command st "diff.open" in
  check "diff open"
    (match st.Tui_app.panel with Some (Tui_app.Diff, _) -> true | _ -> false);
  let x, y = find_word ~width:120 ~height:40 st "newvalue" in
  let st, _ = click ~now:3000. st (x + 2) y in
  let st, action = click ~now:3000.2 st (x + 2) y in
  (match action with
   | Tui_app.Copy_selection text ->
       check "diff double-click copies word" (text = "newvalue")
   | _ -> check "diff double-click copies word" false);
  check "diff stays open after selection copy"
    (match st.Tui_app.panel with Some (Tui_app.Diff, _) -> true | _ -> false);
  let _st, action = click ~now:3000.4 st (x + 2) y in
  (match action with
   | Tui_app.Copy_selection text ->
       check "diff triple-click copies line" (contains text "newvalue")
   | _ -> check "diff triple-click copies line" false);

  print_endline "test_par101 ok"
