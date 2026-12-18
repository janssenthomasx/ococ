open Ocaml_opencode_lib

let step state key = fst (Tui_input.step state key)
let type_text state text =
  let rec go state i =
    if i >= String.length text then state
    else
      let len =
        let c = Char.code text.[i] in
        if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4
      in
      go (step state (Tui_input.Char (String.sub text i len))) (i + len)
  in
  go state 0

let () =
  (* Multiline editing and cursor movement *)
  let s = Tui_input.create () in
  let s = type_text s "hello world" in
  assert (s.Tui_input.text = "hello world" && s.cursor = 11);
  let s = step s Tui_input.Newline in
  let s = type_text s "second line" in
  assert (s.text = "hello world\nsecond line");
  let s = step s Tui_input.Line_home in
  assert (s.cursor = 12);
  let s = step s Tui_input.Line_end in
  assert (s.cursor = String.length s.text);
  let s = step s Tui_input.Up in
  (* up within textarea keeps column, does not recall history *)
  assert (s.cursor = 11);
  let s = step s Tui_input.Down in
  assert (s.cursor = String.length s.text);
  (* word movement and deletion *)
  let s = Tui_input.of_text "foo bar_baz qux" in
  let s = step s Tui_input.Word_backward in
  assert (s.cursor = 12);
  let s = step s Tui_input.Delete_word_backward in
  assert (s.text = "foo qux" && s.cursor = 4);
  let s = step s Tui_input.Buffer_home in
  let s = step s Tui_input.Word_forward in
  assert (s.cursor = 3);
  let s = step s Tui_input.Delete_word_forward in
  assert (s.text = "foo");
  (* selection *)
  let s = Tui_input.of_text "abcdef" in
  let s = step s Tui_input.Select_all in
  assert (Tui_input.selected_text s = "abcdef");
  let s = type_text s "x" in
  assert (s.text = "x" && s.cursor = 1);
  let s = Tui_input.of_text "abcdef" in
  let s = step s Tui_input.Select_buffer_home in
  assert (Tui_input.selected_text s = "abcdef");
  let s = step s Tui_input.Left in
  assert (s.cursor = 0 && s.anchor = None);
  (* delete to line start/end, delete line *)
  let s = Tui_input.of_text "one\ntwo three\nfour" in
  let s = { s with Tui_input.cursor = 8 } in
  let s = step s Tui_input.Delete_to_line_start in
  assert (s.text = "one\nthree\nfour");
  let s = step s Tui_input.Delete_to_line_end in
  assert (s.text = "one\n\nfour");
  let s = { s with Tui_input.cursor = 4 } in
  let s = step s Tui_input.Delete_line in
  assert (s.text = "one\nfour");
  (* undo/redo *)
  let s = Tui_input.create () in
  let s = type_text s "ab" in
  let s = step s Tui_input.Undo in
  assert (s.text = "a");
  let s = step s Tui_input.Redo in
  assert (s.text = "ab");
  (* shell mode: ! only into empty prompt, esc/backspace/ctrl+c exit *)
  let s = Tui_input.create () in
  let s = step s (Tui_input.Char "!") in
  assert (s.mode = Tui_input.Shell && s.text = "");
  let s = type_text s "ls" in
  let s = step s Tui_input.Escape in
  assert (s.mode = Tui_input.Normal && s.text = "ls");
  let s = Tui_input.create () in
  let s = step s (Tui_input.Char "!") in
  let s = step s Tui_input.Backspace in
  assert (s.mode = Tui_input.Normal);
  let s = Tui_input.of_text "a!" in
  assert (s.mode = Tui_input.Normal && s.text = "a!");
  (* submit: history appended, exit words, empty ignored *)
  let s = Tui_input.create () in
  let s, action = Tui_input.step s Tui_input.Enter in
  assert (action = Tui_input.Continue);
  let s = type_text s "first prompt" in
  let s, action = Tui_input.step s Tui_input.Enter in
  assert (action = Tui_input.Submit { text = "first prompt"; mode = Tui_input.Normal; files = [] });
  assert (s.text = "" && List.length s.history = 1);
  let s = type_text s "exit" in
  let _, action = Tui_input.step s Tui_input.Enter in
  assert (action = Tui_input.Exit);
  (* history recall: draft saved, edited entry blocks move, dedup, cap 50 *)
  let s = Tui_input.create () in
  let submit_text s text =
    let s = type_text s text in
    fst (Tui_input.step s Tui_input.Enter)
  in
  let s = submit_text s "one" in
  let s = submit_text s "two" in
  let s = submit_text s "two" in
  assert (List.length s.history = 2);
  let s = type_text s "draft" in
  let s = step s Tui_input.Buffer_home in
  let s = step s Tui_input.Up in
  assert (s.text = "two" && s.cursor = 0);
  let s = step s Tui_input.Up in
  assert (s.text = "one");
  let s = step s Tui_input.Up in
  assert (s.text = "one");
  let s = { s with Tui_input.cursor = String.length s.text } in
  let s = step s Tui_input.Down in
  assert (s.text = "two" && s.cursor = 3);
  let s = step s Tui_input.Down in
  assert (s.text = "draft");
  (* edited history entry cannot be left by moving *)
  let s = step s Tui_input.Buffer_home in
  let s = step s Tui_input.Up in
  let s = type_text s "x" in
  let s = step s Tui_input.Buffer_home in
  let s2 = step s Tui_input.Up in
  assert (s2.text = s.text);
  (* history cap *)
  let s =
    List.fold_left
      (fun s i -> submit_text s (Printf.sprintf "p%d" i))
      (Tui_input.create ()) (List.init 60 (fun i -> i))
  in
  assert (List.length s.history = 50);
  assert ((List.hd s.history).Tui_input.text = "p10");
  (* paste: small inserts verbatim, large folds, submit expands *)
  let s = Tui_input.create () in
  let s = step s (Tui_input.Paste "a\r\nb") in
  assert (s.text = "a\nb" && s.pasted = []);
  let big = "l1\nl2\nl3\nl4" in
  let s = Tui_input.create () in
  let s = step s (Tui_input.Paste big) in
  assert (s.text = "[Pasted ~4 lines] ");
  assert (List.length s.pasted = 1);
  assert (Tui_input.expanded_text s = big ^ " ");
  (* pasting same folded text again expands the chip *)
  let s = step s (Tui_input.Paste big) in
  assert (s.text = big ^ " " && s.pasted = []);
  (* paste_full config inserts verbatim; ANSI stripped *)
  let s = Tui_input.create ~paste_full:true () in
  let s = step s (Tui_input.Paste "\027[31mred\027[0m\nx\ny") in
  assert (s.text = "red\nx\ny");
  (* long single-line paste folds by length *)
  let s = Tui_input.create () in
  let s = step s (Tui_input.Paste (String.make 151 'x')) in
  assert (s.text = "[Pasted ~1 lines] ");
  (* clear prompt keeps long drafts in history *)
  let s = Tui_input.of_text (String.make 25 'y') in
  let s = step s Tui_input.Ctrl_c in
  assert (s.text = "" && List.length s.history = 1);
  let s = Tui_input.of_text "short" in
  let s = step s Tui_input.Ctrl_c in
  assert (s.text = "" && s.history = []);
  (* autocomplete triggers *)
  assert (Tui_input.mention_trigger "see @lib/t" 10 = Some 4);
  assert (Tui_input.mention_trigger "mail a@b" 8 = None);
  assert (Tui_input.mention_trigger "@a b" 4 = None);
  assert (Tui_input.slash_trigger "/mod" 4 = Some 0);
  assert (Tui_input.slash_trigger "x /mod" 6 = Some 2);
  assert (Tui_input.slash_trigger "/a/b" 4 = None);
  (* @file completion: options, wrap move, select inserts mention *)
  let candidates =
    {
      Tui_input.no_candidates with
      files =
        [
          Tui_input.completion_option ~kind:Tui_input.OFile
            ~display:"lib/tui.ml" "lib/tui.ml";
          Tui_input.completion_option ~kind:Tui_input.OFile ~is_directory:true
            ~display:"lib/" "lib/";
        ];
      agents =
        [
          Tui_input.completion_option ~kind:Tui_input.OAgent
            ~display:"@explore" "explore";
        ];
    }
  in
  let s = Tui_input.create () in
  let s = type_text s "look @" in
  let s = Tui_input.refresh_autocomplete s candidates in
  (match s.autocomplete with
   | Some ac ->
       assert (ac.mode = Tui_input.Reference);
       assert (List.length ac.options = 3)
   | None -> assert false);
  let s = step s Tui_input.Down in
  let s = step s Tui_input.Down in
  let s = step s Tui_input.Down in
  (match s.autocomplete with
   | Some ac -> assert (ac.selected = 0)
   | None -> assert false);
  let s = step s Tui_input.Up in
  (* selected wraps to last: a file *)
  let s, action = Tui_input.step s Tui_input.Enter in
  assert (action = Tui_input.Continue);
  assert (s.text = "look @lib/ " || s.text = "look @lib/tui.ml ");
  assert (List.length s.mentions = 1);
  assert (s.autocomplete = None);
  (* tab expands a directory in place *)
  let s = type_text (Tui_input.create ()) "@li" in
  let s = Tui_input.refresh_autocomplete s candidates in
  let s = step s Tui_input.Down in
  let s = step s Tui_input.Down in
  let s, _ = Tui_input.step s Tui_input.Tab in
  assert (s.text = "@lib/" || s.text = "@lib/tui.ml ");
  (* escape hides, ctrl+c removes command token *)
  let s = type_text (Tui_input.create ()) "@x" in
  let s = Tui_input.refresh_autocomplete s candidates in
  let s = step s Tui_input.Escape in
  assert (s.autocomplete = None && s.text = "@x");
  (* /command completion *)
  let commands =
    {
      Tui_input.no_candidates with
      commands =
        [
          Tui_input.completion_option ~kind:Tui_input.OCommand
            ~display:"/model" ~description:"Select model" "model";
          Tui_input.completion_option ~kind:Tui_input.OCommand
            ~display:"/new" ~takes_arguments:false "new";
          Tui_input.completion_option ~kind:Tui_input.OCommand
            ~display:"/editor" "editor";
        ];
    }
  in
  let s = type_text (Tui_input.create ()) "/mo" in
  let s = Tui_input.refresh_autocomplete s commands in
  (match s.autocomplete with
   | Some ac ->
       assert (ac.mode = Tui_input.Command);
       assert (List.length ac.options = 1)
   | None -> assert false);
  let s, action = Tui_input.step s Tui_input.Enter in
  assert (action = Tui_input.Run_command "model");
  assert (s.text = "");
  (* queueable/argument command inserts slash text *)
  let commands2 =
    {
      Tui_input.no_candidates with
      commands =
        [
          Tui_input.completion_option ~kind:Tui_input.OCommand
            ~display:"/review" ~queueable:true "review";
        ];
    }
  in
  let s = type_text (Tui_input.create ()) "/rev" in
  let s = Tui_input.refresh_autocomplete s commands2 in
  let s, action = Tui_input.step s Tui_input.Enter in
  assert (action = Tui_input.Continue && s.text = "/review ");
  assert (Tui_input.autocomplete_empty_message Tui_input.Command = "No matching commands");
  assert (
    Tui_input.autocomplete_empty_message Tui_input.Reference
    = "No matching files, agents, or references");
  (* external editor semantics *)
  assert (Tui_input.normalize_editor_content "hello\n" = "hello");
  assert (Tui_input.normalize_editor_content "a\nb\n" = "a\nb\n");
  assert (Tui_input.normalize_editor_content "hello\r\n" = "hello");
  let s = Tui_input.of_text "old @lib/tui.ml" in
  let s =
    {
      s with
      Tui_input.mentions =
        [
          {
            Tui_input.kind = Tui_input.File;
            name = "lib/tui.ml";
            start = 4;
            stop = 15;
            text = "@lib/tui.ml";
          };
        ];
    }
  in
  let s2 = Tui_input.apply_editor_result s None in
  assert (s2.text = s.text);
  let s2 = Tui_input.apply_editor_result s (Some "") in
  assert (s2.text = s.text);
  let s2 = Tui_input.apply_editor_result s (Some "new text @lib/tui.ml end\n") in
  assert (s2.text = "new text @lib/tui.ml end");
  assert (s2.cursor = String.length s2.text);
  assert (List.length s2.mentions = 1);
  assert ((List.hd s2.mentions).Tui_input.start = 9);
  let s, action = Tui_input.step s Tui_input.Editor in
  ignore s;
  assert (action = Tui_input.Open_editor "old @lib/tui.ml");
  (* visual line home/end with wrapping *)
  let s = Tui_input.create ~width:5 () in
  let s = type_text s "abcdefghij" in
  let s = step s Tui_input.Visual_line_home in
  assert (s.cursor = 5);
  let s = step s Tui_input.Visual_line_end in
  assert (s.cursor = 10);
  print_endline "test_tui_input ok"
