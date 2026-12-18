open Ocaml_opencode_lib

(* par16: prompt input editing vs original
   packages/tui/src/component/prompt/{index,autocomplete}.tsx,
   prompt/history.tsx, config/keybind.ts input.* *)

let step state key = fst (Tui_input.step state key)

let type_text state text =
  let rec go state i =
    if i >= String.length text then state
    else
      let len =
        let c = Char.code text.[i] in
        if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3
        else 4
      in
      go (step state (Tui_input.Char (String.sub text i len))) (i + len)
  in
  go state 0

let mention kind name start =
  {
    Tui_input.kind;
    name;
    start;
    stop = start + String.length name + 1;
    text = "@" ^ name;
  }

let () =
  (* shell submit returns to normal mode; clear keeps shell mode *)
  let s = step (Tui_input.create ()) (Tui_input.Char "!") in
  let s = type_text s "ls -la" in
  let s, action = Tui_input.step s Tui_input.Enter in
  assert (action = Tui_input.Submit { text = "ls -la"; mode = Tui_input.Shell; files = [] });
  assert (s.mode = Tui_input.Normal && s.text = "");
  let s = step (Tui_input.create ()) (Tui_input.Char "!") in
  let s = type_text s "ls" in
  let s = step s Tui_input.Ctrl_c in
  assert (s.mode = Tui_input.Shell && s.text = "");

  (* undo/redo restore pasted and mention chips, not just text *)
  let big = "l1\nl2\nl3" in
  let s = step (Tui_input.create ()) (Tui_input.Paste big) in
  assert (List.length s.pasted = 1);
  let s = step s Tui_input.Select_all in
  let s = step s Tui_input.Backspace in
  assert (s.text = "" && s.pasted = []);
  let s = step s Tui_input.Undo in
  assert (List.length s.pasted = 1);
  assert (Tui_input.expanded_text s = big ^ " ");
  let s = step s Tui_input.Redo in
  assert (s.text = "" && s.pasted = []);
  let s = Tui_input.of_text "see @lib/a.ml " in
  let s =
    { s with Tui_input.mentions = [ mention Tui_input.File "lib/a.ml" 4 ] }
  in
  let s = step s Tui_input.Select_all in
  let s = step s Tui_input.Delete in
  assert (s.mentions = []);
  let s = step s Tui_input.Undo in
  assert (List.length s.mentions = 1 && s.text = "see @lib/a.ml ");

  (* shift+up/down select within the textarea, never recall history *)
  let hist =
    [
      {
        Tui_input.text = "old prompt";
        mode = Tui_input.Normal;
        pasted = [];
        mentions = [];
        files = [];
      };
    ]
  in
  let s = Tui_input.create ~history:hist () in
  let s = type_text s "draft" in
  let s = step s Tui_input.Buffer_home in
  let s = step s Tui_input.Select_up in
  assert (s.text = "draft" && s.history_index = 0);
  let s = Tui_input.of_text "one\ntwo" in
  let s = step s Tui_input.Select_up in
  assert (Tui_input.selected_text s = "\ntwo");
  let s = Tui_input.of_text "one\ntwo" in
  let s = step s Tui_input.Buffer_home in
  let s = step s Tui_input.Select_down in
  assert (Tui_input.selected_text s = "one\n");

  (* clear retention: skill-only does not retain, agent does;
     length is JS UTF-16 units (astral counts 2) *)
  let emoji = "\240\159\152\128" in
  let repeat n = String.concat "" (List.init n (fun _ -> emoji)) in
  let s = Tui_input.of_text "@sk" in
  let s =
    { s with Tui_input.mentions = [ mention Tui_input.Skill "sk" 0 ] }
  in
  let s = step s Tui_input.Ctrl_c in
  assert (s.history = []);
  let s = Tui_input.of_text "@ag" in
  let s =
    { s with Tui_input.mentions = [ mention Tui_input.Agent "ag" 0 ] }
  in
  let s = step s Tui_input.Ctrl_c in
  assert (List.length s.history = 1);
  assert (List.length (List.hd s.history).Tui_input.mentions = 1);
  let s = step (Tui_input.of_text (repeat 10)) Tui_input.Ctrl_c in
  assert (List.length s.history = 1);
  let s = step (Tui_input.of_text (repeat 9)) Tui_input.Ctrl_c in
  assert (s.history = []);

  (* paste fold threshold is UTF-16 length > 150 *)
  let s = step (Tui_input.create ()) (Tui_input.Paste (repeat 76)) in
  assert (List.length s.pasted = 1);
  let s = step (Tui_input.create ()) (Tui_input.Paste (repeat 75)) in
  assert (s.pasted = [] && s.text = repeat 75);

  (* stripAnsiSequences: charset and APC/DCS string sequences *)
  let s =
    step
      (Tui_input.create ~paste_full:true ())
      (Tui_input.Paste "\027(Bhello\027_Gi=1;abc\027\\world\027Pz\027\\!")
  in
  assert (s.text = "helloworld!");

  (* history recall restores mentions; draft keeps them too;
     duplicate check covers the whole entry, not just text+mode *)
  let s = Tui_input.of_text "see @lib/a.ml" in
  let s =
    { s with Tui_input.mentions = [ mention Tui_input.File "lib/a.ml" 4 ] }
  in
  let s, _ = Tui_input.step s Tui_input.Enter in
  let s = type_text s "draft @x" in
  let s =
    { s with Tui_input.mentions = [ mention Tui_input.Agent "x" 6 ] }
  in
  let s = step s Tui_input.Buffer_home in
  let s = step s Tui_input.Up in
  assert (s.text = "see @lib/a.ml" && List.length s.mentions = 1);
  let s = { s with Tui_input.cursor = String.length s.text } in
  let s = step s Tui_input.Down in
  assert (s.text = "draft @x" && List.length s.mentions = 1);
  let entry pasted =
    {
      Tui_input.text = "same";
      mode = Tui_input.Normal;
      pasted;
      mentions = [];
      files = [];
    }
  in
  let s = Tui_input.append_history (Tui_input.create ()) (entry []) in
  let chip =
    { Tui_input.text = "big"; label = "[Pasted ~3 lines]"; start = 0; stop = 5 }
  in
  let s = Tui_input.append_history s (entry [ chip ]) in
  assert (List.length s.history = 2);
  let s = Tui_input.append_history s (entry [ chip ]) in
  assert (List.length s.history = 2);

  (* autocomplete stays open while typing "@a@b" / "/a/b":
     onInput keeps mode/index, only whitespace hides *)
  let candidates =
    {
      Tui_input.no_candidates with
      agents =
        [
          Tui_input.completion_option ~kind:Tui_input.OAgent
            ~display:"@explore" "explore";
        ];
      commands =
        [
          Tui_input.completion_option ~kind:Tui_input.OCommand
            ~display:"/model" "model";
        ];
    }
  in
  let s = type_text (Tui_input.create ()) "@a" in
  let s = Tui_input.refresh_autocomplete s candidates in
  let s, _ =
    Tui_input.step_with_candidates s candidates (Tui_input.Char "@")
  in
  (match s.autocomplete with
   | Some ac ->
       assert (ac.mode = Tui_input.Reference && ac.index = 0 && ac.query = "a@")
   | None -> assert false);
  let s, _ =
    Tui_input.step_with_candidates s candidates (Tui_input.Char " ")
  in
  assert (s.autocomplete = None);
  let s = type_text (Tui_input.create ()) "/a" in
  let s = Tui_input.refresh_autocomplete s candidates in
  let s, _ =
    Tui_input.step_with_candidates s candidates (Tui_input.Char "/")
  in
  (match s.autocomplete with
   | Some ac ->
       assert (ac.mode = Tui_input.Command && ac.index = 0 && ac.query = "a/")
   | None -> assert false);
  (* content-changing deletes refresh autocomplete too *)
  let s, _ =
    Tui_input.step_with_candidates s candidates Tui_input.Delete_to_line_start
  in
  assert (s.text = "" && s.autocomplete = None);

  (* empty @ query is not capped at 10 options *)
  let many =
    {
      Tui_input.no_candidates with
      agents =
        List.init 15 (fun i ->
            Tui_input.completion_option ~kind:Tui_input.OAgent
              ~display:(Printf.sprintf "@agent%d" i)
              (Printf.sprintf "agent%d" i));
    }
  in
  let s = type_text (Tui_input.create ()) "@" in
  let s = Tui_input.refresh_autocomplete s many in
  (match s.autocomplete with
   | Some ac -> assert (List.length ac.options = 15)
   | None -> assert false);

  (* selecting an already-attached skill inserts nothing;
     agents duplicate; a second file chip moves the first *)
  let skill_candidates =
    {
      Tui_input.no_candidates with
      skills =
        [
          Tui_input.completion_option ~kind:Tui_input.OSkill
            ~display:"@sk" "sk";
        ];
      agents =
        [
          Tui_input.completion_option ~kind:Tui_input.OAgent
            ~display:"@ag" "ag";
        ];
      files =
        [
          Tui_input.completion_option ~kind:Tui_input.OFile
            ~display:"lib/a.ml" "lib/a.ml";
        ];
    }
  in
  let s = Tui_input.of_text "@sk @sk" in
  let s =
    { s with Tui_input.mentions = [ mention Tui_input.Skill "sk" 0 ] }
  in
  let s = Tui_input.refresh_autocomplete s skill_candidates in
  let s, _ = Tui_input.step s Tui_input.Enter in
  assert (s.text = "@sk @sk" && List.length s.mentions = 1);
  assert (s.autocomplete = None);
  let s = Tui_input.of_text "@ag @a" in
  let s =
    { s with Tui_input.mentions = [ mention Tui_input.Agent "ag" 0 ] }
  in
  let s = Tui_input.refresh_autocomplete s skill_candidates in
  let s, _ = Tui_input.step s Tui_input.Enter in
  assert (s.text = "@ag @ag " && List.length s.mentions = 2);
  let s = Tui_input.of_text "@lib/a.ml @lib" in
  let s =
    {
      s with
      Tui_input.mentions =
        [
          mention Tui_input.File "lib/a.ml" 0;
          mention Tui_input.Agent "ag" 0;
        ];
    }
  in
  let s = Tui_input.refresh_autocomplete s skill_candidates in
  let s, _ = Tui_input.step s Tui_input.Enter in
  assert (s.text = "@lib/a.ml @lib/a.ml ");
  assert (List.length s.mentions = 2);
  assert ((List.hd s.mentions).Tui_input.start = 10);

  (* keybind.ts input.* event mapping (previously dead keys) *)
  let key event = Tui_app.input_key_of_event event in
  assert (key (`Key (`ASCII '-', [ `Ctrl ])) = Tui_input.Undo);
  assert (key (`Key (`ASCII '.', [ `Ctrl ])) = Tui_input.Redo);
  assert (key (`Key (`ASCII 'd', [ `Ctrl ])) = Tui_input.Delete);
  assert (key (`Key (`ASCII 'D', [ `Ctrl; `Shift ])) = Tui_input.Delete_line);
  assert (key (`Key (`ASCII 'A', [ `Ctrl; `Shift ])) = Tui_input.Select_line_home);
  assert (key (`Key (`ASCII 'E', [ `Ctrl; `Shift ])) = Tui_input.Select_line_end);
  assert (key (`Key (`ASCII 'b', [ `Meta ])) = Tui_input.Word_backward);
  assert (key (`Key (`ASCII 'f', [ `Meta ])) = Tui_input.Word_forward);
  assert (key (`Key (`ASCII 'd', [ `Meta ])) = Tui_input.Delete_word_forward);
  assert (key (`Key (`ASCII 'a', [ `Meta ])) = Tui_input.Visual_line_home);
  assert (key (`Key (`ASCII 'e', [ `Meta ])) = Tui_input.Visual_line_end);
  assert (
    key (`Key (`ASCII 'F', [ `Meta; `Shift ]))
    = Tui_input.Select_word_forward);
  assert (
    key (`Key (`ASCII 'A', [ `Meta; `Shift ]))
    = Tui_input.Select_visual_line_home);
  assert (key (`Key (`Backspace, [ `Meta ])) = Tui_input.Delete_word_backward);
  assert (key (`Key (`Backspace, [ `Ctrl ])) = Tui_input.Delete_word_backward);
  assert (key (`Key (`Delete, [ `Ctrl ])) = Tui_input.Delete_word_forward);
  assert (key (`Key (`Arrow `Left, [ `Ctrl ])) = Tui_input.Word_backward);
  assert (key (`Key (`Arrow `Right, [ `Ctrl ])) = Tui_input.Word_forward);
  assert (
    key (`Key (`Arrow `Left, [ `Meta; `Shift ]))
    = Tui_input.Select_word_backward);
  assert (key (`Key (`Home, [ `Shift ])) = Tui_input.Select_buffer_home);
  assert (key (`Key (`End, [ `Shift ])) = Tui_input.Select_buffer_end);
  assert (key (`Key (`ASCII 'a', [ `Ctrl ])) = Tui_input.Line_home);
  print_endline "test_par16 ok"
