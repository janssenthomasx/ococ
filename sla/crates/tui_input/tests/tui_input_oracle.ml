(* Differential oracle for the tui_input crate. Drives the real
   lib/tui_input.ml + real lib/fuzzy.ml + real
   lib/fuzzy_accents.ml; Tui_util is the verbatim stub face
   (tui_util_stub.ml). Host surfaces (env, editor process, temp
   file) are real here and scripted in the SLA harness. *)

open Tui_input

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '"' then Buffer.add_string buf "\\\""
      else if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code >= 32 && code <= 126 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let out name value = Printf.printf "%s [%s]\n" name (esc value)
let out_raw name value = Printf.printf "%s %s\n" name value
let out_int name v = Printf.printf "%s %d\n" name v
let out_bool name v =
  Printf.printf "%s %s\n" name (if v then "true" else "false")

let out_opt name = function
  | Some s -> out name ("some:" ^ s)
  | None -> out name "none"

let out_opt_int name = function
  | Some n -> out_raw name ("some:" ^ string_of_int n)
  | None -> out_raw name "none"

let mode_s = function Normal -> "normal" | Shell -> "shell"

let mention_kind_s = function
  | File -> "file" | Agent -> "agent" | Skill -> "skill"
  | Reference -> "reference"

let option_kind_s = function
  | OFile -> "ofile" | OAgent -> "oagent" | OSkill -> "oskill"
  | OReference -> "oreference" | OCommand -> "ocommand"

let dump_pasted name (p : pasted) =
  out (name ^ ".text") p.text;
  out (name ^ ".label") p.label;
  out_int (name ^ ".start") p.start;
  out_int (name ^ ".stop") p.stop

let dump_mention name (m : mention) =
  out_raw (name ^ ".kind") (mention_kind_s m.kind);
  out (name ^ ".name") m.name;
  out_int (name ^ ".start") m.start;
  out_int (name ^ ".stop") m.stop;
  out (name ^ ".text") m.text

let dump_file name (f : file_chip) =
  out (name ^ ".uri") f.uri;
  out_opt (name ^ ".name") f.name;
  out_opt (name ^ ".path") f.path;
  out (name ^ ".label") f.label;
  out_int (name ^ ".start") f.start;
  out_int (name ^ ".stop") f.stop

let dump_entry name (e : history_entry) =
  out (name ^ ".text") e.text;
  out_raw (name ^ ".mode") (mode_s e.mode);
  out_int (name ^ ".pasted.count") (List.length e.pasted);
  List.iteri
    (fun i p -> dump_pasted (Printf.sprintf "%s.pasted[%d]" name i) p)
    e.pasted;
  out_int (name ^ ".mentions.count") (List.length e.mentions);
  List.iteri
    (fun i m -> dump_mention (Printf.sprintf "%s.mentions[%d]" name i) m)
    e.mentions;
  out_int (name ^ ".files.count") (List.length e.files);
  List.iteri
    (fun i f -> dump_file (Printf.sprintf "%s.files[%d]" name i) f)
    e.files

let dump_option name (o : completion_option) =
  out (name ^ ".display") o.display;
  out (name ^ ".value") o.value;
  out_opt (name ^ ".description") o.description;
  out_raw (name ^ ".kind") (option_kind_s o.kind);
  out_bool (name ^ ".is_directory") o.is_directory;
  out_int (name ^ ".aliases.count") (List.length o.aliases);
  List.iteri
    (fun i a -> out (Printf.sprintf "%s.aliases[%d]" name i) a)
    o.aliases;
  out_bool (name ^ ".queueable") o.queueable;
  out_bool (name ^ ".takes_arguments") o.takes_arguments;
  out_opt (name ^ ".command_id") o.command_id

let dump_options name options =
  out_int (name ^ ".count") (List.length options);
  List.iteri
    (fun i o -> dump_option (Printf.sprintf "%s[%d]" name i) o)
    options

let dump_snapshot name (s : snapshot) =
  out (name ^ ".text") s.snap_text;
  out_int (name ^ ".cursor") s.snap_cursor;
  out_int (name ^ ".pasted.count") (List.length s.snap_pasted);
  List.iteri
    (fun i p -> dump_pasted (Printf.sprintf "%s.pasted[%d]" name i) p)
    s.snap_pasted;
  out_int (name ^ ".mentions.count") (List.length s.snap_mentions);
  List.iteri
    (fun i m -> dump_mention (Printf.sprintf "%s.mentions[%d]" name i) m)
    s.snap_mentions;
  out_int (name ^ ".files.count") (List.length s.snap_files);
  List.iteri
    (fun i f -> dump_file (Printf.sprintf "%s.files[%d]" name i) f)
    s.snap_files

let dump_state name (s : state) =
  out (name ^ ".text") s.text;
  out_int (name ^ ".cursor") s.cursor;
  out_opt_int (name ^ ".anchor") s.anchor;
  out_raw (name ^ ".mode") (mode_s s.mode);
  out_int (name ^ ".width") s.width;
  out_bool (name ^ ".paste_full") s.paste_full;
  out_int (name ^ ".pasted.count") (List.length s.pasted);
  List.iteri
    (fun i p -> dump_pasted (Printf.sprintf "%s.pasted[%d]" name i) p)
    s.pasted;
  out_int (name ^ ".mentions.count") (List.length s.mentions);
  List.iteri
    (fun i m -> dump_mention (Printf.sprintf "%s.mentions[%d]" name i) m)
    s.mentions;
  out_int (name ^ ".files.count") (List.length s.files);
  List.iteri
    (fun i f -> dump_file (Printf.sprintf "%s.files[%d]" name i) f)
    s.files;
  out_int (name ^ ".history.count") (List.length s.history);
  List.iteri
    (fun i e -> dump_entry (Printf.sprintf "%s.history[%d]" name i) e)
    s.history;
  out_int (name ^ ".history_index") s.history_index;
  (match s.draft with
   | None -> out_raw (name ^ ".draft") "none"
   | Some e ->
       out_raw (name ^ ".draft") "some";
       dump_entry (name ^ ".draft") e);
  out_int (name ^ ".undo.count") (List.length s.undo);
  List.iteri
    (fun i snap -> dump_snapshot (Printf.sprintf "%s.undo[%d]" name i) snap)
    s.undo;
  out_int (name ^ ".redo.count") (List.length s.redo);
  List.iteri
    (fun i snap -> dump_snapshot (Printf.sprintf "%s.redo[%d]" name i) snap)
    s.redo;
  (match s.autocomplete with
   | None -> out_raw (name ^ ".autocomplete") "none"
   | Some ac ->
       out_raw (name ^ ".autocomplete") "some";
       out_raw (name ^ ".autocomplete.mode")
         (match ac.mode with Reference -> "reference" | Command -> "command");
       out_int (name ^ ".autocomplete.index") ac.index;
       out (name ^ ".autocomplete.query") ac.query;
       dump_options (name ^ ".autocomplete.options") ac.options;
       out_int (name ^ ".autocomplete.selected") ac.selected);
  out_opt (name ^ ".dismissed") s.dismissed;
  out_opt_int (name ^ ".goal_col") s.goal_col

let dump_action name = function
  | Continue -> out_raw name "continue"
  | Submit { text; mode; files } ->
      out_raw name "submit";
      out (name ^ ".text") text;
      out_raw (name ^ ".mode") (mode_s mode);
      out_int (name ^ ".files.count") (List.length files);
      List.iteri
        (fun i f -> dump_file (Printf.sprintf "%s.files[%d]" name i) f)
        files
  | Run_command cmd ->
      out_raw name "run_command";
      out (name ^ ".text") cmd
  | Open_editor text ->
      out_raw name "open_editor";
      out (name ^ ".text") text
  | Exit -> out_raw name "exit"

let dump_step name (s, action) =
  dump_state name s;
  dump_action (name ^ ".action") action

let entry text mode =
  { text; mode; pasted = []; mentions = []; files = [] }

let opt ?description ?is_directory ?aliases ?queueable ?takes_arguments
    ?command_id kind display value =
  completion_option ?description ?is_directory ?aliases ?queueable
    ?takes_arguments ?command_id ~kind ~display value

let candidates_fixture =
  {
    files =
      [
        opt OFile "src/main.ml" "src/main.ml";
        opt OFile "src/util.ml" "src/util.ml";
        opt ~is_directory:true OFile "src/" "src/";
        opt OFile "README.md" "README.md";
        opt OFile "docs/guide.md" "docs/guide.md";
        opt OReference "libref/alpha.txt" "libref/alpha.txt";
        opt OReference "libref/sub/beta.txt" "libref/sub/beta.txt";
        opt OReference "libref/sub/gamma.md" "libref/sub/gamma.md";
        opt ~is_directory:true OReference "libref/sub/" "libref/sub/";
      ];
    agents =
      [
        opt OAgent "@reviewer" "reviewer";
        opt OAgent "@builder" "builder";
      ];
    skills =
      [ opt OSkill "@lint" "lint"; opt OSkill "@test-runner" "test-runner" ];
    references =
      [
        opt OReference "@libref" "libref";
        opt OReference "@docsref" "docsref";
      ];
    commands =
      [
        opt ~description:"Show help" ~aliases:[ "h" ] OCommand "/help" "help";
        opt ~description:"Open editor" OCommand "/editor" "editor";
        opt ~description:"Run shell command" ~takes_arguments:true OCommand
          "/shell" "shell";
        opt ~description:"Queue a task" ~queueable:true ~aliases:[ "q" ]
          OCommand "/queue" "queue";
        opt ~command_id:"plugin.zap" OCommand "/zap" "zap";
        opt ~description:"Clear the session" ~aliases:[ "cls"; "c" ] OCommand
          "/clear" "clear";
      ];
  }


let () =
  (* constants / constructors *)
  out_int "max_history_entries" max_history_entries;
  out_int "draft_retention_min_chars" draft_retention_min_chars;
  dump_state "create_default" (create ());
  dump_state "create_width0" (create ~width:0 ());
  dump_state "create_width_neg" (create ~width:(-5) ~paste_full:true ());
  dump_state "of_text" (of_text ~width:10 "hello");
  dump_state "of_text_empty" (of_text "");
  dump_option "completion_option_min"
    (completion_option ~kind:OFile ~display:"d" "v");
  dump_option "completion_option_full"
    (completion_option ~description:"desc" ~is_directory:true
       ~aliases:[ "a"; "b" ] ~queueable:true ~takes_arguments:true
       ~command_id:"cid" ~kind:OCommand ~display:"/x" "x");
  out_int "no_candidates.files" (List.length no_candidates.files);
  out_int "no_candidates.commands" (List.length no_candidates.commands);

  (* UTF-8 helpers *)
  let samples =
    [
      ("ascii", "hello");
      ("latin", "caf\xc3\xa9");
      ("cjk", "\xe4\xb8\xad\xe6\x96\x87");
      ("astral", "a\xf0\x9f\x98\x80b");
      ("combining", "e\xcc\x81x");
      ("zwj", "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7!");
      ("flag", "\xf0\x9f\x87\xba\xf0\x9f\x87\xb8x");
      ("keycap", "1\xef\xb8\x8f\xe2\x83\xa3y");
      ("skin", "\xf0\x9f\x91\x8d\xf0\x9f\x8f\xbd.");
      ("mixed", "a\xe4\xb8\xadb\xcc\x81\xf0\x9f\x98\x80");
    ]
  in
  List.iter
    (fun (name, s) ->
      out_int (name ^ ".cp_count") (cp_count s);
      out_int (name ^ ".utf16") (utf16_length s);
      out_int (name ^ ".cp_len0") (cp_len s 0);
      out_int (name ^ ".cp_at0") (cp_at s 0);
      out_int (name ^ ".next_cp0") (next_cp s 0);
      out_int (name ^ ".prev_cp_end") (prev_cp s (String.length s));
      out_int (name ^ ".prev_grapheme_end")
        (prev_grapheme s (String.length s));
      out_int (name ^ ".next_grapheme0") (next_grapheme s 0);
      out_int (name ^ ".prev_grapheme0") (prev_grapheme s 0);
      out_int (name ^ ".next_grapheme_end")
        (next_grapheme s (String.length s));
      out_int (name ^ ".prev_grapheme_over")
        (prev_grapheme s (String.length s + 10));
      out_int (name ^ ".next_grapheme_neg") (next_grapheme s (-3));
      out_int (name ^ ".width_range")
        (text_width_range s 0 (String.length s)))
    samples;
  List.iter
    (fun cp ->
      out_int (Printf.sprintf "cp_width_%d" cp) (cp_width cp);
      out_bool (Printf.sprintf "is_space_%d" cp) (is_space_cp cp);
      out_bool (Printf.sprintf "is_word_%d" cp) (is_word_cp cp))
    [ 9; 32; 10; 13; 0x1100; 0x2E80; 0xAC00; 0xF900; 0xFE30; 0xFF00; 0x20000;
      0x61; 0x5F; 0x80; 0x2D; 0x39 ];

  (* line geometry / visual rows *)
  let geo =
    [
      ("geo1", 5, "hello world foo");
      ("geo2", 5, "abcdefghij");
      ("geo3", 10, "one two\nthree four five");
      ("geo4", 4, "\xe4\xb8\xad\xe6\x96\x87\xe4\xb8\xad\xe6\x96\x87");
      ("geo5", 80, "");
      ("geo6", 3, "a b c d");
      ("geo7", 6, "hello\n\nworld");
    ]
  in
  List.iter
    (fun (name, width, text) ->
      let s = of_text ~width text in
      let rows = visual_rows s in
      out_int (name ^ ".rows.count") (List.length rows);
      List.iteri
        (fun i (a, b) ->
          out_int (Printf.sprintf "%s.rows[%d].start" name i) a;
          out_int (Printf.sprintf "%s.rows[%d].stop" name i) b)
        rows;
      List.iter
        (fun cursor ->
          out_int
            (Printf.sprintf "%s.row_index_%d" name cursor)
            (visual_row_index s cursor);
          let a, b = visual_row s cursor in
          out_int (Printf.sprintf "%s.row_%d.start" name cursor) a;
          out_int (Printf.sprintf "%s.row_%d.stop" name cursor) b;
          out_int
            (Printf.sprintf "%s.col_%d" name cursor)
            (visual_col s cursor);
          out_int
            (Printf.sprintf "%s.offset_col2_%d" name cursor)
            (offset_at_visual_col s a b 2))
        (List.filter (fun c -> c <= String.length text)
           [ 0; 1; 3; String.length text / 2; String.length text ]);
      out_int (name ^ ".line_start_mid") (line_start text (String.length text / 2));
      out_int (name ^ ".line_end_mid") (line_end text (String.length text / 2)))
    geo;

  (* range bookkeeping / core edit *)
  List.iteri
    (fun i (a, b, len, start, stop) ->
      match adjust_range a b len (start, stop) with
      | None -> out_raw (Printf.sprintf "adjust_range[%d]" i) "none"
      | Some (x, y) ->
          out_raw (Printf.sprintf "adjust_range[%d]" i)
            (Printf.sprintf "some:%d,%d" x y))
    [ (2, 4, 1, 0, 2); (2, 4, 1, 4, 6); (2, 4, 3, 3, 5); (0, 0, 2, 0, 3);
      (5, 5, 0, 5, 8); (1, 3, 0, 3, 3) ];
  let chip_state =
    let s = of_text "aa [Pasted ~3 lines] bb @file cc" in
    {
      s with
      cursor = 3;
      pasted =
        [ { text = "x\ny\nz"; label = "[Pasted ~3 lines]"; start = 3; stop = 20 } ];
      mentions =
        [ { kind = File; name = "file"; start = 24; stop = 29; text = "@file" } ];
      files =
        [
          {
            uri = "file:///img.png";
            name = Some "img.png";
            path = None;
            label = "[Image 1]";
            start = 30;
            stop = 39;
          };
        ];
    }
  in
  dump_state "chip_state" chip_state;
  let p, m, f = adjust_chips chip_state 0 2 5 in
  out_int "adjust_chips.pasted.count" (List.length p);
  List.iteri (fun i x -> dump_pasted (Printf.sprintf "adjust_chips.pasted[%d]" i) x) p;
  out_int "adjust_chips.mentions.count" (List.length m);
  List.iteri (fun i x -> dump_mention (Printf.sprintf "adjust_chips.mentions[%d]" i) x) m;
  out_int "adjust_chips.files.count" (List.length f);
  List.iteri (fun i x -> dump_file (Printf.sprintf "adjust_chips.files[%d]" i) x) f;
  (match selection_range chip_state with
   | None -> out_raw "selection_none" "none"
   | Some (a, b) -> out_raw "selection_none" (Printf.sprintf "some:%d,%d" a b));
  let sel_state = { chip_state with anchor = Some 10; cursor = 4 } in
  (match selection_range sel_state with
   | None -> out_raw "selection_rev" "none"
   | Some (a, b) -> out_raw "selection_rev" (Printf.sprintf "some:%d,%d" a b));
  out "selected_text" (selected_text sel_state);
  out "selected_text_none" (selected_text chip_state);
  dump_snapshot "snapshot_of" (snapshot_of chip_state);
  dump_state "replace_mid" (replace chip_state 0 2 "hello");
  dump_state "insert_at_cursor" (insert_text chip_state ">>");
  dump_state "insert_over_selection" (insert_text sel_state "X");
  dump_state "delete_range" (delete_range chip_state 3 20);
  dump_state "delete_range_empty" (delete_range chip_state 3 3);

  (* word movement *)
  let word_text = "foo bar_baz  qux!! end \xe4\xb8\xad\xe6\x96\x87 x" in
  List.iter
    (fun i ->
      out_int (Printf.sprintf "word_forward_%d" i) (word_forward word_text i);
      out_int (Printf.sprintf "word_backward_%d" i) (word_backward word_text i))
    [ 0; 2; 3; 4; 11; 13; 16; 18; 19; 24; 25; 31; String.length word_text ];
  out_int "word_forward_empty" (word_forward "" 0);
  out_int "word_backward_empty" (word_backward "" 0);
  out_int "word_forward_spaces" (word_forward "   " 0);
  out_int "word_backward_spaces" (word_backward "   " 3);

  (* history *)
  let hist0 = create () in
  let hist1 = append_history hist0 (entry "first" Normal) in
  dump_state "history_append1" hist1;
  let hist2 = append_history hist1 (entry "first" Normal) in
  dump_state "history_append_dup" hist2;
  let hist3 = append_history hist2 (entry "first" Shell) in
  dump_state "history_append_mode_diff" hist3;
  let hist_cap =
    List.fold_left
      (fun s i -> append_history s (entry (Printf.sprintf "cmd%d" i) Normal))
      (create ()) (List.init 55 (fun i -> i))
  in
  out_int "history_cap.count" (List.length hist_cap.history);
  out "history_cap.first" (List.hd hist_cap.history).text;
  out "history_cap.last" (List.nth hist_cap.history 49).text;
  let hist_state =
    {
      (of_text "draft text") with
      history = [ entry "old1" Normal; entry "old2" Shell; entry "old3" Normal ];
    }
  in
  let dump_move name (s, dir) =
    match history_move s dir with
    | None -> out_raw name "none"
    | Some (e, s') ->
        out_raw name "some";
        dump_entry (name ^ ".entry") e;
        dump_state (name ^ ".state") s'
  in
  dump_move "history_move_prev" (hist_state, -1);
  dump_move "history_move_next_at_draft" (hist_state, 1);
  let hist_at2 = { hist_state with history_index = -2; text = "old2"; mode = Shell } in
  dump_move "history_move_prev2" (hist_at2, -1);
  dump_move "history_move_next2" (hist_at2, 1);
  let hist_edited = { hist_at2 with text = "edited" } in
  dump_move "history_move_edited" (hist_edited, -1);
  let hist_empty_shown = { hist_at2 with text = "" } in
  dump_move "history_move_empty_shown" (hist_empty_shown, -1);
  let hist_beyond = { hist_state with history_index = -4 } in
  dump_move "history_move_beyond" (hist_beyond, -1);
  dump_move "history_move_to_draft"
    ({ hist_state with
       history_index = -1;
       text = "old3";
       draft = Some (entry "my draft" Shell);
     }, 1);
  dump_move "history_move_to_draft_none"
    ({ hist_state with history_index = -1; text = "old3" }, 1);
  dump_state "apply_history_entry"
    (apply_history_entry hist_state (entry "applied" Shell) true);
  dump_state "apply_history_entry_start"
    (apply_history_entry hist_state (entry "applied" Shell) false);
  (* history previous/next with visual rows *)
  let multi = of_text ~width:5 "hello world foo bar" in
  dump_state "history_previous_row" (history_previous multi);
  dump_state "history_previous_first_row"
    (history_previous { multi with cursor = 3 });
  dump_state "history_previous_recall"
    (history_previous
       {
         (of_text ~width:5 "") with
         history = [ entry "recalled" Normal ];
       });
  dump_state "history_previous_no_history" (history_previous (of_text ""));
  let multi_start = { multi with cursor = 0 } in
  dump_state "history_next_row" (history_next multi_start);
  dump_state "history_next_last_row" (history_next { multi with cursor = 18 });
  dump_state "history_next_to_draft"
    (history_next
       {
         (of_text "old3") with
         history = [ entry "old3" Normal ];
         history_index = -1;
         draft = Some (entry "drafty" Normal);
       });
  let goal_state =
    { (of_text ~width:5 "hello world foo") with cursor = 13; goal_col = Some 1 }
  in
  dump_state "history_previous_goal" (history_previous goal_state);
  dump_state "history_next_goal"
    (history_next { goal_state with cursor = 1 });


  (* paste *)
  List.iteri
    (fun i s -> out (Printf.sprintf "strip_ansi[%d]" i) (strip_ansi s))
    [
      "plain";
      "\x1b[31mred\x1b[0m";
      "\x1b[1;2Hpos";
      "\x1b]8;;http://x\x07link\x1b]8;;\x07";
      "\x1b]0;title\x1b\\rest";
      "\x1bPz$rg\x1b\\after";
      "\x1b(Bcharset";
      "\x1b=keypad";
      "a\x1b";
      "\x1b[31";
      "\x1bXstring\x1b\\end";
      "\x1b^pm\x1b\\end";
      "\x1b_apc\x1b\\end";
    ];
  List.iteri
    (fun i s -> out (Printf.sprintf "normalize_newlines[%d]" i) (normalize_newlines s))
    [ "a\r\nb"; "a\rb"; "a\nb"; "\r\n\r\n"; "trailing\r" ];
  List.iteri
    (fun i s -> out_int (Printf.sprintf "count_lines[%d]" i) (count_lines s))
    [ ""; "one"; "a\nb"; "a\nb\nc\n" ];
  let paste_base = of_text "say: " in
  dump_state "paste_small" (paste paste_base "hello");
  dump_state "paste_two_lines" (paste paste_base "line1\nline2");
  dump_state "paste_three_lines" (paste paste_base "a\nb\nc");
  dump_state "paste_long" (paste paste_base (String.make 151 'x'));
  dump_state "paste_exact150" (paste paste_base (String.make 150 'x'));
  dump_state "paste_astral"
    (paste paste_base (String.concat "" (List.init 76 (fun _ -> "\xf0\x9f\x98\x80"))));
  dump_state "paste_full"
    (paste (of_text ~paste_full:true "say: ") "a\nb\nc");
  dump_state "paste_ansi_crlf" (paste paste_base "\x1b[31ma\r\nb\r\nc\x1b[0m");
  dump_state "paste_trimmed_fold" (paste paste_base "  \n a\nb\nc \n ");
  let folded = paste paste_base "a\nb\nc" in
  dump_state "paste_folded_state" folded;
  dump_state "paste_adjacent_expand" (paste folded "a\nb\nc");
  dump_state "paste_adjacent_space"
    (paste { folded with cursor = folded.cursor } "a\nb\nc");
  dump_state "paste_over_selection"
    (paste { (of_text "hello world") with anchor = Some 0 } "a\nb\nc");
  dump_state "paste_empty" (paste paste_base "");
  dump_state "insert_file_chip"
    (insert_file_chip paste_base ~uri:"file:///a.png" ~name:(Some "a.png")
       ~path:(Some "/a.png") ~label:"[Image 1]");
  dump_state "insert_file_chip_none"
    (insert_file_chip paste_base ~uri:"data:x" ~name:None ~path:None
       ~label:"[PDF 1]");
  dump_state "insert_pasted_chip"
    (insert_pasted_chip paste_base ~text:"<svg/>" ~label:"[SVG: icon]");
  out "expanded_text_folded" (expanded_text folded);
  let expanded_state =
    {
      (of_text "x [Pasted ~2 lines] y [Pasted ~2 lines] z") with
      pasted =
        [
          { text = "SECOND"; label = "[Pasted ~2 lines]"; start = 24; stop = 42 };
          { text = "FIRST"; label = "[Pasted ~2 lines]"; start = 2; stop = 20 };
          { text = "OOR"; label = "o"; start = 100; stop = 200 };
          { text = "NEG"; label = "n"; start = -5; stop = 3 };
        ];
    }
  in
  out "expanded_text_multi" (expanded_text expanded_state);
  out "expanded_text_none" (expanded_text paste_base);

  (* triggers *)
  List.iteri
    (fun i (text, cursor) ->
      out_opt_int (Printf.sprintf "mention_trigger[%d]" i)
        (mention_trigger text cursor);
      out_opt_int (Printf.sprintf "slash_trigger[%d]" i)
        (slash_trigger text cursor))
    [
      ("@file", 5); ("hi @fi", 6); ("hi@fi", 5); ("@a b", 4); ("@", 1);
      ("no trigger", 10); ("/help", 5); (" /help", 6); ("a/help", 6);
      ("/a/b", 4); ("/help me", 8); ("/", 1); ("x /cmd arg", 6);
      ("@a@b", 4); ("", 0); ("hi @", 4); ("/a /b", 5);
    ];
  out_bool "is_ws_byte_space" (is_ws_byte ' ');
  out_bool "is_ws_byte_a" (is_ws_byte 'a');

  (* fuzzy score *)
  List.iteri
    (fun i (q, t) ->
      match fuzzy_score q t with
      | None -> out_raw (Printf.sprintf "fuzzy_score[%d]" i) "none"
      | Some f ->
          out_raw (Printf.sprintf "fuzzy_score[%d]" i)
            (Printf.sprintf "some:%Lu" (Int64.bits_of_float f)))
    [
      ("help", "help"); ("hlp", "help"); ("xyz", "help"); ("", "help");
      ("help", ""); ("cafe", "caf\xc3\xa9"); ("main", "src/main.ml");
      ("src main", "src/main.ml"); ("MAIN", "src/main.ml");
      ("util", "src/util.ml"); ("a b", "alpha beta"); ("ab", "aXXb");
    ];
  List.iteri
    (fun i s -> out (Printf.sprintf "trim_end[%d]" i) (trim_end s))
    [ "abc  "; "abc\t"; "abc"; "  "; "a b " ];
  out_bool "starts_with_yes" (starts_with "ab" "abc");
  out_bool "starts_with_no" (starts_with "abcd" "abc");
  let alias_opt =
    opt ~aliases:[ "cls"; "c" ] OCommand "/clear" "clear"
  in
  out_opt "matched_alias_exact" (matched_alias "c" alias_opt);
  out_opt "matched_alias_prefix" (matched_alias "cl" alias_opt);
  out_opt "matched_alias_display" (matched_alias "clear" alias_opt);
  out_opt "matched_alias_none" (matched_alias "x" alias_opt);
  dump_options "filter_reference_main"
    (filter_options Reference "main" candidates_fixture.files);
  dump_options "filter_reference_empty"
    (filter_options Reference "" candidates_fixture.agents);
  dump_options "filter_reference_agent"
    (filter_options Reference "rev" candidates_fixture.agents);
  dump_options "filter_command_help"
    (filter_options Command "help" candidates_fixture.commands);
  dump_options "filter_command_alias"
    (filter_options Command "c" candidates_fixture.commands);
  dump_options "filter_command_desc"
    (filter_options Command "editor" candidates_fixture.commands);
  dump_options "filter_command_none"
    (filter_options Command "zzzz" candidates_fixture.commands);
  dump_options "filter_reference_linerange"
    (filter_options Reference "main#10-20" candidates_fixture.files);
  List.iteri
    (fun i q -> out (Printf.sprintf "mention_search_base[%d]" i) (mention_search_base q))
    [ "main#10"; "main#"; "main"; "#"; "a#b"; "main#10-"; "main#10-5" ];
  dump_options "rank_files_empty" (rank_files "" candidates_fixture.files);
  dump_options "rank_files_main" (rank_files "main" candidates_fixture.files);
  dump_options "rank_files_src" (rank_files "src" candidates_fixture.files);
  let many_files =
    List.init 25 (fun i ->
        opt OFile (Printf.sprintf "file%02d.txt" i)
          (Printf.sprintf "file%02d.txt" i))
  in
  dump_options "rank_files_cap" (rank_files "" many_files);
  dump_options "rank_files_query_cap" (rank_files "file" many_files);
  List.iteri
    (fun i q ->
      dump_options (Printf.sprintf "with_line_range[%d]" i)
        (with_line_range q candidates_fixture.files))
    [ "main#10"; "main#10-20"; "main#10-"; "main#10-10"; "main"; "main#x" ];
  dump_options "take_2" (take 2 candidates_fixture.commands);
  dump_options "take_0" (take 0 candidates_fixture.commands);
  dump_options "take_over" (take 99 candidates_fixture.agents);

  (* parse_file_line_range mirror surface *)
  List.iteri
    (fun i q ->
      let r =
        try `Ok (Tui_util.parse_file_line_range q)
        with Failure msg -> `Raised msg
      in
      (match r with
       | `Raised msg ->
          out_raw (Printf.sprintf "parse_line_range[%d]" i) "raised";
          out (Printf.sprintf "parse_line_range[%d].message" i) msg
      | `Ok r ->
          out (Printf.sprintf "parse_line_range[%d].base" i) r.base;
          (match r.line_range with
           | None ->
               out_raw (Printf.sprintf "parse_line_range[%d].range" i) "none"
           | Some (a, b) ->
               out_raw (Printf.sprintf "parse_line_range[%d].range" i)
                 (Printf.sprintf "some:%d,%s" a
                    (match b with None -> "none" | Some e -> string_of_int e))));
      let stripped =
        try Tui_util.strip_file_line_range q with Failure _ -> "<raised>"
      in
      out (Printf.sprintf "strip_line_range[%d]" i) stripped)
    [ "main#10"; "main#10-20"; "main#10-"; "main#20-10"; "#10"; "main#";
      "main#1-2-3"; "main#99999999999999999999999"; "a#b#5" ];

  (* refresh autocomplete *)
  let refresh name text =
    dump_state name
      (refresh_autocomplete (of_text text) candidates_fixture)
  in
  refresh "refresh_slash" "/he";
  refresh "refresh_slash_empty" "/";
  refresh "refresh_slash_full" "/help";
  refresh "refresh_mention" "hi @ma";
  refresh "refresh_mention_empty" "@";
  refresh "refresh_mention_agent" "@rev";
  refresh "refresh_none" "hello";
  refresh "refresh_cursor0" "";
  refresh "refresh_exact_reference" "@libref";
  refresh "refresh_nested_reference" "@libref/";
  refresh "refresh_nested_leaf" "@libref/al";
  refresh "refresh_nested_sub" "@libref/sub/";
  refresh "refresh_nested_sub_leaf" "@libref/sub/be";
  refresh "refresh_nested_linerange" "@libref/alpha.txt#3-5";
  refresh "refresh_mention_linerange" "@main#10";
  let dismissed_state =
    { (of_text "/he") with dismissed = Some "/he" }
  in
  dump_state "refresh_dismissed"
    (refresh_autocomplete dismissed_state candidates_fixture);
  dump_state "refresh_dismissed_other"
    (refresh_autocomplete
       { dismissed_state with dismissed = Some "/h" } candidates_fixture);
  let open_ac = refresh_autocomplete (of_text "@ma") candidates_fixture in
  dump_state "refresh_open_state" open_ac;
  dump_state "refresh_recompute"
    (refresh_autocomplete
       { open_ac with text = "@main"; cursor = 5 } candidates_fixture);
  dump_state "refresh_span_ws_hide"
    (refresh_autocomplete
       { open_ac with text = "@ma x"; cursor = 5 } candidates_fixture);
  dump_state "refresh_cursor_before_hide"
    (refresh_autocomplete { open_ac with cursor = 0 } candidates_fixture);
  dump_state "refresh_at_at"
    (refresh_autocomplete
       { open_ac with text = "@a@b"; cursor = 4 } candidates_fixture);
  let open_cmd = refresh_autocomplete (of_text "/he") candidates_fixture in
  dump_state "refresh_slash_slash"
    (refresh_autocomplete
       { open_cmd with text = "/a/b"; cursor = 4 } candidates_fixture);
  out "autocomplete_empty_command" (autocomplete_empty_message Command);
  out "autocomplete_empty_reference" (autocomplete_empty_message Reference);
  dump_state "autocomplete_move_next" (autocomplete_move open_ac 1);
  dump_state "autocomplete_move_prev" (autocomplete_move open_ac (-1));
  dump_state "autocomplete_move_wrap"
    (autocomplete_move
       (match open_ac.autocomplete with
        | Some ac ->
            { open_ac with
              autocomplete = Some { ac with selected = List.length ac.options - 1 } }
        | None -> open_ac)
       1);
  dump_state "autocomplete_move_none" (autocomplete_move (of_text "x") 1);
  let empty_ac_state =
    {
      (of_text "/zz") with
      autocomplete =
        Some { mode = Command; index = 0; query = "zz"; options = []; selected = 0 };
    }
  in
  dump_state "autocomplete_move_empty" (autocomplete_move empty_ac_state 1);


  (* select / complete / hide *)
  out_raw "mention_kind_of_option_file"
    (mention_kind_s (mention_kind_of_option OFile));
  out_raw "mention_kind_of_option_agent"
    (mention_kind_s (mention_kind_of_option OAgent));
  out_raw "mention_kind_of_option_skill"
    (mention_kind_s (mention_kind_of_option OSkill));
  out_raw "mention_kind_of_option_reference"
    (mention_kind_s (mention_kind_of_option OReference));
  out_raw "mention_kind_of_option_command"
    (mention_kind_s (mention_kind_of_option OCommand));
  let ac_ref options =
    { mode = Reference; index = 3; query = "ma"; options; selected = 0 }
  in
  let sel_base = { (of_text "hi @ma") with autocomplete = Some (ac_ref []) } in
  dump_step "select_reference_file"
    (select_reference sel_base (ac_ref [])
       (opt OFile "src/main.ml" "src/main.ml"));
  dump_step "select_reference_space_follows"
    (select_reference
       { (of_text "hi @ma rest") with cursor = 6 }
       (ac_ref []) (opt OAgent "@reviewer" "reviewer"));
  dump_step "select_reference_skill_dup"
    (select_reference
       {
         sel_base with
         mentions =
           [ { kind = Skill; name = "lint"; start = 0; stop = 5; text = "@lint" } ];
       }
       (ac_ref []) (opt OSkill "@lint" "lint"));
  dump_step "select_reference_agent_dup"
    (select_reference
       {
         sel_base with
         mentions =
           [
             {
               kind = Agent;
               name = "reviewer";
               start = 0;
               stop = 9;
               text = "@reviewer";
             };
           ];
       }
       (ac_ref []) (opt OAgent "@reviewer" "reviewer"));
  dump_step "select_reference_file_move"
    (select_reference
       {
         sel_base with
         mentions =
           [
             {
               kind = File;
               name = "src/main.ml";
               start = 0;
               stop = 12;
               text = "@src/main.ml";
             };
           ];
       }
       (ac_ref []) (opt OFile "src/main.ml" "src/main.ml"));
  dump_state "insert_slash" (insert_slash (of_text "/he") "help");
  dump_state "insert_slash_midline" (insert_slash (of_text "x\n/he") "help");
  dump_step "autocomplete_select_none" (autocomplete_select (of_text "x"));
  dump_step "autocomplete_select_empty" (autocomplete_select empty_ac_state);
  dump_step "autocomplete_select_neg"
    (autocomplete_select
       {
         empty_ac_state with
         autocomplete =
           Some
             {
               mode = Command;
               index = 0;
               query = "zz";
               options = candidates_fixture.commands;
               selected = -1;
             };
       });
  let cmd_state selected =
    {
      (of_text "/he") with
      autocomplete =
        Some
          {
            mode = Command;
            index = 0;
            query = "he";
            options = candidates_fixture.commands;
            selected;
          };
    }
  in
  dump_step "autocomplete_select_run" (autocomplete_select (cmd_state 0));
  dump_step "autocomplete_select_takes_args" (autocomplete_select (cmd_state 2));
  dump_step "autocomplete_select_queueable" (autocomplete_select (cmd_state 3));
  dump_step "autocomplete_select_command_id" (autocomplete_select (cmd_state 4));
  let ref_state selected =
    {
      (of_text "@ma") with
      autocomplete =
        Some
          {
            mode = Reference;
            index = 0;
            query = "ma";
            options = candidates_fixture.files;
            selected;
          };
    }
  in
  dump_step "autocomplete_select_ref" (autocomplete_select (ref_state 0));
  dump_step "autocomplete_complete_dir" (autocomplete_complete (ref_state 2));
  dump_step "autocomplete_complete_file" (autocomplete_complete (ref_state 0));
  dump_step "autocomplete_complete_backslash"
    (autocomplete_complete
       {
         (of_text "@sr") with
         autocomplete =
           Some
             {
               mode = Reference;
               index = 0;
               query = "sr";
               options = [ opt ~is_directory:true OFile "src\\" "src\\" ];
               selected = 0;
             };
       });
  dump_step "autocomplete_complete_none" (autocomplete_complete (of_text "x"));
  dump_state "autocomplete_hide" (autocomplete_hide (cmd_state 0) false);
  dump_state "autocomplete_hide_remove" (autocomplete_hide (cmd_state 0) true);
  dump_state "autocomplete_hide_ref_remove"
    (autocomplete_hide (ref_state 0) true);
  dump_state "autocomplete_hide_none" (autocomplete_hide (of_text "x") true);

  (* editor command / normalize / apply *)
  let set_env visual editor =
    Unix.putenv "VISUAL" visual;
    Unix.putenv "EDITOR" editor
  in
  List.iteri
    (fun i (visual, editor) ->
      set_env visual editor;
      out_opt (Printf.sprintf "editor_command[%d]" i) (editor_command ()))
    [ ("vim", "nano"); ("", "nano"); ("", ""); ("code --wait", "") ];
  List.iteri
    (fun i s ->
      out (Printf.sprintf "normalize_editor[%d]" i) (normalize_editor_content s))
    [ "hello\n"; "hello\r\n"; "a\nb\n"; "hello"; "\n"; "a\rb\n"; "" ];
  let editor_base =
    {
      (of_text "hi @file and @agent") with
      mentions =
        [
          { kind = File; name = "file"; start = 3; stop = 8; text = "@file" };
          { kind = Agent; name = "agent"; start = 13; stop = 19; text = "@agent" };
        ];
      pasted =
        [ { text = "P"; label = "[Pasted ~1 lines]"; start = 0; stop = 2 } ];
    }
  in
  dump_state "apply_editor_none" (apply_editor_result editor_base None);
  dump_state "apply_editor_empty" (apply_editor_result editor_base (Some ""));
  dump_state "apply_editor_realign"
    (apply_editor_result editor_base (Some "xx @agent yy @file zz\n"));
  dump_state "apply_editor_missing"
    (apply_editor_result editor_base (Some "no mentions here"));
  dump_state "apply_editor_multiline"
    (apply_editor_result editor_base (Some "line1\n@file\n"));

  (* open_editor with real editor scripts *)
  let write_script path body =
    let oc = open_out_bin path in
    output_string oc body;
    close_out oc;
    Unix.chmod path 0o755
  in
  let read_file path =
    if Sys.file_exists path then begin
      let ic = open_in_bin path in
      let s = really_input_string ic (in_channel_length ic) in
      close_in ic;
      s
    end
    else "<missing>"
  in
  let run_editor name visual value =
    set_env visual "";
    let suspended = ref 0 and resumed = ref 0 in
    (try Sys.remove "/tmp/ti_editor_seen" with Sys_error _ -> ());
    let result =
      try
        `Ok
          (open_editor
             ~suspend:(fun () -> incr suspended)
             ~resume:(fun () -> incr resumed)
             value)
      with Failure msg -> `Raised msg
    in
    out_int (name ^ ".suspended") !suspended;
    out_int (name ^ ".resumed") !resumed;
    out (name ^ ".seen") (read_file "/tmp/ti_editor_seen");
    match result with
    | `Raised msg ->
        out_raw (name ^ ".result") "raised";
        out (name ^ ".message") msg
    | `Ok (Error msg) ->
        out_raw (name ^ ".result") "error";
        out (name ^ ".message") msg
    | `Ok (Ok None) -> out_raw (name ^ ".result") "ok_none"
    | `Ok (Ok (Some content)) ->
        out_raw (name ^ ".result") "ok_some";
        out (name ^ ".content") content
  in
  write_script "/tmp/ti_editor_edit.sh"
    "#!/bin/sh\ncp \"$1\" /tmp/ti_editor_seen\nprintf 'edited text\\n' > \"$1\"\n";
  write_script "/tmp/ti_editor_empty.sh"
    "#!/bin/sh\ncp \"$1\" /tmp/ti_editor_seen\nprintf '' > \"$1\"\n";
  write_script "/tmp/ti_editor_fail.sh"
    "#!/bin/sh\ncp \"$1\" /tmp/ti_editor_seen\nexit 3\n";
  write_script "/tmp/ti_editor_kill.sh" "#!/bin/sh\nkill -9 $$\n";
  run_editor "open_editor_none" "" "hello";
  run_editor "open_editor_edit" "/tmp/ti_editor_edit.sh" "hello prompt";
  run_editor "open_editor_empty" "/tmp/ti_editor_empty.sh" "hello";
  run_editor "open_editor_fail" "/tmp/ti_editor_fail.sh" "hello";
  run_editor "open_editor_kill" "/tmp/ti_editor_kill.sh" "hello";
  run_editor "open_editor_missing" "/nonexistent_xyz_editor" "hello";
  run_editor "open_editor_multiword" "sh /tmp/ti_editor_edit.sh" "multi";
  set_env "vim" "nano";

  (* submit / clear / reset *)
  dump_step "submit_empty" (submit (of_text "   "));
  dump_step "submit_exit" (submit (of_text "exit"));
  dump_step "submit_quit" (submit (of_text " quit "));
  dump_step "submit_q" (submit (of_text ":q"));
  dump_step "submit_normal" (submit (of_text "hello world"));
  dump_step "submit_shell" (submit { (of_text "ls -la") with mode = Shell });
  dump_step "submit_pasted" (submit folded);
  dump_step "submit_autocomplete_open" (submit open_ac);
  dump_step "submit_with_files"
    (submit
       (insert_file_chip (of_text "look ") ~uri:"file:///a.png"
          ~name:(Some "a.png") ~path:None ~label:"[Image 1]"));
  dump_state "clear_short" (clear_prompt (of_text "short"));
  dump_state "clear_long"
    (clear_prompt (of_text "this is a fairly long draft text"));
  dump_state "clear_exact20" (clear_prompt (of_text (String.make 20 'a')));
  dump_state "clear_19" (clear_prompt (of_text (String.make 19 'a')));
  dump_state "clear_pasted" (clear_prompt folded);
  dump_state "clear_skill_only"
    (clear_prompt
       {
         (of_text "@lint") with
         mentions =
           [ { kind = Skill; name = "lint"; start = 0; stop = 5; text = "@lint" } ];
       });
  dump_state "clear_agent"
    (clear_prompt
       {
         (of_text "@reviewer") with
         mentions =
           [
             {
               kind = Agent;
               name = "reviewer";
               start = 0;
               stop = 9;
               text = "@reviewer";
             };
           ];
       });
  dump_state "clear_shell_keeps_mode"
    (clear_prompt { (of_text "ls") with mode = Shell });
  dump_state "reset_composer"
    (reset_composer
       {
         folded with
         mode = Shell;
         history = [ entry "h" Normal ];
         history_index = -1;
       });


  (* key step: every key from a mid-text state *)
  let step_base =
    {
      (of_text ~width:5 "hello world foo") with
      cursor = 8;
      history = [ entry "old cmd" Normal ];
    }
  in
  let keys =
    [
      ("enter", Enter); ("newline", Newline); ("left", Left);
      ("right", Right); ("up", Up); ("down", Down);
      ("select_left", Select_left); ("select_right", Select_right);
      ("select_up", Select_up); ("select_down", Select_down);
      ("line_home", Line_home); ("line_end", Line_end);
      ("select_line_home", Select_line_home);
      ("select_line_end", Select_line_end);
      ("visual_line_home", Visual_line_home);
      ("visual_line_end", Visual_line_end);
      ("select_visual_line_home", Select_visual_line_home);
      ("select_visual_line_end", Select_visual_line_end);
      ("buffer_home", Buffer_home); ("buffer_end", Buffer_end);
      ("select_buffer_home", Select_buffer_home);
      ("select_buffer_end", Select_buffer_end);
      ("select_all", Select_all); ("word_forward", Word_forward);
      ("word_backward", Word_backward);
      ("select_word_forward", Select_word_forward);
      ("select_word_backward", Select_word_backward);
      ("backspace", Backspace); ("delete", Delete);
      ("delete_line", Delete_line);
      ("delete_to_line_end", Delete_to_line_end);
      ("delete_to_line_start", Delete_to_line_start);
      ("delete_word_forward", Delete_word_forward);
      ("delete_word_backward", Delete_word_backward);
      ("undo", Undo); ("redo", Redo); ("tab", Tab); ("ctrl_p", Ctrl_p);
      ("ctrl_n", Ctrl_n); ("escape", Escape); ("ctrl_c", Ctrl_c);
      ("editor", Editor); ("other", Other);
    ]
  in
  List.iter
    (fun (name, key) -> dump_step ("step_" ^ name) (step step_base key))
    keys;
  dump_step "step_char" (step step_base (Char "X"));
  dump_step "step_char_bang_empty" (step (of_text "") (Char "!"));
  dump_step "step_char_bang_nonempty" (step (of_text "x") (Char "!"));
  dump_step "step_char_bang_shell"
    (step { (of_text "") with mode = Shell } (Char "!"));
  dump_step "step_paste" (step step_base (Paste "a\nb\nc"));
  dump_step "step_escape_shell"
    (step { (of_text "ls") with mode = Shell } Escape);
  dump_step "step_ctrl_c_shell_empty"
    (step { (of_text "") with mode = Shell } Ctrl_c);
  dump_step "step_ctrl_c_empty" (step (of_text "") Ctrl_c);
  dump_step "step_backspace_shell_start"
    (step { (of_text "ls") with mode = Shell; cursor = 0 } Backspace);
  dump_step "step_backspace_start" (step { step_base with cursor = 0 } Backspace);
  dump_step "step_delete_end" (step step_base Delete);
  let sel_step = { step_base with anchor = Some 6; cursor = 11 } in
  dump_step "step_left_selection" (step sel_step Left);
  dump_step "step_right_selection" (step sel_step Right);
  dump_step "step_backspace_selection" (step sel_step Backspace);
  dump_step "step_delete_selection" (step sel_step Delete);
  dump_step "step_char_selection" (step sel_step (Char "Y"));
  (* grapheme movement/deletion *)
  let emoji_state =
    of_text "a\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7b"
  in
  dump_step "step_left_zwj" (step { emoji_state with cursor = 19 } Left);
  dump_step "step_backspace_flag"
    (step (of_text "\xf0\x9f\x87\xba\xf0\x9f\x87\xb8") Backspace);
  dump_step "step_delete_combining"
    (step { (of_text "e\xcc\x81x") with cursor = 0 } Delete);
  (* undo/redo chain *)
  let u1, _ = step (of_text "") (Char "a") in
  let u2, _ = step u1 (Char "b") in
  let u3, _ = step u2 (Char "c") in
  dump_state "undo_chain_typed" u3;
  let u4, _ = step u3 Undo in
  dump_state "undo_once" u4;
  let u5, _ = step u4 Undo in
  dump_state "undo_twice" u5;
  let u6, _ = step u5 Redo in
  dump_state "redo_once" u6;
  let u7, _ = step u6 (Char "z") in
  dump_state "undo_then_type" u7;
  dump_step "redo_cleared" (step u7 Redo);
  dump_step "undo_empty" (step (of_text "x") Undo);
  (* autocomplete layer keys *)
  let ac_keys =
    [
      ("up", Up); ("down", Down); ("ctrl_p", Ctrl_p); ("ctrl_n", Ctrl_n);
      ("escape", Escape); ("enter", Enter); ("tab", Tab); ("ctrl_c", Ctrl_c);
      ("left", Left); ("char", Char "i");
    ]
  in
  List.iter
    (fun (name, key) -> dump_step ("step_ac_" ^ name) (step open_ac key))
    ac_keys;
  List.iter
    (fun (name, key) -> dump_step ("step_ac_cmd_" ^ name) (step open_cmd key))
    ac_keys;
  (* move_to direct *)
  dump_state "move_to_plain" (move_to step_base 2 false);
  dump_state "move_to_select" (move_to step_base 2 true);
  dump_state "move_to_select_anchored"
    (move_to { step_base with anchor = Some 5 } 2 true);
  (* step_with_candidates *)
  dump_step "step_with_candidates_at"
    (step_with_candidates (of_text "hi ") candidates_fixture (Char "@"));
  dump_step "step_with_candidates_slash"
    (step_with_candidates (of_text "") candidates_fixture (Char "/"));
  dump_step "step_with_candidates_type"
    (step_with_candidates open_ac candidates_fixture (Char "i"));
  dump_step "step_with_candidates_backspace"
    (step_with_candidates open_ac candidates_fixture Backspace);
  dump_step "step_with_candidates_left"
    (step_with_candidates open_ac candidates_fixture Left);
  dump_step "step_with_candidates_newline"
    (step_with_candidates (of_text "/he") candidates_fixture Newline);
  dump_step "step_with_candidates_paste"
    (step_with_candidates (of_text "") candidates_fixture (Paste "@ma"));
  print_endline "done"
