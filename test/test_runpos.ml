open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let tool id state =
  Message.Tool
    {
      id;
      name = "shell";
      executed = None;
      native = None;
      state;
      time_created = 0L;
      time_ran = None;
      time_completed =
        (match state with Message.Running _ -> None | _ -> Some 1000L);
    }

let assistant ?finish content =
  Message.assistant ~agent:"build" ?finish
    ~model:{ Message.id = "m1"; providerID = "p1"; variant = None }
    content

let () =
  let completed =
    Message.Completed { input = []; content = []; metadata = None }
  in
  let running = Message.Running { input = []; metadata = []; data = None } in
  (* Screenshot shape: finished commands fold into one activity
     group spanning many assistant messages, then a text row closes
     it and a fresh running shell starts a new group. The grouped
     messages render no chunk lines of their own; they must not
     each leave a blank separator behind, or the Running row
     floats far below the summary (original: one marginTop row
     gap between SessionRowViews, group-view.tsx/index.tsx). *)
  let messages =
    Message.user "compile ococ"
    :: List.init 8 (fun i ->
           assistant ~finish:"tool-calls"
             [ tool (Printf.sprintf "t%d" i) completed ])
    @ [
        assistant ~finish:"stop"
          [ Message.Text { text = "first failure"; native = None } ];
        assistant [ tool "t9" running ];
      ]
  in
  let lines =
    Tui_message.render_messages ~color:false ~width:80 messages
  in
  let text = String.concat "\n" lines in
  assert (contains text "+ 8 commands");
  assert (contains text "Running command\u{2026}");
  (* no run of 2+ blank lines anywhere *)
  let rec no_double_blank = function
    | "" :: "" :: _ -> false
    | _ :: rest -> no_double_blank rest
    | [] -> true
  in
  assert (no_double_blank lines);
  (* Running row follows text + footer with single blanks:
     summary, blank, text, blank, footer, blank, Running *)
  let index_of needle =
    let rec go i = function
      | [] -> -1
      | line :: rest -> if contains line needle then i else go (i + 1) rest
    in
    go 0 lines
  in
  let text_row = index_of "first failure" in
  let running_row = index_of "Running command" in
  assert (text_row >= 0 && running_row = text_row + 4);
  (* window total agrees with full render *)
  let total, _, window =
    Tui_message.render_messages_window ~color:false ~width:80 ~height:100
      ~offset:None messages
  in
  assert (total = List.length lines);
  assert (window = lines);
  (* group summary row coordinate points at the summary line *)
  let rows = Tui_message.group_summary_rows ~color:false ~width:80 messages in
  assert (List.length rows >= 1);
  List.iter
    (fun (_, row) ->
      assert (row >= 0 && row < List.length lines);
      assert (contains (List.nth lines row) "commands"
              || contains (List.nth lines row) "Running command"))
    rows;
  print_endline "test_runpos ok"
