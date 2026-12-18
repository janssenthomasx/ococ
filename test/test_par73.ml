(* par73 TUI pty walkthrough vs original v2.5.1 (mock provider):
   tab status markers, question form spacing, permission body
   indent/always gap, queued dock padding, autocomplete border
   and server commands, sessions footer order, # Questions gap,
   turn tok/s across tool steps. *)
open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_par73: " ^ name)

let contains needle line =
  let n = String.length needle and m = String.length line in
  let rec go i =
    i + n <= m && (String.sub line i n = needle || go (i + 1))
  in
  go 0

let any_contains needle lines = List.exists (contains needle) lines

let trim line =
  let rec drop i =
    if i < String.length line && line.[i] = ' ' then drop (i + 1)
    else i
  in
  let start = drop 0 in
  let rec stop i =
    if i > start && line.[i - 1] = ' ' then stop (i - 1) else i
  in
  String.sub line start (stop (String.length line) - start)

let () =
  (* tab markers: attention !/? outrank busy spinner, draft + *)
  let tab = Tui_sidebar.make_tab ~title:"New session" "ses_1" in
  check "idle marker blank" (Tui_sidebar.tab_marker tab = " ");
  check "draft marker plus"
    (Tui_sidebar.tab_marker { tab with draft = true } = "+");
  check "busy marker spinner"
    (Tui_sidebar.tab_marker ~frame:0 { tab with busy = true }
     = "⠋");
  check "busy draft marker spinner not plus"
    (Tui_sidebar.tab_marker ~frame:1
       { tab with busy = true; draft = true }
     = "⠙");
  check "permission marker"
    (Tui_sidebar.tab_marker
       {
         tab with
         busy = true;
         attention = Some Tui_sidebar.Attention_permission;
       }
     = "!");
  check "question marker"
    (Tui_sidebar.tab_marker
       {
         tab with
         busy = true;
         attention = Some Tui_sidebar.Attention_question;
       }
     = "?");
  (* horizontal strip renders the marker, not a leading + *)
  let tabs_state =
    Tui_sidebar.create_tabs
      [
        Tui_sidebar.make_tab ~title:"New session" ~busy:true
          ~attention:Tui_sidebar.Attention_question "ses_1";
      ]
      "ses_1"
  in
  let strip =
    Tui_sidebar.render_tabs_horizontal ~color:false ~width:60
      tabs_state
  in
  check "strip question marker" (contains "? New session" strip);
  check "strip plus button" (contains " + " strip);

  (* slash completion: builtin server commands present, display
     padded to /automation width *)
  let options = Tui_slash.completion_options () in
  let displays =
    List.map
      (fun (o : Tui_input.completion_option) -> trim o.display)
      options
  in
  List.iter
    (fun name ->
      check ("completion has " ^ name) (List.mem name displays))
    [ "/agents"; "/automation"; "/exit"; "/goal"; "/init"; "/review" ];
  let agents =
    List.find
      (fun (o : Tui_input.completion_option) ->
        trim o.display = "/agents")
      options
  in
  check "display padded past automation"
    (String.length agents.display >= String.length "/automation" + 2);

  (* sessions dialog footer: scope left, delete/rename right *)
  let dialog =
    Tui_dialog.session_dialog ~directory:"/tmp/proj"
      ~project_id:"proj" ~project_name:"proj" []
  in
  check "sessions footer order"
    (dialog.Tui_dialog.footer_actions
     = [
         ("all projects", "ctrl+a");
         ("delete", "ctrl+d");
         ("rename", "ctrl+r");
       ]);
  check "sessions footer secondary"
    (dialog.Tui_dialog.footer_secondary = 1);

  (* permission body: two-space indent, always gap *)
  let request =
    Permission.make_request ~session_id:"ses_1" ~action:"bash"
      ~resources:[ "echo hi" ] ~save:[ "echo *" ]
      ~tool_input:
        (Message.Object [ ("command", Message.String "echo hi") ])
      ()
  in
  let tui = Tui.create ~color_enabled:false (Session.create_new ()) in
  let live =
    Tui_live.request_permission (Tui_live.create tui) request
  in
  let lines = Tui_live.permission_lines ~color:false ~width:100 live in
  check "permission body indent"
    (any_contains "┃  $ echo hi" lines);
  let live, _ =
    Tui_live.step_permission live (`Key (`Arrow `Right, []))
  in
  let lines = Tui_live.permission_lines ~color:false ~width:100 live in
  let rec gap_after_sentence = function
    | a :: b :: c :: _
      when contains "This will always allow" a ->
        trim b = "┃" && contains "- echo *" c
    | _ :: rest -> gap_after_sentence rest
    | [] -> false
  in
  check "always gap" (gap_after_sentence lines);

  (* # Questions block: blank row after the header *)
  let tool =
    Message.Tool
      {
        id = "call_1";
        name = "question";
        executed = None;
        native = None;
        time_created = 1000L;
        time_ran = None;
        time_completed = Some 1500L;
        state =
          Message.Completed
            {
              input =
                [
                  ( "questions",
                    Message.Array
                      [
                        Message.Object
                          [
                            ( "question",
                              Message.String "Pick a color?" );
                          ];
                      ] );
                ];
              content = [ Message.ToolText { text = "Blue" } ];
              metadata =
                Some
                  [
                    ( "answers",
                      Message.Array
                        [ Message.Array [ Message.String "Blue" ] ] );
                  ];
            };
      }
  in
  let message =
    Message.assistant ~agent:"build"
      ~model:{ Message.providerID = "custom"; id = "only"; variant = None }
      [ tool ]
  in
  let lines =
    Tui_message.message_lines ~color:false ~width:100 message
  in
  let rec questions_gap = function
    | a :: b :: c :: _
      when contains "# Questions" a ->
        trim b = "┃" && contains "Pick a color?" c
    | _ :: rest -> questions_gap rest
    | [] -> false
  in
  check "questions gap" (questions_gap lines);

  (* turn tok/s: tool step + final step both streamed *)
  let user = Message.user ~id:"msg_u" "runperm" in
  let step1 =
    Message.assistant ~id:"msg_a1" ~agent:"build"
      ~model:{ Message.providerID = "custom"; id = "only"; variant = None }
      ~tokens:
        {
          Message.input = 10.;
          output = 5.;
          reasoning = 0.;
          cache_read = 0.;
          cache_write = 0.;
        }
      ~time_created:1000L ~time_first_token:1100L
      ~time_streamed:1600L ~time_completed:1700L [ tool ]
  in
  let step2 =
    Message.assistant ~id:"msg_a2" ~agent:"build"
      ~model:{ Message.providerID = "custom"; id = "only"; variant = None }
      ~tokens:
        {
          Message.input = 10.;
          output = 5.;
          reasoning = 0.;
          cache_read = 0.;
          cache_write = 0.;
        }
      ~time_created:2000L ~time_first_token:2100L
      ~time_streamed:2600L ~time_completed:2700L
      [ Message.Text { text = "done"; native = None } ]
  in
  (match
     Tui_message.turn_tokens_per_second [ user; step1; step2 ] step2
   with
   | Some value -> check "tok/s positive" (value > 0.)
   | None -> check "tok/s present" false);

  print_endline "par73 ok"
