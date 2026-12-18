open Ocaml_opencode_lib

(* Ported unit tests, next core batch: app.test.ts,
   pty/info-schema.test.ts, session-system-prompt.test.ts,
   plugin/provider-gateway.test.ts, session-live-text.test.ts,
   session-live-tool-metadata.test.ts, shell-scan/closure.test.ts,
   shell-cleanup.test.ts, filesystem/location-watcher-policy.test.ts,
   tool-html-markdown-budget.test.ts. Effect-harness wiring
   (layers, scopes, daemon lists) is expressed with explicit values
   and injected callbacks; the decisions those tests assert are
   ported case for case. *)

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

(* ---------- app.test.ts ---------- *)

let () =
  assert (
    App.useragent (App.make ~name:"sdk" ~version:"1.2.3" ~channel:"beta" ())
    = "opencode/beta/1.2.3/sdk");
  (* make defaults *)
  assert (App.useragent (App.make ()) = "opencode/unknown/unknown/opencode")

(* ---------- pty/info-schema.test.ts ---------- *)

let () =
  let sample pid =
    Json.Object
      [
        ("id", Json.String "pty_01J5Y5H0AH4Q4NXJ6P4C3P5V2K");
        ("title", Json.String "demo");
        ("command", Json.String "cmd.exe");
        ("args", Json.Array []);
        ("cwd", Json.String "C:\\");
        ("status", Json.String "running");
        ("pid", Json.Number (string_of_int pid));
      ]
  in
  (* accepts pid 0 (Windows ConPTY assigns the pid asynchronously) *)
  (match Pty_info.decode (sample 0) with
   | Ok info -> assert (info.Pty.pid = 0)
   | Error _ -> assert false);
  (* rejects a negative pid *)
  assert (Result.is_error (Pty_info.decode (sample (-1))))

(* ---------- session-system-prompt.test.ts ---------- *)

let () =
  let prompt = System_prompt.make [ "edit"; "read"; "shell" ] in
  assert (not (contains prompt "${OPENCODE_TOOL_GUIDANCE}"));
  assert (
    contains prompt
      "Use the edit tool for targeted changes to existing text files");
  assert (not (contains prompt "use the `question` tool"));
  let with_question = System_prompt.make [ "execute"; "question" ] in
  assert (not (contains with_question "${OPENCODE_TOOL_GUIDANCE}"));
  assert (
    contains with_question
      "use the `question` tool instead of asking in plain text");
  assert (contains with_question "at the end of a turn");
  let without_question = System_prompt.make [ "execute"; "subagent" ] in
  assert (not (contains without_question "${OPENCODE_TOOL_GUIDANCE}"));
  assert (not (contains without_question "use the `question` tool"))

(* ---------- plugin/provider-gateway.test.ts ---------- *)

let () =
  let url input suffix =
    Provider_gateway.gateway_url (Option.map (fun s -> Json.String s) input)
      suffix
  in
  (* keeps the URL as entered without its query, hash, trailing
     slashes or suffix *)
  assert (
    url (Some " https://proxy.example.com/team/v1/?x=1#top ") "/v1"
    = Some "https://proxy.example.com/team");
  assert (
    url (Some "http://localhost:4000") "/v1" = Some "http://localhost:4000");
  assert (
    url (Some "https://kong.example.com/openai/chat/completions")
      "/chat/completions"
    = Some "https://kong.example.com/openai");
  (* strips the suffix once, only at the end *)
  assert (
    url (Some "https://proxy.example.com/v1/v1") "/v1"
    = Some "https://proxy.example.com/v1");
  assert (
    url (Some "https://proxy.example.com/v1beta") "/v1"
    = Some "https://proxy.example.com/v1beta");
  (* rejects anything but an http(s) URL *)
  assert (url None "/v1" = None);
  assert (Provider_gateway.gateway_url (Some (Json.Number "4000")) "/v1" = None);
  assert (url (Some "proxy.example.com") "/v1" = None);
  assert (url (Some "ftp://proxy.example.com") "/v1" = None);
  (* fingerprint is the shared cache's fingerprint, or empty
     without a secret *)
  assert (
    Provider_gateway.fingerprint (Some "sk-secret")
    = Shared_cache.fingerprint "sk-secret");
  assert (Provider_gateway.fingerprint None = "");
  assert (Provider_gateway.fingerprint (Some "") = "")

(* ---------- session-live-text.test.ts ---------- *)

let assistant id content =
  Message.Assistant
    {
      base = { Message.id; metadata = None; time_created = 0L };
      agent = "build";
      model = { Message.id = "model"; providerID = "provider"; variant = None };
      credentialID = None;
      content;
      finish = None;
      rawFinish = None;
      cost = None;
      tokens = None;
      error = None;
      time_first_token = None;
      time_streamed = None;
      snapshot = None;
      native = None;
      retry = None;
      time_completed = None;
    }

let texts message =
  match message with
  | Message.Assistant m ->
      List.filter_map
        (function Message.Text t -> Some t.text | _ -> None)
        m.content
  | _ -> []

let () =
  let text value = Message.Text { text = value; native = None } in
  (* adds the text streamed so far to the open text part until it
     ends *)
  let running = assistant "msg_live_text" [ text "" ] in
  Live_overlay.Live_text.set "msg_live_text" "";
  Live_overlay.Live_text.append "msg_live_text" "Hel";
  assert (texts (Live_overlay.Live_text.overlay running) = [ "Hel" ]);
  Live_overlay.Live_text.append "msg_live_text" "lo";
  assert (texts (Live_overlay.Live_text.overlay running) = [ "Hello" ]);
  Live_overlay.Live_text.clear "msg_live_text";
  assert (Live_overlay.Live_text.overlay running = running);
  (* overlays only the last text part *)
  let running = assistant "msg_live_text" [ text "First"; text "" ] in
  Live_overlay.Live_text.set "msg_live_text" "";
  Live_overlay.Live_text.append "msg_live_text" "Second";
  assert (
    texts (Live_overlay.Live_text.overlay running) = [ "First"; "Second" ]);
  Live_overlay.Live_text.clear "msg_live_text";
  assert (Live_overlay.Live_text.overlay running = running)

(* ---------- session-live-tool-metadata.test.ts ---------- *)

let () =
  let tool state =
    Message.Tool
      {
        id = "call_1";
        name = "execute";
        executed = None;
        native = None;
        state;
        time_created = 0L;
        time_ran = None;
        time_completed = None;
      }
  in
  let running =
    assistant "msg_live_tool"
      [ tool (Message.Running { input = []; metadata = []; data = None }) ]
  in
  let completed =
    assistant "msg_live_tool"
      [
        tool
          (Message.Completed
             {
               input = [];
               content = [ Message.ToolText { text = "done" } ];
               metadata = None;
             });
      ]
  in
  (* adds progress to running tool parts until the call settles *)
  Live_overlay.Live_tool_metadata.set "msg_live_tool" "call_1"
    [ ("background", Message.Bool true); ("toolCalls", Message.Array []) ];
  (match Live_overlay.Live_tool_metadata.overlay running with
   | Message.Assistant m -> (
       match m.content with
       | [ Message.Tool t ] -> (
           match t.state with
           | Message.Running state ->
               assert (
                 state.metadata
                 = [ ("background", Message.Bool true); ("toolCalls", Message.Array []) ])
           | _ -> assert false)
       | _ -> assert false)
   | _ -> assert false);
  assert (Live_overlay.Live_tool_metadata.overlay completed = completed);
  Live_overlay.Live_tool_metadata.clear ~call_id:"call_1" "msg_live_tool";
  assert (Live_overlay.Live_tool_metadata.overlay running = running)

(* ---------- shell-scan/closure.test.ts ---------- *)

let () =
  let opaque = [ "printf \"unterminated" ] in
  let contexts =
    [
      (fun source -> source);
      (fun source -> source ^ "; printf visible");
      (fun source -> "printf visible; " ^ source);
      (fun source -> source ^ " && printf visible");
      (fun source -> "printf visible || " ^ source);
      (fun source -> "printf \"$(" ^ source ^ ")\"");
      (fun source -> "X=$(" ^ source ^ ") printf visible");
      (fun source -> "printf visible >$(" ^ source ^ ")");
    ]
  in
  let first_five = List.filteri (fun i _ -> i < 5) contexts in
  (* recursive structural opacity *)
  List.iter
    (fun seed ->
      List.iter
        (fun outer ->
          List.iter
            (fun inner ->
              match Shell_analysis.scan (outer (inner seed)) with
              | Shell_analysis.Opaque _ -> ()
              | Shell_analysis.Scanned _ -> assert false)
            first_five)
        contexts)
    opaque;
  (* single quotes suppress active syntax *)
  List.iter
    (fun seed ->
      let stripped =
        String.concat "" (String.split_on_char '\'' seed)
      in
      match
        Shell_analysis.scan ("printf '%s' '" ^ stripped ^ "'")
      with
      | Shell_analysis.Scanned _ -> ()
      | Shell_analysis.Opaque _ -> assert false)
    opaque;
  (* recursive parameter expansion coverage *)
  List.iter
    (fun seed ->
      List.iter
        (fun outer ->
          List.iter
            (fun inner ->
              match Shell_analysis.scan (outer (inner seed)) with
              | Shell_analysis.Scanned commands ->
                  assert (
                    List.exists
                      (fun (command : Shell_analysis.command) ->
                        command.resource = seed)
                      commands)
              | Shell_analysis.Opaque _ -> assert false)
            first_five)
        contexts)
    [ "${COMMAND:-hidden}"; "$(printf ${value:-command}) hidden" ]

(* ---------- shell-cleanup.test.ts ---------- *)

let () =
  let root =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "ocaml-ut-core8-%d-%d" (Unix.getpid ())
         (Random.int 1_000_000))
  in
  let write path text =
    Tool_output.ensure_dir (Filename.dirname path);
    Tool_output.write_file path text
  in
  let first = Filename.concat root "shell/first" in
  let second = Filename.concat root "shell/second" in
  let old = Filename.concat first "sh_0123456789abABCDEFGHIJKLMN.out" in
  let recent = Filename.concat second "sh_0123456789abNOPQRSTUVWXYZ0.out" in
  let unrelated = Filename.concat first "notes.out" in
  write old "old";
  write recent "recent";
  write unrelated "unrelated";
  let expired = Unix.gettimeofday () -. (8. *. 24. *. 60. *. 60.) in
  Unix.utimes old (Unix.gettimeofday ()) expired;
  Unix.utimes unrelated (Unix.gettimeofday ()) expired;
  (* removes expired output files across projects *)
  Shell_cleanup.cleanup ~data_dir:root ();
  assert (not (Sys.file_exists old));
  assert (Sys.file_exists recent);
  assert (Sys.file_exists unrelated)

(* ---------- filesystem/location-watcher-policy.test.ts ---------- *)

let () =
  (* reads batched registrations and disposals before notifying
     observers *)
  let policy = Location_watcher_policy.create () in
  let observed = ref [] in
  let _dispose =
    Location_watcher_policy.observe policy (fun ignore ->
        assert (Location_watcher_policy.current policy = ignore);
        observed := ignore :: !observed)
  in
  Plugin_transform.State.batch (fun () ->
      let _dispose_first =
        Location_watcher_policy.transform policy (fun editor ->
            editor.Location_watcher_policy.add [ "node_modules" ])
      in
      assert (Location_watcher_policy.current policy = [ "node_modules" ]);
      let dispose_overlay =
        Location_watcher_policy.transform policy (fun editor ->
            editor.Location_watcher_policy.add [ ".git" ])
      in
      assert (
        Location_watcher_policy.current policy = [ "node_modules"; ".git" ]);
      assert (!observed = []);
      dispose_overlay ();
      assert (Location_watcher_policy.current policy = [ "node_modules" ]);
      assert (!observed = []));
  assert (List.rev !observed = [ [ "node_modules" ] ]);
  (* passes the latest policy to later observers after a reentrant
     registration *)
  let policy = Location_watcher_policy.create () in
  let observed = ref [] in
  let reentered = ref false in
  let _dispose =
    Location_watcher_policy.observe policy (fun _ ->
        if not !reentered then begin
          reentered := true;
          let _dispose =
            Location_watcher_policy.transform policy (fun editor ->
                editor.Location_watcher_policy.add [ ".git" ])
          in
          assert (
            Location_watcher_policy.current policy
            = [ "node_modules"; ".git" ])
        end)
  in
  let _dispose =
    Location_watcher_policy.observe policy (fun ignore ->
        assert (Location_watcher_policy.current policy = ignore);
        observed := ignore :: !observed)
  in
  let _dispose =
    Location_watcher_policy.transform policy (fun editor ->
        editor.Location_watcher_policy.add [ "node_modules" ])
  in
  assert (
    Location_watcher_policy.current policy = [ "node_modules"; ".git" ]);
  assert (
    List.rev !observed
    = [ [ "node_modules"; ".git" ]; [ "node_modules"; ".git" ] ])

(* ---------- tool-html-markdown-budget.test.ts ---------- *)

let () =
  let max_markdown_bytes = 5 * 1024 * 1024 in
  let budget = max_markdown_bytes - (64 * 1024) in
  let cases =
    [
      ("exhausted budget", budget, "x", "", false);
      ("one byte short of an empty fence", budget - 13, "x", "", false);
      ( "last payload byte fits",
        budget - 15,
        "x",
        "\n\n```\nx\n```",
        false );
      ( "only an empty fence fits",
        budget - 14,
        "x",
        "\n\n```\n\n```",
        false );
      ( "Unicode payload truncates at a code point",
        budget - 18,
        "😀é",
        "\n\n```\n😀\n```",
        false );
      ( "quoted payload fits",
        budget - 23,
        "x",
        "\n\n> ```\n> x\n> ```",
        true );
      ( "only an empty quoted fence fits",
        budget - 22,
        "x",
        "\n\n> ```\n> \n> ```",
        true );
      ("one byte short of an empty quoted fence", budget - 21, "x", "", true);
    ]
  in
  List.iter
    (fun (_name, count, payload, suffix, quoted) ->
      let code = "<pre>" ^ payload ^ "</pre>" in
      let html =
        "<p>" ^ String.make count 'x' ^ "</p>"
        ^ if quoted then "<blockquote>" ^ code ^ "</blockquote>" else code
      in
      assert (String.length html <= max_markdown_bytes);
      let output = Tool_web.Webfetch.convert_html_to_markdown html in
      assert (String.length output <= max_markdown_bytes);
      assert (output = String.make (min count (budget - 2)) 'x' ^ suffix))
    cases

let () = print_endline "test_ut_core8 ok"
