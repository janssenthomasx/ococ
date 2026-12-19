(* par106: /goal attachments reach the kickoff prompt.
   goal.ts execute: attached = any of input.prompt.files/agents/
   skills non-empty; attached kickoffs go through
   ctx.session.prompt({ ...input.prompt, text: kickoff, metadata,
   delivery }) (stored as a user message), otherwise the described
   synthetic notice. session.command forwards files/agents/skills
   verbatim (session/command.ts), and the TUI composer sends its
   files plus agent/skill/file mentions with the command
   (prompt/index.tsx). *)

open Ocaml_opencode_lib

let () =
  let store = Hashtbl.create 8 in
  let synthetics = ref [] in
  let prompts = ref [] in
  let session = Session.create "ses_1" in
  let ops : Goal_wire.ops =
    {
      storage =
        {
          get = (fun k -> Hashtbl.find_opt store k);
          set = (fun k v -> Hashtbl.replace store k v);
          remove = (fun k -> Hashtbl.remove store k);
          scan = (fun _ -> []);
        };
      emit_changed = (fun ~session_id:_ _ -> ());
      synthetic =
        (fun ~session_id:_ ~text ~description ~metadata ~delivery ->
          synthetics := (text, description, metadata, delivery) :: !synthetics);
      prompt =
        (fun ~session_id:_ ~input ~text ~metadata ->
          prompts := (input, text, metadata) :: !prompts);
      generate = (fun ~session_id:_ ~prompt:_ -> Ok "{}");
      compact = (fun ~session_id:_ -> ());
      get_session = (fun id -> if id = "ses_1" then Some session else None);
      update_title = (fun ~session_id:_ ~title:_ -> ());
      history = (fun ~session_id:_ -> []);
      now_ms = (fun () -> 1000.);
      new_id = (fun () -> "goal-1");
      boot = "boot-1";
      arm_timer = (fun ~session_id:_ ~delay_ms:_ _ -> ());
      disarm_timer = (fun ~session_id:_ -> ());
      has_timer = (fun ~session_id:_ -> false);
      log_warning = (fun _ -> ());
    }
  in
  let t = Goal_wire.create ops in
  let file =
    Json.Object
      [
        ("uri", Json.String "file:///tmp/spec.md");
        ("name", Json.String "spec.md");
      ]
  in
  let agent = Json.Object [ ("name", Json.String "reviewer") ] in
  let skill = Json.Object [ ("id", Json.String "tdd") ] in
  let input ?(files = []) ?(agents = []) ?(skills = [])
      ?(delivery = Session_runner.Steer) text : Goal_wire.prompt_input =
    { text; files; agents; skills; delivery }
  in
  (* files+agents+skills: kickoff prompt carries all three, no
     synthetic notice, delivery preserved *)
  assert (
    Goal_wire.execute t ~session_id:"ses_1"
      (input ~files:[ file ] ~agents:[ agent ] ~skills:[ skill ]
         ~delivery:Session_runner.Queue "Ship it")
    = Ok ());
  assert (!synthetics = []);
  (match !prompts with
   | [ (got, text, metadata) ] ->
       assert (got.files = [ file ]);
       assert (got.agents = [ agent ]);
       assert (got.skills = [ skill ]);
       assert (got.delivery = Session_runner.Queue);
       assert (text = Goal.kickoff "Ship it");
       assert (
         List.assoc_opt "goalID" metadata = Some (Message.String "goal-1"))
   | _ -> assert false);
  (* agents-only and skills-only are attached too *)
  prompts := [];
  assert (
    Goal_wire.execute t ~session_id:"ses_1" (input ~agents:[ agent ] "Again")
    = Ok ());
  assert (List.length !prompts = 1 && !synthetics = []);
  prompts := [];
  assert (
    Goal_wire.execute t ~session_id:"ses_1" (input ~skills:[ skill ] "More")
    = Ok ());
  assert (List.length !prompts = 1 && !synthetics = []);
  (* no attachments: described synthetic, no prompt (regression) *)
  prompts := [];
  assert (Goal_wire.execute t ~session_id:"ses_1" (input "Plain") = Ok ());
  assert (!prompts = []);
  (match !synthetics with
   | [ (text, Some description, _, Session_runner.Steer) ] ->
       assert (text = Goal.kickoff "Plain");
       assert (description = "Goal: Plain")
   | _ -> assert false);
  (* pause ignores attachments: state write only, no turn *)
  synthetics := [];
  assert (
    Goal_wire.execute t ~session_id:"ses_1"
      (input ~files:[ file ] "pause")
    = Ok ());
  assert (!prompts = [] && !synthetics = []);
  assert ((Option.get (Goal_wire.read t "ses_1")).status = Goal.Paused);
  (* session.command payload: files/agents/skills/delivery parsed
     and forwarded to the kickoff prompt *)
  let payload =
    Json.Object
      [
        ("files", Json.Array [ file ]);
        ("agents", Json.Array [ agent ]);
        ("skills", Json.Array [ skill ]);
        ("delivery", Json.String "queue");
      ]
  in
  (match
     Goal_wire.execute_server_command ~session_id:"ses_1" ~name:"goal"
       ~text:"Via server" ~payload
   with
   | Some (Ok true) -> ()
   | _ -> assert false);
  (match !prompts with
   | [ (got, text, _) ] ->
       assert (got.files = [ file ] && got.agents = [ agent ]);
       assert (got.skills = [ skill ]);
       assert (got.delivery = Session_runner.Queue);
       assert (text = Goal.kickoff "Via server")
   | _ -> assert false);
  (* composer mentions -> prompt payloads (prompt/index.tsx entry
     shapes): agent name, skill id, file/reference as file parts *)
  let mention kind name : Tui_input.mention =
    { kind; name; start = 6; stop = 6 + String.length name + 1; text = "@" ^ name }
  in
  let mentions =
    [
      mention Tui_input.Agent "reviewer";
      mention Tui_input.Skill "tdd";
      mention Tui_input.File "src/main.ml";
      mention Tui_input.Reference "docs";
    ]
  in
  (match Prompt_attach.agents_json mentions with
   | [ Message.Object fields ] ->
       assert (List.assoc_opt "name" fields = Some (Message.String "reviewer"));
       (match List.assoc_opt "mention" fields with
        | Some (Message.Object range) ->
            assert (List.assoc_opt "text" range = Some (Message.String "@reviewer"))
        | _ -> assert false)
   | _ -> assert false);
  (match Prompt_attach.skills_json mentions with
   | [ Message.Object fields ] ->
       assert (List.assoc_opt "id" fields = Some (Message.String "tdd"))
   | _ -> assert false);
  (match Prompt_attach.mention_files_json mentions with
   | [ Message.Object first; Message.Object _ ] ->
       assert (
         List.assoc_opt "name" first = Some (Message.String "src/main.ml"));
       (match List.assoc_opt "uri" first with
        | Some (Message.String uri) ->
            assert (String.length uri > 0)
        | _ -> assert false)
   | _ -> assert false);
  assert (Prompt_attach.agents_json [] = []);
  assert (Prompt_attach.skills_json [] = []);
  assert (Prompt_attach.mention_files_json [] = []);
  print_endline "test_par106 ok"
