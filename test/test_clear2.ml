open Ocaml_opencode_lib

(* /clear regression: after session.clear the first prompt must be
   admitted to (and the turn must run against) the NEW session.
   The bug: the cli transport ran the startup-captured session, so
   the request carried the old history without the new prompt and
   the model continued the old conversation. *)

let texts session =
  List.map Message.text_of (Session.history session)

let () =
  let old =
    Session.create_new ~projectID:"proj-1"
      ~location:
        { Session.directory = "/mnt/d/projects/codex-ultra/packages/cxu";
          workspaceID = None }
      ()
  in
  Session.add_user old "evaluate this codebase";
  Session.add_assistant old "Engineering Assessment: old project";
  let tui =
    Tui.create ~agent:"build" ~model:"some-model" ~provider:"opencode"
      ~directory:"/mnt/d/projects/codex-ultra/packages/cxu"
      ~color_enabled:false old
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  (* /clear: fresh session id, empty history, same project/location,
     model/agent selection retained *)
  let state, action = Tui_app.submit_prompt state "/clear" in
  assert (action = Tui_app.Continue);
  let fresh = (Tui_app.tui state).Tui.session in
  assert (Session.id fresh <> Session.id old);
  assert (Session.history fresh = []);
  assert (fresh.Session.projectID = "proj-1");
  assert (fresh.Session.location.directory = old.Session.location.directory);
  assert ((Tui_app.tui state).Tui.model = "some-model");
  assert ((Tui_app.tui state).Tui.provider = "opencode");
  assert ((Tui_app.tui state).Tui.agent = "build");
  (* first prompt after clear lands on the new session only *)
  let state, action =
    Tui_app.submit_prompt state "what model are you?"
  in
  assert (action = Tui_app.Submit "what model are you?");
  assert (texts fresh = [ "what model are you?" ]);
  assert (
    texts old
    = [ "evaluate this codebase"; "Engineering Assessment: old project" ]);
  (* the transport request targets the new session object, so the
     history assembled for the request is just the new prompt *)
  let seen = ref None in
  let transport (request : Tui_live.request) emit _ask =
    seen := Some request;
    emit (Turn.Step_start { index = 0 });
    emit (Turn.Text_delta { id = "t1"; text = "a model"; native = None });
    emit
      (Turn.Finish
         {
           finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
           usage = None;
           native = None;
         });
    Ok ()
  in
  let state, result =
    Tui_app.drive ~transport state "what model are you?"
  in
  assert (result = Ok ());
  (match !seen with
   | None -> assert false
   | Some request ->
       assert (request.session == fresh);
       assert (request.session_id = Session.id fresh);
       assert (request.prompt = "what model are you?");
       assert (request.agent = "build");
       assert (request.model.Message.id = "some-model");
       assert (request.model.providerID = "opencode");
       assert (List.hd (texts request.session) = "what model are you?");
       assert (not (List.mem "evaluate this codebase" (texts request.session))));
  (* a second /clear + prompt likewise targets its own session *)
  let state, _ = Tui_app.submit_prompt state "/clear" in
  let fresh2 = (Tui_app.tui state).Tui.session in
  assert (Session.id fresh2 <> Session.id fresh);
  let state, action = Tui_app.submit_prompt state "second question" in
  assert (action = Tui_app.Submit "second question");
  seen := None;
  let _state, result = Tui_app.drive ~transport state "second question" in
  assert (result = Ok ());
  (match !seen with
   | None -> assert false
   | Some request ->
       assert (request.session == fresh2);
       assert (List.hd (texts request.session) = "second question"));
  print_endline "test_clear2 ok"
