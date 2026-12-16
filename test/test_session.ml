open Ocaml_opencode_lib

let () =
  (* Session history order and clear *)
  let s = Session.create "ses_test" in
  ignore (Session.add_user s "hello");
  ignore (Session.add_assistant s "hi");
  assert (Session.count s = 2);
  (match Session.history s with
   | [ a; b ] ->
       assert (Message.type_name a = "user");
       assert (Message.text_of a = "hello");
       assert (Message.type_name b = "assistant");
       assert (Message.text_of b = "hi")
   | _ -> assert false);
  Session.clear s;
  assert (Session.count s = 0);
  print_endline "test_session ok"
