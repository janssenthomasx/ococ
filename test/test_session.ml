open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let read_all path =
  let ic = open_in path in
  let buf = Buffer.create 256 in
  (try
     while true do
       Buffer.add_channel buf ic 256
     done
   with End_of_file -> ());
  close_in ic;
  Buffer.contents buf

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
  (* REPL loop over temp files *)
  let in_path = Filename.temp_file "ocaml_opencode_in" ".txt" in
  let out_path = Filename.temp_file "ocaml_opencode_out" ".txt" in
  let oc = open_out in_path in
  output_string oc "hello lion\n/history\n/clear\n/history\n/exit\n";
  close_out oc;
  let session = Session.create "ses_repl" in
  let input = open_in in_path in
  let output = open_out out_path in
  let code =
    Repl.run_with ~input ~output
      ~responder:(fun _ text -> "echo: " ^ text)
      session
  in
  close_in input;
  close_out output;
  assert (code = 0);
  let out = read_all out_path in
  assert (contains out "echo: hello lion");
  assert (contains out "user: hello lion");
  assert (contains out "(history cleared)");
  assert (contains out "(history empty)");
  Sys.remove in_path;
  Sys.remove out_path;
  print_endline "test_session ok"
