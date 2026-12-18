(* par12: always rules persist via on_save, deduped. *)
open Ocaml_opencode_lib

let () =
  let saved = ref [] in
  let persisted = ref [] in
  let ctx =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~saved
      ~ask:(fun _ -> (Permission.Always, None))
      ~on_save:(fun a r -> persisted := !persisted @ [ (a, r) ])
      ()
  in
  let call =
    Tool_loop.call ~id:"call1" ~name:"bash"
      (Message.Object [ ("command", Message.String "ls") ])
  in
  let auth () =
    Tool_loop.authorize ctx call ~action:"bash"
      ~resources:[ "ls *" ] ~save:(Some [ "ls *" ])
  in
  assert (auth ());
  assert (!persisted = [ ("bash", "ls *") ]);
  assert (!saved = [ ("bash", "ls *") ]);
  (* second call allowed by saved rule, no duplicate persist *)
  assert (auth ());
  assert (!persisted = [ ("bash", "ls *") ]);
  print_endline "test_par12 ok"
