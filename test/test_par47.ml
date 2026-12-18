open Ocaml_opencode_lib
let check name cond =
  if not cond then failwith ("check failed: " ^ name)

let () =
  Background_jobs.clear ();
  let flag =
    Background_jobs.register_blocking ~session_id:"ses_1" ~id:"sh_1"
      ~type_:"shell" ~title:"sleep 10"
  in
  check "not backgrounded" (not !flag);
  let backgrounded = Background_jobs.background_all "ses_1" in
  check "backgrounded list" (backgrounded = [ ("shell", "sleep 10") ]);
  check "flag set" !flag;
  check "second background_all empty"
    (Background_jobs.background_all "ses_1" = []);
  Background_jobs.unregister_blocking "sh_1";
  let text = Background_jobs.background_synthetic_text backgrounded in
  check "synthetic text"
    (String.length text > 100
    && String.sub text 0 4 = "User");
  (* job registry live list/cancel *)
  let cancelled = ref false in
  let job =
    Background_jobs.register ~session_id:"ses_1"
      ~kind:Background_jobs.Shell ~id:"sh_2" ~command:"sleep 5"
      ~cancel:(fun () -> cancelled := true) ()
  in
  check "all_jobs" (List.mem job (Background_jobs.all_jobs ()));
  (match Background_jobs.cancel_any "sh_2" with
   | Background_jobs.Cancelled_now -> ()
   | _ -> failwith "cancel_any");
  check "cancel ran" !cancelled;
  check "cancel unknown missing"
    (Background_jobs.cancel_any "nope" = Background_jobs.Missing);
  print_endline "test_par47 ok"
