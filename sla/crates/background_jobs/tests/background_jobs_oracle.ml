(* Differential oracle for background_jobs: real
   lib/background_jobs.ml + lib/json.ml. *)

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if code >= 32 && code <= 126 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)
let bool_s b = if b then "true" else "false"
let opt_s = function Some s -> s | None -> "<none>"

let polls = Hashtbl.create 16
let cancels = Hashtbl.create 16

let bump table id =
  let n = Option.value (Hashtbl.find_opt table id) ~default:0 in
  Hashtbl.replace table id (n + 1)

let count table id = Option.value (Hashtbl.find_opt table id) ~default:0

let job_s (j : Background_jobs.job) =
  Printf.sprintf "%s|%s|%s|%s|%s|q=%s|c=%s|cmd=%s|path=%s|model=%s|comp=%s|polls=%d|cancels=%d"
    j.id j.session_id
    (Background_jobs.kind_to_string j.kind)
    (Background_jobs.status_to_string j.status)
    j.body (bool_s j.quiet_cancelled) (bool_s j.claimed) (opt_s j.command)
    (opt_s j.path) (opt_s j.model)
    (match j.completed_at with Some _ -> "set" | None -> "none")
    (count polls j.id) (count cancels j.id)

let ids_s jobs =
  String.concat "," (List.map (fun j -> j.Background_jobs.id) jobs)

let outcome_s = function
  | Background_jobs.Cancelled_now -> "cancelled_now"
  | Background_jobs.Already_finished -> "already_finished"
  | Background_jobs.Missing -> "missing"

let () =
  let updated_trace = ref [] in
  let notify_trace = ref [] in
  Background_jobs.updated_hook :=
    Some (fun j -> updated_trace := j.Background_jobs.id :: !updated_trace);
  Background_jobs.notify_hook :=
    Some (fun j -> notify_trace := j.Background_jobs.id :: !notify_trace);
  let scripted_poll id outcomes =
    let remaining = ref outcomes in
    fun () ->
      bump polls id;
      match !remaining with
      | [] -> None
      | outcome :: rest ->
          remaining := rest;
          outcome
  in
  let j1 =
    Background_jobs.register ~session_id:"s1" ~kind:Background_jobs.Shell
      ~command:"ls"
      ~poll:
        (scripted_poll "job_shell_1"
           [ None; Some (Background_jobs.Completed, "done") ])
      ()
  in
  line "j1" j1.id;
  let j2 =
    Background_jobs.register ~session_id:"s1" ~kind:Background_jobs.Image
      ~path:"/tmp/x.png" ~model:"m1"
      ~poll:(scripted_poll "job_image_2" []) ()
  in
  line "j2" j2.id;
  let j3 =
    Background_jobs.register ~session_id:"s2" ~kind:Background_jobs.Video
      ~id:"custom" ~poll:(scripted_poll "custom" []) ()
  in
  line "j3" j3.id;
  line "list1" (ids_s (Background_jobs.list "s1"));
  line "j1a" (job_s j1);
  line "list2" (ids_s (Background_jobs.list "s2"));
  line "list3" (ids_s (Background_jobs.list "s1"));
  line "j1b" (job_s j1);
  line "list4" (ids_s (Background_jobs.list "s1"));
  line "j1c" (job_s j1);
  line "upd1" (String.concat "," (List.rev !updated_trace));
  Background_jobs.settle j2 Background_jobs.Error_status "boom";
  Background_jobs.settle j2 Background_jobs.Completed "late";
  line "j2a" (job_s j2);
  line "claimable1" (ids_s (Background_jobs.claimable "s1"));
  Background_jobs.claim j1;
  line "claimable2" (ids_s (Background_jobs.claimable "s1"));
  let j4 =
    Background_jobs.register ~session_id:"s1" ~kind:Background_jobs.Shell
      ~cancel:(fun () -> bump cancels "job_shell_3")
      ~poll:(scripted_poll "job_shell_3" []) ()
  in
  line "j4" j4.id;
  line "cancel1" (outcome_s (Background_jobs.cancel "s1" j4.id));
  line "j4a" (job_s j4);
  line "claimable3" (ids_s (Background_jobs.claimable "s1"));
  line "cancel2" (outcome_s (Background_jobs.cancel "s1" j4.id));
  line "cancel3" (outcome_s (Background_jobs.cancel "s1" "nope"));
  line "cancel4" (outcome_s (Background_jobs.cancel "s1" j2.id));
  let j5 =
    Background_jobs.register ~session_id:"s2" ~kind:Background_jobs.Shell
      ~cancel:
        (fun () ->
          bump cancels "job_shell_4";
          failwith "no")
      ~poll:(scripted_poll "job_shell_4" []) ()
  in
  line "j5" j5.id;
  line "cancel5" (outcome_s (Background_jobs.cancel "s2" j5.id));
  line "j5a" (job_s j5);
  let j6_poll_count = ref 0 in
  let j6 =
    Background_jobs.register ~session_id:"s2" ~kind:Background_jobs.Video
      ~poll:
        (fun () ->
          incr j6_poll_count;
          bump polls "job_video_5";
          if !j6_poll_count = 1 then failwith "poll boom"
          else Some (Background_jobs.Cancelled, "ext"))
      ()
  in
  line "j6" j6.id;
  line "list5" (ids_s (Background_jobs.list "s2"));
  line "j6a" (job_s j6);
  line "list6" (ids_s (Background_jobs.list "s2"));
  line "j6b" (job_s j6);
  line "claimable4" (ids_s (Background_jobs.claimable "s2"));
  (* watch *)
  let j7 =
    Background_jobs.register ~session_id:"s3" ~kind:Background_jobs.Shell
      ~poll:
        (scripted_poll "job_shell_6"
           [ None; Some (Background_jobs.Completed, "w") ])
      ()
  in
  line "j7" j7.id;
  Background_jobs.watch j7;
  Thread.delay 1.0;
  line "j7a" (job_s j7);
  line "notify1" (String.concat "," (List.rev !notify_trace));
  let j8 =
    Background_jobs.register ~session_id:"s3" ~kind:Background_jobs.Shell
      ~poll:(scripted_poll "job_shell_7" [])
      ~cancel:(fun () -> bump cancels "job_shell_7")
      ()
  in
  line "j8" j8.id;
  ignore (Background_jobs.cancel "s3" j8.id);
  Background_jobs.watch j8;
  Thread.delay 0.5;
  line "j8a" (job_s j8);
  line "notify2" (String.concat "," (List.rev !notify_trace));
  let j9 =
    Background_jobs.register ~session_id:"s3" ~kind:Background_jobs.Shell ()
  in
  line "j9" j9.id;
  Background_jobs.settle j9 Background_jobs.Completed "s";
  Background_jobs.claim j9;
  Background_jobs.watch j9;
  Thread.delay 0.5;
  line "j9a" (job_s j9);
  line "notify3" (String.concat "," (List.rev !notify_trace));
  (* settle_by_id *)
  let j10 =
    Background_jobs.register ~session_id:"s4" ~kind:Background_jobs.Image
      ~id:"img1" ()
  in
  Background_jobs.settle_by_id "img1" Background_jobs.Completed "byid";
  line "j10a" (job_s j10);
  Background_jobs.settle_by_id "img1" Background_jobs.Error_status "x";
  line "j10b" (job_s j10);
  let upd_before = List.length !updated_trace in
  Background_jobs.settle_by_id "nope" Background_jobs.Completed "x";
  line "upd2" (string_of_int (List.length !updated_trace - upd_before));
  let j11 =
    Background_jobs.register ~session_id:"s4" ~kind:Background_jobs.Shell ()
  in
  line "j11" j11.id;
  let j12 =
    Background_jobs.register ~session_id:"s5" ~kind:Background_jobs.Video ()
  in
  line "j12" j12.id;
  Background_jobs.settle j12 Background_jobs.Completed "v";
  line "running1" (ids_s (Background_jobs.all_running ()));
  line "all1" (ids_s (Background_jobs.all_jobs ()));
  line "cancelany1" (outcome_s (Background_jobs.cancel_any j11.id));
  line "cancelany2" (outcome_s (Background_jobs.cancel_any "nope"));
  line "cancelany3" (outcome_s (Background_jobs.cancel_any "img1"));
  (* cancel_session with poll-settle during list *)
  let j13 =
    Background_jobs.register ~session_id:"s5" ~kind:Background_jobs.Shell
      ~poll:
        (scripted_poll "job_shell_11"
           [ Some (Background_jobs.Completed, "auto") ])
      ()
  in
  line "j13" j13.id;
  let j14 =
    Background_jobs.register ~session_id:"s5" ~kind:Background_jobs.Shell
      ~cancel:(fun () -> bump cancels "job_shell_12")
      ~poll:(scripted_poll "job_shell_12" []) ()
  in
  line "j14" j14.id;
  Background_jobs.cancel_session "s5";
  line "j13a" (job_s j13);
  line "j14a" (job_s j14);
  line "claimable5" (ids_s (Background_jobs.claimable "s5"));
  (* replace same id *)
  let _ =
    Background_jobs.register ~session_id:"s6" ~kind:Background_jobs.Shell
      ~id:"dup" ()
  in
  let _ =
    Background_jobs.register ~session_id:"s6" ~kind:Background_jobs.Image
      ~id:"dup" ~poll:(scripted_poll "dup" []) ()
  in
  line "list7" (ids_s (Background_jobs.list "s6"));
  (match Background_jobs.find "s6" "dup" with
   | Some j -> line "dup" (job_s j)
   | None -> line "dup" "<none>");
  let j15 =
    Background_jobs.register ~session_id:"s6" ~kind:Background_jobs.Shell ()
  in
  line "j15" j15.id;
  line "list8" (ids_s (Background_jobs.list "s6"));
  (* clear *)
  Background_jobs.clear ();
  line "list9" (ids_s (Background_jobs.list "s6"));
  line "all2" (ids_s (Background_jobs.all_jobs ()));
  let j16 =
    Background_jobs.register ~session_id:"s6" ~kind:Background_jobs.Shell ()
  in
  line "j16" j16.id;
  (* metadata *)
  let j17 =
    Background_jobs.register ~session_id:"s7" ~kind:Background_jobs.Shell
      ~notice_metadata:
        (ref [ ("exit", Json.Number "0"); ("truncated", Json.Bool false) ])
      ()
  in
  line "meta" (Json.to_string (Json.Object !(j17.notice_metadata)));
  (* raising updated hook *)
  Background_jobs.updated_hook := Some (fun _ -> failwith "hook");
  let j18 =
    Background_jobs.register ~session_id:"s7" ~kind:Background_jobs.Shell ()
  in
  line "j18" j18.id;
  line "list10" (ids_s (Background_jobs.list "s7"));
  Background_jobs.updated_hook :=
    Some (fun j -> updated_trace := j.Background_jobs.id :: !updated_trace);
  (* blocking *)
  let flag1 =
    Background_jobs.register_blocking ~session_id:"s1" ~id:"b1"
      ~type_:"shell" ~title:"Build"
  in
  line "flag1" (bool_s !flag1);
  let flag2 =
    Background_jobs.register_blocking ~session_id:"s1" ~id:"b2"
      ~type_:"codemode" ~title:""
  in
  let _flag3 =
    Background_jobs.register_blocking ~session_id:"s2" ~id:"b3"
      ~type_:"shell" ~title:"Other"
  in
  line "hint1" (opt_s (Background_jobs.blocking_hint "s1"));
  Thread.delay 3.2;
  line "hint2" (opt_s (Background_jobs.blocking_hint "s1"));
  let pairs_s pairs =
    String.concat "," (List.map (fun (t, title) -> t ^ ":" ^ title) pairs)
  in
  line "bg1" (pairs_s (Background_jobs.background_all "s1"));
  line "flags" (bool_s !flag1 ^ "," ^ bool_s !flag2);
  line "bg2" (pairs_s (Background_jobs.background_all "s1"));
  line "hint3" (opt_s (Background_jobs.blocking_hint "s1"));
  line "bg3" (pairs_s (Background_jobs.background_all "s2"));
  Background_jobs.unregister_blocking "b2";
  let flag2b =
    Background_jobs.register_blocking ~session_id:"s1" ~id:"b2"
      ~type_:"shell" ~title:"Again"
  in
  line "flag2b" (bool_s !flag2b);
  line "bg4" (pairs_s (Background_jobs.background_all "s1"));
  line "synthetic"
    (Background_jobs.background_synthetic_text
       [ ("shell", "Build"); ("codemode", "b2") ])
