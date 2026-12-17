(* gap20 codemode6: per-job diff collector, global mutation lock,
   fetch prompt_wake wiring (cli-side; api shape covered here). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

(* write tool stand-in: records its file into the running job's diff
   collector, like the real inner write tool does. *)
let handler =
  {
    Codemode_exec.call_tool =
      (fun _path input ->
        let field name =
          match input with
          | Message.Object fields -> (
              match List.assoc_opt name fields with
              | Some (Message.String value) -> value
              | _ -> "")
          | _ -> ""
        in
        if field "content" = "aaa" then Thread.delay 0.3;
        (match Codemode_exec.current_collector () with
        | Some collector ->
            Codemode_exec.record_diff collector
              {
                Codemode_exec.file = field "path";
                status = "modified";
                additions = Some 1;
                deletions = Some 0;
                patch = None;
              }
        | None -> ());
        Ok Message.Null);
    agents = None;
  }

let read_file path =
  let ic = open_in_bin path in
  let text = really_input_string ic (in_channel_length ic) in
  close_in ic;
  text

let () =
  let dir = Filename.temp_file "codemode6" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let full = { Codemode.plain_mode with full = true } in
  let host =
    Codemode_exec.spawn
      ~entries:[ Codemode_exec.entry ~path:"write" ~description:"Write" () ]
      ~handler ()
  in
  let bg code =
    match
      Codemode_exec.execute_tool host ~session_id:"ses_6" ~mode:full
        (Message.Object
           [
             ("code", Message.String code);
             ("background", Message.Bool true);
           ])
    with
    | Ok (_, Some job_id, _) -> job_id
    | Ok _ -> failwith "expected background job"
    | Error message -> failwith message
  in
  (* two concurrent jobs on one host: files must not mix *)
  let file_a = Filename.concat dir "a.txt" in
  let file_b = Filename.concat dir "b.txt" in
  let job_a =
    bg
      (Printf.sprintf
         "let a = tools.write {|{\"path\":%S,\"content\":\"aaa\"}|} in let b = tools.write {|{\"path\":%S,\"content\":\"aaa2\"}|} in return \"a\""
         file_a file_a)
  in
  let job_b =
    bg
      (Printf.sprintf
         "let a = tools.write {|{\"path\":%S,\"content\":\"bbb\"}|} in return \"b\""
         file_b)
  in
  ignore (Codemode_exec.wait_job job_a);
  ignore (Codemode_exec.wait_job job_b);
  let files_a =
    List.map
      (fun (e : Codemode_exec.diff_entry) -> e.file)
      (Codemode_exec.job_files job_a)
  in
  let files_b =
    List.map
      (fun (e : Codemode_exec.diff_entry) -> e.file)
      (Codemode_exec.job_files job_b)
  in
  check "job a files only a" (files_a = [ file_a; file_a ]);
  check "job b files only b" (files_b = [ file_b ]);
  Codemode_exec.shutdown host;

  (* global mutation lock: edit tool and a held File_mutation lock
     on the same file serialize; different spelling same lock *)
  let target = Filename.concat dir "shared.txt" in
  let oc = open_out target in
  output_string oc "one";
  close_out oc;
  let edited = ref false in
  let worker_ref = ref None in
  File_mutation.with_path (dir ^ "/./shared.txt") (fun () ->
      worker_ref :=
        Some
          (Thread.create
          (fun () ->
            (match
               Tool_edit.Edit.execute ~cwd:dir
                 ~authorize:(fun _ -> true)
                 {
                   Tool_edit.Edit.path = "shared.txt";
                   old_string = "one";
                   new_string = "two";
                   replace_all = false;
                 }
             with
             | Ok _ -> edited := true
             | Error message -> failwith message))
             ());
      Thread.delay 0.3;
      check "edit blocked by global lock" (not !edited));
  Thread.join (Option.get !worker_ref);
  check "edit ran after lock" (!edited && read_file target = "two");

  (* patch multi-file lock + write tool share the same lock *)
  let other = Filename.concat dir "other.txt" in
  let wrote = ref false in
  let worker2_ref = ref None in
  File_mutation.with_lock [ target; other ] (fun () ->
      worker2_ref :=
        Some
          (Thread.create
          (fun () ->
            (match
               Tool_edit.Write.execute ~cwd:dir
                 ~authorize:(fun _ -> true)
                 { Tool_edit.Write.path = "other.txt"; content = "x" }
             with
             | Ok _ -> wrote := true
             | Error message -> failwith message))
             ());
      Thread.delay 0.3;
      check "write blocked by multi lock" (not !wrote));
  Thread.join (Option.get !worker2_ref);
  check "write ran after lock" (!wrote && read_file other = "x");

  (* diff state restore keeps entries and budget *)
  let collector = Codemode_exec.make_diff_collector () in
  Codemode_exec.record_diff collector
    {
      Codemode_exec.file = "f.txt";
      status = "added";
      additions = Some 1;
      deletions = Some 0;
      patch = Some "patch";
    };
  let restored =
    Codemode_exec.restore_diff_collector
      (Codemode_exec.diff_state collector)
  in
  check "diff state restored"
    (List.length (Codemode_exec.diff_files restored) = 1
    && snd (Codemode_exec.diff_state restored)
       = Codemode_exec.diff_max_patch_bytes - 5);
  print_endline "test_codemode6 ok"
