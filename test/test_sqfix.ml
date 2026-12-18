open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("sqfix: " ^ name)

let tmpdir () =
  let dir = Filename.temp_file "sqfix" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let touch dir name ~exec =
  let path = Filename.concat dir name in
  let oc = open_out path in
  output_string oc "#!/bin/sh\nexit 0\n";
  close_out oc;
  Unix.chmod path (if exec then 0o755 else 0o644);
  path

let () =
  (* Release asset name next to the executable is found. *)
  let dir = tmpdir () in
  let asset = touch dir "sqrequest-linux-x64" ~exec:true in
  check "release asset name found" (Sqrequest.find_in_dir dir = Some asset);
  (* Plain name wins over asset name. *)
  let plain = touch dir "sqrequest" ~exec:true in
  check "plain name preferred" (Sqrequest.find_in_dir dir = Some plain);
  (* Other sqrequest-* names are found; non-executables skipped. *)
  let dir2 = tmpdir () in
  ignore (touch dir2 "sqrequest-linux-x64" ~exec:false);
  let other = touch dir2 "sqrequest-custom" ~exec:true in
  check "sqrequest-* found, non-exec skipped"
    (Sqrequest.find_in_dir dir2 = Some other);
  check "empty dir" (Sqrequest.find_in_dir (tmpdir ()) = None);
  (* Free model + auto + no sqrequest: loud error, no curl. *)
  Unix.putenv "OPENCODE_TRANSPORT" "auto";
  Unix.putenv "OPENCODE_SQREQUEST" "/nonexistent/sqrequest";
  (* PATH without sqrequest; sibling dir is the test binary's,
     which has no sqrequest in a clean build tree. Only assert
     when discovery really finds nothing. *)
  (match Sqrequest.find () with
   | Some _ -> ()
   | None ->
       let request =
         Provider_transport.make_request
           ~url:"https://opencode.ai/inference/v1/chat/completions"
           ~body:{|{"model":"iceman-free"}|} ()
       in
       (match
          Provider_transport.send_stream request ~on_chunk:(fun _ -> ())
        with
        | Ok _ -> failwith "sqfix: free request without sqrequest succeeded"
        | Error e ->
            check "error names sqrequest"
              (let m = e.Provider_transport.message in
               let needle = "OPENCODE_SQREQUEST" in
               let rec go i =
                 i + String.length needle <= String.length m
                 && (String.sub m i (String.length needle) = needle
                    || go (i + 1))
               in
               go 0)));
  print_endline "test_sqfix ok"
