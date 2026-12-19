(* Differential oracle for lib/private_executable.ml. The runner
   substitutes __ROOT__ with this side's scratch root; outputs
   print paths relative to it. Scenarios mirror
   private_executable_harness.sla. *)
module PE = Private_executable

let root = "__ROOT__"

let payload = "fake-binary-v1\n\x00\x01\x02tail"

let sha = Provider_bedrock.sha256_hex payload

let rel path =
  let n = String.length root in
  if String.length path >= n && String.sub path 0 n = root then
    "<ROOT>" ^ String.sub path n (String.length path - n)
  else path

let show tag f =
  match f () with
  | Ok path -> Printf.printf "%s=ok:%s\n" tag (rel path)
  | Error msg -> Printf.printf "%s=fail:%s\n" tag (rel msg)

let run tag f =
  show tag (fun () ->
      try Ok (f ()) with
      | Failure msg -> Error msg
      | Unix.Unix_error (code, fn, arg) ->
          Error
            (Printf.sprintf "unix:%s:%s:%s" (Unix.error_message code) fn
               (rel arg))
      | Sys_error msg -> Error ("sys:" ^ rel msg))

let install ?platform ?replace_invalid ~root ~read () =
  PE.install ?platform ?replace_invalid ~root ~name:"tool" ~version:"1.2.3"
    ~sha256:sha ~read ()

let write_file path contents =
  let ch = open_out_bin path in
  output_string ch contents;
  close_out ch

let dest_of r =
  Filename.concat
    (Filename.concat r ("1.2.3-" ^ String.sub sha 0 16))
    "tool"

let () =
  (* Filename faces *)
  List.iter
    (fun p -> Printf.printf "dirname(%s)=%s\n" p (Filename.dirname p))
    [ ""; "a"; "a/"; "/"; "/a"; "a/b"; "a/b/"; "/a/b/c"; "."; "./a" ];
  List.iter
    (fun (d, f) -> Printf.printf "concat(%s,%s)=%s\n" d f (Filename.concat d f))
    [ ("", "f"); ("/x", "f"); ("/x/", "f"); ("/x", "/f"); (".", "f"); ("/", "f") ];
  (* 1 fresh install *)
  run "fresh" (fun () -> install ~root ~read:(fun () -> payload) ());
  (* 2 reuse: read must not be called *)
  run "reuse" (fun () ->
      install ~root ~read:(fun () -> failwith "read called") ());
  (* 3 corrupt cache *)
  write_file (dest_of root) "corrupted";
  run "corrupt" (fun () -> install ~root ~read:(fun () -> payload) ());
  (* 4 replace_invalid rewrites *)
  run "replace" (fun () ->
      install ~replace_invalid:true ~root ~read:(fun () -> payload) ());
  (* 5 embedded mismatch *)
  let root5 = root ^ "-r5" in
  run "embedded" (fun () ->
      PE.install ~root:root5 ~name:"tool" ~version:"1.2.3"
        ~sha256:(Provider_bedrock.sha256_hex "other")
        ~read:(fun () -> payload) ());
  (* 6 read raises *)
  let root6 = root ^ "-r6" in
  run "readfail" (fun () ->
      install ~root:root6 ~read:(fun () -> failwith "no embedded bytes") ());
  (* 7 win32 *)
  let root7 = root ^ "-r7" in
  run "win32" (fun () ->
      install ~platform:"win32" ~root:root7 ~read:(fun () -> payload) ());
  (* 8 root is a symlink *)
  let real8 = root ^ "-real8" in
  Unix.mkdir real8 0o755;
  Unix.symlink real8 (root ^ "-link8");
  run "symlinkroot" (fun () ->
      install ~root:(root ^ "-link8") ~read:(fun () -> payload) ());
  (* 9 destination is a directory *)
  let root9 = root ^ "-r9" in
  run "destdir_setup" (fun () -> install ~root:root9 ~read:(fun () -> payload) ());
  Sys.remove (dest_of root9);
  Unix.mkdir (dest_of root9) 0o755;
  run "destdir" (fun () -> install ~root:root9 ~read:(fun () -> payload) ());
  run "destdir_replace" (fun () ->
      install ~replace_invalid:true ~root:root9 ~read:(fun () -> payload) ());
  (* 10 version dir is a file *)
  let root10 = root ^ "-r10" in
  Unix.mkdir root10 0o755;
  write_file
    (Filename.concat root10 ("1.2.3-" ^ String.sub sha 0 16))
    "not a dir";
  run "versionfile" (fun () ->
      install ~root:root10 ~read:(fun () -> payload) ());
  (* 11 short expected sha: leaf uses the whole string *)
  let root11 = root ^ "-r11" in
  run "shortsha" (fun () ->
      PE.install ~root:root11 ~name:"tool" ~version:"9.9" ~sha256:"abc"
        ~read:(fun () -> payload) ());
  (* 12 nested fresh root: mkdir_p creates intermediates *)
  run "nested" (fun () ->
      install ~root:(root ^ "-r12/a/b") ~read:(fun () -> payload) ())
