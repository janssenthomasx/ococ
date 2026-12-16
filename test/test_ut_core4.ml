open Ocaml_opencode_lib

(* Ported unit tests, next core batch: repository.test.ts,
   util/error-summary.test.ts, util/which.test.ts (unix cases;
   PATHEXT / Path casing / app-execution-alias are win32-only in the
   original), config/image.test.ts (limits merge part; the observer
   reload harness is Effect-layer). *)

let tmpdir () =
  let dir = Filename.temp_file "ut-core4" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

(* ---------- repository.test.ts ---------- *)

let () =
  let reference = Repository.parse_remote "owner/repo" in
  assert (reference.host = "github.com");
  assert (reference.path = "owner/repo");
  assert (reference.segments = [ "owner"; "repo" ]);
  assert (reference.repo = "repo");
  assert (reference.remote = "https://github.com/owner/repo.git");
  assert (reference.label = "owner/repo");
  assert (
    Repository.cache_path "/cache" reference ()
    = Filename.concat "/cache" "github.com/owner/repo");
  assert (
    Repository.cache_path "/cache" reference ~branch:"main" ()
    = Filename.concat "/cache" "github.com/owner/repo@main");
  assert (
    Repository.cache_path "/cache" reference ~branch:"feature/x" ()
    = Filename.concat "/cache" "github.com/owner/repo@feature%2Fx");
  assert (Repository.cache_identity reference = "github.com/owner/repo");

  let gitlab = Repository.parse_remote "gitlab.com/group/repo" in
  assert (gitlab.host = "gitlab.com" && gitlab.path = "group/repo");
  assert (gitlab.remote = "https://gitlab.com/group/repo.git");
  assert (gitlab.label = "gitlab.com/group/repo");
  let scp = Repository.parse_remote "git@github.com:owner/repo.git" in
  assert (scp.host = "github.com" && scp.path = "owner/repo");
  assert (scp.remote = "git@github.com:owner/repo.git");
  assert (scp.label = "owner/repo");

  assert (
    Repository.cache_path "/cache"
      (Repository.parse_remote "ssh://git@example.com:2222/owner/repo")
      ()
    = Filename.concat "/cache" "example.com/2222/owner/repo");

  let local_path = Filename.concat (Sys.getcwd ()) "repo.git" in
  let reference =
    Option.get (Repository.parse ("file://" ^ local_path))
  in
  assert (reference.host = "file");
  assert (reference.protocol = Some "file:");
  assert (reference.label = local_path);
  assert (Repository.is_file reference);
  assert (not (Repository.is_remote reference));
  assert (
    try
      ignore (Repository.parse_remote ("file://" ^ local_path));
      false
    with Repository.Unsupported_local _ -> true);

  let invalid input =
    try
      ignore (Repository.parse_remote input);
      false
    with Repository.Invalid_reference _ -> true
  in
  assert (invalid "not-a-repo");
  assert (invalid "git@github.com:../../../etc/passwd");
  Repository.validate_branch "feature/docs.v1";
  let invalid_branch branch =
    try
      Repository.validate_branch branch;
      false
    with Repository.Invalid_branch _ -> true
  in
  assert (invalid_branch "-bad");
  assert (invalid_branch "bad..branch");
  assert (invalid_branch "bad branch");

  List.iter
    (fun input -> assert (invalid input))
    [
      "..:repo";
      "git@..:repo";
      "../owner/repo";
      "ssh://../repo";
      "ssh://..:22/repo";
      "https://%2e%2e/owner/repo";
      ".:repo";
    ];

  let shorthand = Repository.parse_remote "owner/repo" in
  assert (
    Repository.same shorthand
      (Repository.parse_remote "https://github.com/owner/repo.git"));
  assert (
    Repository.same shorthand
      (Repository.parse_remote "github.com/owner/repo"))

(* ---------- util/error-summary.test.ts ---------- *)

let () =
  let root =
    Error_summary.make ~name:"Error"
      ~message:"connect ECONNREFUSED 127.0.0.1:443"
      ~code:(`String "ECONNREFUSED") ~errno:(-61.) ()
  in
  let error =
    Error_summary.make ~name:"Error"
      ~message:
        "Incompatible auth server: does not support dynamic client \
         registration"
      ~cause:root ()
  in
  (match Error_summary.from (Some error) with
  | [ first; second ] ->
      assert (first.type_ = "Error");
      assert (
        first.message
        = Some
            "Incompatible auth server: does not support dynamic client \
             registration");
      assert (first.code = None && first.errno = None);
      assert (second.type_ = "Error");
      assert (second.message = Some "connect ECONNREFUSED 127.0.0.1:443");
      assert (second.code = Some (`String "ECONNREFUSED"));
      assert (second.errno = Some (-61.))
  | _ -> assert false);
  let summary =
    Error_summary.from
      (Some (Error_summary.make ~name:"Error" ~message:"" ()))
  in
  (match summary with
  | [ entry ] ->
      assert (entry.type_ = "Error" && entry.message = None)
  | _ -> assert false);
  let json =
    Message_json.json_to_string
      (Error_summary.to_json
         (Some (Error_summary.make ~name:"Error" ~message:"" ())))
  in
  assert (not (String.contains json 's' && json = "stack"));
  assert (json = "[{\"type\":\"Error\"}]")

(* ---------- util/which.test.ts (unix) ---------- *)

let () =
  assert (Which_util.which "opencode-missing-command-for-test" = None);
  let dir = tmpdir () in
  let a = Filename.concat dir "a" in
  let b = Filename.concat dir "b" in
  Unix.mkdir a 0o755;
  Unix.mkdir b 0o755;
  let cmd directory name exec =
    let file = Filename.concat directory name in
    write file "#!/bin/sh\n";
    Unix.chmod file (if exec then 0o755 else 0o644);
    file
  in
  let first = cmd a "dupe" true in
  ignore (cmd b "dupe" true);
  assert (
    Which_util.which ~env:[ ("PATH", a ^ ":" ^ b) ] "dupe" = Some first);
  ignore (cmd b "noexec" false);
  assert (Which_util.which ~env:[ ("PATH", b) ] "noexec" = None);
  (* bin directory appended after PATH (which.ts) *)
  assert (
    Which_util.which ~env:[ ("PATH", b) ] ~bin:a "dupe"
    = Some (Filename.concat b "dupe"));
  assert (
    Which_util.which ~env:[ ("PATH", "") ] ~bin:a "dupe" = Some first)

(* ---------- config/image.test.ts: limits merge ---------- *)

let () =
  (* local image limits replace Console's media settings: partial
     configure merges field by field over defaults *)
  let limits =
    Image_resize.configure Image_resize.default_limits
      ~auto_resize:false ~max_height:900 ~max_base64_bytes:1 ()
  in
  assert (limits.max_width = 2_000);
  assert (limits.max_height = 900);
  assert (limits.max_base64_bytes = 1);
  (* documents merge in order, later fields win *)
  let merged =
    Image_resize.configure Image_resize.default_limits ~auto_resize:false
      ~max_width:1_200 ()
    |> fun limits ->
    Image_resize.configure limits ~max_height:900 ~max_base64_bytes:1 ()
  in
  assert (merged.max_width = 1_200);
  assert (merged.max_height = 900);
  assert (merged.max_base64_bytes = 1);
  let reloaded =
    Image_resize.configure Image_resize.default_limits ~auto_resize:false
      ~max_width:700 ~max_base64_bytes:1 ()
  in
  assert (reloaded.max_width = 700 && reloaded.max_height = 2_000)

let () = print_endline "test_ut_core4 ok"
