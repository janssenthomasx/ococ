(* Differential oracle for the reference crate: prints
   canonical lines from the OCaml originals
   (lib/reference.ml + lib/repository.ml + lib/json.ml) with
   the real Plugin_transform.State module extracted verbatim
   (lib/plugin_transform.ml lines 573-806). *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let opt_esc = function Some s -> esc s | None -> "-"
let line s = print_string (s ^ "\n")

let ref_canon (r : Repository.reference) =
  Printf.sprintf "%s|%s|%s|%s|%s|%s|%s" (esc r.host) (esc r.path)
    (String.concat "," (List.map esc r.segments))
    (esc r.repo) (esc r.remote) (esc r.label) (opt_esc r.protocol)

let parse_inputs =
  [
    "owner/repo";
    "owner/repo.git";
    " github:owner/repo ";
    "github:owner";
    "github:a/b/c";
    "github:ow ner/repo";
    "git@github.com:owner/repo.git";
    "git@gitlab.example.com:group/sub/repo";
    "host:path";
    "localhost:repo";
    "a:b";
    "https://github.com/owner/repo.git";
    "https://github.com/owner/repo/";
    "https://user@Example.COM/Owner/Repo";
    "https://example.com/a/b/c";
    "https://example.com/a%20b/c";
    "https://example.com/%2e%2e/x";
    "https://example.com/a/../b";
    "https://example.com:8080/a/b";
    "file:///tmp/repo";
    "file://host/path/repo.git";
    "file:relative/path";
    "file:///C:/repos/x";
    "git+https://github.com/o/r.git#branch";
    "o/r#frag";
    "";
    "   ";
    "single";
    "a/b/c";
    "example.com/a/b";
    "localhost/a/b";
    "-bad.com/a/b";
    "exa mple.com/a/b";
    "a//b";
    "o/r/";
    "o/.git";
    "o/..";
    "o/.";
    "git@github.com:o/r.git/";
    "ssh://git@github.com/o/r.git";
    "https://github.com/o/r.git?x=1";
    "https://a:/x/y";
    "o/r.git.git";
    "UPPER/Repo";
    "git@github.com:o/r";
    "https://github.com/o";
    "https://github.com/";
    "ftp://h/o/r";
    "file://";
    "file:///";
  ]

let branch_inputs =
  [
    "main";
    "feat/x-1.2_y";
    "";
    "-x";
    "a..b";
    "a b";
    "a:b";
    "a\\b";
    ".hidden";
    "a.";
    "..";
    "a/b..c";
    "release-1.0";
    "a/b/c";
  ]

let local path description hidden : Reference.source =
  Reference.Local { path; description; hidden }

let git repository branch description hidden : Reference.source =
  Reference.Git { repository; branch; description; hidden }

let info_canon (i : Reference.info) =
  Printf.sprintf "%s|%s|%s|%s|%s" (esc i.name) (esc i.path)
    (opt_esc i.description)
    (match i.hidden with Some b -> if b then "1" else "0" | None -> "-")
    (esc (Json.to_string (Reference.source_to_json i.source)))

let infos_canon infos = String.concat ";" (List.map info_canon infos)

let () =
  Unix.putenv "OPENCODE_REPO_CLONE_GITHUB_BASE_URL" "";
  List.iteri
    (fun i input ->
      let out =
        match Repository.parse input with
        | Some r -> ref_canon r
        | None -> "NONE"
      in
      line (Printf.sprintf "parse %d %s" i out);
      let pout =
        match Repository.parse_remote input with
        | r -> "OK " ^ ref_canon r
        | exception Repository.Invalid_reference (inp, msg) ->
            Printf.sprintf "ERR0 %s %s" (esc inp) (esc msg)
        | exception Repository.Unsupported_local (inp, msg) ->
            Printf.sprintf "ERR1 %s %s" (esc inp) (esc msg)
      in
      line (Printf.sprintf "premote %d %s" i pout))
    parse_inputs;
  List.iteri
    (fun i b ->
      let out =
        match Repository.validate_branch b with
        | () -> "OK"
        | exception Repository.Invalid_branch (inp, msg) ->
            Printf.sprintf "ERR2 %s %s" (esc inp) (esc msg)
      in
      line (Printf.sprintf "branch %d %s" i out))
    branch_inputs;
  (* github base env variants *)
  Unix.putenv "OPENCODE_REPO_CLONE_GITHUB_BASE_URL" "https://mirror.example/gh";
  line
    ("gbase1 "
    ^ match Repository.parse "o/r" with
      | Some r -> ref_canon r
      | None -> "NONE");
  Unix.putenv "OPENCODE_REPO_CLONE_GITHUB_BASE_URL" "https://mirror.example/gh/";
  line
    ("gbase2 "
    ^ match Repository.parse "https://github.com/o/r" with
      | Some r -> ref_canon r
      | None -> "NONE");
  Unix.putenv "OPENCODE_REPO_CLONE_GITHUB_BASE_URL" "";
  line
    ("gbase3 "
    ^ match Repository.parse "o/r" with
      | Some r -> ref_canon r
      | None -> "NONE");
  (* cache_path *)
  let cache_cases =
    [
      ("/cache", "o/r", None);
      ("/cache/", "o/r", Some "main");
      ("", "example.com/a/b", Some "feat/x");
      ("/c", "https://example.com:8080/a/b", Some "");
      ("/c", "file:///tmp/repo", None);
      ("/c", "https://a:/x/y", Some "b");
      ("/c", "git@gitlab.example.com:g/s/r", Some "rel-1.0");
    ]
  in
  List.iteri
    (fun i (root, input, branch) ->
      let out =
        match Repository.parse input with
        | Some r -> esc (Repository.cache_path root r ?branch ())
        | None -> "NONE"
      in
      line (Printf.sprintf "cache %d %s" i out))
    cache_cases;
  (* list_of / json *)
  let sources =
    [
      ("a", local "/tmp/a" (Some "first") None);
      ("g", git "owner/repo" (Some "main") (Some "gh") (Some true));
      ("bad", git "not a repo" None None None);
      ("f", git "file:///tmp/x" None None None);
      ("bb", git "o/r" (Some "bad branch") None None);
      ("g2", git "git@gitlab.example.com:g/s/r" None None (Some false));
      ("e", local "" None (Some false));
    ]
  in
  let infos = Reference.list_of "/repos" sources in
  line ("listof " ^ infos_canon infos);
  line ("infosjson " ^ esc (Json.to_string (Reference.infos_to_json infos)));
  List.iteri
    (fun i (_, s) ->
      line
        (Printf.sprintf "srcjson %d %s" i
           (esc (Json.to_string (Reference.source_to_json s)))))
    sources;
  (* service scenario *)
  let ensure_log = ref [] in
  let publish_count = ref 0 in
  let schedule_count = ref 0 in
  let cancel_count = ref 0 in
  let timer_cb = ref None in
  let service =
    Reference.make_service ~repos:"/repos"
      ~ensure:(fun (input : Reference.ensure_input) ->
        ensure_log :=
          Printf.sprintf "%s/%s|%s|%s" input.reference.host
            input.reference.path
            (match input.branch with Some b -> b | None -> "-")
            input.refresh
          :: !ensure_log)
      ~publish:(fun () -> incr publish_count)
      ~schedule:(fun interval cb ->
        incr schedule_count;
        timer_cb := Some (interval, cb);
        fun () ->
          incr cancel_count;
          timer_cb := None)
  in
  let snap label =
    let infos = Reference.list service in
    line
      (Printf.sprintf
         "%s infos=[%s] ensure=[%s] pub=%d sched=%d cancel=%d polling=%s"
         label (infos_canon infos)
         (String.concat ";" (List.rev !ensure_log))
         !publish_count !schedule_count !cancel_count
         (match !timer_cb with Some _ -> "1" | None -> "0"))
  in
  let fire () =
    match !timer_cb with
    | Some (_, cb) ->
        timer_cb := None;
        cb ()
    | None -> ()
  in
  let editor_of = function
    | `Add (name, source) -> fun (e : Reference.editor) -> e.add name source
    | `Remove name -> fun (e : Reference.editor) -> e.remove name
  in
  let apply ops (e : Reference.editor) =
    List.iter (fun op -> editor_of op e) ops
  in
  snap "s0";
  let t1 =
    Reference.transform_scoped service
      (apply
         [
           `Add ("a", local "/tmp/a" None None);
           `Add ("g", git "owner/repo" (Some "main") None None);
         ])
  in
  snap "s1";
  let t2 =
    Reference.transform_scoped service
      (apply
         [
           `Add ("g2", git "git@github.com:o2/r2" None None None);
           `Add ("a", local "/tmp/a2" (Some "moved") None);
         ])
  in
  snap "s2";
  fire ();
  snap "s3";
  Reference.reload service;
  snap "s4";
  let t3 =
    Reference.transform_scoped service (apply [ `Remove "g"; `Remove "g2" ])
  in
  snap "s5";
  fire ();
  snap "s6";
  t3 ();
  snap "s7";
  t1 ();
  snap "s8";
  let _t4 =
    Reference.transform_scoped service
      (apply [ `Add ("bad", git "file:///tmp/x" None None None) ])
  in
  snap "s9";
  let _t5 =
    Reference.transform_scoped service (apply [ `Remove "g2" ])
  in
  snap "s10";
  ignore t2
