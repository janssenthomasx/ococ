(* Differential oracle for the repository crate. The runner
   compiles the verbatim lib/repository.ml with this file and
   runs it under four OPENCODE_REPO_CLONE_GITHUB_BASE_URL
   settings (unset, empty, base, base with trailing slash).
   Output: env-dependent groups, then a FIXED marker, then
   env-independent groups. repository_harness.sla prints the
   same lines for the four explicit github_base values. *)

(* Length-prefixed canonical form, matching the harness:
   "<len>:<raw bytes>" (injective, self-delimiting). *)
let esc s = string_of_int (String.length s) ^ ":" ^ s

let ref_canon (r : Repository.reference) =
  Printf.sprintf "host=%s path=%s segs=[%s] repo=%s remote=%s label=%s proto=%s"
    (esc r.host) (esc r.path)
    (String.concat "," (List.map esc r.segments))
    (esc r.repo) (esc r.remote) (esc r.label)
    (match r.protocol with None -> "-" | Some p -> esc p)

let parse_inputs =
  [
    "";
    "   ";
    "owner/repo";
    "owner/repo.git";
    "owner";
    "a/b/c";
    "github:owner/repo";
    "github:owner";
    "github:owner/repo/extra";
    "github:own er/repo";
    "git+https://github.com/o/r.git";
    "https://github.com/o/r#frag";
    "https://github.com/o/r/";
    "https://github.com/o/r.git.git";
    "https://example.com/a/b/c";
    "http://user@example.com:8080/a/b";
    "ssh://git@example.com/a/b.git";
    "git@example.com:a/b.git";
    "example.com:a/b";
    "user@host.xz:path/to/repo.git";
    "localhost:8080/a/b";
    "example.com/a/b";
    "localhost/a/b";
    "a.b/c";
    "example.com/a";
    "example.com";
    "-example.com/a/b";
    "example.com/../etc";
    "example.com/a b/c";
    "example.com/a%20b/c";
    "https://example.com/a%20b/c";
    "https://EXAMPLE.COM/O/R";
    "https://github.com/O/R.git";
    "https://github.com/o";
    "https://github.com/";
    "https://github.com";
    "ftp://example.com/a/b";
    "file:///a/b/c";
    "file://host/a/b";
    "file:a/b";
    "file:/a/b%20c";
    "file:///";
    "file://host";
    "C:\\repos\\x";
    "a:b";
    "a:";
    ":a/b";
    "user@:a/b";
    "https://user:pass@example.com/a/b";
    "https://example.com/a/b?x=1";
    "git+ssh://git@example.com/a/b";
    "  https://github.com/o/r  ";
    "https://github.com/o/r.git/";
    "github:o/r.git";
    "GITHUB:o/r";
    "https://github.com/o/r%2Fs";
    "https://exa%6dple.com/a/b";
    "ssh://git@github.com/o/r.git";
    "git@github.com:o/r.git";
    "example.com:8080/a/b";
    "a::b/o/r";
    "https://github.com/o/r//";
    "git+owner/repo";
    "owner/repo#branch";
    "https://example.com/a/.git";
    "https://example.com//a//b//";
    "example.com//a//b";
  ]

let remote_inputs =
  [ "owner/repo"; "file:///a/b"; ""; "https://example.com/a/b"; "nosuch"; "file:a" ]

let build_remote_cases =
  [
    ("EXAMPLE.com", [ "a.git"; "b" ], None, None);
    ("github.com", [ "o" ], None, None);
    ("-x", [ "a" ], None, None);
    ("", [ "a" ], None, None);
    ("h", [], None, None);
    ("h", [ ".." ], None, None);
    ("h", [ ".git" ], None, None);
    ("github.com", [ "o"; "r" ], Some "custom", Some "ssh:");
    ("a::b", [ "o"; "r" ], None, None);
    ("localhost:8080", [ "a" ], None, None);
  ]

let () =
  List.iter
    (fun input ->
      match Repository.parse input with
      | None -> Printf.printf "P %s -> none\n" (esc input)
      | Some r -> Printf.printf "P %s -> %s\n" (esc input) (ref_canon r))
    parse_inputs;
  List.iter
    (fun input ->
      match Repository.parse_remote input with
      | r -> Printf.printf "R %s -> ok %s\n" (esc input) (ref_canon r)
      | exception Repository.Invalid_reference (i, m) ->
          Printf.printf "R %s -> Invalid_reference %s %s\n" (esc input) (esc i)
            (esc m)
      | exception Repository.Unsupported_local (i, m) ->
          Printf.printf "R %s -> Unsupported_local %s %s\n" (esc input) (esc i)
            (esc m))
    remote_inputs;
  List.iter
    (fun (host, segments, remote, protocol) ->
      match Repository.build_remote ~host ~segments ?remote ?protocol () with
      | None ->
          Printf.printf "BR %s [%s] -> none\n" (esc host)
            (String.concat "," (List.map esc segments))
      | Some r ->
          Printf.printf "BR %s [%s] -> %s\n" (esc host)
            (String.concat "," (List.map esc segments))
            (ref_canon r))
    build_remote_cases;
  print_endline "FIXED";
  let branches =
    [
      "main"; "feat/x"; "feat..x"; "-x"; ""; "a b"; "a~b"; "a_b-c.d/e"; "a:b";
      "\xc3\xa9"; ".."; "a.."; ".a"; "a//b"; "a\\b";
    ]
  in
  List.iter
    (fun branch ->
      match Repository.validate_branch branch with
      | () -> Printf.printf "B %s -> ok\n" (esc branch)
      | exception Repository.Invalid_branch (b, m) ->
          Printf.printf "B %s -> Invalid_branch %s %s\n" (esc branch) (esc b)
            (esc m))
    branches;
  let encodes =
    [ "abcXYZ019-_.!~*'()"; "a b"; "a/b"; "100%"; "\xc3\xa9"; "+"; "?"; "#"; "@"; ":"; "" ]
  in
  List.iter
    (fun s ->
      Printf.printf "E %s -> %s\n" (esc s)
        (esc (Repository.encode_uri_component s)))
    encodes;
  let decodes = [ "%41"; "%4"; "%zz"; "%2f"; "%2F"; "a%"; "%%41"; "%u1234"; ""; "%41%42"; "%c3%a9" ] in
  List.iter
    (fun s ->
      Printf.printf "D %s -> %s\n" (esc s) (esc (Repository.percent_decode s)))
    decodes;
  let file_cases =
    [
      ("/a/b", "r"); ("/a/b%20c", "r"); ("C:\\x\\y", "r"); ("/", "r");
      ("/a/b:", "r"); ("/a/b.git", "r"); ("a", "r"); ("", "r");
    ]
  in
  List.iter
    (fun (url_path, remote) ->
      match Repository.build_file ~url_path ~remote with
      | None -> Printf.printf "F %s -> none\n" (esc url_path)
      | Some r -> Printf.printf "F %s -> %s\n" (esc url_path) (ref_canon r))
    file_cases;
  let cache_refs =
    [ "https://example.com/a/b"; "a::b/o/r"; "file:///x/y"; "owner/repo" ]
  in
  let roots = [ ""; "/"; "root"; "root/"; "/var/cache" ] in
  let branch_opts = [ None; Some ""; Some "feat/x"; Some "a b+c" ] in
  List.iter
    (fun ref_input ->
      match Repository.parse ref_input with
      | None -> Printf.printf "C %s -> noparse\n" (esc ref_input)
      | Some r ->
          List.iter
            (fun root ->
              List.iter
                (fun branch ->
                  Printf.printf "C %s %s %s -> %s\n" (esc ref_input) (esc root)
                    (match branch with None -> "-" | Some b -> esc b)
                    (esc (Repository.cache_path root r ?branch ())))
                branch_opts)
            roots;
          Printf.printf "I %s -> %s file=%b remote=%b\n" (esc ref_input)
            (esc (Repository.cache_identity r))
            (Repository.is_file r) (Repository.is_remote r))
    cache_refs;
  let same_pairs =
    [
      ("owner/repo", "https://github.com/owner/repo.git");
      ("owner/repo", "owner/other");
      ("example.com/a/b", "https://example.com/a/b");
      ("file:///a/b", "file:///a/b");
    ]
  in
  List.iter
    (fun (a, b) ->
      match (Repository.parse a, Repository.parse b) with
      | Some ra, Some rb ->
          Printf.printf "S %s %s -> %b\n" (esc a) (esc b) (Repository.same ra rb)
      | _ -> Printf.printf "S %s %s -> noparse\n" (esc a) (esc b))
    same_pairs;
  let helper_inputs = [ "  a b  "; "\tx\n"; ""; "a"; "a/b/"; "/a//b/" ] in
  List.iter
    (fun s ->
      Printf.printf "H %s trim=%s parts=[%s] safe_seg=%b safe_host=%b host_like=%b norm=%s\n"
        (esc s)
        (esc (Repository.trim s))
        (String.concat "," (List.map esc (Repository.parts s)))
        (Repository.safe_segment s) (Repository.safe_host s)
        (Repository.host_like s)
        (esc (Repository.normalize_input s)))
    helper_inputs
