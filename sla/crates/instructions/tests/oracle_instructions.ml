(* Differential oracle for instructions: compiles the real
   lib/instructions.ml (oracle_src/instructions.ml, verbatim)
   with verbatim dependency extracts and dumps results over
   a fixed filesystem fixture; the SLA harness mirrors it
   case for case with the host table for the same tree. *)

open Instructions

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)
let raw label value = Printf.printf "%s=%s\n" label value
let bool b = if b then "1" else "0"
let opt = function None -> "-" | Some s -> esc s
let strs items = String.concat "," (List.map esc items)
let files_text (files : file list) =
  String.concat ";"
    (List.map (fun (f : file) -> esc f.path ^ ":" ^ esc f.content) files)

let outcome_text = function
  | Found f -> "found:" ^ esc f.path ^ ":" ^ esc f.content
  | Missing -> "missing"
  | Unavailable -> "unavailable"

let discovered_text (d : discovered) =
  files_text d.files ^ "|unavailable=" ^ bool d.unavailable

let skill_text (s : skill) =
  String.concat "|"
    [ esc s.id; esc s.name; opt s.description;
      (match s.autoinvoke with
       | None -> "-"
       | Some b -> bool b);
      esc s.path; esc s.content;
      String.concat ","
        (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) s.files);
      opt s.origin_server ]

let skills_text skills = String.concat ";" (List.map skill_text skills)

let yaml_text value =
  let kind =
    match value with
    | YString _ -> "str"
    | YBool _ -> "bool"
    | YNumber f ->
        if f <> f then "number:nan"
        else Printf.sprintf "number:%016Lx" (Int64.bits_of_float f)
    | YNull -> "null"
    | YList _ -> "list"
    | YMap _ -> "map"
    | YOther -> "other"
    | YInvalid -> "invalid"
  in
  kind ^ ":" ^ esc (Json.to_string (yaml_to_json value))

(* ---------- filesystem fixture ---------- *)

let root = "/tmp/ae4-instructions-oracle"
let r path = root ^ path

let mkdir_p path =
  let parts = String.split_on_char '/' path in
  let _ =
    List.fold_left
      (fun acc part ->
        let next = if acc = "" then "/" ^ part else acc ^ "/" ^ part in
        (try Unix.mkdir next 0o755 with Unix.Unix_error _ -> ());
        next)
      "" (List.filter (fun p -> p <> "") parts)
  in
  ()

let write_file path content =
  mkdir_p (Filename.dirname path);
  let channel = open_out_bin path in
  output_string channel content;
  close_out channel

let setup () =
  ignore (Sys.command ("rm -rf " ^ root));
  mkdir_p root;
  write_file (r "/home/.claude/CLAUDE.md") "global claude";
  write_file (r "/config/AGENTS.md") "global agents";
  write_file (r "/proj/AGENTS.md") "proj agents";
  write_file (r "/proj/sub/CLAUDE.md") "sub claude";
  write_file (r "/proj/sub/deep/file.txt") "deep file";
  write_file (r "/only-claude/CLAUDE.md") "only claude";
  mkdir_p (r "/empty");
  write_file (r "/big/AGENTS.md") (String.make (512 * 1024 + 1) 'x');
  write_file (r "/glob/a.md") "a";
  write_file (r "/glob/b.txt") "b";
  write_file (r "/glob/sub/c.md") "c";
  write_file (r "/glob/sub/deep/d.md") "d";
  write_file (r "/glob/.hidden/e.md") "e";
  write_file (r "/glob/node_modules/f.md") "f";
  (* deep chain for scan depth *)
  let deep = ref (r "/deep") in
  for i = 1 to 35 do
    deep := !deep ^ "/d" ^ string_of_int i;
    mkdir_p !deep
  done;
  write_file (!deep ^ "/x.md") "deep x";
  write_file (r "/deep/d1/d2/shallow.md") "shallow";
  (* skills tree *)
  write_file (r "/skills/alpha/SKILL.md")
    "---\nname: Alpha Skill\ndescription: Does alpha things\n---\nAlpha body\n";
  write_file (r "/skills/alpha/scripts/run.sh") "echo alpha";
  write_file (r "/skills/alpha/notes.md") "notes";
  write_file (r "/skills/alpha/node_modules/dep.js") "dep";
  write_file (r "/skills/beta.md")
    "---\ndescription: Beta loose\n---\nBeta body";
  write_file (r "/skills/gamma/SKILL.md")
    "---\nname: gamma\ndescription: Gamma skill\nmetadata:\n  opencode/autoinvoke: false\n---\nGamma body";
  write_file (r "/skills/bad/SKILL.md") "---\nname: [unclosed\n---\nBad";
  write_file (r "/skills/.hidden/SKILL.md")
    "---\ndescription: Hidden\n---\nHidden body";
  write_file (r "/skills/node_modules/x/SKILL.md")
    "---\ndescription: NM\n---\nNM body";
  write_file (r "/skills/plain/SKILL.md") "No frontmatter body";
  (* depth chains: SKILL.md at depth 6 found, depth 7 not *)
  write_file (r "/skills/c1/c2/c3/c4/c5/c6/SKILL.md")
    "---\ndescription: Chain6\n---\nChain6 body";
  write_file (r "/skills/e1/e2/e3/e4/e5/e6/e7/SKILL.md")
    "---\ndescription: Chain7\n---\nChain7 body";
  write_file (r "/pulled/one/SKILL.md")
    "---\ndescription: Pulled one\n---\nPulled body";
  Unix.symlink (r "/proj") (r "/linkdir");
  Unix.symlink (r "/proj/AGENTS.md") (r "/linkfile");
  Unix.symlink (r "/nonexistent-target") (r "/dangling");
  Unix.symlink (r "/glob") (r "/glob/loop");
  Unix.symlink (r "/skills/alpha") (r "/skills/alphalink");
  ignore (Sys.command ("mkfifo " ^ r "/fifo"));
  Sys.chdir root

let long_name = String.make 300 'a'

let () =
  setup ();
  (* constants *)
  raw "max_bytes" (string_of_int max_bytes);
  line "removed_text" removed_text;
  line "guidance_removed_text" guidance_removed_text;
  line "tool_name" tool_name;
  line "tool_id" tool_id;
  raw "tool_codemode" (bool tool_codemode);
  line "tool_description" tool_description;
  line "tool_input_description" tool_input_description;
  raw "ignored" (strs ignored_directories);
  raw "filenames_claude" (strs (filenames ~claude:true));
  raw "filenames_plain" (strs (filenames ~claude:false));
  raw "default_options"
    (bool default_options.project ^ bool default_options.global
     ^ bool default_options.claude);

  (* paths *)
  raw "contains_same" (bool (contains_directory "/a/b" "/a/b"));
  raw "contains_child" (bool (contains_directory "/a/b" "/a/b/c"));
  raw "contains_prefix" (bool (contains_directory "/a/b" "/a/bc"));
  raw "contains_parent" (bool (contains_directory "/a/b/c" "/a/b"));
  raw "contains_root" (bool (contains_directory "/" "/a"));
  raw "contains_dots" (bool (contains_directory "/a/./b" "/a/b/c/"));
  raw "ancestors_stop"
    (strs (ancestors ~start:(r "/proj/sub/deep") ~stop:(Some (r "/proj"))));
  raw "ancestors_none" (strs (ancestors ~start:"/a/b" ~stop:None));
  raw "ancestors_root" (strs (ancestors ~start:"/" ~stop:None));
  raw "ancestors_relative"
    (strs (ancestors ~start:"proj/sub" ~stop:(Some root)));

  (* read_file *)
  raw "read_found" (outcome_text (read_file (r "/proj/AGENTS.md")));
  raw "read_display"
    (outcome_text (read_file ~display_path:(Some "DISPLAY")
                     (r "/proj/AGENTS.md")));
  raw "read_missing" (outcome_text (read_file (r "/proj/NOPE.md")));
  raw "read_dir" (outcome_text (read_file (r "/proj")));
  raw "read_fifo" (outcome_text (read_file (r "/fifo")));
  raw "read_big" (outcome_text (read_file (r "/big/AGENTS.md")));
  raw "read_dangling" (outcome_text (read_file (r "/dangling")));
  raw "read_linkfile" (outcome_text (read_file (r "/linkfile")));
  raw "read_unavailable"
    (outcome_text (read_file (r ("/" ^ long_name))));
  raw "read_through_file"
    (outcome_text (read_file (r "/proj/AGENTS.md/inner")));

  (* discovery *)
  raw "discover_claude"
    (discovered_text
       (discover_up ~start:(r "/proj/sub/deep") ~stop:(Some root)
          ~names:(filenames ~claude:true) ()));
  raw "discover_plain"
    (discovered_text
       (discover_up ~start:(r "/proj/sub/deep") ~stop:(Some root)
          ~names:(filenames ~claude:false) ()));
  raw "discover_exclude"
    (discovered_text
       (discover_up ~start:(r "/proj/sub") ~stop:(Some root)
          ~names:(filenames ~claude:true)
          ~exclude:[ r "/proj/sub/CLAUDE.md" ] ()));
  raw "discover_unavailable"
    (discovered_text
       (discover_up ~start:root ~stop:(Some root) ~names:[ long_name ] ()));
  raw "global_files_claude"
    (strs (global_files ~config_dir:(r "/config") ~home:(r "/home")
             ~claude:true));
  raw "global_files_plain"
    (strs (global_files ~config_dir:(r "/config") ~home:(r "/home")
             ~claude:false));
  raw "global_source"
    (discovered_text
       (global_source ~config_dir:(r "/config") ~home:(r "/home")
          ~claude:true));
  raw "global_source_fallback"
    (discovered_text
       (global_source ~config_dir:(r "/empty") ~home:(r "/home")
          ~claude:true));
  raw "global_source_missing"
    (discovered_text
       (global_source ~config_dir:(r "/empty") ~home:(r "/empty")
          ~claude:true));
  raw "global_source_unavailable"
    (discovered_text
       (global_source ~config_dir:(r ("/" ^ long_name)) ~home:(r "/home")
          ~claude:false));

  (* discover_after_read *)
  let after ?(is_directory = false) ?(external_ = false)
      ?(already = []) target =
    files_text
      (discover_after_read ~cwd:(r "/proj") ~location:(r "/proj") ~target
         ~is_directory ~external_ ~names:(filenames ~claude:true)
         ~already_injected:already)
  in
  raw "after_deep" (after (r "/proj/sub/deep/file.txt"));
  raw "after_external" (after ~external_:true (r "/proj/sub/deep/file.txt"));
  raw "after_dir" (after ~is_directory:true (r "/proj/sub/deep"));
  raw "after_agents_itself" (after (r "/proj/AGENTS.md"));
  raw "after_claude_itself" (after (r "/proj/sub/CLAUDE.md"));
  raw "after_already"
    (after ~already:[ r "/proj/sub/CLAUDE.md" ] (r "/proj/sub/deep/file.txt"));
  raw "after_outside" (after (r "/only-claude/CLAUDE.md"));
  raw "after_no_names"
    (files_text
       (discover_after_read ~cwd:(r "/proj") ~location:(r "/proj")
          ~target:(r "/proj/sub/deep/file.txt") ~is_directory:false
          ~external_:false ~names:[] ~already_injected:[]));

  (* render / render_update *)
  let f1 = { path = "/a/AGENTS.md"; content = "one\ntwo\nthree\n" } in
  let f2 = { path = "/b/AGENTS.md"; content = "bee" } in
  line "render" (render [ f1; f2 ]);
  line "render_empty" (render []);
  raw "update_none" (opt (render_update [ f1; f2 ] [ f1; f2 ]));
  raw "update_removed" (opt (render_update [ f1; f2 ] [ f1 ]));
  raw "update_added" (opt (render_update [ f1 ] [ f1; f2 ]));
  raw "update_changed_diff"
    (opt (render_update [ f1 ]
            [ { f1 with content = "one\nTWO\nthree\n" } ]));
  raw "update_changed_replace"
    (opt (render_update [ { path = "/x"; content = "a" } ]
            [ { path = "/x"; content = "completely different text here" } ]));
  raw "update_mixed"
    (opt (render_update [ f1; f2 ]
            [ { f1 with content = "one\ntwo\nTHREE\n" };
              { path = "/c"; content = "see" } ]));

  (* url / glob *)
  List.iter
    (fun s -> raw ("is_url:" ^ esc s) (bool (is_url s)))
    [ "http://x"; "https://x/y"; "HTTP://x"; " http://x ";
      "http:x"; "http:"; "ftp://x"; "://x"; "example.com";
      "https://"; "httpa://x"; "" ];
  List.iter
    (fun s -> raw ("has_glob:" ^ esc s) (bool (has_glob s)))
    [ "*.md"; "a?b"; "[abc]"; "plain"; "" ];
  List.iter
    (fun (p, t) ->
      raw ("segment:" ^ esc p ^ ":" ^ esc t) (bool (segment_match p t)))
    [ ("*.md", "a.md"); ("*.md", "a.txt"); ("a?c", "abc");
      ("a?c", "ac"); ("*", ""); ("*", "anything");
      ("a*c*e", "abcde"); ("a*c*e", "ae"); ("[a]", "[a]");
      ("[a]", "a"); ("", ""); ("", "x"); ("**", "x/y") ];
  List.iter
    (fun (p, t) ->
      raw ("pathmatch:" ^ esc p ^ ":" ^ esc t)
        (bool (path_match (split_path p) (split_path t))))
    [ ("**/*.md", "a.md"); ("**/*.md", "x/y/a.md");
      ("*.md", "x/a.md"); ("a/**/c", "a/c"); ("a/**/c", "a/b/c");
      ("a/**", "a"); ("**", "a/b"); ("a/*/c", "a/b/c") ];
  raw "split_path" (strs (split_path "/a//b/./c/"));
  raw "split_path_empty" (strs (split_path ""));

  (* scan_pattern *)
  raw "scan_literal" (strs (scan_pattern (r "/glob") "a.md"));
  raw "scan_literal_missing" (strs (scan_pattern (r "/glob") "nope.md"));
  raw "scan_literal_dir" (strs (scan_pattern (r "/glob") "sub"));
  raw "scan_star" (strs (scan_pattern (r "/glob") "*.md"));
  raw "scan_globstar" (strs (scan_pattern (r "/glob") "**/*.md"));
  raw "scan_sub_globstar" (strs (scan_pattern (r "/glob") "sub/**"));
  raw "scan_question" (strs (scan_pattern (r "/glob") "?.md"));
  raw "scan_bracket" (strs (scan_pattern (r "/glob") "[a].md"));
  raw "scan_prefix_glob" (strs (scan_pattern (r "/glob") "sub/*.md"));
  raw "scan_missing_root" (strs (scan_pattern (r "/nope") "*.md"));
  raw "scan_deep" (strs (scan_pattern (r "/deep") "**/x.md"));
  raw "scan_deep_shallow" (strs (scan_pattern (r "/deep") "**/shallow.md"));

  (* match_configured *)
  let mc ?(project = true) ?(global_enabled = true) source =
    strs
      (match_configured ~home:(r "/home") ~start:(r "/proj/sub")
         ~root:(r "/proj") ~project ~global_enabled
         ~config_dir:(r "/config") source)
  in
  raw "mc_tilde" (mc "~/../config/AGENTS.md");
  raw "mc_absolute" (mc (r "/glob/*.md"));
  raw "mc_absolute_globdir" (mc (r "/g*/a.md"));
  raw "mc_relative_project" (mc "AGENTS.md");
  raw "mc_relative_glob" (mc "*.md");
  raw "mc_no_project_global" (mc ~project:false "AGENTS.md");
  raw "mc_no_project_no_global"
    (mc ~project:false ~global_enabled:false "AGENTS.md");

  (* load *)
  let paths : Global_paths.t =
    { home = r "/home"; data = ""; cache = ""; config = r "/config";
      state = ""; tmp = ""; bin = ""; log = ""; repos = ""; db = "" }
  in
  let load_text result =
    match result with
    | Ok files -> "ok:" ^ files_text files
    | Error `Unavailable -> "error:unavailable"
  in
  let fetch_log = ref [] in
  let fetch_remote source =
    fetch_log := ("fetch:" ^ source) :: !fetch_log;
    if source = "https://example.com/AGENTS.md" then Some "remote body"
    else None
  in
  raw "load_default"
    (load_text (load ~paths ~start:(r "/proj/sub") ~root:(r "/proj") ()));
  raw "load_no_project"
    (load_text
       (load ~options:{ default_options with project = false } ~paths
          ~start:(r "/proj/sub") ~root:(r "/proj") ()));
  raw "load_no_global"
    (load_text
       (load ~options:{ default_options with global = false } ~paths
          ~start:(r "/proj/sub") ~root:(r "/proj") ()));
  raw "load_no_claude"
    (load_text
       (load ~options:{ default_options with claude = false } ~paths
          ~start:(r "/only-claude") ~root:(r "/only-claude") ()));
  raw "load_outside_root"
    (load_text (load ~paths ~start:(r "/only-claude") ~root:(r "/proj") ()));
  raw "load_configured"
    (load_text
       (load ~configured:[ "AGENTS.md"; "https://example.com/AGENTS.md";
                           "https://missing.example/x"; "AGENTS.md";
                           r "/glob/*.md" ]
          ~fetch_remote ~paths ~start:(r "/proj/sub") ~root:(r "/proj")
          ()));
  raw "load_fetch_log" (strs (List.rev !fetch_log));
  raw "load_configured_dup_path"
    (load_text
       (load ~configured:[ r "/proj/AGENTS.md" ] ~paths
          ~start:(r "/proj/sub") ~root:(r "/proj") ()));
  raw "load_unavailable"
    (load_text
       (load ~configured:[ long_name ] ~paths ~start:(r "/proj/sub")
          ~root:(r "/proj") ()));

  (* origin versions / instructions_text *)
  raw "origin_missing" (opt (origin_version_of "nope"));
  register_origin_version "skill-a" "1.0";
  raw "origin_v1" (opt (origin_version_of "skill-a"));
  register_origin_version "skill-a" "2.0";
  raw "origin_v2" (opt (origin_version_of "skill-a"));
  let base_skill : skill =
    { id = "s1"; name = "S One"; description = Some "desc";
      autoinvoke = None; path = "/skills/s1/SKILL.md";
      content = "body text"; files = []; origin_server = None }
  in
  line "instructions_text_local" (instructions_text base_skill);
  line "instructions_text_mcp"
    (instructions_text { base_skill with origin_server = Some "srv" });

  (* sources / safe paths / addresses *)
  raw "source_key_dir" (esc (source_key (Directory_source "/a")));
  raw "source_key_url" (esc (source_key (Url_source "https://x")));
  raw "source_key_embedded" (esc (source_key (Embedded_source base_skill)));
  List.iter
    (fun s -> raw ("safe_segment:" ^ esc s) (bool (is_safe_segment s)))
    [ "abc"; ""; "."; ".."; "a/b"; "a\\b"; "a\000b"; ".hidden" ];
  List.iter
    (fun s -> raw ("decode_uri:" ^ esc s) (opt (decode_uri_component s)))
    [ "abc"; "a%20b"; "%2F"; "%zz"; "%2"; "%"; "100%25" ];
  List.iter
    (fun s -> raw ("url_scheme:" ^ esc s) (bool (has_url_scheme s)))
    [ "http://x"; "a:b"; "1a:b"; "a+b-c.d:e"; "no-colon"; ":x";
      "a b:c" ];
  List.iter
    (fun s -> raw ("win32_abs:" ^ esc s) (bool (is_win32_absolute s)))
    [ "C:/x"; "c:/"; "C:x"; "/x"; "CC:/x" ];
  List.iter
    (fun s ->
      raw ("safe_rel:" ^ esc s) (bool (is_safe_relative_path s)))
    [ "a/b.txt"; "a"; ""; "/a"; "../a"; "a/../b"; "a/./b";
      "a%2Fb"; "a%20b"; "a?b"; "a#b"; "a\\b"; "http://x";
      "C:/x"; "a//b"; "%2e%2e/x"; "a/%2e/b" ];
  line "uri_plain" (uri "abc");
  line "uri_file" (uri ~file:"ref/x.md" "abc");
  List.iter
    (fun s ->
      raw ("parse_address:" ^ esc s)
        (match parse_address s with
         | None -> "-"
         | Some a ->
             esc a.address_id ^ "|"
             ^ (match a.file with None -> "-" | Some f -> esc f)
             ^ "|" ^ esc a.address_uri))
    [ "skill://abc"; "skill://abc/ref/x.md"; "skill://abc/";
      "skill://abc//"; "skill://"; "skill://a b";
      "skill://abc/../x"; "http://abc"; "skill://abc/%2e%2e/x";
      "skill://abc/a%20b.txt" ];

  (* resolve_sources / compatibility *)
  let source_text = function
    | Directory_source p -> "dir:" ^ esc p
    | Url_source u -> "url:" ^ esc u
    | Embedded_source s -> "embedded:" ^ esc s.id
  in
  raw "resolve_sources"
    (String.concat ";"
       (List.map source_text
          (resolve_sources
             ~config_directories:[ r "/config"; r "/config" ]
             ~configured:
               [ "https://example.com/skills"; "~/my-skills";
                 "local/skills"; "/abs/skills"; "local/skills" ]
             ~home:(r "/home") ~location:(r "/proj"))));
  raw "compatibility"
    (strs
       (compatibility_directories ~claude:[ r "/home/.claude" ]
          ~agents:[ r "/home/.agents"; r "/proj/.agents" ]));

  (* scan_skills *)
  raw "scan_skills" (strs (scan_skills (r "/skills")));
  raw "scan_skills_missing" (strs (scan_skills (r "/nope")));
  raw "scan_skills_file" (strs (scan_skills (r "/skills/beta.md")));
  raw "scan_skills_alpha" (strs (scan_skills (r "/skills/alpha")))
  ;

  (* yaml scalars *)
  let anchors () = Hashtbl.clear yaml_anchors in
  List.iter
    (fun s ->
      anchors ();
      raw ("yaml_scalar:" ^ esc s)
        (try yaml_text (yaml_scalar s)
         with Failure msg -> "raised:" ^ esc msg))
    [ "hello"; "true"; "Yes"; "OFF"; "n"; "null"; "~"; "";
      "42"; "-17"; "+3"; "3.14"; "1e3"; "1_000"; "0x1F"; "0o17";
      "0b101"; "017"; "08"; "0xG"; ".inf"; "-.inf"; ".nan";
      "1:30"; "1:2:3.5"; "1:2.3.4"; "2024-01-15";
      "2024-01-15T10:30:00Z"; "2024-01-15 10:30";
      "2024-01-15t10:30:00.5+02:00"; "\"quoted\"";
      "\"esc\\nape\""; "\"bad\\qescape\""; "'single'";
      "'it''s'"; "plain # comment"; "plain#notcomment";
      "[1, two, true]"; "[]"; "{}"; "{a: 1, b: [2, 3]}";
      "[1, 2"; "[1, 2]]"; "[1] trailing"; "{a: 1, a: 2}";
      "!!str 42"; "!!str true"; "!!str 1.5"; "!!int \"42\"";
      "!!int nope"; "!!bool yes"; "!!bool maybe"; "!!null x";
      "!custom value"; "*unknown"; "&anchored value";
      "[&a 1, *a]"; "{<<: {x: 1, y: 2}, y: 3}";
      "[{<<: [{x: 1}, {x: 2, z: 3}]}]";
      "\"unclosed"; "'unclosed"; "a: b"; "- item" ];
  anchors ();
  let anchor_first = yaml_scalar "&shared [1, 2]" in
  let anchor_second = yaml_scalar "*shared" in
  raw "yaml_anchor_reuse"
    (yaml_text anchor_first ^ ";" ^ yaml_text anchor_second);
  List.iter
    (fun s -> raw ("yaml_unquote:" ^ esc s) (opt (yaml_unquote s)))
    [ "\"abc\""; "'abc'"; "abc"; "\"a\\x41b\""; "\"a\\066b\"";
      "\"a\\256b\""; "\"a\\sb\""; "'a''b'"; "\"\""; "''"; "\"" ];
  List.iter
    (fun s ->
      raw ("scan_flow:" ^ esc s)
        (match scan_flow s with
         | Flow_closed i -> "closed:" ^ string_of_int i
         | Flow_open -> "open"
         | Flow_invalid -> "invalid"))
    [ "[1, 2]"; "[1, 2"; "[1}"; "{a: [1]}"; "['a]b']";
      "[\"a\\\"]b\"]"; "[1] # comment"; "plain"; "[a # ]\n]" ];
  List.iter
    (fun s -> raw ("flow_open:" ^ esc s) (bool (flow_open s)))
    [ "[1,"; "[1]"; "{a:"; "plain"; ""; " [1," ];
  anchors ();
  List.iter
    (fun s ->
      raw ("parse_flow:" ^ esc s)
        (match parse_flow s with
         | None -> "-"
         | Some (value, rest) -> yaml_text value ^ "|rest=" ^ esc rest))
    [ "[1, 2] rest"; "{a: 1} # comment"; "[1,"; "'quoted'";
      "plain:rest"; "[a, b,]" ];

  (* parse_markdown *)
  let markdown_text content =
    try
      match parse_markdown content with
      | None -> "none"
      | Some (fm, body) ->
          "fields="
          ^ String.concat ";"
              (List.map (fun (k, v) -> esc k ^ "=" ^ yaml_text v) fm.fields)
          ^ "|metadata="
          ^ String.concat ";"
              (List.map (fun (k, v) -> esc k ^ "=" ^ yaml_text v)
                 fm.metadata)
          ^ "|body=" ^ esc body
    with Failure msg -> "raised:" ^ esc msg
  in
  List.iter
    (fun (label, content) -> raw ("markdown:" ^ label) (markdown_text content))
    [ ("none", "just body\n");
      ("bom", "\xef\xbb\xbf---\nname: Bom\n---\nBody");
      ("unclosed", "---\nname: X\nno close");
      ("empty", "---\n---\nBody");
      ("dots_close", "---\nname: Dots\n...\nBody");
      ("simple", "---\nname: Test\ndescription: A test\ncount: 3\n---\nBody text");
      ("nested", "---\nmetadata:\n  author: me\n  version: 2\nname: N\n---\nB");
      ("sequence", "---\ntags:\n  - alpha\n  - beta\nname: S\n---\nB");
      ("seq_maps", "---\nitems:\n  - name: one\n    value: 1\n  - name: two\n    value: 2\n---\nB");
      ("flow_multiline", "---\ntags: [alpha,\n  beta,\n  gamma]\n---\nB");
      ("block_literal", "---\ndescription: |\n  line one\n  line two\nname: L\n---\nB");
      ("block_folded", "---\ndescription: >\n  folded text\n  continues here\n\n  new para\n---\nB");
      ("block_strip", "---\ndescription: |-\n  stripped\n---\nB");
      ("block_keep", "---\ndescription: |+\n  kept\n\n\nname: K\n---\nB");
      ("block_indent", "---\ndescription: |2\n   indented\n---\nB");
      ("quoted_multiline", "---\ndescription: \"first\n  second\"\n---\nB");
      ("plain_continuation", "---\ndescription: first part\n  second part\nname: P\n---\nB");
      ("plain_blank_continuation", "---\ndescription: first\n\n  second\n---\nB");
      ("explicit_key", "---\n? complex key\n: value\nname: E\n---\nB");
      ("duplicate", "---\nname: A\nname: B\n---\nB");
      ("anchors_merge", "---\nbase: &base\n  x: 1\n  y: 2\nderived:\n  <<: *base\n  y: 3\n---\nB");
      ("invalid_flow", "---\nname: [unclosed\n---\nB");
      ("list_fm", "---\n- one\n- two\n---\nB");
      ("comment_blank", "---\n# just a comment\n\n---\nB");
      ("no_space_colon", "---\nname:value\n---\nB");
      ("sexagesimal_raise", "---\nvalue: 1:2.3.4\n---\nB");
      ("quoted_key", "---\n\"my key\": v1\n'other key': v2\n---\nB");
      ("empty_value", "---\nname:\ndescription: d\n---\nB");
      ("crlf", "---\r\nname: Crlf\r\n---\r\nBody");
      ("nested_seq", "---\nmatrix:\n  - [1, 2]\n  - - 3\n    - 4\n---\nB") ];

  (* boolean_value *)
  List.iter
    (fun (label, value) ->
      raw ("boolean:" ^ label)
        (match boolean_value value with
         | None -> "-"
         | Some b -> bool b))
    [ ("true", YBool true); ("false", YBool false);
      ("one", YNumber 1.0); ("zero", YNumber 0.0);
      ("two", YNumber 2.0); ("str_true", YString " TRUE ");
      ("str_yes", YString "yes"); ("str_1", YString "1");
      ("str_off", YString "off"); ("str_0", YString "0");
      ("str_maybe", YString "maybe"); ("null", YNull);
      ("list", YList []); ("invalid", YInvalid) ];

  (* parse_skill_file *)
  let parse_text directory filepath content =
    try
      match parse_skill_file ~directory ~filepath content with
      | Parsed s -> "parsed:" ^ skill_text s
      | Skipped_markdown -> "skipped_markdown"
      | Skipped_frontmatter -> "skipped_frontmatter"
    with
    | Invalid_argument msg -> "raised_invalid:" ^ esc msg
    | Failure msg -> "raised:" ^ esc msg
  in
  raw "parse_skill_dir"
    (parse_text (r "/skills") (r "/skills/alpha/SKILL.md")
       "---\nname: Alpha\ndescription: D\n---\nBody");
  raw "parse_skill_loose"
    (parse_text (r "/skills") (r "/skills/beta.md")
       "---\ndescription: D\n---\nBody");
  raw "parse_skill_defaults"
    (parse_text (r "/skills") (r "/skills/plain/SKILL.md") "Body only");
  raw "parse_skill_bad_name"
    (parse_text (r "/skills") (r "/skills/x/SKILL.md")
       "---\nname: 42\n---\nBody");
  raw "parse_skill_bad_desc"
    (parse_text (r "/skills") (r "/skills/x/SKILL.md")
       "---\ndescription: [a]\n---\nBody");
  raw "parse_skill_bad_md"
    (parse_text (r "/skills") (r "/skills/x/SKILL.md")
       "---\nname: [unclosed\n---\nBody");
  raw "parse_skill_autoinvoke_meta"
    (parse_text (r "/skills") (r "/skills/x/SKILL.md")
       "---\nmetadata:\n  opencode/autoinvoke: true\ndisable-model-invocation: true\n---\nBody");
  raw "parse_skill_disable"
    (parse_text (r "/skills") (r "/skills/x/SKILL.md")
       "---\ndisable-model-invocation: true\n---\nBody");
  raw "parse_skill_chop_raise"
    (parse_text (r "/skills") (r "/skills/foo.txt") "Body");

  (* load / merge / available *)
  raw "load_skill_directory"
    (skills_text (load_skill_directory (r "/skills")));
  let skill_a = { base_skill with id = "a"; name = "A" } in
  let skill_b = { base_skill with id = "b"; name = "B" } in
  let skill_a2 = { base_skill with id = "a"; name = "A2" } in
  raw "merge_skills"
    (skills_text (merge_skills [ [ skill_a; skill_b ]; [ skill_a2 ] ]));
  let pull_log = ref [] in
  let pull url =
    pull_log := ("pull:" ^ url) :: !pull_log;
    if url = "https://example.com/skills" then [ r "/pulled" ] else []
  in
  raw "load_skills"
    (skills_text
       (load_skills ~pull
          [ Directory_source (r "/skills");
            Url_source "https://example.com/skills";
            Embedded_source { base_skill with id = "embedded" } ]));
  raw "pull_log" (strs (List.rev !pull_log));
  let policy_deny_alpha =
    Permission.Rules
      [ { Permission.action = "skill"; resource = "alpha";
          effect = Permission.Deny } ]
  in
  let policy_override =
    Permission.Override
      (policy_deny_alpha,
       [ { Permission.action = "skill"; resource = "alpha";
           effect = Permission.Allow } ])
  in
  let policy_fallback =
    Permission.Fallback
      ( Permission.Rules
          [ { Permission.action = "skill"; resource = "beta";
              effect = Permission.Ask } ],
        policy_deny_alpha )
  in
  let avail_ids policy =
    strs (List.map (fun (s : skill) -> s.id)
            (available policy [ skill_a;
                                { base_skill with id = "alpha" };
                                { base_skill with id = "beta" } ]))
  in
  raw "available_empty" (avail_ids (Permission.Rules []));
  raw "available_deny" (avail_ids policy_deny_alpha);
  raw "available_override" (avail_ids policy_override);
  raw "available_fallback" (avail_ids policy_fallback);
  raw "available_wildcard"
    (avail_ids
       (Permission.Rules
          [ { Permission.action = "*"; resource = "alp*";
              effect = Permission.Deny } ]));

  (* guidance *)
  let guided =
    [ { base_skill with id = "zeta"; name = "Zeta";
        description = Some "Z desc" };
      { base_skill with id = "alpha"; name = "Alpha";
        description = Some "A desc" };
      { base_skill with id = "hidden"; name = "Hidden";
        description = Some "H desc"; autoinvoke = Some false };
      { base_skill with id = "nodesc"; name = "NoDesc";
        description = None } ]
  in
  line "render_guidance" (render_guidance guided);
  line "render_guidance_empty" (render_guidance []);
  raw "guidance_summaries"
    (String.concat ";"
       (List.map
          (fun s -> esc s.summary_id ^ "|" ^ esc s.summary_name ^ "|"
                    ^ esc s.summary_description)
          (guidance_summaries (Permission.Rules []) guided)));

  (* skill tool *)
  line "skill_directory_local" (skill_directory base_skill);
  line "skill_directory_uri"
    (skill_directory { base_skill with path = "skill://s1" });
  line "to_model_output"
    (to_model_output base_skill [ "/skills/s1/a.txt" ]);
  let many_files =
    List.init 12 (fun i -> (Printf.sprintf "f%02d.txt" (11 - i), "c"))
  in
  let prep_dir, prep_content =
    prepare { base_skill with files = many_files }
  in
  line "prepare_files_dir" prep_dir;
  line "prepare_files_content" prep_content;
  let alpha_skill =
    { base_skill with id = "alpha"; name = "Alpha Skill";
      path = r "/skills/alpha/SKILL.md"; content = "Alpha body" }
  in
  let prep2_dir, prep2_content = prepare alpha_skill in
  line "prepare_scan_dir" prep2_dir;
  line "prepare_scan_content" prep2_content;
  let prep3_dir, prep3_content =
    prepare { base_skill with path = r "/skills/beta.md" }
  in
  line "prepare_loose_dir" prep3_dir;
  line "prepare_loose_content" prep3_content;
  let authorize_log = ref [] in
  let authorize_queue = ref [ true; false ] in
  let authorize ~action ~resources ~save =
    authorize_log :=
      ("authorize:" ^ action ^ ":" ^ String.concat "," resources
       ^ ":" ^ String.concat "," save)
      :: !authorize_log;
    match !authorize_queue with
    | ok :: rest ->
        authorize_queue := rest;
        if ok then Ok () else Error "denied"
    | [] -> Ok ()
  in
  let exec_text result =
    match result with
    | Ok (out : tool_output) ->
        "ok:" ^ esc out.directory ^ "|" ^ esc out.content ^ "|"
        ^ esc out.metadata_name ^ "|" ^ esc out.metadata_directory
    | Error msg -> "error:" ^ esc msg
  in
  raw "execute_ok"
    (exec_text (execute_tool ~skills:[ alpha_skill ] ~authorize "alpha"));
  raw "execute_denied"
    (exec_text (execute_tool ~skills:[ alpha_skill ] ~authorize "alpha"));
  raw "execute_missing"
    (exec_text (execute_tool ~skills:[ alpha_skill ] ~authorize "nope"));
  raw "authorize_log" (strs (List.rev !authorize_log))
  ;

  (* generic instruction sources *)
  let json_text value = esc (Json.to_string value) in
  let observed_text = function
    | Observed_value v -> "value:" ^ json_text v
    | Observed_unavailable -> "unavailable"
    | Observed_removed -> "removed"
  in
  let text_opt_text = function
    | None -> "-"
    | Some s -> esc s
  in
  let catch_empty label f =
    raw label
      (try text_opt_text (f ())
       with Empty_instruction_render (key, kind) ->
         "raised_empty:" ^ esc key ^ ":" ^ esc kind)
  in
  (* A string-valued generic source: decode only strings. *)
  let generic =
    make_source ~key:"test/generic"
      ~encode:(fun s -> Json.String s)
      ~decode:(function Json.String s -> Some s | _ -> None)
      ~read:(fun () -> Input_value "hello")
      ~initial:(fun s -> "initial:" ^ s)
      ~changed:(fun before after ->
        if before = after then None
        else Some ("changed:" ^ before ^ "->" ^ after))
      ~removed:(fun s -> Some ("removed:" ^ s))
      ()
  in
  raw "generic_read" (observed_text (generic.read ()));
  catch_empty "generic_initial" (fun () ->
      generic.initial (Json.String "x"));
  catch_empty "generic_initial_decode_none" (fun () ->
      generic.initial (Json.Number "3"));
  catch_empty "generic_changed" (fun () ->
      generic.changed (Json.String "a") (Json.String "b"));
  catch_empty "generic_changed_same" (fun () ->
      generic.changed (Json.String "a") (Json.String "a"));
  catch_empty "generic_changed_prev_none" (fun () ->
      generic.changed (Json.Number "1") (Json.String "b"));
  catch_empty "generic_changed_cur_none" (fun () ->
      generic.changed (Json.String "a") (Json.Number "1"));
  catch_empty "generic_removed" (fun () ->
      generic.removed (Json.String "x"));
  catch_empty "generic_removed_decode_none" (fun () ->
      generic.removed (Json.Number "1"));
  let generic_empty =
    make_source ~key:"test/empty"
      ~encode:(fun s -> Json.String s)
      ~decode:(function Json.String s -> Some s | _ -> None)
      ~read:(fun () -> Input_unavailable)
      ~initial:(fun _ -> "")
      ~changed:(fun _ _ -> Some "")
      ~removed:(fun _ -> Some "")
      ()
  in
  raw "generic_empty_read" (observed_text (generic_empty.read ()));
  catch_empty "generic_empty_initial" (fun () ->
      generic_empty.initial (Json.String "x"));
  catch_empty "generic_empty_changed" (fun () ->
      generic_empty.changed (Json.String "a") (Json.String "b"));
  catch_empty "generic_empty_removed" (fun () ->
      generic_empty.removed (Json.String "x"));
  let generic_no_removed =
    make_source ~key:"test/no-removed"
      ~encode:(fun s -> Json.String s)
      ~decode:(function Json.String s -> Some s | _ -> None)
      ~read:(fun () -> Input_removed)
      ~initial:(fun s -> "initial:" ^ s)
      ~changed:(fun _ after -> Some ("changed:" ^ after))
      ()
  in
  raw "generic_no_removed_read" (observed_text (generic_no_removed.read ()));
  catch_empty "generic_no_removed_removed" (fun () ->
      generic_no_removed.removed (Json.String "x"));
  raw "combine_ok"
    (strs (List.map (fun s -> s.source_key)
             (combine_sources [ [ generic ]; [ generic_empty ] ])));
  raw "combine_duplicate"
    (try
       ignore (combine_sources [ [ generic; generic ] ]);
       "no-raise"
     with Duplicate_instruction_key key -> "raised_dup:" ^ esc key);
  raw "read_sources"
    (String.concat ";"
       (List.map (fun (k, v) -> esc k ^ "=" ^ observed_text v)
          (read_sources [ generic; generic_empty; generic_no_removed ])));

  (* canonical json / hash *)
  List.iter
    (fun (label, value) ->
      line ("canonical:" ^ label) (canonical_json value);
      line ("hash:" ^ label) (instruction_hash value))
    [ ("null", Json.Null);
      ("string", Json.String "a\"b\\c\n");
      ("number", Json.Number "1.50");
      ("array", Json.Array [ Json.Number "1"; Json.String "x" ]);
      ("object",
       Json.Object
         [ ("b", Json.Number "2"); ("a", Json.Array [ Json.Bool true ]) ]);
      ("nested",
       Json.Object [ ("z", Json.Object [ ("y", Json.Null);
                                          ("x", Json.Number "1") ]) ]) ];

  (* diff_sources / apply_hash_delta *)
  let admission_text admission =
    "delta="
    ^ String.concat ";"
        (List.map
           (fun (k, v) ->
             esc k ^ "="
             ^ (match v with
                | `Hash h -> "hash:" ^ h
                | `Removed -> "removed"))
           admission.delta)
    ^ "|blobs="
    ^ String.concat ";"
        (List.map (fun (h, v) -> h ^ "=" ^ json_text v) admission.blobs)
  in
  let observed_all =
    [ ("a", Observed_value (Json.String "1"));
      ("b", Observed_unavailable);
      ("c", Observed_removed);
      ("d", Observed_value (Json.String "2")) ]
  in
  raw "diff_init_blocked"
    (try admission_text (diff_sources observed_all None)
     with Instruction_initialization_blocked keys ->
       "raised_blocked:" ^ strs keys);
  raw "diff_init"
    (admission_text
       (diff_sources
          [ ("a", Observed_value (Json.String "1"));
            ("c", Observed_removed) ]
          None));
  let hash_a = instruction_hash (Json.String "1") in
  raw "diff_previous"
    (admission_text
       (diff_sources observed_all
          (Some [ ("a", hash_a); ("c", "oldhash"); ("e", "keep") ])));
  raw "apply_delta"
    (String.concat ";"
       (List.map (fun (k, v) -> esc k ^ "=" ^ esc v)
          (apply_hash_delta [ ("a", "1"); ("b", "2"); ("c", "3") ]
             [ ("b", `Removed); ("a", `Hash "9"); ("d", `Hash "4") ])));

  (* render initial / update over sources *)
  let guidance = guidance_source (Permission.Rules []) guided in
  let sources = [ generic; guidance ] in
  let guidance_value =
    Json.Array
      [ summary_to_json
          { summary_id = "alpha"; summary_name = "Alpha";
            summary_description = "A desc" } ]
  in
  let render_initial_text result =
    String.concat ";"
      (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) result)
  in
  raw "render_initial"
    (render_initial_text
       (render_initial_sources sources
          [ ("test/generic", Json.String "hi");
            ("core/skill-guidance", guidance_value) ]));
  raw "render_initial_missing"
    (render_initial_text
       (render_initial_sources sources
          [ ("test/generic", Json.Number "3") ]));
  line "join_rendered"
    (join_rendered [ ("a", "first"); ("b", "second") ]);
  line "join_rendered_empty" (join_rendered []);
  raw "render_update_sources"
    (esc
       (render_update_sources sources
          [ ("test/generic", Json.String "old");
            ("core/skill-guidance", guidance_value) ]
          [ ("test/generic", Some (Json.String "new"));
            ("core/skill-guidance", None) ]));
  raw "render_update_sources_initial"
    (esc
       (render_update_sources sources []
          [ ("test/generic", Some (Json.String "new")) ]));
  raw "render_update_sources_none" (esc (render_update_sources sources [] []));

  (* skill guidance source *)
  raw "guidance_source_read" (observed_text (guidance.read ()));
  let guidance_empty_source = guidance_source (Permission.Rules []) [] in
  raw "guidance_source_empty_read"
    (observed_text (guidance_empty_source.read ()));
  catch_empty "guidance_source_initial" (fun () ->
      guidance.initial guidance_value);
  catch_empty "guidance_source_initial_bad" (fun () ->
      guidance.initial (Json.Array [ Json.Number "1" ]));
  catch_empty "guidance_source_changed" (fun () ->
      guidance.changed guidance_value
        (Json.Array
           [ summary_to_json
               { summary_id = "alpha"; summary_name = "Alpha2";
                 summary_description = "A desc" };
             summary_to_json
               { summary_id = "beta"; summary_name = "Beta";
                 summary_description = "B desc" } ]));
  catch_empty "guidance_source_removed" (fun () ->
      guidance.removed guidance_value);
  let summary1 =
    { summary_id = "a"; summary_name = "A"; summary_description = "da" }
  in
  let summary2 =
    { summary_id = "b"; summary_name = "B"; summary_description = "db" }
  in
  line "guidance_update_nochange"
    (render_guidance_update [ summary1 ] [ summary1 ]);
  line "guidance_update_added"
    (render_guidance_update [ summary1 ] [ summary1; summary2 ]);
  line "guidance_update_removed"
    (render_guidance_update [ summary1; summary2 ] [ summary1 ]);
  line "summary_json" (Json.to_string (summary_to_json summary1));
  raw "summary_of_json"
    (match summary_of_json (summary_to_json summary1) with
     | Some s -> esc s.summary_id ^ "|" ^ esc s.summary_name
     | None -> "-");
  raw "summary_of_json_bad"
    (match summary_of_json (Json.Object [ ("id", Json.String "a") ]) with
     | Some _ -> "some"
     | None -> "-");

  (* reference guidance *)
  let references : Reference.info list =
    [ { Reference.name = "zeta"; path = "/refs/zeta";
        description = Some "Z ref"; hidden = None;
        source = Reference.Local { path = "/refs/zeta";
                                   description = Some "Z ref";
                                   hidden = None } };
      { Reference.name = "alpha"; path = "/refs/alpha";
        description = Some "A ref"; hidden = Some true;
        source = Reference.Local { path = "/refs/alpha";
                                   description = Some "A ref";
                                   hidden = Some true } };
      { Reference.name = "nodesc"; path = "/refs/nodesc";
        description = None; hidden = None;
        source = Reference.Local { path = "/refs/nodesc";
                                   description = None; hidden = None } } ]
  in
  let ref_summaries = reference_summaries references in
  raw "reference_summaries"
    (String.concat ";"
       (List.map
          (fun s -> esc s.reference_name ^ "|" ^ esc s.reference_path
                    ^ "|" ^ opt s.reference_description)
          ref_summaries));
  line "render_reference" (render_reference_summaries ref_summaries);
  line "render_reference_empty" (render_reference_summaries []);
  let ref1 =
    { reference_name = "a"; reference_path = "/a";
      reference_description = Some "da" }
  in
  let ref2 =
    { reference_name = "b"; reference_path = "/b";
      reference_description = None }
  in
  line "reference_update_nochange" (render_reference_update [ ref1 ] [ ref1 ]);
  line "reference_update_changed"
    (render_reference_update [ ref1 ]
       [ { ref1 with reference_path = "/a2" }; ref2 ]);
  line "reference_update_removed"
    (render_reference_update [ ref1; ref2 ] [ ref2 ]);
  line "reference_json" (Json.to_string (reference_summary_to_json ref1));
  line "reference_json_nodesc"
    (Json.to_string (reference_summary_to_json ref2));
  raw "reference_of_json"
    (match reference_summary_of_json (reference_summary_to_json ref2) with
     | Some s -> esc s.reference_name ^ "|" ^ opt s.reference_description
     | None -> "-");
  let ref_source = reference_guidance_source references in
  raw "reference_source_read" (observed_text (ref_source.read ()));
  raw "reference_source_empty_read"
    (observed_text ((reference_guidance_source []).read ()));
  catch_empty "reference_source_removed" (fun () ->
      ref_source.removed
        (Json.Array [ reference_summary_to_json ref1 ]));

  (* MCP guidance *)
  List.iter
    (fun s -> raw ("mcp_namespace:" ^ esc s) (esc (mcp_namespace s)))
    [ "my server"; "a.b/c"; "ok_name-1"; "sérver" ];
  let mcp1 =
    { mcp_server = "zeta"; mcp_instructions = "Use zeta\ncarefully";
      mcp_codemode = None }
  in
  let mcp2 =
    { mcp_server = "alpha srv"; mcp_instructions = "Alpha instructions";
      mcp_codemode = Some false }
  in
  let mcp3 =
    { mcp_server = "beta"; mcp_instructions = "Beta";
      mcp_codemode = Some true }
  in
  line "render_mcp" (render_mcp_summaries [ mcp1; mcp2; mcp3 ]);
  line "render_mcp_empty" (render_mcp_summaries []);
  line "mcp_update_nochange" (render_mcp_update [ mcp1 ] [ mcp1 ]);
  line "mcp_update_changed"
    (render_mcp_update [ mcp1 ]
       [ { mcp1 with mcp_codemode = Some false }; mcp3 ]);
  line "mcp_update_removed" (render_mcp_update [ mcp1; mcp3 ] [ mcp3 ]);
  line "mcp_json" (Json.to_string (mcp_summary_to_json mcp2));
  line "mcp_json_codemode_true" (Json.to_string (mcp_summary_to_json mcp3));
  raw "mcp_of_json"
    (match mcp_summary_of_json (mcp_summary_to_json mcp2) with
     | Some s ->
         esc s.mcp_server ^ "|"
         ^ (match s.mcp_codemode with
            | None -> "-"
            | Some b -> bool b)
     | None -> "-");
  let mcp_source = mcp_guidance_source [ mcp1; mcp2 ] in
  raw "mcp_source_read" (observed_text (mcp_source.read ()));
  raw "mcp_source_empty_read"
    (observed_text ((mcp_guidance_source []).read ()));
  catch_empty "mcp_source_initial" (fun () ->
      mcp_source.initial (Json.Array [ mcp_summary_to_json mcp1 ]));
  catch_empty "mcp_source_removed" (fun () ->
      mcp_source.removed (Json.Array [ mcp_summary_to_json mcp1 ]));

  (* diff_by_key / list_update direct *)
  let keyed_diff =
    diff_by_key [ ("a", 1); ("b", 2); ("c", 3) ]
      [ ("b", 2); ("c", 30); ("d", 4) ]
      fst (fun (_, x) (_, y) -> x <> y)
  in
  raw "diff_by_key"
    ("added=" ^ strs (List.map fst keyed_diff.added)
     ^ "|removed=" ^ strs (List.map fst keyed_diff.removed_entries)
     ^ "|changed="
     ^ strs (List.map (fun (a, b) -> fst a ^ ">" ^ fst b)
               keyed_diff.changed_entries));
  line "list_update_direct"
    (list_update ~key:fst
       ~changed:(fun (_, x) (_, y) -> x <> y)
       ~entries:(fun items ->
         List.map (fun (k, v) -> k ^ "=" ^ string_of_int v) items)
       ~render:(fun items ->
         String.concat "," (List.map fst items))
       ~replaced:"REPLACED" ~added_text:"ADDED:"
       ~changed_text:"CHANGED:"
       ~removed_text:(fun keys -> "REMOVED: " ^ keys)
       [ ("a", 1); ("b", 2) ] [ ("b", 20); ("c", 3) ]);
  line "list_update_direct_nochange"
    (list_update ~key:fst
       ~changed:(fun (_, x) (_, y) -> x <> y)
       ~entries:(fun items -> List.map fst items)
       ~render:(fun items -> String.concat "," (List.map fst items))
       ~replaced:"REPLACED" ~added_text:"ADDED:"
       ~changed_text:"CHANGED:"
       ~removed_text:(fun keys -> "REMOVED: " ^ keys)
       [ ("a", 1) ] [ ("a", 1) ]);
  print_endline "done=1"
