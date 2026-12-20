(* Differential oracle for system_prompt: runs the real
   lib/system_prompt.ml (against the Json/Instructions faces
   in oracle_src/) and prints one canonical line per case;
   the SLA harness mirrors it case-for-case.

   Canonical form for a string s:
   - len <= 200: "T:" ^ esc(s)
   - else: "L:<len>:H:<fnv1a64 hex>:F:<esc first 40 bytes>
     :E:<esc last 40 bytes>:S:<esc '#' header lines, ';'-joined>"
   esc maps bytes < 32, > 126, and backslash to \xNN. *)
open System_prompt

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b < 32 || b > 126 || b = 92 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" b)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let fnv s =
<<<<<<< HEAD
<<<<<<< HEAD
  let h = ref 0xcbf29ce484222325L in
=======
  let h = ref 14695981039346656037L in
>>>>>>> 689d5c6 (system_prompt: SLA port text (batch AA), differential pending lead rerun)
=======
  let h = ref 0xcbf29ce484222325L in
>>>>>>> 8493422 (system_prompt: AA fix round, objdiff 238 lines 0 diff)
  String.iter
    (fun c ->
      h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code c))) 1099511628211L)
    s;
  Printf.sprintf "%016Lx" !h

let headers s =
  String.split_on_char '\n' s
  |> List.filter (fun line -> String.length line > 0 && line.[0] = '#')
  |> List.map esc |> String.concat ";"

let canon s =
  let n = String.length s in
  if n <= 200 then "T:" ^ esc s
  else
    Printf.sprintf "L:%d:H:%s:F:%s:E:%s:S:%s" n (fnv s)
      (esc (String.sub s 0 40))
      (esc (String.sub s (n - 40) 40))
      (headers s)

let line tag value = Printf.printf "%s=%s\n" tag (canon value)
let bline tag b = Printf.printf "%s=%s\n" tag (if b then "true" else "false")
let oline tag = function
  | None -> Printf.printf "%s=none\n" tag
  | Some v -> Printf.printf "%s=some:%s\n" tag (canon v)

let count_sub s needle =
  let n = String.length needle and h = String.length s in
  let rec go i acc =
    if i + n > h then acc
    else if String.sub s i n = needle then go (i + 1) (acc + 1)
    else go (i + 1) acc
  in
  if n = 0 then 0 else go 0 0

let prompts =
  [
    ("baseline", prompt_baseline);
    ("gpt", prompt_gpt);
    ("gpt_6_2", prompt_gpt_6_2);
    ("gpt_astra", prompt_gpt_astra);
    ("gpt_astra_6_3", prompt_gpt_astra_6_3);
    ("meta", prompt_meta);
    ("kimi", prompt_kimi);
    ("trinity", prompt_trinity);
    ("anthropic", prompt_anthropic);
  ]

let tool_sets =
  [
    ("none", []);
    ("shell", [ "shell" ]);
    ("write", [ "write" ]);
    ("edit", [ "edit" ]);
    ("question", [ "question" ]);
    ("all", [ "shell"; "write"; "edit"; "question" ]);
    ("dup", [ "shell"; "shell" ]);
    ("case", [ "Shell" ]);
    ("trail", [ "shell " ]);
    ("mixed", [ "x"; "edit"; "shellx" ]);
  ]

let () =
  Unix.putenv "TZ" "UTC0";
  (* prompt constants *)
  List.iter
    (fun (name, text) ->
      line ("prompt:" ^ name) text;
      Printf.printf "phcount:%s=%d\n" name
        (count_sub text "${OPENCODE_TOOL_GUIDANCE}"))
    prompts;
  line "parallel_tools_line" parallel_tools_line;
  line "codemode_parallel_line" codemode_parallel_line;
  line "worktree_hint" worktree_hint;
  line "skills_guidance" skills_guidance;
  (* render / make *)
  List.iter
    (fun (tname, tools) ->
      line ("render:baseline:" ^ tname) (render prompt_baseline tools);
      line ("make:" ^ tname) (make tools))
    tool_sets;
  let render_cases =
    [
      ("noplaceholder", "plain text\nsecond line");
      ("twice", "A${OPENCODE_TOOL_GUIDANCE}B${OPENCODE_TOOL_GUIDANCE}C");
      ("only", "${OPENCODE_TOOL_GUIDANCE}");
      ("empty", "");
      ("partial", "${OPENCODE_TOOL_GUIDANC");
      ("caseph", "${opencode_tool_guidance}");
    ]
  in
  List.iter
    (fun (name, prompt) ->
      line ("render:custom:" ^ name ^ ":none") (render prompt []);
      line ("render:custom:" ^ name ^ ":all")
        (render prompt [ "shell"; "write"; "edit"; "question" ]))
    render_cases;
  (* contains *)
  let contains_cases =
    [
      ("", "");
      ("abc", "");
      ("", "a");
      ("abc", "b");
      ("abc", "d");
      ("aaaa", "aa");
      ("abc", "abcd");
      ("abc", "abc");
      ("aXbXc", "Xb");
      ("gpt-6.3-astra", "astra");
    ]
  in
  List.iteri
    (fun i (h, n) -> bline (Printf.sprintf "contains:%d" i) (contains h n))
    contains_cases;
  (* trim_end *)
  let trim_cases =
    [ ""; "a"; "a\n"; "a\r\n \t"; "   "; "\n\n"; "a b "; "a\tb"; "\ta\n\n" ]
  in
  List.iteri
    (fun i s -> line (Printf.sprintf "trim:%d" i) (trim_end s))
    trim_cases;
  (* combine *)
  let combine_cases =
    [
      ("one\ntwo\nthree", "R");
      ("one", "R");
      ("one\n", "R");
      ("one\n\n\n", "R");
      ("", "R");
      ("\n", "R");
      ("one\ntwo", "R\n\n");
      ("one\ntwo", "");
      ("one\ntwo", "R \t\r\n");
      ("\n\nbody", "R");
      ("head\r\nbody", "R");
    ]
  in
  List.iteri
    (fun i (text, rendered) ->
      line (Printf.sprintf "combine:%d:override" i) (combine text rendered Override);
      line (Printf.sprintf "combine:%d:append" i) (combine text rendered Append);
      line
        (Printf.sprintf "combine:%d:after" i)
        (combine text rendered After_first_line))
    combine_cases;
  (* astra_version *)
  let astra_cases =
    [
      "gpt-5-astra";
      "gpt-6.3-astra";
      "gpt-6-3-astra";
      "gpt-6.2-astra";
      "gpt-7-astra";
      "gpt-6.10-astra";
      "gpt-6.3-astrax";
      "gpt-6.3-astra_x";
      "gpt-6.3-astra-x";
      "gpt-6.3-astra.";
      "gpt--astra";
      "gpt-x-astra";
      "agpt-6.3-astra";
      "gpt-gpt-6.3-astra";
      "gpt-6-astra";
      "gpt-6.-astra";
      "gpt-66.3-astra";
      "";
      "gpt-6.3-astra ";
    ]
  in
  List.iteri
    (fun i id ->
      match astra_version id with
      | None -> Printf.printf "astra:%d=none\n" i
      | Some (major, minor) -> Printf.printf "astra:%d=%d,%d\n" i major minor)
    astra_cases;
  (* openai_prompt *)
  let openai_cases =
    [
      "gpt-astra-latest";
      "gpt-6.2";
      "gpt-62-x";
      "gpt-latest";
      "gpt-sol-latest";
      "gpt-terra-latest";
      "gpt-5";
      "gpt-5-astra";
      "gpt-6.3-astra";
      "gpt-6.2-astra";
      "claude-gpt";
      "astra";
      "GPT-5";
      "xgpt-6.2y";
      "";
    ]
  in
  List.iteri
    (fun i id -> oline (Printf.sprintf "openai:%d" i) (openai_prompt id))
    openai_cases;
  (* apply_optimize *)
  let base = "BASE first line\n\nBASE body text" in
  let optimize_cases =
    [
      ("claude", "claude-3", None, None, []);
      ("gpt5", "gpt-5", None, None, []);
      ("gptclaude", "gpt-5-claude", None, None, [ "shell" ]);
      ("trinity", "trinity-x", None, None, []);
      ("muse", "muse-1", None, None, []);
      ("kimi", "kimi-k2", None, None, []);
      ("kimiupper", "KIMI-K2", None, None, []);
      ("famkimi", "x-model", None, Some "Kimi", []);
      ("famkimi2", "x-model", None, Some "kimi2", []);
      ("famkim", "x-model", None, Some "kim", []);
      ("famemptyname", "x-model", Some "Kimi K2", Some "", []);
      ("namekimi", "x-model", Some "Kimi K2", None, []);
      ("famothername", "x-model", Some "Kimi K2", Some "other", []);
      ("stack", "gpt-6.3-astra-claude-muse-trinity-kimi", None, None, [ "edit" ]);
      ("none", "plain-model", None, None, []);
      ("gpt62", "gpt-6.2", None, None, [ "question" ]);
    ]
  in
  List.iter
    (fun (name, id, nm, fam, tools) ->
      line
        ("optimize:" ^ name)
<<<<<<< HEAD
<<<<<<< HEAD
        (apply_optimize base ~model_id:id ?name:nm ?family:fam tools))
=======
        (apply_optimize base ~model_id:id ~name:nm ~family:fam tools))
>>>>>>> 689d5c6 (system_prompt: SLA port text (batch AA), differential pending lead rerun)
=======
        (apply_optimize base ~model_id:id ?name:nm ?family:fam tools))
>>>>>>> 8493422 (system_prompt: AA fix round, objdiff 238 lines 0 diff)
    optimize_cases;
  line "optimize:emptybase" (apply_optimize "" ~model_id:"claude" []);
  (* date_string at fixed epochs (TZ=UTC0) *)
  let epochs =
    [ 43200.; 1797422400.; 1709208000.; 946641600.; 946728000.; -30627460800.; 253402257600. ]
  in
  List.iteri
    (fun i epoch ->
      Printf.printf "date:%d=%s\n" i (date_string ~time:epoch ()))
    epochs;
  (* platform: host value + pure mapping cases. The pure
     mapping transcribes the match in system_prompt.ml's
     platform definition; the real `platform` is host-fixed. *)
  Printf.printf "platform:host=%s\n" platform;
  let platform_of os_type ostype =
    match os_type with
    | "Win32" -> "win32"
    | "Cygwin" -> "cygwin"
    | _ -> (
        match ostype with
        | Some line -> (
            match String.lowercase_ascii (String.trim line) with
            | "darwin" -> "darwin"
            | _ -> "linux")
        | None -> "linux")
  in
  let platform_cases =
    [
      ("Win32", None);
      ("Cygwin", Some "Linux");
      ("Unix", Some "Darwin\n");
      ("Unix", Some "Linux");
      ("Unix", None);
      ("Unix", Some "  DARWIN  ");
      ("win32", None);
      ("Unix", Some "");
      ("Unix", Some "\x0cDarwin\x0c");
      ("Unix", Some "darwin2");
    ]
  in
  List.iteri
    (fun i (os, osline) ->
      Printf.printf "platform:%d=%s\n" i (platform_of os osline))
    platform_cases;
  (* environment_block *)
  line "env:git"
    (environment_block ~directory:"/work/proj" ~project_directory:"/work"
       ~git:true ~platform:"linux" ~tmp:"/tmp/oc");
  line "env:nogit"
    (environment_block ~directory:"" ~project_directory:"" ~git:false
       ~platform:"darwin" ~tmp:"");
  line "env:unicode"
    (environment_block ~directory:"/w/\xc3\xa9t\xc3\xa9"
       ~project_directory:"/w" ~git:true ~platform:"win32" ~tmp:"C:\\tmp");
  (* builtin_instructions: date line verified against
     date_string (), env block compared in full *)
  let check_builtin tag git =
    match
      builtin_instructions ~directory:"/work/proj" ~project_directory:"/work"
        ~git ~tmp:"/tmp/oc"
    with
    | [ d; e ] ->
        bline ("builtin:" ^ tag ^ ":date_ok")
          (d = "Today's date: " ^ date_string ());
        line ("builtin:" ^ tag ^ ":env") e
    | _ -> Printf.printf "builtin:%s=shape_error\n" tag
  in
  check_builtin "git" true;
  check_builtin "nogit" false;
  (* is_git_directory / project_directory over a temp fixture
     tree; printed paths canonicalize the temp root to "@" *)
  let root = "/tmp/sp_oracle_" ^ string_of_int (Unix.getpid ()) in
  let mkdirs path =
    let rec go p =
      if p <> "/" && p <> "." && not (Sys.file_exists p) then begin
        go (Filename.dirname p);
        Unix.mkdir p 0o755
      end
    in
    go path
  in
  mkdirs (root ^ "/a/b/c");
  mkdirs (root ^ "/a/.git");
  mkdirs (root ^ "/h/x");
  mkdirs (root ^ "/h/.hg");
  mkdirs (root ^ "/plain/x");
  mkdirs (root ^ "/w");
  mkdirs (root ^ "/r");
  mkdirs (root ^ "/r/.git");
  let oc = open_out (root ^ "/w/.git") in
  close_out oc;
  let canon_path p =
    let n = String.length root in
    if String.length p >= n && String.sub p 0 n = root then
      "@" ^ String.sub p n (String.length p - n)
    else p
  in
  let walk_cases =
    [
      "/a/b/c"; "/a"; "/a/b/"; "/h/x"; "/h"; "/plain/x"; "/w"; "/w/sub"; "";
    ]
  in
  List.iteri
    (fun i suffix ->
      let dir = root ^ suffix in
      bline (Printf.sprintf "isgit:%d" i) (is_git_directory dir);
      Printf.printf "projdir:%d=%s\n" i (canon_path (project_directory dir)))
    walk_cases;
  let cwd0 = Sys.getcwd () in
  Sys.chdir (root ^ "/r");
  bline "isgit:rel_r" (is_git_directory "c");
  Printf.printf "projdir:rel_r=%s\n" (project_directory "c");
  Sys.chdir (root ^ "/plain");
  bline "isgit:rel_plain" (is_git_directory "x");
  Printf.printf "projdir:rel_plain=%s\n" (project_directory "x");
  Sys.chdir cwd0;
  (* builtin_sources through the real make_source face *)
  let sources =
    builtin_sources ~date:"Wed Dec 16 2026" ~directory:"/work/proj"
      ~project_directory:"/work" ~git:false ~platform:"linux" ~tmp:"/tmp/oc"
  in
  Printf.printf "sources=%d\n" (List.length sources);
  List.iteri
    (fun i (src : Instructions.instruction_source) ->
      Printf.printf "src:%d:key=%s\n" i src.source_key;
      (match src.read () with
       | Instructions.Observed_value (Json.String v) ->
           line (Printf.sprintf "src:%d:read" i) v
       | Instructions.Observed_value _ ->
           Printf.printf "src:%d:read=other_json\n" i
       | Instructions.Observed_unavailable ->
           Printf.printf "src:%d:read=unavailable\n" i
       | Instructions.Observed_removed ->
           Printf.printf "src:%d:read=removed\n" i);
      oline (Printf.sprintf "src:%d:initial_str" i) (src.initial (Json.String "X"));
      oline (Printf.sprintf "src:%d:initial_null" i) (src.initial Json.Null);
      oline
        (Printf.sprintf "src:%d:initial_num" i)
        (src.initial (Json.Number "1"));
      oline
        (Printf.sprintf "src:%d:changed_ss" i)
        (src.changed (Json.String "old") (Json.String "new"));
      oline
        (Printf.sprintf "src:%d:changed_ns" i)
        (src.changed Json.Null (Json.String "new"));
      oline
        (Printf.sprintf "src:%d:changed_sn" i)
        (src.changed (Json.String "old") Json.Null);
      oline (Printf.sprintf "src:%d:changed_nn" i) (src.changed Json.Null Json.Null);
      oline (Printf.sprintf "src:%d:removed_str" i) (src.removed (Json.String "old"));
      oline (Printf.sprintf "src:%d:removed_null" i) (src.removed Json.Null))
    sources;
  (* identity *)
  line "identity:basic"
    (identity ~name:"Model X" ~provider_id:"prov" ~model_id:"m-1");
  line "identity:empty" (identity ~name:"" ~provider_id:"" ~model_id:"");
  line "identity:nl"
    (identity ~name:"A\nB" ~provider_id:"p\xc3\xa9" ~model_id:"m");
  (* codemode_catalog *)
  let entry path description signature pinned namespace_description =
    { path; description; signature; pinned; namespace_description }
  in
  let catalog_cases =
    [
      ("empty", []);
      ( "one_pinned",
        [ entry "tools.read" "Read a file.\nMore detail" "tools.read { path }" true [ "File tools.\nSecond line" ] ] );
      ( "one_unpinned",
        [ entry "tools.read" "Read a file." "{ path }" false [] ] );
      ( "sort_ns",
        [
          entry "zeta.b" "B tool" "tools.zeta.b x" true [ "Zeta ns" ];
          entry "alpha.a" "A tool" "tools.alpha.a x" false [];
          entry "zeta.a" "A2 tool" "y" true [];
        ] );
      ( "nodot",
        [ entry "plain" "Plain tool" "tools.plain" true [ "Plain ns" ] ] );
      ( "multidot",
        [ entry "a.b.c" "Deep" "tools.a.b.c" true [ "A ns" ] ] );
      ( "desc_edges",
        [
          entry "n.one" "First line\nSecond" "tools.n.one" true [ "NS first\nNS second"; "ignored" ];
          entry "n.two" "  \nlead" "tools.n.two" true [];
          entry "n.three" "trail\n\n\n" "tools.n.three" true [ "" ];
          entry "n.four" "" "tools.n.four" true [];
        ] );
      ( "plural",
        [
          entry "p.a" "a" "tools.p.a" false [];
          entry "p.b" "b" "tools.p.b" false [];
        ] );
    ]
  in
  List.iter
    (fun (name, entries) -> line ("catalog:" ^ name) (codemode_catalog entries))
    catalog_cases
