(* Oracle for the mcp_skill differential: runs the REAL
   lib/mcp_skill.ml with stub Mcp/Instructions/Provider_bedrock
   surfaces (verbatim extracts) and scripted read_skill /
   get_skill, printing the same canonical trace as the SLA
   harness. *)

let add_log s = Instructions.log := !Instructions.log @ [ s ]

(* scripted host *)
let read_table :
    ( string * string * string,
      (Mcp_skill.read_result, [ `Mismatch of string * string | `Failed of string ])
      result )
    Hashtbl.t =
  Hashtbl.create 16

let get_table : (string * string, (Mcp.skill, string) result) Hashtbl.t =
  Hashtbl.create 16

let file_key = function None -> "-" | Some f -> f

let read_skill ~server ~(entry : Mcp.skill) ~file =
  add_log (Printf.sprintf "read(%s|%s|%s)" server entry.uri (file_key file));
  match Hashtbl.find_opt read_table (server, entry.uri, file_key file) with
  | Some r -> r
  | None -> Error (`Failed "no scripted read")

let get_skill ~server ~uri =
  add_log (Printf.sprintf "get(%s|%s)" server uri);
  match Hashtbl.find_opt get_table (server, uri) with
  | Some r -> r
  | None -> Error "no scripted get"

let script_read server uri file result =
  Hashtbl.replace read_table (server, uri, file) result

let script_get server uri result = Hashtbl.replace get_table (server, uri) result

let reset_host () =
  Hashtbl.clear read_table;
  Hashtbl.clear get_table;
  Instructions.log := [];
  Hashtbl.clear Instructions.origin_versions

(* entry builders *)
let fe uri digest : Mcp.skill_file_entry = { uri; digest; size = 0 }

let mk_entry uri frontmatter resources : Mcp.skill =
  { uri; frontmatter = Json.parse_exn frontmatter; resources; raw = Json.Null }

let fm name description =
  Printf.sprintf "{\"name\":%s,\"description\":%s}"
    (Json.to_string (Json.String name))
    (Json.to_string (Json.String description))

let std_entry uri name =
  mk_entry (uri ^ "/SKILL.md") (fm name ("About " ^ name))
    (`Files
       [
         fe (uri ^ "/SKILL.md") "d-manifest";
         fe (uri ^ "/docs/guide.md") "d-guide";
         fe (uri ^ "/scripts/run.sh") "d-run";
       ])

(* canon *)
let served_canon (s : Mcp_skill.served) =
  Printf.sprintf "s(%s|%s|%s|%s|%s|%s|%s)" s.server s.entry.uri s.name
    s.description s.manifest
    (String.concat "," (List.map (fun (f, d) -> f ^ "=" ^ d) s.files))
    s.version

let reason_canon = function
  | Mcp_skill.Dynamic -> "dynamic"
  | Mcp_skill.No_manifest -> "no_manifest"

let parsed_canon = function
  | Mcp_skill.Served s -> served_canon s
  | Mcp_skill.Rejected { server; uri; reason } ->
      Printf.sprintf "rej(%s|%s|%s)" server uri (reason_canon reason)

let record_canon (r : Instructions.skill) =
  Printf.sprintf "r(%s|%s|%s|%s|%s|%s|%s)" r.id r.name
    (Option.value r.description ~default:"-")
    r.path r.content
    (String.concat "," (List.map (fun (f, d) -> f ^ "=" ^ d) r.files))
    (Option.value r.origin_server ~default:"-")

let sorted_pairs table =
  Hashtbl.fold (fun k v acc -> (k, v) :: acc) table []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

let state_canon (reg : Mcp_skill.registry) =
  Printf.sprintf
    "listed=[%s] confirmed=[%s] reg=[%s] cache=[%s] origin=[%s] log=[%s]"
    (String.concat ";" (List.map (fun (s : Mcp_skill.served) -> s.version) reg.listed))
    (String.concat ";" (List.map (fun (s : Mcp_skill.served) -> s.entry.uri) reg.confirmed))
    (String.concat ";"
       (List.map (fun (k, v) -> k ^ "=" ^ v) (sorted_pairs reg.registered)))
    (String.concat ";"
       (List.map fst (sorted_pairs reg.cache)))
    (String.concat ";"
       (List.map (fun (k, v) -> k ^ "=" ^ v)
          (sorted_pairs Instructions.origin_versions)))
    (String.concat ";" !Instructions.log)

let step label result reg =
  Printf.printf "S %s :: %s :: %s\n" label result (state_canon reg)

let pairs_canon pairs =
  "["
  ^ String.concat ";"
      (List.map (fun ((s : Mcp_skill.served), id) -> s.entry.uri ^ "->" ^ id) pairs)
  ^ "]"

let read_canon = function
  | Ok (r : Mcp_skill.read_result) ->
      Printf.sprintf "ok(body=%s,bytes=%s)"
        (Option.value r.body ~default:"-") r.bytes
  | Error e -> "err(" ^ e ^ ")"

let resolve_canon = function
  | Ok None -> "ok(-)"
  | Ok (Some id) -> "ok(" ^ id ^ ")"
  | Error e -> "err(" ^ e ^ ")"

let () =
  (* sha256 vectors *)
  List.iter
    (fun (label, text) ->
      Printf.printf "SHA %s %s\n" label (Provider_bedrock.sha256_hex text))
    [
      ("empty", "");
      ("abc", "abc");
      ("56", String.make 56 'a');
      ("64", String.make 64 'b');
      ("1000", String.make 1000 'c');
    ];
  (* parse_entry *)
  let p_step label server entry =
    Printf.printf "P %s %s\n" label (parsed_canon (Mcp_skill.parse_entry ~server entry))
  in
  p_step "dynamic" "srv"
    (mk_entry "https://h/skills/x" (fm "x" "d") `Dynamic);
  p_step "std" "srv" (std_entry "https://h/skills/alpha" "alpha");
  p_step "outside-root" "srv"
    (mk_entry "https://h/skills/alpha/SKILL.md" (fm "alpha" "d")
       (`Files
          [
            fe "https://h/skills/alpha/SKILL.md" "m";
            fe "https://h/skills/other/x.md" "o";
            fe "https://h/skills/alphabet/y.md" "p";
          ]));
  p_step "unsafe-paths" "srv"
    (mk_entry "https://h/skills/alpha/SKILL.md" (fm "alpha" "d")
       (`Files
          [
            fe "https://h/skills/alpha/SKILL.md" "m";
            fe "https://h/skills/alpha/../secret" "s1";
            fe "https://h/skills/alpha/a//b" "s2";
            fe "https://h/skills/alpha/%2e%2e/x" "s3";
            fe "https://h/skills/alpha/a%2Fb" "s4";
            fe "https://h/skills/alpha/back\\slash" "s5";
            fe "https://h/skills/alpha/q?x" "s6";
            fe "https://h/skills/alpha/ok%20name.md" "s7";
            fe "https://h/skills/alpha//abs" "s8";
          ]));
  p_step "no-manifest" "srv"
    (mk_entry "https://h/skills/alpha/SKILL.md" (fm "alpha" "d")
       (`Files [ fe "https://h/skills/alpha/readme.md" "r" ]));
  p_step "manifest-only" "srv"
    (mk_entry "https://h/skills/alpha/SKILL.md" (fm "alpha" "d")
       (`Files [ fe "https://h/skills/alpha/SKILL.md" "m" ]));
  p_step "fm-missing" "srv"
    (mk_entry "https://h/skills/alpha/SKILL.md" "{}"
       (`Files [ fe "https://h/skills/alpha/SKILL.md" "m" ]));
  p_step "fm-nonstring" "srv"
    (mk_entry "https://h/skills/alpha/SKILL.md" "{\"name\":3,\"description\":[1]}"
       (`Files [ fe "https://h/skills/alpha/SKILL.md" "m" ]));
  p_step "fm-nonobject" "srv"
    (mk_entry "https://h/skills/alpha/SKILL.md" "[1]"
       (`Files [ fe "https://h/skills/alpha/SKILL.md" "m" ]));
  p_step "no-slash-uri" "srv"
    (mk_entry "SKILL.md" (fm "x" "d")
       (`Files [ fe "SKILL.md" "m"; fe "docs/a.md" "a" ]));
  p_step "dup-manifest" "srv"
    (mk_entry "https://h/skills/alpha/SKILL.md" (fm "alpha" "d")
       (`Files
          [
            fe "https://h/skills/alpha/SKILL.md" "first";
            fe "https://h/skills/alpha/SKILL.md" "second";
          ]));
  p_step "version-sort" "srv"
    (mk_entry "https://h/skills/alpha/SKILL.md" (fm "alpha" "d")
       (`Files
          [
            fe "https://h/skills/alpha/z.md" "z";
            fe "https://h/skills/alpha/SKILL.md" "m";
            fe "https://h/skills/alpha/a.md" "a";
          ]));
  (* accept *)
  let accepted =
    Mcp_skill.accept
      [
        ("s1", std_entry "https://h/skills/alpha" "alpha");
        ("s1", mk_entry "https://h/skills/dyn/SKILL.md" (fm "dyn" "d") `Dynamic);
        ("s2", std_entry "https://h2/skills/beta" "beta");
        ( "s2",
          mk_entry "https://h2/skills/none" (fm "none" "d")
            (`Files [ fe "https://h2/skills/none/x.md" "x" ]) );
      ]
  in
  Printf.printf "A mixed served=[%s] rej=[%s]\n"
    (String.concat ";" (List.map served_canon (fst accepted)))
    (String.concat ";"
       (List.map
          (fun (server, uri, reason) ->
            Printf.sprintf "rej(%s|%s|%s)" server uri (reason_canon reason))
          (snd accepted)));
  (* label *)
  List.iter
    (fun s -> Printf.printf "L %s -> %s\n" s (Mcp_skill.label s))
    [ "uber/gateway"; "a\\b"; "a/b\\c"; "plain"; "/lead"; "trail/" ];
  (* path_segments *)
  List.iter
    (fun uri ->
      Printf.printf "PS %s -> [%s]\n" uri
        (String.concat "," (Mcp_skill.path_segments uri)))
    [
      "https://h/skills/alpha/SKILL.md";
      "https://h/skills/alpha";
      "skill://x/y/SKILL.md";
      "noscheme/path";
      "https://h/SKILL.md";
      "https://h/a/b/c/";
      "a://b";
    ];
  (* ids *)
  let ids_step label entries =
    let served, _ = Mcp_skill.accept entries in
    Printf.printf "I %s %s\n" label (pairs_canon (Mcp_skill.ids served))
  in
  ids_step "unique"
    [
      ("s1", std_entry "https://h/skills/alpha" "alpha");
      ("s1", std_entry "https://h/skills/beta" "beta");
    ];
  ids_step "same-name"
    [
      ("s1", std_entry "https://h/one/tools" "tools");
      ("s1", std_entry "https://h/two/tools" "tools");
    ];
  ids_step "same-name-deep"
    [
      ("s1", std_entry "https://h/x/a/tools" "tools");
      ("s1", std_entry "https://h/y/a/tools" "tools");
      ("s1", std_entry "https://h/y/b/tools" "tools");
    ];
  ids_step "identical"
    [
      ("s1", std_entry "https://h/skills/tools" "tools");
      ("s1", std_entry "https://h/skills/tools" "tools");
    ];
  ids_step "two-servers"
    [
      ("s1", std_entry "https://h/skills/tools" "tools");
      ("s2", std_entry "https://h/skills/tools" "tools");
    ];
  (* address *)
  List.iter
    (fun value ->
      Printf.printf "AD %s -> %s\n" value
        (match Mcp_skill.address value with
         | None -> "-"
         | Some (server, uri) -> server ^ "|" ^ uri))
    [
      "srv:https://h/skills/x/SKILL.md";
      ":https://h/x/SKILL.md";
      "nocolon";
      "srv:https://h/skills/x";
      "srv:1http://h/x/SKILL.md";
      "srv:a:b/SKILL.md";
      "srv:SKILL.md";
      "srv:HTTPS://h/x/SKILL.md";
      "srv:https://h/x/SKILL.md/extra";
      "a/b:https://h/x/SKILL.md";
    ];
  (* registry *)
  reset_host ();
  let reg =
    Mcp_skill.create ~read_skill ~get_skill
      [
        ("s1", std_entry "https://h/skills/alpha" "alpha");
        ("s1", std_entry "https://h/skills/beta" "beta");
      ]
  in
  step "create" "-" reg;
  step "registrations" (pairs_canon (Mcp_skill.registrations reg)) reg;
  script_read "s1" "https://h/skills/alpha/SKILL.md" "-"
    (Ok { Mcp_skill.body = Some "# Alpha"; bytes = "# Alpha" });
  script_read "s1" "https://h/skills/beta/SKILL.md" "-"
    (Ok { Mcp_skill.body = Some "# Beta"; bytes = "# Beta" });
  step "skills"
    ("[" ^ String.concat ";" (List.map record_canon (Mcp_skill.skills reg)) ^ "]")
    reg;
  step "skills-cached"
    ("[" ^ String.concat ";" (List.map record_canon (Mcp_skill.skills reg)) ^ "]")
    reg;
  let alpha =
    match Mcp_skill.accept [ ("s1", std_entry "https://h/skills/alpha" "alpha") ] with
    | [ s ], _ -> s
    | _ -> failwith "alpha"
  in
  step "read-file"
    (read_canon
       (Mcp_skill.read reg alpha "s1:alpha" "d-guide" (Some "docs/guide.md")))
    reg;
  script_read "s1" "https://h/skills/alpha/SKILL.md" "docs/guide.md"
    (Ok { Mcp_skill.body = Some "guide body"; bytes = "guide body" });
  step "read-file-ok"
    (read_canon
       (Mcp_skill.read reg alpha "s1:alpha" "d-guide" (Some "docs/guide.md")))
    reg;
  step "read-file-cached"
    (read_canon
       (Mcp_skill.read reg alpha "s1:alpha" "d-guide" (Some "docs/guide.md")))
    reg;
  script_read "s1" "https://h/skills/alpha/SKILL.md" "scripts/run.sh"
    (Error (`Mismatch ("digest", "digest mismatch")));
  step "read-mismatch"
    (read_canon
       (Mcp_skill.read reg alpha "s1:alpha" "d-run" (Some "scripts/run.sh")))
    reg;
  script_read "s1" "https://h/skills/alpha/SKILL.md" "other.md"
    (Error (`Failed "transport down"));
  step "read-failed"
    (read_canon
       (Mcp_skill.read reg alpha "s1:alpha" "d-other" (Some "other.md")))
    reg;
  (* skills_changed *)
  step "changed-same"
    (string_of_bool
       (Mcp_skill.skills_changed reg ~server:"s1"
          [
            ("s1", std_entry "https://h/skills/alpha" "alpha");
            ("s1", std_entry "https://h/skills/beta" "beta");
          ]))
    reg;
  step "changed-new"
    (string_of_bool
       (Mcp_skill.skills_changed reg ~server:"s1"
          [
            ("s1", std_entry "https://h/skills/alpha" "alpha");
            ("s1", std_entry "https://h/skills/gamma" "gamma");
          ]))
    reg;
  step "changed-empty"
    (string_of_bool (Mcp_skill.skills_changed reg ~server:"s1" []))
    reg;
  step "changed-other-server"
    (string_of_bool
       (Mcp_skill.skills_changed reg ~server:"s9"
          [ ("s9", std_entry "https://h9/skills/x" "x") ]))
    reg;
  (* unsafe id + duplicate id registrations *)
  reset_host ();
  let reg2 =
    Mcp_skill.create ~read_skill ~get_skill
      [
        ("s1", mk_entry "https://h/skills/weird/SKILL.md" (fm "a/b" "d")
           (`Files [ fe "https://h/skills/weird/SKILL.md" "m" ]));
        ("s1", std_entry "https://h/skills/ok" "ok");
      ]
  in
  step "registrations-unsafe" (pairs_canon (Mcp_skill.registrations reg2)) reg2;
  script_read "s1" "https://h/skills/ok/SKILL.md" "-"
    (Error (`Failed "cannot load"));
  step "skills-read-error"
    ("[" ^ String.concat ";" (List.map record_canon (Mcp_skill.skills reg2)) ^ "]")
    reg2;
  (* resolve *)
  reset_host ();
  let reg3 =
    Mcp_skill.create ~read_skill ~get_skill
      [ ("s1", std_entry "https://h/skills/alpha" "alpha") ]
  in
  step "resolve-not-address"
    (resolve_canon (Mcp_skill.resolve reg3 "alpha")) reg3;
  step "resolve-listed"
    (resolve_canon (Mcp_skill.resolve reg3 "s1:https://h/skills/alpha/SKILL.md"))
    reg3;
  script_get "s1" "https://h/skills/delta/SKILL.md"
    (Ok (std_entry "https://h/skills/delta" "delta"));
  step "resolve-confirm"
    (resolve_canon (Mcp_skill.resolve reg3 "s1:https://h/skills/delta/SKILL.md"))
    reg3;
  step "resolve-confirmed-again"
    (resolve_canon (Mcp_skill.resolve reg3 "s1:https://h/skills/delta/SKILL.md"))
    reg3;
  script_get "s1" "https://h/skills/ghost/SKILL.md" (Error "not found");
  step "resolve-get-error"
    (resolve_canon (Mcp_skill.resolve reg3 "s1:https://h/skills/ghost/SKILL.md"))
    reg3;
  script_get "s1" "https://h/skills/dyn/SKILL.md"
    (Ok (mk_entry "https://h/skills/dyn/SKILL.md" (fm "dyn" "d") `Dynamic));
  step "resolve-get-dynamic"
    (resolve_canon (Mcp_skill.resolve reg3 "s1:https://h/skills/dyn/SKILL.md"))
    reg3;
  script_get "s1" "https://h/skills/req/SKILL.md"
    (Ok (std_entry "https://h/skills/other" "other"));
  step "resolve-get-different-uri"
    (resolve_canon (Mcp_skill.resolve reg3 "s1:https://h/skills/req/SKILL.md"))
    reg3;
  step "registrations-final" (pairs_canon (Mcp_skill.registrations reg3)) reg3;
  print_endline "END"
