(* Differential oracle for codemode: runs the real
   lib/codemode.ml (oracle_src copy) against its dependency
   surfaces (real lib/json.ml copy; Message.json type,
   Tui_util.utf8_*, Instructions.make_source verbatim slices)
   and prints one escaped line per case; the SLA harness
   mirrors it case for case. *)
open Codemode

let show s = Printf.sprintf "%S" s
let show_list xs = "[" ^ String.concat "," (List.map show xs) ^ "]"
let show_bool b = if b then "true" else "false"
let show_opt = function None -> "none" | Some s -> "some:" ^ show s

let rec show_json_t = function
  | Json.Null -> "null"
  | Json.Bool b -> "bool:" ^ show_bool b
  | Json.Number n -> "num:" ^ show n
  | Json.String s -> "str:" ^ show s
  | Json.Array items ->
      "arr:[" ^ String.concat "," (List.map show_json_t items) ^ "]"
  | Json.Object fields ->
      "obj:{"
      ^ String.concat ","
          (List.map (fun (k, v) -> show k ^ "=" ^ show_json_t v) fields)
      ^ "}"

let rec show_msg_json = function
  | Message.Null -> "null"
  | Message.Bool b -> "bool:" ^ show_bool b
  | Message.Int i -> "int:" ^ string_of_int i
  | Message.Float f -> "float:" ^ Printf.sprintf "%g" f
  | Message.String s -> "str:" ^ show s
  | Message.Array items ->
      "arr:[" ^ String.concat "," (List.map show_msg_json items) ^ "]"
  | Message.Object fields ->
      "obj:{"
      ^ String.concat ","
          (List.map (fun (k, v) -> show k ^ "=" ^ show_msg_json v) fields)
      ^ "}"

let show_block b =
  let tag =
    match b with
    | Block_tool _ -> "tool"
    | Block_namespace _ -> "namespace"
    | Block_unlisted _ -> "unlisted"
    | Block_other _ -> "other"
    | Block_more _ -> "more"
  in
  let path =
    match b with
    | Block_tool (p, _) | Block_namespace (p, _) | Block_unlisted (p, _) ->
        show_list p
    | Block_other _ | Block_more _ -> "[]"
  in
  tag ^ ":" ^ path ^ ":" ^ show (block_text b) ^ ":key=" ^ show (block_key b)

let show_blocks bs = "[" ^ String.concat ";" (List.map show_block bs) ^ "]"

let show_catalog c =
  "header=" ^ show c.header ^ " blocks=" ^ show_blocks c.blocks

let tool name description signature pinned order : catalog_tool =
  { name; description; signature; pinned; order }

let ns name description tools : entry = Namespace { name; description; tools }
let et t : entry = Tool t

let () =
  (* model-policy *)
  Printf.printf "full_hidden=%s\n" (show_list full_codemode_hidden);
  let patch_cases =
    [
      ("gpt-5", "gpt-5");
      ("openai", "gpt-4o");
      ("gpt-oss-120b", "x");
      ("x", "GPT-5-OSS");
      ("claude", "sonnet");
      ("gpt-", "");
      ("", "gpt-");
      ("agpt-4x", "gpt-5");
      ("GPT-5", "oss");
      ("", "");
    ]
  in
  List.iter
    (fun (id, model_id) ->
      Printf.printf "uses_patch:%s|%s=%s\n" (show id) (show model_id)
        (show_bool (uses_patch ~id ~model_id)))
    patch_cases;
  let hidden_cases =
    [
      (None, true, false);
      (None, false, false);
      (None, true, true);
      (None, false, true);
      (Some ("gpt-5", "gpt-5"), true, false);
      (Some ("gpt-5", "gpt-5"), false, true);
      (Some ("claude", "sonnet"), true, true);
      (Some ("gpt-4o", "gpt-4o"), false, false);
    ]
  in
  List.iter
    (fun (model, websearch, full_codemode) ->
      Printf.printf "hidden:%s|%s|%s=%s\n"
        (match model with
        | None -> "none"
        | Some (a, b) -> show a ^ "," ^ show b)
        (show_bool websearch) (show_bool full_codemode)
        (show_list (model_tools_hidden ?model ~websearch ~full_codemode ())))
    hidden_cases;
  (* mode / extensions / descriptions *)
  Printf.printf "plain_mode=%s,%s,%s,%s\n" (show_bool plain_mode.full)
    (show_bool plain_mode.agents) (show_bool plain_mode.repl)
    (show_bool plain_mode.subagent);
  List.iter
    (fun (full, agents, repl, subagent) ->
      let mode = { full; agents; repl; subagent } in
      Printf.printf "extensions:%s,%s,%s,%s=%s\n" (show_bool full)
        (show_bool agents) (show_bool repl) (show_bool subagent)
        (show_list (run_extensions mode)))
    [
      (false, false, false, false);
      (true, false, false, false);
      (false, true, false, false);
      (true, true, true, true);
      (false, false, true, true);
    ];
  List.iter
    (fun agents ->
      List.iter
        (fun full ->
          List.iter
            (fun repl ->
              List.iter
                (fun wait ->
                  Printf.printf "desc:%s,%s,%s,%s=%s\n" (show_bool agents)
                    (show_bool full) (show_bool repl) (show_bool wait)
                    (show
                       (execute_description_with_agents ~agents ~full ~repl
                          ~wait)))
                [ false; true ])
            [ false; true ])
        [ false; true ])
    [ false; true ];
  List.iter
    (fun (full, repl, wait) ->
      Printf.printf "desc_plain:%s,%s,%s=%s\n" (show_bool full)
        (show_bool repl) (show_bool wait)
        (show (execute_description ~full ~repl ~wait)))
    [ (true, true, true); (false, false, false) ];
  Printf.printf "timeout_desc=%s\n" (show full_input_timeout_description);
  Printf.printf "background_desc=%s\n" (show full_input_background_description);
  Printf.printf "qualified_none=%s\n" (show (qualified_name "read"));
  Printf.printf "qualified_ns=%s\n"
    (show (qualified_name ~namespace:"github" "get_issue"));
  Printf.printf "qualified_empty_ns=%s\n"
    (show (qualified_name ~namespace:"" "x"));
  let registry =
    [
      ("read", "read");
      ("github_get_issue", "github.get_issue");
      ("weird", "ns.tool-name");
      ("a_b", "a.b");
      ("a.b", "other");
      ("dup", "first");
      ("dup", "second");
    ]
  in
  List.iter
    (fun name ->
      Printf.printf "find:%s=%s\n" (show name)
        (match find_tool registry name with
        | None -> "none"
        | Some (id, reg) -> show id ^ "," ^ show reg))
    [
      "read";
      "github.get_issue";
      "github_get_issue";
      "ns.tool-name";
      "a.b";
      "a_b";
      "dup";
      "missing";
      "";
      "other";
    ];
  Printf.printf "find_empty=%s\n"
    (match find_tool [] "x" with None -> "none" | Some _ -> "some");
  (* catalog primitives *)
  List.iter
    (fun s ->
      Printf.printf "ident:%s=%s\n" (show s) (show_bool (identifier_segment s)))
    [ ""; "a"; "_x"; "$x"; "9x"; "a-b"; "aB09_$"; "a b"; "a.b"; "\xc3\xa9" ];
  List.iter
    (fun p ->
      Printf.printf "tool_expr:%s=%s\n" (show p) (show (tool_expression p)))
    [
      "read";
      "github.get_issue";
      "ns.tool-name";
      "a.9lives.b";
      "";
      "a..b";
      ".a";
      "a.";
      "x.\"quoted\"";
      "x.back\\slash";
      "x.tab\there";
      "x.new\nline";
      "x.\x01\x7f\x80";
    ];
  Printf.printf "search_signature=%s\n" (show search_signature);
  Printf.printf "header=%s\n" (show header);
  List.iter
    (fun s -> Printf.printf "trim:%s=%s\n" (show s) (show (trim s)))
    [ ""; " "; "  a  "; "\t\n\r a b \r\n\t"; "a"; "\x0ba\x0c" ];
  List.iter
    (fun s -> Printf.printf "trim_end:%s=%s\n" (show s) (show (trim_end s)))
    [ ""; "a  "; "a\t\r"; "a\n"; "a \n "; "   " ];
  let listing_cases =
    [
      (`Tool, [ "read" ], "read(path)", Some "Read a file. More.", "");
      (`Tool, [ "ns"; "read" ], "read(path)", Some "Read.\nSecond line  \n\nFourth", "");
      (`Namespace, [ "github" ], "github", Some "GitHub tools", " (more: search)");
      (`Namespace, [ "a"; "b" ], "a.b", None, "");
      (`Tool, [ "x" ], "x()", Some "", "");
      (`Tool, [ "x" ], "x()", None, "");
      (`Tool, [ "x" ], "x()", Some "   \n  ", "");
      (`Tool, [ "x" ], "x()", Some "\nFirst after blank", "");
      (`Namespace, [], "root", Some "Root desc", "");
    ]
  in
  List.iter
    (fun (tag, path, head, description, suffix) ->
      Printf.printf "listing:%s=%s\n"
        (match tag with `Tool -> "tool" | `Namespace -> "ns")
        (show_block (listing tag path head description suffix)))
    listing_cases;
  List.iter
    (fun s ->
      Printf.printf "sentence:%s=%s\n" (show s) (show (sentence_of s)))
    [
      "";
      "One. Two.";
      "One!Two";
      "One? Two";
      "No end";
      "  Trimmed. Rest";
      "First line\nSecond. Third";
      "a.b c";
      ".";
      "End.";
      "Tab.\tNext";
    ];
  List.iter
    (fun n ->
      Printf.printf "token_est:%d=%d\n" n
        (token_estimate (String.make n 'x')))
    [ 0; 1; 2; 3; 4; 5; 6; 7; 8; 9; 10; 100; 101 ];
  Printf.printf "other_budget=%d\n" other_budget;
  let other_cases =
    [
      [];
      [ tool "b_tool" "Bee. More" "b()" false 2; tool "a_tool" "Ay" "a()" false 1 ];
      [ tool "x" "" "x()" false 0 ];
      [
        tool "big1" (String.make 4000 'a' ^ ".") "big1()" false 0;
        tool "small" "Small." "s()" false 1;
      ];
      [
        tool "t1" (String.make 3000 'a') "t1()" false 0;
        tool "t2" (String.make 3000 'b') "t2()" false 1;
        tool "t3" "Tiny." "t3()" false 2;
      ];
      [
        tool "zeta" "Z." "z()" false 0;
        tool "alpha" "A." "a()" false 0;
        tool "mid" "M." "m()" false 0;
      ];
    ]
  in
  List.iteri
    (fun i tools ->
      Printf.printf "other_blocks:%d=%s\n" i (show_blocks (other_blocks tools)))
    other_cases;
  Printf.printf "by_name=%d,%d,%d\n" (by_name "a" "b") (by_name "b" "a")
    (by_name "a" "a");
  let nested =
    ns "outer" None
      [
        et (tool "deep" "Deep." "deep()" true 0);
        ns "inner" (Some "Inner ns")
          [ et (tool "leaf" "Leaf." "leaf()" false 0) ];
        ns "empty" None [];
        ns "hollow" (Some "Hollow") [ ns "void" None [] ];
      ]
  in
  Printf.printf "entry_name_tool=%s\n"
    (show (entry_name (et (tool "t" "" "" false 0))));
  Printf.printf "entry_name_ns=%s\n" (show (entry_name nested));
  Printf.printf "has_tools_nested=%s\n" (show_bool (has_tools nested));
  Printf.printf "has_tools_empty=%s\n" (show_bool (has_tools (ns "e" None [])));
  Printf.printf "has_tools_tool=%s\n"
    (show_bool (has_tools (et (tool "t" "" "" false 0))));
  List.iter
    (fun d ->
      Printf.printf "described:%s=%s\n" (show_opt d) (show_bool (described d)))
    [ None; Some ""; Some "  "; Some " x " ];
  let folded_tools =
    match nested with Namespace { tools; _ } -> folded tools | Tool _ -> []
  in
  Printf.printf "folded=%s\n"
    (show_list (List.map (fun (t : catalog_tool) -> t.name) folded_tools));
  List.iter
    (fun tools ->
      Printf.printf "more_suffix=%s\n" (show (more_suffix tools)))
    [
      [];
      [ tool "a" "" "" true 0 ];
      [ tool "a" "" "" false 0 ];
      [ tool "a" "" "" true 0; tool "b" "" "" false 0 ];
    ];
  Printf.printf "namespace_blocks_nested=%s\n"
    (show_blocks (namespace_blocks [] nested));
  Printf.printf "namespace_blocks_parent=%s\n"
    (show_blocks (namespace_blocks [ "root" ] nested));
  Printf.printf "namespace_blocks_tool=%s\n"
    (show_blocks (namespace_blocks [] (et (tool "t" "" "" true 0))));
  (* build_catalog + render *)
  let inventories =
    [
      [];
      [ et (tool "read" "Read file." "read(path)" true 0) ];
      [
        et (tool "zeta" "Zed." "zeta()" false 5);
        et (tool "alpha" "Alpha. More" "alpha()" true 1);
        et (tool "mid" "Mid." "mid()" false 3);
      ];
      [
        ns "github" (Some "GitHub")
          [
            et (tool "get_issue" "Get issue." "get_issue(id)" true 0);
            et (tool "list" "List." "list()" false 1);
          ];
        et (tool "read" "Read." "read()" true 0);
        ns "bare" None
          [ et (tool "hidden_tool" "Hidden." "hidden()" true 0) ];
      ];
      [
        ns "a" None
          [
            ns "b" (Some "Bee")
              [ et (tool "c" "Cee." "c()" true 0) ];
            et (tool "d" "Dee." "d()" true 0);
          ];
      ];
      [
        et (tool "same" "First." "same()" false 2);
        et (tool "same" "Second." "same()" false 1);
        et (tool "aaa" "A." "aaa()" false 1);
      ];
    ]
  in
  List.iteri
    (fun i inventory ->
      let catalog = build_catalog inventory in
      Printf.printf "build:%d=%s\n" i (show_catalog catalog);
      Printf.printf "render:%d=%s\n" i (show (render_catalog catalog)))
    inventories;
  (* instructions render/update primitives *)
  Printf.printf "empty_catalog_text=%s\n" (show empty_catalog_text);
  Printf.printf "removed_text=%s\n" (show removed_text);
  List.iter
    (fun b ->
      Printf.printf "standalone:%s=%s\n" (show_block b)
        (show_bool (standalone b)))
    [
      Block_tool ([ "a" ], "t");
      Block_tool ([ "a"; "b" ], "t");
      Block_namespace ([ "a" ], "t");
      Block_unlisted ([ "a" ], "t");
      Block_other "t";
      Block_more "t";
    ];
  Printf.printf "section_empty=%s\n" (show_list (section "T" ""));
  Printf.printf "section_full=%s\n" (show_list (section "T" "body"));
  Printf.printf "render_empty=%s\n"
    (show (render_catalog { header = "H"; blocks = [] }));
  Printf.printf "render_ns_only=%s\n"
    (show
       (render_catalog
          { header = "H"; blocks = [ Block_namespace ([ "a" ], "- a") ] }));
  List.iter
    (fun s -> Printf.printf "dedent2:%s=%s\n" (show s) (show (dedent2 s)))
    [ ""; "  a"; " a"; "    a"; "  a\n  b\nc"; "  " ];
  let cat header blocks : catalog = { header; blocks } in
  let update_cases =
    [
      (cat "H" [], cat "H" []);
      (cat "H" [], cat "H" [ Block_tool ([ "a" ], "- a()") ]);
      (cat "H" [ Block_tool ([ "a" ], "- a()") ], cat "H" []);
      ( cat "H1" [ Block_tool ([ "a" ], "- a()") ],
        cat "H2" [ Block_tool ([ "a" ], "- a()") ] );
      ( cat "H" [ Block_tool ([ "a" ], "- a()") ],
        cat "H" [ Block_tool ([ "a" ], "- a()") ] );
      ( cat "H" [ Block_tool ([ "a" ], "- a()") ],
        cat "H"
          [ Block_tool ([ "a" ], "- a(x)"); Block_tool ([ "b" ], "- b()") ] );
      ( cat "H"
          [ Block_tool ([ "a" ], "- a()"); Block_tool ([ "b" ], "- b()") ],
        cat "H" [ Block_tool ([ "a" ], "- a()") ] );
      ( cat "H"
          [
            Block_namespace ([ "gh" ], "- gh");
            Block_tool ([ "gh"; "get" ], "  - get()");
            Block_tool ([ "read" ], "- read()");
          ],
        cat "H" [ Block_tool ([ "read" ], "- read()") ] );
      ( cat "H"
          [
            Block_namespace ([ "gh" ], "- gh");
            Block_namespace ([ "gh"; "sub" ], "  - gh.sub");
            Block_tool ([ "gh"; "sub"; "x" ], "  - x()");
          ],
        cat "H" [ Block_namespace ([ "gh" ], "- gh") ] );
      ( cat "H"
          [
            Block_other "Other tools:";
            Block_unlisted ([ "a" ], "- tools.a");
            Block_unlisted ([ "b" ], "- tools.b");
            Block_more "More tools";
          ],
        cat "H"
          [
            Block_other "Other tools:";
            Block_unlisted ([ "a" ], "- tools.a // changed");
            Block_unlisted ([ "c" ], "- tools.c");
          ] );
      ( cat "H"
          [
            Block_other "Other tools:";
            Block_unlisted ([ "a" ], "- tools.a");
          ],
        cat "H" [ Block_tool ([ "a" ], "- a()") ] );
      ( cat "H" [ Block_tool ([ "a" ], "- a()") ],
        cat "H"
          [
            Block_tool ([ "a" ], "- a()");
            Block_other "Other tools:";
            Block_unlisted ([ "b" ], "- tools.b");
            Block_more "More tools";
          ] );
      ( cat "H"
          [
            Block_namespace ([ "gh" ], "- gh");
            Block_namespace ([ "gh"; "sub" ], "  - gh.sub");
          ],
        cat "H" [] );
      ( cat "H"
          (List.init 20 (fun i ->
               Block_tool ([ "t" ^ string_of_int i ], "- t()"))),
        cat "H" [ Block_tool ([ "only" ], "- only()") ] );
    ]
  in
  List.iteri
    (fun i (previous, current) ->
      Printf.printf "update:%d=%s\n" i
        (show_opt (update_catalog previous current)))
    update_cases;
  (* catalog JSON + instructions source *)
  Printf.printf "instructions_key=%s\n" (show instructions_key);
  let sample_catalog =
    build_catalog
      [
        et (tool "read" "Read." "read()" true 0);
        et (tool "other_tool" "Other." "other()" false 1);
        ns "gh" (Some "GitHub") [ et (tool "get" "Get." "get()" true 0) ];
      ]
  in
  List.iter
    (fun b ->
      Printf.printf "block_json:%s=%s\n" (show_block b)
        (show_json_t (block_to_json b)))
    sample_catalog.blocks;
  Printf.printf "catalog_json=%s\n" (show_json_t (catalog_to_json sample_catalog));
  let json_cases =
    [
      Json.Object
        [
          ("_tag", Json.String "tool");
          ("path", Json.Array [ Json.String "a"; Json.String "b" ]);
          ("text", Json.String "t");
        ];
      Json.Object
        [ ("_tag", Json.String "other"); ("text", Json.String "o") ];
      Json.Object
        [
          ("_tag", Json.String "more");
          ("path", Json.Array []);
          ("text", Json.String "m");
        ];
      Json.Object
        [
          ("_tag", Json.String "unlisted");
          ("path", Json.Array [ Json.String "a"; Json.Number "1" ]);
          ("text", Json.String "t");
        ];
      Json.Object [ ("_tag", Json.String "bogus"); ("text", Json.String "t") ];
      Json.Object [ ("_tag", Json.String "tool"); ("text", Json.String "t") ];
      Json.Object [ ("text", Json.String "t") ];
      Json.String "nope";
      Json.Object
        [
          ("text", Json.String "first");
          ("text", Json.String "second");
          ("_tag", Json.String "other");
        ];
    ]
  in
  List.iteri
    (fun i v ->
      Printf.printf "block_of_json:%d=%s\n" i
        (match block_of_json v with
        | None -> "none"
        | Some b -> show_block b))
    json_cases;
  let catalog_json_cases =
    [
      catalog_to_json sample_catalog;
      Json.Object [ ("header", Json.String "H"); ("blocks", Json.Array []) ];
      Json.Object [ ("header", Json.String "H") ];
      Json.Object
        [
          ("header", Json.Number "1");
          ("blocks", Json.Array []);
        ];
      Json.Object
        [
          ("header", Json.String "H");
          ("blocks", Json.Array [ Json.String "x" ]);
        ];
      Json.Null;
    ]
  in
  List.iteri
    (fun i v ->
      Printf.printf "catalog_of_json:%d=%s\n" i
        (match catalog_of_json v with
        | None -> "none"
        | Some c -> show_catalog c))
    catalog_json_cases;
  let source_some =
    instructions_source (Some [ et (tool "read" "Read." "read()" true 0) ])
  in
  let source_none = instructions_source None in
  Printf.printf "source_key=%s\n" (show source_some.Instructions.source_key);
  let show_observed = function
    | Instructions.Observed_value v -> "value:" ^ show_json_t v
    | Instructions.Observed_unavailable -> "unavailable"
    | Instructions.Observed_removed -> "removed"
  in
  Printf.printf "source_read_some=%s\n" (show_observed (source_some.read ()));
  Printf.printf "source_read_none=%s\n" (show_observed (source_none.read ()));
  let stored = catalog_to_json sample_catalog in
  Printf.printf "source_initial=%s\n" (show_opt (source_some.initial stored));
  Printf.printf "source_initial_bad=%s\n"
    (show_opt (source_some.initial Json.Null));
  Printf.printf "source_changed_same=%s\n"
    (show_opt (source_some.changed stored stored));
  Printf.printf "source_changed_bad_prev=%s\n"
    (show_opt (source_some.changed Json.Null stored));
  Printf.printf "source_changed_bad_cur=%s\n"
    (show_opt (source_some.changed stored Json.Null));
  Printf.printf "source_removed=%s\n" (show_opt (source_some.removed stored));
  Printf.printf "source_removed_bad=%s\n"
    (show_opt (source_some.removed Json.Null));
  (* input blocks *)
  List.iter
    (fun s -> Printf.printf "strip_cr:%s=%s\n" (show s) (show (strip_cr s)))
    [ ""; "a"; "a\r"; "a\r\r"; "\r" ];
  let input_cases =
    [
      "";
      "let x = 1";
      "// @input: readme <<'END'\nhello\nworld\nEND\nlet y = inputs.readme";
      "// @input: a <<EOF\nbody\nEOF";
      "  //   @input:   a   <<   \"TAG\"  \nbody\nTAG\ncode";
      "// @input: a <<'END'\nno close";
      "code first\n// @input: a <<'END'\nno close";
      "// @input: a <<'END'\nx\nEND\n// @input: a <<'END'\ny\nEND";
      "// @input: a <<'END'\nEND\ncode";
      "// @input: a <<'END'\n\n\nEND";
      "// @input: a <<'END'\r\nline1\r\nline2\r\nEND\r\ncode";
      "// @input: _a$1 <<'T2'\nbody\nT2";
      "// @input: 9bad <<'END'\nbody\nEND";
      "// @input: a <<'9TAG'\nbody\n9TAG";
      "//@input:a<<END\nbody\nEND";
      "// @input: a <<'END' extra\nbody\nEND";
      "// @input: a <<'END\"\nbody\nEND";
      "// @input: a <<END'\nbody\nEND";
      "text\nEND\n// @input: a <<'END'\nbody\nEND";
      "// @input: a <<'END'\nbody\nEND\nEND";
      "// @input: a <<'A'\nx\nA\n// @input: b <<'B'\ny\nB\nrun";
      "  \n\t\n// @input: a <<'END'\nbody\nEND";
      "// comment\n// @input: a <<'END'\nbody\nEND";
      "// @input: a <<'END'\n// @input: b <<'B'\nEND";
      "code\n// @input: late <<'END'\nbody\nEND\nmore";
    ]
  in
  List.iteri
    (fun i source ->
      let result =
        match parse_input_blocks source with
        | Error e ->
            "error:" ^ show e.kind ^ "," ^ show e.message ^ ","
            ^ string_of_int e.line ^ "," ^ string_of_int e.column
        | Ok parsed ->
            "ok:code=" ^ show parsed.code ^ " inputs="
            ^ (match parsed.inputs with
              | None -> "none"
              | Some pairs ->
                  "["
                  ^ String.concat ","
                      (List.map (fun (k, v) -> show k ^ "=" ^ show v) pairs)
                  ^ "]")
            ^ " collision="
            ^ (match parsed.collision with
              | None -> "none"
              | Some (line, opener) ->
                  string_of_int line ^ "," ^ string_of_int opener)
      in
      Printf.printf "inputs:%d=%s\n" i result)
    input_cases;
  let explain_cases =
    [
      ( "// @input: a <<'END'\nbody\nEND\nEND",
        { kind = "ParseError"; message = "SyntaxError: boom"; line = 4; column = 1 } );
      ( "// @input: a <<'END'\nbody\nEND\nEND",
        {
          kind = "ParseError";
          message = "SyntaxError: boom.\n    at <program>:4:1";
          line = 4;
          column = 1;
        } );
      ( "// @input: a <<'END'\nbody\nEND\nEND",
        { kind = "Other"; message = "boom"; line = 4; column = 1 } );
      ( "plain code",
        { kind = "ParseError"; message = "boom"; line = 1; column = 1 } );
      ( "// @input: a <<'END'\nbody\nEND\nEND",
        { kind = "ParseError"; message = ""; line = 4; column = 1 } );
    ]
  in
  List.iteri
    (fun i (source, error) ->
      let parsed =
        match parse_input_blocks source with Ok p -> p | Error _ -> assert false
      in
      let explained = explain_input_error parsed error in
      Printf.printf "explain:%d=%s,%s,%d,%d\n" i (show explained.kind)
        (show explained.message) explained.line explained.column)
    explain_cases;
  (* api *)
  Printf.printf "api_unavailable=%s\n" (show api_unavailable_message);
  Printf.printf "api_disabled=%s\n" (show api_disabled_message);
  List.iter
    (fun raw ->
      Printf.printf "api_path:%s=%s\n" (show raw)
        (match api_path raw with
        | Ok p -> "ok:" ^ show p
        | Error e -> "error:" ^ show e))
    [
      "opencode:///api/session";
      "opencode:///api/session?x=1#frag";
      "opencode:///api/session#frag?x=1";
      "opencode:///api/";
      "opencode:///api";
      "opencode://api/session";
      "opencode:///other";
      "https://example.com/api/session";
      "";
      "opencode:///";
      "opencode:///api/a\"b";
    ];
  (* agents *)
  Printf.printf "agents_metadata_key=%s\n" (show agents_metadata_key);
  Printf.printf "agents_output_tool=%s\n" (show agents_output_tool);
  Printf.printf "agents_removed=%s\n" (show agents_removed_text);
  let obj fields = Message.Object fields in
  let str s = Message.String s in
  let display_cases =
    [
      ("agent.start", [ obj [ ("label", str "L"); ("agent", str "explore"); ("model", str "m") ] ]);
      ("agent.start", [ obj [ ("agent", str "explore") ] ]);
      ("agent.start", []);
      ("agent.start", [ str "notobject" ]);
      ("agent.start", [ obj [ ("label", Message.Int 3); ("model", str "m") ] ]);
      ("agent", [ str "do it"; obj [ ("label", str "L"); ("agent", str "explore"); ("model", str "m"); ("schema", obj []) ] ]);
      ("llm", [ str "prompt"; obj [ ("agent", str "ignored"); ("model", str "m") ] ]);
      ("agent", [ str (String.make 201 'x') ]);
      ("agent", [ str (String.make 200 'x') ]);
      ("agent", [ str (String.concat "" (List.init 201 (fun _ -> "\xc3\xa9"))) ]);
      ("agent", [ str (String.make 199 'x' ^ "\xff\xfe") ]);
      ("agent", []);
      ("agent", [ Message.Int 1; obj [ ("schema", Message.Null) ] ]);
      ("worker", [ str "p"; obj [ ("label", str "L") ] ]);
    ]
  in
  List.iteri
    (fun i (name, args) ->
      Printf.printf "agents_display:%d=%s\n" i
        (show_msg_json (Message.Object (agents_display name args))))
    display_cases;
  (* result formatting *)
  let float_cases =
    [
      0.0; -0.0; 1.0; 1.5; -2.25; 100000.0; 1000000.0; 1234567.0; 0.0001;
      0.00001; 1e20; 1.23456789; 999999.5; 2.5e-5; infinity; neg_infinity;
      nan; Int64.float_of_bits 0xfff8000000000000L;
      Int64.float_of_bits 1L; Int64.float_of_bits 0x7fefffffffffffffL;
      3.14159265358979; 1e-7; 123.456e15;
    ]
  in
  List.iteri
    (fun i f ->
      Printf.printf "json_compact_float:%d=%s\n" i
        (show (json_compact (Message.Float f))))
    float_cases;
  let compact_cases =
    [
      Message.Null;
      Message.Bool true;
      Message.Bool false;
      Message.Int 0;
      Message.Int (-42);
      Message.String "hi \"there\" \\ \n\t\r\x08\x01\x7f\x80";
      Message.Array [];
      Message.Array [ Message.Int 1; Message.String "x"; Message.Null ];
      Message.Object [];
      Message.Object
        [ ("a", Message.Int 1); ("b\"c", Message.Array [ Message.Bool false ]) ];
      Message.Array [ Message.Object [ ("deep", Message.Array [ Message.Int 9 ]) ] ];
    ]
  in
  List.iteri
    (fun i v ->
      Printf.printf "json_compact:%d=%s\n" i (show (json_compact v)))
    compact_cases;
  let call tool status input : execute_call = { tool; status; input } in
  List.iteri
    (fun i (c, limit) ->
      Printf.printf "call_line:%d=%s\n" i (show (call_line c limit)))
    [
      (call "read" "completed" (Some (obj [ ("path", str "a.ml") ])), 150);
      (call "read" "completed" None, 150);
      (call "read" "completed" (Some (str (String.make 100 'x'))), 20);
      (call "t" "error" (Some (obj [ ("k", str (String.concat "" (List.init 50 (fun _ -> "\xc3\xa9")))) ])), 30);
    ];
  let format_cases =
    [
      (true, Some (str "done"), "", "", [], [], [], []);
      (true, Some (Message.Int 42), "", "", [], [], [], []);
      (true, None, "", "", [], [], [], []);
      (true, Some Message.Null, "", "", [], [], [ "log line" ], []);
      (true, Some Message.Null, "", "", [], [ ("warn", "careful") ], [], []);
      (true, Some (str "out"), "", "", [], [ ("w1", "m1"); ("w2", "m2") ], [ "l1"; "l2" ], []);
      (true, Some (str ""), "", "", [], [], [ "only log" ], []);
      (false, None, "it broke", "Other", [ "try again" ], [], [], []);
      (false, None, "it broke; try again later", "Other", [ "try again"; "other hint" ], [], [], []);
      (false, None, "  padded error  ", "Other", [], [], [ "log" ], []);
      ( false, None, "failed", "ToolFailure", [], [], [],
        [
          call "read" "completed" (Some (obj [ ("path", str "a") ]));
          call "write" "error" (Some (obj [ ("path", str "b") ]));
        ] );
      ( false, None, "failed", "Other", [], [], [],
        [
          call "read" "completed" None;
          call "write" "error" None;
        ] );
      ( false, None, "failed", "ToolFailure", [], [], [],
        [ call "write" "error" None ] );
      ( false, None, "failed", "ToolFailure", [], [], [],
        [
          call "a" "error" None;
          call "b" "error" None;
          call "c" "completed" None;
        ] );
      ( false, None, "failed", "Other", [], [], [],
        List.init 12 (fun i ->
            call ("t" ^ string_of_int i)
              (if i = 11 then "interrupted" else "completed")
              None) );
      ( false, None, "failed", "Other", [], [], [],
        [ call "run" "running" None; call "x" "completed" None ] );
      (true, Some (str "ok"), "", "", [], [ ("w", "m") ], [], [ call "a" "error" None ]);
    ]
  in
  List.iteri
    (fun i (ok, value, error_message, error_kind, suggestions, warnings, logs, calls) ->
      Printf.printf "format_result:%d=%s\n" i
        (show
           (format_result ~ok ~value ~error_message ~error_kind ~suggestions
              ~warnings ~logs calls)))
    format_cases;
  Printf.printf "row_caps=%d,%d,%d\n" row_string_chars row_budget_chars
    row_preview_chars;
  let cap_cases =
    [
      (0, obj [ ("a", str "short") ]);
      (0, obj [ ("a", str (String.make 16001 'x')) ]);
      (0, obj [ ("a", str (String.make 16000 'x')) ]);
      (999999, obj [ ("a", str (String.make 500 'y')); ("b", str (String.make 500 'z')) ]);
      (1000000, obj [ ("a", str (String.make 500 'y')) ]);
      (0, obj [ ("arr", Message.Array [ str (String.make 17000 'a'); Message.Int 1 ]); ("n", Message.Int 2) ]);
      (0, str (String.make 20000 'x'));
      (0, Message.Array [ str (String.make 20000 'x') ]);
      (0, obj [ ("u", str (String.concat "" (List.init 16001 (fun _ -> "\xc3\xa9")))) ]);
      (0, obj []);
    ]
  in
  List.iteri
    (fun i (shown0, input) ->
      let shown = ref shown0 in
      let capped = cap_input shown input in
      let compact = json_compact capped in
      let shown_compact =
        if String.length compact > 160 then
          Printf.sprintf "len=%d:%s...%s" (String.length compact)
            (show (String.sub compact 0 60))
            (show (String.sub compact (String.length compact - 60) 60))
        else show compact
      in
      Printf.printf "cap_input:%d=shown=%d value=%s\n" i !shown shown_compact)
    cap_cases;
  List.iteri
    (fun i input ->
      Printf.printf "display_input:%d=%s\n" i
        (match display_input input with
        | None -> "none"
        | Some v -> show_msg_json v))
    [
      None;
      Some Message.Null;
      Some (obj []);
      Some (obj [ ("a", Message.Int 1) ]);
      Some (str "x");
      Some (Message.Array []);
      Some (Message.Int 0);
    ]
