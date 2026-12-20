(* Differential oracle for lib/codemode_ocaml.ml. Compiles the
   real json.ml, message.ml, codemode_path.ml and
   codemode_ocaml.ml; the context is a scripted host (tool table,
   search, host_call rules, log capture) mirrored by the SLA
   harness's CoHost descriptor. *)

module C = Codemode_ocaml

let scenario name = Printf.printf "== %s\n%!" name
let dump_str s = Printf.sprintf "%S" s
let jstr j = C.string_of_json_message j

let hostlog = ref []
let hlog line = hostlog := line :: !hostlog

let call_tool path input =
  hlog (Printf.sprintf "tool %s %s" path (jstr input));
  match path with
  | "read" -> Ok (Message.Object [ ("content", Message.String "file-body") ])
  | "grep" -> Ok (Message.Object [ ("output", Message.String "3 matches") ])
  | "echo" -> Ok input
  | "fail" -> Error "tool exploded"
  | _ -> Error ("no such tool: " ^ path)

let search input =
  hlog (Printf.sprintf "search %s" (jstr input));
  match input with
  | Message.String q ->
      Message.Object [ ("query", Message.String q); ("count", Message.Int 2) ]
  | _ -> Message.Object [ ("count", Message.Int 0) ]

let host_call meth args =
  hlog
    (Printf.sprintf "host %s %s" meth
       (jstr (Message.Array args)));
  match (meth, args) with
  | "fetch", Message.String "http://x.test/ok" :: _ ->
      Ok
        (Message.Object
           [
             ("status", Message.Int 200);
             ("statusText", Message.String "OK");
             ("ok", Message.Bool true);
             ("url", Message.String "http://x.test/ok");
             ("__handle", Message.String "h1");
           ])
  | "fetch", Message.String "http://x.test/plain" :: _ ->
      Ok (Message.Object [ ("status", Message.Int 404); ("ok", Message.Bool false) ])
  | "fetch", _ -> Error "fetch failed"
  | "fetch_text", [ Message.String "h1" ] -> Ok (Message.String "BODY-TEXT")
  | "fetch_read", [ Message.String "h1" ] -> Ok (Message.String "chunk1")
  | "fetch_json", [ Message.String "h1" ] ->
      Ok (Message.Object [ ("a", Message.Int 1) ])
  | "fetch_cancel", [ Message.String _ ] -> Ok Message.Null
  | ("fetch_text" | "fetch_read" | "fetch_json"), _ -> Error "bad handle"
  | "agent", Message.String prompt :: _ ->
      Ok (Message.Object [ ("text", Message.String ("agent:" ^ prompt)) ])
  | "llm", Message.String prompt :: _ ->
      Ok (Message.Object [ ("text", Message.String ("llm:" ^ prompt)) ])
  | "agent_start", _ -> Ok (Message.Object [ ("id", Message.String "w1") ])
  | "worker_ask", [ Message.String id; Message.String prompt; _ ] ->
      Ok (Message.Object [ ("text", Message.String (id ^ ":" ^ prompt)) ])
  | ("worker_jobs" | "worker_stop" | "worker_close"), [ Message.String id ] ->
      Ok
        (Message.Object
           [ ("id", Message.String id); ("state", Message.String "done") ])
  | "bun_file_text", [ Message.String path ] ->
      Ok (Message.String ("text:" ^ path))
  | "bun_file_exists", [ Message.String _ ] -> Ok (Message.Bool true)
  | "bun_file_bytes", [ Message.String _ ] ->
      Ok (Message.Array [ Message.Int 65 ])
  | "bun_file_stat", [ Message.String _ ] ->
      Ok (Message.Object [ ("size", Message.Int 3) ])
  | "bun_write", [ _ ] -> Ok (Message.Object [ ("written", Message.Int 5) ])
  | "bun_glob", [ _ ] -> Ok (Message.Array [ Message.String "a.txt" ])
  | "bun_delete", [ Message.String _ ] -> Ok (Message.Bool true)
  | _ -> Error "host: unknown method"

let mk_ctx ?(extensions = [ "fetch"; "agents"; "bun"; "path" ])
    ?(directory = "/work/dir") ?(bindings = []) () : C.context =
  {
    call_tool;
    search;
    inputs = [ ("name", "world"); ("n", "42") ];
    session_id = "ses_test";
    log = (fun msg -> hlog ("log " ^ msg));
    extensions;
    host_call;
    bindings;
    directory;
  }

let dump_value = function
  | C.Json json -> jstr json
  | C.Closure _ -> "<closure>"
  | C.Builtin name -> "<builtin " ^ name ^ ">"
  | C.Response (_, handle) -> "<response " ^ handle ^ ">"

let run_case label ?extensions ?directory ?bindings code =
  scenario label;
  hostlog := [];
  let ctx = mk_ctx ?extensions ?directory ?bindings () in
  let result, collected = C.run_with_bindings ctx code in
  (match result with
   | Ok json -> Printf.printf "ok %s\n" (jstr json)
   | Error message -> Printf.printf "err %s\n" (dump_str message));
  Printf.printf "bindings [%s]\n"
    (String.concat ";"
       (List.map (fun (n, v) -> n ^ "=" ^ dump_value v) collected));
  List.iter (fun line -> Printf.printf "h %s\n" line) (List.rev !hostlog)

let run_only label code =
  scenario label;
  hostlog := [];
  let ctx = mk_ctx () in
  (match C.run ctx code with
   | Ok json -> Printf.printf "ok %s\n" (jstr json)
   | Error message -> Printf.printf "err %s\n" (dump_str message));
  List.iter (fun line -> Printf.printf "h %s\n" line) (List.rev !hostlog)

let s_pure () =
  run_case "lit_int" "42";
  run_case "lit_str" {|"hi"|};
  run_case "lit_bool_null" "true";
  run_case "arith_prec" "1 + 2 * 3 - 4 / 2";
  run_case "arith_paren" "(1 + 2) * 3";
  run_case "arith_mod" "17 mod 5";
  run_case "arith_neg" "-5 + 3";
  run_case "arith_unary_app" "-x" ;
  run_case "div_zero" "1 / 0";
  run_case "mod_zero" "1 mod 0";
  run_case "int_div_trunc" "-7 / 2";
  run_case "int_mod_sign" "-7 mod 3";
  run_case "float_arith" "1.5 + 2.25";
  run_case "float_div" "7.0 / 2";
  run_case "float_mod" "5.5 mod 2.0";
  run_case "float_mod_neg" "-5.5 mod 2.0";
  run_case "float_mixed" "1 + 0.5";
  run_case "float_big" "1.0 / 3.0";
  run_case "float_inf" "1.0 / 0.0";
  run_case "float_nan" "0.0 / 0.0";
  run_case "float_nan_eq" "0.0 / 0.0 = 0.0 / 0.0";
  run_case "float_negzero_eq" "-0.0 = 0.0";
  run_case "float_g_format" {|"" ^ 0.00001234|};
  run_case "float_g_exp" {|"" ^ 1234567.0|};
  run_case "cmp_ops" "3 < 4";
  run_case "cmp_eq_str" {|"a" = "a"|};
  run_case "cmp_neq" "1 <> 2";
  run_case "cmp_float" "2.5 >= 2.5";
  run_case "cmp_nonnum" {|"a" < 1|};
  run_case "eq_array" "[1; 2] = [1; 2]";
  run_case "eq_object" "{a = 1} = {a = 1}";
  run_case "eq_mixed" "1 = 1.0";
  run_case "concat_str" {|"a" ^ "b" ^ "c"|};
  run_case "concat_coerce" {|"n=" ^ 42 ^ " f=" ^ 1.5 ^ " b=" ^ true|};
  run_case "concat_list" {|"" ^ [1; 2]|};
  run_case "logic_and" "true && false";
  run_case "logic_or" "false || true";
  run_case "logic_short_and" "false && (1 / 0 = 0)";
  run_case "logic_short_or" "true || (1 / 0 = 0)";
  run_case "logic_truthy" "1 && \"x\"";
  run_case "not_op" "not false";
  run_case "not_zero" "not 0";
  run_case "if_then" "if 1 < 2 then \"y\" else \"n\"";
  run_case "if_no_else" "if false then 1";
  run_case "if_truthy_str" "if \"\" then 1 else 2";
  run_case "if_truthy_null" "if null then 1 else 2";
  run_case "let_in" "let x = 3 in x * x";
  run_case "let_shadow" "let x = 1 in let x = 2 in x";
  run_case "seq_semi" "let x = 1 ;; x + 1";
  run_case "seq_expr" "1 ;; 2 ;; 3";
  run_case "return_kw" "let x = 5 in return x";
  run_case "return_top" "return 9";
  run_case "empty_program" "";
  run_case "only_let_eof" "let x = 7";
  run_case "trailing_ignored" "1 )";
  run_case "cmp_chain_trailing" "1 < 2 < 3";
  run_case "list_lit" "[1; 2; 3]";
  run_case "list_empty" "[]";
  run_case "tuple_lit" "(1, \"a\", true)";
  run_case "record_lit" "{a = 1; b = \"x\"}";
  run_case "record_str_key" {|{"k 1" = 5}|};
  run_case "field_access" "let r = {a = 1; b = 2} in r.b";
  run_case "field_missing" "let r = {a = 1} in r.zzz";
  run_case "field_nonobj" "let r = 5 in r.a";
  run_case "index_array" "[10; 20; 30].(1)";
  run_case "index_array_oob" "[10].(5)";
  run_case "index_string" {|"abc".(1)|};
  run_case "index_object" {|{a = 9}.["a"]|};
  run_case "index_bad" "5.(0)";
  run_case "json_literal" "{|{\"a\":[1,2.5,\"x\",true,null]}|}";
  run_case "json_literal_tag" "{|tag|{\"k\":1}|tag|}";
  run_case "json_literal_bad" "{|{bad}|}";
  run_case "fun_apply" "let f = fun x -> x + 1 in f 4";
  run_case "fun_closure" "let a = 10 in let f = fun x -> x + a in f 5";
  run_case "fun_unit" "let f = fun () -> 3 in f ()";
  run_case "fun_curry" "let add = fun a -> fun b -> a + b in add 2 3";
  run_case "call_nonfn" "let x = 5 in x 1";
  run_case "unbound" "nosuchvar";
  run_case "list_length" "List.length [1; 2; 3]";
  run_case "list_length_bad" "List.length 5";
  run_case "list_map" "List.map (fun x -> x * 2) [1; 2; 3]";
  run_case "list_filter" "List.filter (fun x -> x > 1) [1; 2; 3]";
  run_case "list_map_partial" "let d = List.map (fun x -> x + 1) in d [10]";
  run_case "string_length" {|String.length "hello"|};
  run_case "string_concat" {|String.concat ", " ["a"; "b"]|};
  run_case "string_concat_partial" {|let j = String.concat "-" in j ["x"; "y"]|};
  run_case "unknown_builtin" "Json.length [1]";
  run_case "session_id" "session_id";
  run_case "sessionID" "sessionID";
  run_case "inputs_field" "inputs.name";
  run_case "inputs_all" "inputs";
  run_case "log_call" {|log "hello"|};
  run_case "comment_nested" "(* outer (* inner *) still *) 5";
  run_case "string_escapes" {|"a\nb\t\"q\"\\"|};
  run_case "string_unknown_escape" {|"a\qb"|};
  run_case "number_underscore" "1_000 + 1";
  run_case "number_float_underscore" "1.5_0";
  run_case "ident_prime" "let x' = 3 in x'"

let s_tools () =
  run_case "tool_read" "tools.read {|{\"path\":\"README.md\"}|}";
  run_case "tool_read_field" "let a = tools.read {|{\"path\":\"x\"}|} in a.content";
  run_case "tool_grep_record" {|tools.grep {pattern = "TODO"; path = "."}|};
  run_case "tool_echo" {|tools.echo {n = 1; s = "v"}|};
  run_case "tool_fail" {|tools.fail {}|};
  run_case "tool_unknown" {|tools.nothere {}|};
  run_case "tool_ns_bracket" {|tools.ns.["my-tool"] {x = 1}|};
  run_case "tool_capital" {|Tools.read {}|};
  run_case "tool_var_input" {|let inp = {path = "y"} in tools.read inp|};
  run_case "search_call" {|search "cats"|};
  run_case "search_field" {|let r = search "cats" in r.count|};
  run_case "json_of_string" {|json_of_string "{\"a\": 1}"|};
  run_case "json_of_string_jsonc" {|json_of_string "{// c\n\"a\": [1,2,],}"|};
  run_case "json_of_string_dup" {|json_of_string "{\"a\":1,\"a\":2}"|};
  run_case "json_of_string_err" {|json_of_string "{bad"|};
  run_case "json_of_string_err2" {|json_of_string "[1,2"|};
  run_case "json_of_string_num" {|json_of_string "1e3"|};
  run_case "json_of_string_bignum" {|json_of_string "9007199254740993"|};
  run_case "string_of_json" {|string_of_json {a = [1; 2.5]}|};
  run_case "string_of_json_float" {|string_of_json 0.1|};
  run_case "all_pure" "all [fun () -> 1 + 1; fun () -> 2 * 3]";
  run_case "all_fail" "all [fun () -> 1; fun () -> 1 / 0; fun () -> 3]";
  run_case "all_fail_first" "all [fun () -> 1 / 0; fun () -> nosuchvar]";
  run_case "all_nonlist" "all 5";
  run_case "all_nonfn" "all [5]";
  run_case "all_empty" "all []"

let s_fetch () =
  run_case "fetch_string" {|fetch "http://x.test/ok"|};
  run_case "fetch_status" {|let r = fetch "http://x.test/ok" in r.status|};
  run_case "fetch_body" {|let r = fetch "http://x.test/ok" in r.body|};
  run_case "fetch_text_field" {|let r = fetch "http://x.test/ok" in r.text ()|};
  run_case "fetch_json_field" {|let r = fetch "http://x.test/ok" in r.json ()|};
  run_case "fetch_read_field" {|let r = fetch "http://x.test/ok" in r.read ()|};
  run_case "fetch_cancel_field" {|let r = fetch "http://x.test/ok" in r.cancel ()|};
  run_case "fetch_plain" {|let r = fetch "http://x.test/plain" in r.status|};
  run_case "fetch_object" {|fetch {url = "http://x.test/ok"; method = "POST"}|};
  run_case "fetch_no_url" {|fetch {method = "GET"}|};
  run_case "fetch_bad_arg" "fetch 5";
  run_case "fetch_failed" {|fetch "http://x.test/nope"|};
  run_case "fetch_read_builtin" {|let r = fetch "http://x.test/ok" in fetch_read r|};
  run_case "fetch_text_builtin_str" {|fetch_text "h1"|};
  run_case "fetch_text_builtin_bad" {|fetch_text "zz"|};
  run_case "fetch_json_builtin_obj" "fetch_json {|{\"__handle\":\"h1\"}|}";
  run_case "fetch_cancel_builtin" {|let r = fetch "http://x.test/ok" in fetch_cancel r|};
  run_case "fetch_absent_ext" ~extensions:[] {|fetch "http://x.test/ok"|};
  run_case "fetch_missing_field" {|let r = fetch "http://x.test/ok" in r.nope|}

let s_agents () =
  run_case "agent_string" {|agent "do it"|};
  run_case "agent_object" {|agent {prompt = "go"; label = "L"}|};
  run_case "agent_no_prompt" {|agent {label = "L"}|};
  run_case "llm_string" {|llm "summarize"|};
  run_case "agent_start_null" "agent_start null";
  run_case "agent_start_obj" {|agent_start {label = "w"}|};
  run_case "agent_dot_start" {|agent.start {label = "w"}|};
  run_case "worker_ask" {|worker_ask {id = "w1"; prompt = "hi"}|};
  run_case "worker_ask_no_prompt" {|worker_ask {id = "w1"}|};
  run_case "worker_jobs" {|worker_jobs {id = "w1"}|};
  run_case "worker_stop" {|worker_stop {id = "w1"}|};
  run_case "worker_close_no_id" "worker_close {}";
  run_case "agents_absent" ~extensions:[ "fetch" ] {|agent "x"|}

let s_bun_path () =
  run_case "bun_file_text" {|Bun.file_text "a.txt"|};
  run_case "bun_file_exists" {|Bun.file_exists "a.txt"|};
  run_case "bun_write" {|Bun.write {path = "a"; data = "x"}|};
  run_case "bun_glob" {|Bun.glob {pattern = "*.txt"}|};
  run_case "bun_delete" {|Bun.delete "a.txt"|};
  run_case "bun_absent" ~extensions:[ "fetch" ] {|Bun.file_text "a"|};
  run_case "path_join" {|Path.join ["a"; "b"; "c"]|};
  run_case "path_resolve" {|Path.resolve ["sub"; "f.txt"]|};
  run_case "path_relative" {|Path.relative ("a/b", "a/c")|};
  run_case "path_normalize" {|Path.normalize "a/./b/../c"|};
  run_case "path_dirname" {|Path.dirname "/a/b/c.txt"|};
  run_case "path_basename" {|Path.basename "/a/b/c.txt"|};
  run_case "path_extname" {|Path.extname "c.txt"|};
  run_case "path_parse" {|Path.parse "/a/b.txt"|};
  run_case "path_format" {|Path.format {dir = "/a"; base = "b.txt"}|};
  run_case "path_is_absolute" {|Path.isAbsolute "/x"|};
  run_case "path_glob" {|Path.matchesGlob ("src/a.ml", "src/*.ml")|};
  run_case "path_sep" "Path.sep";
  run_case "path_delimiter" "Path.delimiter";
  run_case "path_win32_sep" "Path.win32.sep";
  run_case "path_win32_join" {|Path.win32.join ["a"; "b"]|};
  run_case "path_posix_resolve" {|Path.posix.resolve ["x"]|};
  run_case "path_lower" {|path.join ["a"]|};
  run_case "path_no_location" ~directory:"" {|Path.resolve ["x"]|};
  run_case "path_absent" ~extensions:[ "fetch" ] {|Path.join ["a"]|};
  run_case "path_sep_absent" ~extensions:[ "fetch" ] "Path.sep";
  run_case "path_unknown_fn" {|Path.frobnicate "x"|}

let s_repl () =
  run_case "repl_collect" "let a = 1 ;; let b = a + 1 ;; b";
  run_case "repl_redeclare" "let a = 1 ;; let a = 2 ;; a";
  run_case "repl_closure_binding" "let f = fun x -> x * 3 ;; f 2";
  run_case "repl_builtin_binding" "let m = List.map ;; m (fun x -> x) [1]";
  run_case "repl_runtime_err_keeps" "let a = 1 ;; a + nosuchvar";
  run_case "repl_parse_err_none" "let a = 1 ;; let b = ";
  run_case "repl_seeded" ~bindings:[ ("seeded", C.Json (Message.Int 10)) ]
    "seeded + 5";
  run_case "repl_seeded_shadow" ~bindings:[ ("seeded", C.Json (Message.Int 10)) ]
    "let seeded = 1 ;; seeded";
  run_case "repl_lost_native"
    ~bindings:[ ("oldfn", C.Builtin "lostNative") ] "oldfn 1";
  run_case "repl_result_closure_err" "let f = fun x -> x in f";
  run_only "run_only_ok" "let a = 2 in a * 3";
  run_only "run_only_err" "1 / 0"

let s_parse_err () =
  run_case "err_unterminated_string" {|"abc|};
  run_case "err_unterminated_json" "{|{\"a\":1}";
  run_case "err_expected_in" "let x = 1 y";
  run_case "err_expected_ident" "let = 1";
  run_case "err_expected_eq" "let x 1";
  run_case "err_field_after_dot" "let r = {} in r.";
  run_case "err_unexpected_token" "@";
  run_case "err_expected_then" "if true 1";
  run_case "err_bracket_string" {|tools.ns.[5]|};
  run_case "err_unclosed_paren" "(1 + 2";
  run_case "err_unclosed_list" "[1; 2";
  run_case "err_record_field" "{= 1}";
  run_case "err_fun_arrow" "fun x x"

let s_direct () =
  scenario "looks_like_ocaml";
  List.iter
    (fun src ->
      Printf.printf "looks %s %s\n" (dump_str src)
        (if C.looks_like_ocaml src then "1" else "0"))
    [
      "let a = tools.read {|{}|} in a";
      "const x = 1; x + 1";
      "let x = 1 in x";
      "tools.read({})";
      "session_id";
      "a ^ b";
      "Path.join []";
      "fetch \"http://x\"";
      "agent {prompt = \"x\"}";
      "inputs.name";
      "x ;; y";
      "";
    ];
  scenario "parse_json_message";
  List.iter
    (fun src ->
      match C.parse_json_message src with
      | Ok json -> Printf.printf "pjm %s ok %s\n" (dump_str src) (jstr json)
      | Error e -> Printf.printf "pjm %s err %s\n" (dump_str src) (dump_str e))
    [
      "1";
      "-0";
      "1.50";
      "1e999";
      "\"a\\u0041\"";
      "\"\\ud83d\\ude00\"";
      "\"\\ud800\"";
      "{bad}";
      "[1,]";
      "tru";
      "01";
      "1.";
      "\"unterminated";
      "\"bad\\q\"";
      "/* c */ 5";
      "/* unterminated";
      "[[[[[[[[[[1]]]]]]]]]]";
      "";
      "  {\"a\":1} extra";
    ];
  scenario "string_of_json_message";
  List.iter
    (fun json -> Printf.printf "sjm %s\n" (jstr json))
    [
      Message.Float 0.1;
      Message.Float 1e20;
      Message.Float (-0.0);
      Message.Int (-5);
      Message.String "a\"b\nc";
      Message.Array [ Message.Int 1; Message.Float 2.5 ];
    ]

let () =
  s_pure ();
  s_tools ();
  s_fetch ();
  s_agents ();
  s_bun_path ();
  s_repl ();
  s_parse_err ();
  s_direct ();
  Printf.printf "== done\n%!"
