(* Oracle for the acp crate: drives the real lib/acp.ml with real
   lib/json.ml, lib/message.ml, lib/session.ml, lib/unicode_norm.ml
   and stub faces for permission/session_store/session_deep/
   sqlite_store/tool_patch/tool_edit/catalog_fetch (verbatim
   extractions where behavior matters). Host state is scripted:
   fixture files under /tmp/acp_fixture, catalog/turn/request
   scripts below; the SLA harness mirrors them into AcHost.
   Generated ses_/msg_ ids and ISO timestamps are scrubbed so two
   runs are byte-identical. *)

let fixture = "/tmp/acp_fixture"

let scrub s =
  let cwd = Sys.getcwd () in
  let s =
    let buf = Buffer.create (String.length s) in
    let n = String.length s and m = String.length cwd in
    let rec go i =
      if i >= n then ()
      else if i + m <= n && String.sub s i m = cwd then begin
        Buffer.add_string buf "/CWD"; go (i + m)
      end else begin Buffer.add_char buf s.[i]; go (i + 1) end
    in
    go 0; Buffer.contents buf
  in
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let is_alnum c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c = '_'
  in
  let starts i p =
    i + String.length p <= n && String.sub s i (String.length p) = p
  in
  let rec go i =
    if i >= n then ()
    else if starts i "ses_" || starts i "msg_" then begin
      let tag = String.sub s i 4 in
      let j = ref (i + 4) in
      while !j < n && is_alnum s.[!j] do incr j done;
      (* keep a trailing _<digits> fork suffix *)
      Buffer.add_string buf (tag ^ "GEN");
      go !j
    end
    else if
      i + 24 <= n
      && s.[i + 4] = '-' && s.[i + 7] = '-' && s.[i + 10] = 'T'
      && s.[i + 13] = ':' && s.[i + 16] = ':' && s.[i + 23] = 'Z'
      && s.[i] >= '0' && s.[i] <= '9'
    then begin
      Buffer.add_string buf "ISO";
      go (i + 24)
    end
    else begin
      Buffer.add_char buf s.[i];
      go (i + 1)
    end
  in
  go 0;
  Buffer.contents buf

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c >= 32 && Char.code c <= 126 ->
          Buffer.add_char buf c
      | c -> Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c)))
    s;
  Buffer.contents buf

let out name value = Printf.printf "%s [%s]\n" name (esc (scrub value))
let out_raw name value = Printf.printf "%s %s\n" name (scrub value)
let out_json name json = out_raw name (esc (Json.to_string json))
let out_jsons name items =
  out_raw name
    ("[" ^ String.concat ";" (List.map (fun j -> esc (Json.to_string j)) items) ^ "]")
let out_result name = function
  | Ok json -> out_json (name ^ ".ok") json
  | Error e -> out_json (name ^ ".err") (Acp.error_json e)
let out_bool name b = out_raw name (if b then "true" else "false")
let out_int name i = out_raw name (string_of_int i)
let obj fields = Json.Object fields
let str s = Json.String s
let num i = Json.Number (string_of_int i)
let arr items = Json.Array items

let write_file path contents =
  let ch = open_out_bin path in
  output_string ch contents;
  close_out ch

let () =
  ignore (Sys.command ("rm -rf " ^ fixture ^ " && mkdir -p " ^ fixture ^ "/sub"));
  write_file (fixture ^ "/a.txt") "alpha\nbeta\ngamma\n";
  write_file (fixture ^ "/b.txt") "one\ntwo\n";
  write_file (fixture ^ "/sub/c.txt") "see\n";
  write_file (fixture ^ "/empty.txt") ""

(* ---------- pure surface ---------- *)

let () =
  out_int "protocol_version" Acp.protocol_version;
  out "auth_method_id" Acp.auth_method_id;
  out "child_meta" Acp.child_session_updates_meta;
  out "default_version" Acp.default_version;
  out_json "obj" (Acp.obj [ ("a", Acp.int 1); ("b", Acp.bool true); ("c", Acp.str "x"); ("d", Acp.arr [ Acp.int 2 ]) ]);
  out_json "opt_field_some" (Acp.obj (Acp.opt_field "x" (Some (Acp.int 1)) [ ("a", Acp.int 0) ]));
  out_json "opt_field_none" (Acp.obj (Acp.opt_field "x" None [ ("a", Acp.int 0) ]));
  let sample = obj [ ("s", str "v"); ("n", num 3); ("a", arr [ str "y" ]) ] in
  out "field_s" (Option.value (Acp.string_field "s" sample) ~default:"<none>");
  out "field_n_as_str" (Option.value (Acp.string_field "n" sample) ~default:"<none>");
  out_int "field_a_len" (List.length (Option.value (Acp.array_field "a" sample) ~default:[]));
  out_bool "field_missing" (Acp.field "zz" sample = None)

let errors =
  [ ("invalid_params", Acp.invalid_params "bad thing");
    ("invalid_params_data", Acp.invalid_params ~data:(obj [ ("k", str "v") ]) "bad");
    ("internal", Acp.internal_error "boom");
    ("session_not_found", Acp.session_not_found "ses_x");
    ("mismatch", Acp.session_directory_mismatch ~session_id:"ses_x" ~cwd:"/a" ~directory:"/b");
    ("unknown_config", Acp.unknown_config_option "effort2");
    ("model_not_found", Acp.model_not_found "m1");
    ("model_not_found_p", Acp.model_not_found ~provider_id:"p1" "m1");
    ("effort_not_found", Acp.effort_not_found "high");
    ("mode_not_found", Acp.mode_not_found "plan");
    ("invalid_addl", Acp.invalid_additional_directory "rel/*");
    ("auth_required", Acp.auth_required);
    ("unknown_auth", Acp.unknown_auth_method "oauth");
    ("invalid_request", Acp.invalid_request "nope");
    ("invalid_request_field", Acp.invalid_request ~field:"cwd" "nope");
    ("service_failure", Acp.service_failure "down");
    ("service_failure_full", Acp.service_failure ~service:"svc" ~error_name:"E" ~status:503 ~retry_after_ms:250 "down");
    ("server_unavailable", Acp.server_unavailable);
    ("catalog_models", Acp.catalog_not_ready Acp.Models);
    ("catalog_agents", Acp.catalog_not_ready Acp.Agents);
    ("from_unknown", Acp.from_unknown ());
    ("invalid_model", Acp.invalid_model ~provider_id:"p" ~model_id:"m");
    ("invalid_effort", Acp.invalid_effort "x");
    ("invalid_mode", Acp.invalid_mode "x");
    ("method_not_found", Acp.method_not_found "session/nope") ]

let () =
  List.iter
    (fun (name, e) ->
      out_json ("err." ^ name) (Acp.error_json e);
      out_bool ("err." ^ name ^ ".is_catalog") (Acp.is_catalog_not_ready e))
    errors;
  out_json "err.null_data"
    (Acp.error_json { Acp.code = -32700; message = "Parse error"; data = Json.Null })

let cap_cases =
  [ ("none", None);
    ("empty", Some (obj []));
    ("child_true", Some (obj [ ("_meta", obj [ ("opencode/child-session-updates", Json.Bool true) ]) ]));
    ("child_false", Some (obj [ ("_meta", obj [ ("opencode/child-session-updates", Json.Bool false) ]) ]));
    ("child_str", Some (obj [ ("_meta", obj [ ("opencode/child-session-updates", str "yes") ]) ]));
    ("form", Some (obj [ ("elicitation", obj [ ("form", obj []) ]) ]));
    ("form_null", Some (obj [ ("elicitation", obj [ ("form", Json.Null) ]) ]));
    ("compaction", Some (obj [ ("session", obj [ ("compaction", obj []) ]) ]));
    ("all", Some (obj [ ("_meta", obj [ ("opencode/child-session-updates", Json.Bool true) ]);
                         ("elicitation", obj [ ("form", num 1) ]);
                         ("session", obj [ ("compaction", Json.Bool false) ]) ])) ]

let () =
  List.iter
    (fun (name, client) ->
      let c = Acp.parse_capabilities client in
      out_raw ("cap." ^ name)
        (Printf.sprintf "%b %b %b" c.Acp.child_session_updates
           c.Acp.form_elicitation c.Acp.compaction))
    cap_cases;
  let c = Acp.no_capabilities in
  out_raw "cap.none_const"
    (Printf.sprintf "%b %b %b" c.Acp.child_session_updates c.Acp.form_elicitation c.Acp.compaction);
  List.iter
    (fun (name, v) -> out_bool ("present." ^ name) (Acp.present v))
    [ ("none", None); ("null", Some Json.Null); ("zero", Some (num 0)); ("str", Some (str "")) ]

let init_cases =
  [ ("empty", obj []);
    ("terminal_true", obj [ ("clientCapabilities", obj [ ("auth", obj [ ("terminal", Json.Bool true) ]) ]) ]);
    ("terminal_obj", obj [ ("clientCapabilities", obj [ ("auth", obj [ ("terminal", obj []) ]) ]) ]);
    ("terminal_arr", obj [ ("clientCapabilities", obj [ ("auth", obj [ ("terminal", arr []) ]) ]) ]);
    ("terminal_str", obj [ ("clientCapabilities", obj [ ("auth", obj [ ("terminal", str "x") ]) ]) ]);
    ("terminal_empty_str", obj [ ("clientCapabilities", obj [ ("auth", obj [ ("terminal", str "") ]) ]) ]);
    ("terminal_num", obj [ ("clientCapabilities", obj [ ("auth", obj [ ("terminal", Json.Number "2") ]) ]) ]);
    ("terminal_zero", obj [ ("clientCapabilities", obj [ ("auth", obj [ ("terminal", Json.Number "0") ]) ]) ]);
    ("terminal_zero_f", obj [ ("clientCapabilities", obj [ ("auth", obj [ ("terminal", Json.Number "0.0") ]) ]) ]);
    ("terminal_false", obj [ ("clientCapabilities", obj [ ("auth", obj [ ("terminal", Json.Bool false) ]) ]) ]);
    ("meta", obj [ ("clientCapabilities", obj [ ("_meta", obj [ ("terminal-auth", Json.Bool true) ]) ]) ]);
    ("both", obj [ ("clientCapabilities", obj [ ("auth", obj [ ("terminal", Json.Bool true) ]);
                                                  ("_meta", obj [ ("terminal-auth", Json.Bool true) ]) ]) ]) ]

let () =
  List.iter (fun (name, p) -> out_json ("init." ^ name) (Acp.initialize_result p)) init_cases;
  out_json "init.version" (Acp.initialize_result ~version:"9.9" (obj []));
  List.iter
    (fun (name, p) -> out_result ("auth." ^ name) (Acp.authenticate p))
    [ ("ok", obj [ ("methodId", str "opencode-login") ]);
      ("bad", obj [ ("methodId", str "oauth") ]);
      ("missing", obj []);
      ("num", obj [ ("methodId", num 1) ]) ]

let () =
  List.iter
    (fun p ->
      out_bool ("is_abs." ^ esc p) (Acp.is_absolute p);
      out_bool ("has_glob." ^ esc p) (Acp.has_glob p);
      out ("resolve." ^ esc p) (Acp.resolve_directory p))
    [ "/a/b"; "/a/b/"; "/a/./b"; "/a/../b"; "/"; ""; "rel"; "/a//b///c";
      "/.."; "/a/../../b"; "/a/b/.."; "/x*"; "/x?y"; "/a/././." ];
  List.iter
    (fun (name, cwd, addl) ->
      match Acp.parse_directories ~cwd addl with
      | Ok dirs -> out ("dirs." ^ name) (String.concat "," dirs)
      | Error e -> out_json ("dirs." ^ name ^ ".err") (Acp.error_json e))
    [ ("plain", "/work", []);
      ("dedupe", "/work", [ "/a"; "/a/"; "/work"; "/work/"; "/a/./b"; "/b" ]);
      ("rel_cwd", "work", []);
      ("empty_cwd", "", []);
      ("rel_addl", "/work", [ "rel" ]);
      ("glob_addl", "/work", [ "/a/*" ]);
      ("q_addl", "/work", [ "/a?" ]);
      ("root", "/", [ "/"; "/a" ]) ];
  List.iter
    (fun (name, p) ->
      match Acp.supported_mcp_servers p with
      | Ok servers -> out_int ("mcp." ^ name) (List.length servers)
      | Error e -> out_json ("mcp." ^ name ^ ".err") (Acp.error_json e))
    [ ("none", obj []);
      ("empty", obj [ ("mcpServers", arr []) ]);
      ("stdio", obj [ ("mcpServers", arr [ obj [ ("name", str "a") ] ]) ]);
      ("http", obj [ ("mcpServers", arr [ obj [ ("type", str "http") ] ]) ]);
      ("sse", obj [ ("mcpServers", arr [ obj [ ("type", str "sse") ] ]) ]);
      ("null_type", obj [ ("mcpServers", arr [ obj [ ("type", Json.Null) ] ]) ]);
      ("num_type", obj [ ("mcpServers", arr [ obj [ ("type", num 1) ] ]) ]);
      ("non_obj", obj [ ("mcpServers", arr [ str "x" ]) ]);
      ("non_arr", obj [ ("mcpServers", obj []) ]);
      ("mixed", obj [ ("mcpServers", arr [ obj []; obj [ ("type", str "acp") ] ]) ]) ]

let () =
  List.iter
    (fun text ->
      match Acp.detect_slash text with
      | None -> out ("slash." ^ esc text) "<none>"
      | Some (name, args) -> out ("slash." ^ esc text) (name ^ "|" ^ args))
    [ "/compact"; "/compact now please"; "  /model  a\tb\nc  "; "hello";
      "/ name"; "/"; ""; "   "; "/a/b c"; "/x\r\ny"; "\t/help me" ]

let prompt_cases =
  [ ("text", [ obj [ ("type", str "text"); ("text", str "hello") ] ]);
    ("two_text", [ obj [ ("type", str "text"); ("text", str "one") ];
                   obj [ ("type", str "text"); ("text", str "two") ] ]);
    ("audience_asst", [ obj [ ("type", str "text"); ("text", str "secret");
                              ("annotations", obj [ ("audience", arr [ str "assistant" ]) ]) ];
                        obj [ ("type", str "text"); ("text", str "shown") ] ]);
    ("audience_user", [ obj [ ("type", str "text"); ("text", str "hidden");
                              ("annotations", obj [ ("audience", arr [ str "user" ]) ]) ] ]);
    ("audience_both", [ obj [ ("type", str "text"); ("text", str "both");
                              ("annotations", obj [ ("audience", arr [ str "user"; str "assistant" ]) ]) ] ]);
    ("text_no_text", [ obj [ ("type", str "text") ] ]);
    ("unknown_type", [ obj [ ("type", str "audio"); ("data", str "x") ] ]);
    ("image_data", [ obj [ ("type", str "image"); ("data", str "AAAA"); ("mimeType", str "image/jpeg") ] ]);
    ("image_data_uri", [ obj [ ("type", str "image"); ("data", str "AAAA");
                               ("uri", str "file:///pics/cat.png?x=1") ] ]);
    ("image_no_mime", [ obj [ ("type", str "image"); ("data", str "BB") ] ]);
    ("image_uri_file", [ obj [ ("type", str "image"); ("uri", str ("file://" ^ fixture ^ "/a.txt")) ] ]);
    ("image_uri_missing", [ obj [ ("type", str "image"); ("uri", str "file:///nope/x.png") ] ]);
    ("image_empty", [ obj [ ("type", str "image") ] ]);
    ("image_empty_data", [ obj [ ("type", str "image"); ("data", str ""); ("uri", str "") ] ]);
    ("link_file", [ obj [ ("type", str "resource_link"); ("uri", str ("file://" ^ fixture ^ "/b.txt")); ("name", str "bee") ] ]);
    ("link_file_noname", [ obj [ ("type", str "resource_link"); ("uri", str ("file://" ^ fixture ^ "/sub/c.txt")) ] ]);
    ("link_file_short", [ obj [ ("type", str "resource_link"); ("uri", str ("file:" ^ fixture ^ "/a.txt")) ] ]);
    ("link_missing", [ obj [ ("type", str "resource_link"); ("uri", str "file:///nope.txt"); ("name", str "nope") ] ]);
    ("link_missing_noname", [ obj [ ("type", str "resource_link"); ("uri", str "file:///nope.txt") ] ]);
    ("link_zed", [ obj [ ("type", str "resource_link"); ("uri", str "zed://agent?path=/work/src/main.ml") ] ]);
    ("link_zed_named", [ obj [ ("type", str "resource_link"); ("uri", str "zed://x?a=1&path=/w/f.txt&b=2"); ("name", str "eff") ] ]);
    ("link_zed_nopath", [ obj [ ("type", str "resource_link"); ("uri", str "zed://x?a=1"); ("name", str "z") ] ]);
    ("link_zed_empty", [ obj [ ("type", str "resource_link"); ("uri", str "zed://x?path=") ] ]);
    ("link_https", [ obj [ ("type", str "resource_link"); ("uri", str "https://example.com/a"); ("name", str "ex") ] ]);
    ("link_https_noname", [ obj [ ("type", str "resource_link"); ("uri", str "https://example.com/a") ] ]);
    ("link_no_uri", [ obj [ ("type", str "resource_link") ] ]);
    ("resource_text", [ obj [ ("type", str "resource");
                              ("resource", obj [ ("uri", str "file:///work/a.txt"); ("text", str "body") ]) ] ]);
    ("resource_text_line", [ obj [ ("type", str "resource");
                                   ("resource", obj [ ("uri", str "file:///work/a.txt#L12"); ("text", str "body") ]) ] ]);
    ("resource_text_frag", [ obj [ ("type", str "resource");
                                   ("resource", obj [ ("uri", str "file:///work/a.txt#frag"); ("text", str "body") ]) ] ]);
    ("resource_text_lonly", [ obj [ ("type", str "resource");
                                    ("resource", obj [ ("uri", str "file:///work/a.txt#L"); ("text", str "body") ]) ] ]);
    ("resource_text_uri", [ obj [ ("type", str "resource");
                                  ("resource", obj [ ("uri", str "https://x/y"); ("text", str "body") ]) ] ]);
    ("resource_blob", [ obj [ ("type", str "resource");
                              ("resource", obj [ ("uri", str "file:///work/a.bin"); ("blob", str "QUJD");
                                                 ("mimeType", str "application/x") ]) ] ]);
    ("resource_blob_data", [ obj [ ("type", str "resource");
                                   ("resource", obj [ ("uri", str "data:text/plain;base64,SGk="); ("blob", str "QUJD") ]) ] ]);
    ("resource_blob_nomime", [ obj [ ("type", str "resource");
                                     ("resource", obj [ ("uri", str ""); ("blob", str "QQ==") ]) ] ]);
    ("resource_none", [ obj [ ("type", str "resource") ] ]);
    ("resource_empty", [ obj [ ("type", str "resource"); ("resource", obj []) ] ]);
    ("slash", [ obj [ ("type", str "text"); ("text", str "/compact now") ] ]);
    ("mixed", [ obj [ ("type", str "text"); ("text", str "look") ];
                obj [ ("type", str "image"); ("data", str "AAAA") ];
                obj [ ("type", str "resource_link"); ("uri", str "https://e.com"); ("name", str "e") ] ]) ]

let () =
  List.iter
    (fun (name, blocks) ->
      match Acp.prepare_prompt blocks with
      | Error e -> out_json ("prompt." ^ name ^ ".err") (Acp.error_json e)
      | Ok p ->
          out ("prompt." ^ name ^ ".text") p.Acp.text;
          out ("prompt." ^ name ^ ".files")
            (String.concat ","
               (List.map (fun (uri, name) -> uri ^ "|" ^ Option.value name ~default:"<none>") p.Acp.files));
          out ("prompt." ^ name ^ ".synthetic") (String.concat "," p.Acp.synthetic);
          out ("prompt." ^ name ^ ".slash")
            (match p.Acp.slash with None -> "<none>" | Some (n, a) -> n ^ "|" ^ a))
    prompt_cases

let () =
  out_json "text_content" (Acp.text_content "hi");
  out_json "update_notif" (Acp.update_notification ~session_id:"ses_1" (obj [ ("x", num 1) ]));
  out_json "agent_chunk" (Acp.agent_message_chunk ~message_id:"m1" "hi");
  out_json "user_chunk" (Acp.user_message_chunk ~message_id:"m1" "hi");
  out "reasoning_id" (Acp.reasoning_message_id "m1" 3);
  out_json "thought_chunk" (Acp.agent_thought_chunk ~message_id:"m1" ~ordinal:2 "think");
  out_json "tool_call" (Acp.tool_call ~tool_call_id:"t1" ~title:"Read" ());
  out_json "tool_call_full"
    (Acp.tool_call ~tool_call_id:"t1" ~title:"Read" ~kind:"read" ~status:"pending"
       ~raw_input:(obj [ ("path", str "/a") ]) ());
  out_json "tool_call_update" (Acp.tool_call_update ~tool_call_id:"t1" ());
  out_json "tool_call_update_full"
    (Acp.tool_call_update ~tool_call_id:"t1" ~status:"completed"
       ~content:(arr [ str "c" ]) ~raw_output:(obj []) ());
  out_json "session_info" (Acp.session_info_update ());
  out_json "session_info_full"
    (Acp.session_info_update ~title:"T" ~meta:(obj [ ("k", num 1) ]) ());
  List.iter
    (fun cost -> out_json ("usage_update." ^ string_of_float cost)
        (Acp.usage_update ~used:100 ~size:2000 ~cost))
    [ 0.0; 1.5; 0.0000123; 123456.0; 2.0 /. 3.0 ];
  let tokens : Message.tokens =
    { input = 1.5; output = 2.25; reasoning = 0.5; cache_read = 10.0; cache_write = 0.0 }
  in
  out_raw "tokens_total" (Printf.sprintf "%g" (Acp.tokens_total tokens));
  List.iter
    (fun (name, u) -> out_json ("usage_json." ^ name) (Acp.usage_json u))
    [ ("zero", { Acp.input_tokens = 0; output_tokens = 0; reasoning_tokens = 0;
                 cache_read_tokens = 0; cache_write_tokens = 0 });
      ("full", { Acp.input_tokens = 10; output_tokens = 5; reasoning_tokens = 3;
                 cache_read_tokens = 2; cache_write_tokens = 1 });
      ("partial", { Acp.input_tokens = 10; output_tokens = 5; reasoning_tokens = 0;
                    cache_read_tokens = 2; cache_write_tokens = 0 }) ];
  List.iter
    (fun (name, terminal, finish, error) ->
      out ("stop." ^ name) (Acp.stop_reason ~terminal ?finish ?error ()))
    [ ("ok", Acp.Succeeded, None, None);
      ("stop", Acp.Succeeded, Some "stop", None);
      ("length", Acp.Succeeded, Some "length", None);
      ("cf_finish", Acp.Succeeded, Some "content-filter", None);
      ("cf_error", Acp.Failed, None, Some "provider.content-filter");
      ("aborted", Acp.Failed, None, Some "aborted");
      ("interrupted", Acp.Interrupted, Some "length", None);
      ("failed", Acp.Failed, None, Some "boom") ];
  out_json "prompt_response"
    (Acp.prompt_response ~terminal:Acp.Succeeded ());
  out_json "prompt_response_full"
    (Acp.prompt_response ~terminal:Acp.Failed ~finish:"length" ~error:"x"
       ~usage:{ Acp.input_tokens = 1; output_tokens = 2; reasoning_tokens = 0;
                cache_read_tokens = 0; cache_write_tokens = 0 } ())

(* ---------- permission / tool surface ---------- *)

let msg_obj fields = Message.Object fields

let () =
  List.iter
    (fun name -> out ("canonical." ^ name) (Acp.canonical_name name);
                 out ("kind." ^ name) (Acp.permission_kind name))
    [ "bash"; "BASH"; "task"; "apply_patch"; "shell"; "webfetch"; "edit";
      "patch"; "write"; "grep"; "glob"; "context"; "context7_resolve_library_id";
      "context7_get_library_docs"; "read"; "subagent"; "other_tool"; "" ];
  let mj =
    msg_obj [ ("n", Message.Null); ("b", Message.Bool true); ("i", Message.Int (-3));
              ("f1", Message.Float 2.0); ("f2", Message.Float 0.25);
              ("f3", Message.Float 1e16); ("f4", Message.Float (-0.0));
              ("s", Message.String "x");
              ("a", Message.Array [ Message.Int 1; Message.String "y" ]);
              ("o", msg_obj [ ("k", Message.Bool false) ]) ]
  in
  out_json "json_of_message" (Acp.json_of_message mj);
  out "input_string" (Option.value (Acp.input_string (Some mj) "s") ~default:"<none>");
  out "input_string_int" (Option.value (Acp.input_string (Some mj) "i") ~default:"<none>");
  out "input_string_none" (Option.value (Acp.input_string None "s") ~default:"<none>");
  out "input_string_arr"
    (Option.value (Acp.input_string (Some (Message.Array [])) "s") ~default:"<none>");
  out "abs_rel" (Acp.absolute_path ~cwd:"/work" "a/b.txt");
  out "abs_abs" (Acp.absolute_path ~cwd:"/work" "/a/b.txt");
  out "abs_dot" (Acp.absolute_path ~cwd:"/work" "./a.txt");
  out "read_file" (Option.value (Acp.read_file_opt (fixture ^ "/a.txt")) ~default:"<none>");
  out "read_file_missing" (Option.value (Acp.read_file_opt (fixture ^ "/nope")) ~default:"<none>");
  out "read_file_dir" (Option.value (Acp.read_file_opt fixture) ~default:"<none>");
  out_json "diff_json"
    (Acp.diff_json { Acp.path = "/a"; old_text = Some "old"; new_text = "new" });
  out_json "diff_json_null"
    (Acp.diff_json { Acp.path = "/a"; old_text = None; new_text = "new" })

let patch_cases =
  [ ("simple", "--- a\n+++ b\n@@ -1,2 +1,2 @@\n alpha\n-beta\n+bravo\n");
    ("no_hunks", "just text\n");
    ("empty", "");
    ("add_only", "@@ -0,0 +1,2 @@\n+one\n+two\n");
    ("no_newline", "@@ -1 +1 @@\n-old\n\\ No newline at end of file\n+new\n\\ No newline at end of file\n");
    ("empty_context", "@@ -1,3 +1,3 @@\n a\n\n b\n");
    ("trailing", "@@ -1 +1 @@\n-a\n+b\n");
    ("bad_header", "@@ x y @@\n-a\n+b\n");
    ("header_extra", "@@ -1,1 +1,1 @@ func\n-a\n+b\n");
    ("multi", "@@ -1 +1 @@\n-a\n+b\n@@ -3 +3 @@\n-c\n+d\n");
    ("junk_lines", "diff --git a b\n@@ -1 +1 @@\n-a\n?junk\n+b\n");
    ("counts", "@@ -10,20 +30,40 @@\n x\n") ]

let () =
  List.iter
    (fun (name, patch) ->
      match Acp.parse_patch patch with
      | None -> out ("patch." ^ name) "<none>"
      | Some hunks ->
          out ("patch." ^ name ^ ".ranges") (Acp.patch_ranges hunks);
          out ("patch." ^ name ^ ".rev_ranges") (Acp.patch_ranges (Acp.reverse_patch hunks));
          List.iteri
            (fun i h ->
              out (Printf.sprintf "patch.%s.h%d" name i)
                (String.concat ","
                   (List.map
                      (fun (l : Acp.patch_line) ->
                        Printf.sprintf "%c:%s:%b" l.Acp.sign l.Acp.line_text l.Acp.newline)
                      h.Acp.lines)))
            hunks)
    patch_cases;
  List.iter
    (fun (name, text, patch) ->
      match Acp.parse_patch patch with
      | None -> out ("apply." ^ name) "<noparse>"
      | Some hunks ->
          out ("apply." ^ name)
            (Option.value (Acp.apply_patch text hunks) ~default:"<none>"))
    [ ("ok", "alpha\nbeta\ngamma\n", "@@ -1,2 +1,2 @@\n alpha\n-beta\n+bravo\n");
      ("mismatch", "alpha\nBETA\n", "@@ -1,2 +1,2 @@\n alpha\n-beta\n+bravo\n");
      ("add_at_start", "b\n", "@@ -0,0 +1,2 @@\n+a\n b\n");
      ("delete_all", "a\nb\n", "@@ -1,2 +0,0 @@\n-a\n-b\n");
      ("no_newline", "old", "@@ -1 +1 @@\n-old\n\\ No newline at end of file\n+new\n\\ No newline at end of file\n");
      ("bad_count", "a\n", "@@ -1,5 +1,5 @@\n a\n");
      ("out_of_range", "a\n", "@@ -5 +5 @@\n-a\n+b\n");
      ("multi", "a\nb\nc\nd\ne\n", "@@ -1 +1 @@\n-a\n+A\n@@ -4 +4 @@\n-d\n+D\n");
      ("overlap", "a\nb\n", "@@ -1 +1 @@\n-a\n+A\n@@ -1 +2 @@\n-a\n+B\n");
      ("empty_text_add", "", "@@ -0,0 +1 @@\n+new\n") ];
  out "split_lines" (String.concat "|"
    (List.map (fun (t, nl) -> t ^ (if nl then "\\n" else "")) (Acp.split_text_lines "a\nb\nc")));
  out "split_lines_empty" (string_of_int (List.length (Acp.split_text_lines "")));
  out "join_lines" (Acp.join_text_lines [ ("a", true); ("b", false) ])

let file_diff_msg status file patch =
  msg_obj [ ("file", Message.String file); ("patch", Message.String patch);
            ("additions", Message.Int 1); ("deletions", Message.Int 1);
            ("status", Message.String status) ]

let () =
  let good = file_diff_msg "modified" "a.txt" "@@ -1 +1 @@\n-alpha\n+ALPHA\n" in
  List.iter
    (fun (name, v) ->
      let diffs = Acp.decode_file_diffs v in
      out_int ("decode." ^ name) (List.length diffs);
      List.iter
        (fun (d : Acp.file_diff) ->
          out ("decode." ^ name ^ ".one")
            (Printf.sprintf "%s|%s|%d|%d|%s" d.Acp.file d.Acp.patch
               d.Acp.additions d.Acp.deletions d.Acp.status))
        diffs)
    [ ("good", Some (Message.Array [ good ]));
      ("empty", Some (Message.Array []));
      ("none", None);
      ("not_array", Some (msg_obj []));
      ("bad_status", Some (Message.Array [ file_diff_msg "renamed" "a" "p" ]));
      ("neg_count", Some (Message.Array
        [ msg_obj [ ("file", Message.String "a"); ("patch", Message.String "p");
                    ("additions", Message.Int (-1)); ("deletions", Message.Int 0);
                    ("status", Message.String "added") ] ]));
      ("missing", Some (Message.Array [ msg_obj [ ("file", Message.String "a") ] ]));
      ("non_obj", Some (Message.Array [ Message.String "x" ]));
      ("mixed_bad", Some (Message.Array [ good; Message.Null ])) ]

let patch_text_cases =
  [ ("add", "*** Begin Patch\n*** Add File: new.txt\n+hello\n+world\n*** End Patch");
    ("delete", "*** Begin Patch\n*** Delete File: a.txt\n*** End Patch");
    ("delete_missing", "*** Begin Patch\n*** Delete File: nope.txt\n*** End Patch");
    ("update", "*** Begin Patch\n*** Update File: a.txt\n@@\n alpha\n-beta\n+bravo\n gamma\n*** End Patch");
    ("update_move", "*** Begin Patch\n*** Update File: a.txt\n*** Move to: moved.txt\n@@\n-alpha\n+ALPHA\n*** End Patch");
    ("update_missing", "*** Begin Patch\n*** Update File: nope.txt\n@@\n-x\n+y\n*** End Patch");
    ("update_nomatch", "*** Begin Patch\n*** Update File: a.txt\n@@\n-zzz\n+yyy\n*** End Patch");
    ("multi", "*** Begin Patch\n*** Add File: n1.txt\n+one\n*** Delete File: b.txt\n*** Update File: sub/c.txt\n@@\n-see\n+saw\n*** End Patch");
    ("invalid", "not a patch");
    ("context_seek", "*** Begin Patch\n*** Update File: a.txt\n@@ beta\n-beta\n+bravo\n*** End Patch");
    ("eof", "*** Begin Patch\n*** Update File: b.txt\n@@\n-two\n+TWO\n*** End of File\n*** End Patch") ]

let previews_out name previews =
  out_int (name ^ ".count") (List.length previews);
  List.iteri
    (fun i (p : Acp.preview) ->
      out_json (Printf.sprintf "%s.%d" name i) (Acp.diff_json p))
    previews

let () =
  List.iter
    (fun (name, text) ->
      previews_out ("patch_previews." ^ name)
        (Acp.patch_previews ~cwd:fixture
           (Some (msg_obj [ ("patchText", Message.String text) ]))))
    patch_text_cases;
  previews_out "patch_previews.none" (Acp.patch_previews ~cwd:fixture None);
  previews_out "patch_previews.nofield"
    (Acp.patch_previews ~cwd:fixture (Some (msg_obj [])));
  (* permission_previews via metadata.files *)
  let files status file patch = Some (Message.Array [ file_diff_msg status file patch ]) in
  previews_out "perm_previews.modified"
    (Acp.permission_previews ~cwd:fixture "edit" None
       (files "modified" "a.txt" "@@ -2 +2 @@\n-beta\n+bravo\n"));
  previews_out "perm_previews.added"
    (Acp.permission_previews ~cwd:fixture "write" None
       (files "added" "new.txt" "@@ -0,0 +1 @@\n+fresh\n"));
  previews_out "perm_previews.deleted"
    (Acp.permission_previews ~cwd:fixture "edit" None
       (files "deleted" "b.txt" "@@ -1,2 +0,0 @@\n-one\n-two\n"));
  previews_out "perm_previews.missing_file"
    (Acp.permission_previews ~cwd:fixture "edit" None
       (files "modified" "nope.txt" "@@ -1 +1 @@\n-x\n+y\n"));
  previews_out "perm_previews.bad_patch"
    (Acp.permission_previews ~cwd:fixture "edit" None
       (files "modified" "a.txt" "garbage"));
  previews_out "perm_previews.patch_tool"
    (Acp.permission_previews ~cwd:fixture "apply_patch"
       (Some (msg_obj [ ("patchText", Message.String
          "*** Begin Patch\n*** Add File: z.txt\n+zed\n*** End Patch") ]))
       None);
  previews_out "perm_previews.none"
    (Acp.permission_previews ~cwd:fixture "edit" None None)

let () =
  let preview path = { Acp.path; old_text = None; new_text = "x" } in
  List.iter
    (fun (name, tool, input, previews) ->
      out ("perm_title." ^ name)
        (Option.value (Acp.permission_title tool input previews) ~default:"<none>"))
    [ ("multi", "edit", None, [ preview "/a"; preview "/b" ]);
      ("ext_desc", "external_directory",
       Some (msg_obj [ ("description", Message.String "d"); ("command", Message.String "c") ]), []);
      ("ext_cmd", "external_directory",
       Some (msg_obj [ ("command", Message.String "c"); ("parentDir", Message.String "/p") ]), []);
      ("ext_parent", "external_directory",
       Some (msg_obj [ ("parentDir", Message.String "/p") ]), []);
      ("webfetch", "webfetch", Some (msg_obj [ ("url", Message.String "https://e") ]), []);
      ("websearch", "websearch", Some (msg_obj [ ("query", Message.String "q") ]), []);
      ("grep", "grep", Some (msg_obj [ ("pattern", Message.String "pat") ]), []);
      ("read_path", "read", Some (msg_obj [ ("path", Message.String "/a") ]), []);
      ("read_filepath", "read", Some (msg_obj [ ("filePath", Message.String "/b") ]), []);
      ("read_preview", "read", None, [ preview "/prev" ]);
      ("read_none", "read", None, []);
      ("shell", "bash", Some (msg_obj [ ("command", Message.String "ls") ]), []) ];
  out_jsons "locations_of_paths"
    (Acp.locations_of_paths ~cwd:"/work"
       [ Some "b.txt"; Some "/a.txt"; Some "b.txt"; Some ""; None; Some "a.txt" ])

let perm_request ?tool_name ?tool_input ?save ?source ?files ~action ~resources () =
  Permission.make_request ~id:"per_1" ?tool_name ?tool_input ?save ?source
    ?files ~session_id:"ses_1" ~action ~resources ()

let () =
  List.iter
    (fun (name, tool, input, req) ->
      out_jsons ("perm_locations." ^ name)
        (Acp.permission_locations ~cwd:fixture tool input req))
    [ ("shell_workdir", "bash",
       Some (msg_obj [ ("workdir", Message.String "sub") ]),
       perm_request ~action:"bash" ~resources:[] ());
      ("shell_cwd_field", "bash",
       Some (msg_obj [ ("cwd", Message.String "/else") ]),
       perm_request ~action:"bash" ~resources:[] ());
      ("shell_default", "bash", Some (msg_obj []),
       perm_request ~action:"bash" ~resources:[] ());
      ("read", "read", Some (msg_obj [ ("path", Message.String "a.txt") ]),
       perm_request ~action:"read" ~resources:[] ());
      ("patch", "apply_patch",
       Some (msg_obj [ ("patchText", Message.String
          "*** Begin Patch\n*** Add File: n.txt\n+x\n*** Update File: a.txt\n*** Move to: m.txt\n@@\n-alpha\n+A\n*** Delete File: b.txt\n*** End Patch") ]),
       perm_request ~action:"edit" ~resources:[] ());
      ("patch_bad", "patch", Some (msg_obj [ ("patchText", Message.String "junk") ]),
       perm_request ~action:"edit" ~resources:[ "/res/*" ] ());
      ("external", "external_directory",
       Some (msg_obj [ ("filepath", Message.String "/ext/f") ]),
       perm_request ~action:"external_directory" ~resources:[] ());
      ("grep_path", "grep", Some (msg_obj [ ("path", Message.String "sub") ]),
       perm_request ~action:"grep" ~resources:[] ());
      ("grep_nopath", "grep", Some (msg_obj []),
       perm_request ~action:"grep" ~resources:[ "/r" ] ());
      ("fallback_read", "unknown_tool", None,
       perm_request ~action:"read" ~resources:[ "/a/*"; "/b"; ""; "/c*"; "/d?" ] ());
      ("fallback_edit", "unknown_tool", None,
       perm_request ~action:"edit" ~resources:[ "rel.txt" ] ());
      ("fallback_other", "unknown_tool", None,
       perm_request ~action:"webfetch" ~resources:[ "/a" ] ()) ]

let child = { Acp.child_id = "ses_child"; parent_id = "ses_parent"; depth = 2;
              child_title = Some "Kid" }
let child_notitle = { child with Acp.child_title = None }

let () =
  out_json "child_meta" (Acp.child_meta child);
  out_json "child_meta_notitle" (Acp.child_meta child_notitle);
  out "child_tool_id" (Acp.child_tool_call_id (Some child) "t1");
  out "child_tool_id_none" (Acp.child_tool_call_id None "t1");
  out "child_prefix" (Acp.child_prefix_title (Some child) "Read");
  out "child_prefix_notitle" (Acp.child_prefix_title (Some child_notitle) "Read");
  out "child_prefix_none" (Acp.child_prefix_title None "Read");
  out "child_method" Acp.child_update_method;
  out "child_key" Acp.child_meta_key;
  List.iter
    (fun (name, update) -> out_json ("child_project." ^ name) (Acp.child_project child update))
    [ ("tool", obj [ ("sessionUpdate", str "tool_call"); ("toolCallId", str "t1");
                     ("title", str "Read") ]);
      ("tool_meta", obj [ ("sessionUpdate", str "tool_call_update");
                          ("toolCallId", str "t1"); ("title", str "Read");
                          ("_meta", obj [ ("keep", num 1) ]) ]);
      ("meta_nonobj", obj [ ("sessionUpdate", str "agent_message_chunk");
                            ("_meta", str "x") ]);
      ("chunk", obj [ ("sessionUpdate", str "agent_message_chunk");
                      ("content", obj [ ("type", str "text"); ("text", str "hi") ]) ]);
      ("non_obj", str "plain") ];
  out_json "child_params_update"
    (Acp.child_update_params ~root_session_id:"ses_root" child
       (Acp.Child_update (obj [ ("sessionUpdate", str "agent_message_chunk") ])));
  out_json "child_params_status"
    (Acp.child_update_params ~root_session_id:"ses_root" child_notitle
       (Acp.Child_status { status = "failed"; error = Some ("E", "boom") }));
  out_json "child_params_status_ok"
    (Acp.child_update_params ~root_session_id:"ses_root" child
       (Acp.Child_status { status = "completed"; error = None }));
  out_json "child_notif"
    (Acp.child_update_notification ~root_session_id:"ses_root" child
       (Acp.Child_status { status = "running"; error = None }))

let () =
  List.iter
    (fun (name, req, child_opt) ->
      out_json ("perm_params." ^ name)
        (Acp.permission_params ?child:child_opt ~cwd:fixture req))
    [ ("shell", perm_request ~tool_name:"bash"
          ~tool_input:(msg_obj [ ("command", Message.String "ls -la") ])
          ~action:"bash" ~resources:[] (), None);
      ("shell_cwd", perm_request ~tool_name:"bash"
          ~tool_input:(msg_obj [ ("command", Message.String "ls");
                                 ("cwd", Message.String "/else") ])
          ~action:"bash" ~resources:[] (), None);
      ("shell_save", perm_request ~tool_name:"bash" ~save:[ "ls *" ]
          ~tool_input:(msg_obj [ ("cmd", Message.String "ls") ])
          ~action:"bash" ~resources:[] (), None);
      ("shell_save_empty", perm_request ~tool_name:"bash" ~save:[]
          ~tool_input:(msg_obj []) ~action:"bash" ~resources:[] (), None);
      ("read", perm_request ~tool_name:"read"
          ~tool_input:(msg_obj [ ("path", Message.String "a.txt") ])
          ~action:"read" ~resources:[] (), None);
      ("edit_files", perm_request ~tool_name:"edit"
          ~tool_input:(msg_obj [ ("path", Message.String "a.txt") ])
          ~files:(Message.Array [ file_diff_msg "modified" "a.txt" "@@ -1 +1 @@\n-alpha\n+ALPHA\n" ])
          ~action:"edit" ~resources:[] (), None);
      ("no_tool", perm_request ~action:"read" ~resources:[ "/a/*" ] (), None);
      ("source", perm_request ~tool_name:"grep"
          ~source:{ Permission.message_id = "m1"; id = "call_9" }
          ~tool_input:(msg_obj [ ("pattern", Message.String "x") ])
          ~action:"grep" ~resources:[] (), None);
      ("child", perm_request ~tool_name:"read"
          ~tool_input:(msg_obj [ ("path", Message.String "a.txt") ])
          ~action:"read" ~resources:[] (), Some child);
      ("child_no_tool", perm_request ~action:"edit" ~resources:[ "/x" ] (),
       Some child_notitle);
      ("input_nonobj", perm_request ~tool_name:"custom"
          ~tool_input:(Message.String "raw") ~action:"custom" ~resources:[] (), None) ]

let () =
  List.iter
    (fun (name, tool, input) ->
      out ("tool_title." ^ name)
        (Option.value (Acp.tool_title tool input) ~default:"<none>");
      out_jsons ("tool_locations." ^ name) (Acp.tool_locations ~cwd:fixture tool input);
      out_json ("raw_input." ^ name) (Acp.raw_input_json ~cwd:fixture tool input);
      out_json ("pending." ^ name)
        (Acp.pending_tool_call ~cwd:fixture ~tool_call_id:"t1" ~tool_name:tool ~input);
      out_json ("running." ^ name)
        (Acp.running_tool_update ~cwd:fixture ~tool_call_id:"t1" ~tool_name:tool ~input))
    [ ("shell", "bash", Some (msg_obj [ ("command", Message.String "make") ]));
      ("shell_cmd", "bash", Some (msg_obj [ ("cmd", Message.String "make") ]));
      ("shell_none", "bash", None);
      ("read", "read", Some (msg_obj [ ("path", Message.String "a.txt") ]));
      ("custom", "custom", Some (Message.Int 5)) ];
  List.iter
    (fun text ->
      out ("read_display." ^ esc text)
        (Option.value (Acp.read_display_text text) ~default:"<none>"))
    [ ""; "plain"; "{\"content\":\"page\",\"type\":\"text-page\"}";
      "{\"content\":\"utf\",\"encoding\":\"utf8\"}";
      "{\"content\":\"x\",\"type\":\"other\"}";
      "{\"entries\":[\"a.txt\",{\"path\":\"b.txt\"},{\"no\":1},5]}";
      "{\"entries\":[]}"; "{bad json"; "{\"content\":5,\"type\":\"text-page\"}" ];
  let content =
    [ Message.ToolText { text = "hello" };
      Message.ToolFile { uri = "data:image/png;base64,QUJD"; mime = "image/png"; name = None };
      Message.ToolFile { uri = "data:text/plain;base64,SGk="; mime = "text/plain"; name = None };
      Message.ToolFile { uri = "file:///a.png"; mime = "image/png"; name = Some "a" };
      Message.ToolFile { uri = "data:image/png;base64"; mime = "image/png"; name = None } ]
  in
  out_jsons "tool_content" (Acp.tool_content_json content);
  out_json "metadata_json"
    (Option.value (Acp.metadata_json (Some [ ("k", Message.Int 1) ])) ~default:Json.Null);
  out_bool "metadata_none" (Acp.metadata_json None = None);
  List.iter
    (fun (name, tool, content, metadata) ->
      out_json ("completed." ^ name)
        (Acp.completed_tool_update ~cwd:fixture ~tool_call_id:"t1" ~tool_name:tool
           ~input:(Some (msg_obj [ ("path", Message.String "a.txt") ]))
           ~metadata ~content);
      out_json ("error_update." ^ name)
        (Acp.error_tool_update ~cwd:fixture ~tool_call_id:"t1" ~tool_name:tool
           ~input:(Some (msg_obj [ ("path", Message.String "a.txt") ]))
           ~metadata ~content ~error:"it broke"))
    [ ("read_page", "read",
       [ Message.ToolText { text = "{\"content\":\"page body\",\"type\":\"text-page\"}" } ],
       Some [ ("exit", Message.Int 0) ]);
      ("read_plain", "read", [ Message.ToolText { text = "raw" } ], None);
      ("mixed", "bash", content, Some []);
      ("empty", "bash", [], None) ]

let () =
  (* with_completed_diffs *)
  let update content =
    obj [ ("sessionUpdate", str "tool_call_update"); ("toolCallId", str "t1");
          ("status", str "completed"); ("content", arr content) ]
  in
  let source tool input files =
    { Acp.tool_name = tool; input;
      metadata = Option.map (fun f -> [ ("files", f) ]) files }
  in
  let files status file patch = Message.Array [ file_diff_msg status file patch ] in
  List.iter
    (fun (name, src, upd) ->
      out_json ("completed_diffs." ^ name)
        (Acp.with_completed_diffs ~cwd:fixture src upd))
    [ ("modified", source "edit" None (Some (files "modified" "a.txt" "@@ -1 +1 @@\n-OLD\n+alpha\n")),
       update []);
      ("added", source "write" None (Some (files "added" "a.txt" "@@ -0,0 +1 @@\n+alpha\n")),
       update [ obj [ ("type", str "content") ] ]);
      ("deleted", source "edit" None (Some (files "deleted" "gone.txt" "@@ -1 +0,0 @@\n-x\n")),
       update []);
      ("missing", source "edit" None (Some (files "modified" "nope.txt" "@@ -1 +1 @@\n-x\n+y\n")),
       update []);
      ("execute", source "execute" None (Some (files "modified" "a.txt" "@@ -1 +1 @@\n-OLD\n+alpha\n")),
       update []);
      ("not_update", source "edit" None (Some (files "modified" "a.txt" "@@ -1 +1 @@\n-OLD\n+alpha\n")),
       obj [ ("sessionUpdate", str "tool_call") ]);
      ("no_files", source "edit" None None, update []);
      ("no_content_field", source "edit" None (Some (files "added" "a.txt" "x")),
       obj [ ("sessionUpdate", str "tool_call_update") ]);
      ("patch_rebuild",
       source "apply_patch"
         (Some (msg_obj [ ("patchText", Message.String
            "*** Begin Patch\n*** Update File: a.txt\n@@\n-alpha\n+ALPHA\n beta\n*** End Patch") ]))
         (Some (files "modified" "a.txt" "@@ -1,2 +1,2 @@\n-alpha\n+ALPHA\n beta\n")),
       update []) ]

(* ---------- replay ---------- *)

let base id : Message.base = { id; metadata = None; time_created = 1700000000000L }
let model_ref : Message.model_ref = { id = "m1"; providerID = "p1"; variant = None }

let assistant id content : Message.t =
  Message.Assistant
    { base = base id; agent = "build"; model = model_ref; credentialID = None;
      content; snapshot = None; finish = Some "stop"; rawFinish = None;
      native = None; cost = None; tokens = None; error = None; retry = None;
      time_first_token = None; time_streamed = None;
      time_completed = Some 1700000001000L }

let () =
  let file_msg fields = msg_obj fields in
  List.iter
    (fun (name, file) ->
      match Acp.replay_file_chunk ~message_id:"m1" file with
      | None -> out ("replay_file." ^ name) "<none>"
      | Some chunk -> out_json ("replay_file." ^ name) chunk)
    [ ("uri_file", file_msg [ ("mime", Message.String "text/plain"); ("name", Message.String "a.txt");
                              ("source", msg_obj [ ("type", Message.String "uri");
                                                   ("uri", Message.String "file:///work/a.txt") ]) ]);
      ("uri_https", file_msg [ ("source", msg_obj [ ("type", Message.String "uri");
                                                    ("uri", Message.String "https://e.com/a") ]) ]);
      ("data_image", file_msg [ ("mime", Message.String "image/png"); ("name", Message.String "cat.png");
                                ("data", Message.String "QUJD") ]);
      ("data_text", file_msg [ ("mime", Message.String "text/plain"); ("name", Message.String "note.txt");
                               ("data", Message.String "aGVsbG8=") ]);
      ("data_json", file_msg [ ("mime", Message.String "application/json"); ("data", Message.String "e30=") ]);
      ("data_blob", file_msg [ ("mime", Message.String "application/pdf"); ("name", Message.String "doc.pdf");
                               ("data", Message.String "QUJD") ]);
      ("data_bad_b64", file_msg [ ("mime", Message.String "text/plain"); ("data", Message.String "!!!") ]);
      ("no_fields", file_msg []);
      ("non_obj", Message.String "x");
      ("source_nonuri", file_msg [ ("mime", Message.String "image/gif"); ("data", Message.String "R0lH");
                                   ("source", msg_obj [ ("type", Message.String "data") ]) ]) ];
  let err type_ message : Message.error =
    { type_; message; status = None; retryAfterMs = None }
  in
  List.iter
    (fun (name, standard, status) ->
      out_jsons ("replay_compaction." ^ name)
        (Acp.replay_compaction ~standard ~message_id:"m1" ~reason:"auto" status))
    [ ("running", true, Message.Compaction_running { summary = "s" });
      ("running_marker", false, Message.Compaction_running { summary = "s" });
      ("completed", true, Message.Compaction_completed
         { model = None; credentialID = None; native_messages = None;
           native_extra = []; summary = "sum"; cost = None; tokens = None });
      ("completed_empty", true, Message.Compaction_completed
         { model = None; credentialID = None; native_messages = None;
           native_extra = []; summary = ""; cost = None; tokens = None });
      ("completed_marker", false, Message.Compaction_completed
         { model = None; credentialID = None; native_messages = None;
           native_extra = []; summary = "sum"; cost = None; tokens = None });
      ("failed", true, Message.Compaction_failed { error = err "x" "bad"; cost = None; tokens = None });
      ("failed_aborted", true, Message.Compaction_failed { error = err "aborted" "stop"; cost = None; tokens = None });
      ("failed_interrupted", true, Message.Compaction_failed
         { error = err "compaction.interrupted" "stop"; cost = None; tokens = None });
      ("failed_empty_msg", true, Message.Compaction_failed { error = err "x" ""; cost = None; tokens = None });
      ("failed_multiline", true, Message.Compaction_failed
         { error = err "compaction.failed" "line1\nline2"; cost = None; tokens = None });
      ("failed_marker", false, Message.Compaction_failed { error = err "x" "bad"; cost = None; tokens = None }) ]

let history_messages : Message.t list =
  [ Message.User { base = base "msg_u1"; text = "hi there";
                   files = Some [ msg_obj [ ("mime", Message.String "text/plain");
                                            ("name", Message.String "a.txt");
                                            ("data", Message.String "aGk=") ] ];
                   agents = None; skills = None };
    assistant "msg_a1"
      [ Message.Reasoning { text = "think1"; native = None;
                            time_created = None; time_completed = None };
        Message.Text { text = "answer"; native = None };
        Message.Reasoning { text = "think2"; native = None;
                            time_created = None; time_completed = None };
        Message.Compaction_part { provider = "p"; id = None; encrypted = None; text = None };
        Message.Tool { id = "call1"; name = "read"; executed = None; native = None;
                       state = Message.Completed
                         { input = [ ("path", Message.String "a.txt") ];
                           content = [ Message.ToolText { text = "alpha" } ];
                           metadata = Some [ ("exit", Message.Int 0) ] };
                       time_created = 1L; time_ran = None; time_completed = Some 2L };
        Message.Tool { id = "call2"; name = "bash"; executed = None; native = None;
                       state = Message.Streaming { input = "{\"comm" };
                       time_created = 1L; time_ran = None; time_completed = None };
        Message.Tool { id = "call3"; name = "bash"; executed = None; native = None;
                       state = Message.Running
                         { input = [ ("command", Message.String "ls") ];
                           metadata = []; data = None };
                       time_created = 1L; time_ran = None; time_completed = None };
        Message.Tool { id = "call4"; name = "grep"; executed = None; native = None;
                       state = Message.Error
                         { input = [ ("pattern", Message.String "x") ];
                           error = { type_ = "unknown"; message = "no match";
                                     status = None; retryAfterMs = None };
                           content = None; metadata = None };
                       time_created = 1L; time_ran = None; time_completed = Some 2L } ];
    Message.System { base = base "msg_s1"; text = "sys"; description = None };
    Message.Compaction { base = base "msg_c1"; reason = "manual";
                         status = Message.Compaction_completed
                           { model = None; credentialID = None; native_messages = None;
                             native_extra = []; summary = "done"; cost = None; tokens = None } } ]

let () =
  List.iteri
    (fun i m ->
      out_jsons (Printf.sprintf "replay.%d" i) (Acp.replay_updates ~cwd:fixture m);
      out_jsons (Printf.sprintf "replay_compact.%d" i)
        (Acp.replay_updates ~compaction:true ~cwd:fixture m))
    history_messages;
  out_int "replay_page_size" Acp.replay_page_size

(* ---------- server scenarios ---------- *)

let catalog_full : Acp.catalog =
  { models =
      [ { provider_id = "prov-b"; provider_name = "B Prov"; model_id = "m2";
          model_name = "Model Two"; variants = [ "low"; "high_x" ] };
        { provider_id = "prov-a"; provider_name = "A Prov"; model_id = "m1";
          model_name = "Model One"; variants = [ "default"; "max" ] };
        { provider_id = "prov-a"; provider_name = "A Prov"; model_id = "m0";
          model_name = "Aardvark"; variants = [] } ];
    modes =
      [ { mode_id = "build"; mode_name = "Build"; mode_description = Some "Build it" };
        { mode_id = "plan"; mode_name = "Plan"; mode_description = Some "" };
        { mode_id = "chat"; mode_name = "Chat"; mode_description = None } ];
    default_model = Some ("prov-a", "m1");
    default_mode = Some "plan";
    commands = [ ("init", "Init project") ];
    skills = [ ("review", "Review code") ] }

let persist_log = ref []
let cancel_log = ref []
let steer_log = ref []
let server_ref : Acp.server option ref = ref None

let turn ~session_id ~prompt ~emit =
  let text = prompt.Acp.text in
  if text = "emit2" then begin
    emit (Acp.agent_message_chunk ~message_id:"msg_t" "part1");
    emit (Acp.agent_message_chunk ~message_id:"msg_t" "part2");
    Ok (Acp.prompt_response ~terminal:Acp.Succeeded
          ~usage:{ Acp.input_tokens = 3; output_tokens = 4; reasoning_tokens = 1;
                   cache_read_tokens = 0; cache_write_tokens = 0 } ())
  end
  else if text = "fail" then Error (Acp.service_failure "turn failed")
  else if text = "cancelme" then begin
    (match !server_ref with
     | Some server ->
         Acp.cancel server (obj [ ("sessionId", str session_id) ])
     | None -> ());
    Ok (Acp.prompt_response ~terminal:Acp.Succeeded ())
  end
  else if text = "elicit" then begin
    match !server_ref with
    | Some server -> (
        match Acp.elicit server (obj [ ("message", str "pick") ]) with
        | Ok reply -> Ok (obj [ ("stopReason", str "end_turn"); ("reply", reply) ])
        | Error e -> Error e)
    | None -> Error (Acp.from_unknown ())
  end
  else if text = "perm" then begin
    match !server_ref with
    | Some server -> (
        let req =
          perm_request ~tool_name:"bash"
            ~tool_input:(msg_obj [ ("command", Message.String "ls") ])
            ~action:"bash" ~resources:[] ()
        in
        match Acp.request_permission server ~cwd:fixture req with
        | Ok reply ->
            Ok (obj [ ("stopReason", str "end_turn");
                      ("reply", str (match reply with
                                     | Permission.Once -> "once"
                                     | Permission.Always -> "always"
                                     | Permission.Reject -> "reject")) ])
        | Error e -> Error e)
    | None -> Error (Acp.from_unknown ())
  end
  else if text = "child" then begin
    (match !server_ref with
     | Some server ->
         Acp.emit_child_live server ~root_session_id:session_id child
           (Acp.Child_update
              (Acp.tool_call ~tool_call_id:"ct1" ~title:"Read" ()));
         Acp.emit_child_live server ~root_session_id:session_id child
           (Acp.Child_status { status = "completed"; error = None });
         Acp.emit_session_update server ~session_id
           (Acp.agent_message_chunk ~message_id:"msg_bg" "background");
         Acp.emit_title_update server ~session_id ~title:"New Title";
         Acp.emit_title_update server ~session_id:"ses_unattached" ~title:"Nope"
     | None -> ());
    Ok (Acp.prompt_response ~terminal:Acp.Succeeded ())
  end
  else
    Ok (obj [ ("stopReason", str "end_turn");
              ("echo", str text);
              ("files", arr (List.map (fun (uri, _) -> str uri) prompt.Acp.files));
              ("synthetic", arr (List.map str prompt.Acp.synthetic));
              ("slash", match prompt.Acp.slash with
                        | None -> Json.Null
                        | Some (n, a) -> str (n ^ "|" ^ a)) ])

let make_server ?catalog_for ?(catalog = catalog_full) ?db ?config_options () =
  let store = Session_store.create_store () in
  let server =
    Acp.create_server ~version:"1.2.3" ?catalog_for ?config_options
      ~catalog:(fun () -> catalog)
      ~catalog_poll:(0.001, 0.01) ~store
      ~persist:(fun s -> persist_log := !persist_log @ [ Session.id s ])
      ?db ~turn ()
  in
  server.cancel_handler <- Some (fun id -> cancel_log := !cancel_log @ [ id ]);
  server.steer_handler <-
    Some
      (fun session_id prompt ->
        steer_log := !steer_log @ [ session_id ^ "|" ^ prompt.Acp.text ];
        prompt.Acp.text = "steer-ok");
  server_ref := Some server;
  (server, store)

let seed_session store id ~directory ?title ?parentID ?agent ?model
    ?(created = 1700000000000L) ?(updated = 1700000005000L) messages =
  let session =
    Session.create ?parentID ?title ?agent ?model
      ~location:{ Session.directory; workspaceID = None }
      ~time_created:created ~time_updated:updated id
  in
  List.iter (fun m -> ignore (Session.add_message session m)) messages;
  session.Session.time_updated <- updated;
  ignore (Session_store.put store session);
  session

let handle_out name server message =
  out_jsons name (Acp.handle server message)

let req id method_ params =
  obj [ ("jsonrpc", str "2.0"); ("id", id); ("method", str method_);
        ("params", params) ]

let () =
  let server, store = make_server () in
  let seeded =
    seed_session store "ses_seed1" ~directory:fixture ~title:"Seeded"
      ~agent:"build" ~model:model_ref history_messages
  in
  ignore seeded;
  ignore (seed_session store "ses_seed2" ~directory:"/elsewhere" []);
  ignore (seed_session store "ses_child1" ~directory:fixture
            ~parentID:"ses_seed1" []);
  handle_out "srv.initialize" server
    (req (num 1) "initialize"
       (obj [ ("clientCapabilities",
               obj [ ("_meta", obj [ ("opencode/child-session-updates", Json.Bool true) ]);
                     ("elicitation", obj [ ("form", obj []) ]);
                     ("session", obj [ ("compaction", obj []) ]) ]) ]));
  handle_out "srv.auth_ok" server
    (req (str "a1") "authenticate" (obj [ ("methodId", str "opencode-login") ]));
  handle_out "srv.auth_bad" server
    (req (num 2) "authenticate" (obj [ ("methodId", str "no") ]));
  handle_out "srv.unknown_method" server (req (num 3) "session/nope" (obj []));
  handle_out "srv.no_method" server (obj [ ("id", num 4); ("params", obj []) ]);
  out_jsons "srv.notification_ignored"
    (Acp.handle server (obj [ ("method", str "session/whatever"); ("params", obj []) ]));
  out_jsons "srv.cancel_notification"
    (Acp.handle server
       (obj [ ("method", str "session/cancel");
              ("params", obj [ ("sessionId", str "ses_seed1") ]) ]));
  out "srv.cancel_log" (String.concat "," !cancel_log);
  handle_out "srv.new" server
    (req (num 5) "session/new"
       (obj [ ("cwd", str fixture);
              ("additionalDirectories", arr [ str "/extra"; str "/extra/" ]);
              ("mcpServers", arr [ obj [ ("name", str "fs") ];
                                   obj [ ("type", str "http"); ("url", str "https://e") ] ]) ]));
  handle_out "srv.new_bad_cwd" server
    (req (num 6) "session/new" (obj [ ("cwd", str "relative") ]));
  handle_out "srv.new_bad_mcp" server
    (req (num 7) "session/new"
       (obj [ ("cwd", str fixture);
              ("mcpServers", arr [ obj [ ("type", str "sse") ] ]) ]));
  handle_out "srv.load" server
    (req (num 8) "session/load"
       (obj [ ("sessionId", str "ses_seed1"); ("cwd", str fixture) ]));
  handle_out "srv.load_missing" server
    (req (num 9) "session/load"
       (obj [ ("sessionId", str "ses_nope"); ("cwd", str fixture) ]));
  handle_out "srv.load_bad_id" server
    (req (num 10) "session/load"
       (obj [ ("sessionId", str "xyz"); ("cwd", str fixture) ]));
  handle_out "srv.load_mismatch" server
    (req (num 11) "session/load"
       (obj [ ("sessionId", str "ses_seed2"); ("cwd", str fixture) ]));
  handle_out "srv.resume" server
    (req (num 12) "session/resume"
       (obj [ ("sessionId", str "ses_seed1"); ("cwd", str (fixture ^ "/")) ]));
  handle_out "srv.list" server (req (num 13) "session/list" (obj []));
  handle_out "srv.list_cwd" server
    (req (num 14) "session/list" (obj [ ("cwd", str fixture) ]));
  handle_out "srv.list_bad_cwd" server
    (req (num 15) "session/list" (obj [ ("cwd", str "rel") ]));
  handle_out "srv.set_mode" server
    (req (num 16) "session/set_mode"
       (obj [ ("sessionId", str "ses_seed1"); ("modeId", str "plan") ]));
  handle_out "srv.set_mode_bad" server
    (req (num 17) "session/set_mode"
       (obj [ ("sessionId", str "ses_seed1"); ("modeId", str "nope") ]));
  handle_out "srv.set_mode_missing" server
    (req (num 18) "session/set_mode" (obj [ ("sessionId", str "ses_seed1") ]));
  handle_out "srv.set_mode_unattached" server
    (req (num 19) "session/set_mode"
       (obj [ ("sessionId", str "ses_seed2"); ("modeId", str "plan") ]));
  List.iteri
    (fun i (config_id, value) ->
      handle_out (Printf.sprintf "srv.set_config.%d" i) server
        (req (num (20 + i)) "session/set_config_option"
           (obj [ ("sessionId", str "ses_seed1"); ("configId", str config_id);
                  ("value", str value) ])))
    [ ("model", "prov-b/m2"); ("effort", "high_x"); ("effort", "default");
      ("model", "prov-a/m1/max"); ("model", "prov-a/m1");
      ("model", "prov-a/m0"); ("effort", "low");
      ("model", "nope/m"); ("model", "prov-a/nope/variant");
      ("mode", "chat"); ("mode", "nope"); ("unknown_cfg", "x") ];
  handle_out "srv.set_config_nonstring" server
    (req (num 40) "session/set_config_option"
       (obj [ ("sessionId", str "ses_seed1"); ("configId", str "model");
              ("value", num 1) ]));
  handle_out "srv.prompt_echo" server
    (req (num 41) "session/prompt"
       (obj [ ("sessionId", str "ses_seed1");
              ("prompt", arr [ obj [ ("type", str "text"); ("text", str "hello acp") ] ]) ]));
  handle_out "srv.prompt_emit" server
    (req (num 42) "session/prompt"
       (obj [ ("sessionId", str "ses_seed1");
              ("prompt", arr [ obj [ ("type", str "text"); ("text", str "emit2") ] ]) ]));
  handle_out "srv.prompt_fail" server
    (req (num 43) "session/prompt"
       (obj [ ("sessionId", str "ses_seed1");
              ("prompt", arr [ obj [ ("type", str "text"); ("text", str "fail") ] ]) ]));
  handle_out "srv.prompt_cancel" server
    (req (num 44) "session/prompt"
       (obj [ ("sessionId", str "ses_seed1");
              ("prompt", arr [ obj [ ("type", str "text"); ("text", str "cancelme") ] ]) ]));
  handle_out "srv.prompt_child" server
    (req (num 45) "session/prompt"
       (obj [ ("sessionId", str "ses_seed1");
              ("prompt", arr [ obj [ ("type", str "text"); ("text", str "child") ] ]) ]));
  handle_out "srv.prompt_unattached" server
    (req (num 46) "session/prompt"
       (obj [ ("sessionId", str "ses_seed2");
              ("prompt", arr [ obj [ ("type", str "text"); ("text", str "hi") ] ]) ]));
  handle_out "srv.prompt_bad_image" server
    (req (num 47) "session/prompt"
       (obj [ ("sessionId", str "ses_seed1");
              ("prompt", arr [ obj [ ("type", str "image") ] ]) ]));
  handle_out "srv.steer_ok" server
    (req (num 48) "_session/steering"
       (obj [ ("sessionId", str "ses_seed1");
              ("prompt", arr [ obj [ ("type", str "text"); ("text", str "steer-ok") ] ]) ]));
  handle_out "srv.steer_no" server
    (req (num 49) "_session/steering"
       (obj [ ("sessionId", str "ses_seed1");
              ("prompt", arr [ obj [ ("type", str "text"); ("text", str "later") ] ]) ]));
  handle_out "srv.steer_bad" server
    (req (num 50) "_session/steering" (obj [ ("sessionId", str "ses_seed1") ]));
  out "srv.steer_log" (String.concat "," !steer_log);
  handle_out "srv.fork" server
    (req (num 51) "session/fork"
       (obj [ ("sessionId", str "ses_seed1"); ("cwd", str fixture) ]));
  handle_out "srv.list_after_fork" server (req (num 52) "session/list" (obj []));
  handle_out "srv.close" server
    (req (num 53) "session/close" (obj [ ("sessionId", str "ses_seed1") ]));
  handle_out "srv.close_again" server
    (req (num 54) "session/close" (obj [ ("sessionId", str "ses_seed1") ]));
  handle_out "srv.delete_child" server
    (req (num 55) "session/delete" (obj [ ("sessionId", str "ses_child1") ]));
  handle_out "srv.delete_missing" server
    (req (num 56) "session/delete" (obj [ ("sessionId", str "ses_nope") ]));
  handle_out "srv.list_final" server (req (num 57) "session/list" (obj []));
  out "srv.persist_log" (String.concat "," !persist_log);
  out "srv.cancel_log_final" (String.concat "," !cancel_log);
  (* elicit / permission without a client channel *)
  out_result "srv.elicit_no_channel" (Acp.elicit server (obj []));
  (match Acp.request_permission server ~cwd:fixture
       (perm_request ~action:"read" ~resources:[] ()) with
   | Ok _ -> out "srv.perm_no_channel" "ok"
   | Error e -> out_json "srv.perm_no_channel.err" (Acp.error_json e));
  List.iter
    (fun (name, response) ->
      out ("perm_reply." ^ name)
        (match Acp.permission_reply_of_response response with
         | Permission.Once -> "once"
         | Permission.Always -> "always"
         | Permission.Reject -> "reject"))
    [ ("once", obj [ ("outcome", obj [ ("outcome", str "selected"); ("optionId", str "once") ]) ]);
      ("always", obj [ ("outcome", obj [ ("outcome", str "selected"); ("optionId", str "always") ]) ]);
      ("reject", obj [ ("outcome", obj [ ("outcome", str "selected"); ("optionId", str "reject") ]) ]);
      ("cancelled", obj [ ("outcome", obj [ ("outcome", str "cancelled") ]) ]);
      ("empty", obj []) ];
  (* handle_line *)
  out_jsons "line.empty" (Acp.handle_line server "");
  out_jsons "line.spaces" (Acp.handle_line server "   ");
  out_jsons "line.bad" (Acp.handle_line server "{nope");
  out_jsons "line.ok"
    (Acp.handle_line server
       "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"authenticate\",\"params\":{\"methodId\":\"opencode-login\"}}");
  out_jsons "line.notification"
    (Acp.handle_line server "{\"method\":\"session/cancel\",\"params\":{\"sessionId\":\"ses_x\"}}")

(* catalog_for scenarios: poll/reload/cache *)
let () =
  persist_log := [];
  let calls = ref [] in
  let script =
    ref [ Ok { Acp.empty_catalog with modes = catalog_full.Acp.modes };
          Ok catalog_full;
          Error (Acp.service_failure "catalog down");
          Ok { catalog_full with
               models = [ { provider_id = "p9"; provider_name = "P9";
                            model_id = "m9"; model_name = "Nine"; variants = [] } ] } ]
  in
  let catalog_for ~cwd =
    calls := !calls @ [ cwd ];
    match !script with
    | [] -> Ok catalog_full
    | x :: rest -> script := rest; x
  in
  let server, store = make_server ~catalog_for () in
  ignore (seed_session store "ses_cat1" ~directory:fixture []);
  handle_out "cat.new_poll" server
    (req (num 1) "session/new" (obj [ ("cwd", str fixture) ]));
  out "cat.calls1" (String.concat "," !calls);
  handle_out "cat.load_cached" server
    (req (num 2) "session/load"
       (obj [ ("sessionId", str "ses_cat1"); ("cwd", str fixture) ]));
  out "cat.calls2" (String.concat "," !calls);
  handle_out "cat.set_mode_reload_fail" server
    (req (num 3) "session/set_mode"
       (obj [ ("sessionId", str "ses_cat1"); ("modeId", str "nope") ]));
  out "cat.calls3" (String.concat "," !calls);
  handle_out "cat.set_config_reload" server
    (req (num 4) "session/set_config_option"
       (obj [ ("sessionId", str "ses_cat1"); ("configId", str "model");
              ("value", str "p9/m9") ]));
  out "cat.calls4" (String.concat "," !calls);
  (* catalog failure on new: no session *)
  let server2, _store2 =
    make_server
      ~catalog_for:(fun ~cwd:_ -> Error (Acp.catalog_not_ready Acp.Models)) ()
  in
  handle_out "cat.new_not_ready" server2
    (req (num 1) "session/new" (obj [ ("cwd", str fixture) ]));
  handle_out "cat.list_empty" server2 (req (num 2) "session/list" (obj []));
  (* empty fixed catalog: config seam fallback *)
  let server3, store3 =
    make_server ~catalog:Acp.empty_catalog
      ~config_options:(fun _ -> [ obj [ ("id", str "custom"); ("type", str "select") ] ]) ()
  in
  ignore (seed_session store3 "ses_plain" ~directory:fixture []);
  handle_out "plain.new" server3
    (req (num 1) "session/new" (obj [ ("cwd", str fixture) ]));
  handle_out "plain.load" server3
    (req (num 2) "session/load"
       (obj [ ("sessionId", str "ses_plain"); ("cwd", str fixture) ]));
  handle_out "plain.set_mode_any" server3
    (req (num 3) "session/set_mode"
       (obj [ ("sessionId", str "ses_plain"); ("modeId", str "anything") ]));
  handle_out "plain.set_config_any" server3
    (req (num 4) "session/set_config_option"
       (obj [ ("sessionId", str "ses_plain"); ("configId", str "model");
              ("value", str "x/y") ]));
  handle_out "plain.prompt" server3
    (req (num 5) "session/prompt"
       (obj [ ("sessionId", str "ses_plain");
              ("prompt", arr [ obj [ ("type", str "text"); ("text", str "hi") ] ]) ]))

(* fork with db + repl, close unprompted discard *)
let () =
  let db = Sqlite_store.create () in
  db.Sqlite_store.seqs := [ ("ses_db1", "msg_c1", 42) ];
  let server, store = make_server ~db () in
  ignore (seed_session store "ses_db1" ~directory:fixture ~title:"Work (fork #2)"
            history_messages);
  handle_out "db.fork" server
    (req (num 1) "session/fork"
       (obj [ ("sessionId", str "ses_db1"); ("cwd", str fixture) ]));
  out "db.repl_log" (String.concat ";" !Session_deep.repl_log);
  handle_out "db.list" server (req (num 2) "session/list" (obj []));
  (* close a never-prompted empty session discards it *)
  handle_out "db.new" server
    (req (num 3) "session/new" (obj [ ("cwd", str fixture) ]));
  let new_id =
    match Session_store.list store ~order:Session_store.Desc ~limit:100 () with
    | s :: _ -> Session.id s
    | [] -> "none"
  in
  handle_out "db.close_new" server
    (req (num 4) "session/close" (obj [ ("sessionId", str new_id) ]));
  handle_out "db.list_after_close" server (req (num 5) "session/list" (obj []));
  out_raw "db.iso" (Acp.iso_of_ms 1700000000123L);
  out_raw "db.iso_epoch" (Acp.iso_of_ms 0L);
  out_raw "db.iso_neg" (Acp.iso_of_ms (-1L))

(* serve_stdio over pipes: request/response interleave *)
let () =
  let server, store = make_server () in
  ignore (seed_session store "ses_stdio" ~directory:fixture []);
  let in_r, in_w = Unix.pipe () in
  let out_r, out_w = Unix.pipe () in
  let input = Unix.in_channel_of_descr in_r in
  let output = Unix.out_channel_of_descr out_w in
  let lines =
    [ "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"clientCapabilities\":{\"elicitation\":{\"form\":{}}}}}";
      "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"session/load\",\"params\":{\"sessionId\":\"ses_stdio\",\"cwd\":\""
      ^ fixture ^ "\"}}";
      "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"session/prompt\",\"params\":{\"sessionId\":\"ses_stdio\",\"prompt\":[{\"type\":\"text\",\"text\":\"elicit\"}]}}";
      "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"action\":\"accept\"}}";
      "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"session/prompt\",\"params\":{\"sessionId\":\"ses_stdio\",\"prompt\":[{\"type\":\"text\",\"text\":\"perm\"}]}}";
      "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"outcome\":{\"outcome\":\"selected\",\"optionId\":\"always\"}}}";
      "{bad line";
      "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"authenticate\",\"params\":{\"methodId\":\"opencode-login\"}}" ]
  in
  let writer =
    Thread.create
      (fun () ->
        List.iter
          (fun line ->
            ignore (Unix.write in_w (Bytes.of_string (line ^ "\n")) 0
                      (String.length line + 1));
            Thread.delay 0.05)
          lines;
        Unix.close in_w)
      ()
  in
  let serve_thread =
    Thread.create (fun () -> Acp.serve_stdio server ~input ~output ()) ()
  in
  Thread.join writer;
  Thread.join serve_thread;
  Unix.close out_w;
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec drain () =
    let n = Unix.read out_r chunk 0 4096 in
    if n > 0 then begin Buffer.add_subbytes buf chunk 0 n; drain () end
  in
  drain ();
  Unix.close out_r;
  let output_lines =
    String.split_on_char '\n' (Buffer.contents buf)
    |> List.filter (fun l -> l <> "")
    |> List.sort String.compare
  in
  List.iteri (fun i line -> out_raw (Printf.sprintf "stdio.%d" i) (esc line)) output_lines;
  out_bool "stdio.request_client_cleared" (server.request_client = None);
  out_bool "stdio.background_cleared" (server.background_write = None)
