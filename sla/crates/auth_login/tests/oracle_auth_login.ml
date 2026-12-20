(* Differential oracle for auth_login: runs the real
   lib/auth_login.ml (oracle_src copies) against a scripted
   mock client and dumps canonical lines; the SLA harness
   mirrors it case for case. *)

open Auth_login

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | ';' -> Buffer.add_string buf "\\;"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let show label text = Printf.printf "%s %s\n" label (esc text)
let show_bool label value = show label (if value then "true" else "false")
let show_int label value = show label (string_of_int value)

let show_result label = function
  | Ok () -> show label "ok"
  | Error message -> show label ("err:" ^ message)

let show_str_result label = function
  | Ok value -> show label ("ok:" ^ value)
  | Error message -> show label ("err:" ^ message)

(* --- builders --- *)

let cred_conn id label =
  Auth_models.Credential_connection
    { id; label; method_name = "key"; status = None; identity = None }

let env_conn name = Auth_models.Env_connection { name; status = None }

let integration ?(metadata_source = None) ?(methods = [])
    ?(connections = []) id name =
  {
    id;
    name;
    metadata_source;
    methods;
    connections;
    experimental_status = None;
  }

let key_method ?label ?form () = Key_method { label; form }
let oauth_method ?form id label = OAuth_method { id; label; form }
let command_method id label command = Command_method { id; label; command }
let external_method ?form id label = External_method { id; label; form }
let env_method names = Env_method { names }

let field ?title ?description ?required ?hidden ?when_ ?format ?min_length
    ?max_length ?pattern ?minimum ?maximum ?min_items ?max_items ?options
    ?option_descriptions ?placeholder ?custom ?default ?url key field_type =
  form_field ?title ?description ?required ?hidden ?when_ ?format
    ?min_length ?max_length ?pattern ?minimum ?maximum ?min_items
    ?max_items ?options ?option_descriptions ?placeholder ?custom ?default
    ?url ~key field_type

(* --- scripted mock client --- *)

type script = {
  events : event list ref;
  calls : string list ref;
  load_q : (integration list, string) result list ref;
  wellknown_q : (unit, string) result list ref;
  connect_key_q : (unit, string) result list ref;
  connect_external_q : (unit, string) result list ref;
  oauth_connect_q : (attempt, string) result list ref;
  oauth_status_q : (attempt_status, string) result list ref;
  oauth_complete_q : (unit, string) result list ref;
  command_connect_q : (command_attempt, string) result list ref;
  command_status_q : (command_status, string) result list ref;
  select_integration_q : (string, string) result list ref;
  select_method_q : (string, string) result list ref;
  prompt_secret_q : (string, string) result list ref;
  prompt_code_q : (string, string) result list ref;
  prompt_field_q : (Json.t option, string) result list ref;
  remove_q : (unit, string) result list ref;
  activate_q : (unit, string) result list ref;
}

let new_script () =
  {
    events = ref [];
    calls = ref [];
    load_q = ref [];
    wellknown_q = ref [];
    connect_key_q = ref [];
    connect_external_q = ref [];
    oauth_connect_q = ref [];
    oauth_status_q = ref [];
    oauth_complete_q = ref [];
    command_connect_q = ref [];
    command_status_q = ref [];
    select_integration_q = ref [];
    select_method_q = ref [];
    prompt_secret_q = ref [];
    prompt_code_q = ref [];
    prompt_field_q = ref [];
    remove_q = ref [];
    activate_q = ref [];
  }

let record script line = script.calls := !(script.calls) @ [ line ]

let pop script queue name =
  match !queue with
  | [] -> Error ("unscripted " ^ name)
  | value :: rest ->
      queue := rest;
      value

let answer_text = function
  | None -> "-"
  | Some answer -> Json.to_string (Json.Object answer)

let client_of script =
  {
    load_integrations =
      (fun () ->
        record script "load_integrations";
        pop script script.load_q "load_integrations");
    wellknown_add =
      (fun target ->
        record script ("wellknown_add:" ^ target);
        pop script script.wellknown_q "wellknown_add");
    connect_key =
      (fun ~integration_id ~key ~answer ->
        record script
          ("connect_key:" ^ integration_id ^ "|" ^ key ^ "|"
         ^ answer_text answer);
        pop script script.connect_key_q "connect_key");
    connect_external =
      (fun ~integration_id ~method_id ~answer ->
        record script
          ("connect_external:" ^ integration_id ^ "|" ^ method_id ^ "|"
         ^ answer_text answer);
        pop script script.connect_external_q "connect_external");
    oauth_connect =
      (fun ~integration_id ~method_id ~answer ~label ->
        record script
          ("oauth_connect:" ^ integration_id ^ "|" ^ method_id ^ "|"
         ^ answer_text answer ^ "|"
         ^ Option.value label ~default:"-");
        pop script script.oauth_connect_q "oauth_connect");
    oauth_status =
      (fun ~integration_id ~attempt_id ->
        record script ("oauth_status:" ^ integration_id ^ "|" ^ attempt_id);
        pop script script.oauth_status_q "oauth_status");
    oauth_complete =
      (fun ~integration_id ~attempt_id ~code ->
        record script
          ("oauth_complete:" ^ integration_id ^ "|" ^ attempt_id ^ "|" ^ code);
        pop script script.oauth_complete_q "oauth_complete");
    oauth_cancel =
      (fun ~integration_id ~attempt_id ->
        record script ("oauth_cancel:" ^ integration_id ^ "|" ^ attempt_id));
    command_connect =
      (fun ~integration_id ~method_id ->
        record script ("command_connect:" ^ integration_id ^ "|" ^ method_id);
        pop script script.command_connect_q "command_connect");
    command_status =
      (fun ~integration_id ~attempt_id ->
        record script ("command_status:" ^ integration_id ^ "|" ^ attempt_id);
        pop script script.command_status_q "command_status");
    command_cancel =
      (fun ~integration_id ~attempt_id ->
        record script ("command_cancel:" ^ integration_id ^ "|" ^ attempt_id));
    select_integration =
      (fun choices ->
        record script
          ("select_integration:"
          ^ String.concat ";"
              (List.map
                 (fun (choice : choice) ->
                   choice.value ^ ":" ^ choice.label ^ ":" ^ choice.category
                   ^ ":"
                   ^ if choice.connected then "1" else "0")
                 choices));
        pop script script.select_integration_q "select_integration");
    select_method =
      (fun options ->
        record script
          ("select_method:"
          ^ String.concat ";"
              (List.map (fun (id, label) -> id ^ "=" ^ label) options));
        pop script script.select_method_q "select_method");
    prompt_secret =
      (fun message ->
        record script ("prompt_secret:" ^ message);
        pop script script.prompt_secret_q "prompt_secret");
    prompt_code =
      (fun message ->
        record script ("prompt_code:" ^ message);
        pop script script.prompt_code_q "prompt_code");
    prompt_field =
      (fun (field : form_field) ->
        record script ("prompt_field:" ^ field.key);
        pop script script.prompt_field_q "prompt_field");
    sleep_ms = (fun ms -> record script ("sleep:" ^ string_of_int ms));
    emit = (fun event -> script.events := !(script.events) @ [ event ]);
  }

let event_text = function
  | Intro text -> "intro:" ^ text
  | Outro text -> "outro:" ^ text
  | Spinner_start text -> "spinner_start:" ^ text
  | Spinner_stop (text, code) ->
      "spinner_stop:" ^ text ^ ":" ^ string_of_int code
  | Log_info text -> "log_info:" ^ text
  | Log_step text -> "log_step:" ^ text
  | Log_success text -> "log_success:" ^ text
  | Log_error text -> "log_error:" ^ text
  | Log_message text -> "log_message:" ^ text
  | Open_url text -> "open_url:" ^ text

let dump_script label script =
  show (label ^ " events")
    (String.concat ";" (List.map event_text !(script.events)));
  show (label ^ " calls") (String.concat ";" !(script.calls))

let attempt ?(mode = "auto") ?(paste = false) ?notice id =
  {
    attempt_id = id;
    url = "https://auth.example/" ^ id;
    instructions = "Open the URL";
    mode;
    paste;
    notice;
    created_ms = 1000;
    expires_ms = 2000;
  }

let command_attempt id =
  {
    command_attempt_id = id;
    command_created_ms = 1000;
    command_expires_ms = 2000;
  }

(* --- methods / resolution / choices --- *)

let () =
  let integ = integration "acme" "Acme" in
  let methods =
    [
      key_method ();
      key_method ~label:"Token" ~form:[] ();
      oauth_method "oauth-a" "Browser";
      command_method "cmd" "Run it" [ "auth"; "--go" ];
      external_method "ext" "External";
      env_method [ "ACME_KEY" ];
    ]
  in
  List.iteri
    (fun i m ->
      show ("method_id " ^ string_of_int i) (method_id m);
      show ("method_label " ^ string_of_int i) (method_label integ m);
      show_bool ("method_form " ^ string_of_int i)
        (Option.is_some (method_form m)))
    methods;
  let mixed =
    integration
      ~methods:
        [
          key_method ();
          env_method [ "X" ];
          oauth_method "o1" "One";
          key_method ~label:"Second key" ();
          command_method "c1" "Cmd" [];
        ]
      "mix" "Mix"
  in
  show "connect_methods"
    (String.concat "," (List.map method_id (connect_methods mixed)));
  let sorted =
    sort_integrations
      [
        integration "zeta" "Zeta";
        integration "opencode-go" "Go";
        integration "alpha" "Alpha";
        integration "opencode-go" "Go Two";
      ]
  in
  show "sort_integrations"
    (String.concat ","
       (List.map (fun (i : integration) -> i.id ^ "/" ^ i.name) sorted));
  show "strip_slashes" (strip_trailing_slashes "https://x.example///");
  show "strip_slashes_all" (strip_trailing_slashes "///");
  show "strip_slashes_empty" (strip_trailing_slashes "")

let resolve_cases =
  [
    integration "acme" "Acme";
    integration "beta" "Beta";
    integration "beta-two" "Beta";
    integration "gamma" "Gamma Ray";
  ]

let () =
  List.iter
    (fun target ->
      show_str_result ("resolve_integration " ^ target)
        (Result.map
           (fun (i : integration) -> i.id)
           (resolve_integration resolve_cases target)))
    [
      "acme"; "acme///"; "ACME"; "beta"; "Beta"; "BETA"; "gamma ray";
      "Gamma Ray"; "missing"; ""; "/"; "acme/x";
    ];
  let methods =
    [
      key_method ();
      oauth_method "oauth-a" "Browser";
      command_method "cmd" "Run it" [];
      external_method "ext" "External";
      env_method [ "ACME_KEY" ];
    ]
  in
  List.iter
    (fun target ->
      show_str_result ("resolve_method " ^ target)
        (Result.map method_id (resolve_method methods target)))
    [
      "key"; "KEY"; "oauth-a"; "browser"; "BROWSER"; "cmd"; "run it";
      "ext"; "external"; "env"; "missing"; "";
    ];
  show_str_result "resolve_method empty"
    (Result.map method_id (resolve_method [] "key"));
  show_str_result "resolve_method key label"
    (Result.map method_id
       (resolve_method [ key_method ~label:"Token" () ] "token"));
  show_str_result "resolve_method ambiguous label"
    (Result.map method_id
       (resolve_method
          [ oauth_method "a" "Same"; external_method "b" "same" ]
          "SAME"));
  show_str_result "resolve_method ambiguous key"
    (Result.map method_id
       (resolve_method [ key_method (); key_method ~label:"Key" () ] "key"))

let () =
  let integrations =
    [
      integration ~methods:[ key_method () ] "zeta" "Zeta";
      integration ~methods:[ oauth_method "o" "O" ] "anthropic" "Anthropic";
      integration ~methods:[ key_method () ] "opencode-go" "OpenCode Go";
      integration
        ~methods:[ key_method () ]
        ~connections:[ cred_conn "c1" "Main" ]
        "opencode" "OpenCode";
      integration
        ~metadata_source:(Some "mcp")
        ~methods:[ external_method "e" "E" ]
        "mcp-tool" "MCP Tool";
      integration ~methods:[ env_method [ "X" ] ] "env-only" "Env Only";
      integration "no-methods" "No Methods";
      integration
        ~methods:[ key_method () ]
        ~connections:[ env_conn "GO_KEY" ]
        "google" "Google";
      integration ~methods:[ key_method () ] "beta-b" "Same Name";
      integration ~methods:[ key_method () ] "beta-a" "Same Name";
      integration
        ~metadata_source:(Some "other")
        ~methods:[ key_method () ]
        "other-src" "Other Src";
    ]
  in
  List.iter
    (fun (choice : choice) ->
      show "choice"
        (choice.value ^ "|" ^ choice.label ^ "|" ^ choice.category ^ "|"
        ^ if choice.connected then "1" else "0"))
    (login_choices integrations);
  let go_connected =
    [
      integration
        ~methods:[ key_method () ]
        ~connections:[ cred_conn "c9" "Go" ]
        "opencode-go" "OpenCode Go";
      integration ~methods:[ key_method () ] "zeta" "Zeta";
    ]
  in
  List.iter
    (fun (choice : choice) -> show "choice-go" choice.value)
    (login_choices go_connected);
  show_int "choices empty" (List.length (login_choices []))

(* --- field_active / validators --- *)

let () =
  let answer =
    [
      ("mode", Json.String "fast");
      ("tags", Json.Array [ Json.String "a"; Json.String "2"; Json.String "true" ]);
      ("count", Json.Number "2.0");
      ("flag", Json.Bool true);
      ("obj", Json.Object [ ("x", Json.Number "1") ]);
    ]
  in
  let cases =
    [
      ("external", field ~when_:[ ("mode", "eq", Json.String "slow") ] "f" "external");
      ("no-when", field "f" "string");
      ("eq-hit", field ~when_:[ ("mode", "eq", Json.String "fast") ] "f" "string");
      ("eq-miss", field ~when_:[ ("mode", "eq", Json.String "slow") ] "f" "string");
      ("neq-hit", field ~when_:[ ("mode", "neq", Json.String "slow") ] "f" "string");
      ("neq-miss", field ~when_:[ ("mode", "neq", Json.String "fast") ] "f" "string");
      ("missing", field ~when_:[ ("nope", "eq", Json.String "x") ] "f" "string");
      ("missing-neq", field ~when_:[ ("nope", "neq", Json.String "x") ] "f" "string");
      ("array-string", field ~when_:[ ("tags", "eq", Json.String "a") ] "f" "string");
      ("array-number", field ~when_:[ ("tags", "eq", Json.Number "2") ] "f" "string");
      ("array-bool", field ~when_:[ ("tags", "eq", Json.Bool true) ] "f" "string");
      ("array-miss", field ~when_:[ ("tags", "eq", Json.String "z") ] "f" "string");
      ("number-float", field ~when_:[ ("count", "eq", Json.Number "2") ] "f" "string");
      ("bool", field ~when_:[ ("flag", "eq", Json.Bool true) ] "f" "string");
      ("object", field ~when_:[ ("obj", "eq", Json.Object [ ("x", Json.Number "1.0") ]) ] "f" "string");
      ("multi", field ~when_:[ ("mode", "eq", Json.String "fast"); ("flag", "eq", Json.Bool true) ] "f" "string");
      ("multi-miss", field ~when_:[ ("mode", "eq", Json.String "fast"); ("flag", "eq", Json.Bool false) ] "f" "string");
      ("other-op", field ~when_:[ ("mode", "gt", Json.String "fast") ] "f" "string");
    ]
  in
  List.iter
    (fun (label, f) -> show_bool ("active " ^ label) (field_active f answer))
    cases;
  List.iter
    (fun text -> show_bool ("is_url " ^ text) (is_url text))
    [
      "http://x"; "https://x"; "http://"; "https://"; "ftp://x";
      "http:/x"; "HTTP://x"; ""; "http://x y";
    ];
  List.iter
    (fun text -> show_bool ("email " ^ text) (valid_email text))
    [
      "a@b.co"; "a@b"; "@b.co"; "a@.co"; "a b@c.co"; "a@b@c.co";
      "a@b.c d"; "a@b."; "first.last+tag@sub.example.com"; "";
    ];
  List.iter
    (fun text -> show_bool ("date " ^ text) (valid_date text))
    [
      "2024-02-29"; "2023-02-29"; "2000-02-29"; "1900-02-29";
      "2024-13-01"; "2024-00-10"; "2024-04-31"; "2024-04-30";
      "2024-1-01"; "20240101"; "abcd-01-01"; "2024-12-31"; "0000-01-01";
    ];
  List.iter
    (fun text -> show_bool ("form_url " ^ text) (form_valid_url text))
    [
      "https://example.com"; "mailto:a@b.co"; "a:b"; ":x"; "a:";
      "1http://x"; "ht tp://x"; "scheme+tag:x"; "a b:c"; "x:y z";
      "x:y\tz"; "";
    ];
  List.iter
    (fun text -> show_bool ("datetime " ^ text) (form_valid_date_time text))
    [
      "2024-01-15"; "2024-01-15T10:30:00Z"; "2024-01-15 10:30";
      "2024-01-15X"; "2023-02-29T00:00"; "2024-01-1"; "2024-01-15t10:00";
    ]

let () =
  let cases =
    [
      ("^abc$", "abc"); ("^abc$", "xabc"); ("abc", "xabcy");
      ("^a.c$", "abc"); ("^a\\.c$", "a.c"); ("^a\\.c$", "abc");
      ("^[a-z]+$", "hello"); ("^[a-z]+$", "hello1");
      ("^[^0-9]*$", "abc"); ("^[^0-9]*$", "ab1");
      ("^\\d{3}-\\d{4}$", "555-1234"); ("^\\d{3}-\\d{4}$", "55-1234");
      ("^a{2,}$", "aaaa"); ("^a{2,}$", "a");
      ("^a{1,3}$", "aa"); ("^a{1,3}$", "aaaa");
      ("^(ab|cd)+$", "abcdab"); ("^(ab|cd)+$", "abx");
      ("^(?:ab)+$", "abab"); ("^(?:ab)+$", "aba");
      ("^a|b$", "b"); ("^a|b$", "xa");
      ("\\w+", "  hi_1 "); ("^\\s+$", " \t"); ("^\\S+$", "abc");
      ("^\\W$", "!"); ("^\\D+$", "abc"); ("^\\D+$", "ab1");
      ("colou?r", "color"); ("colou?r", "colour");
      ("a+?", "aaa"); ("a*?", "b"); ("^$", ""); ("^$", "a");
      ("[]a]+", "]a]"); ("^[a-]+$", "a-a"); ("^[-a]+$", "-a-");
      ("^[\\]]$", "]"); ("^\\n$", "\n"); ("^\\t$", "\t");
      ("{abc}", "{abc}"); ("a{,3}", "a{,3}"); ("a{x}", "a{x}");
      ("(a", "a"); ("a)", "a)"); ("[a", "a"); ("\\", "\\");
      ("(?=a)b", "b"); ("(?i)a", "A"); ("a{2}{3}", "aaaaaa");
      ("^(a*)*$", "aaa"); ("^(a*)+$", ""); ("^(a?)*b$", "aab");
      ("^x{0}$", ""); ("^x{0}y$", "y"); ("^a{3,2}$", "aa");
      ("^.$", "\n"); ("^.$", "x"); ("end$", "the end");
      ("^\\d+$", "0123"); ("^[A-Za-z0-9_.-]+$", "a.b-c_d9");
      ("^(foo|foobar)$", "foobar"); ("^(foo|foobar)$", "fooba");
    ]
  in
  List.iteri
    (fun i (pattern, value) ->
      show
        ("pattern " ^ string_of_int i)
        (match form_pattern_match pattern value with
         | None -> "invalid"
         | Some true -> "match"
         | Some false -> "nomatch"))
    cases

let show_validate label f value =
  show label
    (match validate_value f value with
     | None -> "valid"
     | Some message -> "invalid:" ^ message)

let () =
  let s = field "name" "string" in
  show_validate "v none optional" s None;
  show_validate "v none required" (field ~required:true "name" "string") None;
  show_validate "v empty required" (field ~required:true "name" "string")
    (Some (Json.String ""));
  show_validate "v empty optional" s (Some (Json.String ""));
  show_validate "v text number" s (Some (Json.Number "3"));
  show_validate "v min length" (field ~min_length:3 "name" "string")
    (Some (Json.String "ab"));
  show_validate "v min length ok" (field ~min_length:3 "name" "string")
    (Some (Json.String "abc"));
  show_validate "v max length" (field ~max_length:2 "name" "string")
    (Some (Json.String "abc"));
  show_validate "v pattern miss" (field ~pattern:"^[a-z]+$" "name" "string")
    (Some (Json.String "abc1"));
  show_validate "v pattern invalid" (field ~pattern:"(a" "name" "string")
    (Some (Json.String "a"));
  show_validate "v email" (field ~format:"email" "name" "string")
    (Some (Json.String "nope"));
  show_validate "v email ok" (field ~format:"email" "name" "string")
    (Some (Json.String "a@b.co"));
  show_validate "v uri" (field ~format:"uri" "name" "string")
    (Some (Json.String "not a url"));
  show_validate "v date" (field ~format:"date" "name" "string")
    (Some (Json.String "2023-02-29"));
  show_validate "v datetime" (field ~format:"date-time" "name" "string")
    (Some (Json.String "2024-01-15X"));
  show_validate "v format other" (field ~format:"uuid" "name" "string")
    (Some (Json.String "anything"));
  let opts = field ~options:[ ("a", "A"); ("b", "B") ] "name" "string" in
  show_validate "v option ok" opts (Some (Json.String "b"));
  show_validate "v option miss" opts (Some (Json.String "c"));
  show_validate "v option custom"
    (field ~options:[ ("a", "A") ] ~custom:true "name" "string")
    (Some (Json.String "c"));
  let num = field "amount" "number" in
  show_validate "v number ok" num (Some (Json.Number "1.5"));
  show_validate "v number text" num (Some (Json.String "1.5"));
  show_validate "v number inf" num (Some (Json.Number "1e999"));
  show_validate "v number nan" num (Some (Json.Number "nan"));
  show_validate "v integer frac" (field "amount" "integer")
    (Some (Json.Number "1.5"));
  show_validate "v integer ok" (field "amount" "integer")
    (Some (Json.Number "2.0"));
  show_validate "v minimum" (field ~minimum:2.5 "amount" "number")
    (Some (Json.Number "2"));
  show_validate "v minimum eq" (field ~minimum:2.5 "amount" "number")
    (Some (Json.Number "2.5"));
  show_validate "v maximum" (field ~maximum:10.0 "amount" "number")
    (Some (Json.Number "11"));
  show_validate "v maximum g" (field ~maximum:0.000012345 "amount" "number")
    (Some (Json.Number "1"));
  show_validate "v minimum g" (field ~minimum:1234567.0 "amount" "number")
    (Some (Json.Number "1"));
  let bool_f = field "agree" "boolean" in
  show_validate "v bool ok" bool_f (Some (Json.Bool false));
  show_validate "v bool text" bool_f (Some (Json.String "yes"));
  let multi =
    field ~options:[ ("a", "A"); ("b", "B") ] "tags" "multiselect"
  in
  show_validate "v multi ok" multi
    (Some (Json.Array [ Json.String "a"; Json.String "b" ]));
  show_validate "v multi unknown" multi
    (Some (Json.Array [ Json.String "c" ]));
  show_validate "v multi number item" multi
    (Some (Json.Array [ Json.Number "1" ]));
  show_validate "v multi text" multi (Some (Json.String "a"));
  show_validate "v multi required empty"
    (field ~required:true ~options:[ ("a", "A") ] "tags" "multiselect")
    (Some (Json.Array []));
  show_validate "v multi min items"
    (field ~min_items:2 ~options:[ ("a", "A"); ("b", "B") ] "tags"
       "multiselect")
    (Some (Json.Array [ Json.String "a" ]));
  show_validate "v multi max items"
    (field ~max_items:1 ~options:[ ("a", "A"); ("b", "B") ] "tags"
       "multiselect")
    (Some (Json.Array [ Json.String "a"; Json.String "b" ]));
  show_validate "v multi custom"
    (field ~custom:true "tags" "multiselect")
    (Some (Json.Array [ Json.String "anything" ]));
  show_validate "v external type" (field "ext" "external")
    (Some (Json.String "x"));
  show_validate "v unknown type" (field "weird" "mystery")
    (Some (Json.Number "1"));
  show_validate "v required array empty string type"
    (field ~required:true "name" "string") (Some (Json.Array []))

(* --- answer_form --- *)

let show_answer label result =
  show label
    (match result with
     | Error message -> "err:" ^ message
     | Ok None -> "ok:none"
     | Ok (Some answer) -> "ok:" ^ Json.to_string (Json.Object answer))

let answer_case label ?(prompt = []) fields supplied =
  let script = new_script () in
  script.prompt_field_q := prompt;
  let client = client_of script in
  show_answer label
    (answer_form ~prompt_field:client.prompt_field fields supplied);
  dump_script label script

let () =
  answer_case "af none empty" None [];
  answer_case "af none supplied" None [ "a=1" ];
  answer_case "af empty fields" (Some []) [];
  answer_case "af malformed" (Some [ field "a" "string" ]) [ "abc" ];
  answer_case "af empty key" (Some [ field "a" "string" ]) [ "=v" ];
  answer_case "af unknown" (Some [ field "a" "string" ]) [ "b=v" ];
  answer_case "af string" (Some [ field "a" "string" ]) [ "a=hello" ];
  answer_case "af string equals" (Some [ field "a" "string" ]) [ "a=x=y=z" ];
  answer_case "af duplicate supplied"
    (Some [ field "a" "string" ]) [ "a=first"; "a=second" ];
  answer_case "af number json" (Some [ field "n" "number" ]) [ "n=42" ];
  answer_case "af bool json" (Some [ field "b" "boolean" ]) [ "b=true" ];
  answer_case "af multi json"
    (Some [ field ~options:[ ("a", "A") ] "t" "multiselect" ])
    [ "t=[\"a\"]" ];
  answer_case "af object json" (Some [ field "o" "mystery" ])
    [ "o={\"x\":1}" ];
  answer_case "af json error" (Some [ field "n" "number" ]) [ "n=abc" ];
  answer_case "af json string for number" (Some [ field "n" "number" ])
    [ "n=\"42\"" ];
  answer_case "af validation error"
    (Some [ field ~min_length:3 "a" "string" ]) [ "a=ab" ];
  answer_case "af external supplied"
    (Some [ field ~url:"https://x" "e" "external" ]) [ "e=yes" ];
  answer_case "af external prompt"
    ~prompt:[ Ok None ]
    (Some [ field ~url:"https://x" "e" "external" ]) [];
  answer_case "af external prompt value"
    ~prompt:[ Ok (Some (Json.Bool true)) ]
    (Some [ field ~url:"https://x" "e" "external" ]) [];
  answer_case "af hidden default"
    (Some [ field ~hidden:true ~default:(Json.String "secret") "a" "string" ])
    [];
  answer_case "af hidden no default" (Some [ field ~hidden:true "a" "string" ]) [];
  answer_case "af hidden required no default"
    (Some [ field ~hidden:true ~required:true "a" "string" ]) [];
  answer_case "af hidden external prompts"
    ~prompt:[ Ok None ]
    (Some [ field ~hidden:true "e" "external" ]) [];
  answer_case "af prompt value"
    ~prompt:[ Ok (Some (Json.String "typed")) ]
    (Some [ field "a" "string" ]) [];
  answer_case "af prompt none optional" ~prompt:[ Ok None ]
    (Some [ field "a" "string" ]) [];
  answer_case "af prompt none required" ~prompt:[ Ok None ]
    (Some [ field ~required:true "a" "string" ]) [];
  answer_case "af prompt error" ~prompt:[ Error "cancelled" ]
    (Some [ field "a" "string" ]) [];
  let gated =
    [
      field "mode" "string";
      field ~when_:[ ("mode", "eq", Json.String "advanced") ] "extra" "string";
    ]
  in
  answer_case "af gated inactive" (Some gated) [ "mode=basic" ];
  answer_case "af gated inactive supplied" (Some gated)
    [ "mode=basic"; "extra=x" ];
  answer_case "af gated active" (Some gated)
    [ "mode=advanced"; "extra=x" ];
  answer_case "af gated active prompt"
    ~prompt:[ Ok (Some (Json.String "from-prompt")) ]
    (Some gated) [ "mode=advanced" ];
  answer_case "af order"
    (Some [ field "b" "string"; field "a" "number" ])
    [ "a=1"; "b=two" ];
  show_answer "af default prompt"
    (answer_form (Some [ field "a" "string" ]) []);
  show_answer "af default prompt none" (answer_form None [])

(* --- login flow --- *)

let login_case label script input =
  let client = client_of script in
  show_result label (login client input);
  dump_script label script

let login_input ?target ?method_target ?(answers = []) interactive =
  { target; method_target; answers; interactive }

let acme_key =
  integration ~methods:[ key_method () ] "acme" "Acme"

let () =
  login_case "login no target noninteractive" (new_script ())
    (login_input false);
  let script = new_script () in
  script.load_q := [ Error "server down" ];
  login_case "login load error" script
    (login_input ~target:"acme" true);
  let script = new_script () in
  script.wellknown_q := [ Error "discovery boom" ];
  login_case "login wellknown error" script
    (login_input ~target:"https://acme.example" true);
  let script = new_script () in
  script.wellknown_q := [ Ok () ];
  script.load_q := [ Ok [ integration "https://acme.example" "Acme" ] ];
  login_case "login wellknown no methods" script
    (login_input ~target:"https://acme.example" true);
  let script = new_script () in
  script.load_q := [ Ok [ acme_key ] ];
  script.prompt_secret_q := [ Ok "sk-123" ];
  script.connect_key_q := [ Ok () ];
  login_case "login key ok" script (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ acme_key ] ];
  login_case "login key noninteractive" script
    (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ acme_key ] ];
  script.prompt_secret_q := [ Ok "" ];
  login_case "login key empty" script (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ acme_key ] ];
  script.prompt_secret_q := [ Error "prompt cancelled" ];
  login_case "login key prompt error" script
    (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ acme_key ] ];
  script.prompt_secret_q := [ Ok "sk-123" ];
  script.connect_key_q := [ Error "invalid key" ];
  login_case "login key connect error" script
    (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q :=
    [
      Ok
        [
          integration
            ~methods:[ key_method ~label:"Paste token" () ]
            "acme" "Acme";
        ];
    ];
  script.prompt_secret_q := [ Ok "tok" ];
  script.connect_key_q := [ Ok () ];
  login_case "login key label" script (login_input ~target:"Acme" true);
  let script = new_script () in
  script.load_q := [ Ok [] ];
  login_case "login select no choices" script (login_input true);
  let script = new_script () in
  script.load_q :=
    [
      Ok
        [
          integration ~methods:[ key_method () ] "zeta" "Zeta";
          acme_key;
        ];
    ];
  script.select_integration_q := [ Ok "acme" ];
  script.prompt_secret_q := [ Ok "sk" ];
  script.connect_key_q := [ Ok () ];
  login_case "login select integration" script (login_input true);
  let script = new_script () in
  script.load_q := [ Ok [ acme_key ] ];
  script.select_integration_q := [ Error "picker cancelled" ];
  login_case "login select error" script (login_input true);
  let script = new_script () in
  script.load_q := [ Ok [ acme_key ] ];
  script.select_integration_q := [ Ok "missing" ];
  login_case "login select missing" script (login_input true);
  let multi =
    integration
      ~methods:
        [
          key_method ();
          oauth_method "oauth-a" "Browser";
          env_method [ "ACME_KEY" ];
        ]
      "acme" "Acme"
  in
  let script = new_script () in
  script.load_q := [ Ok [ multi ] ];
  login_case "login method noninteractive" script
    (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ multi ] ];
  script.select_method_q := [ Ok "key" ];
  script.prompt_secret_q := [ Ok "sk" ];
  script.connect_key_q := [ Ok () ];
  login_case "login method select" script (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ multi ] ];
  script.select_method_q := [ Error "method cancelled" ];
  login_case "login method select error" script
    (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ multi ] ];
  login_case "login method target missing" script
    (login_input ~target:"acme" ~method_target:"nope" true);
  let script = new_script () in
  script.load_q :=
    [
      Ok
        [
          integration
            ~methods:[ external_method "ext" "External" ]
            "acme" "Acme";
        ];
    ];
  script.connect_external_q := [ Ok () ];
  login_case "login external ok" script
    (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q :=
    [
      Ok
        [
          integration
            ~methods:[ external_method "ext" "External" ]
            "acme" "Acme";
        ];
    ];
  script.connect_external_q := [ Error "external failed" ];
  login_case "login external error" script
    (login_input ~target:"acme" false);
  let form_method =
    integration
      ~methods:
        [
          oauth_method
            ~form:[ field ~required:true "region" "string" ]
            "oauth-a" "Browser";
        ]
      "acme" "Acme"
  in
  let script = new_script () in
  script.load_q := [ Ok [ form_method ] ];
  script.oauth_connect_q := [ Ok (attempt "con_1") ];
  script.oauth_status_q := [ Ok Pending; Ok Complete ];
  login_case "login oauth form answer" script
    (login_input ~target:"acme" ~answers:[ "region=eu" ] false);
  let script = new_script () in
  script.load_q := [ Ok [ form_method ] ];
  login_case "login oauth form unknown answer" script
    (login_input ~target:"acme" ~answers:[ "nope=eu" ] false)

let oauth_integration =
  integration ~methods:[ oauth_method "oauth-a" "Browser" ] "acme" "Acme"

let () =
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Error "oauth down" ];
  login_case "oauth connect error" script
    (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~notice:"Heads up" "con_2") ];
  script.oauth_status_q := [ Ok Pending; Ok Pending; Ok Complete ];
  login_case "oauth auto complete" script
    (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt "con_3") ];
  script.oauth_status_q := [ Ok (Failed "denied") ];
  login_case "oauth auto failed" script (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt "con_4") ];
  script.oauth_status_q := [ Ok Expired ];
  login_case "oauth auto expired" script (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt "con_5") ];
  script.oauth_status_q := [ Error "status boom" ];
  login_case "oauth auto status error" script
    (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~mode:"code" "con_6") ];
  script.prompt_code_q := [ Ok "code-1" ];
  script.oauth_complete_q := [ Ok () ];
  login_case "oauth code ok" script (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~mode:"code" "con_7") ];
  login_case "oauth code noninteractive" script
    (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~mode:"code" "con_8") ];
  script.prompt_code_q := [ Ok "" ];
  login_case "oauth code empty" script (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~mode:"code" "con_9") ];
  script.prompt_code_q := [ Error "code cancelled" ];
  login_case "oauth code prompt error" script
    (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~mode:"code" "con_10") ];
  script.prompt_code_q := [ Ok "bad" ];
  script.oauth_complete_q := [ Error "wrong code" ];
  login_case "oauth code complete error" script
    (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~paste:true "con_11") ];
  script.oauth_status_q := [ Ok Pending; Ok Pending; Ok Complete ];
  script.prompt_code_q := [ Ok "https://cb.example/?code=x" ];
  script.oauth_complete_q := [ Ok () ];
  login_case "oauth paste ok" script (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~paste:true "con_12") ];
  script.oauth_status_q := [ Ok Pending; Ok Complete ];
  script.prompt_code_q := [ Ok "junk" ];
  script.oauth_complete_q := [ Error "bad paste" ];
  login_case "oauth paste error then complete" script
    (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~paste:true "con_13") ];
  script.oauth_status_q := [ Ok Pending ];
  script.prompt_code_q := [ Ok "" ];
  login_case "oauth paste empty" script (login_input ~target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~paste:true "con_14") ];
  script.oauth_status_q := [ Ok Pending; Ok Complete ];
  login_case "oauth paste noninteractive" script
    (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ oauth_integration ] ];
  script.oauth_connect_q := [ Ok (attempt ~paste:true "con_15") ];
  script.oauth_status_q := [ Ok Pending; Ok (Failed "nope") ];
  script.prompt_code_q := [ Ok "https://cb.example" ];
  script.oauth_complete_q := [ Ok () ];
  login_case "oauth paste then failed" script
    (login_input ~target:"acme" true)

let command_integration =
  integration
    ~methods:[ command_method "cmd" "Run it" [ "auth" ] ]
    "acme" "Acme"

let () =
  let script = new_script () in
  script.load_q := [ Ok [ command_integration ] ];
  script.command_connect_q := [ Error "spawn failed" ];
  login_case "command connect error" script
    (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ command_integration ] ];
  script.command_connect_q := [ Ok (command_attempt "cmd_1") ];
  script.command_status_q :=
    [
      Ok (Command_pending (Some "starting\n"));
      Ok (Command_pending (Some "starting\nworking...\npartial"));
      Ok (Command_pending (Some "starting\nworking...\ndone\n"));
      Ok Command_complete;
    ];
  login_case "command ok messages" script
    (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ command_integration ] ];
  script.command_connect_q := [ Ok (command_attempt "cmd_2") ];
  script.command_status_q :=
    [ Ok (Command_pending None); Ok (Command_failed "exit 1") ];
  login_case "command failed" script (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ command_integration ] ];
  script.command_connect_q := [ Ok (command_attempt "cmd_3") ];
  script.command_status_q := [ Ok Command_expired ];
  login_case "command expired" script (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ command_integration ] ];
  script.command_connect_q := [ Ok (command_attempt "cmd_4") ];
  script.command_status_q := [ Error "status lost" ];
  login_case "command status error" script
    (login_input ~target:"acme" false);
  let script = new_script () in
  script.load_q := [ Ok [ command_integration ] ];
  script.command_connect_q := [ Ok (command_attempt "cmd_5") ];
  script.command_status_q :=
    [
      Ok (Command_pending (Some "\n\n"));
      Ok (Command_pending (Some "  spaced  \n"));
      Ok Command_complete;
    ];
  login_case "command blank lines" script
    (login_input ~target:"acme" false)

(* --- logout / switch --- *)

let account_input ?account_target ?credential_target interactive =
  { account_target; credential_target; account_interactive = interactive }

let account_integrations =
  [
    integration
      ~connections:
        [ cred_conn "cred_1" "Main"; cred_conn "cred_2" "Work" ]
      "acme" "Acme";
    integration ~connections:[ env_conn "BETA_KEY" ] "beta" "Beta";
    integration "gamma" "Gamma";
  ]

let logout_case label script input =
  let client = client_of script in
  show_result label (logout ~remove:(fun id ->
      record script ("remove:" ^ id);
      pop script script.remove_q "remove") client input);
  dump_script label script

let switch_case label script input =
  let client = client_of script in
  show_result label (switch ~activate:(fun id ->
      record script ("activate:" ^ id);
      pop script script.activate_q "activate") client input);
  dump_script label script

let () =
  logout_case "logout no target noninteractive" (new_script ())
    (account_input false);
  logout_case "logout no credential noninteractive" (new_script ())
    (account_input ~account_target:"acme" false);
  let script = new_script () in
  script.load_q := [ Error "load boom" ];
  logout_case "logout load error" script
    (account_input ~account_target:"acme" ~credential_target:"cred_1" false);
  let script = new_script () in
  script.load_q := [ Ok account_integrations ];
  script.remove_q := [ Ok () ];
  logout_case "logout by id" script
    (account_input ~account_target:"acme" ~credential_target:"cred_2" false);
  let script = new_script () in
  script.load_q := [ Ok account_integrations ];
  script.activate_q := [ Ok () ];
  switch_case "switch by label" script
    (account_input ~account_target:"Acme" ~credential_target:"work" false);
  let script = new_script () in
  script.load_q := [ Ok account_integrations ];
  script.remove_q := [ Error "remove failed" ];
  logout_case "logout perform error" script
    (account_input ~account_target:"acme" ~credential_target:"cred_1" false);
  let script = new_script () in
  script.load_q := [ Ok account_integrations ];
  logout_case "logout env only" script
    (account_input ~account_target:"beta" ~credential_target:"x" false);
  let script = new_script () in
  script.load_q := [ Ok account_integrations ];
  switch_case "switch env only" script
    (account_input ~account_target:"beta" ~credential_target:"x" false);
  let script = new_script () in
  script.load_q := [ Ok account_integrations ];
  logout_case "logout no credentials" script
    (account_input ~account_target:"gamma" ~credential_target:"x" false);
  let script = new_script () in
  script.load_q := [ Ok account_integrations ];
  logout_case "logout credential missing" script
    (account_input ~account_target:"acme" ~credential_target:"nope" false);
  let script = new_script () in
  script.load_q :=
    [
      Ok
        [
          integration
            ~connections:
              [ cred_conn "cred_1" "Same"; cred_conn "cred_2" "same" ]
            "acme" "Acme";
        ];
    ];
  logout_case "logout credential ambiguous" script
    (account_input ~account_target:"acme" ~credential_target:"SAME" false);
  let script = new_script () in
  script.load_q := [ Ok account_integrations ];
  logout_case "logout select integration" script (account_input true);
  let script = new_script () in
  script.load_q := [ Ok [ integration "gamma" "Gamma" ] ];
  logout_case "logout no stored" script (account_input true);
  let script = new_script () in
  script.load_q := [ Ok account_integrations ];
  logout_case "logout select credential" script
    (account_input ~account_target:"acme" true);
  let script = new_script () in
  script.load_q := [ Ok account_integrations ];
  switch_case "switch select credential" script
    (account_input ~account_target:"acme" true);
  show "credential_connections"
    (String.concat ";"
       (List.map
          (fun (id, label) -> id ^ "=" ^ label)
          (credential_connections (List.hd account_integrations))));
  show "env_connection_names"
    (String.concat ","
       (env_connection_names (List.nth account_integrations 1)));
  show_str_result "choose_account target"
    (Result.map
       (fun (i : integration) -> i.id)
       (choose_account_integration account_integrations (Some "beta")));
  show_str_result "choose_account none"
    (Result.map
       (fun (i : integration) -> i.id)
       (choose_account_integration account_integrations None))

(* --- export / import --- *)

let entry id integration_id label active value =
  { Credential.id; integration_id; label; active; value }

let export_entries =
  [
    entry "cred_1" "acme" "Main" true
      (Credential.Key { key = "sk-1"; metadata = None });
    entry "cred_2" "beta" "Work" false
      (Credential.OAuth
         {
           method_id = "oauth-a";
           refresh = "r";
           access = "a";
           expires = 123;
           metadata = Some [ ("region", Json.String "eu") ];
         });
    entry "cred_3" "acme" "Second" false
      (Credential.External { method_id = "ext"; metadata = None });
  ]

let show_export label result =
  match result with
  | Error message -> show label ("err:" ^ message)
  | Ok (warning, text) ->
      show label
        ("warning:"
        ^ (match warning with None -> "-" | Some w -> w));
      List.iter
        (fun line -> show (label ^ " text") line)
        (String.split_on_char '\n' text)

let () =
  show "export_warning" export_warning;
  show "import_no_input_error" import_no_input_error;
  show_export "export tty"
    (export_output ~tty:true ~integrations:account_integrations
       ~target:None export_entries);
  show_export "export no tty"
    (export_output ~tty:false ~integrations:account_integrations
       ~target:None export_entries);
  show_export "export target"
    (export_output ~tty:false ~integrations:account_integrations
       ~target:(Some "Acme") export_entries);
  show_export "export target missing"
    (export_output ~tty:true ~integrations:account_integrations
       ~target:(Some "nope") export_entries);
  show_export "export empty"
    (export_output ~tty:true ~integrations:account_integrations
       ~target:None [])

let dump_store label store =
  List.iter
    (fun (e : Credential.entry) ->
      show (label ^ " store")
        (e.id ^ "|" ^ e.integration_id ^ "|" ^ e.label ^ "|"
        ^ (if e.active then "1" else "0")
        ^ "|" ^ Json.to_string (Credential.value_to_json e.value)))
    (Credential.all store)

let import_case label store text =
  match import_text store text with
  | Error message ->
      show label ("err:" ^ message);
      dump_store label store
  | Ok summary ->
      show label ("ok:" ^ summary);
      dump_store label store

let entry_json id integration_id label active value =
  Printf.sprintf
    "{\"id\":%s,\"integrationID\":%s,\"label\":%s,\"active\":%s,\"value\":%s}"
    (Json.to_string (Json.String id))
    (Json.to_string (Json.String integration_id))
    (Json.to_string (Json.String label))
    (if active then "true" else "false")
    value

let key_json key = "{\"type\":\"key\",\"key\":\"" ^ key ^ "\"}"

let () =
  import_case "import invalid" (Credential.create_store ()) "not json";
  import_case "import not array" (Credential.create_store ()) "{}";
  import_case "import empty" (Credential.create_store ()) "[]";
  import_case "import bad entry" (Credential.create_store ()) "[42]";
  import_case "import missing label" (Credential.create_store ())
    "[{\"id\":\"c1\",\"integrationID\":\"acme\",\"active\":true,\"value\":{\"type\":\"key\",\"key\":\"k\"}}]";
  import_case "import bad active" (Credential.create_store ())
    "[{\"id\":\"c1\",\"integrationID\":\"acme\",\"label\":\"L\",\"active\":\"yes\",\"value\":{\"type\":\"key\",\"key\":\"k\"}}]";
  import_case "import bad value" (Credential.create_store ())
    "[{\"id\":\"c1\",\"integrationID\":\"acme\",\"label\":\"L\",\"active\":true,\"value\":{\"type\":\"mystery\"}}]";
  import_case "import one" (Credential.create_store ())
    ("[" ^ entry_json "c1" "acme" "Main" true (key_json "sk") ^ "]");
  import_case "import inactive" (Credential.create_store ())
    ("[" ^ entry_json "c1" "acme" "Main" false (key_json "sk") ^ "]");
  import_case "import two same integration" (Credential.create_store ())
    ("["
    ^ entry_json "c1" "acme" "Main" true (key_json "sk1")
    ^ ","
    ^ entry_json "c2" "acme" "Second" true (key_json "sk2")
    ^ "]");
  import_case "import duplicate in file" (Credential.create_store ())
    ("["
    ^ entry_json "c1" "acme" "Main" true (key_json "sk1")
    ^ ","
    ^ entry_json "c1" "acme" "Copy" false (key_json "sk2")
    ^ "]");
  let store = Credential.create_store () in
  ignore
    (Credential.create store ~id:"c1" ~label:"Existing" ~activate:true
       ~integration_id:"acme"
       (Credential.Key { key = "old"; metadata = None }));
  import_case "import skip existing" store
    ("["
    ^ entry_json "c1" "acme" "Main" true (key_json "new")
    ^ ","
    ^ entry_json "c2" "acme" "Second" true (key_json "sk2")
    ^ ","
    ^ entry_json "c3" "beta" "Beta" true (key_json "sk3")
    ^ "]");
  let store = Credential.create_store () in
  ignore
    (Credential.create store ~id:"c9" ~label:"Existing" ~activate:false
       ~integration_id:"acme"
       (Credential.Key { key = "old"; metadata = None }));
  import_case "import active not adopted" store
    ("[" ^ entry_json "c2" "acme" "Second" true (key_json "sk2") ^ "]");
  import_case "import oauth external" (Credential.create_store ())
    ("["
    ^ entry_json "c1" "acme" "OAuth" true
        "{\"type\":\"oauth\",\"methodID\":\"oauth-a\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":999}"
    ^ ","
    ^ entry_json "c2" "beta" "Ext" false
        "{\"type\":\"external\",\"methodID\":\"ext\",\"metadata\":{\"k\":1}}"
    ^ "]");
  import_case "import legacy configuration" (Credential.create_store ())
    ("["
    ^ entry_json "c1" "acme" "Legacy" true
        "{\"type\":\"key\",\"key\":\"sk\",\"configuration\":{\"region\":\"eu\"}}"
    ^ "]")
