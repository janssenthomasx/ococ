(* Differential oracle for the auth_models crate: canonical lines
   from the OCaml original (lib/auth_models.ml + lib/json.ml +
   lib/credential.ml + lib/fuzzy.ml + lib/tui_util.ml). *)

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

let sign n = if n < 0 then -1 else if n > 0 then 1 else 0

let entry id label value : Credential.entry =
  { id; integration_id = "x"; label; active = true; value }

let key = Credential.Key { key = "k"; metadata = None }
let oauth =
  Credential.OAuth
    { method_id = "m"; refresh = "r"; access = "a"; expires = 0; metadata = None }
let external_ = Credential.External { method_id = "e"; metadata = None }

let store_of entries : Credential.store =
  {
    Credential.rows =
      List.mapi
        (fun i (e : Credential.entry) -> { Credential.entry = e; Credential.seq = i })
        entries;
    next_seq = List.length entries;
    switched_subscribers = [];
  }

let getenv_of env name = List.assoc_opt name env

let status1 : Auth_models.status =
  { message = "Sign in required"; url = Some "https://example.test/auth" }

let status2 : Auth_models.status = { message = "expired"; url = None }

let shared1 : Auth_models.shared_group =
  {
    identity_name = "alice";
    shared_integration_id = "shared-x";
    status_of =
      (fun v ->
        match v with
        | Credential.OAuth _ -> Some status1
        | _ -> None);
  }

let shared2 : Auth_models.shared_group =
  {
    identity_name = "bob";
    shared_integration_id = "shared-y";
    status_of = (fun _ -> Some status2);
  }

let store =
  store_of
    [
      { (entry "c1" "First Key" key) with integration_id = "anthropic" };
      { (entry "c2" "Second OAuth" oauth) with integration_id = "anthropic" };
      { (entry "c3" "Ext" external_) with integration_id = "openai" };
      { (entry "s1" "Shared Key" key) with integration_id = "shared-x" };
      { (entry "s2" "Shared OAuth" oauth) with integration_id = "shared-x" };
      { (entry "s3" "Shared Y" key) with integration_id = "shared-y" };
    ]

let dump_connection = function
  | Auth_models.Credential_connection { id; label; method_name; status; identity } ->
      Printf.sprintf "cred %s %s %s st=%s idn=%s" id (esc label) method_name
        (match status with None -> "none" | Some s -> esc s.message)
        (match identity with None -> "none" | Some i -> i)
  | Auth_models.Env_connection { name; status } ->
      Printf.sprintf "env %s st=%s" name
        (match status with None -> "none" | Some s -> esc s.message)

let dump_connections tag cs =
  List.iteri
    (fun i c -> Printf.printf "%s %d %s\n" tag i (dump_connection c))
    cs

let integrations =
  [
    Auth_models.integration_of_store ~store ~id:"anthropic" ~name:"Anthropic"
      ~env_names:[ "ANTHROPIC_API_KEY"; "MISSING"; "EMPTY" ]
      ~getenv:(getenv_of [ ("ANTHROPIC_API_KEY", "sk-x"); ("EMPTY", "") ])
      ~shared:[ shared1; shared2 ] ();
    Auth_models.integration_of_store ~store ~id:"openai" ~name:"OpenAI"
      ~env_names:[ "OPENAI_API_KEY" ]
      ~getenv:(getenv_of []) ();
    Auth_models.integration_of_store ~store ~id:"nobody" ~name:"Nobody"
      ~env_names:[] ~getenv:(getenv_of []) ();
    {
      Auth_models.id = "envonly";
      name = "Env Only Long Name";
      connections =
        [ Auth_models.Env_connection { name = "SOME_KEY"; status = Some status2 } ];
    };
  ]

let () =
  List.iteri
    (fun i s ->
      match Auth_models.format_of_string s with
      | Ok Auth_models.Default -> Printf.printf "F%d default\n" i
      | Ok Auth_models.Json -> Printf.printf "F%d json\n" i
      | Error e -> Printf.printf "F%d err %s\n" i (esc e))
    [ "default"; "json"; "yaml"; ""; "JSON"; "default " ];
  dump_connections "CN1"
    (Auth_models.connections ~store ~integration_id:"anthropic"
       ~env_names:[ "ANTHROPIC_API_KEY"; "MISSING"; "EMPTY" ]
       ~getenv:(getenv_of [ ("ANTHROPIC_API_KEY", "sk-x"); ("EMPTY", "") ])
       ~shared:[ shared1; shared2 ] ());
  dump_connections "CN2"
    (Auth_models.connections ~store ~integration_id:"openai" ~env_names:[]
       ~getenv:(getenv_of []) ());
  dump_connections "CN3"
    (Auth_models.connections ~store ~integration_id:"nobody"
       ~env_names:[ "A"; "B" ] ~getenv:(getenv_of [ ("B", "v") ]) ());
  Printf.printf "SJ %s\n"
    (esc (Json.to_string (Auth_models.status_to_json status1)));
  Printf.printf "SJ2 %s\n"
    (esc (Json.to_string (Auth_models.status_to_json status2)));
  List.iteri
    (fun i c ->
      Printf.printf "CJ%d %s\n" i
        (esc (Json.to_string (Auth_models.connection_to_json c))))
    [
      Auth_models.Credential_connection
        {
          id = "i1";
          label = "L \"q\" \\ \n";
          method_name = "oauth";
          status = Some status1;
          identity = Some "alice";
        };
      Auth_models.Credential_connection
        {
          id = "i2";
          label = "";
          method_name = "key";
          status = None;
          identity = None;
        };
      Auth_models.Env_connection { name = "K"; status = Some status2 };
      Auth_models.Env_connection { name = "K2"; status = None };
    ];
  Printf.printf "AL0 %s\n"
    (esc (Auth_models.auth_list_output ~format:Auth_models.Default []));
  Printf.printf "AL1 %s\n"
    (esc (Auth_models.auth_list_output ~format:Auth_models.Default integrations));
  Printf.printf "AL2 %s\n"
    (esc (Auth_models.auth_list_output ~format:Auth_models.Json integrations));
  Printf.printf "AL3 %s\n"
    (esc (Auth_models.auth_list_output ~format:Auth_models.Json []));
  Printf.printf "AL4 %s\n"
    (esc
       (Auth_models.auth_list_output ~format:Auth_models.Default
          [
            {
              Auth_models.id = "x";
              name = "X";
              connections =
                [
                  Auth_models.Credential_connection
                    {
                      id = "i";
                      label = "a-very-long-source-label-over-28-chars";
                      method_name = "key";
                      status = None;
                      identity = None;
                    };
                ];
            };
          ]));
  Printf.printf "MO0 %s\n" (esc (Auth_models.models_output []));
  Printf.printf "MO1 %s\n"
    (esc
       (Auth_models.models_output
          [
            { Auth_models.provider_id = "openai"; id = "gpt-5" };
            { Auth_models.provider_id = "anthropic"; id = "claude-sonnet" };
            { Auth_models.provider_id = "openai"; id = "gpt-4o" };
            { Auth_models.provider_id = "OpenAI"; id = "gpt-5" };
            { Auth_models.provider_id = "a-provider"; id = "z-model" };
            { Auth_models.provider_id = "a_provider"; id = "a-model" };
            { Auth_models.provider_id = "p"; id = "m_1" };
            { Auth_models.provider_id = "p"; id = "m-1" };
            { Auth_models.provider_id = "p"; id = "m 1" };
            { Auth_models.provider_id = "p"; id = "M1" };
            { Auth_models.provider_id = "p"; id = "m1" };
            { Auth_models.provider_id = "p"; id = "\xc3\x89clair" };
            { Auth_models.provider_id = "p"; id = "eclair" };
            { Auth_models.provider_id = "p"; id = "\xffbad" };
            { Auth_models.provider_id = "p"; id = "a\xc3" };
            { Auth_models.provider_id = "p"; id = "a\xed\xa0\x80" };
          ]));
  List.iteri
    (fun i (a, b) ->
      Printf.printf "LC%d %d\n" i (sign (Fuzzy.locale_compare a b)))
    [
      ("a", "b");
      ("a", "A");
      ("A", "a");
      ("a1", "a-1");
      ("a-1", "a_1");
      ("a_1", "a 1");
      ("a 1", "a1");
      ("abc", "abd");
      ("ab", "abc");
      ("", "a");
      ("", "");
      ("\xc3\x89", "e");
      ("\xc3\x89", "\xc3\xa9");
      ("\xce\x91", "\xce\xb1");
      ("z", "\xc3\xa9");
      ("9", "a");
      ("!", "9");
      ("a\xc3", "a\xff");
      ("a\xf0\x9f\x98\x80", "az");
      ("a\xf4\x90\x80\x80", "az");
    ]
