(* mcp_wiring differential oracle: runs the real
   lib/mcp_wiring.ml against the scripted stub surfaces and
   prints canonical observable lines. The SLA harness mirrors
   this file scenario for scenario. *)

let out line = print_endline line

let drain_log () = List.iter (fun line -> out ("  " ^ line)) (Mwlog.drain ())

let esc text =
  let buffer = Buffer.create (String.length text) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buffer "\\\\"
      else if code >= 32 && code < 127 then Buffer.add_char buffer c
      else Printf.bprintf buffer "\\x%02x" code)
    text;
  Buffer.contents buffer

let opt_str = function Some text -> text | None -> "-"
let opt_int = function Some n -> string_of_int n | None -> "-"
let opt_bool = function Some true -> "true" | Some false -> "false" | None -> "-"

let json_str json = esc (Json.to_string json)

let rec msg_json_str = function
  | Message.Null -> "null"
  | Message.Bool value -> if value then "true" else "false"
  | Message.Int value -> string_of_int value
  | Message.Float value -> Printf.sprintf "%g" value
  | Message.String text -> Json.to_string (Json.String text)
  | Message.Array items ->
      "[" ^ String.concat "," (List.map msg_json_str items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map
             (fun (key, value) ->
               Json.to_string (Json.String key) ^ ":" ^ msg_json_str value)
             fields)
      ^ "}"

let status_str = function
  | Mcp.Connected -> "connected"
  | Mcp.Pending -> "pending"
  | Mcp.Disabled -> "disabled"
  | Mcp.Failed message -> "failed:" ^ esc message
  | Mcp.Needs_auth message -> "needs_auth:" ^ esc message

let tool_str (tool : Mcp.tool) =
  Printf.sprintf "%s/%s title=%s desc=%s codemode=%b schema=%s out=%s ann=%s meta=%s"
    tool.server tool.name (opt_str tool.title) (opt_str tool.description)
    tool.codemode (json_str tool.input_schema)
    (match tool.output_schema with Some j -> json_str j | None -> "-")
    (match tool.annotations with Some j -> json_str j | None -> "-")
    (match tool.meta with Some j -> json_str j | None -> "-")

let prompt_str (prompt : Mcp.prompt) =
  Printf.sprintf "%s/%s title=%s desc=%s args=[%s] raw=%s" prompt.server
    prompt.name (opt_str prompt.title) (opt_str prompt.description)
    (String.concat ","
       (List.map
          (fun (arg : Mcp.prompt_argument) ->
            Printf.sprintf "%s:%s:%s:%s" arg.name (opt_str arg.title)
              (opt_str arg.description) (opt_bool arg.required))
          prompt.arguments))
    (json_str prompt.raw)

let skill_str (skill : Mcp.skill) =
  Printf.sprintf "%s resources=%s frontmatter=%s raw=%s" skill.uri
    (match skill.resources with
     | `Dynamic -> "dynamic"
     | `Files files ->
         "files["
         ^ String.concat ","
             (List.map
                (fun (file : Mcp.skill_file_entry) ->
                  Printf.sprintf "%s:%s:%d" file.uri file.digest file.size)
                files)
         ^ "]")
    (json_str skill.frontmatter) (json_str skill.raw)

let resource_str (resource : Mcp.resource) =
  Printf.sprintf "%s/%s uri=%s title=%s desc=%s mime=%s raw=%s" resource.server
    resource.name resource.uri (opt_str resource.title)
    (opt_str resource.description) (opt_str resource.mime_type)
    (json_str resource.raw)

let template_str (template : Mcp.resource_template) =
  Printf.sprintf "%s/%s uriTemplate=%s title=%s desc=%s mime=%s raw=%s"
    template.server template.name template.uri_template
    (opt_str template.title) (opt_str template.description)
    (opt_str template.mime_type) (json_str template.raw)

let content_part_str = function
  | Mcp.Resource_text { uri; text; mime_type; meta } ->
      Printf.sprintf "text %s %s mime=%s meta=%s" uri (esc text)
        (opt_str mime_type)
        (match meta with Some j -> json_str j | None -> "-")
  | Mcp.Resource_blob { uri; blob; mime_type; meta } ->
      Printf.sprintf "blob %s %s mime=%s meta=%s" uri (esc blob)
        (opt_str mime_type)
        (match meta with Some j -> json_str j | None -> "-")

let resource_content_str (content : Mcp.resource_content) =
  Printf.sprintf "%s %s [%s]" content.server content.uri
    (String.concat "; " (List.map content_part_str content.contents))

let retry_str = function
  | None -> "-"
  | Some (retry : Mcp_resilience.retry) ->
      Printf.sprintf "%d@%d" retry.failures retry.retry_at

let retained_str = function
  | None -> "-"
  | Some (retained : Mcp_resilience.retained) ->
      Printf.sprintf "tools=[%s] instructions=%s skills=[%s]"
        (String.concat "; " (List.map tool_str retained.tools))
        (opt_str retained.instructions)
        (String.concat "; " (List.map skill_str retained.skills))

let server_str (server : Mcp_wiring.server_state) =
  Printf.sprintf
    "%s status=%s title=%s tools=[%s] prompts=[%s] stale=%b conn=%s cred=%s \
     shared=%b pool=%s instructions=%s skills=[%s] retained=%s retry=%s ever=%b"
    server.name (status_str server.status) (opt_str server.title)
    (String.concat "; " (List.map tool_str server.tools))
    (String.concat "; " (List.map prompt_str server.prompts))
    server.prompts_stale
    (match server.connection with
     | None -> "-"
     | Some (Mcp_wiring.Local_client _) -> "local"
     | Some (Mcp_wiring.Remote_client _) -> "remote")
    (opt_str server.credential_id) server.shared
    (match server.pool_key with Some key -> esc key | None -> "-")
    (opt_str server.instructions)
    (String.concat "; " (List.map skill_str server.skills))
    (retained_str server.retained) (retry_str server.retry)
    server.ever_connected

let registry_str registry =
  Printf.sprintf "started=%b counter=%d changed=[%s] servers=[%s]"
    registry.Mcp_wiring.started registry.form_counter
    (String.concat ","
       (List.map
          (fun (kind, server) -> kind ^ "@" ^ server)
          registry.changed_events))
    (String.concat " | " (List.map server_str registry.servers))

let cred_value_str = function
  | Credential.Key { key; metadata } ->
      Printf.sprintf "key %s meta=%s" key
        (match metadata with
         | Some fields -> json_str (Json.Object fields)
         | None -> "-")
  | Credential.OAuth { method_id; refresh; access; expires; metadata } ->
      Printf.sprintf "oauth method=%s refresh=%s access=%s expires=%s meta=%s"
        method_id refresh access
        (if expires = 0 then "0"
         else if expires < 1_800_000_000_000 then "past"
         else "future")
        (match metadata with
         | Some fields -> json_str (Json.Object fields)
         | None -> "-")
  | Credential.External { method_id; metadata } ->
      Printf.sprintf "external %s meta=%s" method_id
        (match metadata with
         | Some fields -> json_str (Json.Object fields)
         | None -> "-")

let cred_entry_str (entry : Credential.entry) =
  Printf.sprintf "%s int=%s label=%s active=%b %s" entry.id entry.integration_id
    entry.label entry.active (cred_value_str entry.value)

let creds_str store integration_id =
  String.concat " | "
    (List.map cred_entry_str (Credential.list store integration_id))

let settled_str (settled : Tool_loop.settled) =
  let content_str = function
    | Message.ToolText { text } -> "text:" ^ esc text
    | Message.ToolFile { uri; mime; name } ->
        Printf.sprintf "file:%s:%s:%s" (esc uri) mime (opt_str name)
  in
  Printf.sprintf "%s -> %s" settled.call.name
    (match settled.outcome with
     | Tool_loop.Completed { content; metadata; output } ->
         Printf.sprintf "completed [%s] meta=%s output=%s"
           (String.concat "; " (List.map content_str content))
           (match metadata with
            | Some fields -> msg_json_str (Message.Object fields)
            | None -> "-")
           (match output with Some json -> msg_json_str json | None -> "-")
     | Tool_loop.Failed error ->
         Printf.sprintf "failed %s: %s" error.type_ (esc error.message)
     | Tool_loop.Declined -> "declined")

let result_str f = function
  | Ok value -> "ok " ^ f value
  | Error message -> "error " ^ esc message

(* ---------- builders ---------- *)

let schema_obj = Json.Object [ ("type", Json.String "object") ]

let mk_tool ?title ?description ?output_schema ?annotations ?meta
    ?(codemode = true) ~server ~name () : Mcp.tool =
  {
    server;
    name;
    title;
    description;
    input_schema = schema_obj;
    output_schema;
    annotations;
    meta;
    codemode;
  }

let mk_prompt ?title ?description ?(arguments = []) ~server ~name () : Mcp.prompt =
  {
    server;
    name;
    title;
    description;
    arguments;
    raw = Json.Object [ ("name", Json.String name) ];
  }

let mk_skill ~uri ~name () : Mcp.skill =
  let raw =
    Json.Object
      [
        ("uri", Json.String uri);
        ( "frontmatter",
          Json.Object
            [
              ("name", Json.String name);
              ("description", Json.String ("desc " ^ name));
            ] );
        ("resources", Json.String "dynamic");
      ]
  in
  match Mcp.decode_skill raw with
  | Some skill -> skill
  | None -> failwith "mk_skill"

let mk_resource ~server ~name ~uri () : Mcp.resource =
  {
    server;
    name;
    uri;
    title = None;
    description = Some ("res " ^ name);
    mime_type = Some "text/plain";
    raw = Json.Object [ ("uri", Json.String uri) ];
  }

let mk_template ~server ~name ~uri_template () : Mcp.resource_template =
  {
    server;
    name;
    uri_template;
    title = None;
    description = None;
    mime_type = None;
    raw = Json.Object [ ("uriTemplate", Json.String uri_template) ];
  }

let local_cfg ?cwd ?environment ?disabled ?codemode ?timeout ?protocol ?pool
    command : Mcp.server_config =
  Mcp.Local
    { command; cwd; environment; disabled; codemode; timeout; protocol; pool }

let remote_cfg ?headers ?(oauth = Mcp.Oauth_default) ?identity ?disabled
    ?codemode ?timeout ?protocol ?pool url : Mcp.server_config =
  Mcp.Remote
    { url; headers; oauth; identity; disabled; codemode; timeout; protocol; pool }

let empty_attempt () : Mcp.attempt =
  {
    modern = true;
    title = None;
    instructions_text = None;
    tools_q = ref [];
    prompts_q = ref [];
    skills_q = ref [];
    resources_q = ref [];
    templates_q = ref [];
    calls = Hashtbl.create 4;
    prompt_get_q = ref [];
    read_resource_q = ref [];
    skills_get_q = ref [];
    skills_read_q = ref [];
    events_list_q = ref [];
    events_stream_q = ref [];
  }

let empty_remote_attempt () : Mcp_remote.attempt =
  {
    modern = true;
    title = None;
    instructions_text = None;
    provider_steps = [];
    tools_q = ref [];
    prompts_q = ref [];
    skills_q = ref [];
    resources_q = ref [];
    templates_q = ref [];
    calls = Hashtbl.create 4;
    prompt_get_q = ref [];
    read_resource_q = ref [];
    skills_get_q = ref [];
    skills_read_q = ref [];
    events_list_q = ref [];
    events_stream_q = ref [];
  }

let step name =
  out ("== " ^ name);
  drain_log ()

let show_registry registry =
  out ("registry: " ^ registry_str registry);
  drain_log ()

let () =
  Sqlite_store.set_clock 1_700_000_000_000;
  out "mcp_wiring differential";

  (* ---------- S1 pure helpers ---------- *)
  step "S1 sha1 and ids";
  out ("sha1 empty: " ^ Mcp_wiring.sha1_hex "");
  out ("sha1 abc: " ^ Mcp_wiring.sha1_hex "abc");
  out
    ("sha1 long: "
    ^ Mcp_wiring.sha1_hex (String.make 100 'x' ^ "mcp"));
  out
    ("integration_id: "
    ^ Mcp_wiring.integration_id ~name:"srv" ~url:"https://a.example/mcp");
  out
    ("method_id: "
    ^ Mcp_wiring.method_id ~name:"srv" ~url:"https://a.example/mcp");
  out
    ("integration_id other name: "
    ^ Mcp_wiring.integration_id ~name:"srv2" ~url:"https://a.example/mcp");
  let oidc_info =
    Identity.Oidc
      {
        name = "Corp SSO";
        issuer = "https://idp.example";
        client_id = "cid";
        client_secret = None;
        scope = None;
        token = None;
        callback_port = None;
        redirect_uri = None;
      }
  in
  let command_info =
    Identity.Command { command_name = "Cmd Id"; argv = [ "get-token" ] }
  in
  let identities = [ ("corp", oidc_info); ("cmd", command_info) ] in
  let sid name config =
    opt_str (Mcp_wiring.server_integration_id ~identities name config)
  in
  out ("oauth_capable remote: " ^ string_of_bool (Mcp_wiring.oauth_capable (remote_cfg "https://a.example/mcp")));
  out ("oauth_capable disabled: " ^ string_of_bool (Mcp_wiring.oauth_capable (remote_cfg ~oauth:Mcp.Oauth_disabled "https://a.example/mcp")));
  out ("oauth_capable identity: " ^ string_of_bool (Mcp_wiring.oauth_capable (remote_cfg ~identity:"corp" "https://a.example/mcp")));
  out ("oauth_capable local: " ^ string_of_bool (Mcp_wiring.oauth_capable (local_cfg [ "srv" ])));
  out ("sid remote: " ^ sid "srv" (remote_cfg "https://a.example/mcp"));
  out ("sid oidc identity: " ^ sid "srv" (remote_cfg ~identity:"corp" "https://a.example/mcp"));
  out ("sid command identity: " ^ sid "srv" (remote_cfg ~identity:"cmd" "https://a.example/mcp"));
  out ("sid unknown identity: " ^ sid "srv" (remote_cfg ~identity:"nope" "https://a.example/mcp"));
  out ("sid oauth disabled: " ^ sid "srv" (remote_cfg ~oauth:Mcp.Oauth_disabled "https://a.example/mcp"));
  out ("sid local: " ^ sid "srv" (local_cfg [ "srv" ]));
  out ("sid no identities oidc: " ^ opt_str (Mcp_wiring.server_integration_id "srv" (remote_cfg ~identity:"corp" "https://a.example/mcp")));

  step "S1 form_field_json";
  let full_field =
    Auth_login.field ~key:"api_key" ~field_type:"string" ~title:"API Key"
      ~description:"the key" ~required:true ~hidden:true
      ~when_:[ ("mode", "eq", Json.String "fast"); ("n", "neq", Json.Number "3") ]
      ~format:"uri" ~min_length:2 ~max_length:9 ~pattern:"^a+$"
      ~minimum:1.5 ~maximum:9.25 ~min_items:1 ~max_items:4
      ~options:[ ("a", "Alpha"); ("b", "Beta") ] ~custom:true
      ~default:(Json.String "dflt") ~url:"https://x.example" ()
  in
  out ("form_field full: " ^ json_str (Mcp_wiring.form_field_json full_field));
  out
    ("form_field minimal: "
    ^ json_str
        (Mcp_wiring.form_field_json
           (Auth_login.field ~key:"k" ~field_type:"boolean" ())));
  out
    ("form_field floats: "
    ^ json_str
        (Mcp_wiring.form_field_json
           (Auth_login.field ~key:"f" ~field_type:"number" ~minimum:0.1
              ~maximum:100.0 ())));

  step "S1 pool keys";
  let pk ?credential_id ?cwd config =
    esc (Mcp_wiring.pool_key_of ~version:"9.9" ?credential_id ?cwd config)
  in
  out ("pk remote default: " ^ pk (remote_cfg "https://a.example/mcp"));
  out ("pk remote disabled oauth: " ^ pk (remote_cfg ~oauth:Mcp.Oauth_disabled "https://a.example/mcp"));
  out
    ("pk remote oauth config: "
    ^ pk
        (remote_cfg
           ~oauth:
             (Mcp.Oauth_config
                {
                  client_id = Some "cid";
                  client_secret = Some "sekret";
                  scope = Some "read write";
                  callback_port = Some 8080;
                  redirect_uri = Some "http://localhost/cb";
                  auth_server_metadata_url = Some "https://auth.example/meta";
                })
           ~headers:[ ("X-A", "1"); ("Authorization", "Bearer z") ]
           ~codemode:false ~protocol:Mcp.V2026_07_28
           ~timeout:
             {
               startup = Some 1000;
               catalog = None;
               execution = Some 5000;
             }
           "https://a.example/mcp"));
  out ("pk remote credential: " ^ pk ~credential_id:"cred_7" (remote_cfg "https://a.example/mcp"));
  out ("pk remote empty headers: " ^ pk (remote_cfg ~headers:[] "https://a.example/mcp"));
  out ("pk local: " ^ pk (local_cfg [ "srv"; "--flag" ]));
  out
    ("pk local cwd env: "
    ^ pk ~cwd:"/work/dir"
        (local_cfg ~environment:[ ("B", "2"); ("A", "1") ] [ "srv" ]));
  out ("pooled remote: " ^ string_of_bool (Mcp_wiring.pooled_eligible (remote_cfg "https://a.example/mcp")));
  out ("pooled remote pool=false: " ^ string_of_bool (Mcp_wiring.pooled_eligible (remote_cfg ~pool:false "https://a.example/mcp")));
  out ("pooled remote legacy: " ^ string_of_bool (Mcp_wiring.pooled_eligible (remote_cfg ~protocol:Mcp.Legacy "https://a.example/mcp")));
  out ("pooled remote identity: " ^ string_of_bool (Mcp_wiring.pooled_eligible (remote_cfg ~identity:"corp" "https://a.example/mcp")));
  out ("pooled local default: " ^ string_of_bool (Mcp_wiring.pooled_eligible (local_cfg [ "srv" ])));
  out ("pooled local pool=true: " ^ string_of_bool (Mcp_wiring.pooled_eligible (local_cfg ~pool:true [ "srv" ])));
  out ("pooled local legacy pool=true: " ^ string_of_bool (Mcp_wiring.pooled_eligible (local_cfg ~pool:true ~protocol:Mcp.Legacy [ "srv" ])));

  step "S1 parse_arguments";
  List.iter
    (fun input ->
      out
        (Printf.sprintf "parse %s -> [%s]" (esc input)
           (String.concat ","
              (List.map esc (Mcp_wiring.parse_arguments input)))))
    [
      "";
      "one two  three";
      "\"hello world\" plain";
      "'single quoted' x";
      "a\"b c\"d";
      "[Image 1] after";
      "[image 12] x";
      "[Image] no";
      "[Imagex 1] no";
      "\"unterminated";
      "  spaced  \"a b\"  'c' ";
      "a'b";
      "\"\" empty";
      "[IMAGE  3] caps";
      "tab\tsep\nlines";
    ];
  out
    ("sanitize: "
    ^ Mcp_wiring.sanitize_command_part "my server@v2.0/x");
  out
    ("prompt_command_name: "
    ^ Mcp_wiring.prompt_command_name
        (mk_prompt ~server:"my server" ~name:"do it!" ()));

  step "S1 message json conversions";
  let sample_json =
    Json.Object
      [
        ("i", Json.Number "42");
        ("neg", Json.Number "-7");
        ("f", Json.Number "1.5");
        ("e", Json.Number "1e3");
        ("big", Json.Number "9007199254740993");
        ("bad", Json.Number "abc");
        ("s", Json.String "txt");
        ("b", Json.Bool true);
        ("n", Json.Null);
        ("arr", Json.Array [ Json.Number "0.25"; Json.String "x" ]);
      ]
  in
  let as_msg = Mcp_wiring.message_json_of_json sample_json in
  out ("msg: " ^ msg_json_str as_msg);
  out ("back: " ^ json_str (Mcp_wiring.json_of_message_json as_msg));
  out
    ("msg float g: "
    ^ json_str
        (Mcp_wiring.json_of_message_json
           (Message.Object
              [
                ("a", Message.Float 0.0000123);
                ("b", Message.Float 1234567.0);
                ("c", Message.Float (-2.5));
                ("d", Message.Float 100.0);
              ])));

  step "S1 result content and errors";
  let result1 : Mcp.call_result =
    {
      is_error = false;
      content =
        [
          Mcp.Text "hello";
          Mcp.Media { data = "aGk="; mime_type = "image/png"; uri = None };
          Mcp.Media
            {
              data = "zz";
              mime_type = "text/plain";
              uri = Some "file:///x.txt";
            };
        ];
      blocks = [];
      structured = None;
      meta = None;
    }
  in
  out
    ("content: "
    ^ String.concat "; "
        (List.map
           (function
             | Message.ToolText { text } -> "text:" ^ esc text
             | Message.ToolFile { uri; mime; name } ->
                 Printf.sprintf "file:%s:%s:%s" (esc uri) mime (opt_str name))
           (Mcp_wiring.content_of_result result1)));
  let err_result content structured : Mcp.call_result =
    { is_error = true; content; blocks = []; structured; meta = None }
  in
  out ("err text: " ^ esc (Mcp_wiring.error_message_of_result (err_result [ Mcp.Text " boom "; Mcp.Text "again" ] None)));
  out ("err empty: " ^ esc (Mcp_wiring.error_message_of_result (err_result [] None)));
  out ("err media only: " ^ esc (Mcp_wiring.error_message_of_result (err_result [ Mcp.Media { data = "x"; mime_type = "image/png"; uri = None } ] None)));
  out
    ("err structured: "
    ^ esc
        (Mcp_wiring.error_message_of_result
           (err_result [] (Some (Json.Object [ ("code", Json.Number "7") ])))));
  out
    ("err structured codemode: "
    ^ esc
        (Mcp_wiring.error_message_of_result ~codemode:true
           (err_result [ Mcp.Text "txt" ]
              (Some (Json.Object [ ("code", Json.Number "7") ])))));
  out
    ("err structured text wins: "
    ^ esc
        (Mcp_wiring.error_message_of_result
           (err_result [ Mcp.Text "txt" ]
              (Some (Json.Object [ ("code", Json.Number "7") ])))));

  step "S1 meta readers";
  let meta_tool meta = mk_tool ~server:"s" ~name:"t" ?meta () in
  out ("meta_async none: " ^ opt_bool (Mcp_wiring.meta_async (meta_tool None)));
  out
    ("meta_async true: "
    ^ opt_bool
        (Mcp_wiring.meta_async
           (meta_tool (Some (Json.Object [ ("async", Json.Bool true) ])))));
  out
    ("meta_async wrong type: "
    ^ opt_bool
        (Mcp_wiring.meta_async
           (meta_tool (Some (Json.Object [ ("async", Json.String "yes") ])))));
  out
    ("meta_native obj: "
    ^ (match
         Mcp_wiring.meta_native
           (meta_tool
              (Some
                 (Json.Object
                    [ ("native", Json.Object [ ("k", Json.Number "1") ]) ])))
       with
       | Some json -> json_str json
       | None -> "-"));
  out
    ("meta_native nonobj: "
    ^ (match
         Mcp_wiring.meta_native
           (meta_tool (Some (Json.Object [ ("native", Json.Number "1") ])))
       with
       | Some json -> json_str json
       | None -> "-"));
  let freeform_str = function
    | None -> "-"
    | Some (Ai_freeform.Text field) -> "text:" ^ opt_str field
    | Some (Ai_freeform.Lark { grammar; field }) ->
        "lark:" ^ grammar ^ ":" ^ opt_str field
    | Some (Ai_freeform.Regex { pattern; field }) ->
        "regex:" ^ pattern ^ ":" ^ opt_str field
  in
  out
    ("meta_freeform lark: "
    ^ freeform_str
        (Mcp_wiring.meta_freeform
           (meta_tool
              (Some
                 (Json.Object
                    [
                      ( "freeform",
                        Json.Object
                          [
                            ("type", Json.String "lark");
                            ("grammar", Json.String "start: WORD");
                            ("field", Json.String "input");
                          ] );
                    ])))));
  out
    ("meta_freeform bad: "
    ^ freeform_str
        (Mcp_wiring.meta_freeform
           (meta_tool
              (Some
                 (Json.Object
                    [
                      ( "freeform",
                        Json.Object [ ("type", Json.String "lark") ] );
                    ])))));
  out
    ("effective_name: "
    ^ Mcp_wiring.effective_name
        (mk_tool ~server:"my.server" ~name:"do thing" ()));

  step "S1 catalog json";
  let catalog : Mcp_wiring.resource_catalog =
    {
      resources =
        [
          mk_resource ~server:"b" ~name:"zeta" ~uri:"file:///z" ();
          mk_resource ~server:"a" ~name:"alpha" ~uri:"file:///a" ();
          mk_resource ~server:"a" ~name:"alpha" ~uri:"file:///a2" ();
        ];
      templates =
        [
          mk_template ~server:"a" ~name:"t2" ~uri_template:"file:///{x}" ();
          mk_template ~server:"a" ~name:"t1" ~uri_template:"file:///{y}" ();
        ];
    }
  in
  let sorted = Mcp_wiring.sort_catalog catalog in
  out
    ("sorted resources: "
    ^ String.concat "; " (List.map resource_str sorted.resources));
  out
    ("sorted templates: "
    ^ String.concat "; " (List.map template_str sorted.templates));
  out ("catalog_json: " ^ json_str (Mcp_wiring.catalog_json sorted));
  out
    ("resource_content_json: "
    ^ json_str
        (Mcp_wiring.resource_content_json
           {
             server = "a";
             uri = "file:///a";
             contents =
               [
                 Mcp.Resource_text
                   {
                     uri = "file:///a";
                     text = "body";
                     mime_type = Some "text/plain";
                     meta = Some (Json.Object [ ("k", Json.Bool true) ]);
                   };
                 Mcp.Resource_blob
                   { uri = "file:///b"; blob = "AA=="; mime_type = None; meta = None };
               ];
           }));
  out ("not_found: " ^ Mcp_wiring.not_found "ghost");
  out "S1 done";

  (* ---------- S2 registry basics ---------- *)
  step "S2 create and statuses";
  let store2 = Credential.create_store () in
  let config2 : Mcp.config =
    {
      timeout = Some { startup = Some 111; catalog = Some 222; execution = None };
      servers =
        [
          ("zeta", local_cfg [ "zeta-srv" ]);
          ("alpha", remote_cfg "https://alpha.example/mcp");
          ("off", local_cfg ~disabled:true [ "off-srv" ]);
          ("idp", remote_cfg ~identity:"corp" "https://idp.example/mcp");
        ];
    }
  in
  let reg2 =
    Mcp_wiring.create ~directory:"/work" ~version:"1.2" ~credentials:store2
      ~identities config2
  in
  show_registry reg2;
  out
    ("statuses: "
    ^ String.concat "; "
        (List.map
           (fun (s : Mcp.server_status) ->
             s.name ^ "=" ^ status_str s.status ^ ":" ^ opt_str s.title)
           (Mcp_wiring.statuses reg2)));
  out ("render_list:\n" ^ esc (Mcp_wiring.render_list reg2));
  out
    ("render_list empty: "
    ^ esc
        (Mcp_wiring.render_list
           (Mcp_wiring.create ~directory:"/work" ~credentials:store2
              Mcp.empty_config)));
  out
    ("find alpha: "
    ^ (match Mcp_wiring.find reg2 "alpha" with
       | Some server -> server.name
       | None -> "-"));
  out
    ("find ghost: "
    ^ (match Mcp_wiring.find reg2 "ghost" with
       | Some server -> server.name
       | None -> "-"));
  out
    ("credentials_integration idp: "
    ^ opt_str
        (Mcp_wiring.credentials_integration
           (Option.get (Mcp_wiring.find reg2 "idp"))));
  out
    ("credentials_integration alpha: "
    ^ opt_str
        (Mcp_wiring.credentials_integration
           (Option.get (Mcp_wiring.find reg2 "alpha"))));
  out
    ("credentials_integration zeta: "
    ^ opt_str
        (Mcp_wiring.credentials_integration
           (Option.get (Mcp_wiring.find reg2 "zeta"))));
  let alpha2 = Option.get (Mcp_wiring.find reg2 "alpha") in
  let timeouts2 = Mcp_wiring.timeouts reg2 alpha2 in
  out
    (Printf.sprintf "timeouts alpha: startup=%s catalog=%s execution=%s"
       (opt_int timeouts2.startup) (opt_int timeouts2.catalog)
       (opt_int timeouts2.execution));
  out ("catalog_timeout alpha: " ^ string_of_int (Mcp_wiring.catalog_timeout reg2 alpha2));
  out ("execution_timeout alpha: " ^ string_of_int (Mcp_wiring.execution_timeout reg2 alpha2));
  out ("catalog_timeout_of alpha: " ^ string_of_int (Mcp_wiring.catalog_timeout_of reg2 alpha2));
  let zeta2 = Option.get (Mcp_wiring.find reg2 "zeta") in
  out ("catalog_timeout zeta: " ^ string_of_int (Mcp_wiring.catalog_timeout reg2 zeta2));
  out ("execution_timeout zeta: " ^ string_of_int (Mcp_wiring.execution_timeout reg2 zeta2));

  step "S2 latest_credential";
  let int_alpha = Mcp_wiring.integration_id ~name:"alpha" ~url:"https://alpha.example/mcp" in
  out ("latest none: " ^ (match Mcp_wiring.latest_credential reg2 int_alpha with Some e -> e.id | None -> "-"));
  let _ =
    Credential.create store2 ~id:"c1" ~label:"first" ~integration_id:int_alpha
      (Credential.Key { key = "k1"; metadata = None })
  in
  let _ =
    Credential.create store2 ~id:"c2" ~label:"second" ~integration_id:int_alpha
      (Credential.Key { key = "k2"; metadata = None })
  in
  out ("creds alpha: " ^ creds_str store2 int_alpha);
  out ("latest: " ^ (match Mcp_wiring.latest_credential reg2 int_alpha with Some e -> e.id | None -> "-"));
  drain_log ();

  step "S2 guidance summaries";
  zeta2.instructions <- Some "Use zeta tools carefully.";
  zeta2.tools <- [ mk_tool ~server:"zeta" ~name:"z1" () ];
  alpha2.instructions <- Some "Alpha guidance.";
  alpha2.tools <- [];
  let idp2 = Option.get (Mcp_wiring.find reg2 "idp") in
  idp2.instructions <- Some "Idp guidance.";
  idp2.tools <- [ mk_tool ~server:"idp" ~name:"i1" () ];
  let guidance_str summaries =
    String.concat "; "
      (List.map
         (fun (s : Instructions.mcp_summary) ->
           Printf.sprintf "%s|%s|%s" s.mcp_server s.mcp_instructions
             (opt_bool s.mcp_codemode))
         summaries)
  in
  out ("guidance no policy: " ^ guidance_str (Mcp_wiring.guidance_summaries reg2));
  let deny_zeta : Permission.policy =
    [ { action = "zeta_z1"; resource = "*"; effect = Permission.Deny } ]
  in
  out
    ("guidance deny zeta: "
    ^ guidance_str (Mcp_wiring.guidance_summaries ~policy:deny_zeta reg2));
  let deny_all : Permission.policy =
    [ { action = "*"; resource = "*"; effect = Permission.Deny } ]
  in
  out
    ("guidance deny all: "
    ^ guidance_str (Mcp_wiring.guidance_summaries ~policy:deny_all reg2));
  out
    ("instructions list: "
    ^ String.concat "; "
        (List.map
           (fun (name, text) -> name ^ "=" ^ text)
           (Mcp_wiring.instructions reg2)));
  (* codemode off in config -> Some false *)
  let reg2b =
    Mcp_wiring.create ~directory:"/work" ~credentials:store2
      {
        timeout = None;
        servers =
          [ ("direct", local_cfg ~codemode:false [ "d" ]) ];
      }
  in
  let direct2 = Option.get (Mcp_wiring.find reg2b "direct") in
  direct2.instructions <- Some "Direct guidance.";
  direct2.tools <- [ mk_tool ~server:"direct" ~name:"d1" () ];
  out ("guidance direct: " ^ guidance_str (Mcp_wiring.guidance_summaries reg2b));

  step "S2 of_config";
  let config_json =
    Json.Object
      [
        ( "mcp",
          Json.Object
            [
              ("timeout", Json.Number "5000");
              ( "servers",
                Json.Object
                  [
                    ( "loc",
                      Json.Object
                        [
                          ("type", Json.String "local");
                          ( "command",
                            Json.Array
                              [ Json.String "loc-srv"; Json.String "--x" ] );
                          ("cwd", Json.String "sub");
                        ] );
                    ( "rem",
                      Json.Object
                        [
                          ("type", Json.String "remote");
                          ("url", Json.String "https://rem.example/mcp");
                          ("oauth", Json.Bool false);
                        ] );
                    ( "bad",
                      Json.Object [ ("type", Json.String "remote") ] );
                    ( "denied",
                      Json.Object
                        [
                          ("type", Json.String "local");
                          ("command", Json.Array [ Json.String "d-srv" ]);
                        ] );
                  ] );
              ( "legacy1",
                Json.Object
                  [
                    ("type", Json.String "local");
                    ("command", Json.Array [ Json.String "leg-srv" ]);
                    ("enabled", Json.Bool false);
                  ] );
              ( "skipme",
                Json.Object [ ("enabled", Json.Bool true) ] );
            ] );
      ]
  in
  let managed : Managed_policy.statement list =
    [ { action = "mcp.use"; resource = "denied"; effect = "deny" } ]
  in
  let reg2c =
    Mcp_wiring.of_config ~directory:"/work" ~credentials:store2 ~managed
      { Config.extra = [ ("mcp", List.assoc "mcp" (match config_json with Json.Object f -> f | _ -> [])) ] }
  in
  show_registry reg2c;
  out ("of_config render:\n" ^ esc (Mcp_wiring.render_list reg2c));
  let reg2d =
    Mcp_wiring.of_config ~directory:"/work" ~credentials:store2
      { Config.extra = [] }
  in
  out ("of_config no mcp key: " ^ registry_str reg2d);
  out "S2 done";

  (* ---------- S3 local private connect + execute ---------- *)
  step "S3 local connect";
  let store3 = Credential.create_store () in
  let tool_search =
    mk_tool ~server:"srv" ~name:"search" ~title:"Search"
      ~description:"Search things"
      ~meta:
        (Json.Object
           [
             ("async", Json.Bool true);
             ("native", Json.Object [ ("kind", Json.String "hosted") ]);
             ( "freeform",
               Json.Object
                 [ ("type", Json.String "text"); ("field", Json.String "q") ] );
           ])
      ()
  in
  let tool_app =
    mk_tool ~server:"srv" ~name:"apponly" ~description:"App only"
      ~meta:
        (Json.Object
           [
             ( "ui",
               Json.Object
                 [
                   ("resourceUri", Json.String "ui://srv/app");
                   ( "visibility",
                     Json.Array [ Json.String "app" ] );
                 ] );
           ])
      ()
  in
  let tool_plain = mk_tool ~server:"srv" ~name:"plain" () in
  let attempt3 = empty_attempt () in
  attempt3.title <- Some "Srv Title";
  attempt3.instructions_text <- Some "Srv instructions.";
  attempt3.tools_q :=
    [ Ok [ tool_search; tool_app; tool_plain ]; Ok [ tool_search; tool_plain ] ];
  attempt3.prompts_q :=
    [
      Ok
        [
          mk_prompt ~server:"srv" ~name:"greet"
            ~arguments:
              [
                {
                  name = "who";
                  title = None;
                  description = None;
                  required = Some true;
                };
                {
                  name = "style";
                  title = None;
                  description = None;
                  required = Some false;
                };
              ]
            ();
        ];
      Ok [ mk_prompt ~server:"srv" ~name:"greet" () ];
    ];
  attempt3.skills_q := [ Ok [ mk_skill ~uri:"skill://srv/one" ~name:"one" () ] ];
  Hashtbl.replace attempt3.calls "search"
    (ref
       [
         Mcp.Call_ok
           {
             is_error = false;
             content =
               [
                 Mcp.Text "found it";
                 Mcp.Media
                   { data = "aGk="; mime_type = "image/png"; uri = None };
               ];
             blocks =
               [
                 Json.Object
                   [ ("type", Json.String "text"); ("text", Json.String "found it") ];
                 Json.Object
                   [ ("type", Json.String "image"); ("data", Json.String "aGk=") ];
               ];
             structured = Some (Json.Object [ ("hits", Json.Number "3") ]);
             meta = Some (Json.Object [ ("trace", Json.String "t-1") ]);
           };
         Mcp.Call_ok
           {
             is_error = true;
             content = [ Mcp.Text "search exploded" ];
             blocks = [];
             structured = None;
             meta = None;
           };
         Mcp.Call_err "transport down";
         Mcp.Call_raise_unix;
         Mcp.Call_raise_sys "sys boom";
         Mcp.Call_raise_fail "fail boom";
       ]);
  Hashtbl.replace attempt3.calls "plain"
    (ref
       [
         Mcp.Call_ok
           {
             is_error = false;
             content = [ Mcp.Text "plain ok" ];
             blocks = [];
             structured = None;
             meta = None;
           };
         Mcp.Call_ok
           {
             is_error = false;
             content = [];
             blocks = [];
             structured = Some (Json.Object [ ("v", Json.Number "1.5") ]);
             meta = Some (Json.Object [ ("m", Json.Bool false) ]);
           };
       ]);
  Mcp.script "srv" [ Mcp.Connect_ok attempt3 ];
  let reg3 =
    Mcp_wiring.create ~directory:"/work" ~version:"2.0" ~credentials:store3
      {
        timeout = None;
        servers = [ ("srv", local_cfg ~pool:false [ "srv-bin" ]) ];
      }
  in
  let srv3 = Option.get (Mcp_wiring.find reg3 "srv") in
  out ("connect srv: " ^ result_str (fun () -> "()") (Mcp_wiring.connect reg3 srv3));
  show_registry reg3;
  out
    ("all_tools: "
    ^ String.concat "; " (List.map tool_str (Mcp_wiring.all_tools reg3)));
  out
    ("model_tools: "
    ^ String.concat "; "
        (List.map
           (fun (t : Mcp.tool) -> Mcp_wiring.effective_name t)
           (Mcp_wiring.model_tools reg3)));
  out
    ("definitions: "
    ^ String.concat "; "
        (List.map
           (fun (d : Tool_loop.definition) ->
             Printf.sprintf "%s id=%s desc=%s action=%s leaf=%s async=%s native=%s freeform=%s"
               d.name d.id d.description d.permission_action d.leaf_name
               (opt_bool d.async_)
               (match d.native with Some j -> msg_json_str j | None -> "-")
               (match d.freeform with
                | Some (Ai_freeform.Text f) -> "text:" ^ opt_str f
                | Some (Ai_freeform.Lark { grammar; field }) ->
                    "lark:" ^ grammar ^ ":" ^ opt_str field
                | Some (Ai_freeform.Regex { pattern; field }) ->
                    "regex:" ^ pattern ^ ":" ^ opt_str field
                | None -> "-"))
           (Mcp_wiring.definitions reg3)));
  out
    ("provider_tools: "
    ^ String.concat "; "
        (List.map
           (fun (t : Provider_openai.tool) ->
             Printf.sprintf "%s desc=%s schema=%s async=%s native=%s" t.name
               t.description (msg_json_str t.input_schema) (opt_bool t.async_)
               (match t.native with Some j -> msg_json_str j | None -> "-"))
           (Mcp_wiring.provider_tools reg3)));
  out
    ("find_tool srv_search: "
    ^ (match Mcp_wiring.find_tool reg3 "srv_search" with
       | Some t -> t.name
       | None -> "-"));
  out
    ("find_tool ghost: "
    ^ (match Mcp_wiring.find_tool reg3 "ghost" with
       | Some t -> t.name
       | None -> "-"));

  step "S3 execute";
  let ctx3 = Tool_loop.make_context ~session_id:"ses_1" () in
  let exec3 name input =
    match
      Mcp_wiring.execute reg3 ctx3
        (Tool_loop.call ~id:("call-" ^ name) ~name input)
    with
    | Some settled -> settled_str settled
    | None -> "none"
  in
  out
    ("exec search: "
    ^ exec3 "srv_search"
        (Message.Object [ ("q", Message.String "cats"); ("n", Message.Int 2) ]));
  drain_log ();
  out ("exec search error result: " ^ exec3 "srv_search" (Message.Object []));
  drain_log ();
  out ("exec search transport: " ^ exec3 "srv_search" (Message.Object []));
  drain_log ();
  out ("exec search unix raise: " ^ exec3 "srv_search" (Message.Object []));
  drain_log ();
  out ("exec search sys raise: " ^ exec3 "srv_search" (Message.Object []));
  drain_log ();
  out ("exec search fail raise: " ^ exec3 "srv_search" (Message.Object []));
  drain_log ();
  out ("exec plain: " ^ exec3 "srv_plain" (Message.Object []));
  drain_log ();
  out ("exec plain structured: " ^ exec3 "srv_plain" (Message.Object []));
  drain_log ();
  out ("exec apponly hidden: " ^ exec3 "srv_apponly" (Message.Object []));
  out ("exec unknown: " ^ exec3 "nope_tool" (Message.Object []));
  drain_log ();

  step "S3 execute guards";
  let ctx3pe = Tool_loop.make_context ~session_id:"ses_1" () in
  out
    ("exec provider_executed: "
    ^ (match
         Mcp_wiring.execute reg3 ctx3pe
           (Tool_loop.call ~provider_executed:true ~id:"c-pe" ~name:"srv_plain"
              (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  drain_log ();
  let ctx3ls =
    Tool_loop.make_context ~session_id:"ses_1" ~last_step:true
      ~ends_turn_tool:"srv_plain" ()
  in
  out
    ("exec last_step other: "
    ^ (match
         Mcp_wiring.execute reg3 ctx3ls
           (Tool_loop.call ~id:"c-ls1" ~name:"srv_search" (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  drain_log ();
  Hashtbl.replace attempt3.calls "plain"
    (ref
       [
         Mcp.Call_ok
           {
             is_error = false;
             content = [ Mcp.Text "last ok" ];
             blocks = [];
             structured = None;
             meta = None;
           };
       ]);
  out
    ("exec last_step ends_turn: "
    ^ (match
         Mcp_wiring.execute reg3 ctx3ls
           (Tool_loop.call ~id:"c-ls2" ~name:"srv_plain" (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  drain_log ();
  let ctx3auth = Tool_loop.make_context ~session_id:"ses_1" () in
  Tool_loop.script_authorize ctx3auth "srv_plain"
    [
      Tool_loop.Authorize_blocked
        {
          rules = [];
          permission = "srv_plain";
          resources = [ "*" ];
          reason = Some "blocked by policy";
        };
      Tool_loop.Authorize_corrected "use search instead";
      Tool_loop.Authorize_declined;
    ];
  let exec3a name =
    match
      Mcp_wiring.execute reg3 ctx3auth
        (Tool_loop.call ~id:("c-" ^ name) ~name (Message.Object []))
    with
    | Some settled -> settled_str settled
    | None -> "none"
  in
  out ("exec blocked: " ^ exec3a "srv_plain");
  drain_log ();
  out ("exec corrected: " ^ exec3a "srv_plain");
  drain_log ();
  out ("exec declined: " ^ exec3a "srv_plain");
  drain_log ();
  out
    ("exec blocked default msg: "
    ^ (Tool_loop.script_authorize ctx3auth "srv_plain"
         [
           Tool_loop.Authorize_blocked
             {
               rules = [];
               permission = "srv_plain";
               resources = [ "*" ];
               reason = None;
             };
         ];
       exec3a "srv_plain"));
  drain_log ();

  step "S3 execute_calls";
  let ctx3calls = Tool_loop.make_context ~session_id:"ses_2" () in
  Tool_loop.script_builtin ctx3calls "read"
    [
      Tool_loop.Completed
        {
          content = [ Message.ToolText { text = "file body" } ];
          metadata = None;
          output = None;
        };
    ];
  Tool_loop.script_authorize ctx3calls "srv_plain"
    [ Tool_loop.Authorize_declined ];
  Hashtbl.replace attempt3.calls "plain"
    (ref
       [
         Mcp.Call_ok
           {
             is_error = false;
             content = [ Mcp.Text "never" ];
             blocks = [];
             structured = None;
             meta = None;
           };
       ]);
  Hashtbl.replace attempt3.calls "search"
    (ref
       [
         Mcp.Call_ok
           {
             is_error = false;
             content = [ Mcp.Text "after decline" ];
             blocks = [];
             structured = None;
             meta = None;
           };
       ]);
  let calls3 =
    Mcp_wiring.execute_calls reg3 ctx3calls
      [
        Tool_loop.call ~id:"k1" ~name:"read" (Message.Object []);
        Tool_loop.call ~id:"k2" ~name:"srv_plain" (Message.Object []);
        Tool_loop.call ~id:"k3" ~name:"srv_search" (Message.Object []);
      ]
  in
  out ("execute_calls: " ^ String.concat " | " (List.map settled_str calls3));
  drain_log ();

  step "S3 refresh tools and disconnect";
  (match Mcp.last_client "srv" with
   | Some client -> Mcp.fire_tools_changed client
   | None -> out "no client");
  show_registry reg3;
  Mcp_wiring.disconnect srv3;
  show_registry reg3;
  let ctx3down = Tool_loop.make_context ~session_id:"ses_3" () in
  out
    ("exec disconnected retained: "
    ^ (match
         Mcp_wiring.execute reg3 ctx3down
           (Tool_loop.call ~id:"c-down" ~name:"srv_search" (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  drain_log ();
  Tool_loop.script_authorize ctx3down "srv_search"
    [ Tool_loop.Authorize_declined ];
  out
    ("exec disconnected declined: "
    ^ (match
         Mcp_wiring.execute reg3 ctx3down
           (Tool_loop.call ~id:"c-down2" ~name:"srv_search" (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  drain_log ();
  Mcp_wiring.close_all reg3;
  show_registry reg3;
  out "S3 done";

  (* ---------- S4 remote private + auth provider ---------- *)
  step "S4 remote connect token present";
  let store4 = Credential.create_store () in
  let int_r1 = Mcp_wiring.integration_id ~name:"r1" ~url:"https://r1.example/mcp" in
  let oauth_value ~refresh ~access ~expires ?metadata () =
    Credential.OAuth
      { method_id = int_r1; refresh; access; expires; metadata }
  in
  let discovery_meta =
    [
      ( "discovery",
        Json.Object
          [ ("authorizationServer", Json.String "https://auth.example") ] );
      ( "client",
        Json.Object [ ("client_id", Json.String "cid-1") ] );
    ]
  in
  let _ =
    Credential.create store4 ~id:"r1c1" ~integration_id:int_r1
      (oauth_value ~refresh:"rt-1" ~access:"at-1" ~expires:0
         ~metadata:discovery_meta ())
  in
  drain_log ();
  let attempt4 = empty_remote_attempt () in
  attempt4.title <- Some "R1 Title";
  attempt4.provider_steps <- [ Mcp_remote.Present_token ];
  attempt4.tools_q := [ Ok [ mk_tool ~server:"r1" ~name:"rt" () ] ];
  attempt4.prompts_q := [ Ok [] ];
  attempt4.skills_q := [ Ok [] ];
  Mcp_remote.script "r1" [ Mcp_remote.Connect_ok attempt4 ];
  let send_log = ref [] in
  let send_ok (request : Oauth_refresh.token_request) =
    send_log := !send_log @ [ request ];
    Mwlog.add
      (Printf.sprintf "refresh_send %s %s" request.url request.body);
    Ok
      ( 200,
        "{\"access_token\":\"at-2\",\"refresh_token\":\"rt-2\",\"expires_in\":7200,\"scope\":\"read  write\"}" )
  in
  let reg4 =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      ~refresh_send:send_ok
      {
        timeout = None;
        servers =
          [ ("r1", remote_cfg ~pool:false "https://r1.example/mcp") ];
      }
  in
  let r1 = Option.get (Mcp_wiring.find reg4 "r1") in
  out ("connect r1: " ^ result_str (fun () -> "()") (Mcp_wiring.connect reg4 r1));
  show_registry reg4;

  step "S4 refresh ahead success";
  let _ =
    Credential.update store4 "r1c1"
      ~value:
        (oauth_value ~refresh:"rt-1" ~access:"at-1" ~expires:1
           ~metadata:discovery_meta ())
      ()
  in
  let provider4 = Mcp_wiring.auth_provider reg4 r1 in
  out ("token refresh-ahead: " ^ opt_str (provider4.token ()));
  drain_log ();
  out ("creds r1 after refresh: " ^ creds_str store4 int_r1);
  out ("token again (fresh): " ^ opt_str (provider4.token ()));
  drain_log ();

  step "S4 refresh ahead failure keeps access";
  let _ =
    Credential.update store4 "r1c1"
      ~value:
        (oauth_value ~refresh:"rt-9" ~access:"at-9" ~expires:1
           ~metadata:discovery_meta ())
      ()
  in
  let send_fail (_request : Oauth_refresh.token_request) =
    Mwlog.add "refresh_send error network down";
    Error "network down"
  in
  let reg4b =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      ~refresh_send:send_fail
      {
        timeout = None;
        servers =
          [ ("r1", remote_cfg ~pool:false "https://r1.example/mcp") ];
      }
  in
  let r1b = Option.get (Mcp_wiring.find reg4b "r1") in
  let provider4b = Mcp_wiring.auth_provider reg4b r1b in
  out ("token refresh fails: " ^ opt_str (provider4b.token ()));
  drain_log ();
  out ("token spent second call: " ^ opt_str (provider4b.token ()));
  drain_log ();
  out ("creds r1 unchanged: " ^ creds_str store4 int_r1);

  step "S4 refresh ahead no discovery";
  let _ =
    Credential.update store4 "r1c1"
      ~value:(oauth_value ~refresh:"rt-9" ~access:"at-9" ~expires:1 ())
      ()
  in
  let provider4c = Mcp_wiring.auth_provider reg4b r1b in
  out ("token no discovery: " ^ opt_str (provider4c.token ()));
  drain_log ();

  step "S4 token key credential";
  let _ =
    Credential.update store4 "r1c1"
      ~value:(Credential.Key { key = "k"; metadata = None })
      ()
  in
  out ("token key cred: " ^ opt_str (provider4c.token ()));
  drain_log ();

  step "S4 on_unauthorized outcomes";
  let challenge4 : Mcp_remote.challenge =
    { resource_metadata_url = None; scope = Some "read" }
  in
  let unauth_str provider =
    match provider.Mcp_remote.on_unauthorized challenge4 with
    | Ok () -> "ok"
    | Error message -> "error " ^ esc message
  in
  (* no refresh token -> sign out *)
  let _ =
    Credential.update store4 "r1c1"
      ~value:(oauth_value ~refresh:"" ~access:"at-9" ~expires:0 ())
      ()
  in
  out ("unauth no refresh: " ^ unauth_str provider4c);
  Thread.delay 0.3;
  drain_log ();
  show_registry reg4;
  out ("creds after signout: " ^ creds_str store4 int_r1);
  (* refresh rejected (send error code) -> sign out *)
  let _ =
    Credential.create store4 ~id:"r1c2" ~integration_id:int_r1
      (oauth_value ~refresh:"rt-r" ~access:"at-r" ~expires:0
         ~metadata:discovery_meta ())
  in
  Thread.delay 0.3;
  drain_log ();
  show_registry reg4;
  let send_rejected (_request : Oauth_refresh.token_request) =
    Mwlog.add "refresh_send error invalid_grant";
    Error "invalid_grant"
  in
  let reg4d =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      ~refresh_send:send_rejected
      {
        timeout = None;
        servers =
          [ ("r1", remote_cfg ~pool:false "https://r1.example/mcp") ];
      }
  in
  let provider4d =
    Mcp_wiring.auth_provider reg4d (Option.get (Mcp_wiring.find reg4d "r1"))
  in
  out ("unauth rejected: " ^ unauth_str provider4d);
  Thread.delay 0.3;
  drain_log ();
  show_registry reg4;
  out ("creds after rejected signout: " ^ creds_str store4 int_r1);
  (* transient refresh failure -> keep *)
  let _ =
    Credential.create store4 ~id:"r1c3" ~integration_id:int_r1
      (oauth_value ~refresh:"rt-t" ~access:"at-t" ~expires:0
         ~metadata:discovery_meta ())
  in
  Thread.delay 0.3;
  drain_log ();
  show_registry reg4;
  let send_transient (request : Oauth_refresh.token_request) =
    Mwlog.add
      (Printf.sprintf "refresh_send %s %s" request.url request.body);
    Ok (503, "oops")
  in
  let reg4e =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      ~refresh_send:send_transient
      {
        timeout = None;
        servers =
          [ ("r1", remote_cfg ~pool:false "https://r1.example/mcp") ];
      }
  in
  let provider4e =
    Mcp_wiring.auth_provider reg4e (Option.get (Mcp_wiring.find reg4e "r1"))
  in
  out ("unauth transient: " ^ unauth_str provider4e);
  Thread.delay 0.3;
  drain_log ();
  show_registry reg4;
  out ("creds after transient: " ^ creds_str store4 int_r1);
  (* refresh ok -> retry *)
  let reg4f =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      ~refresh_send:send_ok
      {
        timeout = None;
        servers =
          [ ("r1", remote_cfg ~pool:false "https://r1.example/mcp") ];
      }
  in
  let provider4f =
    Mcp_wiring.auth_provider reg4f (Option.get (Mcp_wiring.find reg4f "r1"))
  in
  out ("unauth refresh ok: " ^ unauth_str provider4f);
  Thread.delay 0.3;
  drain_log ();
  show_registry reg4;
  out ("creds after refresh ok: " ^ creds_str store4 int_r1);
  (* anonymous provider: no integration *)
  let reg4g =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      {
        timeout = None;
        servers =
          [
            ( "anon",
              remote_cfg ~oauth:Mcp.Oauth_disabled ~pool:false
                "https://anon.example/mcp" );
          ];
      }
  in
  let provider4g =
    Mcp_wiring.auth_provider reg4g (Option.get (Mcp_wiring.find reg4g "anon"))
  in
  out ("anon token: " ^ opt_str (provider4g.token ()));
  out ("anon unauth: " ^ unauth_str provider4g);

  step "S4 remote connect failures";
  let mk_remote_reg name =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      {
        timeout = None;
        servers = [ (name, remote_cfg ~pool:false ("https://" ^ name ^ ".example/mcp")) ];
      }
  in
  Mcp_remote.script "r401"
    [
      Mcp_remote.Connect_err
        {
          error =
            Mcp_remote.Needs_auth
              {
                server = "r401";
                message = "MCP server \"https://r401.example/mcp\" requires user authorization";
                challenge = { resource_metadata_url = None; scope = None };
              };
          refusal = None;
        };
    ];
  let reg401 = mk_remote_reg "r401" in
  out
    ("connect r401: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg401 (Option.get (Mcp_wiring.find reg401 "r401"))));
  show_registry reg401;
  Mcp_remote.script "rdown"
    [
      Mcp_remote.Connect_err
        { error = Mcp_remote.Transport "dial failed"; refusal = None };
    ];
  let regdown = mk_remote_reg "rdown" in
  out
    ("connect rdown: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect regdown (Option.get (Mcp_wiring.find regdown "rdown"))));
  show_registry regdown;
  let attempt_tools_fail = empty_remote_attempt () in
  attempt_tools_fail.tools_q :=
    [ Error (Mcp_remote.Needs_auth { server = "rtf"; message = "auth needed at list"; challenge = { resource_metadata_url = None; scope = None } }) ];
  Mcp_remote.script "rtf" [ Mcp_remote.Connect_ok attempt_tools_fail ];
  let regtf = mk_remote_reg "rtf" in
  out
    ("connect rtf tools fail: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect regtf (Option.get (Mcp_wiring.find regtf "rtf"))));
  show_registry regtf;
  let attempt_tools_rpc = empty_remote_attempt () in
  attempt_tools_rpc.tools_q := [ Error (Mcp_remote.Rpc "list broke") ];
  Mcp_remote.script "rtr" [ Mcp_remote.Connect_ok attempt_tools_rpc ];
  let regtr = mk_remote_reg "rtr" in
  out
    ("connect rtr tools rpc fail: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect regtr (Option.get (Mcp_wiring.find regtr "rtr"))));
  show_registry regtr;

  step "S4 local connect failures";
  Mcp.script "ldown"
    [ Mcp.Connect_err { message = "spawn failed"; refusal = None } ];
  let regld =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      { timeout = None; servers = [ ("ldown", local_cfg ~pool:false [ "nope" ]) ] }
  in
  out
    ("connect ldown: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect regld (Option.get (Mcp_wiring.find regld "ldown"))));
  show_registry regld;
  let attempt_ltf = empty_attempt () in
  attempt_ltf.tools_q := [ Error "tools broke" ];
  Mcp.script "ltf" [ Mcp.Connect_ok attempt_ltf ];
  let regltf =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      { timeout = None; servers = [ ("ltf", local_cfg ~pool:false [ "ltf" ]) ] }
  in
  out
    ("connect ltf tools fail: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect regltf (Option.get (Mcp_wiring.find regltf "ltf"))));
  show_registry regltf;
  let attempt_lpf = empty_attempt () in
  attempt_lpf.tools_q := [ Ok [ mk_tool ~server:"lpf" ~name:"t" () ] ];
  attempt_lpf.prompts_q := [ Error "prompts broke" ];
  attempt_lpf.skills_q := [ Error "skills broke" ];
  Mcp.script "lpf" [ Mcp.Connect_ok attempt_lpf ];
  let reglpf =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      { timeout = None; servers = [ ("lpf", local_cfg ~pool:false [ "lpf" ]) ] }
  in
  out
    ("connect lpf catalog partial fail: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reglpf (Option.get (Mcp_wiring.find reglpf "lpf"))));
  show_registry reglpf;

  step "S4 identity provider";
  let token_queue =
    ref
      [
        Ok "idp-token-1";
        Error
          (Identity.Sign_in_required
             { identity = "corp"; name = "Corp SSO"; reason = Some "expired" });
        Ok "idp-token-2";
        Error (Identity.Not_found "corp");
      ]
  in
  let service4 : Identity.service =
    {
      get = (fun id -> List.assoc_opt id identities);
      token =
        (fun _id ->
          match !token_queue with
          | outcome :: rest ->
              token_queue := rest;
              outcome
          | [] -> Error (Identity.Token_error { identity = "corp"; name = "Corp SSO"; detail = "unscripted" }));
      headers = (fun headers -> Ok headers);
    }
  in
  let provider_idp =
    Mcp_wiring.identity_provider service4 ~server:"idpsrv" ~identity:"corp"
  in
  out ("idp token ok: " ^ opt_str (provider_idp.token ()));
  out ("idp unauth after ok: " ^ unauth_str provider_idp);
  out ("idp token error: " ^ opt_str (provider_idp.token ()));
  out ("idp unauth after error: " ^ unauth_str provider_idp);
  out ("idp token ok again: " ^ opt_str (provider_idp.token ()));
  out ("idp unauth after ok again: " ^ unauth_str provider_idp);
  let provider_idp_unknown =
    Mcp_wiring.identity_provider service4 ~server:"idpsrv" ~identity:"ghost"
  in
  out ("idp ghost token: " ^ opt_str (provider_idp_unknown.token ()));
  out ("idp ghost unauth: " ^ unauth_str provider_idp_unknown);
  (* identity server connect uses identity provider *)
  let attempt_idp = empty_remote_attempt () in
  attempt_idp.provider_steps <- [ Mcp_remote.Present_token; Mcp_remote.Unauthorized ];
  attempt_idp.tools_q := [ Ok [ mk_tool ~server:"idpsrv" ~name:"it" () ] ];
  attempt_idp.prompts_q := [ Ok [] ];
  attempt_idp.skills_q := [ Ok [] ];
  Mcp_remote.script "idpsrv" [ Mcp_remote.Connect_ok attempt_idp ];
  token_queue := [ Ok "idp-token-9" ];
  let regidp =
    Mcp_wiring.create ~directory:"/work" ~credentials:store4
      ~identity_service:service4 ~identities
      {
        timeout = None;
        servers =
          [
            ( "idpsrv",
              remote_cfg ~identity:"corp" ~pool:false
                "https://idpsrv.example/mcp" );
          ];
      }
  in
  out
    ("connect idpsrv: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect regidp (Option.get (Mcp_wiring.find regidp "idpsrv"))));
  show_registry regidp;
  out "S4 done";

  (* ---------- S5 pooling ---------- *)
  step "S5 pooled remote join";
  let store5 = Credential.create_store () in
  let attempt5 = empty_remote_attempt () in
  attempt5.title <- Some "Shared Title";
  attempt5.instructions_text <- Some "Shared instructions.";
  attempt5.tools_q :=
    [
      Ok
        [
          mk_tool ~server:"opener" ~name:"shared_tool" ~description:"shared" ();
          mk_tool ~server:"opener" ~name:"second" ();
        ];
      Ok [ mk_tool ~server:"opener" ~name:"shared_tool" ~description:"v2" () ];
    ];
  attempt5.prompts_q :=
    [
      Ok [ mk_prompt ~server:"opener" ~name:"sp" () ];
      Ok [ mk_prompt ~server:"opener" ~name:"sp2" () ];
    ];
  attempt5.skills_q := [ Ok [ mk_skill ~uri:"skill://shared/one" ~name:"sone" () ] ];
  Hashtbl.replace attempt5.calls "shared_tool"
    (ref
       [
         Mcp_remote.Call_ok
           {
             is_error = false;
             content = [ Mcp.Text "shared result" ];
             blocks = [];
             structured = None;
             meta = None;
           };
       ]);
  Mcp_remote.script "pool-a" [ Mcp_remote.Connect_ok attempt5 ];
  let shared_config name =
    {
      Mcp.timeout = None;
      servers =
        [ (name, remote_cfg "https://shared.example/mcp") ];
    }
  in
  let reg5a =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store5
      (shared_config "pool-a")
  in
  let reg5b =
    Mcp_wiring.create ~directory:"/other" ~version:"3.0" ~credentials:store5
      (shared_config "pool-b")
  in
  let pa = Option.get (Mcp_wiring.find reg5a "pool-a") in
  let pb = Option.get (Mcp_wiring.find reg5b "pool-b") in
  out ("connect pool-a: " ^ result_str (fun () -> "()") (Mcp_wiring.connect reg5a pa));
  show_registry reg5a;
  out ("connect pool-b (join): " ^ result_str (fun () -> "()") (Mcp_wiring.connect reg5b pb));
  show_registry reg5b;
  show_registry reg5a;
  step "S5 pooled refresh broadcast";
  (match Mcp_remote.last_client "pool-a" with
   | Some client -> Mcp_remote.fire_tools_changed client
   | None -> out "no client");
  show_registry reg5a;
  show_registry reg5b;
  (match Mcp_remote.last_client "pool-a" with
   | Some client -> Mcp_remote.fire_prompts_changed client
   | None -> out "no client");
  show_registry reg5a;
  show_registry reg5b;
  out
    ("prompts reg5b relist: "
    ^ String.concat "; "
        (List.map prompt_str (Mcp_wiring.prompts reg5b)));
  show_registry reg5a;
  show_registry reg5b;
  step "S5 pooled execute and disconnect";
  let ctx5 = Tool_loop.make_context ~session_id:"ses_5" () in
  out
    ("exec pool-b_shared_tool: "
    ^ (match
         Mcp_wiring.execute reg5b ctx5
           (Tool_loop.call ~id:"c5" ~name:"pool-b_shared_tool" (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  drain_log ();
  Mcp_wiring.disconnect pb;
  show_registry reg5b;
  show_registry reg5a;
  Mcp_wiring.disconnect pa;
  show_registry reg5a;

  step "S5 pooled legacy probe";
  let attempt5l = empty_remote_attempt () in
  attempt5l.modern <- false;
  let attempt5l2 = empty_remote_attempt () in
  attempt5l2.tools_q := [ Ok [ mk_tool ~server:"leg" ~name:"lt" () ] ];
  attempt5l2.prompts_q := [ Ok [] ];
  attempt5l2.skills_q := [ Ok [] ];
  Mcp_remote.script "leg" [ Mcp_remote.Connect_ok attempt5l; Mcp_remote.Connect_ok attempt5l2 ];
  let reg5l =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store5
      {
        timeout = None;
        servers = [ ("leg", remote_cfg "https://leg.example/mcp") ];
      }
  in
  out
    ("connect leg: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg5l (Option.get (Mcp_wiring.find reg5l "leg"))));
  show_registry reg5l;
  (* second registry same key: remembered legacy, skips probe *)
  let attempt5l3 = empty_remote_attempt () in
  attempt5l3.tools_q := [ Ok [ mk_tool ~server:"leg2" ~name:"lt" () ] ];
  attempt5l3.prompts_q := [ Ok [] ];
  attempt5l3.skills_q := [ Ok [] ];
  Mcp_remote.script "leg2" [ Mcp_remote.Connect_ok attempt5l3 ];
  let reg5l2 =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store5
      {
        timeout = None;
        servers = [ ("leg2", remote_cfg "https://leg.example/mcp") ];
      }
  in
  out
    ("connect leg2 remembered: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg5l2 (Option.get (Mcp_wiring.find reg5l2 "leg2"))));
  show_registry reg5l2;

  step "S5 pooled refused probe";
  Mcp_remote.script "ref"
    [
      Mcp_remote.Connect_err
        {
          error = Mcp_remote.Transport "handshake refused";
          refusal = Some Mcp.Refusal_answered;
        };
    ];
  let attempt5r = empty_remote_attempt () in
  attempt5r.tools_q := [ Ok [ mk_tool ~server:"ref" ~name:"rt" () ] ];
  attempt5r.prompts_q := [ Ok [] ];
  attempt5r.skills_q := [ Ok [] ];
  Mcp_remote.script "ref"
    [
      Mcp_remote.Connect_err
        {
          error = Mcp_remote.Transport "handshake refused";
          refusal = Some Mcp.Refusal_answered;
        };
      Mcp_remote.Connect_ok attempt5r;
    ];
  let reg5r =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store5
      {
        timeout = None;
        servers = [ ("ref", remote_cfg "https://ref.example/mcp") ];
      }
  in
  out
    ("connect ref: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg5r (Option.get (Mcp_wiring.find reg5r "ref"))));
  show_registry reg5r;

  step "S5 pooled open failures";
  Mcp_remote.script "pfail"
    [
      Mcp_remote.Connect_err
        { error = Mcp_remote.Transport "dial boom"; refusal = None };
    ];
  let reg5f =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store5
      {
        timeout = None;
        servers = [ ("pfail", remote_cfg "https://pfail.example/mcp") ];
      }
  in
  out
    ("connect pfail: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg5f (Option.get (Mcp_wiring.find reg5f "pfail"))));
  show_registry reg5f;
  let attempt5tf = empty_remote_attempt () in
  attempt5tf.tools_q := [ Error (Mcp_remote.Rpc "pooled list broke") ];
  Mcp_remote.script "ptf" [ Mcp_remote.Connect_ok attempt5tf ];
  let reg5tf =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store5
      {
        timeout = None;
        servers = [ ("ptf", remote_cfg "https://ptf.example/mcp") ];
      }
  in
  out
    ("connect ptf: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg5tf (Option.get (Mcp_wiring.find reg5tf "ptf"))));
  show_registry reg5tf;

  step "S5 pooled local opt-in";
  let attempt5loc = empty_attempt () in
  attempt5loc.tools_q := [ Ok [ mk_tool ~server:"la" ~name:"lt" () ] ];
  attempt5loc.prompts_q := [ Ok [] ];
  attempt5loc.skills_q := [ Ok [] ];
  Mcp.script "la" [ Mcp.Connect_ok attempt5loc ];
  let local_pool_config name =
    {
      Mcp.timeout = None;
      servers =
        [ (name, local_cfg ~pool:true ~cwd:"sub" [ "shared-bin" ]) ];
    }
  in
  let reg5la =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store5
      (local_pool_config "la")
  in
  let reg5lb =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store5
      (local_pool_config "lb")
  in
  out
    ("connect la: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg5la (Option.get (Mcp_wiring.find reg5la "la"))));
  show_registry reg5la;
  out
    ("connect lb join: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg5lb (Option.get (Mcp_wiring.find reg5lb "lb"))));
  show_registry reg5lb;
  Mcp_wiring.close_all reg5la;
  Mcp_wiring.close_all reg5lb;
  show_registry reg5la;
  show_registry reg5lb;

  step "S5 pool key credential split";
  let int_pa = Mcp_wiring.integration_id ~name:"pa" ~url:"https://split.example/mcp" in
  let _ =
    Credential.create store5 ~id:"pa-c1" ~integration_id:int_pa
      (Credential.Key { key = "k"; metadata = None })
  in
  drain_log ();
  let attempt5s1 = empty_remote_attempt () in
  attempt5s1.tools_q := [ Ok [ mk_tool ~server:"pa" ~name:"t" () ] ];
  attempt5s1.prompts_q := [ Ok [] ];
  attempt5s1.skills_q := [ Ok [] ];
  Mcp_remote.script "pa" [ Mcp_remote.Connect_ok attempt5s1 ];
  let attempt5s2 = empty_remote_attempt () in
  attempt5s2.tools_q := [ Ok [ mk_tool ~server:"pb2" ~name:"t" () ] ];
  attempt5s2.prompts_q := [ Ok [] ];
  attempt5s2.skills_q := [ Ok [] ];
  Mcp_remote.script "pb2" [ Mcp_remote.Connect_ok attempt5s2 ];
  let reg5s1 =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store5
      {
        timeout = None;
        servers = [ ("pa", remote_cfg "https://split.example/mcp") ];
      }
  in
  let reg5s2 =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store5
      {
        timeout = None;
        servers = [ ("pb2", remote_cfg "https://split.example/mcp") ];
      }
  in
  out
    ("connect pa: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg5s1 (Option.get (Mcp_wiring.find reg5s1 "pa"))));
  show_registry reg5s1;
  out
    ("connect pb2 (own slot): "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg5s2 (Option.get (Mcp_wiring.find reg5s2 "pb2"))));
  show_registry reg5s2;
  out "S5 done";

  (* ---------- S6 saved listings ---------- *)
  step "S6 saved listing roundtrip";
  let store6 = Credential.create_store () in
  let db6 = Sqlite_store.make "/tmp/mw-test.db" in
  let kv_str db =
    String.concat " | "
      (List.map
         (fun (key, row) ->
           Printf.sprintf "%s @%d = %s" key row.Kv.time_updated
             (json_str row.value))
         (Kv.entries db))
  in
  let attempt6 = empty_attempt () in
  attempt6.instructions_text <- Some "Saved instructions.";
  attempt6.tools_q :=
    [ Ok [ mk_tool ~server:"sv" ~name:"st" ~description:"saved tool" () ] ];
  attempt6.prompts_q := [ Ok [] ];
  attempt6.skills_q := [ Ok [ mk_skill ~uri:"skill://sv/one" ~name:"svone" () ] ];
  Mcp.script "sv" [ Mcp.Connect_ok attempt6 ];
  let reg6 =
    Mcp_wiring.create ~directory:"/work" ~credentials:store6 ~kv_db:db6
      ~workspace_id:"ws-1"
      { timeout = None; servers = [ ("sv", local_cfg ~pool:false [ "sv-bin" ]) ] }
  in
  out
    ("connect sv: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg6 (Option.get (Mcp_wiring.find reg6 "sv"))));
  show_registry reg6;
  out ("kv after save: " ^ kv_str db6);
  drain_log ();
  (* fresh registry: connect fails, retained seeds from saved *)
  Mcp.script "sv"
    [ Mcp.Connect_err { message = "gone-ish"; refusal = None } ];
  let reg6b =
    Mcp_wiring.create ~directory:"/work" ~credentials:store6 ~kv_db:db6
      ~workspace_id:"ws-1"
      { timeout = None; servers = [ ("sv", local_cfg ~pool:false [ "sv-bin" ]) ] }
  in
  out
    ("connect sv failing: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg6b (Option.get (Mcp_wiring.find reg6b "sv"))));
  show_registry reg6b;
  out ("kv after fail: " ^ kv_str db6);

  step "S6 gone refusal removes saved";
  Mcp.script "sv"
    [
      Mcp.Connect_err
        { message = "not there"; refusal = Some Mcp.Refusal_missing };
    ];
  let reg6c =
    Mcp_wiring.create ~directory:"/work" ~credentials:store6 ~kv_db:db6
      ~workspace_id:"ws-1"
      { timeout = None; servers = [ ("sv", local_cfg ~pool:false [ "sv-bin" ]) ] }
  in
  out
    ("connect sv missing: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg6c (Option.get (Mcp_wiring.find reg6c "sv"))));
  show_registry reg6c;
  out ("kv after gone: " ^ kv_str db6);

  step "S6 saved decode misses";
  let db6b = Sqlite_store.make "/tmp/mw-test2.db" in
  let key6 =
    Mcp_resilience.saved_key ~workspace_id:"ws-1" ~cwd:"/work"
      (local_cfg [ "sv-bin" ])
  in
  Kv.seed db6b key6
    (Json.Object
       [
         ("updated", Json.Number "123");
         ( "tools",
           Json.Array
             [
               Json.Object
                 [
                   ("name", Json.String "bad");
                   ( "inputSchema",
                     Json.Object [ ("type", Json.String "string") ] );
                 ];
             ] );
       ])
    ~time_updated:1_700_000_000_000;
  Mcp.script "sv"
    [ Mcp.Connect_err { message = "down"; refusal = None } ];
  let reg6d =
    Mcp_wiring.create ~directory:"/work" ~credentials:store6 ~kv_db:db6b
      ~workspace_id:"ws-1"
      { timeout = None; servers = [ ("sv", local_cfg ~pool:false [ "sv-bin" ]) ] }
  in
  out
    ("connect sv bad saved: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg6d (Option.get (Mcp_wiring.find reg6d "sv"))));
  show_registry reg6d;

  step "S6 identity server keeps no listing";
  let db6c = Sqlite_store.make "/tmp/mw-test3.db" in
  let attempt6i = empty_remote_attempt () in
  attempt6i.tools_q := [ Ok [ mk_tool ~server:"idsv" ~name:"t" () ] ];
  attempt6i.prompts_q := [ Ok [] ];
  attempt6i.skills_q := [ Ok [] ];
  Mcp_remote.script "idsv" [ Mcp_remote.Connect_ok attempt6i ];
  let reg6e =
    Mcp_wiring.create ~directory:"/work" ~credentials:store6 ~kv_db:db6c
      ~identity_service:service4 ~identities
      {
        timeout = None;
        servers =
          [
            ( "idsv",
              remote_cfg ~identity:"corp" ~pool:false
                "https://idsv.example/mcp" );
          ];
      }
  in
  token_queue := [ Ok "tok" ];
  out
    ("connect idsv: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg6e (Option.get (Mcp_wiring.find reg6e "idsv"))));
  show_registry reg6e;
  out ("kv identity: " ^ kv_str db6c);

  step "S6 prune and maintenance once";
  let db6d = Sqlite_store.make "/tmp/mw-prune.db" in
  let now6 = Int64.to_int (Sqlite_store.now_ms ()) in
  Kv.seed db6d "mcp/tools/old"
    (Json.Object [ ("updated", Json.Number "100") ])
    ~time_updated:(now6 - Mcp_resilience.saved_ttl_ms - 1);
  Kv.seed db6d "mcp/tools/noupdated"
    (Json.Object [ ("tools", Json.Array []) ])
    ~time_updated:now6;
  Kv.seed db6d "mcp/tools/fresh"
    (Json.Object [ ("updated", Json.Number (string_of_int now6)) ])
    ~time_updated:now6;
  Kv.seed db6d "other/key" (Json.String "keep") ~time_updated:0;
  out ("kv before prune: " ^ kv_str db6d);
  let _reg6f =
    Mcp_wiring.create ~directory:"/work" ~credentials:store6 ~kv_db:db6d
      Mcp.empty_config
  in
  drain_log ();
  out ("kv after maintenance: " ^ kv_str db6d);
  Kv.seed db6d "mcp/tools/old2"
    (Json.Object [ ("updated", Json.Number "100") ])
    ~time_updated:(now6 - Mcp_resilience.saved_ttl_ms - 1);
  let _reg6g =
    Mcp_wiring.create ~directory:"/work" ~credentials:store6 ~kv_db:db6d
      Mcp.empty_config
  in
  drain_log ();
  out ("kv after second create (no prune): " ^ kv_str db6d);
  out "S6 done";

  (* ---------- S7 retry / revive / reauthenticate ---------- *)
  step "S7 cold retry and revive";
  Sqlite_store.set_clock 1_700_100_000_000;
  let store7 = Credential.create_store () in
  Mcp.script "cold"
    [
      Mcp.Connect_err { message = "cold down"; refusal = None };
      Mcp.Connect_err { message = "cold down 2"; refusal = None };
    ];
  let attempt7 = empty_attempt () in
  attempt7.tools_q := [ Ok [ mk_tool ~server:"cold" ~name:"ct" () ] ];
  attempt7.prompts_q := [ Ok [] ];
  attempt7.skills_q := [ Ok [] ];
  Mcp.script "cold"
    [
      Mcp.Connect_err { message = "cold down"; refusal = None };
      Mcp.Connect_err { message = "cold down 2"; refusal = None };
      Mcp.Connect_ok attempt7;
    ];
  let reg7 =
    Mcp_wiring.create ~directory:"/work" ~credentials:store7
      { timeout = None; servers = [ ("cold", local_cfg ~pool:false [ "cold" ]) ] }
  in
  let cold7 = Option.get (Mcp_wiring.find reg7 "cold") in
  out ("connect cold: " ^ result_str (fun () -> "()") (Mcp_wiring.connect reg7 cold7));
  show_registry reg7;
  Mcp_wiring.ensure_ready reg7 cold7;
  out "ensure_ready before due";
  show_registry reg7;
  Sqlite_store.advance 2000;
  Mcp_wiring.ensure_ready reg7 cold7;
  out "ensure_ready at due";
  show_registry reg7;
  Sqlite_store.advance 8000;
  Mcp_wiring.ensure_ready reg7 cold7;
  out "ensure_ready second due (revives)";
  show_registry reg7;

  step "S7 retained backoff sequence";
  Sqlite_store.set_clock 1_700_200_000_000;
  let attempt7b = empty_attempt () in
  attempt7b.tools_q := [ Ok [ mk_tool ~server:"warm" ~name:"wt" () ] ];
  attempt7b.prompts_q := [ Ok [] ];
  attempt7b.skills_q := [ Ok [] ];
  Mcp.script "warm"
    [
      Mcp.Connect_ok attempt7b;
      Mcp.Connect_err { message = "drop 1"; refusal = None };
      Mcp.Connect_err { message = "drop 2"; refusal = None };
      Mcp.Connect_err { message = "drop 3"; refusal = None };
      Mcp.Connect_err { message = "drop 4"; refusal = None };
      Mcp.Connect_err { message = "drop 5"; refusal = None };
    ];
  let reg7b =
    Mcp_wiring.create ~directory:"/work" ~credentials:store7
      { timeout = None; servers = [ ("warm", local_cfg ~pool:false [ "warm" ]) ] }
  in
  let warm7 = Option.get (Mcp_wiring.find reg7b "warm") in
  out ("connect warm: " ^ result_str (fun () -> "()") (Mcp_wiring.connect reg7b warm7));
  show_registry reg7b;
  List.iter
    (fun advance ->
      out
        ("reconnect warm: "
        ^ result_str (fun () -> "()") (Mcp_wiring.connect reg7b warm7));
      show_registry reg7b;
      Sqlite_store.advance advance)
    [ 1000; 2000; 4000; 8000; 10000 ];
  out
    ("reconnect warm capped: "
    ^ result_str (fun () -> "()") (Mcp_wiring.connect reg7b warm7));
  show_registry reg7b;

  step "S7 cold retries exhaust";
  Sqlite_store.set_clock 1_700_300_000_000;
  Mcp.script "exhaust"
    (List.init 8 (fun i ->
         Mcp.Connect_err
           { message = "down " ^ string_of_int i; refusal = None }));
  let reg7c =
    Mcp_wiring.create ~directory:"/work" ~credentials:store7
      {
        timeout = None;
        servers = [ ("exhaust", local_cfg ~pool:false [ "ex" ]) ];
      }
  in
  let ex7 = Option.get (Mcp_wiring.find reg7c "exhaust") in
  for i = 1 to 8 do
    out
      (Printf.sprintf "connect exhaust %d: %s" i
         (result_str (fun () -> "()") (Mcp_wiring.connect reg7c ex7)));
    out ("retry: " ^ retry_str ex7.retry);
    drain_log ()
  done;

  step "S7 await_startup";
  Sqlite_store.set_clock 1_700_400_000_000;
  Mcp.script "boot"
    [ Mcp.Connect_err { message = "boot down"; refusal = None } ];
  let attempt7d = empty_attempt () in
  attempt7d.tools_q := [ Ok [ mk_tool ~server:"boot" ~name:"bt" () ] ];
  attempt7d.prompts_q := [ Ok [] ];
  attempt7d.skills_q := [ Ok [] ];
  Mcp.script "boot"
    [
      Mcp.Connect_err { message = "boot down"; refusal = None };
      Mcp.Connect_ok attempt7d;
    ];
  let reg7d =
    Mcp_wiring.create ~directory:"/work" ~credentials:store7
      { timeout = None; servers = [ ("boot", local_cfg ~pool:false [ "boot" ]) ] }
  in
  let boot7 = Option.get (Mcp_wiring.find reg7d "boot") in
  out ("connect boot: " ^ result_str (fun () -> "()") (Mcp_wiring.connect reg7d boot7));
  show_registry reg7d;
  Mcp_wiring.await_startup reg7d;
  Thread.delay 0.3;
  out "await_startup before due";
  show_registry reg7d;
  Sqlite_store.advance 2000;
  Mcp_wiring.await_startup reg7d;
  Thread.delay 0.3;
  out "await_startup at due";
  show_registry reg7d;
  out
    ("all_tools after boot: "
    ^ String.concat "; "
        (List.map (fun (t : Mcp.tool) -> t.name) (Mcp_wiring.all_tools reg7d)));
  drain_log ();

  step "S7 reauthenticate and switch";
  Sqlite_store.set_clock 1_700_500_000_000;
  let store7e = Credential.create_store () in
  let int_ra = Mcp_wiring.integration_id ~name:"ra" ~url:"https://ra.example/mcp" in
  Mcp_remote.script "ra"
    [
      Mcp_remote.Connect_err
        {
          error =
            Mcp_remote.Needs_auth
              {
                server = "ra";
                message = "sign in";
                challenge = { resource_metadata_url = None; scope = None };
              };
          refusal = None;
        };
    ];
  let attempt7e = empty_remote_attempt () in
  attempt7e.tools_q := [ Ok [ mk_tool ~server:"ra" ~name:"rt" () ] ];
  attempt7e.prompts_q := [ Ok [] ];
  attempt7e.skills_q := [ Ok [] ];
  Mcp_remote.script "ra"
    [
      Mcp_remote.Connect_err
        {
          error =
            Mcp_remote.Needs_auth
              {
                server = "ra";
                message = "sign in";
                challenge = { resource_metadata_url = None; scope = None };
              };
          refusal = None;
        };
      Mcp_remote.Connect_ok attempt7e;
    ];
  let reg7e =
    Mcp_wiring.create ~directory:"/work" ~credentials:store7e
      {
        timeout = None;
        servers = [ ("ra", remote_cfg ~pool:false "https://ra.example/mcp") ];
      }
  in
  let ra7 = Option.get (Mcp_wiring.find reg7e "ra") in
  out ("connect ra: " ^ result_str (fun () -> "()") (Mcp_wiring.connect reg7e ra7));
  show_registry reg7e;
  Mcp_wiring.reauthenticate reg7e "ra";
  out "reauthenticate no credential change";
  show_registry reg7e;
  Mcp_wiring.reauthenticate reg7e "ghost";
  out "reauthenticate ghost";
  drain_log ();
  let _ =
    Credential.create store7e ~id:"ra-c1" ~integration_id:int_ra
      (Credential.Key { key = "k"; metadata = None })
  in
  Thread.delay 0.3;
  out "credential created (watcher switch)";
  show_registry reg7e;
  Mcp_wiring.reauthenticate reg7e "ra";
  out "reauthenticate after switch (connected, no-op)";
  show_registry reg7e;
  Mcp_wiring.credential_switched reg7e int_ra;
  out "credential_switched direct";
  show_registry reg7e;
  Mcp_wiring.credential_switched reg7e "mcp_other";
  out "credential_switched other integration";
  show_registry reg7e;

  step "S7 connect_all and connect_one";
  Mcp.script "one-ok"
    [
      Mcp.Connect_ok
        (let attempt = empty_attempt () in
         attempt.tools_q := [ Ok [] ];
         attempt.prompts_q := [ Ok [] ];
         attempt.skills_q := [ Ok [] ];
         attempt);
    ];
  Mcp.script "one-bad"
    [ Mcp.Connect_err { message = "bad"; refusal = None } ];
  let reg7f =
    Mcp_wiring.create ~directory:"/work" ~credentials:store7
      {
        timeout = None;
        servers =
          [
            ("one-ok", local_cfg ~pool:false [ "ok" ]);
            ("one-bad", local_cfg ~pool:false [ "bad" ]);
            ("one-off", local_cfg ~disabled:true [ "off" ]);
          ];
      }
  in
  out
    ("connect_all: "
    ^ String.concat "; "
        (List.map
           (fun (s : Mcp.server_status) -> s.name ^ "=" ^ status_str s.status)
           (Mcp_wiring.connect_all reg7f)));
  show_registry reg7f;
  out
    ("connect_one ghost: "
    ^ result_str (fun () -> "()") (Mcp_wiring.connect_one reg7f "ghost"));
  out
    ("connect_one one-off: "
    ^ result_str (fun () -> "()") (Mcp_wiring.connect_one reg7f "one-off"));
  show_registry reg7f;
  out "S7 done";

  (* ---------- S8 elicitation ---------- *)
  step "S8 injected elicitation";
  let store8 = Credential.create_store () in
  let ask_log = ref [] in
  let ask8 (request : Mcp.form_request) : Mcp.form_state =
    ask_log :=
      !ask_log
      @ [
          Printf.sprintf "ask id=%s session=%s title=%s meta=%s fields=%s"
            (opt_str request.id) request.session_id request.title
            (json_str request.metadata)
            (String.concat ","
               (List.map
                  (fun (f : Auth_login.form_field) -> f.key)
                  request.fields));
        ];
    (match (request.id, Json.find "elicitationID" request.metadata) with
     | Some _, Some (Json.String elicitation_id) -> (
         match Mcp.last_client "el" with
         | Some client ->
             Mcp.complete_elicitation client ~server:"el"
               ~elicitation_id;
             Mcp.complete_elicitation client ~server:"el"
               ~elicitation_id:"unknown-id"
         | None -> ())
     | _ -> ());
    Mcp.Answered [ ("answer", Json.String "yes") ]
  in
  let attempt8 = empty_attempt () in
  attempt8.tools_q := [ Ok [ mk_tool ~server:"el" ~name:"ask_tool" () ] ];
  attempt8.prompts_q := [ Ok [] ];
  attempt8.skills_q := [ Ok [] ];
  let elicit_request : Mcp.form_request =
    {
      id = Some "frm_url_1";
      session_id = "ses_8";
      title = "Approve?";
      metadata =
        Json.Object
          [
            ("elicitationID", Json.String "elic-1");
            ("server", Json.String "el");
          ];
      fields = [ Auth_login.field ~key:"answer" ~field_type:"string" () ];
    }
  in
  Hashtbl.replace attempt8.calls "ask_tool"
    (ref
       [
         Mcp.Call_elicit
           ( elicit_request,
             Mcp.Call_ok
               {
                 is_error = false;
                 content = [ Mcp.Text "elicited" ];
                 blocks = [];
                 structured = None;
                 meta = None;
               } );
         Mcp.Call_elicit
           ( { elicit_request with id = None; metadata = Json.Object [] },
             Mcp.Call_ok
               {
                 is_error = false;
                 content = [ Mcp.Text "elicited 2" ];
                 blocks = [];
                 structured = None;
                 meta = None;
               } );
       ]);
  Mcp.script "el" [ Mcp.Connect_ok attempt8 ];
  let reply_log = ref [] in
  let reg8 =
    Mcp_wiring.create ~directory:"/work" ~credentials:store8
      ~elicitation_ask:ask8
      ~elicitation_reply:(fun form_id -> reply_log := !reply_log @ [ form_id ])
      {
        timeout = None;
        servers = [ ("el", local_cfg ~pool:false [ "el-bin" ]) ];
      }
  in
  out
    ("connect el: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg8 (Option.get (Mcp_wiring.find reg8 "el"))));
  show_registry reg8;
  (match Mcp.last_client "el" with
   | Some client ->
       out ("new_form_id 1: " ^ opt_str (Mcp.new_form_id client));
       out ("new_form_id 2: " ^ opt_str (Mcp.new_form_id client))
   | None -> out "no client");
  let ctx8 = Tool_loop.make_context ~session_id:"ses_8" () in
  out
    ("exec ask_tool: "
    ^ (match
         Mcp_wiring.execute reg8 ctx8
           (Tool_loop.call ~id:"e1" ~name:"el_ask_tool" (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  List.iter (fun line -> out ("  " ^ line)) !ask_log;
  ask_log := [];
  out ("replies: " ^ String.concat "," !reply_log);
  drain_log ();
  out
    ("exec ask_tool no meta: "
    ^ (match
         Mcp_wiring.execute reg8 ctx8
           (Tool_loop.call ~id:"e2" ~name:"el_ask_tool" (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  List.iter (fun line -> out ("  " ^ line)) !ask_log;
  ask_log := [];
  drain_log ();

  step "S8 form-state elicitation";
  let state8 = Session_deep.make_state () in
  Session_deep.script_auto state8
    [
      `Answered [ ("choice", Json.String "a") ];
      `Cancelled;
      `Answered [];
    ];
  let attempt8b = empty_attempt () in
  attempt8b.tools_q := [ Ok [ mk_tool ~server:"elf" ~name:"ask_tool" () ] ];
  attempt8b.prompts_q := [ Ok [] ];
  attempt8b.skills_q := [ Ok [] ];
  let form_request8 (id : string option) : Mcp.form_request =
    {
      id;
      session_id = "ses_8";
      title = "Pick one";
      metadata = Json.Object [];
      fields =
        [
          Auth_login.field ~key:"choice" ~field_type:"string" ~required:true
            ~options:[ ("a", "A"); ("b", "B") ] ();
        ];
    }
  in
  Hashtbl.replace attempt8b.calls "ask_tool"
    (ref
       [
         Mcp.Call_elicit
           ( form_request8 (Some "frm_a"),
             Mcp.Call_ok
               {
                 is_error = false;
                 content = [ Mcp.Text "form ok" ];
                 blocks = [];
                 structured = None;
                 meta = None;
               } );
         Mcp.Call_elicit
           ( form_request8 (Some "frm_b"),
             Mcp.Call_ok
               {
                 is_error = false;
                 content = [ Mcp.Text "form cancelled" ];
                 blocks = [];
                 structured = None;
                 meta = None;
               } );
         Mcp.Call_elicit
           ( form_request8 (Some "frm_a"),
             Mcp.Call_ok
               {
                 is_error = false;
                 content = [ Mcp.Text "form duplicate" ];
                 blocks = [];
                 structured = None;
                 meta = None;
               } );
       ]);
  Mcp.script "elf" [ Mcp.Connect_ok attempt8b ];
  let reg8b =
    Mcp_wiring.create ~directory:"/work" ~credentials:store8
      ~form_state:state8
      {
        timeout = None;
        servers = [ ("elf", local_cfg ~pool:false [ "elf-bin" ]) ];
      }
  in
  out
    ("connect elf: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg8b (Option.get (Mcp_wiring.find reg8b "elf"))));
  show_registry reg8b;
  let exec8b () =
    match
      Mcp_wiring.execute reg8b ctx8
        (Tool_loop.call ~id:"ef" ~name:"elf_ask_tool" (Message.Object []))
    with
    | Some settled -> settled_str settled
    | None -> "none"
  in
  out ("exec form answered: " ^ exec8b ());
  drain_log ();
  out ("exec form cancelled: " ^ exec8b ());
  drain_log ();
  out ("exec form duplicate id: " ^ exec8b ());
  drain_log ();

  step "S8 elicitation reply via form state";
  let state8c = Session_deep.make_state () in
  let _ =
    Session_deep.form_create state8c ~id:(Some "frm_url_9") ~session_id:"ses_8"
      ~title:"URL form" ~metadata:None ~fields:[]
  in
  drain_log ();
  let ask8c (request : Mcp.form_request) : Mcp.form_state =
    (match Mcp.last_client "elr" with
     | Some client ->
         Mcp.complete_elicitation client ~server:"elr" ~elicitation_id:"elic-9"
     | None -> ());
    ignore request;
    Mcp.Answered []
  in
  let attempt8c = empty_attempt () in
  attempt8c.tools_q := [ Ok [ mk_tool ~server:"elr" ~name:"ask_tool" () ] ];
  attempt8c.prompts_q := [ Ok [] ];
  attempt8c.skills_q := [ Ok [] ];
  Hashtbl.replace attempt8c.calls "ask_tool"
    (ref
       [
         Mcp.Call_elicit
           ( {
               id = Some "frm_url_9";
               session_id = "ses_8";
               title = "URL";
               metadata =
                 Json.Object
                   [
                     ("elicitationID", Json.String "elic-9");
                     ("server", Json.String "elr");
                   ];
               fields = [];
             },
             Mcp.Call_ok
               {
                 is_error = false;
                 content = [ Mcp.Text "url done" ];
                 blocks = [];
                 structured = None;
                 meta = None;
               } );
       ]);
  Mcp.script "elr" [ Mcp.Connect_ok attempt8c ];
  let reg8c =
    Mcp_wiring.create ~directory:"/work" ~credentials:store8
      ~elicitation_ask:ask8c ~form_state:state8c
      {
        timeout = None;
        servers = [ ("elr", local_cfg ~pool:false [ "elr-bin" ]) ];
      }
  in
  out
    ("connect elr: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg8c (Option.get (Mcp_wiring.find reg8c "elr"))));
  show_registry reg8c;
  out
    ("exec url elicitation: "
    ^ (match
         Mcp_wiring.execute reg8c ctx8
           (Tool_loop.call ~id:"eu" ~name:"elr_ask_tool" (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  drain_log ();
  out
    ("form frm_url_9 state: "
    ^ (match Session_deep.form_get state8c "frm_url_9" with
       | Some entry -> json_str entry.state
       | None -> "-"));

  step "S8 pooled elicitation race";
  let store8d = Credential.create_store () in
  let state8d = Session_deep.make_state () in
  let _ =
    Session_deep.form_create state8d ~id:(Some "frm_mcp_race_1_1")
      ~session_id:"ses_8" ~title:"loser form" ~metadata:None ~fields:[]
  in
  drain_log ();
  let race_ask_a (request : Mcp.form_request) : Mcp.form_state =
    Mwlog.add
      (Printf.sprintf "race ask A id=%s title=%s" (opt_str request.id)
         request.title);
    Mcp.Answered [ ("winner", Json.String "a") ]
  in
  let race_ask_b (request : Mcp.form_request) : Mcp.form_state =
    Mwlog.add
      (Printf.sprintf "race ask B id=%s title=%s" (opt_str request.id)
         request.title);
    Thread.delay 0.5;
    Mcp.Not_answered
  in
  let attempt8d = empty_remote_attempt () in
  attempt8d.tools_q := [ Ok [ mk_tool ~server:"ra" ~name:"race_tool" () ] ];
  attempt8d.prompts_q := [ Ok [] ];
  attempt8d.skills_q := [ Ok [] ];
  Hashtbl.replace attempt8d.calls "race_tool"
    (ref
       [
         Mcp_remote.Call_elicit
           ( {
               id = Some "orig";
               session_id = "ses_8";
               title = "Race?";
               metadata = Json.Object [];
               fields = [];
             },
             Mcp_remote.Call_ok
               {
                 is_error = false;
                 content = [ Mcp.Text "race done" ];
                 blocks = [];
                 structured = None;
                 meta = None;
               } );
       ]);
  Mcp_remote.script "ra" [ Mcp_remote.Connect_ok attempt8d ];
  let reg8da =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store8d
      ~elicitation_ask:race_ask_a
      {
        timeout = None;
        servers = [ ("ra", remote_cfg "https://race.example/mcp") ];
      }
  in
  let reg8db =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store8d
      ~elicitation_ask:race_ask_b ~form_state:state8d
      {
        timeout = None;
        servers = [ ("rb", remote_cfg "https://race.example/mcp") ];
      }
  in
  out
    ("connect ra: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg8da (Option.get (Mcp_wiring.find reg8da "ra"))));
  show_registry reg8da;
  out
    ("connect rb join: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg8db (Option.get (Mcp_wiring.find reg8db "rb"))));
  show_registry reg8db;
  let ctx8d = Tool_loop.make_context ~session_id:"ses_8" () in
  out
    ("exec race_tool: "
    ^ (match
         Mcp_wiring.execute reg8da ctx8d
           (Tool_loop.call ~id:"er" ~name:"ra_race_tool" (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  Thread.delay 0.7;
  drain_log ();
  out
    ("loser form state: "
    ^ (match Session_deep.form_get state8d "frm_mcp_race_1_1" with
       | Some entry -> json_str entry.state
       | None -> "-"));
  show_registry reg8da;
  show_registry reg8db;
  out "S8 done";

  (* ---------- S9 auth flows ---------- *)
  step "S9 auth choices and plans";
  let store9 = Credential.create_store () in
  let reg9 =
    Mcp_wiring.create ~directory:"/work" ~credentials:store9 ~identities
      {
        timeout = None;
        servers =
          [
            ("zeta", remote_cfg "https://z.example/mcp");
            ("alpha", remote_cfg "https://a.example/mcp");
            ("local1", local_cfg [ "l" ]);
            ("idp", remote_cfg ~identity:"corp" "https://i.example/mcp");
            ("off", remote_cfg ~oauth:Mcp.Oauth_disabled "https://o.example/mcp");
          ];
      }
  in
  let int_z = Mcp_wiring.integration_id ~name:"zeta" ~url:"https://z.example/mcp" in
  let _ =
    Credential.create store9 ~id:"z1" ~label:"zlabel" ~integration_id:int_z
      (Credential.Key { key = "k"; metadata = None })
  in
  drain_log ();
  let choices_str choices =
    String.concat "; "
      (List.map
         (fun (c : Mcp_remote.auth_choice) ->
           Printf.sprintf "%s int=%s connected=%b hint=%s" c.label
             c.integration_id c.connected (opt_str c.hint))
         choices)
  in
  out ("auth_choices: " ^ choices_str (Mcp_wiring.auth_choices reg9));
  let plan_str plan =
    Printf.sprintf "server=%s int=%s method=%s warning=%s confirm=%s previous=[%s]"
      plan.Mcp_wiring.server.name plan.integration_id plan.method_id
      (opt_str plan.warning) (opt_str plan.confirm)
      (String.concat "," (List.map (fun (e : Credential.entry) -> e.id) plan.previous))
  in
  out
    ("plan zeta: "
    ^ result_str plan_str (Mcp_wiring.plan_auth reg9 "zeta"));
  out
    ("plan zeta noninteractive: "
    ^ result_str plan_str (Mcp_wiring.plan_auth ~interactive:false reg9 "zeta"));
  out
    ("plan alpha no creds: "
    ^ result_str plan_str (Mcp_wiring.plan_auth reg9 "alpha"));
  out
    ("plan local1: "
    ^ result_str plan_str (Mcp_wiring.plan_auth reg9 "local1"));
  out ("plan idp: " ^ result_str plan_str (Mcp_wiring.plan_auth reg9 "idp"));
  out ("plan off: " ^ result_str plan_str (Mcp_wiring.plan_auth reg9 "off"));
  out ("plan ghost: " ^ result_str plan_str (Mcp_wiring.plan_auth reg9 "ghost"));
  let zeta9 = Option.get (Mcp_wiring.find reg9 "zeta") in
  zeta9.status <- Mcp.Needs_auth "expired";
  out
    ("plan zeta needs_auth: "
    ^ result_str plan_str (Mcp_wiring.plan_auth reg9 "zeta"));
  out ("auth_choices after needs_auth: " ^ choices_str (Mcp_wiring.auth_choices reg9));
  zeta9.status <- Mcp.Failed "boom";
  out ("auth_choices failed hint: " ^ choices_str (Mcp_wiring.auth_choices reg9));
  zeta9.status <- Mcp.Pending;

  step "S9 start_auth";
  let start_str = function
    | Mcp_wiring.Auth_no_servers text -> "no_servers: " ^ esc text
    | Mcp_wiring.Auth_pick choices -> "pick: " ^ choices_str choices
    | Mcp_wiring.Auth_plan plan -> "plan: " ^ plan_str plan
  in
  out
    ("start named: "
    ^ result_str start_str (Mcp_wiring.start_auth reg9 (Some "alpha")));
  out
    ("start named ghost: "
    ^ result_str start_str (Mcp_wiring.start_auth reg9 (Some "ghost")));
  out
    ("start unnamed: "
    ^ result_str start_str (Mcp_wiring.start_auth reg9 None));
  out
    ("start unnamed noninteractive: "
    ^ result_str start_str (Mcp_wiring.start_auth ~interactive:false reg9 None));
  let reg9empty =
    Mcp_wiring.create ~directory:"/work" ~credentials:store9
      { timeout = None; servers = [ ("l", local_cfg [ "l" ]) ] }
  in
  out
    ("start no oauth servers: "
    ^ result_str start_str (Mcp_wiring.start_auth reg9empty None));

  step "S9 complete_auth and logout";
  let plan_z = Result.get_ok (Mcp_wiring.plan_auth reg9 "zeta") in
  out
    ("complete authorize error: "
    ^ result_str cred_entry_str
        (Mcp_wiring.complete_auth reg9 plan_z
           ~authorize:(fun _plan -> Error "user cancelled")));
  out ("creds zeta after failed complete: " ^ creds_str store9 int_z);
  drain_log ();
  let plan_z2 = Result.get_ok (Mcp_wiring.plan_auth reg9 "zeta") in
  out
    ("complete ok: "
    ^ result_str cred_entry_str
        (Mcp_wiring.complete_auth reg9 plan_z2
           ~authorize:(fun plan ->
             Mwlog.add
               (Printf.sprintf "authorize plan method=%s int=%s" plan.method_id
                  plan.integration_id);
             Ok
               (Credential.OAuth
                  {
                    method_id = plan.method_id;
                    refresh = "rt-new";
                    access = "at-new";
                    expires = 0;
                    metadata = None;
                  }))));
  drain_log ();
  out ("creds zeta after complete: " ^ creds_str store9 int_z);
  show_registry reg9;
  let plan_a = Result.get_ok (Mcp_wiring.plan_auth reg9 "alpha") in
  out
    ("complete alpha first: "
    ^ result_str cred_entry_str
        (Mcp_wiring.complete_auth reg9 plan_a
           ~authorize:(fun _plan ->
             Ok (Credential.Key { key = "ak"; metadata = None }))));
  drain_log ();
  out
    ("creds alpha: "
    ^ creds_str store9
        (Mcp_wiring.integration_id ~name:"alpha" ~url:"https://a.example/mcp"));
  out ("logout ghost: " ^ result_str (fun s -> s) (Mcp_wiring.logout reg9 "ghost"));
  out ("logout local1: " ^ result_str (fun s -> s) (Mcp_wiring.logout reg9 "local1"));
  out ("logout idp no rows: " ^ result_str (fun s -> s) (Mcp_wiring.logout reg9 "idp"));
  out ("logout zeta: " ^ result_str (fun s -> s) (Mcp_wiring.logout reg9 "zeta"));
  drain_log ();
  out ("creds zeta after logout: " ^ creds_str store9 int_z);
  show_registry reg9;
  out ("logout zeta again: " ^ result_str (fun s -> s) (Mcp_wiring.logout reg9 "zeta"));
  out "S9 done";

  (* ---------- S10 prompts / resources / apps / skills / events ---------- *)
  step "S10 prompts and resources";
  let store10 = Credential.create_store () in
  let attempt10 = empty_attempt () in
  attempt10.tools_q := [ Ok [ mk_tool ~server:"svc" ~name:"t" () ] ];
  attempt10.prompts_q :=
    [
      Ok
        [
          mk_prompt ~server:"svc" ~name:"zeta-p" ();
          mk_prompt ~server:"svc" ~name:"alpha-p"
            ~arguments:
              [
                {
                  name = "topic";
                  title = None;
                  description = None;
                  required = Some true;
                };
                {
                  name = "tone";
                  title = None;
                  description = None;
                  required = Some false;
                };
              ]
            ();
        ];
      Error "relist broke";
      Ok [ mk_prompt ~server:"svc" ~name:"alpha-p" () ];
    ];
  attempt10.skills_q := [ Ok [] ];
  attempt10.prompt_get_q :=
    [
      Ok
        {
          description = Some "greeting";
          messages =
            [
              {
                role = "user";
                content =
                  Json.Object
                    [
                      ("type", Json.String "text");
                      ("text", Json.String "Hello cats");
                    ];
              };
              {
                role = "assistant";
                content =
                  Json.Object
                    [
                      ("type", Json.String "resource");
                      ( "resource",
                        Json.Object [ ("text", Json.String "resource text") ] );
                    ];
              };
              {
                role = "user";
                content =
                  Json.Object [ ("type", Json.String "image") ];
              };
            ];
          raw = Json.Object [];
        };
      Error "prompt broke";
    ];
  attempt10.resources_q :=
    [
      Ok
        [
          mk_resource ~server:"svc" ~name:"b-res" ~uri:"file:///b" ();
          mk_resource ~server:"svc" ~name:"a-res" ~uri:"file:///a" ();
        ];
    ];
  attempt10.templates_q := [ Error "no templates" ];
  attempt10.read_resource_q :=
    [
      Ok
        (Some
           {
             server = "svc";
             uri = "file:///a";
             contents =
               [
                 Mcp.Resource_text
                   {
                     uri = "file:///a";
                     text = "alpha body";
                     mime_type = Some "text/plain";
                     meta = None;
                   };
               ];
           });
      Ok None;
      Error "read broke";
    ];
  Mcp.script "svc" [ Mcp.Connect_ok attempt10 ];
  let reg10 =
    Mcp_wiring.create ~directory:"/work" ~credentials:store10
      { timeout = None; servers = [ ("svc", local_cfg ~pool:false [ "svc" ]) ] }
  in
  out
    ("connect svc: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg10 (Option.get (Mcp_wiring.find reg10 "svc"))));
  show_registry reg10;
  out
    ("prompts sorted: "
    ^ String.concat "; " (List.map prompt_str (Mcp_wiring.prompts reg10)));
  drain_log ();
  (match Mcp.last_client "svc" with
   | Some client -> Mcp.fire_prompts_changed client
   | None -> out "no client");
  drain_log ();
  out
    ("prompts after stale relist error: "
    ^ String.concat "; " (List.map prompt_str (Mcp_wiring.prompts reg10)));
  drain_log ();
  (match Mcp.last_client "svc" with
   | Some client -> Mcp.fire_prompts_changed client
   | None -> out "no client");
  drain_log ();
  out
    ("prompts after stale relist ok: "
    ^ String.concat "; " (List.map prompt_str (Mcp_wiring.prompts reg10)));
  drain_log ();
  let prompt_result_str (result : Mcp.prompt_result) =
    Printf.sprintf "desc=%s messages=[%s] raw=%s" (opt_str result.description)
      (String.concat "; "
         (List.map
            (fun (m : Mcp.prompt_message) ->
              m.role ^ ":" ^ json_str m.content)
            result.messages))
      (json_str result.raw)
  in
  out
    ("prompt svc alpha-p: "
    ^ result_str
        (function
          | Some result -> prompt_result_str result | None -> "none")
        (Mcp_wiring.prompt reg10 ~server:"svc" ~name:"alpha-p"
           ~args:[ ("topic", "cats") ]));
  drain_log ();
  out
    ("prompt svc error: "
    ^ result_str
        (function
          | Some result -> prompt_result_str result | None -> "none")
        (Mcp_wiring.prompt reg10 ~server:"svc" ~name:"alpha-p" ~args:[]));
  drain_log ();
  out
    ("prompt ghost: "
    ^ result_str
        (function
          | Some result -> prompt_result_str result | None -> "none")
        (Mcp_wiring.prompt reg10 ~server:"ghost" ~name:"x" ~args:[]));
  let reg10down =
    Mcp_wiring.create ~directory:"/work" ~credentials:store10
      { timeout = None; servers = [ ("svc", local_cfg ~pool:false [ "svc" ]) ] }
  in
  out
    ("prompt unconnected: "
    ^ result_str
        (function
          | Some result -> prompt_result_str result | None -> "none")
        (Mcp_wiring.prompt reg10down ~server:"svc" ~name:"alpha-p" ~args:[]));
  out
    ("resources svc: "
    ^ result_str
        (fun catalog -> json_str (Mcp_wiring.catalog_json catalog))
        (Mcp_wiring.resources reg10 ~server:"svc"));
  drain_log ();
  out
    ("resources ghost: "
    ^ result_str
        (fun catalog -> json_str (Mcp_wiring.catalog_json catalog))
        (Mcp_wiring.resources reg10 ~server:"ghost"));
  out
    ("resources unconnected: "
    ^ result_str
        (fun catalog -> json_str (Mcp_wiring.catalog_json catalog))
        (Mcp_wiring.resources reg10down ~server:"svc"));
  out
    ("resource_catalog: "
    ^ json_str (Mcp_wiring.catalog_json (Mcp_wiring.resource_catalog reg10)));
  drain_log ();
  out
    ("read_resource a: "
    ^ result_str
        (function
          | Some content -> resource_content_str content | None -> "none")
        (Mcp_wiring.read_resource reg10 ~server:"svc" ~uri:"file:///a"));
  drain_log ();
  out
    ("read_resource none: "
    ^ result_str
        (function
          | Some content -> resource_content_str content | None -> "none")
        (Mcp_wiring.read_resource reg10 ~server:"svc" ~uri:"file:///nope"));
  drain_log ();
  out
    ("read_resource error: "
    ^ result_str
        (function
          | Some content -> resource_content_str content | None -> "none")
        (Mcp_wiring.read_resource reg10 ~server:"svc" ~uri:"file:///x"));
  drain_log ();
  out
    ("read_resource ghost: "
    ^ result_str
        (function
          | Some content -> resource_content_str content | None -> "none")
        (Mcp_wiring.read_resource reg10 ~server:"ghost" ~uri:"file:///a"));

  step "S10 prompt commands";
  let entry10 =
    mk_prompt ~server:"svc" ~name:"alpha-p"
      ~arguments:
        [
          {
            name = "topic";
            title = None;
            description = None;
            required = Some true;
          };
          {
            name = "tone";
            title = None;
            description = None;
            required = Some false;
          };
        ]
      ()
  in
  out
    ("prompt cmd missing: "
    ^ result_str (fun s -> esc s)
        (Mcp_wiring.execute_prompt_command reg10 entry10 ""));
  attempt10.prompt_get_q :=
    [
      Ok
        {
          description = None;
          messages =
            [
              {
                role = "user";
                content =
                  Json.Object
                    [
                      ("type", Json.String "text");
                      ("text", Json.String "  First line  ");
                    ];
              };
              {
                role = "assistant";
                content =
                  Json.Object
                    [
                      ("type", Json.String "text");
                      ("text", Json.String "Second");
                    ];
              };
            ];
          raw = Json.Object [];
        };
      Error "get broke";
      Ok { description = None; messages = []; raw = Json.Object [] };
    ];
  out
    ("prompt cmd ok: "
    ^ result_str (fun s -> esc s)
        (Mcp_wiring.execute_prompt_command reg10 entry10 "cats \"very formal\" extra"));
  drain_log ();
  out
    ("prompt cmd prompt error: "
    ^ result_str (fun s -> esc s)
        (Mcp_wiring.execute_prompt_command reg10 entry10 "dogs"));
  drain_log ();
  out
    ("prompt cmd empty messages: "
    ^ result_str (fun s -> esc s)
        (Mcp_wiring.execute_prompt_command reg10 entry10 "dogs"));
  drain_log ();
  out
    ("prompt cmd ghost server: "
    ^ result_str (fun s -> esc s)
        (Mcp_wiring.execute_prompt_command reg10
           (mk_prompt ~server:"ghost" ~name:"g" ()) "x"));
  out
    ("prompt cmd unconnected: "
    ^ result_str (fun s -> esc s)
        (Mcp_wiring.execute_prompt_command reg10down entry10 "cats"));

  step "S10 apps";
  let attempt10b = empty_remote_attempt () in
  attempt10b.tools_q :=
    [
      Ok
        [
          mk_tool ~server:"app" ~name:"app_tool"
            ~meta:
              (Json.Object
                 [
                   ( "ui",
                     Json.Object
                       [
                         ("resourceUri", Json.String "ui://app/main");
                         ( "visibility",
                           Json.Array
                             [ Json.String "app"; Json.String "model" ] );
                       ] );
                 ])
            ();
          mk_tool ~server:"app" ~name:"model_tool" ();
        ];
    ];
  attempt10b.prompts_q := [ Ok [] ];
  attempt10b.skills_q := [ Ok [] ];
  Hashtbl.replace attempt10b.calls "app_tool"
    (ref
       [
         Mcp_remote.Call_ok
           {
             is_error = false;
             content = [ Mcp.Text "app result" ];
             blocks =
               [
                 Json.Object
                   [ ("type", Json.String "text"); ("text", Json.String "app result") ];
               ];
             structured = Some (Json.Object [ ("ok", Json.Bool true) ]);
             meta = Some (Json.Object [ ("m", Json.Number "1") ]);
           };
         Mcp_remote.Call_err (Mcp_remote.Rpc "app broke");
         Mcp_remote.Call_err (Mcp_remote.Session_expired { server = "app" });
         Mcp_remote.Call_err
           (Mcp_remote.Needs_auth
              {
                server = "app";
                message = "app auth";
                challenge = { resource_metadata_url = None; scope = None };
              });
       ]);
  attempt10b.read_resource_q :=
    [
      Ok
        (Some
           {
             server = "app";
             uri = "ui://app/main";
             contents =
               [
                 Mcp.Resource_text
                   {
                     uri = "ui://app/main";
                     text = "<html>app</html>";
                     mime_type = Some "text/html;profile=mcp-app";
                     meta = None;
                   };
               ];
           });
      Ok None;
    ];
  Mcp_remote.script "app" [ Mcp_remote.Connect_ok attempt10b ];
  let attempt10b2 = empty_remote_attempt () in
  attempt10b2.tools_q :=
    [ Ok [ mk_tool ~server:"app" ~name:"app_tool" () ] ];
  attempt10b2.prompts_q := [ Ok [] ];
  attempt10b2.skills_q := [ Ok [] ];
  Hashtbl.replace attempt10b2.calls "app_tool"
    (ref
       [
         Mcp_remote.Call_ok
           {
             is_error = false;
             content = [ Mcp.Text "recovered" ];
             blocks = [];
             structured = None;
             meta = None;
           };
       ]);
  Mcp_remote.script "app"
    [ Mcp_remote.Connect_ok attempt10b; Mcp_remote.Connect_ok attempt10b2 ];
  let reg10b =
    Mcp_wiring.create ~directory:"/work" ~credentials:store10
      {
        timeout = None;
        servers = [ ("app", remote_cfg ~pool:false "https://app.example/mcp") ];
      }
  in
  out
    ("connect app: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg10b (Option.get (Mcp_wiring.find reg10b "app"))));
  show_registry reg10b;
  let authorize_allow ~action ~resources ~save ~metadata =
    Mwlog.add
      (Printf.sprintf "app.authorize allow action=%s resources=%s save=%s meta=%s"
         action (String.concat "," resources) (String.concat "," save)
         (json_str metadata));
    `Allow
  in
  let authorize_decline ~action ~resources:_ ~save:_ ~metadata:_ =
    Mwlog.add ("app.authorize decline action=" ^ action);
    `Declined
  in
  let authorize_block ~action ~resources:_ ~save:_ ~metadata:_ =
    Mwlog.add ("app.authorize block action=" ^ action);
    `Blocked "policy says no"
  in
  out
    ("app_call ok: "
    ^ result_str json_str
        (Mcp_wiring.app_call reg10b ~authorize:authorize_allow ~server:"app"
           ~name:"app_tool" ~input:(Json.Object [ ("x", Json.Number "1") ])));
  drain_log ();
  out
    ("app_call rpc error: "
    ^ result_str json_str
        (Mcp_wiring.app_call reg10b ~authorize:authorize_allow ~server:"app"
           ~name:"app_tool" ~input:(Json.Object [])));
  drain_log ();
  out
    ("app_call declined: "
    ^ result_str json_str
        (Mcp_wiring.app_call reg10b ~authorize:authorize_decline ~server:"app"
           ~name:"app_tool" ~input:(Json.Object [])));
  drain_log ();
  out
    ("app_call blocked: "
    ^ result_str json_str
        (Mcp_wiring.app_call reg10b ~authorize:authorize_block ~server:"app"
           ~name:"app_tool" ~input:(Json.Object [])));
  drain_log ();
  out
    ("app_call session expired recovers: "
    ^ result_str json_str
        (Mcp_wiring.app_call reg10b ~authorize:authorize_allow ~server:"app"
           ~name:"app_tool" ~input:(Json.Object [])));
  drain_log ();
  show_registry reg10b;
  out
    ("app_call needs_auth: "
    ^ result_str json_str
        (Mcp_wiring.app_call reg10b ~authorize:authorize_allow ~server:"app"
           ~name:"app_tool" ~input:(Json.Object [])));
  drain_log ();
  show_registry reg10b;
  out
    ("app_call no tool: "
    ^ result_str json_str
        (Mcp_wiring.app_call reg10b ~authorize:authorize_allow ~server:"app"
           ~name:"model_tool" ~input:(Json.Object [])));
  out
    ("app_call ghost server: "
    ^ result_str json_str
        (Mcp_wiring.app_call reg10b ~authorize:authorize_allow ~server:"ghost"
           ~name:"app_tool" ~input:(Json.Object [])));
  let reg10c =
    Mcp_wiring.create ~directory:"/work" ~credentials:store10 ~apps:false
      {
        timeout = None;
        servers = [ ("app", remote_cfg ~pool:false "https://app.example/mcp") ];
      }
  in
  out
    ("app_call apps disabled: "
    ^ result_str json_str
        (Mcp_wiring.app_call reg10c ~authorize:authorize_allow ~server:"app"
           ~name:"app_tool" ~input:(Json.Object [])));
  out
    ("app_resource ui: "
    ^ result_str resource_content_str
        (Mcp_wiring.app_resource reg10b ~authorize:authorize_decline
           ~server:"app" ~uri:"ui://app/main"));
  drain_log ();
  out
    ("app_resource none: "
    ^ result_str resource_content_str
        (Mcp_wiring.app_resource reg10b ~authorize:authorize_allow
           ~server:"app" ~uri:"ui://app/missing"));
  drain_log ();
  out
    ("app_resource non-ui declined: "
    ^ result_str resource_content_str
        (Mcp_wiring.app_resource reg10b ~authorize:authorize_decline
           ~server:"app" ~uri:"file:///etc/passwd"));
  drain_log ();
  out
    ("app_resource non-ui blocked: "
    ^ result_str resource_content_str
        (Mcp_wiring.app_resource reg10b ~authorize:authorize_block
           ~server:"app" ~uri:"file:///etc/passwd"));
  drain_log ();
  out
    ("app_resource ghost: "
    ^ result_str resource_content_str
        (Mcp_wiring.app_resource reg10b ~authorize:authorize_allow
           ~server:"ghost" ~uri:"ui://x"));

  step "S10 skills and events";
  let attempt10d = empty_attempt () in
  let skill10 = mk_skill ~uri:"skill://svc/one" ~name:"one" () in
  attempt10d.tools_q := [ Ok [] ];
  attempt10d.prompts_q := [ Ok [] ];
  attempt10d.skills_q := [ Ok [ skill10 ] ];
  attempt10d.skills_get_q := [ Ok skill10; Error "get broke" ];
  attempt10d.skills_read_q :=
    [
      Ok { uri = "skill://svc/one"; text = Some "# One"; blob = None };
      Error
        (`Mismatch
          {
            uri = "skill://svc/one";
            check = `Digest;
            message = "digest mismatch";
          });
      Error (`Failed "read failed");
    ];
  attempt10d.events_list_q :=
    [
      Ok
        [
          {
            name = "deploy";
            description = Some "deploys";
            delivery = [ "push" ];
            input_schema = schema_obj;
            payload_schema = schema_obj;
          };
        ];
      Error "events broke";
    ];
  attempt10d.events_stream_q :=
    [
      ( [
          Mcp.Event_active { cursor = Some "c1"; truncated = false };
          Mcp.Event_event
            {
              event_id = "e1";
              name = "deploy";
              timestamp = "2026-01-01T00:00:00Z";
              data = Json.Object [ ("v", Json.Number "1") ];
              cursor = Some "c2";
            };
          Mcp.Event_heartbeat { cursor = Some "c3" };
        ],
        Ok () );
      ( [],
        Error
          (Mcp.Event_rejected { code = -32000; message = "no such event" }) );
      ( [ Mcp.Event_error_message { code = 7; message = "stream died"; data = None } ],
        Error
          (Mcp.Event_terminated { code = 7; message = "stream died"; data = None }) );
    ];
  Mcp.script "svc2" [ Mcp.Connect_ok attempt10d ];
  let reg10d =
    Mcp_wiring.create ~directory:"/work" ~credentials:store10
      { timeout = None; servers = [ ("svc2", local_cfg ~pool:false [ "svc2" ]) ] }
  in
  out
    ("connect svc2: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg10d (Option.get (Mcp_wiring.find reg10d "svc2"))));
  show_registry reg10d;
  out
    ("skills: "
    ^ String.concat "; "
        (List.map
           (fun (server, skill) -> server ^ ":" ^ skill_str skill)
           (Mcp_wiring.skills reg10d)));
  out
    ("get_skill ok: "
    ^ result_str skill_str
        (Mcp_wiring.get_skill reg10d ~server:"svc2" ~uri:"skill://svc/one"));
  drain_log ();
  out
    ("get_skill error: "
    ^ result_str skill_str
        (Mcp_wiring.get_skill reg10d ~server:"svc2" ~uri:"skill://svc/one"));
  drain_log ();
  out
    ("get_skill ghost: "
    ^ result_str skill_str
        (Mcp_wiring.get_skill reg10d ~server:"ghost" ~uri:"skill://x"));
  let skill_file_str (file : Mcp.skill_file) =
    Printf.sprintf "%s text=%s blob=%s" file.uri (opt_str file.text)
      (opt_str file.blob)
  in
  let skill_read_str = function
    | Ok file -> "ok " ^ skill_file_str file
    | Error (`Failed message) -> "failed " ^ esc message
    | Error (`Mismatch (mismatch : Mcp.skill_mismatch)) ->
        Printf.sprintf "mismatch %s %s %s" mismatch.uri
          (match mismatch.check with
           | `Unlisted -> "unlisted"
           | `Size -> "size"
           | `Digest -> "digest"
           | `Frontmatter -> "frontmatter")
          (esc mismatch.message)
  in
  out
    ("read_skill ok: "
    ^ skill_read_str (Mcp_wiring.read_skill reg10d ~server:"svc2" skill10 ()));
  drain_log ();
  out
    ("read_skill mismatch: "
    ^ skill_read_str
        (Mcp_wiring.read_skill reg10d ~server:"svc2" skill10
           ~ref:"extra.md" ()));
  drain_log ();
  out
    ("read_skill failed: "
    ^ skill_read_str (Mcp_wiring.read_skill reg10d ~server:"svc2" skill10 ()));
  drain_log ();
  out
    ("read_skill ghost: "
    ^ skill_read_str (Mcp_wiring.read_skill reg10d ~server:"ghost" skill10 ()));
  let event_type_str (event : Mcp.event_type) =
    Printf.sprintf "%s desc=%s delivery=%s" event.name
      (opt_str event.description)
      (String.concat "," event.delivery)
  in
  out
    ("events_list ok: "
    ^ result_str
        (fun events -> String.concat "; " (List.map event_type_str events))
        (Mcp_wiring.events_list reg10d ~server:"svc2"));
  drain_log ();
  out
    ("events_list error: "
    ^ result_str
        (fun events -> String.concat "; " (List.map event_type_str events))
        (Mcp_wiring.events_list reg10d ~server:"svc2"));
  drain_log ();
  out
    ("events_list ghost: "
    ^ result_str
        (fun events -> String.concat "; " (List.map event_type_str events))
        (Mcp_wiring.events_list reg10d ~server:"ghost"));
  let event_message_str = function
    | Mcp.Event_active { cursor; truncated } ->
        Printf.sprintf "active cursor=%s truncated=%b" (opt_str cursor)
          truncated
    | Mcp.Event_event { event_id; name; timestamp; data; cursor } ->
        Printf.sprintf "event %s %s %s %s cursor=%s" event_id name timestamp
          (json_str data) (opt_str cursor)
    | Mcp.Event_heartbeat { cursor } ->
        "heartbeat cursor=" ^ opt_str cursor
    | Mcp.Event_error_message { code; message; data } ->
        Printf.sprintf "error %d %s data=%s" code (esc message)
          (match data with Some json -> json_str json | None -> "-")
  in
  let stream_str result =
    match result with
    | Ok () -> "ok"
    | Error error -> "error " ^ esc (Mcp.event_stream_error_to_string error)
  in
  let on_message10 message =
    Mwlog.add ("event.message " ^ event_message_str message)
  in
  out
    ("events_stream ok: "
    ^ stream_str
        (Mcp_wiring.events_stream reg10d ~server:"svc2" ~name:"deploy"
           ~arguments:(Json.Object [ ("env", Json.String "prod") ])
           ~cursor:(Some "c0") ~max_age_ms:5000 ~on_message:on_message10 ()));
  drain_log ();
  out
    ("events_stream rejected: "
    ^ stream_str
        (Mcp_wiring.events_stream reg10d ~server:"svc2" ~name:"deploy"
           ~on_message:on_message10 ()));
  drain_log ();
  out
    ("events_stream terminated: "
    ^ stream_str
        (Mcp_wiring.events_stream reg10d ~server:"svc2" ~name:"deploy"
           ~on_message:on_message10 ()));
  drain_log ();
  out
    ("events_stream ghost: "
    ^ stream_str
        (Mcp_wiring.events_stream reg10d ~server:"ghost" ~name:"deploy"
           ~on_message:on_message10 ()));
  out
    ("events_stream unconnected: "
    ^ stream_str
        (Mcp_wiring.events_stream reg10down ~server:"svc" ~name:"deploy"
           ~on_message:on_message10 ()));
  out
    ("get_skill unconnected: "
    ^ result_str skill_str
        (Mcp_wiring.get_skill reg10down ~server:"svc" ~uri:"skill://x"));
  drain_log ();
  out
    ("read_skill unconnected: "
    ^ skill_read_str (Mcp_wiring.read_skill reg10down ~server:"svc" skill10 ()));
  out
    ("events_list unconnected: "
    ^ result_str
        (fun events -> String.concat "; " (List.map event_type_str events))
        (Mcp_wiring.events_list reg10down ~server:"svc"));
  drain_log ();
  out "S10 done";

  (* ---------- S11 remote execute recovering ---------- *)
  step "S11 remote execute recovering";
  let store11 = Credential.create_store () in
  let attempt11 = empty_remote_attempt () in
  attempt11.tools_q := [ Ok [ mk_tool ~server:"rx" ~name:"rt" () ] ];
  attempt11.prompts_q := [ Ok [] ];
  attempt11.skills_q := [ Ok [] ];
  Hashtbl.replace attempt11.calls "rt"
    (ref
       [
         Mcp_remote.Call_err (Mcp_remote.Session_expired { server = "rx" });
         Mcp_remote.Call_err (Mcp_remote.Request_interrupted { server = "rx" });
         Mcp_remote.Call_err (Mcp_remote.Reply_lost { server = "rx" });
         Mcp_remote.Call_err
           (Mcp_remote.Needs_auth
              {
                server = "rx";
                message = "rx auth";
                challenge = { resource_metadata_url = None; scope = None };
              });
         Mcp_remote.Call_err (Mcp_remote.Http { status = 500; message = "srv err" });
         Mcp_remote.Call_err (Mcp_remote.Session_expired { server = "rx" });
       ]);
  let attempt11b = empty_remote_attempt () in
  attempt11b.tools_q := [ Ok [ mk_tool ~server:"rx" ~name:"rt" () ] ];
  attempt11b.prompts_q := [ Ok [] ];
  attempt11b.skills_q := [ Ok [] ];
  Hashtbl.replace attempt11b.calls "rt"
    (ref
       [
         Mcp_remote.Call_ok
           {
             is_error = false;
             content = [ Mcp.Text "recovered 1" ];
             blocks = [];
             structured = None;
             meta = None;
           };
         Mcp_remote.Call_ok
           {
             is_error = false;
             content = [ Mcp.Text "recovered 2" ];
             blocks = [];
             structured = None;
             meta = None;
           };
       ]);
  Mcp_remote.script "rx"
    [
      Mcp_remote.Connect_ok attempt11;
      Mcp_remote.Connect_ok attempt11b;
      Mcp_remote.Connect_err
        { error = Mcp_remote.Transport "reconnect down"; refusal = None };
    ];
  let reg11 =
    Mcp_wiring.create ~directory:"/work" ~credentials:store11
      {
        timeout = None;
        servers = [ ("rx", remote_cfg ~pool:false "https://rx.example/mcp") ];
      }
  in
  out
    ("connect rx: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg11 (Option.get (Mcp_wiring.find reg11 "rx"))));
  show_registry reg11;
  let ctx11 = Tool_loop.make_context ~session_id:"ses_11" () in
  let exec11 () =
    match
      Mcp_wiring.execute reg11 ctx11
        (Tool_loop.call ~id:"x" ~name:"rx_rt" (Message.Object []))
    with
    | Some settled -> settled_str settled
    | None -> "none"
  in
  out ("exec session expired recovers: " ^ exec11 ());
  drain_log ();
  show_registry reg11;
  out ("exec interrupted recovers: " ^ exec11 ());
  drain_log ();
  out ("exec reply lost: " ^ exec11 ());
  drain_log ();
  out ("exec needs_auth: " ^ exec11 ());
  drain_log ();
  show_registry reg11;
  out ("exec http 500: " ^ exec11 ());
  drain_log ();
  out ("exec session expired reconnect fails: " ^ exec11 ());
  drain_log ();
  show_registry reg11;

  step "S11 remote catalog and pooled elicitation";
  let attempt11c = empty_remote_attempt () in
  attempt11c.tools_q := [ Ok [ mk_tool ~server:"rc" ~name:"ct" () ] ];
  attempt11c.prompts_q := [ Ok [] ];
  attempt11c.skills_q := [ Ok [] ];
  attempt11c.resources_q :=
    [ Ok [ mk_resource ~server:"rc" ~name:"r1" ~uri:"file:///r1" () ] ];
  attempt11c.templates_q :=
    [ Ok [ mk_template ~server:"rc" ~name:"t1" ~uri_template:"file:///{x}" () ] ];
  Hashtbl.replace attempt11c.calls "ct"
    (ref
       [
         Mcp_remote.Call_elicit
           ( {
               id = Some "frm_p";
               session_id = "ses_11";
               title = "Pooled ask";
               metadata = Json.Object [];
               fields = [];
             },
             Mcp_remote.Call_ok
               {
                 is_error = false;
                 content = [ Mcp.Text "pooled elicited" ];
                 blocks = [];
                 structured = None;
                 meta = None;
               } );
       ]);
  Mcp_remote.script "rc" [ Mcp_remote.Connect_ok attempt11c ];
  let ask11 (request : Mcp.form_request) : Mcp.form_state =
    Mwlog.add
      (Printf.sprintf "pooled ask id=%s title=%s" (opt_str request.id)
         request.title);
    Mcp.Answered [ ("ok", Json.Bool true) ]
  in
  let reg11c =
    Mcp_wiring.create ~directory:"/work" ~version:"3.0" ~credentials:store11
      ~elicitation_ask:ask11
      {
        timeout = None;
        servers = [ ("rc", remote_cfg "https://rc.example/mcp") ];
      }
  in
  out
    ("connect rc pooled: "
    ^ result_str (fun () -> "()")
        (Mcp_wiring.connect reg11c (Option.get (Mcp_wiring.find reg11c "rc"))));
  show_registry reg11c;
  out
    ("resources rc: "
    ^ result_str
        (fun catalog -> json_str (Mcp_wiring.catalog_json catalog))
        (Mcp_wiring.resources reg11c ~server:"rc"));
  drain_log ();
  out
    ("exec pooled elicitation: "
    ^ (match
         Mcp_wiring.execute reg11c ctx11
           (Tool_loop.call ~id:"xp" ~name:"rc_ct" (Message.Object []))
       with
       | Some settled -> settled_str settled
       | None -> "none"));
  drain_log ();
  out
    ("resource_catalog all: "
    ^ json_str (Mcp_wiring.catalog_json (Mcp_wiring.resource_catalog reg11c)));
  drain_log ();
  out "S11 done"
