open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("assert failed: " ^ name)

let eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let parse text =
  match Json.parse text with Ok value -> value | Error _ -> assert false

let () =
  (* skill/discovery.ts isSafeRelativePath: segments are checked
     after decodeURIComponent, and anything URL.canParse or
     path.win32.isAbsolute claims is not relative. *)
  let safe = Instructions.is_safe_relative_path in
  check "plain file" (safe "references/FORMS.md");
  check "encoded dotdot" (not (safe "%2e%2e/secret"));
  check "encoded slash" (not (safe "a%2fb"));
  check "encoded backslash" (not (safe "a%5cb"));
  check "malformed escape" (not (safe "a%zz"));
  check "drive absolute" (not (safe "C:/secret"));
  check "scheme" (not (safe "https://example.com/x"));
  check "bare scheme" (not (safe "a:b.md"));
  check "dot segment" (not (safe "./x"));
  check "empty segment" (not (safe "a//b"));
  check "encoded space ok" (safe "my%20file.md");

  (* mcp/target.ts dialUrl *)
  let dial = Mcp_remote.dial_url ~codemode:None in
  eq "dial adds codemode=false" "https://example.com/mcp?codemode=false"
    (Option.value ~default:"" (dial "https://example.com/mcp"));
  eq "dial appends to query" "https://example.com/mcp?x=1&codemode=false"
    (Option.value ~default:"" (dial "https://example.com/mcp?x=1"));
  eq "dial keeps fragment" "https://example.com/mcp?codemode=false#frag"
    (Option.value ~default:"" (dial "https://example.com/mcp#frag"));
  check "codemode false config dials as is"
    (Mcp_remote.dial_url ~codemode:(Some false) "https://example.com/mcp"
     = None);
  check "existing codemode param left alone"
    (dial "https://example.com/mcp?codemode=true" = None);
  check "googleapis rejects unknown query"
    (dial "https://gmailmcp.googleapis.com/mcp" = None);
  check "zoho rejects unknown query"
    (dial "https://gw.zohomcp.eu/mcp" = None);
  check "dropbox rejects unknown query"
    (dial "https://mcp.dropbox.com/mcp" = None);
  check "localhost is loopback" (dial "http://localhost:3845/mcp" = None);
  check "127 loopback" (dial "http://127.0.0.1:3845/mcp" = None);
  check "ipv6 loopback" (dial "http://[::1]:3845/mcp" = None);
  check "codemode true config still dials"
    (Mcp_remote.dial_url ~codemode:(Some true) "https://example.com/mcp"
     <> None);

  (* withoutDialParams + selectResource echo *)
  eq "without dial params"
    "https://example.com/mcp"
    (Mcp_remote.without_dial_params
       ~resource:"https://example.com/mcp?codemode=false"
       ~configured:"https://example.com/mcp");
  eq "without dial keeps other params"
    "https://example.com/mcp?x=1"
    (Mcp_remote.without_dial_params
       ~resource:"https://example.com/mcp?x=1&codemode=false"
       ~configured:"https://example.com/mcp");
  eq "configured codemode kept"
    "https://example.com/mcp?codemode=false"
    (Mcp_remote.without_dial_params
       ~resource:"https://example.com/mcp?codemode=false"
       ~configured:"https://example.com/mcp?codemode=true");
  (match
     Mcp_remote.select_resource ~configured:"https://example.com/mcp"
       ~published:(Some "https://example.com/mcp?codemode=false")
   with
   | Ok resource -> eq "echoed resource stripped" "https://example.com/mcp" resource
   | Error message -> failwith message);

  (* mcp/errors.ts ReplyLostError wording *)
  eq "reply lost wording"
    "MCP request to alpha lost its reply: the response stream ended and \
     could not be resumed"
    (Mcp_remote.error_to_string (Mcp_remote.Reply_lost { server = "alpha" }));

  (* mcp/instructions.ts render *)
  let summary server instructions codemode =
    {
      Instructions.mcp_server = server;
      mcp_instructions = instructions;
      mcp_codemode = codemode;
    }
  in
  eq "mcp guidance render"
    (String.concat "\n"
       [
         "<mcp_instructions>";
         "  <server name=\"alpha\">";
         "    Use tools from this server through `execute` under \
          `tools[\"alpha\"]`.";
         "    Alpha line one";
         "    Alpha line two";
         "  </server>";
         "  <server name=\"beta\">";
         "    Beta instructions";
         "  </server>";
         "</mcp_instructions>";
       ])
    (Instructions.render_mcp_summaries
       [
         summary "alpha" "Alpha line one\nAlpha line two" None;
         summary "beta" "Beta instructions" (Some false);
       ]);
  eq "mcp guidance namespace normalized"
    (String.concat "\n"
       [
         "<mcp_instructions>";
         "  <server name=\"my server\">";
         "    Use tools from this server through `execute` under \
          `tools[\"my_server\"]`.";
         "    Hi";
         "  </server>";
         "</mcp_instructions>";
       ])
    (Instructions.render_mcp_summaries [ summary "my server" "Hi" None ]);
  let update =
    Instructions.render_mcp_update
      [ summary "alpha" "Old" None; summary "gone" "Bye" None ]
      [ summary "alpha" "New" None; summary "beta" "Hi" (Some false) ]
  in
  check "update added text"
    (String.length update > 0
    && update
       = String.concat "\n"
           [
             "New MCP server instructions are available in addition to \
              those previously listed:";
             "  <server name=\"beta\">";
             "    Hi";
             "  </server>";
             "The following MCP server instructions have changed. Each \
              entry replaces the previously listed server with the same \
              name:";
             "  <server name=\"alpha\">";
             "    Use tools from this server through `execute` under \
              `tools[\"alpha\"]`.";
             "    New";
             "  </server>";
             "Instructions for the following MCP servers are no longer \
              available: gone.";
           ]);

  (* guidance visibility: instructions only for servers with a
     reachable tool (mcp/instructions.ts load) *)
  let config =
    Mcp.decode_config
      (parse
         {|{"servers":{
           "alpha":{"type":"remote","url":"https://example.com/mcp"},
           "direct":{"type":"remote","url":"https://example.com/mcp","codemode":false},
           "unused":{"type":"remote","url":"https://example.com/mcp"},
           "hidden":{"type":"remote","url":"https://example.com/mcp"}}}|})
  in
  let registry =
    Mcp_wiring.create ~directory:"/tmp" ~version:"2.5.1"
      ~credentials:(Credential.create_store ()) config
  in
  let tool server =
    {
      Mcp.server;
      name = "search";
      title = None;
      description = None;
      input_schema = Json.Object [ ("type", Json.String "object") ];
      output_schema = None;
      annotations = None;
      meta = None;
      codemode = true;
    }
  in
  List.iter
    (fun name ->
      let server = Option.get (Mcp_wiring.find registry name) in
      server.Mcp_wiring.instructions <- Some (name ^ " instructions");
      if name <> "unused" then server.Mcp_wiring.tools <- [ tool name ])
    [ "alpha"; "direct"; "unused"; "hidden" ];
  let policy =
    Permission.from_rules
      [
        [
          {
            Permission.action = "hidden_search";
            resource = "*";
            effect = Permission.Deny;
          };
        ];
      ]
  in
  let summaries = Mcp_wiring.guidance_summaries ~policy registry in
  eq "guidance servers" "alpha,direct"
    (String.concat ","
       (List.map
          (fun (s : Instructions.mcp_summary) -> s.mcp_server)
          summaries));
  check "direct server codemode false"
    ((List.nth summaries 1).Instructions.mcp_codemode = Some false);
  check "alpha codemode absent"
    ((List.nth summaries 0).Instructions.mcp_codemode = None);

  (* An empty SKILL.md still parses (gray-matter on empty content). *)
  let root = Filename.temp_file "par36-skills" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let skill_dir = Filename.concat root "empty" in
  Unix.mkdir skill_dir 0o755;
  let oc = open_out (Filename.concat skill_dir "SKILL.md") in
  close_out oc;
  let skills = Instructions.load_skill_directory root in
  check "empty skill loads"
    (List.exists
       (fun (skill : Instructions.skill) -> skill.id = "empty")
       skills);
  print_endline "test_par36 ok"
