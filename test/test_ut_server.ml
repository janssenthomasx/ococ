(* Ported unit tests: packages/protocol/test, packages/schema/test,
   packages/server/test (pure-decision cases). Each group names the
   original file and case. Effect/live harness cases that need a
   running server, PTY, filesystem or network are not ported; see
   the section report. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let json text =
  match Json.parse text with
  | Ok value -> value
  | Error e -> failwith (Json.error_to_string e)

let check_json name expected actual =
  check name (Json.equal (json expected) actual)

let is_error = function Error _ -> true | Ok _ -> false
let is_ok = function Ok _ -> true | Error _ -> false

let () =
  (* ===== protocol/test/event.test.ts ===== *)
  (* "classifies public events by type" *)
  check "event server.connected" (Protocol.is_event_type "server.connected");
  check "event mcp.status.changed" (Protocol.is_event_type "mcp.status.changed");
  check "event mcp.resources.changed"
    (Protocol.is_event_type "mcp.resources.changed");
  check "event mcp.tools.changed not public"
    (not (Protocol.is_event_type "mcp.tools.changed"));
  check "event acme.updated not public"
    (not (Protocol.is_event_type "acme.updated"));

  (* ===== protocol/test/experimental-identifiers.test.ts ===== *)
  (* "routes under /api/experimental, and only those, have
     experimental.* identifiers" *)
  check "operations > 100" (List.length Protocol.routes > 100);
  List.iter
    (fun (route : Protocol.route) ->
      let under =
        route.path = "/api/experimental"
        || (String.length route.path > 18
            && String.sub route.path 0 18 = "/api/experimental/")
      in
      let prefixed =
        String.length route.operation >= 13
        && String.sub route.operation 0 13 = "experimental."
      in
      check ("experimental identifier " ^ route.operation) (under = prefixed))
    Protocol.routes;

  (* ===== protocol/test/openapi-parameters.test.ts ===== *)
  (* "moves a schema description onto the parameter" *)
  check_json "lift description"
    {|{"paths":{"/test":{"get":{"parameters":[{"name":"limit","in":"query","description":"Page size.","schema":{"anyOf":[{"type":"string"}]}}]}}}}|}
    (Openapi.lift_parameter_descriptions
       (json
          {|{"paths":{"/test":{"get":{"parameters":[{"name":"limit","in":"query","schema":{"anyOf":[{"type":"string"}],"description":"Page size."}}]}}}}|}));
  (* "moves a key description out of allOf and unwraps a lone reference" *)
  check_json "lift allOf description"
    {|{"paths":{"/test":{"get":{"parameters":[{"name":"sessionID","in":"path","description":"Session ID.","schema":{"$ref":"#/components/schemas/Session.ID"}}]}}}}|}
    (Openapi.lift_parameter_descriptions
       (json
          {|{"paths":{"/test":{"get":{"parameters":[{"name":"sessionID","in":"path","schema":{"allOf":[{"$ref":"#/components/schemas/Session.ID"},{"description":"Session ID."}]}}]}}}}|}));
  check_json "lift allOf keeps rest"
    {|{"paths":{"/test":{"get":{"parameters":[{"name":"name","in":"query","description":"Name.","schema":{"type":"string"}}]}}}}|}
    (Openapi.lift_parameter_descriptions
       (json
          {|{"paths":{"/test":{"get":{"parameters":[{"name":"name","in":"query","schema":{"type":"string","allOf":[{"description":"Name."}]}}]}}}}|}));
  (* "keeps a description already on the parameter" *)
  let document =
    json
      {|{"paths":{"/test":{"get":{"parameters":[{"name":"cursor","in":"query","description":"Cursor.","schema":{"type":"string"}}]}}}}|}
  in
  check "lift keeps existing"
    (Json.equal document (Openapi.lift_parameter_descriptions document));

  (* ===== protocol/test/openapi-patterns.test.ts ===== *)
  (* "the OpenAPI document keeps string pattern constraints from
     protocol schemas" *)
  List.iter
    (fun pattern ->
      check ("pattern " ^ pattern) (List.mem pattern Protocol.string_patterns))
    [
      "^[^/#]+\\/[^#]+(?:#[^#]+)?$";
      "^[^/#]+$";
      "^[^#]+$";
      "^#[0-9a-fA-F]{6}$";
      "^[a-z0-9][a-z0-9._-]*$";
      "^[a-z][a-z0-9._-]*$";
      "^(?:[A-Za-z0-9+/]{4})*(?:[A-Za-z0-9+/]{2}==|[A-Za-z0-9+/]{3}=)?$";
    ];

  (* ===== protocol/test/openapi-stabilize.test.ts ===== *)
  let schemas_of document =
    match Json.find "components" document with
    | Some components -> (
        match Json.find "schemas" components with
        | Some (Json.Object schemas) -> schemas
        | _ -> [])
    | None -> []
  in
  (* "content-addresses anonymous components without changing
     reference siblings" *)
  let result =
    Openapi.stabilize
      (json
         {|{"components":{"schemas":{"Union_":{"anyOf":[{"type":"string"},{"type":"null"}]},"Union_2":{"type":"number"},"OAuth_2":{"type":"string"}}},"paths":{"/test":{"schema":{"$ref":"#/components/schemas/Union_","description":"nullable value"}}}}|})
  in
  let test_schema =
    match Json.find "paths" result with
    | Some paths -> (
        match Json.find "/test" paths with
        | Some item -> Json.find "schema" item
        | None -> None)
    | None -> None
  in
  (match test_schema with
   | Some schema ->
       check "stabilize sibling description"
         (Json.find "description" schema = Some (Json.String "nullable value"));
       (match Json.find "$ref" schema with
        | Some (Json.String ref) ->
            let prefix = "#/components/schemas/Union_" in
            check "stabilize ref hash"
              (String.length ref = String.length prefix + 12
               && String.sub ref 0 (String.length prefix) = prefix)
        | _ -> check "stabilize ref present" false)
   | None -> check "stabilize path present" false);
  check "stabilize OAuth_2 kept"
    (List.assoc_opt "OAuth_2" (schemas_of result)
     = Some (json {|{"type":"string"}|}));
  (* "keeps anonymous names stable across encounter order and nested
     ordinals" *)
  let generate nested parent =
    Openapi.stabilize
      (Json.Object
         [
           ( "components",
             Json.Object
               [
                 ( "schemas",
                   Json.Object
                     [
                       ("Union_", json {|{"type":"boolean"}|});
                       ( "Arrays_",
                         json {|{"type":"array","items":{"type":"boolean"}}|} );
                       ( parent,
                         Json.Object
                           [
                             ("type", Json.String "array");
                             ( "items",
                               Json.Object
                                 [
                                   ( "$ref",
                                     Json.String
                                       ("#/components/schemas/" ^ nested) );
                                 ] );
                           ] );
                       (nested, json {|{"type":"string"}|});
                     ] );
               ] );
         ])
  in
  check "stabilize order stable"
    (Json.equal (generate "Union_1" "Arrays_2") (generate "Union_9" "Arrays_7"));
  (* "merges structurally identical anonymous components" *)
  let result =
    Openapi.stabilize
      (json
         {|{"components":{"schemas":{"Union_":{"type":"string"},"Union_2":{"type":"string"}}}}|})
  in
  check "stabilize merges identical" (List.length (schemas_of result) = 1);
  (* "includes reference siblings in anonymous component hashes" *)
  let result =
    Openapi.stabilize
      (json
         {|{"components":{"schemas":{"Union_":{"type":"string"},"Arrays_":{"type":"array","items":{"$ref":"#/components/schemas/Union_","description":"first"}},"Arrays_2":{"type":"array","items":{"$ref":"#/components/schemas/Union_","description":"second"}}}}}|})
  in
  check "stabilize sibling hashes differ"
    (List.length
       (List.filter
          (fun (name, _) ->
            String.length name >= 7 && String.sub name 0 7 = "Arrays_")
          (schemas_of result))
     = 2);
  (* "content-addresses encounter-order names of encoded variants" *)
  let generate one two =
    Openapi.stabilize
      (Json.Object
         [
           ( "components",
             Json.Object
               [
                 ( "schemas",
                   Json.Object
                     [
                       (one, json {|{"type":"number","enum":[1]}|});
                       (two, json {|{"type":"number","enum":[2]}|});
                       ( "Event",
                         Json.Object
                           [
                             ( "anyOf",
                               Json.Array
                                 [
                                   Json.Object
                                     [
                                       ( "$ref",
                                         Json.String
                                           ("#/components/schemas/" ^ one) );
                                     ];
                                   Json.Object
                                     [
                                       ( "$ref",
                                         Json.String
                                           ("#/components/schemas/" ^ two) );
                                     ];
                                 ] );
                           ] );
                     ] );
               ] );
         ])
  in
  let result = generate "Event.VersionEncoded_47" "Event.VersionEncoded_37" in
  check "stabilize encoded stable"
    (Json.equal result (generate "Event.VersionEncoded_3" "Event.VersionEncoded_9"));
  check "stabilize encoded hashed"
    (List.length
       (List.filter
          (fun (name, _) ->
            String.length name = 21 + 12
            && String.sub name 0 21 = "Event.VersionEncoded_")
          (schemas_of result))
     = 2);
  (* "folds numbered copies of a named component only when they are
     deeply equal" *)
  let result =
    Openapi.stabilize
      (json
         {|{"components":{"schemas":{"Info":{"type":"object","properties":{"content":{"$ref":"#/components/schemas/Content"}},"required":["content"]},"Info_1":{"required":["content"],"properties":{"content":{"$ref":"#/components/schemas/Content_1"}},"type":"object"},"Content":{"type":"string"},"Content_1":{"type":"string"},"Field":{"type":"object","properties":{"value":{"$ref":"#/components/schemas/Value"}}},"Field_1":{"type":"object","properties":{"value":{"$ref":"#/components/schemas/Value_1"}}},"Value":{"type":"string","enum":["a","b"]},"Value_1":{"type":"string","enum":["b","a"]}}},"paths":{"/info":{"schema":{"$ref":"#/components/schemas/Info_1"}},"/field":{"schema":{"$ref":"#/components/schemas/Field_1"}}}}|})
  in
  check "stabilize fold keys"
    (List.sort String.compare (List.map fst (schemas_of result))
     = [ "Content"; "Field"; "Field_1"; "Info"; "Value"; "Value_1" ]);
  let path_ref name =
    match Json.find "paths" result with
    | Some paths -> (
        match Json.find name paths with
        | Some item -> (
            match Json.find "schema" item with
            | Some schema -> Json.find "$ref" schema
            | None -> None)
        | None -> None)
    | None -> None
  in
  check "stabilize fold info ref"
    (path_ref "/info" = Some (Json.String "#/components/schemas/Info"));
  check "stabilize fold field ref"
    (path_ref "/field" = Some (Json.String "#/components/schemas/Field_1"));
  (* "preserves authored synthetic-looking names without an anonymous
     family root" *)
  let result =
    Openapi.stabilize
      (json {|{"components":{"schemas":{"Union_2":{"type":"string"}}}}|})
  in
  check "stabilize authored name kept"
    (List.assoc_opt "Union_2" (schemas_of result)
     = Some (json {|{"type":"string"}|}));
  (* "folds a chain of copies onto the original without leaving a
     dangling reference" *)
  let result =
    Openapi.stabilize
      (json
         {|{"components":{"schemas":{"OAuth":{"type":"string"},"OAuth_2":{"type":"string"},"OAuth_2_1":{"type":"string"},"Holder":{"type":"array","items":[{"$ref":"#/components/schemas/OAuth_2_1"}]}}}}|})
  in
  check "stabilize chain keys"
    (List.sort String.compare (List.map fst (schemas_of result))
     = [ "Holder"; "OAuth" ]);
  (match List.assoc_opt "Holder" (schemas_of result) with
   | Some holder -> (
       match Json.find "items" holder with
       | Some (Json.Array [ item ]) ->
           check "stabilize chain ref"
             (Json.find "$ref" item
              = Some (Json.String "#/components/schemas/OAuth"))
       | _ -> check "stabilize chain items" false)
   | None -> check "stabilize chain holder" false);
  (* "names an unsuffixed encoded variant by content when suffixed
     siblings exist" *)
  let generate versions =
    let schemas =
      List.mapi
        (fun index version ->
          ( (if index = 0 then "Event.VersionEncoded"
             else "Event.VersionEncoded_" ^ string_of_int index),
            Json.Object
              [ ("enum", Json.Array [ Json.Number (string_of_int version) ]) ] ))
        versions
    in
    Openapi.stabilize
      (Json.Object
         [
           ( "components",
             Json.Object [ ("schemas", Json.Object schemas) ] );
         ])
  in
  let forward = schemas_of (generate [ 2; 1 ]) in
  check "stabilize unsuffixed encoded renamed"
    (not (List.mem_assoc "Event.VersionEncoded" forward));
  check "stabilize unsuffixed encoded stable"
    (Json.equal (generate [ 2; 1 ]) (generate [ 1; 2 ]));

  (* ===== protocol/test/session-cursor.test.ts +
     schema/test/session-cursor.test.ts ===== *)
  (* "SessionsCursor remains the canonical session list cursor" /
     "round trips without Node globals" *)
  let cursor =
    Server_handlers.list_cursor_make
      {
        Server_handlers.search = Some "protocol";
        order = Some "desc";
        parent_id = None;
        archived = None;
        directory = None;
        project = None;
        subpath = None;
        anchor_id = "ses_test";
        anchor_time = 1.;
        anchor_direction = "next";
      }
  in
  (match Server_handlers.list_cursor_parse cursor with
   | Ok parsed ->
       check "cursor search" (parsed.search = Some "protocol");
       check "cursor order" (parsed.order = Some "desc");
       check "cursor anchor id" (parsed.anchor_id = "ses_test");
       check "cursor anchor time" (parsed.anchor_time = 1.);
       check "cursor anchor direction" (parsed.anchor_direction = "next")
   | Error _ -> check "cursor parses" false);
  check "cursor invalid" (is_error (Server_handlers.list_cursor_parse "!!!"));

  (* ===== schema/test/agent.test.ts ===== *)
  (* "Agent.Color preserves configured colors at the public boundary" *)
  check "agent color info" (Schema_contracts.agent_color_encode "info" = "info");
  check "agent color custom"
    (Schema_contracts.agent_color_encode "custom-color" = "custom-color");

  (* ===== schema/test/automation.test.ts ===== *)
  (* "subagent targets accept an optional model and leave the old
     shape unchanged" *)
  let target model =
    Json.Object
      ([ ("subagent", Json.String "helper") ]
      @ (match model with
         | Some model -> [ ("model", Json.String model) ]
         | None -> []))
  in
  List.iter
    (fun model ->
      match Schema_contracts.automation_target_decode (target (Some model)) with
      | Ok decoded ->
          check_json ("automation target " ^ model)
            (Json.to_string (target (Some model)))
            (Schema_contracts.automation_target_encode decoded)
      | Error _ -> check ("automation target " ^ model) false)
    [ "provider/model#low"; "openrouter/openai/gpt-5#high" ];
  check "automation target no model"
    (is_ok (Schema_contracts.automation_target_decode (target None)));
  List.iter
    (fun model ->
      check ("automation target rejects " ^ model)
        (is_error
           (Schema_contracts.automation_target_decode (target (Some model)))))
    [ ""; "model"; "provider/"; "/model"; "provider/model#"; "provider/model#x#y"; "pro#vider/model" ];
  check "automation session target rejects model"
    (is_error
       (Schema_contracts.automation_target_decode
          (json {|{"session":"ses_other","model":"provider/model"}|})));
  (* "event triggers round-trip producer arguments and omit absent ones" *)
  let event = json {|{"type":"event","server":"ci","event":"build.changed"}|} in
  check "trigger encode omits absent"
    (Json.equal event (Schema_contracts.automation_trigger_encode event));
  let filtered =
    json {|{"type":"event","server":"ci","event":"build.changed","args":{"build":7}}|}
  in
  (match Schema_contracts.automation_trigger_decode filtered with
   | Ok decoded ->
       check "trigger round trip"
         (Json.equal filtered (Schema_contracts.automation_trigger_encode decoded))
   | Error _ -> check "trigger decodes" false);
  (* "code results independently keep JSON state, stop, or hand off
     one prompt" *)
  List.iter
    (fun text ->
      check ("code result ok " ^ text)
        (is_ok (Schema_contracts.automation_code_result_decode (json text))))
    [
      "null";
      "{}";
      {|{"state":null}|};
      {|{"done":true}|};
      {|{"send":{"prompt":"ready"}}|};
      {|{"state":{"nested":[1,"two"]},"done":false,"send":{"prompt":"triage","to":{"subagent":"reviewer","model":"provider/model#low"}}}|};
    ];
  (* "code results reject unsupported destinations and malformed sends
     instead of stripping keys" *)
  List.iter
    (fun send ->
      check ("code result rejects send " ^ send)
        (is_error
           (Schema_contracts.automation_code_result_decode
              (json ("{\"state\":1,\"done\":true,\"send\":" ^ send ^ "}")))))
    [
      "null";
      "[]";
      {|[{"prompt":"one"},{"prompt":"two"}]|};
      "{}";
      {|{"prompt":""}|};
      {|{"prompt":" \n "}|};
      {|{"prompt":"x","session":"ses_other"}|};
      {|{"prompt":"x","to":{}}|};
      {|{"prompt":"x","to":{"session":"ses_other"}}|};
      {|{"prompt":"x","to":{"subagent":"helper","session":"ses_other"}}|};
      {|{"prompt":"x","to":{"subagent":"helper","model":""}}|};
      {|{"prompt":"x","to":{"subagent":""}}|};
      {|{"prompt":"x","to":{"newSession":true}}|};
    ];
  check "code result rejects done string"
    (is_error
       (Schema_contracts.automation_code_result_decode
          (json {|{"done":"yes","send":{"prompt":"x"}}|})));

  (* ===== schema/test/credential-legacy.test.ts ===== *)
  let legacy =
    json
      {|{"type":"key","key":"secret","metadata":{"imported":true,"resourceName":"older"},"configuration":{"resourceName":"answered","accountId":"account"}}|}
  in
  (* "decodes key form answers written to configuration before v2.1
     into metadata, keeping answers first" *)
  (match Credential.value_of_json legacy with
   | Ok value ->
       check_json "legacy configuration merged"
         {|{"type":"key","key":"secret","metadata":{"imported":true,"resourceName":"answered","accountId":"account"}}|}
         (Credential.value_to_json value)
   | Error _ -> check "legacy decodes" false);
  (match
     Credential.value_of_json
       (json
          {|{"type":"key","key":"secret","configuration":{"resourceName":"answered"}}|})
   with
   | Ok value ->
       check_json "legacy configuration only"
         {|{"type":"key","key":"secret","metadata":{"resourceName":"answered"}}|}
         (Credential.value_to_json value)
   | Error _ -> check "legacy configuration only decodes" false);
  (* "decodes current values and exported entries unchanged" *)
  let current =
    json {|{"type":"key","key":"secret","metadata":{"resourceName":"answered"}}|}
  in
  (match Credential.value_of_json current with
   | Ok value ->
       check "current unchanged" (Json.equal current (Credential.value_to_json value))
   | Error _ -> check "current decodes" false);
  let external_value =
    json {|{"type":"external","methodID":"azure-cli","metadata":{"resourceName":"answered"}}|}
  in
  (match Credential.value_of_json external_value with
   | Ok value ->
       check "external unchanged"
         (Json.equal external_value (Credential.value_to_json value))
   | Error _ -> check "external decodes" false);
  (match
     Credential.entry_of_json
       (Json.Object
          [
            ("id", Json.String "cred_legacy");
            ("integrationID", Json.String "azure");
            ("label", Json.String "Work");
            ("active", Json.Bool true);
            ("value", legacy);
          ])
   with
   | Ok entry -> (
       match Credential.value_of_json legacy with
       | Ok value ->
           check "entry legacy value"
             (Json.equal (Credential.value_to_json value)
                (Credential.value_to_json entry.value))
       | Error _ -> check "legacy value decodes" false)
   | Error _ -> check "entry decodes" false);
  (* "rejects invalid legacy configuration" *)
  check "legacy invalid configuration"
    (is_error
       (Credential.value_of_json
          (json {|{"type":"key","key":"secret","configuration":"answered"}|})));
  (* "the public credential schema does not know configuration" *)
  (match Credential.value_of_json_public legacy with
   | Ok value ->
       check_json "public ignores configuration"
         {|{"type":"key","key":"secret","metadata":{"imported":true,"resourceName":"older"}}|}
         (Credential.value_to_json value)
   | Error _ -> check "public decodes" false);

  (* ===== schema/test/event.test.ts ===== *)
  (* "definition is pure" *)
  let definitions = Schema_contracts.event_inventory () in
  let _ = Schema_contracts.ephemeral_definition "test.pure" in
  check "event inventory pure" (definitions = []);
  (* "latest selection is independent of declaration order" *)
  let historical =
    Schema_contracts.durable_definition "test.versioned" ~aggregate:"id"
      ~version:1
  in
  let current =
    Schema_contracts.durable_definition "test.versioned" ~aggregate:"id"
      ~version:2
  in
  check "event latest forward"
    (List.assoc_opt "test.versioned"
       (Schema_contracts.event_latest [ historical; current ])
     = Some current);
  check "event latest reversed"
    (List.assoc_opt "test.versioned"
       (Schema_contracts.event_latest [ current; historical ])
     = Some current);
  (* "durable definitions are indexed by type and version" *)
  let definition =
    Schema_contracts.durable_definition "test.durable" ~aggregate:"id"
      ~version:1
  in
  check "event durable map"
    (List.assoc_opt "test.durable.1"
       (Schema_contracts.event_durable_map [ definition ])
     = Some definition);
  (* "synced marker encodes the captured watermark" *)
  check_json "synced with seq"
    {|{"type":"log.synced","aggregateID":"ses_test","seq":1}|}
    (Schema_contracts.event_log_synced_encode ~aggregate_id:"ses_test" ~seq:1 ());
  check_json "synced without seq"
    {|{"type":"log.synced","aggregateID":"ses_test"}|}
    (Schema_contracts.event_log_synced_encode ~aggregate_id:"ses_test" ());

  (* ===== schema/test/legacy-event.test.ts ===== *)
  (* "owns all SessionV1 definitions" *)
  check "legacy session event types"
    (Schema_contracts.legacy_session_event_types
     = [
         "session.created";
         "session.updated";
         "session.deleted";
         "message.updated";
         "message.removed";
         "message.part.updated";
         "message.part.removed";
         "message.part.delta";
         "session.diff";
         "session.error";
       ]);
  (* "owns the legacy transient public definitions" *)
  check "legacy transient event types"
    (Schema_contracts.legacy_transient_event_types
     = [
         "message.part.delta";
         "session.diff";
         "session.error";
         "permission.asked";
         "permission.replied";
         "project.updated";
         "command.executed";
       ]);

  (* ===== schema/test/mcp.test.ts ===== *)
  (* "decodes resource catalogs and omits absent metadata" *)
  let catalog =
    json
      {|{"resources":[{"server":"docs","name":"Readme","uri":"docs://readme"}],"templates":[{"server":"docs","name":"File","uriTemplate":"docs://{path}"}]}|}
  in
  (match Schema_contracts.mcp_resource_catalog_decode catalog with
   | Ok decoded -> check "mcp catalog round trip" (Json.equal catalog decoded)
   | Error _ -> check "mcp catalog decodes" false);
  (* "preserves text and base64 blob contents" *)
  let content =
    json
      {|{"server":"docs","uri":"docs://readme","contents":[{"type":"text","uri":"docs://readme","text":"hello","mimeType":"text/plain"},{"type":"blob","uri":"docs://logo","blob":"aGVsbG8=","mimeType":"image/png"}]}|}
  in
  (match Schema_contracts.mcp_resource_content_decode content with
   | Ok decoded -> check "mcp content round trip" (Json.equal content decoded)
   | Error _ -> check "mcp content decodes" false);

  (* ===== schema/test/token-usage.test.ts ===== *)
  (* "totals every token category" *)
  check "token total"
    (Schema_contracts.token_usage_total
       {
         Schema_contracts.input = 1.;
         output = 2.;
         reasoning = 4.;
         cache_read = 8.;
         cache_write = 16.;
       }
     = 31.);
  (* "supports zero and large usage totals without rounding" *)
  check "token total zero"
    (Schema_contracts.token_usage_total
       {
         Schema_contracts.input = 0.;
         output = 0.;
         reasoning = 0.;
         cache_read = 0.;
         cache_write = 0.;
       }
     = 0.);
  check "token total large"
    (Schema_contracts.token_usage_total
       {
         Schema_contracts.input = 1_000_000_000.;
         output = 2_000_000_000.;
         reasoning = 3.;
         cache_read = 4_000_000_000.;
         cache_write = 5.;
       }
     = 7_000_000_008.);

  (* ===== schema/test/vcs.test.ts ===== *)
  (* "review base preserves its stable identity and local provenance" *)
  List.iter
    (fun source ->
      check ("vcs base " ^ source)
        (is_ok
           (Schema_contracts.vcs_base_decode
              (json
                 ("{\"name\":\"release\",\"ref\":\"refs/heads/release\",\"source\":\""
                 ^ source ^ "\"}")))))
    [ "reflog"; "default" ];
  List.iter
    (fun source ->
      check ("vcs base rejects " ^ source)
        (is_error
           (Schema_contracts.vcs_base_decode
              (json
                 ("{\"name\":\"release\",\"ref\":\"refs/heads/release\",\"source\":\""
                 ^ source ^ "\"}")))))
    [ "configured"; "worktree" ];
  (* "review modes preserve shipped working and combined branch names" *)
  List.iter
    (fun mode ->
      check ("vcs mode " ^ mode)
        (Schema_contracts.vcs_mode_decode (Json.String mode) = Ok mode))
    [ "working"; "branch"; "committed" ];
  check "vcs mode rejects unknown"
    (is_error (Schema_contracts.vcs_mode_decode (Json.String "unknown")));

  (* ===== schema/test/workspace-id.test.ts ===== *)
  (* "accepts well-formed wrk_ identifiers" *)
  check "workspace id create"
    (Schema_contracts.is_workspace_id (Schema_contracts.workspace_id_create ()));
  check "workspace id abc" (Schema_contracts.is_workspace_id "wrk_abc123");
  check "workspace id mixed"
    (Schema_contracts.is_workspace_id "wrk_01Test-Upper_Case");
  (* "rejects malformed wrk prefixes that would slip past idle tracking" *)
  List.iter
    (fun invalid ->
      check ("workspace id rejects " ^ invalid)
        (not (Schema_contracts.is_workspace_id invalid)))
    [ "wrk"; "wrk_"; "wrk_a.b"; "wrk_a/b"; "wrk_a:b"; "wrk a"; "local"; "gpu" ];

  (* ===== schema/test/worktree.test.ts ===== *)
  (* "allows the server to choose the destination" *)
  check "worktree create project only"
    (is_ok
       (Schema_contracts.worktree_create_input_decode
          (json {|{"projectID":"project"}|})));
  (* "preserves an explicit destination" *)
  let input = json {|{"projectID":"project","directory":"/custom/worktrees"}|} in
  (match Schema_contracts.worktree_create_input_decode input with
   | Ok decoded -> check "worktree destination" (Json.equal input decoded)
   | Error _ -> check "worktree destination decodes" false);
  (* "worktree mutations require a project and configuration owns
     strategy selection" *)
  check "worktree create name"
    (is_ok
       (Schema_contracts.worktree_create_input_decode
          (json {|{"projectID":"project","name":"task"}|})));
  check "worktree create requires project"
    (is_error (Schema_contracts.worktree_create_input_decode (json "{}")));
  check "worktree remove requires project"
    (is_error
       (Schema_contracts.worktree_remove_input_decode
          (json {|{"directory":"/repo/task","force":false}|})));
  check "worktree create rejects strategy"
    (is_error
       (Schema_contracts.worktree_create_input_decode
          (json {|{"projectID":"project","strategy":"git"}|})));
  (* "inventory contains only the directory and its owning strategy" *)
  check "worktree directory"
    (is_ok
       (Schema_contracts.worktree_directory_decode
          (json {|{"directory":"/repo/task","strategy":"git"}|})));
  (* "strategy failures can request force confirmation without Core or
     Git dependencies" *)
  check_json "worktree error force"
    {|{"message":"Dirty worktree","forceRequired":true}|}
    (Schema_contracts.worktree_operation_error_encode ~message:"Dirty worktree"
       ~force_required:true ());
  check "worktree error omits force"
    (Json.find "forceRequired"
       (Schema_contracts.worktree_operation_error_encode ~message:"Failed" ())
     = None);

  (* ===== schema/test/config.test.ts ===== *)
  (* "round-trips tool.use and rejects unsupported action spellings" *)
  let policies =
    json
      {|[{"action":"tool.use","resource":"shell:*","effect":"deny"},{"action":"tool.use","resource":"shell:git *","effect":"allow"}]|}
  in
  (match Schema_contracts.policies_decode policies with
   | Ok decoded -> check "policy tool.use" (Json.equal policies decoded)
   | Error _ -> check "policy tool.use decodes" false);
  List.iter
    (fun action ->
      check ("policy rejects " ^ action)
        (is_error
           (Schema_contracts.policies_decode
              (json
                 ("[{\"action\":\"" ^ action
                 ^ "\",\"resource\":\"*\",\"effect\":\"deny\"}]")))))
    [ "permission"; "tool.execute" ];
  (* "round-trips websearch.use statements" *)
  let policies =
    json
      {|[{"action":"websearch.use","resource":"*","effect":"deny"},{"action":"websearch.use","resource":"opencode","effect":"allow"}]|}
  in
  (match Schema_contracts.policies_decode policies with
   | Ok decoded -> check "policy websearch.use" (Json.equal policies decoded)
   | Error _ -> check "policy websearch.use decodes" false);
  (* "normalizes legacy prefixed integration.use statements into
     mcp.use, skill.use and plugin.use" *)
  (match
     Schema_contracts.policies_decode
       (json
          {|[{"action":"integration.use","resource":"mcp:*","effect":"deny"},{"action":"integration.use","resource":"mcp:github","effect":"allow"},{"action":"integration.use","resource":"skill:team:review","effect":"deny"},{"action":"integration.use","resource":"plugin:@acme/plugin","effect":"deny"},{"action":"integration.use","resource":"*","effect":"deny"},{"action":"integration.use","resource":"opencode#org_01","effect":"allow"},{"action":"integration.use","resource":"https://ai.acme.com","effect":"allow"},{"action":"integration.use","resource":"constructor:x","effect":"allow"},{"action":"integration.connect","resource":"mcp:x","effect":"allow"}]|})
   with
   | Ok decoded ->
       check_json "policy legacy normalization"
         {|[{"action":"mcp.use","resource":"*","effect":"deny"},{"action":"mcp.use","resource":"github","effect":"allow"},{"action":"skill.use","resource":"team:review","effect":"deny"},{"action":"plugin.use","resource":"@acme/plugin","effect":"deny"},{"action":"integration.use","resource":"*","effect":"deny"},{"action":"integration.use","resource":"opencode#org_01","effect":"allow"},{"action":"integration.use","resource":"https://ai.acme.com","effect":"allow"},{"action":"integration.use","resource":"constructor:x","effect":"allow"},{"action":"integration.connect","resource":"mcp:x","effect":"allow"}]|}
         decoded
   | Error _ -> check "policy legacy decodes" false);
  (* "accepts directory-only worktree config and omits it when absent" *)
  check "config worktree directory"
    (is_ok
       (Schema_contracts.config_worktree_decode
          (json {|{"directory":"../worktrees"}|})));
  check "config worktree empty rejected"
    (is_error (Schema_contracts.config_worktree_decode (json "{}")));
  check "config worktree blank rejected"
    (is_error
       (Schema_contracts.config_worktree_decode (json {|{"directory":" "}|})));
  check "config worktree bool rejected"
    (is_error
       (Schema_contracts.config_worktree_decode (json {|{"directory":false}|})));
  (* "accepts disabled, fixed, and random web search selection" *)
  check "websearch disabled"
    (Schema_contracts.config_websearch_decode (Json.Bool false)
     = Ok (Json.Bool false));
  check "websearch provider"
    (is_ok (Schema_contracts.config_websearch_decode (json {|{"provider":"exa"}|})));
  check "websearch random"
    (is_ok
       (Schema_contracts.config_websearch_decode (json {|{"provider":"random"}|})));
  (* "wildcard switches are reserved flag names" *)
  check "flag wildcard reserved"
    (not (Schema_contracts.flag_registry_contains "all_flags"));
  check "flag all reserved"
    (not (Schema_contracts.flag_registry_contains Schema_contracts.flag_wildcard));
  (* Config.Patch "accepts agent model updates, clears, and omits
     undefined keys" (model-ref validity half) *)
  List.iter
    (fun model ->
      check ("patch model " ^ model) (is_ok (Model_ref.parse model)))
    [
      "anthropic/claude-haiku-5-5";
      "anthropic/claude-haiku-5-5#low";
      "openai/gpt-5#high";
    ];
  check "patch model rejects bare"
    (is_error (Model_ref.parse "not-a-model-ref"));

  (* ===== schema/test/model.test.ts ===== *)
  (* "parses model references with optional variants" *)
  (match Model_ref.parse "openrouter/openai/gpt-5#high" with
   | Ok ref ->
       check "model ref provider" (ref.provider_id = "openrouter");
       check "model ref id" (ref.model_id = "openai/gpt-5");
       check "model ref variant" (ref.variant = Some "high")
   | Error _ -> check "model ref parses" false);
  (match Model_ref.parse "anthropic/claude-sonnet" with
   | Ok ref ->
       check "model ref standard provider" (ref.provider_id = "anthropic");
       check "model ref standard id" (ref.model_id = "claude-sonnet");
       check "model ref standard variant" (ref.variant = None)
   | Error _ -> check "model ref standard parses" false);
  (* "rejects malformed model references" *)
  List.iter
    (fun model ->
      check ("model ref rejects " ^ model) (is_error (Model_ref.parse model)))
    [ "gpt-5"; "openai/gpt-5#"; "openai/gpt-5#high#extra" ];
  (* "accepts suggested and custom fields" *)
  List.iter
    (fun field ->
      check ("reasoning field " ^ field)
        (Schema_contracts.reasoning_field_decode (Json.String field) = Ok field))
    [ "reasoning"; "reasoning_content"; "reasoning_text"; "vendor_reasoning" ];
  (* "decodes model compatibility overrides" *)
  check "compatibility empty"
    (is_ok (Schema_contracts.model_compatibility_decode (json "{}")));
  let compat =
    json
      {|{"reasoningField":"vendor_reasoning","requireReasoning":true,"maxTokensField":"max_completion_tokens","requireFinishReason":false,"requireAssistantAfterTool":true,"requireSignature":false}|}
  in
  (match Schema_contracts.model_compatibility_decode compat with
   | Ok decoded -> check "compatibility round trip" (Json.equal compat decoded)
   | Error _ -> check "compatibility decodes" false);
  (* "keeps capability overrides that gate protocol features" *)
  List.iter
    (fun supports ->
      let value =
        Json.Object
          [
            ("supportsEffortUpdates", Json.Bool supports);
            ("supportsThinkingBlockBinding", Json.Bool true);
          ]
      in
      check "compatibility capability"
        (match Schema_contracts.model_compatibility_decode value with
         | Ok decoded -> Json.equal value decoded
         | Error _ -> false))
    [ false; true ];
  (* "provider compaction policy is a typed setting" *)
  check "compaction native"
    (is_ok
       (Schema_contracts.provider_compaction_decode (json {|{"type":"native"}|})));
  check "compaction summary"
    (is_ok
       (Schema_contracts.provider_compaction_decode (json {|{"type":"summary"}|})));
  check "compaction rejects automatic"
    (is_error
       (Schema_contracts.provider_compaction_decode
          (json {|{"type":"automatic"}|})));
  (* "uses practical token limits for unknown models" *)
  let unknown = Models_catalog.empty_model "custom" "gpt-5.6" in
  check "unknown model context" (unknown.limit_context = 200_000);
  check "unknown model output" (unknown.limit_output = 32_000);
  (* "omits undefined realtime fields when encoded" *)
  check "realtime protocol only"
    (is_ok
       (Schema_contracts.model_realtime_decode
          (json {|{"protocol":"openai-realtime"}|})));
  check "realtime full"
    (is_ok
       (Schema_contracts.model_realtime_decode
          (json
             {|{"protocol":"openai-realtime","transports":["websocket"],"auth":"none"}|})));
  check "realtime auth rejects invalid"
    (is_error
       (Schema_contracts.model_realtime_decode
          (json {|{"protocol":"openai-realtime","auth":"invalid"}|})));

  (* ===== schema/test/session-error.test.ts ===== *)
  (* "exports one identified open envelope" *)
  check "session error identifier"
    (Schema_contracts.session_error_identifier = "Session.StructuredError");
  (* "round trips current and future error types through JSON" *)
  List.iter
    (fun text ->
      match Schema_contracts.session_error_decode (json text) with
      | Ok decoded -> check ("session error round trip " ^ text) (Json.equal (json text) decoded)
      | Error _ -> check ("session error decodes " ^ text) false)
    [
      {|{"type":"provider.rate-limit","message":"Slow down"}|};
      {|{"type":"provider.rate-limit","message":"Slow down","status":429,"response":{"body":"{\"error\":{}}"}}|};
      {|{"type":"provider.auth","message":"Authentication failed"}|};
      {|{"type":"provider.free-limit","message":"Free usage limit reached","status":429,"retryAfterMs":3600000}|};
      {|{"type":"provider.future-condition","message":"A future provider failure"}|};
      {|{"type":"unknown","message":"Unexpected"}|};
    ];
  (* "accepts future fields while exposing only the stable envelope" *)
  (match
     Schema_contracts.session_error_decode
       (json {|{"type":"provider.timeout","message":"Timeout","retryable":true}|})
   with
   | Ok decoded ->
       check_json "session error drops future fields"
         {|{"type":"provider.timeout","message":"Timeout"}|} decoded
   | Error _ -> check "session error future decodes" false);
  (* "rejects missing envelope fields" *)
  List.iter
    (fun text ->
      check ("session error rejects " ^ text)
        (is_error (Schema_contracts.session_error_decode (json text))))
    [
      {|{"type":"provider.auth"}|};
      {|{"message":"Missing type"}|};
      {|{"type":"provider.auth","message":"Failed","response":{}}|};
    ];
  (* "FinishReason is the closed normalized provider set" *)
  List.iter
    (fun reason ->
      check ("finish reason " ^ reason)
        (Schema_contracts.finish_reason_decode (Json.String reason) = Ok reason))
    [ "stop"; "length"; "tool-calls"; "content-filter"; "error"; "unknown" ];
  check "finish reason rejects other"
    (is_error (Schema_contracts.finish_reason_decode (Json.String "other")));

  (* ===== schema/test/session-terminal.test.ts ===== *)
  (* "failed steps only override the assistant finish for content
     filters" *)
  let failed =
    json
      {|{"sessionID":"ses_terminal","assistantMessageID":"msg_terminal","error":{"type":"provider.content-filter","message":"Blocked"}}|}
  in
  check "step failed plain"
    (is_ok (Schema_contracts.step_failed_decode failed));
  check "step failed content-filter"
    (is_ok
       (Schema_contracts.step_failed_decode
          (json
             {|{"sessionID":"ses_terminal","assistantMessageID":"msg_terminal","error":{"type":"provider.content-filter","message":"Blocked"},"finish":"content-filter","rawFinish":"SAFETY"}|})));
  check "step failed rejects stop"
    (is_error
       (Schema_contracts.step_failed_decode
          (json
             {|{"sessionID":"ses_terminal","assistantMessageID":"msg_terminal","error":{"type":"provider.content-filter","message":"Blocked"},"finish":"stop"}|})));

  (* ===== schema/test/go-refusal.test.ts ===== *)
  let go_body metadata =
    Json.to_string
      (Json.Object
         [
           ( "error",
             Json.Object
               [
                 ("type", Json.String "permission_error");
                 ("message", Json.String "…");
               ] );
           ("metadata", json metadata);
         ])
  in
  (* "reads the standing, when Go resumes and the action OpenCode
     Console offers" *)
  (match
     Schema_contracts.go_refusal_decode
       (Some
          (go_body
             {|{"workspace":"wrk_go","reason":"paused","resumesAt":"2027-01-10T00:00:00.000Z","action":{"kind":"resume","url":"https://opencode.ai/console/wrk_go/go"}}|}))
   with
   | Some refusal ->
       check "go workspace" (refusal.workspace = Some "wrk_go");
       check "go reason" (refusal.reason = Some "paused");
       check "go resumesAt"
         (refusal.resumes_at_ms = Some 1799539200000.);
       check "go action"
         (match refusal.action with
          | Some action ->
              action.kind = "resume"
              && action.url = "https://opencode.ai/console/wrk_go/go"
          | None -> false);
       check "go secondary absent" (refusal.secondary = None)
   | None -> check "go refusal decodes" false);
  (* "reads a usage limit's window, plan and both actions" *)
  (match
     Schema_contracts.go_refusal_decode
       (Some
          (go_body
             {|{"workspace":"wrk_go","limitName":"5 hour","product":"go","action":{"kind":"extra_usage","url":"https://opencode.ai/console/wrk_go/go"},"secondary":{"kind":"upgrade","url":"https://opencode.ai/console/wrk_go/go?upgrade=1"}}|}))
   with
   | Some refusal ->
       check "go limitName" (refusal.limit_name = Some "5 hour");
       check "go product" (refusal.product = Some "go");
       check "go secondary"
         (match refusal.secondary with
          | Some action ->
              action.kind = "upgrade"
              && action.url = "https://opencode.ai/console/wrk_go/go?upgrade=1"
          | None -> false)
   | None -> check "go usage refusal decodes" false);
  (* "reads an empty balance's source and its add balance action" *)
  (match
     Schema_contracts.go_refusal_decode
       (Some
          (go_body
             {|{"workspace":"wrk_go","source":"go_balance","action":{"kind":"add_balance","url":"https://opencode.ai/console/wrk_go/billing?credits=1"}}|}))
   with
   | Some refusal ->
       check "go source" (refusal.source = Some "go_balance");
       check "go add_balance"
         (match refusal.action with
          | Some action -> action.kind = "add_balance"
          | None -> false)
   | None -> check "go balance refusal decodes" false);
  (* "drops an unknown or malformed field and keeps the rest" *)
  (match
     Schema_contracts.go_refusal_decode
       (Some
          (go_body
             {|{"workspace":"wrk_go","reason":"later","resumesAt":"soon","action":{"kind":"teleport","url":"x"}}|}))
   with
   | Some refusal ->
       check "go malformed workspace kept" (refusal.workspace = Some "wrk_go");
       check "go malformed reason dropped" (refusal.reason = None);
       check "go malformed resumesAt dropped" (refusal.resumes_at_ms = None);
       check "go malformed action dropped" (refusal.action = None)
   | None -> check "go malformed decodes" false);
  (* "offers only actions that open OpenCode Console over HTTPS" *)
  let go_action_url url =
    match
      Schema_contracts.go_refusal_decode
        (Some
           (go_body
              (Json.to_string
                 (Json.Object
                    [
                      ("reason", Json.String "ended");
                      ( "action",
                        Json.Object
                          [
                            ("kind", Json.String "renew");
                            ("url", Json.String url);
                          ] );
                    ]))))
    with
    | Some refusal -> (
        match refusal.action with Some action -> Some action.url | None -> None)
    | None -> None
  in
  check "go console url"
    (go_action_url "https://opencode.ai/console/wrk_go/go?comeback=1"
     = Some "https://opencode.ai/console/wrk_go/go?comeback=1");
  check "go dev console url"
    (go_action_url "https://dev.opencode.ai/console/wrk_go/go"
     = Some "https://dev.opencode.ai/console/wrk_go/go");
  List.iter
    (fun url ->
      check ("go rejects url " ^ url) (go_action_url url = None))
    [
      "https://opencode.ai.example.com/go";
      "https://user:pass@opencode.ai/console/wrk_go/go";
      "http://opencode.ai/console/wrk_go/go";
      "javascript:alert(1)";
    ];
  (* "ignores bodies without metadata and workspace IDs that aren't one" *)
  check "go none body" (Schema_contracts.go_refusal_decode None = None);
  check "go not json"
    (Schema_contracts.go_refusal_decode (Some "not json") = None);
  check "go no metadata"
    (Schema_contracts.go_refusal_decode
       (Some {|{"error":{"message":"nope"}}|})
     = None);
  (match
     Schema_contracts.go_refusal_decode
       (Some (go_body {|{"workspace":"../../evil"}|}))
   with
   | Some refusal -> check "go evil workspace dropped" (refusal.workspace = None)
   | None -> check "go evil decodes" false);
  (* "GoRefusal.goPage links the workspace's Go page, or Console's own" *)
  check "go page workspace"
    (Schema_contracts.go_page (Some "wrk_go")
     = "https://opencode.ai/console/wrk_go/go");
  check "go page console"
    (Schema_contracts.go_page None = "https://opencode.ai/console/go");

  (* ===== server/test/server-info.test.ts ===== *)
  (* "lists non-internal interfaces of the bound family after loopback" *)
  check "connection urls"
    (Service.connection_urls "http://0.0.0.0:4096"
       ~interfaces:(fun () ->
         [
           ( "lo",
             [
               {
                 Service.address = "127.0.0.1";
                 family = "IPv4";
                 internal = true;
               };
             ] );
           ( "eth0",
             [
               {
                 Service.address = "10.0.0.2";
                 family = "IPv4";
                 internal = false;
               };
             ] );
         ])
       ()
     = [ "http://127.0.0.1:4096"; "http://10.0.0.2:4096" ]);
  (* "falls back to loopback when interface enumeration fails" *)
  let fail () = failwith "getifaddrs returned an error" in
  check "connection urls fallback v4"
    (Service.connection_urls "http://0.0.0.0:4096" ~interfaces:fail ()
     = [ "http://127.0.0.1:4096" ]);
  check "connection urls fallback v6"
    (Service.connection_urls "http://[::]:4096" ~requested_hostname:"::"
       ~interfaces:fail ()
     = [ "http://[::1]:4096" ]);

  (* ===== server/test/cors.test.ts ===== *)
  (* "custom origins extend the defaults without allowing other origins" *)
  let cors = [ "http://192.168.1.10:3001"; "https://example.com" ] in
  check "cors custom denied by default"
    (not
       (Service.is_allowed_cors_origin (Some "http://192.168.1.10:3001")));
  check "cors custom allowed"
    (Service.is_allowed_cors_origin ~cors (Some "http://192.168.1.10:3001"));
  check "cors example allowed"
    (Service.is_allowed_cors_origin ~cors (Some "https://example.com"));
  check "cors localhost allowed"
    (Service.is_allowed_cors_origin ~cors (Some "http://localhost:3001"));
  check "cors opencode allowed"
    (Service.is_allowed_cors_origin ~cors (Some "https://app.opencode.ai"));
  check "cors absent allowed" (Service.is_allowed_cors_origin ~cors None);
  check "cors wrong port denied"
    (not (Service.is_allowed_cors_origin ~cors (Some "http://192.168.1.10:3002")));
  check "cors evil subdomain denied"
    (not
       (Service.is_allowed_cors_origin ~cors
          (Some "https://example.com.evil.test")));
  check "cors http example denied"
    (not (Service.is_allowed_cors_origin ~cors (Some "http://example.com")));
  check "cors null denied"
    (not (Service.is_allowed_cors_origin ~cors (Some "null")));
  (* "PTY origin checks use the same allowlist and retain same-host access" *)
  let cors = [ "http://192.168.1.10:3001" ] in
  check "request origin denied by default"
    (not
       (Service.is_allowed_request_origin
          (Some "http://192.168.1.10:3001")
          (Some "192.168.1.10:1029")));
  check "request origin custom allowed"
    (Service.is_allowed_request_origin ~cors
       (Some "http://192.168.1.10:3001")
       (Some "192.168.1.10:1029"));
  check "request origin same host"
    (Service.is_allowed_request_origin ~cors
       (Some "http://192.168.1.10:1029")
       (Some "192.168.1.10:1029"));
  check "request origin wrong port"
    (not
       (Service.is_allowed_request_origin ~cors
          (Some "http://192.168.1.10:3002")
          (Some "192.168.1.10:1029")));

  (* ===== server/test/options.test.ts ===== *)
  (* "accepts ephemeral port zero" *)
  check "options port zero"
    (is_ok (Service.decode_server_options (json {|{"port":0}|})));
  (* "rejects ports outside the valid range" *)
  check "options port negative"
    (is_error (Service.decode_server_options (json {|{"port":-1}|})));
  check "options port too large"
    (is_error (Service.decode_server_options (json {|{"port":65536}|})));
  (* "accepts optional app metadata" *)
  (match
     Service.decode_server_options
       (json {|{"app":{"name":"sdk","version":"1.2.3","channel":"beta"}}|})
   with
   | Ok options ->
       check "options app name" (options.app_name = Some "sdk");
       check "options app version" (options.app_version = Some "1.2.3");
       check "options app channel" (options.app_channel = Some "beta")
   | Error _ -> check "options app decodes" false);
  (* "accepts durable event persistence configuration" *)
  (match Service.decode_server_options (json {|{"events":{"persist":true}}|}) with
   | Ok options -> check "options events persist" (options.events_persist = Some true)
   | Error _ -> check "options events decodes" false);
  (* "accepts an optional CORS allowlist" *)
  (match Service.decode_server_options (json "{}") with
   | Ok options -> check "options cors absent" (options.cors = None)
   | Error _ -> check "options empty decodes" false);
  (match Service.decode_server_options (json {|{"cors":[]}|}) with
   | Ok options -> check "options cors empty" (options.cors = Some [])
   | Error _ -> check "options cors empty decodes" false);
  (match
     Service.decode_server_options
       (json {|{"cors":["http://192.168.1.10:3001","https://example.com"]}|})
   with
   | Ok options ->
       check "options cors list"
         (options.cors
          = Some [ "http://192.168.1.10:3001"; "https://example.com" ])
   | Error _ -> check "options cors decodes" false);
  check "options cors string rejected"
    (is_error
       (Service.decode_server_options
          (json {|{"cors":"http://192.168.1.10:3001"}|})));

  (* ===== server/test/auth.test.ts ===== *)
  let config password =
    { Server_auth.password; username = "opencode" }
  in
  (* "accepts only the fixed opencode username" *)
  check "auth opencode user"
    (Server_auth.authorized ~username:"opencode" ~password:"secret"
       (config (Some "secret")));
  check "auth custom user rejected"
    (not
       (Server_auth.authorized ~username:"custom" ~password:"secret"
          (config (Some "secret"))));
  (* "session tokens do not expire, resist tampering, and are revoked
     by changing the password" *)
  let now = 1_800_000_000_000 in
  let secret = config (Some "secret") in
  let token =
    match Server_auth.issue_session secret ~now_ms:now with
    | Some token -> token
    | None -> failwith "expected session token"
  in
  check "session verifies" (Server_auth.verify_session token secret);
  check "session authorizes"
    (Server_auth.authorized ~username:"opencode" ~password:token secret);
  let past =
    match
      Server_auth.issue_session secret
        ~now_ms:(now - ((Server_auth.session_cookie_seconds + 60) * 1000))
    with
    | Some token -> token
    | None -> failwith "expected past session token"
  in
  check "past session stamp"
    (int_of_string (List.hd (String.split_on_char '.' past)) * 1000 < now);
  check "past session still verifies" (Server_auth.verify_session past secret);
  check "past session authorizes"
    (Server_auth.authorized ~username:"opencode" ~password:past secret);
  check "session revoked by rotation"
    (not (Server_auth.verify_session past (config (Some "rotated"))));
  check "session tampered"
    (not (Server_auth.verify_session (token ^ "x") secret));
  let parts = String.split_on_char '.' token in
  check "session stamp value"
    (int_of_string (List.hd parts)
     = now / 1000 + Server_auth.session_cookie_seconds);
  check "session stamp tampered"
    (not
       (Server_auth.verify_session
          (string_of_int (int_of_string (List.hd parts) + 1)
          ^ "." ^ List.nth parts 1)
          secret));
  check "session no password"
    (Server_auth.issue_session (config None) ~now_ms:now = None);
  (* "file tickets are scoped to one path, expire, resist tampering,
     and never pass as sessions" *)
  let path = "gpu:~/clip.mp4" in
  let ticket, expires =
    match Server_auth.issue_file_ticket secret ~path ~now_ms:now with
    | Some issued -> issued
    | None -> failwith "expected file ticket"
  in
  check "file ticket expiry"
    (expires = (now / 1000 + Server_auth.file_ticket_ttl_seconds) * 1000);
  check "file ticket verifies"
    (Server_auth.verify_file_ticket ticket ~path secret ~now_ms:now);
  check "file ticket wrong path"
    (not
       (Server_auth.verify_file_ticket ticket ~path:"gpu:~/other.mp4" secret
          ~now_ms:now));
  check "file ticket expired"
    (not (Server_auth.verify_file_ticket ticket ~path secret ~now_ms:expires));
  check "file ticket tampered"
    (not
       (Server_auth.verify_file_ticket (ticket ^ "x") ~path secret ~now_ms:now));
  let parts = String.split_on_char '.' ticket in
  check "file ticket stamp tampered"
    (not
       (Server_auth.verify_file_ticket
          (string_of_int (int_of_string (List.hd parts) + 1)
          ^ "." ^ List.nth parts 1)
          ~path secret ~now_ms:now));
  check "file ticket revoked"
    (not
       (Server_auth.verify_file_ticket ticket ~path (config (Some "rotated"))
          ~now_ms:now));
  check "file ticket not session"
    (not (Server_auth.verify_session ticket secret));
  check "file ticket does not authorize"
    (not
       (Server_auth.authorized ~username:"opencode" ~password:ticket secret));
  check "session not file ticket"
    (not (Server_auth.verify_file_ticket token ~path secret ~now_ms:now));
  check "file ticket no password"
    (Server_auth.issue_file_ticket (config None) ~path ~now_ms:now = None);
  (* "empty passwords disable auth consistently and non-canonical
     expiry strings are rejected" *)
  let empty = config (Some "") in
  check "empty password not required" (not (Server_auth.required empty));
  check "empty password not authorized"
    (not (Server_auth.authorized ~username:"opencode" ~password:"" empty));
  check "empty password no session"
    (Server_auth.issue_session empty ~now_ms:now = None);
  check "empty password verify false"
    (not (Server_auth.verify_session "1.abc" empty));
  check "empty password no ticket"
    (Server_auth.issue_file_ticket empty ~path:"gpu:~/a.png" ~now_ms:now = None);
  check "empty password ticket verify false"
    (not
       (Server_auth.verify_file_ticket "1.abc" ~path:"gpu:~/a.png" empty
          ~now_ms:now));
  let session_parts = String.split_on_char '.' token in
  let file_parts = String.split_on_char '.' ticket in
  List.iter
    (fun stamp ->
      check ("session non-canonical stamp " ^ stamp)
        (not
           (Server_auth.verify_session
              (stamp ^ "." ^ List.nth session_parts 1)
              secret)))
    [
      " " ^ List.hd session_parts;
      "+" ^ List.hd session_parts;
      Printf.sprintf "0x%x" (int_of_string (List.hd session_parts));
    ];
  List.iter
    (fun stamp ->
      check ("file non-canonical stamp " ^ stamp)
        (not
           (Server_auth.verify_file_ticket
              (stamp ^ "." ^ List.nth file_parts 1)
              ~path secret ~now_ms:now)))
    [ " " ^ List.hd file_parts; "+" ^ List.hd file_parts ];

  (* ===== server/test/handler-policy.test.ts ===== *)
  (* "yieldable session errors preserve the handler failure policy" *)
  let response = Server_handlers.session_not_found "ses_test" in
  check "handler session not found status" (response.status = 404);
  check_json "handler session not found body"
    {|{"_tag":"SessionNotFoundError","sessionID":"ses_test","message":"Session not found: ses_test"}|}
    (json response.body);
  (* "message decode policy preserves its reference and log
     annotations" (envelope half) *)
  let response = Server_handlers.unknown_error () in
  check "handler unknown status" (response.status = 500);
  let body = json response.body in
  check "handler unknown tag"
    (Json.find "_tag" body = Some (Json.String "UnknownError"));
  check "handler unknown message"
    (Json.find "message" body
     = Some
         (Json.String
            "Unexpected server error. Check server logs for details."));
  (match Json.find "ref" body with
   | Some (Json.String ref) ->
       check "handler unknown ref shape"
         (String.length ref = 12
          && String.sub ref 0 4 = "err_"
          && String.for_all
               (fun c ->
                 (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
               (String.sub ref 4 8))
   | _ -> check "handler unknown ref present" false);

  (* ===== server/test/request-site.test.ts ===== *)
  (* "RequestSite rejects duplicate slashes, case/percent-encoding
     variants, and traversal into artifact views without throwing" *)
  let cross_site_nav =
    [
      ("sec-fetch-site", "cross-site");
      ("sec-fetch-mode", "navigate");
      ("sec-fetch-dest", "document");
    ]
  in
  let rejected url =
    Service.request_site_rejected ~url ~headers:cross_site_nav ()
  in
  check "request site duplicate slashes"
    (rejected "//api/experimental/machine/file/read");
  check "request site triple slashes" (rejected "///api//path");
  check "request site case variant" (rejected "/API/path");
  check "request site percent variant" (rejected "/%61pi/path");
  check "request site semicolon" (rejected "/api;foo=1");
  check "request site traversal"
    (rejected "/api/fs/read/../../../api/experimental/artifacts/art_1/view/");
  check "request site authority not api" (not (rejected "//a:b/api/info"));
  check "request site artifact view allowed"
    (not (rejected "/api/experimental/artifacts/art_1/view/"));
  (* decision half of "rejects API navigations and calls from other
     sites while other clients pass" *)
  let check_site name ~url ~headers expected =
    check name (Service.request_site_rejected ~url ~headers () = expected)
  in
  check_site "request site native client" ~url:"/api/fs/read/page.html"
    ~headers:[] false;
  check_site "request site same-origin navigate"
    ~url:"/api/fs/read/page.html"
    ~headers:
      [
        ("sec-fetch-site", "same-origin");
        ("sec-fetch-mode", "navigate");
        ("sec-fetch-dest", "document");
      ]
    false;
  check_site "request site cross-site navigate" ~url:"/api/fs/read/page.html"
    ~headers:cross_site_nav true;
  check_site "request site same-site navigate" ~url:"/api/fs/read/page.html"
    ~headers:
      [
        ("sec-fetch-site", "same-site");
        ("sec-fetch-mode", "navigate");
        ("sec-fetch-dest", "document");
      ]
    true;
  check_site "request site cross-site cors allowed origin"
    ~url:"/api/fs/read/page.html"
    ~headers:
      [
        ("sec-fetch-site", "cross-site");
        ("sec-fetch-mode", "cors");
        ("origin", "https://app.opencode.ai");
      ]
    false;
  check_site "request site cross-site cors denied origin"
    ~url:"/api/fs/read/page.html"
    ~headers:
      [
        ("sec-fetch-site", "cross-site");
        ("sec-fetch-mode", "cors");
        ("origin", "https://example.com");
      ]
    true;
  check_site "request site cross-site no-cors media no origin"
    ~url:"/api/fs/read/page.html"
    ~headers:
      [
        ("sec-fetch-site", "cross-site");
        ("sec-fetch-mode", "no-cors");
        ("sec-fetch-dest", "video");
      ]
    false;

  print_endline "test_ut_server ok"
