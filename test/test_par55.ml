open Ocaml_opencode_lib

let check name cond = if not cond then failwith name

let request ?(method_ = "GET") ?(headers = []) ?(body = "") path =
  let path, query = Http_server.split_target path in
  {
    Http_server.method_;
    path = Http_server.percent_decode_path path;
    query;
    headers;
    body;
  }

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub hay i ln = needle || go (i + 1))
  in
  go 0

let () =
  (* percent-encoded path decodes before routing *)
  check "percent path" (Http_server.percent_decode_path "/api/%69nfo" = "/api/info");
  (* Basic with tab separator *)
  let basic =
    "Basic\t" ^ Server_auth.base64url_encode "opencode:secret"
  in
  (* base64url of this credential has no +/ so it decodes as basic *)
  check "basic tab"
    (Http_server.authorized ~password:"secret"
       (request ~headers:[ ("authorization", basic) ] "/api/info"));
  (* cookie auth is port-scoped *)
  Http_server.set_server_port 18256;
  let token =
    Option.get
      (Server_auth.issue_session
         { Server_auth.password = Some "secret"; username = "opencode" }
         ~now_ms:1_700_000_000_000)
  in
  check "cookie auth"
    (Http_server.authorized ~password:"secret"
       (request
          ~headers:[ ("cookie", "opencode_session_18256=" ^ token) ]
          "/api/info"));
  check "cookie wrong port"
    (not
       (Http_server.authorized ~password:"secret"
          (request
             ~headers:[ ("cookie", "opencode_session_9999=" ^ token) ]
             "/api/info")));
  (* preflight without request-headers echoes empty allow-headers *)
  let preflight =
    Http_server.handle
      ~handler:(fun _ _ _ -> None)
      (request ~method_:"OPTIONS"
         ~headers:[ ("origin", "http://localhost:3000") ]
         "/api/info")
  in
  check "preflight allow-headers empty"
    (List.assoc_opt "access-control-allow-headers" preflight.headers
     = Some "");
  check "preflight vary"
    (List.assoc_opt "vary" preflight.headers = Some "Origin");
  (* SSE types: server.connected is not a subscribable type *)
  check "sse invalid server.connected"
    (Server_sse.invalid_types [ "server.connected" ]
     = [ "server.connected" ]);
  let sse_error =
    Server_sse.invalid_types_response (request "/api/event?types=bogus")
  in
  check "sse error kind" (contains sse_error.body "\"kind\":\"Query\"");
  check "sse error expected" (contains sse_error.body "location.shutdown");
  (* location validation + fs.write content-type exemption via handle *)
  let handler _ _ _ =
    Some { Http_server.status = 200; headers = []; body = "{}" }
  in
  let located =
    Http_server.handle ~password:"secret" ~handler
      (request
         ~headers:
           [
             ( "authorization",
               "Basic " ^ Server_auth.base64url_encode "opencode:secret" );
           ]
         "/api/model?location[directory]=/nonexistent-par55")
  in
  check "location 404" (located.status = 404);
  check "location tag" (contains located.body "LocationNotFoundError");
  (* builtin commands include automation *)
  check "automation command"
    (List.mem_assoc "automation" Server_seed.builtin_commands);
  (* agent builtins carry browser deny + explore description *)
  let agents =
    Agent.list
      (Agent.apply_config ~home:"/tmp"
         (Agent.registry_of (Agent.builtins ~home:"/tmp" ()))
         Config.empty)
  in
  check "browser deny all"
    (List.for_all
       (fun (agent : Agent.info) ->
         List.exists
           (fun (rule : Permission.rule) ->
             rule.action = "browser" && rule.effect = Permission.Deny)
           agent.permissions)
       agents);
  let explore =
    List.find (fun (agent : Agent.info) -> agent.id = "explore") agents
  in
  check "explore description"
    (match explore.description with
     | Some text -> contains text "Fast agent specialized"
     | None -> false);
  print_endline "test_par55 ok"
