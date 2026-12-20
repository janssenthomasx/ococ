(* Differential oracle for protocol: runs the real lib/protocol.ml
   and prints one line per case; the SLA harness mirrors it. *)
open Protocol

let show_params params =
  String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) params)

let show_route i r =
  Printf.printf "r:%d:%s|%s|%s|%s|%s\n" i r.group r.method_ r.operation r.path
    (if r.experimental then "exp" else "std")

let () =
  Printf.printf "routes=%d\n" (List.length routes);
  List.iteri show_route routes;
  Printf.printf "patterns=%d\n" (List.length string_patterns);
  List.iteri (fun i p -> Printf.printf "p:%d:%s\n" i p) string_patterns;
  let find_cases =
    [
      "agent.list";
      "experimental.artifacts.list";
      "artifacts.list";
      "experimental.config.update";
      "config.update";
      "experimental.flag.get";
      "session.form.create";
      "no.such.op";
      "";
    ]
  in
  List.iter
    (fun op ->
      match find_operation op with
      | Some r ->
          Printf.printf "f:%s=%s|%s|%s\n" op r.group r.method_ r.path
      | None -> Printf.printf "f:%s=none\n" op)
    find_cases;
  let group_cases =
    [ "server.agent"; "server.session"; "server.experimental"; "server.nope"; "" ]
  in
  List.iter
    (fun g ->
      let rs = routes_in_group g in
      Printf.printf "g:%s=%d:%s\n" g (List.length rs)
        (String.concat "," (List.map (fun r -> r.operation) rs)))
    group_cases;
  let split_cases = [ ""; "/"; "/a/b"; "a//b/"; "///"; "/api/agent/:agentID"; "a" ] in
  List.iter
    (fun p ->
      Printf.printf "s:%s=[%s]\n" p (String.concat ";" (split_path p)))
    split_cases;
  let template_cases =
    [
      ("/api/agent", "/api/agent");
      ("/api/agent/:agentID", "/api/agent/a1");
      ("/api/agent/:agentID", "/api/agent");
      ("/api/agent", "/api/agent/extra");
      ("/api/experimental/artifacts/:artifactID/view/*", "/api/experimental/artifacts/x/view/a/b/c");
      ("/api/experimental/artifacts/:artifactID/view/*", "/api/experimental/artifacts/x/view");
      ("/*", "/anything/here");
      ("/*", "");
      ("/*", "/");
      ("/a/*/b", "/a/*/b");
      ("/a/*/b", "/a/x/b");
      ("/a/:/b", "/a/zzz/b");
      ("/a/:x/:y", "/a/1/2");
      ("", "");
      ("", "/a");
      ("/a", "");
      ("/a/:x", "/a/");
      ("/A", "/a");
    ]
  in
  List.iter
    (fun (t, p) ->
      match match_template t p with
      | Some params -> Printf.printf "m:%s|%s=ok:%s\n" t p (show_params params)
      | None -> Printf.printf "m:%s|%s=none\n" t p)
    template_cases;
  let route_cases =
    [
      ("GET", "/api/agent");
      ("GET", "/api/agent/abc");
      ("POST", "/api/agent");
      ("GET", "/api/agent/abc?x=1&y=2");
      ("GET", "/api/agent/abc?");
      ("GET", "?/api/agent");
      ("DELETE", "/api/experimental/artifacts/id9");
      ("GET", "/api/experimental/artifacts/id9/view/deep/path");
      ("PATCH", "/api/experimental/config");
      ("GET", "/api/experimental/flag");
      ("GET", "/api/nope");
      ("get", "/api/agent");
      ("GET", "/api/session/s1/form/f2/reply");
      ("POST", "/api/session/s1/form/f2/reply");
      ("GET", "/api/agent//");
      ("GET", "api/agent");
    ]
  in
  List.iter
    (fun (m, p) ->
      match match_route ~method_:m ~path:p with
      | Some (r, params) ->
          Printf.printf "mr:%s %s=%s:%s\n" m p r.operation (show_params params)
      | None -> Printf.printf "mr:%s %s=none\n" m p)
    route_cases;
  Printf.printf "session_events=%d\n" (List.length session_event_types);
  List.iteri (fun i t -> Printf.printf "se:%d:%s\n" i t) session_event_types;
  Printf.printf "other_events=%d\n" (List.length other_event_types);
  List.iteri (fun i t -> Printf.printf "oe:%d:%s\n" i t) other_event_types;
  Printf.printf "durable_events=%d\n" (List.length durable_event_types);
  List.iteri (fun i t -> Printf.printf "de:%d:%s\n" i t) durable_event_types;
  Printf.printf "event_types=%d\n" (List.length event_types);
  let durable_cases =
    [
      "session.created";
      "session.usage.updated";
      "session.text.delta";
      "session.reasoning.delta";
      "session.tool.input.delta";
      "session.tool.progress";
      "session.compaction.delta";
      "worktree.resolved";
      "worktree.updated";
      "session.deleted";
      "bogus";
      "";
    ]
  in
  List.iter
    (fun t ->
      Printf.printf "d:%s=%s/%d\n" t
        (if is_durable_event_type t then "true" else "false")
        (durable_version t))
    durable_cases;
  let version_cases =
    [
      "session.deleted";
      "session.forked";
      "session.instructions.updated";
      "session.tool.success";
      "session.tool.failed";
      "session.created";
      "bogus";
    ]
  in
  List.iter (fun t -> Printf.printf "v:%s=%d\n" t (durable_version t)) version_cases;
  let event_cases =
    [
      "session.created";
      "server.connected";
      "rpc.foo";
      "rpc.";
      "rpc";
      "rpcx.y";
      "RPC.foo";
      "bogus";
      "";
      "session.status";
    ]
  in
  List.iter
    (fun t ->
      Printf.printf "e:%s=%s\n" t (if is_event_type t then "true" else "false"))
    event_cases;
  Printf.printf "errors=%d\n" (List.length errors);
  List.iter (fun (n, s) -> Printf.printf "er:%s=%d\n" n s) errors;
  let status_cases =
    [ "SessionNotFoundError"; "WorktreeError"; "VcsInitNotSupportedError"; "NopeError"; "" ]
  in
  List.iter
    (fun n ->
      match error_status n with
      | Some s -> Printf.printf "es:%s=%d\n" n s
      | None -> Printf.printf "es:%s=none\n" n)
    status_cases
