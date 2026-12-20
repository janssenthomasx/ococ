(* Oracle for the wellknown differential: runs the REAL
   lib/wellknown.ml + lib/json.ml against scripted HTTP/KV/env
   and prints the same canonical trace as the SLA harness. *)

let log = ref []
let publish_count = ref 0

let add_log s = log := !log @ [ s ]

let headers_canon headers =
  "[" ^ String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) headers) ^ "]"

(* scripted HTTP: url -> response queue *)
let http_table : (string * (int * string, string) result list ref) list ref = ref []

let http_get ~url ~headers =
  add_log (Printf.sprintf "get(%s,%s)" url (headers_canon headers));
  match List.assoc_opt url !http_table with
  | Some q -> (
      match !q with
      | r :: rest ->
          q := rest;
          r
      | [] -> Error "no scripted response")
  | None -> Error "no scripted response"

let kv_table : (string * Json.t) list ref = ref []

let kv_get key =
  add_log (Printf.sprintf "kv_get(%s)" key);
  List.assoc_opt key !kv_table

let kv_set key value =
  add_log (Printf.sprintf "kv_set(%s,%s)" key (Json.to_string value));
  kv_table := (key, value) :: List.remove_assoc key !kv_table

let kv_remove key =
  add_log (Printf.sprintf "kv_remove(%s)" key);
  kv_table := List.remove_assoc key !kv_table

let publish () =
  incr publish_count;
  add_log "publish"

let env_table = [ ("WK_TOKEN", "tok-1"); ("WK_HOST", "envhost") ]

let () =
  List.iter (fun (k, v) -> Unix.putenv k v) env_table;
  List.iter
    (fun k -> try Unix.putenv k "" with _ -> ())
    [ "WK_MISSING" ];
  (* remove WK_MISSING entirely: putenv "" leaves it set-but-empty;
     use a name that is never set for the missing case *)
  ()

let http : Wellknown.http = { get = http_get }
let kv : Wellknown.kv = { get = kv_get; set = kv_set; remove = kv_remove }

let svc = Wellknown.make_service ~http ~kv ~publish

let script url responses =
  http_table := (url, ref responses) :: List.remove_assoc url !http_table

let seed_kv key json_text =
  match Json.parse json_text with
  | Ok v -> kv_table := (key, v) :: List.remove_assoc key !kv_table
  | Error e -> failwith ("seed parse: " ^ Json.error_to_string e)

let reset () =
  http_table := [];
  kv_table := [];
  log := [];
  publish_count := 0;
  Hashtbl.clear svc.Wellknown.cache

(* canon *)

let opt_canon f = function None -> "-" | Some v -> f v

let auth_canon (a : Wellknown.auth) =
  Printf.sprintf "cmd=[%s]:env=%s" (String.concat "," a.command) a.env

let remote_canon (r : Wellknown.remote_config) =
  Printf.sprintf "%s:headers=%s" r.url
    (opt_canon headers_canon r.headers)

let manifest_canon (m : Wellknown.manifest) =
  Printf.sprintf "m(auth=%s,config=%s,remote=%s)"
    (opt_canon auth_canon m.auth)
    (opt_canon Json.to_string m.config)
    (opt_canon remote_canon m.remote_config)

let entry_canon (e : Wellknown.entry) =
  Printf.sprintf "e(%s,%s,%s)" e.origin e.integration_id
    (manifest_canon e.manifest)

let entries_canon entries =
  "[" ^ String.concat ";" (List.map entry_canon entries) ^ "]"

let configs_canon configs =
  "[" ^ String.concat ";" (List.map Json.to_string configs) ^ "]"

let kv_canon () =
  let sorted =
    List.sort (fun (a, _) (b, _) -> String.compare a b) !kv_table
  in
  "["
  ^ String.concat ";"
      (List.map (fun (k, v) -> k ^ "=" ^ Json.to_string v) sorted)
  ^ "]"

let state_canon () =
  Printf.sprintf "cache=%s kv=%s pub=%d log=[%s]"
    (entries_canon (Wellknown.snapshot svc))
    (kv_canon ()) !publish_count (String.concat ";" !log)

let step label result =
  Printf.printf "S %s :: %s :: %s\n" label result (state_canon ())

let result_entry = function
  | Ok e -> "ok(" ^ entry_canon e ^ ")"
  | Error e -> "err(" ^ e ^ ")"

let result_manifest = function
  | Ok m -> "ok(" ^ manifest_canon m ^ ")"
  | Error e -> "err(" ^ e ^ ")"

let result_configs = function
  | Ok cs -> "ok(" ^ configs_canon cs ^ ")"
  | Error e -> "err(" ^ e ^ ")"

let full_manifest =
  {|{"auth":{"command":["wk","login"],"env":"WK_TOKEN"},"config":{"theme":"dark","n":3},"remote_config":{"url":"https://cfg.example/{env:WK_HOST}/c.json","headers":{"x-key":"{env:WK_TOKEN}","x-static":"s1"}}}|}

let auth_only = {|{"auth":{"command":["wk","login"],"env":"WK_TOKEN"}}|}
let no_auth = {|{"config":{"a":1}}|}

let () =
  (* inspect variants *)
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, full_manifest) ];
  step "inspect-full"
    (result_manifest (Wellknown.inspect http "https://a.example/"));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (404, "nope") ];
  step "inspect-404"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (199, "{}") ];
  step "inspect-199"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Error "connection refused" ];
  step "inspect-transport"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, "{") ];
  step "inspect-parse-brace"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "{\"a\":}") ];
  step "inspect-parse-value"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, "[1,2") ];
  step "inspect-parse-array"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, "\"abc") ];
  step "inspect-parse-string"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, "tru") ];
  step "inspect-parse-literal"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, "{bad}") ];
  step "inspect-parse-key"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, "01") ];
  step "inspect-parse-trailing"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "{\"a\":1,}") ];
  step "inspect-trailing-comma"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "// c\n{\"a\":/*x*/1}") ];
  step "inspect-comments"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "\xef\xbb\xbf{\"a\":1}") ];
  step "inspect-bom"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "\"a\\q\"") ];
  step "inspect-bad-escape"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "\"\\u00zz\"") ];
  step "inspect-bad-unicode"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "\"\\ud83d\\ude00\"") ];
  step "inspect-surrogate-pair"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "\"\\ud83dx\"") ];
  step "inspect-lone-surrogate"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, "1e") ];
  step "inspect-bad-number"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  let deep =
    String.make 600 '[' ^ "1" ^ String.make 600 ']'
  in
  script "https://a.example/.well-known/opencode" [ Ok (200, deep) ];
  step "inspect-deep"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "\"a\x01b\"") ];
  step "inspect-control"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "/* never") ];
  step "inspect-comment-unterminated"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  (* manifest shape variants *)
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "{\"auth\":{\"command\":[\"x\"]}}") ];
  step "shape-auth-no-env"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "{\"auth\":{\"command\":[1],\"env\":\"E\"}}") ];
  step "shape-auth-bad-command"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "{\"auth\":\"x\"}") ];
  step "shape-auth-nonobject"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "{\"config\":null}") ];
  step "shape-config-null"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "{\"config\":[1]}") ];
  step "shape-config-array"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "{\"remote_config\":{\"headers\":{}}}") ];
  step "shape-remote-no-url"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok
        ( 200,
          "{\"remote_config\":{\"url\":\"u\",\"headers\":{\"a\":1}}}" )
    ];
  step "shape-remote-bad-header"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, "[1]") ];
  step "shape-top-array"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "{\"auth\":{\"command\":[],\"env\":\"\"}}") ];
  step "shape-auth-empty"
    (result_manifest (Wellknown.inspect http "https://a.example"));
  (* resolve *)
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, no_auth) ];
  step "resolve-embedded"
    (result_configs
       (Wellknown.resolve http ~origin:"https://a.example" ~variables:[] ()));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, full_manifest) ];
  script "https://cfg.example/envhost/c.json"
    [ Ok (200, "{\"config\":{\"remote\":true},\"other\":1}") ];
  step "resolve-remote-config-key"
    (result_configs
       (Wellknown.resolve http ~origin:"https://a.example" ~variables:[] ()));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, full_manifest) ];
  script "https://cfg.example/envhost/c.json"
    [ Ok (200, "{\"plain\":1}") ];
  step "resolve-remote-whole"
    (result_configs
       (Wellknown.resolve http ~origin:"https://a.example"
          ~variables:[ ("WK_HOST", "varhost") ] ()));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, full_manifest) ];
  script "https://cfg.example/varhost/c.json" [ Ok (200, "[1]") ];
  step "resolve-remote-array"
    (result_configs
       (Wellknown.resolve http ~origin:"https://a.example"
          ~variables:[ ("WK_HOST", "varhost") ] ()));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, full_manifest) ];
  script "https://cfg.example/envhost/c.json" [ Ok (500, "boom") ];
  step "resolve-remote-500"
    (result_configs
       (Wellknown.resolve http ~origin:"https://a.example" ~variables:[] ()));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Ok
        ( 200,
          "{\"remote_config\":{\"url\":\"https://h/{env:WK_NOPE}X{env:}Y{env:WK_TOKEN\"}}"
        )
    ];
  script "https://h/X{env:}Y{env:WK_TOKEN" [ Ok (200, "{\"k\":1}") ];
  step "resolve-substitute-edges"
    (result_configs
       (Wellknown.resolve http ~origin:"https://a.example" ~variables:[] ()));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (503, "x") ];
  step "resolve-inspect-fails"
    (result_configs
       (Wellknown.resolve http ~origin:"https://a.example" ~variables:[] ()));
  (* service: add *)
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, full_manifest) ];
  step "add-ok" (result_entry (Wellknown.add svc "https://a.example/"));
  step "add-again" (result_entry (Wellknown.add svc "https://a.example"));
  step "origins-after-add"
    ("[" ^ String.concat "," (Wellknown.origins svc) ^ "]");
  step "entries-cached" (entries_canon (Wellknown.entries svc));
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, no_auth) ];
  step "add-no-auth" (result_entry (Wellknown.add svc "https://a.example"));
  reset ();
  script "https://a.example/.well-known/opencode"
    [ Error "down" ];
  step "add-unreachable" (result_entry (Wellknown.add svc "https://a.example"));
  reset ();
  seed_kv "wellknown:manifest:https://a.example" auth_only;
  script "https://a.example/.well-known/opencode" [ Error "down" ];
  step "add-fallback-manifest"
    (result_entry (Wellknown.add svc "https://a.example"));
  (* entries / refresh *)
  reset ();
  seed_kv "wellknown:sources" "[\"https://b.example\",\"https://a.example\"]";
  script "https://b.example/.well-known/opencode" [ Ok (200, auth_only) ];
  script "https://a.example/.well-known/opencode" [ Ok (200, no_auth) ];
  step "entries-two" (entries_canon (Wellknown.entries svc));
  step "entries-cached-again" (entries_canon (Wellknown.entries svc));
  step "refresh-order-quirk"
    (string_of_bool (Wellknown.refresh svc));
  step "refresh-unchanged" (string_of_bool (Wellknown.refresh svc));
  script "https://b.example/.well-known/opencode"
    [ Ok (200, "{\"auth\":{\"command\":[\"new\"],\"env\":\"E2\"}}") ];
  step "refresh-changed" (string_of_bool (Wellknown.refresh svc));
  reset ();
  seed_kv "wellknown:sources" "[\"https://a.example\",\"https://b.example\"]";
  script "https://a.example/.well-known/opencode" [ Ok (200, auth_only) ];
  script "https://b.example/.well-known/opencode" [ Ok (200, no_auth) ];
  step "entries-sorted" (entries_canon (Wellknown.entries svc));
  step "refresh-sorted-unchanged" (string_of_bool (Wellknown.refresh svc));
  script "https://a.example/.well-known/opencode"
    [ Ok (200, "{\"config\":{\"z\":9}}") ];
  step "refresh-sorted-changed" (string_of_bool (Wellknown.refresh svc));
  reset ();
  step "refresh-no-origins" (string_of_bool (Wellknown.refresh svc));
  reset ();
  seed_kv "wellknown:sources" "[\"https://a.example\"]";
  script "https://a.example/.well-known/opencode" [ Error "down" ];
  step "entries-unreachable" (entries_canon (Wellknown.entries svc));
  reset ();
  seed_kv "wellknown:sources" "[1]";
  step "origins-bad-json"
    ("[" ^ String.concat "," (Wellknown.origins svc) ^ "]");
  (* remove *)
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, full_manifest) ];
  ignore (Wellknown.add svc "https://a.example");
  Wellknown.remove svc "https://a.example/";
  step "remove" "done";
  Wellknown.remove svc "https://ghost.example";
  step "remove-ghost" "done";
  (* resolve_service + cached *)
  reset ();
  script "https://a.example/.well-known/opencode" [ Ok (200, full_manifest) ];
  script "https://cfg.example/envhost/c.json"
    [ Ok (200, "{\"config\":{\"r\":1}}") ];
  let entry =
    match Wellknown.add svc "https://a.example" with
    | Ok e -> e
    | Error e -> failwith e
  in
  step "resolve-service"
    (result_configs (Wellknown.resolve_service svc entry []));
  step "cached" (configs_canon (Wellknown.cached svc "https://a.example"));
  Wellknown.clear_cached svc "https://a.example";
  step "cached-cleared" (configs_canon (Wellknown.cached svc "https://a.example"));
  seed_kv "wellknown:config:https://a.example" "[{\"a\":1},2]";
  step "cached-mixed" (configs_canon (Wellknown.cached svc "https://a.example"));
  seed_kv "wellknown:config:https://a.example" "{\"a\":1}";
  step "cached-nonarray"
    (configs_canon (Wellknown.cached svc "https://a.example"));
  (* hostname *)
  List.iter
    (fun o ->
      Printf.printf "H %s -> %s\n" o (Wellknown.hostname_of_origin o))
    [
      "https://example.com/path";
      "http://a.b:8080/x";
      "example.com";
      "https://";
      "";
      "a:b";
      "https://h?x";
      "https://h#f";
      "https://h:443";
      "ftp://files.example/a/b";
    ];
  print_endline "END"
