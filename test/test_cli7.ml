(* cli7: config entry-level deep validation (commands/plugins/
   identities/references/enterprise), full Config.Info encode for
   debug config, api payload error shape. All shapes verified live
   against the original v2.5.1 debug config / api commands. *)

open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_cli7: " ^ name)

let parse text =
  match Json.parse text with
  | Ok value -> value
  | Error _ -> failwith "test_cli7: bad fixture json"

let normalized text = fst (Config_load.normalize_legacy (parse text))

let field name value = Json.find name value

let () =
  (* commands: invalid entry drops whole, unknown keys stripped,
     empty collection kept *)
  let doc =
    normalized
      {|{"commands":{"bad":{"description":1},"good":{"template":"hi","bogus":1},"typed":{"template":"hi","subagent":"yes"},"model":{"template":"hi","model":"noslash"}}}|}
  in
  check "commands kept"
    (field "commands" doc
     = Some
         (parse {|{"good":{"template":"hi"}}|}));
  let doc = normalized {|{"commands":{"a":{"template":2}}}|} in
  check "commands empty kept"
    (field "commands" doc = Some (Json.Object []));
  (* plugins: only string / {package, options?} survive *)
  let doc =
    normalized
      {|{"plugins":[123,{"package":1},{"options":{}},{"package":"p","options":"no"},{"package":"p","options":{"x":1},"extra":2},"ok"]}|}
  in
  check "plugins filtered"
    (field "plugins" doc
     = Some (parse {|[{"package":"p","options":{"x":1}},"ok"]|}));
  let doc = normalized {|{"plugins":[123]}|} in
  check "plugins empty kept" (field "plugins" doc = Some (Json.Array []));
  (* identities: oidc/command entry validation *)
  let doc =
    normalized
      {|{"identities":{"a":{"type":"oidc","name":"n"},"b":{"type":"bogus","name":"n"},"c":{"type":"command","name":"n","command":["ls"],"extra":1},"d":{"type":"oidc","name":"n","issuer":"i","client_id":"c","callback_port":99999},"e":{"type":"oidc","name":"n","issuer":"i","client_id":"c","token":"bogus"}}}|}
  in
  check "identities filtered"
    (field "identities" doc
     = Some
         (parse
            {|{"c":{"type":"command","name":"n","command":["ls"]}}|}));
  (* references: Git wins over Local, invalid drops, empty kept *)
  let doc =
    normalized
      {|{"references":{"l":{"path":"/tmp","repository":"x"},"g":{"repository":"r","hidden":"yes"},"s":"/p","bad":123}}|}
  in
  check "references union"
    (field "references" doc
     = Some (parse {|{"l":{"repository":"x"},"s":"/p"}|}));
  let doc = normalized {|{"references":{"r":123}}|} in
  check "references empty kept"
    (field "references" doc = Some (Json.Object []));
  (* enterprise: invalid url drops whole, extra stripped *)
  let doc = normalized {|{"enterprise":{"url":1,"extra":2}}|} in
  check "enterprise dropped" (field "enterprise" doc = None);
  let doc = normalized {|{"enterprise":{"url":"https://e","extra":2}}|} in
  check "enterprise stripped"
    (field "enterprise" doc = Some (parse {|{"url":"https://e"}|}));
  (* full info encode in schema order, explicit model form *)
  let info =
    match
      Config.decode
        (normalized
           {|{"shell":"/bin/bash","model":"opencode/muse-ember-1.1-free","username":"u","commands":{"a":{"template":"hi"}},"plugins":[],"experimental":{"todo":true}}|})
    with
    | Ok (info, _) -> info
    | Error _ -> failwith "test_cli7: decode"
  in
  check "info encode"
    (Json.to_string (Config.info_to_json info)
     = {|{"shell":"/bin/bash","model":{"providerID":"opencode","model":"muse-ember-1.1-free"},"username":"u","commands":{"a":{"template":"hi"}},"plugins":[],"experimental":{"todo":true}}|});
  (* api payload errors: message first, kind Payload *)
  let request body : Http_server.request =
    { method_ = "POST"; path = "/api/session"; query = []; headers = []; body }
  in
  (match Server_handlers.parse_body (request "{bad") with
   | Error response ->
       check "payload invalid json"
         (response.Http_server.status = 400
         && response.body
            = {|{"_tag":"InvalidRequestError","message":"Expected a valid JSON body","kind":"Payload"}|})
   | Ok _ -> failwith "test_cli7: invalid json accepted");
  (match Server_handlers.parse_body (request "[1]") with
   | Error response ->
       check "payload non-object"
         (response.body
          = {|{"_tag":"InvalidRequestError","message":"Expected object","kind":"Payload"}|})
   | Ok _ -> failwith "test_cli7: array body accepted");
  print_endline "test_cli7 ok"
