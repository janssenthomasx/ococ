open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par31: " ^ name)

let parse text =
  match Json.parse text with Ok value -> value | Error _ -> failwith text

let normalize text = Config_load.normalize_legacy (parse text)

let has_diag diagnostics kind path =
  List.exists
    (fun (d : Config.diagnostic) -> d.kind = kind && d.path = path)
    diagnostics

let () =
  (* --- wildcard: UTF-16 code units, no backtracking blowup --- *)
  check "wildcard ? is one BMP char"
    (Permission.wildcard_match "\xe4\xb8\xad" "?");
  check "wildcard ? is not one astral char"
    (not (Permission.wildcard_match "\xf0\x9f\x98\x80" "?"));
  check "wildcard ?? is one astral char"
    (Permission.wildcard_match "\xf0\x9f\x98\x80" "??");
  check "wildcard kelvin folds to k"
    (Permission.wildcard_match ~ignore_case:true "\xe2\x84\xaa" "k");
  check "wildcard trailing space star"
    (Permission.wildcard_match "git" "git *"
     && Permission.wildcard_match "git status" "git *"
     && not (Permission.wildcard_match "gitx" "git *"));
  check "wildcard adversarial pattern terminates"
    (not
       (Permission.wildcard_match
          (String.make 60 'a')
          "*a*a*a*a*a*a*a*a*a*b"));
  (* --- expand_home: path.join normalization --- *)
  check "expand ~/ is home"
    (Permission.expand_home ~home:"/home/u" "~/" = "/home/u");
  check "expand $HOME/ is home"
    (Permission.expand_home ~home:"/home/u" "$HOME/" = "/home/u");
  check "expand .. pops"
    (Permission.expand_home ~home:"/home/u" "~/../etc/*" = "/home/etc/*");
  check "expand root home no double slash"
    (Permission.expand_home ~home:"/" "~/x" = "/x");
  check "expand dot and dup slash"
    (Permission.expand_home ~home:"/home/u/" "~//./x" = "/home/u/x");
  (* --- site whitespace --- *)
  check "site CR is not a host char"
    (Permission.site "https://opencode.ai\r.evil.com/"
     = [ "https://opencode.ai\r.evil.com/" ]);
  check "site origin pair"
    (Permission.site "https://opencode.ai/path"
     = [ "https://opencode.ai"; "https://opencode.ai/*" ]);
  (* --- resolve_pending: answered once, always cascades --- *)
  let req id save =
    Permission.make_request ~id ~session_id:"ses_1" ~action:"read"
      ~resources:[ "src/a.ml" ] ~save ()
  in
  check "register a" (Permission.register_pending (req "per_par31a" [ "src/*" ]));
  check "register b" (Permission.register_pending (req "per_par31b" [ "src/*" ]));
  check "resolve always"
    (Permission.resolve_pending ~request_id:"per_par31a"
       ~reply:Permission.Always ());
  check "pending empty after cascade" (Permission.pending_requests () = []);
  check "second resolve rejected"
    (not
       (Permission.resolve_pending ~request_id:"per_par31a"
          ~reply:Permission.Reject ()));
  check "find answered is none" (Permission.find_pending "per_par31b" = None);
  (* --- store: saved dedup, required never saves --- *)
  let policy = Permission.from_rules [ [] ] in
  let store = Permission.create_store ~policy in
  let ask_req id required =
    Permission.make_request ~id ~session_id:"ses_1" ~action:"read"
      ~resources:[ "src/a.ml" ] ~save:[ "src/*"; "src/*" ] ~required ()
  in
  ignore (Permission.ask store (ask_req "per_par31c" false));
  ignore
    (Permission.reply store ~request_id:"per_par31c"
       ~reply:Permission.Always ());
  check "saved deduped" (store.Permission.saved = [ ("read", "src/*") ]);
  let store2 = Permission.create_store ~policy in
  ignore (Permission.ask store2 (ask_req "per_par31d" true));
  ignore
    (Permission.reply store2 ~request_id:"per_par31d"
       ~reply:Permission.Always ());
  check "required does not save" (store2.Permission.saved = []);
  (* --- config: empty collections survive --- *)
  let normalized, _ = normalize {|{"permissions":[],"policies":[],"plugin":[]}|} in
  check "empty permissions kept"
    (Json.find "permissions" normalized = Some (Json.Array []));
  check "empty policies kept"
    (Json.find "policies" normalized = Some (Json.Array []));
  check "empty plugins kept"
    (Json.find "plugins" normalized = Some (Json.Array []));
  let normalized, diagnostics =
    normalize
      {|{"permissions":[{"action":"read","resource":"*","effect":"bogus","extra":1},{"action":"read","resource":"*","effect":"allow","extra":1}]}|}
  in
  check "all-invalid rule diag"
    (has_diag diagnostics Config.Invalid [ "permissions"; "0" ]);
  check "rule unknown keys stripped"
    (Json.find "permissions" normalized
     = Some
         (Json.Array
            [
              Json.Object
                [
                  ("action", Json.String "read");
                  ("resource", Json.String "*");
                  ("effect", Json.String "allow");
                ];
            ]));
  (* --- config: JS integer key order in legacy permission --- *)
  let normalized, _ =
    normalize {|{"permission":{"shell":{"*":"allow","2":"deny"}}}|}
  in
  (match Json.find "permissions" normalized with
   | Some (Json.Array [ first; second ]) ->
       check "integer resource key first"
         (Json.find "resource" first = Some (Json.String "2")
          && Json.find "resource" second = Some (Json.String "*"))
   | _ -> failwith "par31: integer key order shape");
  (* --- config: legacy agent native permissions go to body --- *)
  let normalized, _ =
    normalize
      {|{"agent":{"x":{"permission":{"read":"deny"},"permissions":[{"action":"read","resource":"*","effect":"allow"}]}}}|}
  in
  (match Json.find "agents" normalized with
   | Some agents -> (
       match Json.find "x" agents with
       | Some agent ->
           check "legacy agent rules only from permission"
             (match Json.find "permissions" agent with
              | Some (Json.Array [ rule ]) ->
                  Json.find "effect" rule = Some (Json.String "deny")
              | _ -> false);
           check "legacy permissions key in request body"
             (match Json.find "request" agent with
              | Some request -> (
                  match Json.find "body" request with
                  | Some body -> Json.find "permissions" body <> None
                  | None -> false)
              | None -> false)
       | None -> failwith "par31: agent x missing")
   | None -> failwith "par31: agents missing");
  (* --- config: atomic fields drop whole, canonical durations --- *)
  let normalized, diagnostics =
    normalize
      {|{"media":{"image":{"auto_resize":"yes","max_height":100}},"tool_output":{"max_lines":-1,"max_bytes":10},"warming":{"interval":"4 minutes","duration":"30 minutes"},"enterprise":{"url":5},"experimental":{"bogus_key":true,"location_idle_timeout":"2 hours"}}|}
  in
  check "media dropped whole" (Json.find "media" normalized = None);
  check "media diag at field"
    (has_diag diagnostics Config.Invalid [ "media" ]);
  check "tool_output dropped whole"
    (Json.find "tool_output" normalized = None);
  check "enterprise diag at field"
    (has_diag diagnostics Config.Invalid [ "enterprise" ]);
  (match Json.find "warming" normalized with
   | Some warming ->
       check "warming canonical millis"
         (Json.find "interval" warming
          = Some (Json.String "240000 millis")
          && Json.find "duration" warming
             = Some (Json.String "1800000 millis"))
   | None -> failwith "par31: warming missing");
  (match Json.find "experimental" normalized with
   | Some experimental ->
       check "experimental unknown stripped"
         (Json.find "bogus_key" experimental = None);
       check "idle timeout canonical"
         (Json.find "location_idle_timeout" experimental
          = Some (Json.String "7200000 millis"))
   | None -> failwith "par31: experimental missing");
  (* --- config: compaction buffer/keep validation --- *)
  let normalized, diagnostics =
    normalize
      {|{"compaction":{"buffer":"0.5%","keep":{"tokens":-1},"auto":true}}|}
  in
  check "buffer percent diag"
    (has_diag diagnostics Config.Invalid [ "compaction"; "buffer" ]);
  check "keep tokens diag"
    (has_diag diagnostics Config.Invalid
       [ "compaction"; "keep"; "tokens" ]);
  (match Json.find "compaction" normalized with
   | Some compaction ->
       check "compaction siblings stay"
         (Json.find "auto" compaction = Some (Json.Bool true)
          && Json.find "buffer" compaction = None
          && Json.find "keep" compaction = None)
   | None -> failwith "par31: compaction missing");
  (* --- config: scalar diagnostic wording --- *)
  (match Config.decode (parse {|{"shell":5,"share":"bogus"}|}) with
   | Ok (_, diagnostics) ->
       check "scalar diag wording"
         (List.for_all
            (fun (d : Config.diagnostic) ->
              d.message = "skipped malformed recognized value")
            diagnostics
          && List.length diagnostics = 2)
   | Error _ -> failwith "par31: decode shell");
  print_endline "test_par31 ok"

let field json path =
  List.fold_left
    (fun acc key -> match acc with Some value -> Json.find key value | None -> None)
    (Some json) path

(* --- config audit round 2 --- *)
let () =
  (* merge_map native non-object diagnosed; empty legacy map present *)
  let json, diags =
    normalize {|{"reference":{"a":"x"},"references":"bad"}|}
  in
  check "merge-map native diag" (has_diag diags Config.Invalid [ "references" ]);
  check "merge-map keeps legacy" (field json [ "references"; "a" ] = Some (Json.String "x"));
  let json, _ = normalize {|{"reference":{}}|} in
  check "empty reference present" (field json [ "references" ] = Some (Json.Object []));
  (* agent/mode conflict *)
  let _, diags =
    normalize
      {|{"agent":{"a":{"description":"x"}},"mode":{"a":{"description":"y"}}}|}
  in
  check "agent-mode conflict" (has_diag diags Config.Conflict [ "agents"; "a" ]);
  (* legacy command bad model: model dropped, command kept, no invalid *)
  let json, diags =
    normalize {|{"command":{"c":{"template":"t","model":"noslash"}}}|}
  in
  check "legacy command kept"
    (field json [ "commands"; "c"; "template" ] = Some (Json.String "t"));
  check "legacy command model dropped"
    (field json [ "commands"; "c"; "model" ] = None);
  check "legacy command unsupported diag"
    (has_diag diags Config.Unsupported [ "command"; "c"; "model" ]);
  (* native permissions non-array with legacy tools *)
  let _, diags = normalize {|{"tools":{"bash":true},"permissions":"x"}|} in
  check "native permissions diag" (has_diag diags Config.Invalid [ "permissions" ]);
  let _, diags = normalize {|{"plugin":["pkg"],"plugins":"x"}|} in
  check "native plugins diag" (has_diag diags Config.Invalid [ "plugins" ]);
  (* enabled_providers non-array still denies *)
  let json, diags = normalize {|{"enabled_providers":"x"}|} in
  check "enabled non-array diag"
    (has_diag diags Config.Invalid [ "enabled_providers" ]);
  check "enabled non-array deny"
    (match field json [ "policies" ] with
     | Some (Json.Array [ Json.Object policy ]) ->
         List.assoc_opt "effect" policy = Some (Json.String "deny")
     | _ -> false);
  (* policies non-array diagnosed *)
  let _, diags = normalize {|{"policies":"x"}|} in
  check "policies non-array diag" (has_diag diags Config.Invalid [ "policies" ]);
  (* skills index *)
  let _, diags = normalize {|{"skills":{"paths":[123]}}|} in
  check "skills index diag"
    (has_diag diags Config.Invalid [ "skills"; "paths"; "0" ]);
  let _, diags = normalize {|{"skills":{"paths":"x"}}|} in
  check "skills paths diag" (has_diag diags Config.Invalid [ "skills"; "paths" ]);
  (* explicit variant invalid: whole model invalid *)
  let json, diags =
    normalize {|{"model":{"providerID":"a","model":"b","variant":""}}|}
  in
  check "bad variant model dropped" (field json [ "model" ] = None);
  check "bad variant diag" (has_diag diags Config.Invalid [ "model" ]);
  (* native agent providerID not renamed; top model renamed *)
  let json, _ =
    normalize {|{"agents":{"a":{"model":"azure-cognitive-services/x"}}}|}
  in
  check "agent provider not renamed"
    (field json [ "agents"; "a"; "model"; "providerID" ]
     = Some (Json.String "azure-cognitive-services"));
  let json, _ = normalize {|{"model":"azure-cognitive-services/x"}|} in
  check "top model renamed"
    (field json [ "model"; "providerID" ] = Some (Json.String "azure"));
  (* mcp_timeout without mcp *)
  let json, _ = normalize {|{"experimental":{"mcp_timeout":100}}|} in
  check "mcp_timeout creates mcp"
    (field json [ "mcp"; "timeout"; "catalog" ] = Some (Json.Number "100")
     && field json [ "mcp"; "timeout"; "execution" ]
        = Some (Json.Number "100"));
  let json, diags = normalize {|{"experimental":{"mcp_timeout":"x"},"mcp":{}}|} in
  check "mcp_timeout invalid diag"
    (has_diag diags Config.Invalid [ "experimental"; "mcp_timeout" ]);
  check "mcp_timeout consumed"
    (field json [ "experimental"; "mcp_timeout" ] = None);
  let json, _ =
    normalize
      {|{"experimental":{"mcp_timeout":100},"mcp":{"timeout":{"startup":5}}}|}
  in
  check "mcp_timeout fills catalog"
    (field json [ "mcp"; "timeout"; "catalog" ] = Some (Json.Number "100"));
  let _, diags =
    normalize
      {|{"experimental":{"mcp_timeout":100},"mcp":{"timeout":{"execution":200}}}|}
  in
  check "mcp_timeout execution conflict"
    (has_diag diags Config.Conflict [ "mcp"; "timeout"; "execution" ]);
  (* mcp server invalid *)
  let _, diags = normalize {|{"mcp":{"servers":{"a":123}}}|} in
  check "mcp server diag"
    (has_diag diags Config.Invalid [ "mcp"; "servers"; "a" ]);
  let _, diags = normalize {|{"mcp":{"servers":"x"}}|} in
  check "mcp servers diag" (has_diag diags Config.Invalid [ "mcp"; "servers" ])
