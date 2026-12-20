(* Differential oracle for the usage_limits crate: prints the
   canonical lines usage_limits_harness.sla prints, computed
   from lib/usage_limits.ml with the same injected facts
   (credential result, URL-keyed HTTP script, refresh log,
   clock). An unscripted URL is the transport error
   "unscripted url: <url>" on both sides. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let bits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let optbits = function Some f -> bits f | None -> "-"
let optesc = function Some s -> esc s | None -> "-"
let bool_str b = if b then "true" else "false"
let line s = print_endline s

let meter_dump (m : Usage_limits.meter) =
  Printf.sprintf "%s,%s,%d" (bits m.percent)
    (if m.limited then "limited" else "ok")
    m.resets_at

let model_dump (m : Usage_limits.budget_model) =
  Printf.sprintf "%s,%s,%s,%s" (esc m.provider_id) (esc m.model_id)
    (esc m.name) (optbits m.spent)

let budget_dump (b : Usage_limits.budget) =
  Printf.sprintf
    "%s|%s|%s|%s|%s|%s|models=%d[%s]|vendors=%d[%s]|ipa=%s|picked=%s|shared=%s|resets=%d"
    (esc b.id) (bits b.limit) (bits b.spent) (esc b.scope) (esc b.per)
    (esc b.coverage) (List.length b.models)
    (String.concat ";" (List.map model_dump b.models))
    (List.length b.vendors)
    (String.concat ";" (List.map esc b.vendors))
    (optbits b.input_price_at_least) (bool_str b.picked) (bool_str b.shared)
    b.resets_at

let headers_dump headers =
  String.concat ";" (List.map (fun (n, v) -> esc n ^ "=" ^ esc v) headers)

let jtag = function
  | Json.Null -> "null"
  | Json.Bool b -> "bool:" ^ bool_str b
  | Json.Number raw -> "num:" ^ esc raw
  | Json.String s -> "str:" ^ esc s
  | Json.Array items -> "arr:" ^ string_of_int (List.length items)
  | Json.Object fields -> "obj:" ^ string_of_int (List.length fields)

let meta_dump fields =
  String.concat ";" (List.map (fun (k, v) -> esc k ^ ":" ^ jtag v) fields)

let ann_dump announced =
  let pairs =
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) announced []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  Printf.sprintf "%d[%s]" (List.length pairs)
    (String.concat ";"
       (List.map (fun (k, v) -> esc k ^ "=" ^ string_of_int v) pairs))

(* ---- construction helpers ---- *)

let mfs key value = (key, Json.String value)
let mfn key raw = (key, Json.Number raw)

let script_ok url status body = (url, Ok (status, body))
let script_err url error = (url, Error error)

type rig = {
  service : Usage_limits.service;
  credential : (Credential.value option, string) result ref;
  now_ms : int ref;
  calls : (string * (string * string) list) list ref;
  refresh_log : string list ref;
}

let make_rig ~credential ~script ~now_ms =
  let credential_ref = ref credential in
  let now_ref = ref now_ms in
  let calls = ref [] in
  let refresh_log = ref [] in
  let http : Usage_limits.http =
    {
      get =
        (fun ~url ~headers ->
          calls := !calls @ [ (url, headers) ];
          match List.assoc_opt url script with
          | Some result -> result
          | None -> Error ("unscripted url: " ^ url));
    }
  in
  let service =
    Usage_limits.make_service
      ~credential:(fun () -> !credential_ref)
      ~http
      ~refresh:(fun name -> refresh_log := !refresh_log @ [ name ])
      ~now_ms:(fun () -> !now_ref)
  in
  { service; credential = credential_ref; now_ms = now_ref; calls; refresh_log }

let key_rig ~key ~metadata ~script ~now_ms =
  make_rig
    ~credential:(Ok (Some (Credential.Key { key; metadata })))
    ~script ~now_ms

(* ---- probe runners ---- *)

let origin_probe url =
  line (Printf.sprintf "origin|%s|%s" (esc url) (esc (Usage_limits.origin_of url)))

let date_probe text =
  let r =
    match Identity.parse_iso8601_ms text with
    | Some v -> string_of_int v
    | None -> "-"
  in
  line (Printf.sprintf "date|%s|%s" (esc text) r)

let server_probe label metadata =
  line (Printf.sprintf "server|%s|%s" label (esc (Connect.console_server metadata)))

let headers_probe label access metadata =
  line
    (Printf.sprintf "headers|%s|%s" label
       (headers_dump (Connect.console_headers ~access ~metadata)))

let cred_probe label credential =
  line
    (Printf.sprintf "cred|%s|access=%s|meta=%s" label
       (esc (Usage_limits.access_of credential))
       (meta_dump (Usage_limits.metadata_of credential)))

let budget_probe label body =
  let out =
    match Json.parse body with
    | Ok v -> (
        match Usage_limits.budget_of_json v with
        | Some b -> "|" ^ budget_dump b
        | None -> "|-")
    | Error _ -> "|parse-"
  in
  line ("budget|" ^ label ^ out)

let meter_probe label body =
  let out =
    match Json.parse body with
    | Ok v -> (
        match Usage_limits.meter_of_json v with
        | Some m -> "|" ^ meter_dump m
        | None -> "|-")
    | Error _ -> "|parse-"
  in
  line ("meter|" ^ label ^ out)

let get_probe label rig =
  (match Usage_limits.get rig.service with
   | Error e ->
       line (Printf.sprintf "get|%s|err|%s|%s" label (esc e.tag) (esc e.message))
   | Ok None -> line (Printf.sprintf "get|%s|none" label)
   | Ok (Some info) ->
       let go =
         match info.go with
         | Some g ->
             String.concat ";"
               [ meter_dump g.rolling; meter_dump g.weekly; meter_dump g.monthly ]
         | None -> "-"
       in
       line
         (Printf.sprintf "get|%s|info|ws=%s|name=%s|url=%s|go=%s|budgets=%d"
            label (esc info.workspace_id) (optesc info.workspace_name)
            (esc info.usage_url) go (List.length info.budgets));
       List.iteri
         (fun i b ->
           line (Printf.sprintf "gbudget|%s|%d|%s" label i (budget_dump b)))
         info.budgets);
  line (Printf.sprintf "calls|%s|%d" label (List.length !(rig.calls)));
  List.iteri
    (fun i (url, headers) ->
      line
        (Printf.sprintf "call|%s|%d|%s|%s" label i (esc url)
           (headers_dump headers)))
    !(rig.calls);
  line
    (Printf.sprintf "refresh|%s|%d[%s]" label (List.length !(rig.refresh_log))
       (String.concat ";" (List.map esc !(rig.refresh_log))));
  line (Printf.sprintf "ann|%s|%s" label (ann_dump rig.service.announced))

let budget_body_full =
  "[{\"ruleID\":\"r1\",\"limitDollars\":100.5,\"spentDollars\":25.25,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[{\"providerID\":\"anthropic\",\"modelID\":\"claude-x\",\"name\":\"Claude X\",\"spentDollars\":10.5},{\"providerID\":\"openai\",\"modelID\":\"gpt-y\",\"name\":\"GPT Y\"}],\"vendors\":[{\"name\":\"Anthropic\"},{\"name\":\"OpenAI\"}],\"inputPriceAtLeast\":3.5,\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}]"

let budget_body_two =
  "[{\"ruleID\":\"r1\",\"limitDollars\":100.5,\"spentDollars\":25.25,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[{\"providerID\":\"anthropic\",\"modelID\":\"claude-x\",\"name\":\"Claude X\",\"spentDollars\":10.5}],\"vendors\":[{\"name\":\"Anthropic\"}],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"},{\"ruleID\":\"r2\",\"limitDollars\":0,\"spentDollars\":-0,\"scope\":\"combined\",\"per\":\"model\",\"coverage\":\"models\",\"models\":[],\"vendors\":[],\"inputPriceAtLeast\":0.125,\"picked\":false,\"shared\":true,\"resetsAt\":\"2027-01-01T00:00:00+02:00\"}]"

let go_body_full =
  "{\"usage\":{\"rolling\":{\"status\":\"ok\",\"percent\":42.5,\"resetsAt\":\"2026-12-20T20:00:00Z\"},\"weekly\":{\"status\":\"rate-limited\",\"percent\":100,\"resetsAt\":\"2026-12-22T00:00:00.500+01:00\"},\"monthly\":{\"status\":\"ok\",\"percent\":-0,\"resetsAt\":\"2027-01-01T00:00:00Z\"}}}"

let () =
  (* ---- origin_of ---- *)
  List.iter origin_probe
    [
      "";
      "https://opencode.ai/console";
      "https://opencode.ai";
      "https://opencode.ai/";
      "http://a.b:8080/x/y";
      "a/b";
      "a";
      "/";
      "//x/y";
      "//x";
      "https://";
      "https:///path";
      "x://";
      "://a/b";
      "https://a.b/c?d/e";
      "ftp://h";
      "a//b/c";
      "https://user@host/p";
      "https://host/p//q";
      "///";
      "http:/one";
      "http://h:80";
      "a:b/c/d";
    ];

  (* ---- parse_iso8601_ms ---- *)
  List.iter date_probe
    [
      "2026-12-20T19:46:24Z";
      "2026-12-20T19:46:24";
      "2026-12-20 19:46:24.123Z";
      "2026-12-20T19:46:24.1Z";
      "2026-12-20T19:46:24.12Z";
      "2026-12-20T19:46:24.1234Z";
      "2026-12-20T19:46:24.1239Z";
      "2026-12-20T19:46:24.Z";
      "2026-12-20T19:46:24.";
      "2026-12-20T19:46:24.000Z";
      "2026-12-20T19:46:24.9999999Z";
      "2026-12-20T19:46:24+05:30";
      "2026-12-20T19:46:24-05:00";
      "2026-12-20T19:46:24+0530";
      "2026-12-20T19:46:24+05";
      "2026-12-20T19:46:24+5:30";
      "2026-12-20T19:46:24+123";
      "2026-12-20T19:46:24+1234";
      "2026-12-20T19:46:24+12345";
      "2026-12-20T19:46:24+12:34:56";
      "2026-12-20T19:46:24+:1234";
      "2026-12-20T19:46:24+::12";
      "2026-12-20T19:46:24+1";
      "2026-12-20T19:46:24+12";
      "2026-12-20T19:46:24+1a:00";
      "2026-12-20T19:46:24+ab:cd";
      "2026-12-20T19:46:24z";
      "2026-12-20T19:46:24Zz";
      "2026-12-20T19:46:24UTC";
      "2026-12-20T19:46:24+00:00";
      "2026-12-20T19:46:24-00:30";
      "2026-12-20T19:46:24+24:00";
      "2026-12-20T19:46:24-23:59";
      "2026-12-20T19:46:24.5+05:30";
      "2026-12-20T19:46:24+1_:00";
      "2026-12-20T19:46:24+0x10";
      "2026-13-40T25:61:61Z";
      "2026-00-00T00:00:00Z";
      "2026-02-29T00:00:00Z";
      "2024-02-29T12:00:00Z";
      "0001-01-01T00:00:00Z";
      "0000-01-01T00:00:00Z";
      "-100-01-01T00:00:00Z";
      "-001-03-01T00:00:00Z";
      "9999-12-31T23:59:59.999Z";
      "2026X12X20X19X46X24Z";
      "2026-1-20T19:46:24Z";
      "2026-12-2T19:46:24Z";
      "20261220T194624Z";
      "2026-12-20T19:46:2";
      "0x26-12-20T19:46:24Z";
      "2_26-12-20T19:46:24Z";
      "_026-12-20T19:46:24Z";
      "+026-12-20T19:46:24Z";
      "2026-+1-20T19:46:24Z";
      "2026--1-20T19:46:24Z";
      "2026-0x-20T19:46:24Z";
      "1970-01-01T00:00:00Z";
      "1969-12-31T23:59:59Z";
      "2026-12-20t19:46:24Z";
      "2026-12-20T19:46:24+05:60";
      "2026-12-20T19:46:24-00:00";
      "2026-12-20T19:46:24.5Zjunk";
    ];

  (* ---- console_server ---- *)
  server_probe "empty" [];
  server_probe "custom" [ mfs "server" "https://example.com/console" ];
  server_probe "nonstring" [ mfn "server" "42" ];
  server_probe "legacy" [ mfs "server" "https://console.opencode.ai" ];
  server_probe "legacy-path" [ mfs "server" "https://console.opencode.ai/x/y" ];
  server_probe "legacy-slash" [ mfs "server" "https://console.opencode.ai/" ];
  server_probe "legacy-evil" [ mfs "server" "https://console.opencode.aievil.com" ];
  server_probe "legacy-dot" [ mfs "server" "https://console.opencode.ai.evil.com/" ];
  server_probe "empty-string" [ mfs "server" "" ];
  server_probe "dup-first"
    [ mfs "server" "https://first.example"; mfs "server" "https://console.opencode.ai" ];
  server_probe "dup-legacy-first"
    [ mfs "server" "https://console.opencode.ai"; mfs "server" "https://second.example" ];
  server_probe "other-key" [ mfs "orgID" "ws1" ];
  server_probe "trailing-slash" [ mfs "server" "http://localhost:8080/console/" ];

  (* ---- console_headers ---- *)
  headers_probe "plain" "tok123" [];
  headers_probe "org" "tok123" [ mfs "orgID" "ws1" ];
  headers_probe "org-number" "tok123" [ mfn "orgID" "42" ];
  headers_probe "org-dup" "tok123" [ mfs "orgID" "wsFirst"; mfs "orgID" "wsSecond" ];
  headers_probe "empty-access" "" [ mfs "orgID" "ws1" ];
  headers_probe "org-empty" "tok123" [ mfs "orgID" "" ];

  (* ---- credential mirrors ---- *)
  cred_probe "key-meta"
    (Credential.Key { key = "key-1"; metadata = Some [ mfs "orgID" "ws1"; mfn "n" "3" ] });
  cred_probe "key-nometa" (Credential.Key { key = "key-2"; metadata = None });
  cred_probe "oauth"
    (Credential.OAuth
       {
         method_id = "m";
         refresh = "r";
         access = "acc-1";
         expires = 0;
         metadata = Some [ ("flag", Json.Bool true) ];
       });
  cred_probe "external"
    (Credential.External
       { method_id = "m"; metadata = Some [ ("arr", Json.Array []) ] });
  cred_probe "external-nometa"
    (Credential.External { method_id = "m"; metadata = None });

  (* ---- budget_of_json ---- *)
  budget_probe "full"
    "{\"ruleID\":\"r1\",\"limitDollars\":100.5,\"spentDollars\":25.25,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[{\"providerID\":\"anthropic\",\"modelID\":\"claude-x\",\"name\":\"Claude X\",\"spentDollars\":10.5},{\"providerID\":\"openai\",\"modelID\":\"gpt-y\",\"name\":\"GPT Y\"}],\"vendors\":[{\"name\":\"Anthropic\"},{\"name\":\"OpenAI\"}],\"inputPriceAtLeast\":3.5,\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "minimal"
    "{\"ruleID\":\"r0\",\"limitDollars\":0,\"spentDollars\":0,\"scope\":\"combined\",\"per\":\"model\",\"coverage\":\"models\",\"models\":[],\"vendors\":[],\"picked\":false,\"shared\":true,\"resetsAt\":\"2027-01-01T00:00:00+02:00\"}";
  budget_probe "ipa-inf"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"inputPriceAtLeast\":1e999,\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "ipa-string"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"inputPriceAtLeast\":\"3\",\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "ipa-negzero"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"inputPriceAtLeast\":-0,\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "model-spent-inf"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[{\"providerID\":\"p\",\"modelID\":\"m\",\"name\":\"n\",\"spentDollars\":1e999}],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "model-missing-name"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[{\"providerID\":\"p\",\"modelID\":\"m\"}],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "model-nonobject"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[\"x\"],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "model-provider-number"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[{\"providerID\":7,\"modelID\":\"m\",\"name\":\"n\"}],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "models-nonarray"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":{},\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "models-missing"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "vendor-missing-name"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[{\"id\":\"v\"}],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "vendor-nonobject"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[3],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "vendors-missing"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "scope-case"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"Each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "per-bad"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"all\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "coverage-bad"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"some\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "limit-inf"
    "{\"ruleID\":\"r1\",\"limitDollars\":1e999,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "limit-string"
    "{\"ruleID\":\"r1\",\"limitDollars\":\"5\",\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "spent-negzero"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":-0.0,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "spent-longdecimal"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":0.30000000000000004,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "limit-tiny"
    "{\"ruleID\":\"r1\",\"limitDollars\":1e-999,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "limit-exp"
    "{\"ruleID\":\"r1\",\"limitDollars\":2.5e3,\"spentDollars\":1.25E-2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "limit-big"
    "{\"ruleID\":\"r1\",\"limitDollars\":123456789.123456789,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "picked-missing"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "picked-string"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":\"true\",\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "resets-bad"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"tomorrow\"}";
  budget_probe "resets-number"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":123}";
  budget_probe "ruleid-missing"
    "{\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "ruleid-number"
    "{\"ruleID\":9,\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "extra-fields"
    "{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\",\"zzz\":{\"deep\":[1,2,3]},\"note\":\"hi\"}";
  budget_probe "top-array" "[]";
  budget_probe "top-string" "\"x\"";
  budget_probe "top-null" "null";
  budget_probe "top-number" "42";
  budget_probe "dup-keys"
    "{\"ruleID\":\"first\",\"ruleID\":\"second\",\"limitDollars\":1,\"limitDollars\":2,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "jsonc"
    "{// comment\n\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\",}";
  budget_probe "unicode-name"
    "{\"ruleID\":\"r\\u00e9\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[{\"providerID\":\"p\",\"modelID\":\"m\",\"name\":\"caf\\u00e9 \\\"x\\\" \\\\ \\n\"}],\"vendors\":[{\"name\":\"\\u4e2d\\u6587\"}],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\"}";
  budget_probe "bad-json" "{\"ruleID\":}";
  budget_probe "trailing-junk" "{\"ruleID\":\"r1\"} junk";
  budget_probe "empty-body" "";

  (* ---- meter_of_json ---- *)
  meter_probe "ok" "{\"status\":\"ok\",\"percent\":42.5,\"resetsAt\":\"2026-12-20T20:00:00Z\"}";
  meter_probe "limited"
    "{\"status\":\"rate-limited\",\"percent\":100,\"resetsAt\":\"2026-12-22T00:00:00.500+01:00\"}";
  meter_probe "status-case"
    "{\"status\":\"OK\",\"percent\":1,\"resetsAt\":\"2026-12-20T20:00:00Z\"}";
  meter_probe "percent-inf"
    "{\"status\":\"ok\",\"percent\":1e999,\"resetsAt\":\"2026-12-20T20:00:00Z\"}";
  meter_probe "percent-negzero"
    "{\"status\":\"ok\",\"percent\":-0,\"resetsAt\":\"2026-12-20T20:00:00Z\"}";
  meter_probe "percent-string"
    "{\"status\":\"ok\",\"percent\":\"50\",\"resetsAt\":\"2026-12-20T20:00:00Z\"}";
  meter_probe "percent-neg"
    "{\"status\":\"ok\",\"percent\":-12.75,\"resetsAt\":\"2026-12-20T20:00:00Z\"}";
  meter_probe "percent-big"
    "{\"status\":\"ok\",\"percent\":123456.789,\"resetsAt\":\"2026-12-20T20:00:00Z\"}";
  meter_probe "resets-bad" "{\"status\":\"ok\",\"percent\":1,\"resetsAt\":\"soon\"}";
  meter_probe "missing-percent" "{\"status\":\"ok\",\"resetsAt\":\"2026-12-20T20:00:00Z\"}";
  meter_probe "extra"
    "{\"status\":\"ok\",\"percent\":1,\"resetsAt\":\"2026-12-20T20:00:00Z\",\"other\":[true]}";
  meter_probe "top-array" "[1]";
  meter_probe "dup-status"
    "{\"status\":\"ok\",\"status\":\"rate-limited\",\"percent\":1,\"resetsAt\":\"2026-12-20T20:00:00Z\"}";

  (* ---- get scenarios ---- *)
  let burl = "https://opencode.ai/console/api/policies/current-budgets" in
  let gurl = "https://opencode.ai/zen/go/v1/usage" in

  let s1 = make_rig ~credential:(Error "boom: no store") ~script:[] ~now_ms:1000 in
  get_probe "S1" s1;

  let s2 = make_rig ~credential:(Ok None) ~script:[] ~now_ms:1000 in
  get_probe "S2" s2;

  let s3 =
    make_rig
      ~credential:
        (Ok
           (Some
              (Credential.External
                 { method_id = "m"; metadata = Some [ mfs "orgID" "ws1" ] })))
      ~script:[] ~now_ms:1000
  in
  get_probe "S3" s3;

  let s4 = key_rig ~key:"k4" ~metadata:None ~script:[] ~now_ms:1000 in
  get_probe "S4" s4;

  let s5 =
    key_rig ~key:"k5" ~metadata:(Some [ mfn "orgID" "42" ]) ~script:[] ~now_ms:1000
  in
  get_probe "S5" s5;

  let s6 =
    key_rig ~key:"key-6"
      ~metadata:(Some [ mfs "orgID" "ws1"; mfs "orgName" "Acme" ])
      ~script:
        [ script_ok burl 200 budget_body_two; script_ok gurl 200 go_body_full ]
      ~now_ms:100000
  in
  get_probe "S6" s6;

  let s7 =
    key_rig ~key:"key-7" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 403 "forbidden"; script_ok gurl 403 "no go" ]
      ~now_ms:100000
  in
  get_probe "S7" s7;

  let s8 =
    key_rig ~key:"key-8" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 500 "err"; script_ok gurl 200 go_body_full ]
      ~now_ms:100000
  in
  get_probe "S8" s8;

  let s9 =
    key_rig ~key:"key-9" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_err burl "conn reset" ] ~now_ms:100000
  in
  get_probe "S9" s9;

  let s10 =
    key_rig ~key:"key-10" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 200 "not json" ] ~now_ms:100000
  in
  get_probe "S10" s10;

  let s11 =
    key_rig ~key:"key-11" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 200 "{\"budgets\":[]}" ] ~now_ms:100000
  in
  get_probe "S11" s11;

  let s12 =
    key_rig ~key:"key-12" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 200 "[{\"ruleID\":\"bad\"}]" ] ~now_ms:100000
  in
  get_probe "S12" s12;

  let s13 =
    key_rig ~key:"key-13" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 201 "[]"; script_ok gurl 404 "missing" ]
      ~now_ms:100000
  in
  get_probe "S13" s13;

  let s14 =
    key_rig ~key:"key-14" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 200 "[]"; script_err gurl "tls handshake failed" ]
      ~now_ms:100000
  in
  get_probe "S14" s14;

  let s15 =
    key_rig ~key:"key-15" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:
        [
          script_ok burl 200 "[]";
          script_ok gurl 200
            "{\"usage\":{\"rolling\":{\"status\":\"ok\",\"percent\":1,\"resetsAt\":\"2026-12-20T20:00:00Z\"},\"weekly\":{\"status\":\"ok\",\"percent\":2,\"resetsAt\":\"2026-12-20T20:00:00Z\"}}}";
        ]
      ~now_ms:100000
  in
  get_probe "S15" s15;

  let s16 =
    key_rig ~key:"key-16" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:
        [ script_ok burl 200 "[]"; script_ok gurl 200 "{\"usage\":[1,2]}" ]
      ~now_ms:100000
  in
  get_probe "S16" s16;

  let s17 =
    key_rig ~key:"key-17" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:
        [ script_ok burl 200 "[]"; script_ok gurl 200 "[{\"usage\":{}}]" ]
      ~now_ms:100000
  in
  get_probe "S17" s17;

  let s18 =
    make_rig
      ~credential:
        (Ok
           (Some
              (Credential.OAuth
                 {
                   method_id = "m";
                   refresh = "r";
                   access = "oauth-tok";
                   expires = 0;
                   metadata =
                     Some
                       [
                         mfs "orgID" "ws9";
                         mfs "server" "https://console.opencode.ai/base";
                       ];
                 })))
      ~script:
        [
          script_ok "https://opencode.ai/console/base/api/policies/current-budgets"
            200 budget_body_full;
          script_ok gurl 200 go_body_full;
        ]
      ~now_ms:100000
  in
  get_probe "S18" s18;

  let s19 =
    key_rig ~key:"key-19"
      ~metadata:(Some [ mfs "orgID" "ws1"; mfn "orgName" "7" ])
      ~script:[ script_ok burl 200 "[]"; script_ok gurl 403 "" ] ~now_ms:100000
  in
  get_probe "S19" s19;

  let s20 =
    key_rig ~key:"key-20"
      ~metadata:
        (Some [ mfs "orgID" "wsX"; mfs "server" "http://localhost:8080/console/" ])
      ~script:
        [
          script_ok "http://localhost:8080/console//api/policies/current-budgets"
            200 "[]";
          script_ok "http://localhost:8080/zen/go/v1/usage" 200 go_body_full;
        ]
      ~now_ms:100000
  in
  get_probe "S20" s20;

  let s21 =
    key_rig ~key:"key-21" ~metadata:(Some [ mfs "orgID" "wsT" ])
      ~script:[ script_ok burl 200 "[]"; script_ok gurl 200 go_body_full ]
      ~now_ms:100000
  in
  get_probe "S21.0" s21;
  s21.now_ms := 159999;
  get_probe "S21.1" s21;
  s21.now_ms := 160000;
  get_probe "S21.2" s21;
  get_probe "S21.3" s21;
  s21.now_ms := 100000;
  get_probe "S21.4" s21;
  s21.now_ms := 219999;
  get_probe "S21.5" s21;
  s21.now_ms := 220000;
  get_probe "S21.6" s21;

  let s22 =
    key_rig ~key:"key-22" ~metadata:(Some [ mfs "orgID" "wsB" ])
      ~script:[ script_ok burl 200 "[]"; script_ok gurl 200 go_body_full ]
      ~now_ms:5000
  in
  get_probe "S22.0" s22;
  s22.credential :=
    Ok (Some (Credential.Key { key = "key-22"; metadata = Some [ mfs "orgID" "wsA" ] }));
  s22.now_ms := 6000;
  get_probe "S22.1" s22;
  s22.credential :=
    Ok (Some (Credential.Key { key = "key-22"; metadata = Some [ mfs "orgID" "wsB" ] }));
  s22.now_ms := 7000;
  get_probe "S22.2" s22;

  let s23 =
    key_rig ~key:"key-23" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 299 "[]"; script_ok gurl 300 "redirect" ]
      ~now_ms:100000
  in
  get_probe "S23" s23;

  let s24 =
    key_rig ~key:"key-24" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 199 "[]" ] ~now_ms:100000
  in
  get_probe "S24" s24;

  let s25 =
    key_rig ~key:"key-25" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 0 "" ] ~now_ms:100000
  in
  get_probe "S25" s25;

  let s26 =
    key_rig ~key:"key-26" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 200 "[]"; script_ok gurl (-1) "" ] ~now_ms:100000
  in
  get_probe "S26" s26;

  let s27 =
    key_rig ~key:"key-27" ~metadata:(Some [ mfs "orgID" "" ])
      ~script:[ script_ok burl 200 "[]"; script_ok gurl 200 go_body_full ]
      ~now_ms:100000
  in
  get_probe "S27" s27;

  let s28 =
    key_rig ~key:"key-28"
      ~metadata:(Some [ mfs "orgID" "wsFirst"; mfs "orgID" "wsSecond" ])
      ~script:[ script_ok burl 200 "[]"; script_ok gurl 403 "" ] ~now_ms:100000
  in
  get_probe "S28" s28;

  let s29 =
    key_rig ~key:"key-29" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:
        [
          script_ok burl 200
            "[// budgets\n{\"ruleID\":\"r1\",\"limitDollars\":1,\"spentDollars\":2,\"scope\":\"each\",\"per\":\"set\",\"coverage\":\"all\",\"models\":[],\"vendors\":[],\"picked\":true,\"shared\":false,\"resetsAt\":\"2026-12-25T00:00:00Z\",},]";
          script_ok gurl 403 "";
        ]
      ~now_ms:100000
  in
  get_probe "S29" s29;

  let s30 =
    key_rig ~key:"key-30"
      ~metadata:(Some [ mfs "orgID" "ws1"; mfs "server" "console.internal" ])
      ~script:
        [
          script_ok "console.internal/api/policies/current-budgets" 200 "[]";
          script_ok "console.internal/zen/go/v1/usage" 200 go_body_full;
        ]
      ~now_ms:100000
  in
  get_probe "S30" s30;

  let s31 =
    key_rig ~key:"key-31" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:
        [
          script_ok burl 200 "[]";
          script_ok gurl 200
            "{\"usage\":{\"rolling\":{\"status\":\"ok\",\"percent\":1,\"resetsAt\":\"2026-12-20T20:00:00Z\"}},\"usage\":{\"rolling\":{\"status\":\"ok\",\"percent\":9,\"resetsAt\":\"2026-12-20T20:00:00Z\"},\"weekly\":{\"status\":\"ok\",\"percent\":8,\"resetsAt\":\"2026-12-20T20:00:00Z\"},\"monthly\":{\"status\":\"ok\",\"percent\":7,\"resetsAt\":\"2026-12-20T20:00:00Z\"}},\"extra\":true}";
        ]
      ~now_ms:100000
  in
  get_probe "S31" s31;

  let s32 =
    key_rig ~key:"key-32" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 403 budget_body_two; script_ok gurl 200 go_body_full ]
      ~now_ms:100000
  in
  get_probe "S32" s32;

  let s33 =
    key_rig ~key:"key-33" ~metadata:(Some [ mfs "orgID" "ws1" ])
      ~script:[ script_ok burl 200 "[]"; script_ok gurl 403 "" ] ~now_ms:100000
  in
  get_probe "S33" s33
