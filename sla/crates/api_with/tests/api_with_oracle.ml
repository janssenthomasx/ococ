(* Differential oracle for api_with: same case table and
   canonical printing as api_with_harness.sla, over the real
   lib/api_with.ml. Scripted surfaces mirror the SLA port:
   by-model closures come from model tables, base_url_lazy is a
   constant closure, env is a table lookup, custom streams are
   closures implementing the AwStreamScript modes. *)

open Api_with

let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if code >= 32 && code <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents b

let line s = print_endline s
let kv k v = line (k ^ "=" ^ v)

let rec canon_t = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number n -> "num:" ^ n
  | Json.String s -> "str:\"" ^ esc s ^ "\""
  | Json.Array items -> "[" ^ String.concat "," (List.map canon_t items) ^ "]"
  | Json.Object fields ->
      "{" ^ String.concat "," (List.map (fun (k, v) -> esc k ^ ":" ^ canon_t v) fields) ^ "}"

let canon_opt_t = function Some j -> canon_t j | None -> "-"
let canon_opt_s = function Some s -> esc s | None -> "-"

let canon_pairs pairs =
  "[" ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) pairs) ^ "]"

let canon_opt_pairs = function Some p -> canon_pairs p | None -> "-"

let canon_auth = function
  | None -> "-"
  | Some (Bearer k) -> "bearer:" ^ esc k
  | Some (Header (n, v)) -> "header:" ^ esc n ^ "=" ^ esc v
  | Some Custom_auth -> "custom"
  | Some No_auth -> "noauth"

let bymodel_at v model =
  match v with Some b -> by_model_value b model | None -> None

let canon_bymodel v =
  "m1:" ^ canon_opt_t (bymodel_at v "m1") ^ " m2:" ^ canon_opt_t (bymodel_at v "m2")
  ^ " m3:" ^ canon_opt_t (bymodel_at v "m3") ^ " zzz:" ^ canon_opt_t (bymodel_at v "zzz")

let canon_api (api : api) =
  "api(" ^ esc api.name ^ "|" ^ esc api.kind ^ "|" ^ esc api.protocol ^ "|" ^ esc api.path
  ^ "|base=" ^ canon_opt_s api.base_url
  ^ "|lazy=" ^ canon_opt_s (Option.map (fun f -> f ()) api.base_url_lazy)
  ^ "|q=" ^ canon_opt_pairs api.query
  ^ "|h=" ^ canon_pairs api.headers
  ^ "|auth=" ^ canon_auth api.auth
  ^ "|meta=" ^ canon_opt_s api.metadata_key
  ^ "|opt=" ^ canon_bymodel api.options
  ^ "|cap=" ^ canon_bymodel api.capabilities
  ^ "|compat=" ^ canon_bymodel api.compatibility ^ ")"

let jstr s = Json.String s
let jnum s = Json.Number s
let jbool b = Json.Bool b
let jobj fields = Json.Object fields

let base_api =
  make_api ~name:"chat" ~protocol:"openai" ~path:"/v1/chat"
    ~base_url:"https://api.example.com/"
    ~query:[ ("v", "1"); ("lang", "en") ]
    ~headers:[ ("x-app", "oc") ]
    ~auth:(Bearer "sk-base")
    ~capabilities:
      (Fixed
         (jobj
            [
              ("tools", jobj [ ("updates", jbool true); ("max", jnum "4") ]);
              ("vision", jbool false);
            ]))
    ~compatibility:(Fixed (jobj [ ("strict", jbool true); ("legacy", jstr "a") ]))
    ~options:
      (Fixed
         (jobj
            [
              ("temp", jnum "0.5");
              ("native", jobj [ ("a", jobj [ ("x", jnum "1") ]); ("b", jnum "2") ]);
              ("top", jnum "9");
            ]))
    ()

let table_bymodel entries default =
  By_model
    (fun model ->
      match List.assoc_opt model entries with
      | Some v -> v
      | None -> default)

let model_table_api =
  {
    base_api with
    options =
      Some
        (table_bymodel
           [ ("m1", Some (jobj [ ("a", jnum "1") ])); ("m2", None) ]
           (Some (jobj [ ("d", jnum "0") ])));
    capabilities =
      Some
        (table_bymodel
           [ ("m1", Some (jobj [ ("tools", jobj [ ("max", jnum "2") ]) ])) ]
           None);
  }

(* --- request canon --- *)

let schema n = Json.Object [ ("type", Json.String "object"); ("n", Json.Number n) ]
let tdef name desc = Tool_updates.define name desc (schema "1")
let tdef2 name desc = Tool_updates.define ~output_schema:(schema "2") name desc (schema "3")

let canon_def (d : Tool_updates.definition) =
  "def(" ^ esc d.name ^ "|" ^ esc d.description ^ "|" ^ canon_t d.input_schema ^ "|"
  ^ (match d.output_schema with Some j -> canon_t j | None -> "-") ^ ")"

let rec canon_entry = function
  | Tool_updates.Definition d -> canon_def d
  | Tool_updates.Namespace { name; tools } ->
      "ns(" ^ esc name ^ ",[" ^ String.concat "," (List.map canon_entry tools) ^ "])"

let canon_entries es = "[" ^ String.concat "," (List.map canon_entry es) ^ "]"

let canon_opt_b = function
  | Some b -> if b then "true" else "false"
  | None -> "-"

let canon_part = function
  | Ai_loop.Text t -> "text:" ^ esc t
  | Ai_loop.Tool_call c ->
      "call:" ^ esc c.id ^ "|" ^ esc c.name ^ "|ns=" ^ canon_opt_s c.namespace
      ^ "|in=" ^ canon_t c.input ^ "|pe=" ^ canon_opt_b c.provider_executed
      ^ "|nat=" ^ canon_opt_t c.native
  | Ai_loop.Other j -> "other:" ^ canon_t j

let canon_changes (c : Ai_loop.tool_changes) =
  "add=" ^ canon_entries c.add ^ " rem=[" ^ String.concat "," (List.map esc c.remove) ^ "]"

let canon_message (m : Ai_loop.message) =
  "msg(" ^ esc m.role ^ "|" ^ String.concat "," (List.map canon_part m.content)
  ^ "|tools=" ^ (match m.tools with Some c -> canon_changes c | None -> "-")
  ^ "|tid=" ^ canon_opt_s m.tool_id
  ^ "|tname=" ^ canon_opt_s m.tool_name
  ^ "|tns=" ^ canon_opt_s m.tool_namespace
  ^ "|tres=" ^ canon_opt_t m.tool_result
  ^ "|tnat=" ^ canon_opt_t m.tool_native ^ ")"

let canon_request (r : Ai_loop.request) =
  "req(tools=" ^ canon_entries r.tools ^ "|msgs=["
  ^ String.concat "," (List.map canon_message r.messages) ^ "])"

let canon_event = function
  | Ai_loop.Step_start -> "step_start"
  | Ai_loop.Text_delta t -> "text:" ^ esc t
  | Ai_loop.Tool_call_event c -> "call:" ^ esc c.id ^ "|" ^ esc c.name
  | Ai_loop.Tool_input_error_event e -> "input_error:" ^ esc e.id
  | Ai_loop.Tool_result_event { id; name; _ } -> "result:" ^ esc id ^ "|" ^ esc name
  | Ai_loop.Step_finish { reason; _ } -> "step_finish:" ^ esc reason
  | Ai_loop.Finish { reason; _ } -> "finish:" ^ esc reason
  | Ai_loop.Other_event -> "other"

let canon_events es = "[" ^ String.concat "," (List.map canon_event es) ^ "]"

let req tools messages = Ai_loop.request ~tools ~model_id:"m1" ~provider:"prov" messages

let tools_msg add remove content =
  Ai_loop.message ~tools:{ Ai_loop.add; remove } "system" content

let canon_str_result = function
  | Ok v -> "ok:" ^ esc v
  | Error (tag, message) -> "err:" ^ esc tag ^ ":" ^ esc message

let canon_url_result = function
  | Ok v -> "ok:" ^ esc v
  | Error message -> "err::" ^ esc message

let canon_key_result = function
  | Ok v -> "ok:" ^ canon_opt_s v
  | Error (tag, message) -> "err:" ^ esc tag ^ ":" ^ esc message

let canon_run_result = function
  | Ok events -> "ok:" ^ canon_events events
  | Error (tag, message) -> "err:" ^ esc tag ^ ":" ^ esc message

let script0 events = fun _req _key -> events

let script1 key_events nokey_events =
  fun _req key -> match key with Some _ -> key_events | None -> nokey_events

let script2 events =
  fun (req : Ai_loop.request) _key ->
    Ai_loop.Text_delta ("tools=" ^ string_of_int (List.length req.tools)) :: events

let ev_finish reason = Ai_loop.Finish { reason; usage = None }

(* --- scenarios --- *)

let sc_merge_record () =
  kv "mr1" (canon_opt_pairs (merge_record None (Some [ ("a", Some "1"); ("b", None) ])));
  kv "mr2" (canon_opt_pairs (merge_record (Some [ ("a", "1"); ("b", "2") ]) None));
  kv "mr3"
    (canon_opt_pairs
       (merge_record (Some [ ("a", "1"); ("b", "2") ])
          (Some [ ("b", Some "9"); ("c", Some "3"); ("a", None) ])));
  kv "mr4" (canon_opt_pairs (merge_record None None));
  kv "mr5"
    (canon_opt_pairs
       (merge_record (Some [ ("a", "1") ]) (Some [ ("a", Some "x"); ("a", Some "y") ])))

let sc_capabilities () =
  kv "cap1" (canon_opt_t (merge_capabilities [ None ]));
  kv "cap2"
    (canon_opt_t
       (merge_capabilities
          [
            Some
              (jobj
                 [
                   ("tools", jobj [ ("updates", jbool true); ("max", jnum "4") ]);
                   ("vision", jbool false);
                 ]);
            Some (jobj [ ("tools", jobj [ ("max", jnum "8") ]); ("audio", jbool true) ]);
          ]));
  kv "cap3"
    (canon_opt_t
       (merge_capabilities
          [
            Some (jobj [ ("tools", jobj [ ("max", jnum "4") ]) ]);
            Some (jobj [ ("tools", jstr "off") ]);
          ]));
  kv "cap4"
    (canon_opt_t
       (merge_capabilities
          [
            Some (jobj [ ("tools", jstr "off") ]);
            Some (jobj [ ("tools", jobj [ ("max", jnum "4") ]) ]);
          ]));
  kv "cap5"
    (canon_opt_t
       (merge_capabilities
          [
            Some (jobj [ ("a", jnum "1") ]);
            Some (Json.Array [ jnum "1"; jnum "2" ]);
            Some (jobj [ ("b", jnum "2") ]);
          ]));
  kv "cap6"
    (canon_opt_t
       (merge_capabilities
          [
            Some (jobj [ ("x", jnum "1"); ("y", jnum "2") ]);
            Some (jobj [ ("x", jnum "9") ]);
          ]))

let sc_options () =
  kv "opt1" (canon_opt_t (merge_request_options [ None; None ]));
  kv "opt2"
    (canon_opt_t
       (merge_request_options
          [
            Some
              (jobj
                 [
                   ("temp", jnum "0.5");
                   ( "native",
                     jobj [ ("a", jobj [ ("x", jnum "1"); ("y", jnum "2") ]); ("b", jnum "2") ] );
                 ]);
            Some
              (jobj
                 [
                   ("native", jobj [ ("a", jobj [ ("y", jnum "9") ]); ("c", jnum "3") ]);
                   ("top", jnum "9");
                 ]);
          ]));
  kv "opt3" (canon_opt_t (merge_request_options [ Some (jobj [ ("native", jobj []) ]) ]));
  kv "opt4"
    (canon_opt_t
       (merge_request_options
          [
            Some (jobj [ ("native", jobj [ ("a", jnum "1") ]) ]);
            Some (jobj [ ("native", jstr "raw") ]);
          ]));
  kv "opt5"
    (canon_opt_t
       (merge_request_options
          [
            Some (jobj [ ("native", Json.Array [ jnum "1"; jnum "2" ]) ]);
            Some (jobj [ ("native", jobj [ ("a", jnum "1") ]) ]);
          ]));
  kv "opt6"
    (canon_opt_t
       (merge_request_options
          [ Some (jobj [ ("a", jnum "1") ]); Some (jobj [ ("a", jnum "2") ]) ]));
  kv "opt7"
    (canon_opt_t
       (Embedding.merge_native_options
          [
            Some (jobj [ ("a", jobj [ ("x", jnum "1"); ("y", jnum "2") ]) ]);
            Some (jobj [ ("a", jobj [ ("y", jnum "9") ]) ]);
          ]));
  kv "opt8" (canon_opt_t (Embedding.merge_native_options [ Some (jstr "raw") ]))

let sc_compat () =
  kv "compat1" (canon_opt_t (merge_compatibility None (Some (jobj [ ("a", jnum "1") ]))));
  kv "compat2" (canon_opt_t (merge_compatibility (Some (jobj [ ("a", jnum "1") ])) None));
  kv "compat3"
    (canon_opt_t
       (merge_compatibility
          (Some (jobj [ ("a", jnum "1"); ("b", jnum "2") ]))
          (Some (jobj [ ("b", jnum "9"); ("c", jnum "3") ]))));
  kv "compat4" (canon_opt_t (merge_compatibility None None))

let sc_with () =
  kv "w0" (canon_api (with_language base_api empty_patch));
  kv "w1" (canon_api (with_language base_api { empty_patch with p_base_url = Some None }));
  kv "w2"
    (canon_api
       (with_language base_api
          { empty_patch with p_base_url = Some (Some "https://other.example.com") }));
  kv "w3"
    (canon_api
       (with_language base_api
          { empty_patch with p_base_url_lazy = Some (fun () -> "https://lazy.example.com") }));
  kv "w4"
    (canon_api
       (with_language base_api
          {
            empty_patch with
            p_query = Some [ ("lang", Some "fr"); ("debug", Some "1"); ("v", None) ];
          }));
  kv "w5"
    (canon_api
       (with_language base_api
          {
            empty_patch with
            p_auth = Some (Header ("x-key", "hv"));
            p_metadata_key = Some "mk";
          }));
  kv "w6"
    (canon_api
       (with_language base_api
          {
            empty_patch with
            p_options =
              Some
                (Fixed
                   (jobj
                      [
                        ("temp", jnum "1");
                        ("native", jobj [ ("a", jobj [ ("z", jnum "3") ]) ]);
                      ]));
          }));
  kv "w7"
    (canon_api
       (with_language base_api
          {
            empty_patch with
            p_capabilities = Some (Fixed (jobj [ ("tools", jobj [ ("max", jnum "8") ]) ]));
            p_compatibility = Some (Fixed (jobj [ ("legacy", jstr "b") ]));
          }))

let sc_with_bymodel () =
  kv "bm0" (canon_api model_table_api);
  kv "bm1"
    (canon_api
       (with_language model_table_api
          {
            empty_patch with
            p_options =
              Some
                (Fixed
                   (jobj [ ("b", jnum "2"); ("native", jobj [ ("x", jnum "1") ]) ]));
          }));
  kv "bm2"
    (canon_api
       (with_language model_table_api
          {
            empty_patch with
            p_capabilities =
              Some
                (table_bymodel
                   [
                     ("m1", Some (jobj [ ("tools", jobj [ ("updates", jbool false) ]) ]));
                     ("m3", Some (jobj [ ("vision", jbool true) ]));
                   ]
                   (Some (jobj [ ("audio", jbool true) ])));
          }));
  kv "bm3"
    (canon_api
       (with_language
          { base_api with options = Some (Fixed (jobj [])) }
          { empty_patch with p_options = Some (Fixed (jobj [])) }));
  kv "bm4" (canon_opt_t (model_options model_table_api "m1"));
  kv "bm5" (canon_opt_t (model_options model_table_api "m2"));
  kv "bm6" (canon_opt_t (model_options model_table_api "zzz"));
  kv "bm7" (canon_opt_t (model_options { base_api with options = None } "m1"))

let sc_with_media () =
  let patch =
    {
      empty_patch with
      p_headers = Some [ ("x-app", Some "oc2"); ("x-new", Some "n"); ("x-gone", None) ];
      p_options = Some (Fixed (jobj [ ("temp", jnum "2") ]));
      p_capabilities = Some (Fixed (jobj [ ("vision", jbool true) ]));
    }
  in
  kv "wm1" (canon_api (with_media base_api patch));
  kv "wm2" (canon_api (with_media base_api empty_patch));
  kv "wm3" (canon_api (with_media { base_api with headers = [] } patch))

let sc_url () =
  kv "url1" (canon_url_result (request_url base_api));
  kv "url2" (canon_str_result (compile_http ~provider:"prov" base_api));
  let api2 = { base_api with base_url = None } in
  kv "url3" (canon_url_result (request_url api2));
  kv "url4" (canon_str_result (compile_http ~provider:"prov" api2));
  kv "url5"
    (canon_url_result
       (request_url { base_api with base_url = Some "https://h.example.com"; query = None }));
  kv "url6" (canon_url_result (request_url { base_api with query = Some [] }));
  let api5 = { base_api with base_url_lazy = Some (fun () -> "https://lazy.example.com/") } in
  kv "url7" (canon_url_result (request_url api5));
  kv "url8" (canon_opt_s (resolved_base_url api5));
  kv "url9" (canon_opt_s (resolved_base_url api2))

let sc_keys () =
  let env name = List.assoc_opt name [ ("K2", ""); ("K3", "v3") ] in
  kv "key1" (canon_key_result (resolve_api_key ~env No_source (Some "req-key")));
  kv "key2" (canon_key_result (resolve_api_key ~env No_source (Some "")));
  kv "key3" (canon_key_result (resolve_api_key ~env No_source (Some "<redacted>")));
  kv "key4" (canon_key_result (resolve_api_key ~env (Key_source "pk") None));
  kv "key5" (canon_key_result (resolve_api_key ~env (Key_source "") None));
  kv "key6" (canon_key_result (resolve_api_key ~env (Key_source "<redacted>") None));
  kv "key7" (canon_key_result (resolve_api_key ~env (Env_source [ "K1"; "K2"; "K3" ]) None));
  kv "key8" (canon_key_result (resolve_api_key ~env (Env_source []) None));
  kv "key9" (canon_key_result (resolve_api_key ~env Keyless_source None));
  kv "key10" (canon_key_result (resolve_api_key ~env Token_source None));
  kv "key11" (canon_key_result (resolve_api_key ~env Custom_source None));
  kv "key12" (canon_key_result (resolve_api_key ~env No_source None));
  kv "key13" (canon_key_result (resolve_api_key ~env (Key_source "pk") (Some "req")))

let sc_escape () =
  kv "esc1" (esc (escape_system_update "a & b <c> d"));
  kv "esc2" (esc (escape_system_update ""));
  kv "esc3" (esc (wrap_system_update []));
  kv "esc4" (esc (wrap_system_update [ "one"; "two <x>" ]))

let sc_normalize () =
  let r1 =
    req
      [ tdef "a" "da"; Tool_updates.namespace "n" [ tdef "b" "db"; tdef2 "c" "dc" ] ]
      [
        Ai_loop.system "be nice";
        Ai_loop.user "hi";
        Ai_loop.assistant [ Ai_loop.Text "ok" ];
      ]
  in
  kv "norm1" (canon_request (normalize r1));
  let r2 =
    req [ tdef "a" "da" ]
      [
        tools_msg [ tdef "b" "db" ] [] [];
        Ai_loop.user "hi";
        tools_msg [ tdef "c" "dc" ] [ "a" ] [];
        Ai_loop.assistant [ Ai_loop.Text "ok" ];
      ]
  in
  kv "norm2" (canon_request (normalize r2));
  let r3 =
    req [ tdef "a" "da" ]
      [ tools_msg [ tdef "b" "db" ] [] [ Ai_loop.Text "note" ]; Ai_loop.user "hi" ]
  in
  kv "norm3" (canon_request (normalize r3));
  let call : Ai_loop.tool_call =
    {
      id = "c1";
      name = "a";
      namespace = None;
      input = jobj [ ("x", jnum "1") ];
      provider_executed = Some true;
      native = None;
    }
  in
  let r4 =
    req []
      [
        Ai_loop.message "system" [ Ai_loop.Tool_call call; Ai_loop.Text "keep <this>" ];
        Ai_loop.user "hi";
      ]
  in
  kv "norm4" (canon_request (normalize r4));
  let r5 = req [] [ Ai_loop.message "system" [] ] in
  kv "norm5" (canon_request (normalize r5));
  let r6 =
    req [ tdef "a" "da"; tdef "b" "db" ]
      [ Ai_loop.user "hi"; tools_msg [ tdef "a" "da2" ] [ "ghost" ] [] ]
  in
  kv "norm6" (canon_request (normalize r6));
  let r7 = req [ tdef "a" "da" ] [ Ai_loop.user "hi"; tools_msg [] [ "ghost" ] [] ] in
  kv "norm7" (canon_request (normalize r7));
  let r8 =
    req
      [ Tool_updates.namespace "n" [ tdef "b" "db"; tdef "b" "db2" ] ]
      [ Ai_loop.user "hi" ]
  in
  kv "norm8" (canon_request (normalize r8))

let sc_run () =
  let env name = List.assoc_opt name [ ("K3", "v3") ] in
  let r = req [ tdef "a" "da" ] [ Ai_loop.user "hi" ] in
  kv "run1" (canon_run_result (run_custom ~env base_api No_source None r));
  let api2 =
    { base_api with custom_stream = Some (script0 [ Ai_loop.Text_delta "hello"; ev_finish "stop" ]) }
  in
  kv "run2" (canon_run_result (run_custom ~env api2 No_source None r));
  let api3 = { base_api with custom_stream = Some (script0 [ Ai_loop.Text_delta "hello" ]) } in
  kv "run3" (canon_run_result (run_custom ~env api3 No_source None r));
  let api4 =
    {
      base_api with
      custom_stream =
        Some
          (script1
             [ Ai_loop.Text_delta "with-key"; ev_finish "stop" ]
             [ Ai_loop.Text_delta "no-key"; ev_finish "stop" ]);
    }
  in
  kv "run4" (canon_run_result (run_custom ~env api4 (Env_source [ "K3" ]) None r));
  kv "run5" (canon_run_result (run_custom ~env api4 Keyless_source None r));
  kv "run6" (canon_run_result (run_custom ~env api4 No_source (Some "<redacted>") r));
  let api5 = { base_api with custom_stream = Some (script2 [ ev_finish "stop" ]) } in
  let r2 =
    req
      [ tdef "a" "da"; Tool_updates.namespace "n" [ tdef "b" "db"; tdef "c" "dc" ] ]
      [ Ai_loop.system "sys" ]
  in
  kv "run7" (canon_run_result (run_custom ~env api5 No_source None r2));
  kv "run8" (canon_run_result (run_custom ~env api3 No_source (Some "") r))

let canon_compiled (api_name, protocol, metadata_key, body) =
  "compiled(" ^ esc api_name ^ "|" ^ esc protocol ^ "|" ^ esc metadata_key ^ "|" ^ canon_t body ^ ")"

let sc_compile () =
  let r =
    req []
      [
        Ai_loop.system "s";
        Ai_loop.user "u";
        Ai_loop.message "tool" [];
      ]
  in
  kv "comp1" (canon_compiled (compile_custom ~provider:"prov" base_api r));
  kv "comp2"
    (canon_compiled (compile_custom ~provider:"prov" { base_api with metadata_key = Some "mk" } r));
  kv "comp3" (canon_compiled (compile_custom ~provider:"prov" base_api (req [] [])))

let () =
  sc_merge_record ();
  sc_capabilities ();
  sc_options ();
  sc_compat ();
  sc_with ();
  sc_with_bymodel ();
  sc_with_media ();
  sc_url ();
  sc_keys ();
  sc_escape ();
  sc_normalize ();
  sc_run ();
  sc_compile ()
