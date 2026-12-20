let pj s = match Json.parse s with Ok v -> v | Error _ -> Json.Null
let bstr b = if b then "true" else "false"
let line3 tag v = Printf.printf "%s|%s|%s\n%!" "session" tag v
let msg_s m =
  let base = Message.type_name m ^ ":" ^ Message.id m in
  match m with
  | Message.User u -> base ^ ":" ^ u.text
  | Message.System u -> base ^ ":" ^ u.text
  | Message.Assistant a ->
      base ^ ":" ^ a.agent ^ ":"
      ^ (match a.error with Some e -> e.type_ | None -> "-")
      ^ ":"
      ^ String.concat ","
          (List.map (function Message.Text t -> t.text | _ -> "?") a.content)
  | Message.Idle i -> base ^ ":" ^ i.outcome
  | Message.ModelSelected ms ->
      base ^ ":" ^ ms.model.providerID ^ "/" ^ ms.model.id
      ^ (match ms.previous with Some p -> "<-" ^ p.providerID ^ "/" ^ p.id | None -> "")
  | _ -> base
let hist_s s = String.concat ";" (List.map msg_s (Session.history s))

let scen_c01 () =
  let s = Session.create  "ses_c01" in
  line3 "create" "c01";
  line3 "info" (Json.to_string (Session.info_json s));
  line3 "cwd" (match Session.cwd s with None -> "-" | Some (a, e) -> a ^ "|" ^ e);
  line3 "public" (match Session.public_metadata s with None -> "-" | Some f -> Json.to_string (Json.Object f));
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  line3 "history" (hist_s s);
  line3 "count" (string_of_int (Session.count s));
  ()
let scen_c02 () =
  let s = Session.create ~parentID:"ses_parent" ~fork:{ Session.sessionID = "ses_src"; boundary_type = "through"; boundary_messageID = "msg_9" } ~agent:"plan" ~model:{ Message.id = "claude-x"; providerID = "anthropic"; variant = None } ~cost:(1.5) ~tokens:{ Session.input = 10; output = 20; reasoning = 3; cache_read = 4; cache_write = 5 } ~outcome:"succeeded" ~title:"Hello" ~location:{ Session.directory = "/work/dir"; workspaceID = Some "ws_1" } ~subpath:"sub/dir" ~metadata:[("k1", pj "\"v1\""); ("n", pj "42")] ~permissions:(pj "{\"edit\":\"allow\"}") ~revert:{ Session.messageID = "msg_7"; partID = Some "part_1"; snapshot = Some "snap1"; files = Some [Json.String "a.txt"; Json.String "b.txt"] } ~time_created:(1700000000123L) ~time_updated:(1700000000456L) ~time_busy:(1700000000500L) ~time_idle:(1700000000600L) ~time_viewed:(1700000000700L) ~time_archived:(1700000000800L) "ses_c02" in
  line3 "create" "c02";
  line3 "info" (Json.to_string (Session.info_json s));
  line3 "info2" (Json.to_string (Session.info_json ~project_id:"proj_x" ~directory:"/other" s));
  line3 "cwd" (match Session.cwd s with None -> "-" | Some (a, e) -> a ^ "|" ^ e);
  line3 "public" (match Session.public_metadata s with None -> "-" | Some f -> Json.to_string (Json.Object f));
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  ()
let scen_c03 () =
  let s = Session.create ~subpath:"" ~metadata:[("$opencode_experimental_cwd", pj "{\"absolute\":\"/home/u/proj\",\"environment\":{\"id\":\"env1\"}}")] "ses_c03" in
  line3 "create" "c03";
  line3 "info" (Json.to_string (Session.info_json s));
  line3 "cwd" (match Session.cwd s with None -> "-" | Some (a, e) -> a ^ "|" ^ e);
  line3 "public" (match Session.public_metadata s with None -> "-" | Some f -> Json.to_string (Json.Object f));
  Session.set_cwd s (Some ("/tmp/x", "env2"));
  line3 "cwd" (match Session.cwd s with None -> "-" | Some (a, e) -> a ^ "|" ^ e);
  line3 "info" (Json.to_string (Session.info_json s));
  Session.set_cwd s None;
  line3 "cwd" (match Session.cwd s with None -> "-" | Some (a, e) -> a ^ "|" ^ e);
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_c04 () =
  let s = Session.create ~metadata:[("a", pj "1"); ("$opencode_experimental_cwd", pj "\"notobject\""); ("b", pj "2")] "ses_c04" in
  line3 "create" "c04";
  line3 "cwd" (match Session.cwd s with None -> "-" | Some (a, e) -> a ^ "|" ^ e);
  line3 "public" (match Session.public_metadata s with None -> "-" | Some f -> Json.to_string (Json.Object f));
  line3 "info" (Json.to_string (Session.info_json s));
  Session.set_cwd s (Some ("/p", "e"));
  line3 "cwd" (match Session.cwd s with None -> "-" | Some (a, e) -> a ^ "|" ^ e);
  line3 "public" (match Session.public_metadata s with None -> "-" | Some f -> Json.to_string (Json.Object f));
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_c05 () =
  let s = Session.create ~metadata:[("$opencode_experimental_cwd", pj "{\"absolute\":5,\"environment\":{\"id\":\"e\"}}")] "ses_c05" in
  line3 "create" "c05";
  line3 "cwd" (match Session.cwd s with None -> "-" | Some (a, e) -> a ^ "|" ^ e);
  let s = Session.create ~metadata:[("$opencode_experimental_cwd", pj "{\"absolute\":\"/a\",\"environment\":{\"id\":7}}")] "ses_c05" in
  line3 "create" "c05";
  line3 "cwd" (match Session.cwd s with None -> "-" | Some (a, e) -> a ^ "|" ^ e);
  let s = Session.create ~metadata:[("$opencode_experimental_cwd", pj "{\"absolute\":\"/a\"}")] "ses_c05" in
  line3 "create" "c05";
  line3 "cwd" (match Session.cwd s with None -> "-" | Some (a, e) -> a ^ "|" ^ e);
  ()
let scen_f01 () =
  let s = Session.create ~title:"New session - 1970-01-01T00:00:00.000Z" ~time_created:(0L) "ses_f01" in
  line3 "create" "f01";
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  ()
let scen_f02 () =
  let s = Session.create ~title:"New session - 2023-11-14T22:13:20.123Z" ~time_created:(1700000000123L) "ses_f02" in
  line3 "create" "f02";
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  ()
let scen_f03 () =
  let s = Session.create ~title:"New session - 2023-11-14T22:13:20.124Z" ~time_created:(1700000000123L) "ses_f03" in
  line3 "create" "f03";
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  ()
let scen_f04 () =
  let s = Session.create ~title:"New session - 2023-11-14T22:13:20.123Z extra" ~time_created:(1700000000123L) "ses_f04" in
  line3 "create" "f04";
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  ()
let scen_f05 () =
  let s = Session.create ~title:"New session - 2000-02-29T00:00:00.000Z" ~time_created:(951782400000L) "ses_f05" in
  line3 "create" "f05";
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  ()
let scen_f06 () =
  let s = Session.create ~title:"New session - 1969-12-31T23:59:59.999Z" ~time_created:(-1L) "ses_f06" in
  line3 "create" "f06";
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  ()
let scen_f07 () =
  let s = Session.create ~title:"New session - 1969-12-30T23:59:59.999Z" ~time_created:(-86400001L) "ses_f07" in
  line3 "create" "f07";
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  ()
let scen_f08 () =
  let s = Session.create ~title:"New session - 2100-01-01T00:00:00.000Z" ~time_created:(4102444800000L) "ses_f08" in
  line3 "create" "f08";
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  ()
let scen_f09 () =
  let s = Session.create ~time_created:(1700000000123L) "ses_f09" in
  line3 "create" "f09";
  line3 "fallback" (bstr (Session.is_exact_root_fallback s));
  ()
let scen_m01 () =
  let s = Session.create  "ses_m01" in
  line3 "create" "m01";
  Session.add_user ~id:"m1" ~time_created:1000L s "hello";
  Session.add_user ~id:"m2" ~time_created:2000L s "world";
  line3 "history" (hist_s s);
  line3 "count" (string_of_int (Session.count s));
  Session.add_user ~id:"m1" ~time_created:3000L s "hello again";
  line3 "history" (hist_s s);
  line3 "count" (string_of_int (Session.count s));
  ignore (Session.replace_message s (Message.user ~id:"m2" ~time_created:4000L "WORLD"));
  line3 "history" (hist_s s);
  ignore (Session.replace_message s (Message.user ~id:"mX" ~time_created:5000L "ghost"));
  line3 "history" (hist_s s);
  line3 "count" (string_of_int (Session.count s));
  Session.clear s;
  line3 "history" (hist_s s);
  line3 "count" (string_of_int (Session.count s));
  ()
let scen_m02 () =
  let s = Session.create  "ses_m02" in
  line3 "create" "m02";
  Session.add_system s "sys prompt";
  Session.add_assistant s "answer";
  Session.add_user ~id:"u1" ~time_created:100L s "q";
  line3 "history" (hist_s s);
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_m03 () =
  let s = Session.create ~agent:"coder" ~model:{ Message.id = "gpt-y"; providerID = "openai"; variant = Some "high" } "ses_m03" in
  line3 "create" "m03";
  Session.add_assistant s "hi";
  line3 "history" (hist_s s);
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_s01 () =
  let s = Session.create  "ses_s01" in
  line3 "create" "s01";
  line3 "switch" (bstr (Session.switch_model s { Message.id = "claude-x"; providerID = "anthropic"; variant = None }));
  line3 "history" (hist_s s);
  line3 "info" (Json.to_string (Session.info_json s));
  line3 "switch" (bstr (Session.switch_model s { Message.id = "claude-x"; providerID = "anthropic"; variant = Some "default" }));
  line3 "history" (hist_s s);
  line3 "switch" (bstr (Session.switch_model s { Message.id = "claude-x"; providerID = "anthropic"; variant = Some "fast" }));
  line3 "history" (hist_s s);
  line3 "info" (Json.to_string (Session.info_json s));
  line3 "switch" (bstr (Session.switch_model s { Message.id = "gpt-y"; providerID = "openai"; variant = None }));
  line3 "history" (hist_s s);
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_s02 () =
  let s = Session.create ~model:{ Message.id = "m"; providerID = "p"; variant = None } "ses_s02" in
  line3 "create" "s02";
  line3 "switch" (bstr (Session.switch_model s { Message.id = "m"; providerID = "p"; variant = Some "default" }));
  line3 "history" (hist_s s);
  line3 "switch" (bstr (Session.switch_model s { Message.id = "m2"; providerID = "p"; variant = None }));
  line3 "history" (hist_s s);
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_t01 () =
  let s = Session.create ~tokens:{ Session.input = 1; output = 2; reasoning = 3; cache_read = 4; cache_write = 5 } "ses_t01" in
  line3 "create" "t01";
  ignore (Session.add_message s (Message.assistant ~id:"a1" ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } ~tokens:{ Message.input = 10.9; output = 20.1; reasoning = 3.5; cache_read = 4.9; cache_write = 5.0 } []));
  ignore (Session.add_message s (Message.assistant ~id:"a2" ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } ~tokens:{ Message.input = 1.5; output = 2.5; reasoning = 0.5; cache_read = 100.25; cache_write = 7.75 } []));
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_t02 () =
  let s = Session.create ~tokens:{ Session.input = 7; output = 8; reasoning = 9; cache_read = 10; cache_write = 11 } "ses_t02" in
  line3 "create" "t02";
  ignore (Session.add_message s (Message.assistant ~id:"a1" ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } ~tokens:{ Message.input = 0.0; output = 0.0; reasoning = 0.0; cache_read = 0.0; cache_write = 0.0 } []));
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_t03 () =
  let s = Session.create  "ses_t03" in
  line3 "create" "t03";
  ignore (Session.add_message s (Message.assistant ~id:"a1" ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } ~tokens:{ Message.input = 1e20; output = 4611686018427387904.0; reasoning = -3.7; cache_read = 9007199254740992.0; cache_write = 5e-324 } []));
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_e01 () =
  let s = Session.create  "ses_e01" in
  line3 "create" "e01";
  Session.record_turn_failure s "boom happened";
  line3 "history" (hist_s s);
  line3 "info" (Json.to_string (Session.info_json s));
  line3 "idle" (match s.Session.time_idle with None -> "-" | Some t -> if t > 0L then "set" else "zero");
  ()
let scen_e02 () =
  let s = Session.create  "ses_e02" in
  line3 "create" "e02";
  Session.record_turn_failure s "FreeUsageLimitError: slow down";
  line3 "history" (hist_s s);
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_e03 () =
  let s = Session.create  "ses_e03" in
  line3 "create" "e03";
  Session.record_turn_failure s "Free usage limit reached for today";
  line3 "history" (hist_s s);
  ()
let scen_e04 () =
  let s = Session.create  "ses_e04" in
  line3 "create" "e04";
  Session.record_turn_failure ~error:{ Message.type_ = "aborted"; message = "user stopped"; status = None; retryAfterMs = None } s "user stopped";
  line3 "history" (hist_s s);
  line3 "info" (Json.to_string (Session.info_json s));
  line3 "idle" (match s.Session.time_idle with None -> "-" | Some t -> if t > 0L then "set" else "zero");
  ()
let scen_e05 () =
  let s = Session.create ~agent:"plan" ~model:{ Message.id = "m"; providerID = "p"; variant = Some "v1" } ~time_idle:(9999999999999L) "ses_e05" in
  line3 "create" "e05";
  Session.record_turn_failure s "x";
  line3 "history" (hist_s s);
  line3 "info" (Json.to_string (Session.info_json s));
  line3 "idle" (match s.Session.time_idle with None -> "-" | Some t -> if t > 0L then "set" else "zero");
  ()
let scen_e06 () =
  let s = Session.create  "ses_e06" in
  line3 "create" "e06";
  Session.record_turn_failure s "first";
  Session.record_turn_failure s "second";
  line3 "history" (hist_s s);
  line3 "idle" (match s.Session.time_idle with None -> "-" | Some t -> if t > 0L then "set" else "zero");
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_k01 () =
  let s = Session.create ~cost:(0.0) "ses_k01" in
  line3 "create" "k01";
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_k02 () =
  let s = Session.create ~cost:(-0.0) "ses_k02" in
  line3 "create" "k02";
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_k03 () =
  let s = Session.create ~cost:(0.1) "ses_k03" in
  line3 "create" "k03";
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_k04 () =
  let s = Session.create ~cost:(123456789.25) "ses_k04" in
  line3 "create" "k04";
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_k05 () =
  let s = Session.create ~cost:(1e20) "ses_k05" in
  line3 "create" "k05";
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_k06 () =
  let s = Session.create ~cost:(2.5) "ses_k06" in
  line3 "create" "k06";
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_k07 () =
  let s = Session.create ~cost:(1e-5) "ses_k07" in
  line3 "create" "k07";
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_k08 () =
  let s = Session.create ~cost:(9007199254740992.0) "ses_k08" in
  line3 "create" "k08";
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_k09 () =
  let s = Session.create ~cost:(123.456e7) "ses_k09" in
  line3 "create" "k09";
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let scen_k10 () =
  let s = Session.create ~cost:(0.000123456) "ses_k10" in
  line3 "create" "k10";
  line3 "info" (Json.to_string (Session.info_json s));
  ()
let () =
  scen_c01 ();
  scen_c02 ();
  scen_c03 ();
  scen_c04 ();
  scen_c05 ();
  scen_f01 ();
  scen_f02 ();
  scen_f03 ();
  scen_f04 ();
  scen_f05 ();
  scen_f06 ();
  scen_f07 ();
  scen_f08 ();
  scen_f09 ();
  scen_m01 ();
  scen_m02 ();
  scen_m03 ();
  scen_s01 ();
  scen_s02 ();
  scen_t01 ();
  scen_t02 ();
  scen_t03 ();
  scen_e01 ();
  scen_e02 ();
  scen_e03 ();
  scen_e04 ();
  scen_e05 ();
  scen_e06 ();
  scen_k01 ();
  scen_k02 ();
  scen_k03 ();
  scen_k04 ();
  scen_k05 ();
  scen_k06 ();
  scen_k07 ();
  scen_k08 ();
  scen_k09 ();
  scen_k10 ();
  ()
