(* Differential oracle for ai_loop: drives the real
   lib/ai_loop.ml (with json, ai_http_runtime, tool_updates)
   through the same case table as ai_loop_harness.sla and
   prints canonical lines. Scripted descriptor kinds mirror
   the SLA side (G394): declarable 0 none / 1 deny-list /
   2 allow-list; placeable 0 none / 1 only-listed /
   2 not-listed; map f 0 identity / 1 reverse / 2 empty /
   3 append; execute 0 echo / 1 fixed Ok / 2 Error /
   3 table by canonical input; to_model_output 0 none /
   1 fixed / 2 wrap / 3 array; output_valid 0 none /
   1 true / 2 false / 3 is-object / 4 is-string;
   until 0 none / 1 len>=n / 2 last-reason / 3 true / 4 false. *)

open Ai_loop

let esc s =
  let buf = Buffer.create 64 in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let rec jcanon = function
  | Json.Null -> "null"
  | Json.Bool true -> "true"
  | Json.Bool false -> "false"
  | Json.Number n -> "num:" ^ n
  | Json.String s -> "str:\"" ^ esc s ^ "\""
  | Json.Array items -> "[" ^ String.concat "," (List.map jcanon items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ jcanon v) fields)
      ^ "}"

let fcanon f =
  if Float.is_nan f then "nan"
  else Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let optf = function None -> "-" | Some f -> fcanon f
let optbool = function None -> "-" | Some true -> "t" | Some false -> "f"
let optstr = function None -> "-" | Some s -> esc s
let optjson = function None -> "-" | Some j -> jcanon j
let bool_s b = if b then "t" else "f"

let rec entry_canon = function
  | Tool_updates.Definition d ->
      "def(" ^ esc d.Tool_updates.name ^ "|" ^ esc d.description ^ "|"
      ^ jcanon d.input_schema ^ "|"
      ^ optjson d.output_schema ^ ")"
  | Tool_updates.Namespace { name; tools } ->
      "ns(" ^ esc name ^ ",[" ^ String.concat "," (List.map entry_canon tools)
      ^ "])"

let entries_canon es = "[" ^ String.concat "," (List.map entry_canon es) ^ "]"

let call_canon (c : tool_call) =
  "call(" ^ esc c.id ^ "|" ^ esc c.name ^ "|" ^ optstr c.namespace ^ "|"
  ^ jcanon c.input ^ "|" ^ optbool c.provider_executed ^ "|"
  ^ optjson c.native ^ ")"

let part_canon = function
  | Text t -> "text(" ^ esc t ^ ")"
  | Tool_call c -> "tc(" ^ call_canon c ^ ")"
  | Other j -> "other(" ^ jcanon j ^ ")"

let parts_canon ps = "[" ^ String.concat "," (List.map part_canon ps) ^ "]"

let changes_canon (ch : tool_changes) =
  "chg(add=" ^ entries_canon ch.add ^ ",rm=["
  ^ String.concat "," (List.map esc ch.remove) ^ "])"

let optchanges_canon = function
  | None -> "-"
  | Some ch -> changes_canon ch

let msg_canon (m : message) =
  "msg(" ^ esc m.role ^ "|" ^ parts_canon m.content ^ "|"
  ^ optchanges_canon m.tools ^ "|" ^ optstr m.tool_id ^ "|"
  ^ optstr m.tool_name ^ "|" ^ optstr m.tool_namespace ^ "|"
  ^ optjson m.tool_result ^ "|" ^ optjson m.tool_native ^ ")"

let msgs_canon ms = "[" ^ String.concat "," (List.map msg_canon ms) ^ "]"

let meter_canon (m : meter) =
  "[" ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ optf v) m)
  ^ "]"

let meteropt_canon = function None -> "-" | Some m -> meter_canon m

let flowopt_canon = function
  | None -> "-"
  | Some (f : flow) ->
      "flow(" ^ meteropt_canon f.input ^ "|" ^ meteropt_canon f.output ^ ")"

let usage_canon (u : usage) =
  let cost =
    match u.cost with
    | None -> "-"
    | Some (v, src) -> fcanon v ^ "@" ^ esc src
  in
  "usage(ctx=" ^ optf u.context_tokens ^ ",in=" ^ optf u.input_tokens
  ^ ",out=" ^ optf u.output_tokens ^ ",nci=" ^ optf u.non_cached_input_tokens
  ^ ",cri=" ^ optf u.cache_read_input_tokens ^ ",cwi="
  ^ optf u.cache_write_input_tokens ^ ",rsn=" ^ optf u.reasoning_tokens
  ^ ",tot=" ^ optf u.total_tokens ^ ",web=" ^ optf u.web_searches ^ ",img="
  ^ flowopt_canon u.image ^ ",aud=" ^ flowopt_canon u.audio ^ ",vid="
  ^ flowopt_canon u.video ^ ",exp=" ^ meteropt_canon u.experimental
  ^ ",cost=" ^ cost ^ ",nat=" ^ optjson u.native ^ ")"

let usageopt_canon = function None -> "-" | Some u -> usage_canon u

let resp_canon (r : response) =
  "resp(" ^ msg_canon r.message ^ "|" ^ esc r.finish_reason ^ "|"
  ^ usageopt_canon r.usage ^ ")"

let pending_canon (p : pending_call) =
  "pend(" ^ call_canon p.call ^ "|" ^ optstr p.error ^ ")"

let pendings_canon ps =
  "[" ^ String.concat "," (List.map pending_canon ps) ^ "]"

let dispatch_canon (d : dispatch_result) =
  "disp(" ^ jcanon d.result ^ "|["
  ^ String.concat "," (List.map jcanon d.events) ^ "])"

let choiceopt_canon = function
  | None -> "-"
  | Some (c : tool_choice) -> "tc(" ^ esc c.kind ^ "|" ^ optbool c.disable_parallel ^ ")"

let strlist_canon ss = "[" ^ String.concat "," (List.map esc ss) ^ "]"
let optstrlist_canon = function None -> "-" | Some ss -> strlist_canon ss

(* descriptor mirrors for request canon *)
type decl_desc = int * string list
type plc_desc = int * int list

let decl_canon ((k, names) : decl_desc) =
  "decl(" ^ string_of_int k ^ ":[" ^ String.concat "," (List.map esc names)
  ^ "])"

let plc_canon ((k, idxs) : plc_desc) =
  "plc(" ^ string_of_int k ^ ":["
  ^ String.concat "," (List.map string_of_int idxs) ^ "])"

let req_canon (decl : decl_desc) (plc : plc_desc) (r : request) =
  "req(" ^ esc r.model_id ^ "|" ^ esc r.provider ^ "|tools="
  ^ entries_canon r.tools ^ "|msgs=" ^ msgs_canon r.messages ^ "|choice="
  ^ choiceopt_canon r.tool_choice ^ "|upd=" ^ optstrlist_canon r.tool_updates
  ^ "|enc=" ^ optstrlist_canon r.encoding_kinds ^ "|" ^ decl_canon decl ^ "|"
  ^ plc_canon plc ^ ")"

let tie_canon (t : tool_input_error) =
  "tie(" ^ esc t.id ^ "|" ^ esc t.name ^ "|" ^ optstr t.namespace ^ "|"
  ^ esc t.raw ^ ")"

let event_canon = function
  | Step_start -> "ev(start)"
  | Text_delta t -> "ev(text:" ^ esc t ^ ")"
  | Tool_call_event c -> "ev(call:" ^ call_canon c ^ ")"
  | Tool_input_error_event t -> "ev(tie:" ^ tie_canon t ^ ")"
  | Tool_result_event { id; name; namespace; result; native } ->
      "ev(tr:" ^ esc id ^ "|" ^ esc name ^ "|" ^ optstr namespace ^ "|"
      ^ jcanon result ^ "|" ^ optjson native ^ ")"
  | Step_finish { reason; usage } ->
      "ev(sfin:" ^ esc reason ^ "|" ^ usageopt_canon usage ^ ")"
  | Finish { reason; usage } ->
      "ev(fin:" ^ esc reason ^ "|" ^ usageopt_canon usage ^ ")"
  | Other_event -> "ev(other)"

let events_canon es = "[" ^ String.concat "," (List.map event_canon es) ^ "]"

let collected_canon (c : collected) =
  "coll(msg=" ^ msg_canon c.message ^ "|steps=["
  ^ String.concat "," (List.map resp_canon c.steps) ^ "]|msgs="
  ^ msgs_canon c.messages ^ "|usage=" ^ usageopt_canon c.usage ^ "|fin="
  ^ esc c.finish_reason ^ ")"

let collect_canon = function
  | Ok c -> "ok(" ^ collected_canon c ^ ")"
  | Error e -> "err(" ^ esc e ^ ")"

let outcome_canon decl plc (o : loop_outcome) =
  "out(events=" ^ events_canon o.events_out ^ "|reqs=["
  ^ String.concat "," (List.map (req_canon decl plc) o.requests)
  ^ "]|fin=" ^ esc o.finish_reason ^ "|usage=" ^ usageopt_canon o.total_usage
  ^ "|steps=[" ^ String.concat "," (List.map resp_canon o.steps_done) ^ "])"

let unit_canon = function Ok () -> "ok" | Error e -> "err(" ^ esc e ^ ")"

let text_canon = function
  | Ok v -> "ok(" ^ esc v ^ ")"
  | Error (k, m) -> "err(" ^ esc k ^ "|" ^ esc m ^ ")"

let case label canon = print_endline (label ^ " " ^ canon)

(* builders *)
let jobj fields = Json.Object fields
let jstr s = Json.String s
let jnum n = Json.Number n
let jbool b = Json.Bool b
let jarr xs = Json.Array xs

let mkcall ?namespace ?provider_executed ?native id name input : tool_call =
  { id; name; namespace; input; provider_executed; native }

let nasty = "\x00\x01\x1f\"\\\x7f\x80\xff\xc3\xa9\xe2\x86\x92"

let def name desc =
  Tool_updates.define name desc (jobj [ ("type", jstr "object") ])

let defo name desc out =
  Tool_updates.define ~output_schema:out name desc
    (jobj [ ("type", jstr "object"); ("name", jstr name) ])

let ns name tools = Tool_updates.namespace name tools

let usage1 : usage =
  {
    empty_usage with
    context_tokens = Some 100.5;
    input_tokens = Some 0.1;
    output_tokens = Some 20.0;
    total_tokens = Some 120.5;
    cost = Some (1.25, "provider");
    native = Some (jobj [ ("raw", jnum "7") ]);
  }

let usage2 : usage =
  {
    empty_usage with
    input_tokens = Some 0.2;
    output_tokens = Some 5.0;
    reasoning_tokens = Some 3.0;
    cost = Some (0.5, "estimate");
  }

let meter1 : meter = [ ("a", Some 1.0); ("b", None); ("a", Some 9.0) ]
let meter2 : meter = [ ("b", Some 2.0); ("c", Some 3.0) ]

let flow1 : flow = { input = Some meter1; output = None }
let flow2 : flow = { input = Some meter2; output = Some meter1 }

let usage3 : usage =
  {
    empty_usage with
    context_tokens = Some 42.0;
    image = Some flow1;
    experimental = Some meter1;
    cost = Some (2.0, "provider");
  }

let usage4 : usage =
  {
    empty_usage with
    image = Some flow2;
    audio = Some flow1;
    experimental = Some meter2;
    web_searches = Some 1e308;
  }

let resp_of content reason usage : response =
  { message = assistant content; finish_reason = reason; usage }

let declarable_of ((k, names) : decl_desc) =
  match k with
  | 1 -> Some (fun e -> not (List.mem (Tool_updates.entry_name e) names))
  | 2 -> Some (fun e -> List.mem (Tool_updates.entry_name e) names)
  | _ -> None

let placeable_of ((k, idxs) : plc_desc) =
  match k with
  | 1 -> Some (fun _ i -> List.mem i idxs)
  | 2 -> Some (fun _ i -> not (List.mem i idxs))
  | _ -> None

let mkreq ?(tools = []) ?tool_choice ?tool_updates ?encoding_kinds
    ?(decl : decl_desc = (0, [])) ?(plc : plc_desc = (0, [])) messages :
    request =
  request ~tools ?tool_choice ?tool_updates ?encoding_kinds
    ?declarable:(declarable_of decl) ?placeable:(placeable_of plc)
    ~model_id:"m1" ~provider:"p1" messages

(* ---- section: constructors / tool_calls_of ---- *)

let call1 = mkcall "c1" "read" (jobj [ ("path", jstr "a.txt") ])

let call2 =
  mkcall ~namespace:"fs" ~provider_executed:true
    ~native:(jobj [ ("n", jnum "1") ]) "c2" "write"
    (jobj [ ("data", jstr nasty); ("n", jnum "3.50") ])

let call3 = mkcall ~provider_executed:false "c3" "grep" (jarr [ jnum "1" ])

let () =
  case "ctor-user" (msg_canon (user "hello"));
  case "ctor-system" (msg_canon (system "sys"));
  case "ctor-assistant"
    (msg_canon
       (assistant
          [ Text "hi"; Tool_call call1; Other (jobj [ ("x", jbool true) ]) ]));
  case "ctor-tools-empty" (msg_canon (tools_message ()));
  case "ctor-tools"
    (msg_canon
       (tools_message ~add:[ def "read" "Read" ] ~remove:[ "old" ] ()));
  case "ctor-tool-msg"
    (msg_canon (tool_message ~id:"c1" ~name:"read" (jstr "ok")));
  case "ctor-tool-msg-ns"
    (msg_canon
       (tool_message ~id:"c2" ~name:"write" ~namespace:"fs"
          ~native:(jnum "9") (jobj [ ("v", jnum "2") ])));
  let m =
    assistant [ Text "a"; Tool_call call1; Other Json.Null; Tool_call call2 ]
  in
  case "tool-calls-of"
    ("[" ^ String.concat "," (List.map call_canon (tool_calls_of m)) ^ "]");
  case "tool-calls-of-none"
    ("["
    ^ String.concat "," (List.map call_canon (tool_calls_of (user "x")))
    ^ "]");
  case "invalid-call"
    (call_canon
       (invalid_call
          { id = "c9"; name = "bad"; namespace = Some "ns"; raw = "{oops" }))

(* ---- section: pending_calls ---- *)

let tie1 : tool_input_error =
  { id = "c9"; name = "bad"; namespace = None; raw = "{oops" }

let tie2 : tool_input_error =
  { id = "c10"; name = "worse"; namespace = Some "fs"; raw = "" }

let () =
  let r = resp_of [ Tool_call call1; Tool_call call2; Tool_call call3 ] "tool-calls" None in
  case "pending-basic" (pendings_canon (pending_calls r []));
  case "pending-invalid" (pendings_canon (pending_calls r [ tie1; tie2 ]));
  let rl = resp_of [ Tool_call call1 ] "length" None in
  case "pending-length" (pendings_canon (pending_calls rl [ tie1 ]));
  let re = resp_of [] "stop" None in
  case "pending-empty" (pendings_canon (pending_calls re []));
  case "pending-only-invalid" (pendings_canon (pending_calls re [ tie2 ]))

(* ---- section: step_assistant / step_messages / next_request ---- *)

let () =
  let r =
    resp_of [ Text "working"; Tool_call call1; Tool_call call2 ] "tool-calls"
      (Some usage1)
  in
  let calls = pending_calls r [ tie1 ] in
  case "step-assistant" (msg_canon (step_assistant r calls));
  let results : dispatch_result list =
    [
      { result = jstr "file-contents"; events = [] };
      { result = jobj [ ("type", jstr "error"); ("value", jstr "boom") ]; events = [ jnum "1" ] };
      { result = Json.Null; events = [] };
    ]
  in
  (match
     try Ok (step_messages r calls results)
     with Invalid_argument m -> Error m | Failure m -> Error m
   with
  | Ok ms -> case "step-messages" ("ok(" ^ msgs_canon ms ^ ")")
  | Error m -> case "step-messages" ("exc(" ^ esc m ^ ")"));
  (match
     try Ok (step_messages r calls [ { result = jstr "x"; events = [] } ])
     with Invalid_argument m -> Error m | Failure m -> Error m
   with
  | Ok ms -> case "step-messages-short" ("ok(" ^ msgs_canon ms ^ ")")
  | Error m -> case "step-messages-short" ("exc(" ^ esc m ^ ")"));
  let decl = (0, []) and plc = (0, []) in
  let mk_next choice =
    let req = mkreq ?tool_choice:choice [ user "go" ] in
    match
      try Ok (next_request req r calls results)
      with Invalid_argument m -> Error m | Failure m -> Error m
    with
    | Ok q -> "ok(" ^ req_canon decl plc q ^ ")"
    | Error m -> "exc(" ^ esc m ^ ")"
  in
  case "next-required"
    (mk_next (Some { kind = "required"; disable_parallel = Some true }));
  case "next-tool" (mk_next (Some { kind = "tool"; disable_parallel = None }));
  case "next-auto"
    (mk_next (Some { kind = "auto"; disable_parallel = Some false }));
  case "next-none-kind" (mk_next (Some { kind = "none"; disable_parallel = None }));
  case "next-no-choice" (mk_next None);
  case "with-invalid-empty"
    (msg_canon (with_invalid_calls (assistant [ Text "x" ]) []));
  case "with-invalid-two"
    (msg_canon
       (with_invalid_calls (assistant [ Text "x" ]) [ call1; call3 ]))

(* ---- section: usage arithmetic ---- *)

let () =
  case "add-count-none-none" (optf (add_count None None));
  case "add-count-none-some" (optf (add_count None (Some 1.5)));
  case "add-count-some-none" (optf (add_count (Some 2.5) None));
  case "add-count-float" (optf (add_count (Some 0.1) (Some 0.2)));
  case "add-count-negzero" (optf (add_count (Some (-0.0)) (Some 0.0)));
  case "add-count-inf" (optf (add_count (Some (1.0 /. 0.0)) (Some 1.0)));
  case "add-count-nan" (optf (add_count (Some (0.0 /. 0.0)) (Some 1.0)));
  case "add-count-tiny" (optf (add_count (Some 5e-324) (Some 5e-324)));
  case "add-counts-none-left" (meteropt_canon (add_counts None (Some meter1)));
  case "add-counts-none-right" (meteropt_canon (add_counts (Some meter1) None));
  case "add-counts-both-none" (meteropt_canon (add_counts None None));
  case "add-counts-dup" (meteropt_canon (add_counts (Some meter1) (Some meter2)));
  case "add-counts-self" (meteropt_canon (add_counts (Some meter2) (Some meter2)));
  case "add-flow-none" (flowopt_canon (add_flow None (Some flow1)));
  case "add-flow-both" (flowopt_canon (add_flow (Some flow1) (Some flow2)));
  case "add-cost-none" (match add_cost None (Some (1.0, "provider")) with None -> "-" | Some (v, s) -> fcanon v ^ "@" ^ esc s);
  case "add-cost-pp" (match add_cost (Some (1.0, "provider")) (Some (2.0, "provider")) with None -> "-" | Some (v, s) -> fcanon v ^ "@" ^ esc s);
  case "add-cost-pe" (match add_cost (Some (1.0, "provider")) (Some (2.0, "estimate")) with None -> "-" | Some (v, s) -> fcanon v ^ "@" ^ esc s);
  case "add-cost-ee" (match add_cost (Some (1.0, "x")) (Some (2.0, "y")) with None -> "-" | Some (v, s) -> fcanon v ^ "@" ^ esc s);
  case "add-usage-none-none" (usageopt_canon (add_usage None None));
  case "add-usage-none-step" (usageopt_canon (add_usage None (Some usage1)));
  case "add-usage-total-none" (usageopt_canon (add_usage (Some usage1) None));
  case "add-usage-basic" (usageopt_canon (add_usage (Some usage1) (Some usage2)));
  case "add-usage-flows" (usageopt_canon (add_usage (Some usage3) (Some usage4)));
  case "add-usage-ctx-step-none"
    (usageopt_canon
       (add_usage (Some usage1)
          (Some { empty_usage with input_tokens = Some 1.0 })));
  case "add-usage-empty" (usageopt_canon (add_usage (Some empty_usage) (Some empty_usage)))

(* ---- section: collect ---- *)

let ev_text t = Text_delta t
let ev_call c = Tool_call_event c
let ev_tie t = Tool_input_error_event t
let ev_tr id name result = Tool_result_event { id; name; namespace = None; result; native = None }
let ev_trn id name ns result native = Tool_result_event { id; name; namespace = ns; result; native }
let ev_sfin reason usage = Step_finish { reason; usage }
let ev_fin reason usage = Finish { reason; usage }

let collect_case label events =
  match
    try Ok (collect events)
    with Invalid_argument m -> Error ("exc:" ^ m) | Failure m -> Error ("exc:" ^ m)
  with
  | Ok r -> case label (collect_canon r)
  | Error m -> case label ("exc(" ^ esc (String.sub m 4 (String.length m - 4)) ^ ")")

let () =
  collect_case "collect-empty" [];
  collect_case "collect-simple" [ ev_text "hi"; ev_fin "stop" (Some usage1) ];
  collect_case "collect-no-finish" [ ev_text "hi"; ev_sfin "stop" None ];
  collect_case "collect-tool-flow"
    [
      ev_text "let me check";
      ev_call call1;
      ev_sfin "tool-calls" (Some usage1);
      ev_tr "c1" "read" (jstr "contents");
      Step_start;
      ev_text "done";
      ev_fin "stop" (Some usage2);
    ];
  collect_case "collect-invalid-patch"
    [
      ev_call call1;
      ev_tie tie1;
      ev_sfin "tool-calls" None;
      ev_tr "c9" "bad" (jobj [ ("type", jstr "error") ]);
      ev_tr "c1" "read" (jstr "ok");
      ev_fin "stop" None;
    ];
  collect_case "collect-invalid-nomatch"
    [
      ev_tie tie1;
      ev_sfin "tool-calls" None;
      ev_tr "zz" "bad" (jstr "x");
      ev_fin "stop" None;
    ];
  collect_case "collect-result-early"
    [ ev_tr "c1" "read" (jstr "early"); ev_text "hi"; ev_fin "stop" None ];
  collect_case "collect-finish-between"
    [
      ev_text "one";
      ev_sfin "tool-calls" (Some usage1);
      ev_text "dropped";
      ev_fin "stop" (Some usage2);
    ];
  collect_case "collect-second-step"
    [
      ev_text "one";
      ev_sfin "tool-calls" None;
      Step_start;
      ev_text "two";
      ev_call call3;
      ev_fin "stop" None;
    ];
  collect_case "collect-other" [ Other_event; ev_text "x"; Other_event; ev_fin "stop" None ];
  collect_case "collect-dup-result"
    [
      ev_tie tie1;
      ev_sfin "tool-calls" None;
      ev_tr "c9" "bad" (jstr "r1");
      ev_tr "c9" "bad" (jstr "r2");
      ev_fin "stop" None;
    ];
  collect_case "collect-two-invalid"
    [
      ev_tie tie1;
      ev_tie tie2;
      ev_sfin "tool-calls" None;
      ev_tr "c10" "worse" (jstr "r");
      ev_tr "c9" "bad" (jstr "r");
      ev_fin "stop" None;
    ];
  collect_case "collect-invalid-replaced"
    [
      ev_tie tie1;
      ev_sfin "tool-calls" None;
      Step_start;
      ev_tie tie2;
      ev_sfin "tool-calls" None;
      ev_tr "c9" "bad" (jstr "stale");
      ev_tr "c10" "worse" (jstr "fresh");
      ev_fin "stop" None;
    ];
  collect_case "collect-finish-usage-wins"
    [ ev_text "x"; ev_sfin "stop" (Some usage1); ev_fin "stop" (Some usage2) ];
  collect_case "collect-double-finish"
    [ ev_text "x"; ev_fin "stop" (Some usage1); ev_fin "length" (Some usage2) ];
  collect_case "collect-result-native"
    [
      ev_call call2;
      ev_sfin "tool-calls" None;
      ev_trn "c2" "write" (Some "fs") (jstr "done") (Some (jnum "5"));
      ev_fin "stop" None;
    ];
  collect_case "collect-empty-step" [ ev_sfin "stop" None; ev_fin "stop" None ];
  collect_case "collect-text-after-finish"
    [ ev_fin "stop" None; ev_text "late"; ev_fin "stop" (Some usage1) ]

(* ---- section: tools_update / adds_tools / tool_update_kinds ---- *)

let () =
  case "tools-update-system"
    (optchanges_canon (tools_update (tools_message ~add:[ def "a" "A" ] ())));
  case "tools-update-user" (optchanges_canon (tools_update (user "x")));
  case "tools-update-system-none" (optchanges_canon (tools_update (system "s")));
  let user_with_tools =
    { (user "x") with tools = Some { add = [ def "a" "A" ]; remove = [] } }
  in
  case "tools-update-user-with-tools" (optchanges_canon (tools_update user_with_tools));
  case "adds-tools-yes"
    (bool_s (adds_tools (mkreq [ tools_message ~add:[ def "a" "A" ] (); user "x" ])));
  case "adds-tools-no"
    (bool_s (adds_tools (mkreq [ tools_message ~remove:[ "a" ] (); user "x" ])));
  case "adds-tools-empty" (bool_s (adds_tools (mkreq [])));
  case "kinds-basic"
    (strlist_canon
       (tool_update_kinds
          (mkreq ~tool_updates:[ "add"; "remove"; "replace" ]
             ~encoding_kinds:[ "remove"; "add" ] [])));
  case "kinds-dup"
    (strlist_canon
       (tool_update_kinds
          (mkreq ~tool_updates:[ "add"; "add"; "bogus" ]
             ~encoding_kinds:[ "add" ] [])));
  case "kinds-no-updates"
    (strlist_canon (tool_update_kinds (mkreq ~encoding_kinds:[ "add" ] [])));
  case "kinds-no-encoding"
    (strlist_canon (tool_update_kinds (mkreq ~tool_updates:[ "add" ] [])));
  case "kinds-empty"
    (strlist_canon
       (tool_update_kinds (mkreq ~tool_updates:[] ~encoding_kinds:[] [])))

(* ---- section: plan ---- *)

let plan_case label decl plc req supported =
  case label (req_canon decl plc (plan req supported))

let () =
  let d0 = (0, []) and p0 = (0, []) in
  plan_case "plan-no-markers" d0 p0 (mkreq ~tools:[ def "read" "R" ] [ user "x" ]) [ "add" ];
  plan_case "plan-empty" d0 p0 (mkreq []) [ "add"; "remove"; "replace" ];
  (* marker before first turn folds *)
  plan_case "plan-fold-early" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [ tools_message ~add:[ def "grep" "G" ] (); user "x" ])
    [ "add"; "remove"; "replace" ];
  (* marker after first turn, native add *)
  plan_case "plan-native-add" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~add:[ def "grep" "G" ] (); assistant [ Text "y" ] ])
    [ "add"; "remove"; "replace" ];
  (* unsupported kind folds *)
  plan_case "plan-unsupported" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~add:[ def "grep" "G" ] () ])
    [ "remove" ];
  (* replace of declared name *)
  plan_case "plan-replace" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~add:[ def "read" "R2" ] () ])
    [ "replace" ];
  plan_case "plan-replace-unsupported" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~add:[ def "read" "R2" ] () ])
    [ "add" ];
  (* remove current tool *)
  plan_case "plan-remove" d0 p0
    (mkreq ~tools:[ def "read" "R"; def "grep" "G" ]
       [ user "x"; tools_message ~remove:[ "grep" ] () ])
    [ "remove" ];
  (* remove ghost: no remove kind, marker dropped *)
  plan_case "plan-remove-ghost" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~remove:[ "ghost" ] () ])
    [];
  (* remove then re-add: replace kind (declared even though removed) *)
  plan_case "plan-remove-readd" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [
         user "x";
         tools_message ~remove:[ "read" ] ();
         tools_message ~add:[ def "read" "R2" ] ();
       ])
    [ "remove"; "replace" ];
  (* add+remove same name in one marker: not in removed *)
  plan_case "plan-add-remove-same" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~add:[ def "read" "R2" ] ~remove:[ "read" ] () ])
    [ "replace" ];
  (* namespace redefinition withdraws inner tool -> remove kind *)
  plan_case "plan-ns-withdraw" d0 p0
    (mkreq
       ~tools:[ ns "fs" [ def "read" "R"; def "write" "W" ] ]
       [ user "x"; tools_message ~add:[ ns "fs" [ def "read" "R" ] ] () ])
    [ "replace" ];
  plan_case "plan-ns-withdraw-remove" d0 p0
    (mkreq
       ~tools:[ ns "fs" [ def "read" "R"; def "write" "W" ] ]
       [ user "x"; tools_message ~add:[ ns "fs" [ def "read" "R" ] ] () ])
    [ "replace"; "remove" ];
  (* cut: later non-native folds earlier native *)
  plan_case "plan-cut" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [
         user "x";
         tools_message ~add:[ def "grep" "G" ] ();
         tools_message ~remove:[ "read" ] ();
         assistant [ Text "y" ];
       ])
    [ "add" ];
  (* kept marker with content: tools cleared, tool_id cleared *)
  let marker_with_content =
    {
      (tools_message ~remove:[ "ghost" ] ()) with
      content = [ Text "note" ];
      tool_id = Some "tid";
      tool_name = Some "tn";
    }
  in
  plan_case "plan-marker-content" d0 p0
    (mkreq ~tools:[ def "read" "R" ] [ user "x"; marker_with_content ])
    [ "add"; "remove"; "replace" ];
  (* all-system conversation: first_turn = -1, nothing native *)
  plan_case "plan-all-system" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [ system "s"; tools_message ~add:[ def "grep" "G" ] () ])
    [ "add"; "remove"; "replace" ];
  (* declarable deny *)
  plan_case "plan-declarable-deny" (1, [ "grep" ]) p0
    (mkreq ~decl:(1, [ "grep" ]) ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~add:[ def "grep" "G" ] () ])
    [ "add" ];
  plan_case "plan-declarable-allow" (2, [ "grep" ]) p0
    (mkreq ~decl:(2, [ "grep" ]) ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~add:[ def "grep" "G" ] () ])
    [ "add" ];
  (* declarable applies to removed entries too *)
  plan_case "plan-declarable-removed" (1, [ "read" ]) p0
    (mkreq ~decl:(1, [ "read" ]) ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~remove:[ "read" ] () ])
    [ "remove" ];
  (* placeable *)
  plan_case "plan-placeable-no" d0 (1, [ 5 ])
    (mkreq ~plc:(1, [ 5 ]) ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~add:[ def "grep" "G" ] () ])
    [ "add" ];
  plan_case "plan-placeable-yes" d0 (1, [ 1 ])
    (mkreq ~plc:(1, [ 1 ]) ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~add:[ def "grep" "G" ] () ])
    [ "add" ];
  plan_case "plan-placeable-not" d0 (2, [ 1 ])
    (mkreq ~plc:(2, [ 1 ]) ~tools:[ def "read" "R" ]
       [ user "x"; tools_message ~add:[ def "grep" "G" ] () ])
    [ "add" ];
  (* two markers, second native only *)
  plan_case "plan-two-markers" d0 p0
    (mkreq ~tools:[ def "read" "R" ]
       [
         tools_message ~add:[ def "a" "A" ] ();
         user "x";
         tools_message ~add:[ def "b" "B" ] ();
       ])
    [ "add" ];
  (* marker adds duplicate names: kinds has replace for second? declared grows only between steps *)
  plan_case "plan-dup-add" d0 p0
    (mkreq ~tools:[]
       [ user "x"; tools_message ~add:[ def "a" "A1"; def "a" "A2" ] () ])
    [ "add" ];
  (* plan_tool_updates / fold_tool_updates *)
  let req_kinds =
    mkreq ~tool_updates:[ "add" ] ~encoding_kinds:[ "add"; "remove" ]
      ~tools:[ def "read" "R" ]
      [ user "x"; tools_message ~add:[ def "grep" "G" ] () ]
  in
  case "plan-tool-updates" (req_canon d0 p0 (plan_tool_updates req_kinds));
  case "fold-tool-updates" (req_canon d0 p0 (fold_tool_updates req_kinds));
  let req_kinds2 =
    mkreq ~tool_updates:[ "add" ] ~encoding_kinds:[ "remove" ]
      ~tools:[ def "read" "R" ]
      [ user "x"; tools_message ~add:[ def "grep" "G" ] () ]
  in
  case "plan-tool-updates-filtered" (req_canon d0 p0 (plan_tool_updates req_kinds2))

(* ---- section: map_tool_updates ---- *)

let map_f_of kind entry =
  match kind with
  | 1 -> List.rev
  | 2 -> fun _ -> []
  | 3 -> fun xs -> xs @ [ entry ]
  | _ -> fun xs -> xs

let () =
  let d0 = (0, []) and p0 = (0, []) in
  let req =
    mkreq ~tools:[ def "read" "R" ]
      [
        user "x";
        tools_message ~add:[ def "a" "A"; def "b" "B" ] ~remove:[ "read" ] ();
        system "plain";
        tools_message ~add:[ def "c" "C" ] ();
      ]
  in
  case "map-identity" (req_canon d0 p0 (map_tool_updates req (map_f_of 0 (def "z" "Z"))));
  case "map-reverse" (req_canon d0 p0 (map_tool_updates req (map_f_of 1 (def "z" "Z"))));
  case "map-empty" (req_canon d0 p0 (map_tool_updates req (map_f_of 2 (def "z" "Z"))));
  case "map-append" (req_canon d0 p0 (map_tool_updates req (map_f_of 3 (def "z" "Z"))));
  case "map-no-markers"
    (req_canon d0 p0 (map_tool_updates (mkreq [ user "x" ]) (map_f_of 1 (def "z" "Z"))))

(* ---- section: validate_tools / validate_prompt_messages ---- *)

let () =
  case "validate-ok" (unit_canon (validate_tools [ def "a" "A"; def "b" "B" ]));
  case "validate-empty" (unit_canon (validate_tools []));
  case "validate-dup" (unit_canon (validate_tools [ def "a" "A"; def "a" "A2" ]));
  case "validate-ns-dup"
    (unit_canon (validate_tools [ ns "fs" [ def "a" "A"; def "a" "A2" ] ]));
  case "validate-ns-ok"
    (unit_canon (validate_tools [ def "a" "A"; ns "fs" [ def "a" "A" ] ]));
  case "validate-two-ns-same"
    (unit_canon
       (validate_tools [ ns "fs" [ def "a" "A" ]; ns "fs" [ def "a" "A" ] ]));
  case "validate-def-vs-ns-name"
    (unit_canon (validate_tools [ def "fs" "F"; ns "fs" [ def "a" "A" ] ]));
  case "validate-nested-ns"
    (unit_canon
       (validate_tools [ ns "a" [ ns "b" [ def "x" "X"; def "x" "X2" ] ] ]));
  case "validate-nested-prefix"
    (unit_canon
       (validate_tools [ ns "a" [ def "b.x" "BX" ]; ns "a.b" [ def "x" "X" ] ]));
  case "prompt-some-none"
    (unit_canon (validate_prompt_messages ~prompt:(Some "p") ~messages:None));
  case "prompt-none-some"
    (unit_canon (validate_prompt_messages ~prompt:None ~messages:(Some [])));
  case "prompt-both"
    (unit_canon (validate_prompt_messages ~prompt:(Some "p") ~messages:(Some [])));
  case "prompt-neither"
    (unit_canon (validate_prompt_messages ~prompt:None ~messages:None))

(* ---- section: run_loop ---- *)

type exec_desc = int * Json.t * string * (string * bool * Json.t * string) list

let exec_of ((k, value, msg, rows) : exec_desc) =
  match k with
  | 0 -> fun j -> Ok j
  | 1 -> fun _ -> Ok value
  | 3 ->
      fun j ->
        (match List.find_opt (fun (k, _, _, _) -> k = jcanon j) rows with
        | Some (_, true, v, _) -> Ok v
        | Some (_, false, _, m) -> Error m
        | None -> Error msg)
  | _ -> fun _ -> Error msg

let tmo_of (k, value) =
  match k with
  | 1 -> Some (fun _ -> value)
  | 2 -> Some (fun v -> jobj [ ("wrapped", v) ])
  | 3 -> Some (fun v -> jarr [ v ])
  | _ -> None

let valid_of k =
  match k with
  | 1 -> Some (fun _ -> true)
  | 2 -> Some (fun _ -> false)
  | 3 -> Some (function Json.Object _ -> true | _ -> false)
  | 4 -> Some (function Json.String _ -> true | _ -> false)
  | _ -> None

let mktool ?namespace ?(tmo = (0, Json.Null)) ?(valid = 0) name exec : loop_tool =
  loop_tool ?namespace ?to_model_output:(tmo_of tmo) ?output_valid:(valid_of valid)
    name (exec_of exec)

let until_of (k, n, reason) : (response list -> bool) option =
  match k with
  | 1 -> Some (fun steps -> List.length steps >= n)
  | 2 ->
      Some
        (fun steps ->
          match List.rev steps with
          | last :: _ -> last.finish_reason = reason
          | [] -> false)
  | 3 -> Some (fun _ -> true)
  | 4 -> Some (fun _ -> false)
  | _ -> None

let step_in ?(invalid = []) ?stream_error ?usage events reason : step_input =
  { events; finish_reason = reason; usage; invalid; stream_error }

let loop_case label decl plc initial tools steps until =
  match run_loop ~initial ~tools ~steps ?until:(until_of until) () with
  | Ok o -> case label ("ok(" ^ outcome_canon decl plc o ^ ")")
  | Error e -> case label ("err(" ^ esc e ^ ")")

let () =
  let d0 = (0, []) and p0 = (0, []) in
  let init = mkreq ~tools:[ def "read" "R" ] [ user "go" ] in
  let read_echo = mktool "read" (0, Json.Null, "", []) in
  loop_case "loop-simple-stop" d0 p0 init [ read_echo ]
    [ step_in [ ev_text "answer" ] "stop" ] (0, 0, "");
  loop_case "loop-empty-steps" d0 p0 init [ read_echo ] [] (0, 0, "");
  loop_case "loop-stream-error" d0 p0 init [ read_echo ]
    [ step_in ~stream_error:"net down" [ ev_text "x" ] "stop" ] (0, 0, "");
  loop_case "loop-tool-echo" d0 p0 init [ read_echo ]
    [
      step_in [ ev_call call1 ] "tool-calls" ~usage:usage1;
      step_in [ ev_text "final" ] "stop" ~usage:usage2;
    ]
    (0, 0, "");
  loop_case "loop-tool-fixed-string" d0 p0 init
    [ mktool "read" (1, jstr "plain text", "", []) ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-tool-fixed-object" d0 p0 init
    [ mktool "read" (1, jobj [ ("k", jnum "1") ], "", []) ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-tool-tagged-passthrough" d0 p0 init
    [
      mktool "read"
        (1, jobj [ ("type", jstr "text"); ("value", jstr "already") ], "", []);
    ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-tool-content-valid" d0 p0 init
    [
      mktool "read"
        ( 1,
          jobj
            [
              ("type", jstr "content");
              ( "value",
                jarr
                  [
                    jobj [ ("type", jstr "text"); ("text", jstr "hi") ];
                    jobj
                      [
                        ("type", jstr "file");
                        ("uri", jstr "u");
                        ("mime", jstr "m");
                      ];
                  ] );
            ],
          "",
          [] );
    ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-tool-content-invalid" d0 p0 init
    [
      mktool "read"
        ( 1,
          jobj
            [
              ("type", jstr "content");
              ("value", jarr [ jobj [ ("type", jstr "text") ] ]);
            ],
          "",
          [] );
    ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-tool-error" d0 p0 init
    [ mktool "read" (2, Json.Null, "disk gone", []) ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "recovered" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-unknown-tool" d0 p0 init [ read_echo ]
    [
      step_in [ ev_call (mkcall "c7" "nope" Json.Null) ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-unknown-tool-ns" d0 p0 init [ read_echo ]
    [
      step_in [ ev_call (mkcall ~namespace:"fs" "c7" "nope" Json.Null) ]
        "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-invalid-input" d0 p0 init [ read_echo ]
    [
      step_in ~invalid:[ tie1 ] [ ev_text "trying" ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-length-stop" d0 p0 init [ read_echo ]
    [ step_in [ ev_call call1 ] "length" ] (0, 0, "");
  loop_case "loop-provider-executed" d0 p0 init [ read_echo ]
    [ step_in [ ev_call call2 ] "tool-calls" ] (0, 0, "");
  loop_case "loop-output-invalid" d0 p0 init
    [ mktool ~valid:2 "read" (0, Json.Null, "", []) ]
    [ step_in [ ev_call call1 ] "tool-calls" ] (0, 0, "");
  loop_case "loop-output-valid-obj" d0 p0 init
    [ mktool ~valid:3 "read" (1, jstr "notobj", "", []) ]
    [ step_in [ ev_call call1 ] "tool-calls" ] (0, 0, "");
  loop_case "loop-tmo-wrap" d0 p0 init
    [ mktool ~tmo:(2, Json.Null) "read" (1, jnum "42", "", []) ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-tmo-fixed-tagged" d0 p0 init
    [
      mktool
        ~tmo:(1, jobj [ ("type", jstr "error"); ("value", jstr "projected") ])
        "read" (0, Json.Null, "", []);
    ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-tmo-array" d0 p0 init
    [ mktool ~tmo:(3, Json.Null) "read" (1, jstr "x", "", []) ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-exec-table" d0 p0 init
    [
      mktool "read"
        ( 3,
          Json.Null,
          "unscripted",
          [
            (jcanon call1.input, true, jstr "hit", "");
            (jcanon (jobj [ ("path", jstr "b") ]), false, Json.Null, "miss-err");
          ] );
    ]
    [
      step_in
        [ ev_call call1; ev_call (mkcall "c8" "read" (jobj [ ("path", jstr "b") ])) ]
        "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-exec-table-fallback" d0 p0 init
    [ mktool "read" (3, Json.Null, "unscripted", []) ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-ns-tool" d0 p0 init
    [ mktool ~namespace:"fs" "write" (1, jstr "written", "", []) ]
    [
      step_in [ ev_call call2 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-ns-tool-dotted-name" d0 p0 init
    [ mktool "fs.write" (1, jstr "written", "", []) ]
    [
      step_in [ ev_call call2 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-until-len" d0 p0 init [ read_echo ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "never" ] "stop";
    ]
    (1, 1, "");
  loop_case "loop-until-reason" d0 p0 init [ read_echo ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "never" ] "stop";
    ]
    (2, 0, "tool-calls");
  loop_case "loop-until-true" d0 p0 init [ read_echo ]
    [ step_in [ ev_call call1 ] "tool-calls" ] (3, 0, "");
  loop_case "loop-until-false" d0 p0 init [ read_echo ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (4, 0, "");
  loop_case "loop-multi-step-usage" d0 p0 init [ read_echo ]
    [
      step_in [ ev_call call1 ] "tool-calls" ~usage:usage1;
      step_in [ ev_call call1 ] "tool-calls" ~usage:usage2;
      step_in [ ev_text "final" ] "stop" ~usage:usage3;
    ]
    (0, 0, "");
  loop_case "loop-second-stream-error" d0 p0 init [ read_echo ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in ~stream_error:"mid fail" [ ev_text "x" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-failure-stops-execution" d0 p0 init
    [
      mktool ~valid:2 "read" (0, Json.Null, "", []);
      mktool "grep" (1, jstr "g", "", []);
    ]
    [
      step_in [ ev_call call1; ev_call call3 ] "tool-calls";
      step_in [ ev_text "never" ] "stop";
    ]
    (0, 0, "");
  loop_case "loop-other-events-filtered" d0 p0 init [ read_echo ]
    [
      step_in
        [ Other_event; ev_text "a"; ev_tie tie1; ev_call call1 ]
        "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "");
  (* tool_choice forced -> auto on next request *)
  let init_forced =
    mkreq ~tool_choice:{ kind = "required"; disable_parallel = Some true }
      ~tools:[ def "read" "R" ] [ user "go" ]
  in
  loop_case "loop-forced-choice" d0 p0 init_forced [ read_echo ]
    [
      step_in [ ev_call call1 ] "tool-calls";
      step_in [ ev_text "done" ] "stop";
    ]
    (0, 0, "")

(* ---- section: text_answer ---- *)

let () =
  case "text-stop" (text_canon (text_answer ~finish_reason:"stop" ~partial:"hello" ()));
  case "text-stop-empty" (text_canon (text_answer ~finish_reason:"stop" ~partial:"" ()));
  case "text-length" (text_canon (text_answer ~finish_reason:"length" ~partial:"part" ()));
  case "text-refusal"
    (text_canon (text_answer ~finish_reason:"content-filter" ~raw:"refusal" ~partial:"" ()));
  case "text-raw-other"
    (text_canon (text_answer ~finish_reason:"length" ~raw:"other" ~partial:"x" ()));
  case "text-built"
    (text_canon (text_answer ~built:true ~finish_reason:"stop" ~partial:"x" ()));
  case "text-has-tools"
    (text_canon (text_answer ~has_tools:true ~finish_reason:"stop" ~partial:"x" ()));
  case "text-has-choice"
    (text_canon (text_answer ~has_tool_choice:true ~finish_reason:"stop" ~partial:"x" ()));
  case "text-has-tool-msgs"
    (text_canon
       (text_answer ~has_tool_messages:true ~finish_reason:"length" ~partial:"x" ()));
  case "text-refusal-but-built"
    (text_canon
       (text_answer ~built:true ~finish_reason:"stop" ~raw:"refusal" ~partial:"x" ()))

(* ---- section: json round-trip sanity via collect ---- *)

let () =
  collect_case "collect-nasty-text" [ ev_text nasty; ev_fin "stop" None ];
  collect_case "collect-nasty-call"
    [ ev_call call2; ev_sfin "tool-calls" None; ev_fin "stop" None ]
