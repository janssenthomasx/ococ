(* Differential oracle for codemode_agents_wire: runs the real
   lib/codemode_agents_wire.ml against mirror stubs (tests/stubs/)
   plus the real Message/Json/Model_ref/Tui_util modules, with a
   scripted runner (turn steps) and scripted generate. Mirrors
   codemode_agents_wire_harness.sla line for line. *)

module W = Codemode_agents_wire
module CE = Codemode_exec

(* ---------- rendering ---------- *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if n >= 32 && n <= 126 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents buf

let rec render = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> "i:" ^ string_of_int i
  | Message.Float f -> "f:" ^ Printf.sprintf "%g" f
  | Message.String s -> "\"" ^ esc s ^ "\""
  | Message.Array items ->
      "[" ^ String.concat "," (List.map render items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> k ^ "=" ^ render v) fields)
      ^ "}"

let rec render_jt = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number raw -> "n:" ^ raw
  | Json.String s -> "\"" ^ esc s ^ "\""
  | Json.Array items ->
      "[" ^ String.concat "," (List.map render_jt items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> k ^ "=" ^ render_jt v) fields)
      ^ "}"

let render_model = function
  | None -> "-"
  | Some (m : Message.model_ref) ->
      m.providerID ^ "/" ^ m.id
      ^ (match m.variant with None -> "" | Some v -> "#" ^ v)

let render_output (o : CE.output_schema) =
  (if o.wrapped then "wrapped:" else "plain:") ^ render o.json

let res_str = function
  | Ok v -> "OK " ^ render v
  | Error (e : CE.call_error) ->
      Printf.sprintf "ERR limit=%s [%s]" (if e.limit then "true" else "false")
        (esc e.message)

let hres_str = function
  | Ok v -> "OK " ^ render v
  | Error e -> "ERR [" ^ esc e ^ "]"

let dres_str = function
  | Ok v -> "OK " ^ render v
  | Error (d : CE.diagnostic) ->
      Printf.sprintf "DIAG %s [%s]" d.kind (esc d.message)

let sres_str = function
  | Ok v -> "OK [" ^ esc v ^ "]"
  | Error e -> "ERR [" ^ esc e ^ "]"

let bool_str b = if b then "true" else "false"
let opt_str = function None -> "-" | Some s -> esc s

let line name value = Printf.printf "%s %s\n" name value
let line_b name value = Printf.printf "%s [%s]\n" name (esc value)
let section name = Printf.printf "== %s\n" name

(* ---------- scripted env ---------- *)

let persist_log : string list ref = ref []
let stop_log : string list ref = ref []
let resume_log : string list ref = ref []
let run_log : string list ref = ref []
let auth_log : string list ref = ref []

type gen_call = {
  model : Message.model_ref option;
  system : string option;
  prompt : string;
  output : CE.output_schema option;
}

let gen_log : gen_call list ref = ref []

let run_script : (Message.t list * (unit, CE.call_error) result) list ref =
  ref []

let gen_script : (Message.json, CE.call_error) result list ref = ref []

let push_run msgs result = run_script := !run_script @ [ (msgs, result) ]
let push_run_ok msgs = push_run msgs (Ok ())
let push_run_err msg limit = push_run [] (Error (CE.call_error ~limit msg))
let push_gen r = gen_script := !gen_script @ [ r ]
let push_gen_ok v = push_gen (Ok v)
let push_gen_err msg limit = push_gen (Error (CE.call_error ~limit msg))

let store = Session_store.create_store ()

let get_ok = function Ok v -> v | Error _ -> failwith "get_ok"

let parent =
  get_ok
    (Session_store.create store ~agent:"build"
       ~model:{ Message.id = "m1"; providerID = "prov"; variant = None }
       ~title:"parent" ())

let () =
  parent.metadata <-
    Some
      [
        ("keep", Json.Number "1");
        ("codemodeAgent", Json.String "stale");
      ];
  parent.permissions <- Some (Json.Object [ ("p", Json.Bool true) ])

let agents =
  Agent.registry_of
    [
      {
        Agent.id = "general";
        mode = Agent.Subagent;
        model =
          Some
            (Model_ref.make ~provider_id:"prov" ~model_id:"gm" ~variant:"v1"
               ());
      };
      { Agent.id = "build"; mode = Agent.Primary; model = None };
      { Agent.id = "explore"; mode = Agent.Subagent; model = None };
      { Agent.id = "denied"; mode = Agent.Subagent; model = None };
      { Agent.id = "allmode"; mode = Agent.All; model = None };
    ]

let catalog : Models_catalog.catalog =
  [
    {
      Models_catalog.id = "m1";
      provider_id = "prov";
      variants = [ { Models_catalog.id = "minimal" }; { id = "none" } ];
    };
    {
      id = "m2";
      provider_id = "prov";
      variants = [ { id = "low" }; { id = "minimal" } ];
    };
    { id = "m3"; provider_id = "prov"; variants = [] };
    { id = "m1"; provider_id = "other"; variants = [ { id = "low" } ] };
    { id = "gm"; provider_id = "prov"; variants = [ { id = "low" } ] };
  ]

let env : W.env =
  {
    store;
    agents;
    catalog;
    parent_id = parent.id;
    depth_limit = 2;
    authorize =
      (fun id ->
        auth_log := !auth_log @ [ id ];
        id <> "denied");
    run_turn =
      (fun child ->
        run_log := !run_log @ [ child.id ];
        match !run_script with
        | [] -> Ok ()
        | (msgs, result) :: rest ->
            run_script := rest;
            List.iter (fun m -> ignore (Session.add_message child m)) msgs;
            result);
    generate =
      (fun ~model ~system ~prompt ~output ->
        gen_log := !gen_log @ [ { model; system; prompt; output } ];
        match !gen_script with
        | [] -> Error (CE.call_error "generate script exhausted")
        | r :: rest ->
            gen_script := rest;
            r);
    persist = (fun s -> persist_log := !persist_log @ [ s.id ]);
    stop =
      (fun id ->
        stop_log :=
          !stop_log @ [ id ^ "@" ^ (if W.is_stopping id then "1" else "0") ]);
  }

let env_with ?parent_id ?depth_limit () =
  {
    env with
    parent_id = Option.value parent_id ~default:env.parent_id;
    depth_limit = Option.value depth_limit ~default:env.depth_limit;
  }

(* ---------- message builders ---------- *)

let dummy_model : Message.model_ref =
  { id = "m"; providerID = "p"; variant = None }

let amsg id text =
  Message.assistant ~id ~agent:"general" ~model:dummy_model
    [ Message.Text { text; native = None } ]

let amsg_err id type_ message =
  Message.assistant ~id ~agent:"general" ~model:dummy_model
    ~error:
      { Message.type_; message; status = None; retryAfterMs = None }
    []

let amsg_parts id parts =
  Message.assistant ~id ~agent:"general" ~model:dummy_model parts

let text_part text = Message.Text { text; native = None }

let reasoning_part text =
  Message.Reasoning
    { text; native = None; time_created = None; time_completed = None }

let tool_part name state =
  Message.Tool
    {
      id = "call";
      name;
      executed = None;
      native = None;
      state;
      time_created = 0L;
      time_ran = None;
      time_completed = None;
    }

let completed input =
  Message.Completed { input; content = []; metadata = None }

let tool_err_state input =
  Message.Error
    {
      input;
      error =
        {
          Message.type_ = "tool";
          message = "tool failed";
          status = None;
          retryAfterMs = None;
        };
      content = None;
      metadata = None;
    }

let so_tool input = tool_part "structured_output" (completed input)

(* ---------- schemas ---------- *)

let obj fields = Message.Object fields
let str s = Message.String s
let int i = Message.Int i
let flt f = Message.Float f
let arr xs = Message.Array xs
let boolean b = Message.Bool b

let schema_answer =
  obj
    [
      ("type", str "object");
      ( "properties",
        obj [ ("answer", obj [ ("type", str "integer") ]) ] );
      ("required", arr [ str "answer" ]);
    ]

let schema_answer_ap =
  obj
    [
      ("type", str "object");
      ( "properties",
        obj [ ("answer", obj [ ("type", str "integer") ]) ] );
      ("required", arr [ str "answer" ]);
      ("additionalProperties", boolean false);
    ]

let schema_ok =
  obj
    [
      ("type", str "object");
      ("properties", obj [ ("ok", obj [ ("type", str "boolean") ]) ]);
      ("required", arr [ str "ok" ]);
    ]

let output_answer : CE.output_schema =
  { json = schema_answer; wrapped = false }

let output_ok : CE.output_schema = { json = schema_ok; wrapped = false }

let wrapped_str_output : CE.output_schema =
  {
    json =
      obj
        [
          ("type", str "object");
          ( "properties",
            obj [ ("value", obj [ ("type", str "string") ]) ] );
          ("required", arr [ str "value" ]);
          ("additionalProperties", boolean false);
        ];
    wrapped = true;
  }

(* ---------- dumps ---------- *)

let part_str = function
  | Message.Text { text; _ } -> "text:[" ^ esc text ^ "]"
  | Message.Reasoning { text; _ } -> "reasoning:[" ^ esc text ^ "]"
  | Message.Compaction_part _ -> "compaction"
  | Message.Tool { name; state; _ } -> (
      let st = Message.tool_state_status state in
      match state with
      | Message.Completed { input; _ } | Message.Running { input; _ }
      | Message.Error { input; _ } ->
          "tool:" ^ name ^ ":" ^ st ^ ":" ^ render (obj input)
      | Message.Streaming { input } ->
          "tool:" ^ name ^ ":" ^ st ^ ":[" ^ esc input ^ "]")

let dump_msg = function
  | Message.User { text; _ } -> Printf.printf "msg user [%s]\n" (esc text)
  | Message.Assistant { content; error; _ } ->
      let err =
        match error with
        | None -> "-"
        | Some e -> e.Message.type_ ^ ":" ^ esc e.message
      in
      let text =
        content
        |> List.filter_map (function
             | Message.Text t -> Some t.text
             | _ -> None)
        |> String.concat ""
      in
      Printf.printf "msg assistant text=[%s] err=%s parts=%s\n" (esc text)
        err
        (String.concat ";" (List.map part_str content))
  | Message.Synthetic { base; text; description } ->
      let meta =
        match base.metadata with
        | None -> "-"
        | Some fields -> render (obj fields)
      in
      Printf.printf "msg synthetic id=%s text=[%s] desc=%s meta=%s\n" base.id
        (esc text) (opt_str description) meta
  | Message.System { text; _ } ->
      Printf.printf "msg system [%s]\n" (esc text)
  | Message.Skill { text; _ } -> Printf.printf "msg skill [%s]\n" (esc text)
  | _ -> Printf.printf "msg other\n"

let dump_session (s : Session.t) =
  let meta =
    match s.metadata with
    | None -> "-"
    | Some fields -> render_jt (Json.Object fields)
  in
  let perm =
    match s.permissions with None -> "-" | Some p -> render_jt p
  in
  Printf.printf
    "sess %s parent=%s agent=%s title=%s model=%s meta=%s perm=%s hist=%d\n"
    s.id (opt_str s.parentID) (opt_str s.agent) (opt_str s.title)
    (render_model s.model) meta perm
    (List.length (Session.history s));
  List.iter dump_msg (Session.history s)

let dump_logs () =
  Printf.printf "logs persist=[%s] stop=[%s] repl=[%s] resume=[%s] run=[%s] auth=[%s]\n"
    (String.concat "," !persist_log)
    (String.concat "," !stop_log)
    (String.concat "," !Session_deep.repl_log)
    (String.concat "," !resume_log)
    (String.concat "," !run_log)
    (String.concat "," !auth_log);
  Printf.printf "genlog %d\n" (List.length !gen_log);
  List.iteri
    (fun i (g : gen_call) ->
      Printf.printf "gen%d model=%s sys=%s out=%s prompt=[%s]\n" i
        (render_model g.model) (opt_str g.system)
        (match g.output with None -> "-" | Some o -> render_output o)
        (esc g.prompt))
    !gen_log

let newest_child () =
  match Session_store.children store parent.id with
  | [] -> failwith "no child"
  | cs -> List.nth cs (List.length cs - 1)

let get_session id =
  match Session_store.get store id with
  | Some s -> s
  | None -> failwith ("no session " ^ id)

let deliver session_id job_id status ?output ?error () =
  W.deliver_notice ~store ~persist:env.persist
    ~resume:(fun s -> resume_log := !resume_log @ [ s.id ])
    ~session_id ~job_id ~status ?output ?error ()

(* ---------- pure helpers ---------- *)

let () =
  section "pure";
  line_b "c_metadata_key" W.metadata_key;
  line_b "c_output_tool" W.output_tool;
  line_b "c_default_agent" W.default_agent;
  line "c_llm_attempts" (string_of_int W.llm_attempts);
  line_b "c_reminder" W.reminder_prompt;
  let jm name v = line name (render_jt (W.json_of_message v)) in
  jm "jm_null" Message.Null;
  jm "jm_true" (boolean true);
  jm "jm_false" (boolean false);
  jm "jm_int0" (int 0);
  jm "jm_intneg" (int (-123));
  jm "jm_f1" (flt 1.5);
  jm "jm_f2" (flt 0.1);
  jm "jm_f3" (flt 100000.0);
  jm "jm_f4" (flt 1000000.0);
  jm "jm_f5" (flt 0.0001);
  jm "jm_f6" (flt 0.00001);
  jm "jm_f7" (flt 123456789.0);
  jm "jm_f8" (flt (-0.0));
  jm "jm_f9" (flt 2.5);
  jm "jm_f10" (flt 1e20);
  jm "jm_f11" (flt 5e-324);
  jm "jm_f12" (flt infinity);
  jm "jm_f13" (flt neg_infinity);
  jm "jm_f14" (flt nan);
  jm "jm_f15" (flt 0.30000000000000004);
  jm "jm_f16" (flt 1234.5678);
  jm "jm_f17" (flt 999999.5);
  jm "jm_f18" (flt 9999999.0);
  jm "jm_f19" (flt 0.0000999999);
  jm "jm_str" (str "a\nb\"c\\d\x01\x7f");
  jm "jm_arr" (arr [ int 1; flt 2.5; str "x"; Message.Null ]);
  jm "jm_obj"
    (obj [ ("k", arr []); ("f", flt 0.30000000000000004); ("n", obj []) ]);
  let mj name v = line name (render (W.message_of_json v)) in
  let num raw = Json.Number raw in
  mj "mj_42" (num "42");
  mj "mj_neg7" (num "-7");
  mj "mj_35" (num "3.5");
  mj "mj_1e3" (num "1e3");
  mj "mj_neg0" (num "-0");
  mj "mj_0" (num "0");
  mj "mj_max" (num "4611686018427387903");
  mj "mj_over" (num "4611686018427387904");
  mj "mj_negmax" (num "-4611686018427387904");
  mj "mj_hex" (num "0x10");
  mj "mj_oct" (num "0o17");
  mj "mj_bin" (num "0b101");
  mj "mj_us1" (num "1_000");
  mj "mj_us2" (num "1__2");
  mj "mj_us3" (num "1_");
  mj "mj_us4" (num "_1");
  mj "mj_us5" (num "0x_1");
  mj "mj_plus" (num "+12");
  mj "mj_sp1" (num " 12");
  mj "mj_1em3" (num "1e-3");
  mj "mj_half" (num "0.5");
  mj "mj_big" (num "9007199254740993");
  mj "mj_str" (Json.String "hi");
  mj "mj_bool" (Json.Bool true);
  mj "mj_null" Json.Null;
  mj "mj_arr" (Json.Array [ num "1"; num "2.5" ]);
  mj "mj_obj" (Json.Object [ ("a", num "1e2"); ("b", Json.String "x") ]);
  let rt name raw =
    line name (render_jt (W.json_of_message (W.message_of_json (num raw))))
  in
  rt "rt_1" "3.50";
  rt "rt_2" "1e3";
  rt "rt_3" "0.00001";
  rt "rt_4" "123456789";
  let lim name s = line name (bool_str (W.is_limit s)) in
  lim "lim1" "rate-limit";
  lim "lim2" "x-rate-limit-y";
  lim "lim3" "quota-exceeded";
  lim "lim4" "foo-limit";
  lim "lim5" "limit";
  lim "lim6" "-limit";
  lim "lim7" "ratelimit";
  lim "lim8" "RATE-LIMIT";
  lim "lim9" "a-quota";
  lim "lim10" "x-limitx";
  lim "lim11" "limi";
  lim "lim12" "provider.rate-limit";
  lim "lim13" "";
  lim "lim14" "quota";
  lim "lim15" "xquota";
  lim "lim16" "limit-";
  let title name s = line_b name (W.title_of s) in
  title "t1" "hello";
  title "t2" "  hello\nworld  ";
  title "t3" "";
  title "t4" "   ";
  title "t5" "\n\nabc";
  title "t6" "abc\r\ndef";
  title "t7" (String.make 60 'a');
  title "t8" (String.make 61 'a');
  title "t9" (String.make 59 'a' ^ "\xc3\xa9b");
  title "t10" (String.concat "" (List.init 61 (fun _ -> "\xc3\xa9")));
  title "t11" (String.concat "" (List.init 61 (fun _ -> "\xf0\x9f\x98\x80")));
  title "t12" (String.make 61 '\xff');
  title "t13" "\xc3\x28abc";
  title "t14" (String.concat "" (List.init 61 (fun _ -> "\xc3\x28")));
  title "t15" (String.make 60 'a' ^ "\xc3");
  title "t16" (String.make 59 'a' ^ "\xc3\xa9zz");
  title "t17" "\x0c hello \x0c";
  title "t18" "\t spaced out \t";
  title "t19" (String.make 59 'a' ^ "\xe2\x82\xacz");
  title "t20" "\xed\xa0\x80abc";
  line_b "frame_s" (W.frame "do x" true);
  line_b "frame_u" (W.frame "do x" false);
  line_b "frame_empty" (W.frame "" false);
  line_b "frame_multi" (W.frame "multi\nline" true);
  line_b "follow_up" (W.follow_up_structured "next q");
  let mk name child_id kind output closed =
    line name
      (render_jt
         (W.marker_json ~child_id ~kind ?output ?closed ()))
  in
  mk "mk1" "ses_x" "agent" None None;
  mk "mk2" "ses_x" "worker" (Some output_answer) None;
  mk "mk3" "ses_x" "agent" (Some wrapped_str_output) (Some true);
  mk "mk4" "ses_x" "agent" None (Some false);
  mk "mk5" "ses_x" "agent" None (Some true)

(* ---------- check_output ---------- *)

let chk name (output : CE.output_schema) value =
  match CE.check_output output value with
  | Ok v -> line name ("OK " ^ render v)
  | Error issues -> line name ("ERR [" ^ esc issues ^ "]")

let plain schema : CE.output_schema = { json = schema; wrapped = false }

let () =
  section "check";
  chk "chk1" output_answer (obj [ ("answer", int 42) ]);
  chk "chk2" output_answer (obj [ ("answer", str "x") ]);
  chk "chk3" output_answer (obj []);
  chk "chk4" (plain schema_answer_ap)
    (obj [ ("answer", int 1); ("extra", int 2) ]);
  chk "chk5" (plain schema_answer_ap)
    (obj [ ("answer", str "x"); ("extra", int 1) ]);
  chk "chk6" output_answer (int 5);
  let s_len =
    plain
      (obj
         [
           ("type", str "string");
           ("minLength", int 3);
           ("maxLength", int 5);
         ])
  in
  chk "chk7" s_len (str "ab");
  chk "chk8" s_len (str "abcdef");
  chk "chk9" s_len (str "\xc3\xa9\xc3\xa9");
  chk "chk10" s_len (str "\xc3\xa9");
  chk "chk11" s_len (str "abcde");
  let s_num =
    plain
      (obj
         [
           ("type", str "number");
           ("minimum", int 5);
           ("maximum", int 10);
         ])
  in
  chk "chk12" s_num (int 3);
  chk "chk13" s_num (int 12);
  chk "chk14" s_num (flt 5.5);
  chk "chk15" s_num (str "7");
  let s_excl =
    plain
      (obj
         [
           ("type", str "number");
           ("exclusiveMinimum", int 5);
           ("exclusiveMaximum", flt 2.5);
         ])
  in
  chk "chk16" s_excl (int 5);
  chk "chk17" s_excl (flt 2.5);
  chk "chk18" s_excl (flt 3.0);
  let s_minf = plain (obj [ ("minimum", flt 2.5) ]) in
  chk "chk19" s_minf (int 2);
  let s_int = plain (obj [ ("type", str "integer") ]) in
  chk "chk20" s_int (flt 3.0);
  chk "chk21" s_int (flt 3.5);
  chk "chk22" s_int (flt infinity);
  chk "chk23" s_int (flt nan);
  chk "chk24" s_int (flt (-4.0));
  let s_const = plain (obj [ ("const", obj [ ("a", int 1) ]) ]) in
  chk "chk25" s_const (obj [ ("a", int 1) ]);
  chk "chk26" s_const (obj [ ("a", int 2) ]);
  let s_enum = plain (obj [ ("enum", arr [ int 1; str "x"; boolean true ]) ]) in
  chk "chk27" s_enum (int 2);
  chk "chk28" s_enum (str "x");
  chk "chk29" s_enum (flt 1.0);
  let s_any =
    plain
      (obj
         [
           ( "anyOf",
             arr [ obj [ ("type", str "string") ]; obj [ ("type", str "integer") ] ] );
         ])
  in
  chk "chk30" s_any (boolean true);
  chk "chk31" s_any (int 3);
  let s_one =
    plain
      (obj
         [
           ( "oneOf",
             arr [ obj [ ("type", str "number") ]; obj [ ("type", str "integer") ] ] );
         ])
  in
  chk "chk32" s_one (int 3);
  chk "chk33" s_one (flt 3.5);
  let s_all =
    plain
      (obj
         [
           ( "allOf",
             arr [ obj [ ("minimum", int 5) ]; obj [ ("maximum", int 3) ] ] );
         ])
  in
  chk "chk34" s_all (int 4);
  chk "chk35" s_all (int 6);
  let s_types =
    plain (obj [ ("type", arr [ str "string"; str "null" ]) ])
  in
  chk "chk36" s_types (int 5);
  chk "chk37" s_types Message.Null;
  let s_items =
    plain
      (obj
         [
           ("type", str "array");
           ("items", obj [ ("type", str "integer") ]);
         ])
  in
  chk "chk38" s_items (arr [ int 1; str "x"; flt 2.5 ]);
  chk "chk39" s_items (arr []);
  let s_nested =
    plain
      (obj
         [
           ("type", str "object");
           ( "properties",
             obj
               [
                 ( "list",
                   obj
                     [
                       ("type", str "array");
                       ("items", obj [ ("type", str "string") ]);
                     ] );
               ] );
         ])
  in
  chk "chk40" s_nested (obj [ ("list", arr [ str "a"; int 3 ]) ]);
  let many_props =
    obj
      (List.init 10 (fun i ->
           (Printf.sprintf "p%d" i, obj [ ("type", str "integer") ])))
  in
  let many_value =
    obj (List.init 10 (fun i -> (Printf.sprintf "p%d" i, str "x")))
  in
  chk "chk41"
    (plain (obj [ ("type", str "object"); ("properties", many_props) ]))
    many_value;
  let wrapped_int =
    match CE.compile_output (obj [ ("type", str "integer") ]) with
    | Ok o -> o
    | Error _ -> failwith "compile"
  in
  chk "chk42" wrapped_int (obj [ ("value", int 5) ]);
  chk "chk43" wrapped_int (obj []);
  chk "chk44" wrapped_int (obj [ ("value", int 5); ("extra", int 1) ]);
  chk "chk45" wrapped_int (str "{\"value\": 7}");
  chk "chk46" wrapped_int (str "7");
  chk "chk47" output_answer (str "{\"answer\": 9}");
  chk "chk48" output_answer (str "not json");
  chk "chk49" output_answer (str "[1,2]");
  let s_const0 = plain (obj [ ("const", flt 0.0) ]) in
  chk "chk50" s_const0 (flt (-0.0));
  let s_constnan = plain (obj [ ("const", flt nan) ]) in
  chk "chk51" s_constnan (flt nan);
  let s_addl =
    plain
      (obj
         [
           ("type", str "object");
           ("additionalProperties", obj [ ("type", str "integer") ]);
         ])
  in
  chk "chk52" s_addl (obj [ ("a", int 1); ("b", str "x") ]);
  let s_props_only =
    plain
      (obj
         [
           ( "properties",
             obj [ ("a", obj [ ("type", str "string") ]) ] );
         ])
  in
  chk "chk53" s_props_only (int 5);
  let s_req =
    plain (obj [ ("required", arr [ int 1; str "a" ]) ])
  in
  chk "chk54" s_req (obj []);
  let s_deep =
    plain
      (obj
         [
           ("type", str "object");
           ( "properties",
             obj
               [
                 ( "outer",
                   obj
                     [
                       ("type", str "object");
                       ( "properties",
                         obj [ ("inner", obj [ ("type", str "boolean") ]) ] );
                       ("required", arr [ str "inner" ]);
                     ] );
               ] );
         ])
  in
  chk "chk55" s_deep (obj [ ("outer", obj [ ("inner", int 1) ]) ]);
  chk "chk56" s_deep (obj [ ("outer", obj []) ]);
  let s_strnum = plain (obj [ ("type", str "number") ]) in
  chk "chk57" s_strnum (str "42");
  chk "chk58" s_strnum (str "\"x\"");
  let s_bool = plain (obj [ ("type", str "boolean") ]) in
  chk "chk59" s_bool (str "true");
  chk "chk60" (plain (obj [ ("type", str "weird") ])) (int 1)

(* ---------- compile / agent_input_of_args ---------- *)

let () =
  section "compile";
  let comp name schema =
    match CE.compile_output schema with
    | Ok o -> line name ("OK " ^ render_output o)
    | Error e -> line name ("ERR [" ^ esc e ^ "]")
  in
  comp "co1" schema_answer;
  comp "co2" (obj [ ("type", str "string") ]);
  comp "co3"
    (obj
       [
         ("$schema", str "s");
         ("$id", str "i");
         ("type", str "integer");
         ("minimum", int 2);
       ]);
  comp "co4" (int 3);
  comp "co5" (obj [ ("type", arr [ str "object" ]) ]);
  comp "co6" (obj []);
  comp "co7" (obj [ ("definitions", obj []); ("type", str "object") ]);
  comp "co8" (str "schema");
  let inp name args =
    match CE.agent_input_of_args args with
    | Ok (i : CE.agent_input) ->
        line name
          (Printf.sprintf
             "OK prompt=[%s] agent=%s model=%s label=%s retries=%d out=%s"
             (esc i.prompt) (opt_str i.agent) (opt_str i.model)
             (opt_str i.label) i.retries
             (match i.output with None -> "-" | Some o -> render_output o))
    | Error e -> line name ("ERR [" ^ esc e ^ "]")
  in
  inp "in1" [ str "p" ];
  inp "in2"
    [
      str "p";
      obj
        [
          ("agent", str "explore");
          ("model", str "prov/m2");
          ("label", str "L");
          ("retries", int 2);
          ("schema", obj [ ("type", str "string") ]);
        ];
    ];
  inp "in3" [ str "p"; obj [ ("retries", int 0) ] ];
  inp "in4" [ str "p"; obj [ ("retries", int 3) ] ];
  inp "in5" [ str "p"; obj [ ("retries", int 4) ] ];
  inp "in6" [ str "p"; obj [ ("schema", int 5) ] ];
  inp "in7" [];
  inp "in8" [ Message.Null ];
  inp "in9" [ str "p"; Message.Null ];
  inp "in10" [ str "p"; obj [ ("agent", Message.Null) ] ];
  inp "in11" [ str "  " ];
  inp "in12" [ str "p"; obj [ ("bogus", str "y") ] ];
  inp "in13" [ str "p"; str "opts" ];
  inp "in14" [ str "p"; obj [ ("retries", flt 1.0) ] ];
  inp "in15" [ str "p"; obj [ ("schema", schema_answer) ] ];
  inp "in16" [ str "p"; obj [ ("label", int 3) ] ];
  inp "in17" [ int 3 ];
  inp "in18" [ str "p"; obj [ ("retries", int (-1)) ] ]

(* ---------- low_variant / notice ---------- *)

let () =
  section "lowvariant";
  let lv name model = line name (render_model (W.low_variant env model)) in
  let mr id provider variant : Message.model_ref =
    { id; providerID = provider; variant }
  in
  lv "lv1" None;
  lv "lv2" (Some (mr "m1" "prov" None));
  lv "lv3" (Some (mr "m2" "prov" None));
  lv "lv4" (Some (mr "m3" "prov" None));
  lv "lv5" (Some (mr "m9" "prov" None));
  lv "lv6" (Some (mr "m1" "prov" (Some "high")));
  lv "lv7" (Some (mr "m1" "other" None));
  lv "lv8" (Some (mr "gm" "prov" None));
  section "notice";
  let nt name id status output error =
    let desc, text, meta = CE.notice ~id ~status ?output ?error () in
    line name
      (Printf.sprintf "desc=%s text=[%s] meta=%s" (esc desc) (esc text)
         (render meta))
  in
  nt "nt1" "cm_1" "running" None None;
  nt "nt2" "cm_1" "completed" (Some "out") (Some "err");
  nt "nt3" "cm_1" "failed" None (Some "bad");
  nt "nt4" "cm_1" "completed" None None;
  nt "nt5" "cm_1" "cancelled" None None;
  nt "nt6" "cm_1" "running" (Some "out") None;
  let ni name id = line_b name (CE.notice_id id) in
  ni "ni1" "cmr_abc";
  ni "ni2" "cm_xyz";
  ni "ni3" "job1";
  ni "ni4" "cmr_";
  ni "ni5" "cm";
  ni "ni6" "cmr";
  ni "ni7" "cmm_x";
  ni "ni8" "cmr_cmr_x"

(* ---------- marker / session pure ---------- *)

let marker_str (s : Session.t) =
  match W.marker_of s with
  | None -> "none"
  | Some fields -> render_jt (Json.Object fields)

let expected_str (s : Session.t) =
  match W.expected_output s with
  | None -> "none"
  | Some o -> render_output o

let sess_checks name (s : Session.t) =
  line name
    (Printf.sprintf "marker=%s expected=%s worker=%s closed=%s open=%s"
       (marker_str s) (expected_str s)
       (bool_str (W.is_worker_session s))
       (bool_str (W.is_closed_worker s))
       (bool_str (W.require_open s)))

let mk_session ?parentID ?model () =
  get_ok (Session_store.create store ?parentID ?model ())

let () =
  section "marker";
  let s_plain = mk_session ~parentID:parent.id () in
  sess_checks "m_plain" s_plain;
  let s_agent = mk_session ~parentID:parent.id () in
  W.set_marker env s_agent ~kind:"agent" ~output:output_answer ();
  sess_checks "m_agent" s_agent;
  dump_session s_agent;
  line "m_agent_so_ok"
    (sres_str
       (W.structured_output_handler s_agent (obj [ ("answer", int 1) ])));
  line "m_agent_so_bad"
    (sres_str
       (W.structured_output_handler s_agent (obj [ ("answer", str "x") ])));
  line "m_plain_so"
    (sres_str (W.structured_output_handler s_plain (obj [])));
  let s_inherited = mk_session ~parentID:parent.id () in
  s_inherited.metadata <- s_agent.metadata;
  sess_checks "m_inherited" s_inherited;
  let s_malformed = mk_session ~parentID:parent.id () in
  s_malformed.metadata <-
    Some
      [
        ( "codemodeAgent",
          Json.Object
            [
              ("childID", Json.String s_malformed.id);
              ("structured", Json.String "yes");
              ("kind", Json.String "agent");
            ] );
      ];
  sess_checks "m_malformed" s_malformed;
  let s_nostruct = mk_session ~parentID:parent.id () in
  W.set_marker env s_nostruct ~kind:"agent" ();
  sess_checks "m_nostruct" s_nostruct;
  line "m_nostruct_so"
    (sres_str (W.structured_output_handler s_nostruct (obj [])));
  let s_closed = mk_session ~parentID:parent.id () in
  W.set_marker env s_closed ~kind:"agent" ~output:output_answer ~closed:true
    ();
  sess_checks "m_closed" s_closed;
  let s_worker = mk_session ~parentID:parent.id () in
  W.set_marker env s_worker ~kind:"worker" ();
  sess_checks "m_worker" s_worker;
  let s_rootworker = mk_session () in
  W.set_marker env s_rootworker ~kind:"worker" ();
  sess_checks "m_rootworker" s_rootworker;
  let s_nokind = mk_session ~parentID:parent.id () in
  s_nokind.metadata <-
    Some
      [
        ( "codemodeAgent",
          Json.Object
            [
              ("childID", Json.String s_nokind.id);
              ("structured", Json.Bool false);
            ] );
      ];
  sess_checks "m_nokind" s_nokind;
  let s_noschema = mk_session ~parentID:parent.id () in
  s_noschema.metadata <-
    Some
      [
        ( "codemodeAgent",
          Json.Object
            [
              ("childID", Json.String s_noschema.id);
              ("structured", Json.Bool true);
              ("kind", Json.String "agent");
            ] );
      ];
  sess_checks "m_noschema" s_noschema;
  let s_wrapped = mk_session ~parentID:parent.id () in
  W.set_marker env s_wrapped ~kind:"agent" ~output:wrapped_str_output ();
  sess_checks "m_wrapped" s_wrapped;
  line "m_wrapped_so_ok"
    (sres_str
       (W.structured_output_handler s_wrapped (obj [ ("value", str "hi") ])));
  line "m_wrapped_so_bad"
    (sres_str
       (W.structured_output_handler s_wrapped (obj [ ("value", int 3) ])));
  let s_otherkind = mk_session ~parentID:parent.id () in
  W.set_marker env s_otherkind ~kind:"supervisor" ();
  sess_checks "m_otherkind" s_otherkind;
  (* stopping counts *)
  W.mark_stopping s_plain.id;
  W.mark_stopping s_plain.id;
  line "stop1" (bool_str (W.is_stopping s_plain.id));
  line "stop_open1" (bool_str (W.require_open s_plain));
  W.unmark_stopping s_plain.id;
  line "stop2" (bool_str (W.is_stopping s_plain.id));
  W.unmark_stopping s_plain.id;
  line "stop3" (bool_str (W.is_stopping s_plain.id));
  W.unmark_stopping s_plain.id;
  line "stop4" (bool_str (W.is_stopping s_plain.id));
  line "stop_open2" (bool_str (W.require_open s_plain));
  W.stop_marked env.stop s_plain.id;
  line "stop5" (bool_str (W.is_stopping s_plain.id));
  s_plain.time_archived <- Some 123L;
  line "archived_open" (bool_str (W.require_open s_plain));
  line "open_worker_plain" (bool_str (W.is_open_worker s_plain.id));
  dump_logs ()

(* ---------- prepare / depth ---------- *)

let agent_input ?agent ?model ?label ?output ?(retries = 0) prompt :
    CE.agent_input =
  { prompt; agent; model; label; output; retries }

let () =
  section "prepare";
  let deep1 = mk_session ~parentID:parent.id () in
  let deep2 = mk_session ~parentID:deep1.id () in
  let deep3 = mk_session ~parentID:deep2.id () in
  let oa_parent =
    mk_session
      ~model:
        {
          Message.id = "gpt";
          providerID = "openai";
          variant = Some "persistent";
        }
      ()
  in
  let ghost_child =
    Session_store.put store
      (Session.create ~parentID:"ses_ghost" "ses_ghostchild")
  in
  line "p1"
    (res_str
       (W.agent_turn (env_with ~parent_id:"ses_nope" ())
          (agent_input "x")));
  line "p2"
    (res_str
       (W.agent_turn (env_with ~parent_id:deep3.id ()) (agent_input "x")));
  line "p3"
    (res_str
       (W.agent_turn (env_with ~depth_limit:0 ()) (agent_input "x")));
  line "p3b"
    (res_str
       (W.agent_turn
          (env_with ~parent_id:deep3.id ~depth_limit:3 ())
          (agent_input "x")));
  push_run_ok [ amsg "msg_p4" "deep ok" ];
  line "p4"
    (res_str
       (W.agent_turn
          (env_with ~parent_id:deep3.id ~depth_limit:4 ())
          (agent_input "deep task")));
  dump_session (get_session "ses_18");
  line "p5" (res_str (W.agent_turn env (agent_input ~agent:"nope" "x")));
  line "p6" (res_str (W.agent_turn env (agent_input ~agent:"build" "x")));
  line "p7" (res_str (W.agent_turn env (agent_input ~agent:"denied" "x")));
  line "p8" (res_str (W.agent_turn env (agent_input ~model:"noslash" "x")));
  push_run_ok [ amsg "msg_p9" "model ok" ];
  line "p9"
    (res_str
       (W.agent_turn env
          (agent_input ~agent:"explore" ~model:"prov/m9#low" "model task")));
  dump_session (get_session "ses_19");
  push_run_ok [ amsg "msg_p10" "oa ok" ];
  line "p10"
    (res_str
       (W.agent_turn (env_with ~parent_id:oa_parent.id ())
          (agent_input ~agent:"explore" "oa task")));
  dump_session (get_session "ses_20");
  push_run_ok [ amsg "msg_p11" "inh ok" ];
  line "p11"
    (res_str
       (W.agent_turn env (agent_input ~agent:"explore" "inh task")));
  dump_session (get_session "ses_21");
  push_run_ok [ amsg "msg_p12" "ghost ok" ];
  line "p12"
    (res_str
       (W.agent_turn (env_with ~parent_id:ghost_child.id ())
          (agent_input "ghost task")));
  dump_session (get_session "ses_22");
  push_run_ok [ amsg "msg_p13" "all ok" ];
  line "p13"
    (res_str (W.agent_turn env (agent_input ~agent:"allmode" "all task")));
  dump_session (get_session "ses_23");
  dump_logs ()

(* ---------- agent flows ---------- *)

let () =
  section "agent";
  push_run_ok [ amsg "msg_a1" "did it" ];
  line "a1" (res_str (W.agent_turn env (agent_input "do thing")));
  dump_session (get_session "ses_24");
  push_run_ok
    [
      amsg_parts "msg_a2"
        [
          so_tool [ ("answer", str "x") ];
          text_part "mid";
          so_tool [ ("answer", int 7) ];
          tool_part "structured_output" (tool_err_state [ ("answer", int 9) ]);
        ];
    ];
  line "a2"
    (res_str
       (W.agent_turn env
          (agent_input ~output:output_answer "compute")));
  dump_session (get_session "ses_25");
  push_run_ok [ amsg "msg_a3a" "no tool" ];
  push_run_ok [ amsg_parts "msg_a3b" [ so_tool [ ("answer", int 42) ] ] ];
  line "a3"
    (res_str
       (W.agent_turn env
          (agent_input ~output:output_answer "compute2")));
  dump_session (get_session "ses_26");
  push_run_ok [ amsg "msg_a4a" "x" ];
  push_run_ok [ amsg "msg_a4b" "y" ];
  line "a4a"
    (res_str
       (W.agent_turn env
          (agent_input ~label:"L3" ~output:output_answer "compute3")));
  dump_session (get_session "ses_27");
  push_run_ok [ amsg_parts "msg_a4c" [ so_tool [ ("answer", int 5) ] ] ];
  line "a4b"
    (res_str
       (W.agent_turn env
          (agent_input ~label:"L3" ~output:output_answer "compute3")));
  dump_session (get_session "ses_27");
  push_run_ok [ amsg_err "msg_a5" "provider.rate-limit" "slow down" ];
  line "a5" (res_str (W.agent_turn env (agent_input "risky")));
  dump_session (get_session "ses_28");
  push_run_ok [ amsg_err "msg_a6a" "unknown" "kaput" ];
  line "a6a" (res_str (W.agent_turn env (agent_input "flaky")));
  dump_session (get_session "ses_29");
  push_run_ok [ amsg "msg_a6b" "recovered" ];
  line "a6b" (res_str (W.agent_turn env (agent_input "flaky")));
  dump_session (get_session "ses_29");
  push_run_err "boom" false;
  line "a7" (res_str (W.agent_turn env (agent_input "boom1")));
  dump_session (get_session "ses_30");
  push_run_err "limited" true;
  line "a8" (res_str (W.agent_turn env (agent_input "boom2")));
  dump_session (get_session "ses_31");
  push_run_ok [ amsg "msg_a9a" "x" ];
  push_run_err "second boom" false;
  line "a9"
    (res_str
       (W.agent_turn env
          (agent_input ~output:output_answer "compute4")));
  dump_session (get_session "ses_32");
  push_run_ok [ amsg "msg_a10a" "x" ];
  push_run_ok [ amsg_err "msg_a10b" "quota-exceeded" "no quota" ];
  line "a10"
    (res_str
       (W.agent_turn env
          (agent_input ~output:output_answer "compute5")));
  dump_session (get_session "ses_33");
  push_run_ok
    [ amsg_parts "msg_a11" [ so_tool [ ("value", str "hi") ] ] ];
  line "a11"
    (res_str
       (W.agent_turn env
          (agent_input ~output:wrapped_str_output "wrapme")));
  dump_session (get_session "ses_34");
  push_run_ok [ amsg "msg_a12" "ok" ];
  line "a12"
    (res_str
       (W.agent_turn env (agent_input ~label:"My Label" "long prompt here")));
  dump_session (get_session "ses_35");
  push_run_ok [ amsg "msg_a13" "ok" ];
  line "a13"
    (res_str (W.agent_turn env (agent_input (String.make 61 'a'))));
  dump_session (get_session "ses_36");
  push_run_ok [];
  line "a14" (res_str (W.agent_turn env (agent_input "silent")));
  dump_session (get_session "ses_37");
  push_run_ok
    [
      amsg "msg_a15a" "first";
      amsg_parts "msg_a15b"
        [ text_part "sec"; reasoning_part "r"; text_part "ond" ];
    ];
  line "a15" (res_str (W.agent_turn env (agent_input "multi")));
  dump_session (get_session "ses_38");
  push_run_ok
    [
      amsg_parts "msg_a16a" [ so_tool [ ("answer", int 1) ] ];
      amsg "msg_a16b" "later text";
    ];
  line "a16"
    (res_str
       (W.agent_turn env
          (agent_input ~output:output_answer "compute6")));
  dump_session (get_session "ses_39");
  push_run_ok [ amsg_parts "msg_a17a" [ so_tool [ ("answer", str "bad") ] ] ];
  push_run_ok [ amsg_parts "msg_a17b" [ so_tool [ ("answer", int 3) ] ] ];
  line "a17"
    (res_str
       (W.agent_turn env
          (agent_input ~output:output_answer "compute7")));
  dump_session (get_session "ses_40");
  push_run_ok [ amsg "msg_a19" "again" ];
  line "a19" (res_str (W.agent_turn env (agent_input "do thing")));
  dump_session (get_session "ses_41");
  (* a7 child ses_29 is open with retained key; close it, then the
     same prompt must create a fresh child *)
  W.close_child env (get_session "ses_30") ~kind:"agent";
  push_run_ok [ amsg "msg_a20" "again ok" ];
  line "a20" (res_str (W.agent_turn env (agent_input "boom1")));
  dump_session (get_session "ses_30");
  dump_session (get_session "ses_42");
  (* structured_output part with Running state is not recorded *)
  push_run_ok
    [
      amsg_parts "msg_a21a"
        [
          tool_part "structured_output"
            (Message.Running
               {
                 input = [ ("answer", int 2) ];
                 metadata = [];
                 data = None;
               });
        ];
    ];
  push_run_ok [ amsg_parts "msg_a21b" [ so_tool [ ("answer", int 2) ] ] ];
  line "a21"
    (res_str
       (W.agent_turn env
          (agent_input ~output:output_answer "compute8")));
  dump_session (get_session "ses_43");
  (* other tool name with completed input is ignored *)
  push_run_ok
    [
      amsg_parts "msg_a22a"
        [ tool_part "other_tool" (completed [ ("answer", int 3) ]) ];
    ];
  push_run_ok [ amsg_parts "msg_a22b" [ so_tool [ ("answer", int 3) ] ] ];
  line "a22"
    (res_str
       (W.agent_turn env
          (agent_input ~output:output_answer "compute9")));
  dump_session (get_session "ses_44");
  dump_logs ()

(* ---------- worker flows ---------- *)

let start_input ?agent ?model ?label () : CE.start_input =
  { agent; model; label }

let ask_input ?output ?(retries = 0) message : CE.ask_input =
  { message; output; retries }

let () =
  section "worker";
  let w1_id, w1 =
    match W.start_worker env (start_input ()) with
    | Ok pair -> pair
    | Error e -> failwith e.message
  in
  line "w1_start" w1_id;
  line "w1_open" (bool_str (W.is_open_worker w1_id));
  dump_session (get_session w1_id);
  push_run_ok [ amsg "msg_w1a" "a1" ];
  line "w1_ask1" (res_str (w1.ask (ask_input "first q")));
  push_run_ok [ amsg "msg_w1b" "a2" ];
  line "w1_ask2" (res_str (w1.ask (ask_input "second q")));
  push_run_ok [ amsg_parts "msg_w1c" [ so_tool [ ("answer", int 11) ] ] ];
  line "w1_ask3"
    (res_str (w1.ask (ask_input ~output:output_answer "third q")));
  dump_session (get_session w1_id);
  push_run_ok [ amsg "msg_w1d" "no" ];
  push_run_ok [ amsg_parts "msg_w1e" [ so_tool [ ("answer", int 12) ] ] ];
  line "w1_ask4"
    (res_str (w1.ask (ask_input ~output:output_answer "fourth q")));
  dump_session (get_session w1_id);
  CE.jobs_ref :=
    [
      { CE.id = "cm_b"; session_id = w1_id; started_at = 2000.5 };
      { CE.id = "cm_a"; session_id = w1_id; started_at = 1000.25 };
      { CE.id = "cm_x"; session_id = parent.id; started_at = 500.0 };
    ];
  line "w1_jobs" (res_str (w1.jobs ()));
  line "w1_stop" (res_str (w1.stop ()));
  push_run_ok [ amsg "msg_w1f" "a5" ];
  line "w1_ask5" (res_str (w1.ask (ask_input "after stop")));
  w1.close ();
  line "w1_open_after_close" (bool_str (W.is_open_worker w1_id));
  dump_session (get_session w1_id);
  line "w1_ask6" (res_str (w1.ask (ask_input "again")));
  let stops_before = List.length !stop_log in
  w1.close ();
  line "w1_close_again_stops"
    (string_of_int (List.length !stop_log - stops_before));
  let w2_id, w2 =
    match
      W.start_worker env
        (start_input ~agent:"explore" ~model:"prov/m2" ~label:"W2" ())
    with
    | Ok pair -> pair
    | Error e -> failwith e.message
  in
  line "w2_start" w2_id;
  dump_session (get_session w2_id);
  push_run_ok [ amsg_parts "msg_w2a" [ so_tool [ ("answer", int 1) ] ] ];
  line "w2_ask1"
    (res_str (w2.ask (ask_input ~output:output_answer "wq1")));
  dump_session (get_session w2_id);
  w2.close ();
  line "w3_start_bad"
    (match W.start_worker env (start_input ~agent:"nope" ()) with
     | Ok (id, _) -> "OK " ^ id
     | Error e -> res_str (Error e));
  line "w3_start_primary"
    (match W.start_worker env (start_input ~agent:"build" ()) with
     | Ok (id, _) -> "OK " ^ id
     | Error e -> res_str (Error e));
  let w4_id, w4 =
    match W.start_worker env (start_input ()) with
    | Ok pair -> pair
    | Error e -> failwith e.message
  in
  line "w4_start" w4_id;
  push_run_ok [ amsg "msg_w4a" "x" ];
  push_run_ok [ amsg "msg_w4b" "y" ];
  line "w4_ask"
    (res_str (w4.ask (ask_input ~output:output_answer "wq")));
  dump_session (get_session w4_id);
  w4.close ();
  (* worker ask run_turn error keeps first consumed *)
  let w5_id, w5 =
    match W.start_worker env (start_input ()) with
    | Ok pair -> pair
    | Error e -> failwith e.message
  in
  push_run_err "w boom" false;
  line "w5_ask1" (res_str (w5.ask (ask_input "first")));
  push_run_ok [ amsg "msg_w5" "second ok" ];
  line "w5_ask2" (res_str (w5.ask (ask_input "second")));
  dump_session (get_session w5_id);
  w5.close ();
  dump_logs ()

(* ---------- llm flows ---------- *)

let llm_input ?model ?system ?label ?output ?(retries = 0) prompt :
    CE.llm_input =
  { prompt; model; system; label; output; retries }

let () =
  section "llm";
  push_gen_ok (str "llm: classify");
  line "l1" (res_str (W.llm_turn env (llm_input "classify")));
  push_gen_ok (str "x");
  line "l2"
    (res_str
       (W.llm_turn env
          (llm_input ~model:"prov/m2" ~system:"be terse" "q2")));
  push_gen_ok (str "y");
  line "l3"
    (res_str (W.llm_turn env (llm_input ~model:"prov/m3#custom" "q3")));
  push_gen_ok (str "z");
  line "l4" (res_str (W.llm_turn env (llm_input ~model:"nope/m9" "q4")));
  push_gen_ok (str "w");
  line "l5" (res_str (W.llm_turn env (llm_input ~model:"prov/m3" "q5")));
  line "l6" (res_str (W.llm_turn env (llm_input ~model:"bad" "q6")));
  push_gen_ok (obj [ ("ok", str "no") ]);
  push_gen_ok (obj [ ("ok", boolean true) ]);
  line "l7"
    (res_str (W.llm_turn env (llm_input ~output:output_ok "check")));
  push_gen_ok (obj [ ("ok", int 1) ]);
  push_gen_ok (obj [ ("ok", int 1) ]);
  push_gen_ok (obj [ ("ok", int 1) ]);
  line "l8"
    (res_str (W.llm_turn env (llm_input ~output:output_ok "check2")));
  push_gen_err "gen boom" false;
  line "l9" (res_str (W.llm_turn env (llm_input "q9")));
  push_gen_ok (obj [ ("ok", str "no") ]);
  push_gen_err "gen limited" true;
  line "l10"
    (res_str (W.llm_turn env (llm_input ~output:output_ok "check3")));
  let wrapped_int =
    match CE.compile_output (obj [ ("type", str "integer") ]) with
    | Ok o -> o
    | Error _ -> failwith "compile"
  in
  push_gen_ok (str "{\"value\": 5}");
  line "l11"
    (res_str (W.llm_turn env (llm_input ~output:wrapped_int "num")));
  push_gen_ok (str "np");
  line "l12"
    (res_str
       (W.llm_turn (env_with ~parent_id:"ses_nope" ()) (llm_input "q12")));
  push_gen_ok (str "{\"ok\": true}");
  line "l13"
    (res_str (W.llm_turn env (llm_input ~output:output_ok "check4")));
  push_gen_ok (str "not json");
  push_gen_ok (obj [ ("ok", boolean true) ]);
  line "l14"
    (res_str (W.llm_turn env (llm_input ~output:output_ok "check5")));
  push_gen_ok (obj [ ("ok", boolean true) ]);
  line "l15"
    (res_str
       (W.llm_turn env
          (llm_input ~model:"other/m1" ~output:output_ok "check6")));
  dump_logs ()

(* ---------- handler flows ---------- *)

let () =
  section "handler";
  let h1 = W.handler env in
  push_run_ok [ amsg "msg_h1" "sum" ];
  line "h1" (hres_str (h1.agent [ str "summarize" ]));
  dump_session (newest_child ());
  push_run_ok [ amsg_parts "msg_h2" [ so_tool [ ("answer", int 42) ] ] ];
  line "h2"
    (hres_str (h1.agent [ str "compute"; obj [ ("schema", schema_answer) ] ]));
  dump_session (newest_child ());
  push_run_ok [ amsg_parts "msg_h3" [ so_tool [ ("value", str "hi") ] ] ];
  line "h3"
    (hres_str
       (h1.agent
          [ str "wrap"; obj [ ("schema", obj [ ("type", str "string") ]) ] ]));
  dump_session (newest_child ());
  push_gen_ok (obj [ ("ok", str "no") ]);
  push_gen_ok (obj [ ("ok", boolean true) ]);
  line "h4" (hres_str (h1.llm [ str "check"; obj [ ("schema", schema_ok) ] ]));
  push_run_err "boom" false;
  push_run_err "boom2" false;
  push_run_ok [ amsg "msg_h5" "third" ];
  line "h5"
    (hres_str (h1.agent [ str "flaky2"; obj [ ("retries", int 2) ] ]));
  dump_session (newest_child ());
  let h2 = W.handler env in
  push_run_ok [ amsg_err "msg_h6" "x-limit" "hit limit" ];
  line "h6a" (hres_str (h2.agent [ str "risky2" ]));
  dump_session (newest_child ());
  line "h6b" (hres_str (h2.agent [ str "more" ]));
  line "h6c" (hres_str (h2.llm [ str "q" ]));
  line "h6d" (hres_str (h2.agent_start []));
  line "h6e" (hres_str (h2.worker "ask" [ str "ses_x"; str "q" ]));
  line "h7a" (hres_str (h1.agent []));
  line "h7b" (hres_str (h1.agent [ str "  " ]));
  line "h7c" (hres_str (h1.agent [ int 3 ]));
  line "h7d" (hres_str (h1.agent [ str "x"; obj [ ("retries", int 5) ] ]));
  line "h7e" (hres_str (h1.agent [ str "x"; obj [ ("retries", int (-1)) ] ]));
  line "h7f" (hres_str (h1.agent [ str "x"; obj [ ("bogus", str "y") ] ]));
  line "h7g" (hres_str (h1.agent [ str "x"; obj [ ("agent", int 5) ] ]));
  line "h7h" (hres_str (h1.agent [ str "x"; str "opts" ]));
  push_run_ok [ amsg "msg_h7i" "nullopts" ];
  line "h7i" (hres_str (h1.agent [ str "x"; Message.Null ]));
  dump_session (newest_child ());
  line "h7j" (hres_str (h1.llm [ str "x"; obj [ ("system", int 5) ] ]));
  line "h7k" (hres_str (h1.llm [ str "x"; obj [ ("schema", int 3) ] ]));
  line "h7l" (hres_str (h1.agent [ str "x"; obj [ ("schema", str "s") ] ]));
  line "h7m" (hres_str (h1.agent_start [ obj [ ("agent", int 5) ] ]));
  line "h7n" (hres_str (h1.agent_start [ str "x" ]));
  line "h7o" (hres_str (h1.llm []));
  line "h7p"
    (hres_str (h1.agent [ str "x"; obj [ ("retries", flt 1.0) ] ]));
  let h3 = W.handler env in
  let hw_id =
    match h3.agent_start [ obj [ ("label", str "HW") ] ] with
    | Ok (Message.Object fields) -> (
        match List.assoc_opt "id" fields with
        | Some (Message.String id) -> id
        | _ -> failwith "hw id")
    | other ->
        line "h8_start" (hres_str other);
        failwith "hw start"
  in
  line "h8_start" ("OK " ^ hw_id);
  dump_session (get_session hw_id);
  push_run_ok [ amsg "msg_h8a" "wa1" ];
  line "h8_ask1" (hres_str (h3.worker "ask" [ str hw_id; str "q1" ]));
  push_run_ok [ amsg_parts "msg_h8b" [ so_tool [ ("answer", int 8) ] ] ];
  line "h8_ask2"
    (hres_str
       (h3.worker "ask"
          [ str hw_id; str "q2"; obj [ ("schema", schema_answer) ] ]));
  CE.jobs_ref :=
    [ { CE.id = "cm_h"; session_id = hw_id; started_at = 10.0 } ];
  line "h8_jobs" (hres_str (h3.worker "jobs" [ str hw_id ]));
  line "h8_stop" (hres_str (h3.worker "stop" [ str hw_id ]));
  line "h8_bogus" (hres_str (h3.worker "bogus" [ str hw_id ]));
  line "h8_ask_nope" (hres_str (h3.worker "ask" [ str "ses_nope"; str "q" ]));
  line "h8_close" (hres_str (h3.worker "close" [ str hw_id ]));
  line "h8_close2" (hres_str (h3.worker "close" [ str hw_id ]));
  line "h8_ask_closed" (hres_str (h3.worker "ask" [ str hw_id; str "q" ]));
  line "h8_jobs_closed" (hres_str (h3.worker "jobs" [ str hw_id ]));
  dump_session (get_session hw_id);
  let h4 = W.handler env in
  line "h9a" (hres_str (h4.agent_start [ obj [ ("agent", str "nope") ] ]));
  push_run_ok [ amsg "msg_h9" "ok9" ];
  line "h9b" (hres_str (h4.agent [ str "x9" ]));
  dump_session (newest_child ());
  let h5 = W.handler env in
  push_gen_err "llm limit hit" true;
  line "h10a" (hres_str (h5.llm [ str "q" ]));
  line "h10b" (hres_str (h5.llm [ str "q2" ]));
  line "h10c" (hres_str (h5.agent [ str "x" ]));
  line "h10d" (hres_str (h5.agent_start []));
  (* handler llm retries on non-limit gen error *)
  let h6 = W.handler env in
  push_gen_err "gen flaky" false;
  push_gen_ok (str "gen ok");
  line "h11"
    (hres_str (h6.llm [ str "q"; obj [ ("retries", int 1) ] ]));
  (* handler worker ask retries *)
  let h7 = W.handler env in
  let hw7_id =
    match h7.agent_start [] with
    | Ok (Message.Object fields) -> (
        match List.assoc_opt "id" fields with
        | Some (Message.String id) -> id
        | _ -> failwith "hw7 id")
    | _ -> failwith "hw7 start"
  in
  line "h12_start" ("OK " ^ hw7_id);
  push_run_err "w flaky" false;
  push_run_ok [ amsg "msg_h12" "w ok" ];
  line "h12_ask"
    (hres_str
       (h7.worker "ask"
          [ str hw7_id; str "q"; obj [ ("retries", int 1) ] ]));
  dump_session (get_session hw7_id);
  ignore (h7.worker "close" [ str hw7_id ]);
  dump_logs ()

(* ---------- durable ---------- *)

let durable = W.agent_durable env

let start_id_of = function
  | Ok (Message.Object fields) -> (
      match List.assoc_opt "childSessionID" fields with
      | Some (Message.String id) -> id
      | _ -> failwith "childSessionID")
  | _ -> failwith "durable start"

let add_framed (child : Session.t) prompt structured =
  ignore
    (Session.add_message child
       (Message.user ~id:("msg_framed_" ^ child.id)
          (W.frame prompt structured)))

let () =
  section "durable";
  let d1 = durable.agent_start [ str "durable task" ] in
  line "d1_start" (dres_str d1);
  let d1_id = start_id_of d1 in
  dump_session (get_session d1_id);
  push_run_ok [ amsg "msg_d1" "done" ];
  line "d1_wait" (dres_str (durable.agent_wait (get_ok d1) [ str "durable task" ]));
  dump_session (get_session d1_id);
  line "d2a" (dres_str (durable.agent_start []));
  line "d2b"
    (dres_str (durable.agent_start [ str "x"; obj [ ("agent", str "nope") ] ]));
  line "d2c"
    (dres_str (durable.agent_start [ str "x"; obj [ ("retries", int 9) ] ]));
  let d3 =
    durable.agent_start
      [ str "resume task"; obj [ ("schema", schema_answer) ] ]
  in
  let d3_id = start_id_of d3 in
  line "d3_start" (dres_str d3);
  let d3_child = get_session d3_id in
  add_framed d3_child "resume task" true;
  ignore
    (Session.add_message d3_child
       (amsg_parts "msg_d3" [ so_tool [ ("answer", int 21) ] ]));
  let runs_before = List.length !run_log in
  line "d3_wait"
    (dres_str
       (durable.agent_wait (get_ok d3)
          [ str "resume task"; obj [ ("schema", schema_answer) ] ]));
  line "d3_runs" (string_of_int (List.length !run_log - runs_before));
  dump_session d3_child;
  let d4 = durable.agent_start [ str "resume2" ] in
  let d4_id = start_id_of d4 in
  add_framed (get_session d4_id) "resume2" false;
  push_run_ok [ amsg "msg_d4" "resumed" ];
  line "d4_wait" (dres_str (durable.agent_wait (get_ok d4) [ str "resume2" ]));
  dump_session (get_session d4_id);
  let d5 =
    durable.agent_start
      [ str "resume3"; obj [ ("schema", schema_answer) ] ]
  in
  let d5_id = start_id_of d5 in
  add_framed (get_session d5_id) "resume3" true;
  push_run_ok [ amsg "msg_d5a" "no" ];
  push_run_ok [ amsg_parts "msg_d5b" [ so_tool [ ("answer", int 31) ] ] ];
  line "d5_wait"
    (dres_str
       (durable.agent_wait (get_ok d5)
          [ str "resume3"; obj [ ("schema", schema_answer) ] ]));
  dump_session (get_session d5_id);
  let d6 =
    durable.agent_start
      [
        str "resume4";
        obj [ ("schema", schema_answer); ("retries", int 1) ];
      ]
  in
  let d6_id = start_id_of d6 in
  add_framed (get_session d6_id) "resume4" true;
  push_run_ok [ amsg "msg_d6a" "x" ];
  push_run_ok [ amsg "msg_d6b" "y" ];
  push_run_ok [ amsg_parts "msg_d6c" [ so_tool [ ("answer", int 41) ] ] ];
  line "d6_wait"
    (dres_str
       (durable.agent_wait (get_ok d6)
          [
            str "resume4";
            obj [ ("schema", schema_answer); ("retries", int 1) ];
          ]));
  dump_session (get_session d6_id);
  let d7 = durable.agent_start [ str "resume5" ] in
  let d7_id = start_id_of d7 in
  add_framed (get_session d7_id) "resume5" false;
  push_run_ok [];
  line "d7_wait" (dres_str (durable.agent_wait (get_ok d7) [ str "resume5" ]));
  dump_session (get_session d7_id);
  line "d8a"
    (dres_str
       (durable.agent_wait
          (obj [ ("childSessionID", str "ses_nope") ])
          [ str "x" ]));
  line "d8b" (dres_str (durable.agent_wait (obj []) [ str "x" ]));
  line "d8c" (dres_str (durable.agent_wait (str "x") [ str "x" ]));
  line "d8d"
    (dres_str
       (durable.agent_wait (obj [ ("childSessionID", int 3) ]) [ str "x" ]));
  line "d8e"
    (dres_str
       (durable.agent_wait (obj [ ("childSessionID", str "ses_nope") ]) []));
  let d9 =
    durable.agent_start [ str "retry task"; obj [ ("retries", int 1) ] ]
  in
  let d9_id = start_id_of d9 in
  push_run_err "boom" false;
  push_run_ok [ amsg "msg_d9" "second try" ];
  line "d9_wait"
    (dres_str
       (durable.agent_wait (get_ok d9)
          [ str "retry task"; obj [ ("retries", int 1) ] ]));
  dump_session (get_session d9_id);
  let d10 =
    durable.agent_start [ str "limit task"; obj [ ("retries", int 2) ] ]
  in
  let d10_id = start_id_of d10 in
  let runs_before = List.length !run_log in
  push_run_ok [ amsg_err "msg_d10" "rate-limit" "slow" ];
  line "d10_wait"
    (dres_str
       (durable.agent_wait (get_ok d10)
          [ str "limit task"; obj [ ("retries", int 2) ] ]));
  line "d10_runs" (string_of_int (List.length !run_log - runs_before));
  dump_session (get_session d10_id);
  let d11 = durable.agent_start [ str "cancel task" ] in
  let d11_id = start_id_of d11 in
  durable.agent_cancel (get_ok d11);
  dump_session (get_session d11_id);
  durable.agent_cancel (obj [ ("childSessionID", str "ses_ghost2") ]);
  durable.agent_cancel (obj []);
  durable.agent_cancel (str "x");
  line "d11_cancel_done" "yes";
  let d12 = durable.agent_start [ str "resume6" ] in
  let d12_id = start_id_of d12 in
  let d12_child = get_session d12_id in
  add_framed d12_child "resume6" false;
  ignore
    (Session.add_message d12_child (amsg_err "msg_d12" "unknown" "pre failed"));
  let runs_before = List.length !run_log in
  line "d12_wait"
    (dres_str (durable.agent_wait (get_ok d12) [ str "resume6" ]));
  line "d12_runs" (string_of_int (List.length !run_log - runs_before));
  dump_session d12_child;
  (* wait again on the same child: already prompted, error still there *)
  line "d12_wait2"
    (dres_str (durable.agent_wait (get_ok d12) [ str "resume6" ]));
  (* wait with different prompt than start: framed differs, drain adds it *)
  let d13 = durable.agent_start [ str "orig prompt" ] in
  let d13_id = start_id_of d13 in
  push_run_ok [ amsg "msg_d13" "other done" ];
  line "d13_wait"
    (dres_str (durable.agent_wait (get_ok d13) [ str "other prompt" ]));
  dump_session (get_session d13_id);
  dump_logs ()

(* ---------- deliver ---------- *)

let () =
  section "deliver";
  line "n1a"
    (bool_str
       (deliver parent.id "cm_notice1" "completed" ~output:"script done" ()));
  line "n1b"
    (bool_str
       (deliver parent.id "cm_notice1" "completed" ~output:"script done" ()));
  dump_session parent;
  line "n2" (bool_str (deliver parent.id "cmr_abc" "running" ()));
  line "n3"
    (bool_str (deliver parent.id "job9" "failed" ~error:"it broke" ()));
  line "n4" (bool_str (deliver parent.id "cm_x1" "completed" ()));
  dump_session parent;
  let nw_id, nw =
    match W.start_worker env (start_input ()) with
    | Ok pair -> pair
    | Error e -> failwith e.message
  in
  line "n5_start" nw_id;
  line "n5a"
    (bool_str (deliver nw_id "cm_w1" "completed" ~output:"w done" ()));
  dump_session (get_session nw_id);
  nw.close ();
  line "n5b" (bool_str (deliver nw_id "cm_w2" "completed" ()));
  let nd = durable.agent_start [ str "notice child" ] in
  let nd_id = start_id_of nd in
  line "n6a"
    (bool_str (deliver nd_id "cm_a1" "completed" ~output:"a done" ()));
  dump_session (get_session nd_id);
  durable.agent_cancel (get_ok nd);
  W.mark_stopping parent.id;
  line "n7a" (bool_str (deliver parent.id "cm_s1" "completed" ()));
  W.unmark_stopping parent.id;
  line "n7b" (bool_str (deliver parent.id "cm_s1" "completed" ()));
  line "n8" (bool_str (deliver "ses_nope" "cm_z1" "completed" ()));
  let rootworker = get_session "ses_9" in
  line "n9"
    (bool_str
       (deliver rootworker.id "cm_r1" "completed" ~output:"root done" ()));
  dump_session rootworker;
  let nw2_id, nw2 =
    match W.start_worker env (start_input ()) with
    | Ok pair -> pair
    | Error e -> failwith e.message
  in
  W.set_marker env (get_session nw2_id) ~kind:"agent" ();
  line "n10_worker" (bool_str (W.is_worker_session (get_session nw2_id)));
  line "n10_open" (bool_str (W.is_open_worker nw2_id));
  line "n10a"
    (bool_str (deliver nw2_id "cm_w9" "completed" ~output:"w9 done" ()));
  dump_session (get_session nw2_id);
  nw2.close ();
  line "n11" (bool_str (deliver "ses_24" "cm_c1" "completed" ()));
  line "n12a" (bool_str (deliver parent.id "cmr_dup" "completed" ()));
  line "n12b" (bool_str (deliver parent.id "cm_dup" "completed" ()));
  line "n13"
    (bool_str
       (deliver parent.id "cm_e1" "failed" ~output:"out wins"
          ~error:"err" ()));
  dump_session parent;
  dump_logs ();
  Printf.printf "final run=%d gen=%d persist=%d stop=%d\n"
    (List.length !run_log) (List.length !gen_log)
    (List.length !persist_log) (List.length !stop_log)
