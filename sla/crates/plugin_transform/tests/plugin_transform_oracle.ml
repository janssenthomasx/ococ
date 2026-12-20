module P = Plugin_transform

type json = Json.t

let esc s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | '\\' -> Buffer.add_string b "\\\\"
      | c when Char.code c >= 32 && Char.code c < 127 -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c)))
    s;
  Buffer.contents b

let out2 tag payload = Printf.printf "%s|%s\n" tag payload
let out3 tag mid payload = Printf.printf "%s|%s|%s\n" tag mid payload

let js v = Json.to_string v

let show_json tag v = out2 tag (js v)

let show_opt_json tag = function
  | Some x -> out3 tag "some" (js x)
  | None -> out2 tag "none"

let show_opt_str tag = function
  | Some x -> out3 tag "some" (esc x)
  | None -> out2 tag "none"

type raised = ROK | RRaised of string

type 'a outcome = OOk of 'a | ORaised of string

let attempt f =
  try
    f ();
    ROK
  with e -> RRaised (Printexc.to_string e)

let attempt_val f =
  try OOk (f ()) with e -> ORaised (Printexc.to_string e)

let show_raised tag = function
  | ROK -> out2 tag "OK"
  | RRaised t -> out3 tag "RAISED" (esc t)

let show_result tag = function
  | Ok v -> out3 tag "OK" (js v)
  | Error e -> out3 tag "ERR" (esc e)

let show_fields tag fields = show_json tag (Json.Object fields)
let show_list tag items = show_json tag (Json.Array items)

let show_strs tag items =
  out2 tag (string_of_int (List.length items));
  List.iteri (fun i s -> Printf.printf "%s.%d|%s\n" tag i (esc s)) items

let show_ints tag items =
  out2 tag (String.concat "," (List.map string_of_int items))

let agent_state_json (st : P.agent_state) =
  Json.Object
    (("agents", Json.Object st.agents)
    ::
    (match st.default with
     | Some d -> [ ("default", Json.String d) ]
     | None -> []))

let show_agent_state tag st = show_json tag (agent_state_json st)

let provider_json (id, (record : P.provider_record)) =
  ( id,
    Json.Object
      ([
         ("provider", record.provider);
         ("models", Json.Object record.models);
       ]
      @
      match record.source_connection with
      | Some connection -> [ ("sourceConnection", connection) ]
      | None -> []) )

let show_provider_state tag st =
  show_json tag (Json.Object (List.map provider_json st))

let model_state_json (st : P.model_state) =
  Json.Object
    ([
       ( "models",
         Json.Object
           (List.map (fun (id, models) -> (id, Json.Object models)) st.models) );
       ("providers", Json.Object (List.map provider_json st.providers));
     ]
    @
    match st.default_model with
    | Some (provider_id, model_id) ->
        [
          ( "defaultModel",
            Json.Object
              [
                ("providerID", Json.String provider_id);
                ("modelID", Json.String model_id);
              ] );
        ]
    | None -> [])

let show_model_state tag st = show_json tag (model_state_json st)

let record_json record = snd (provider_json ("", record))
let show_record tag record = show_json tag (record_json record)

let show_opt_record tag = function
  | Some r -> out3 tag "some" (js (record_json r))
  | None -> out2 tag "none"

let show_records tag records =
  show_list tag (List.map record_json records)

let j s = match Json.parse s with Ok v -> v | Error _ -> Json.Null

type uop =
  | USet of string * json
  | URemove of string
  | UReplace of json
  | URaise of string

let apply_uop v = function
  | USet (k, x) -> P.set_field k x v
  | URemove k -> (
      match v with
      | Json.Object fields ->
          Json.Object (List.filter (fun (key, _) -> key <> k) fields)
      | other -> other)
  | UReplace x -> x
  | URaise m -> failwith m

let apply_uops ops v = List.fold_left apply_uop v ops
let upd_fn ops v = apply_uops ops v

let u_set k x = USet (k, x)
let u_rm k = URemove k
let u_replace x = UReplace x
let u_raise m = URaise m
let upd1 a = [ a ]
let upd2 a b = [ a; b ]
let upd3 a b c = [ a; b; c ]
let upd0 = []

type eop =
  | AgentUpdate of string * uop list
  | AgentDefault of string option
  | AgentRemove of string
  | CommandAdd of json
  | SkillAdd of json
  | SkillUpdate of string * uop list
  | SkillRemove of string
  | ProviderAdd of P.provider_record
  | ProviderUpdate of string * uop list
  | ProviderRemove of string
  | ModelsSet of string * json list
  | ModelsUpdate of string * string * uop list
  | ModelsRemove of string * string
  | ModelUpdate of string * string * uop list
  | ModelRemove of string * string
  | ModelDefault of string * string
  | RaiseOp of string
  | RegisterTransform of int
  | RegisterOn of int * int
  | DisposeTransform of int
  | ReloadSelf
  | ReloadOn of int

let op_agent_update id u = AgentUpdate (id, u)
let op_agent_default has id = AgentDefault (if has then Some id else None)
let op_agent_remove id = AgentRemove id
let op_command_add x = CommandAdd x
let op_skill_add x = SkillAdd x
let op_skill_update id u = SkillUpdate (id, u)
let op_skill_remove id = SkillRemove id

let op_provider_add_from record_json =
  ProviderAdd
    (match P.provider_record_of_json record_json with
     | Some r -> r
     | None -> { provider = Json.Null; models = []; source_connection = None })

let op_provider_update id u = ProviderUpdate (id, u)
let op_provider_remove id = ProviderRemove id
let models_of = function Json.Array xs -> xs | _ -> []
let op_models_set id xs = ModelsSet (id, xs)
let op_models_update p m u = ModelsUpdate (p, m, u)
let op_models_remove p m = ModelsRemove (p, m)
let op_model_update p m u = ModelUpdate (p, m, u)
let op_model_remove p m = ModelRemove (p, m)
let op_model_default p m = ModelDefault (p, m)
let op_raise m = RaiseOp m
let op_register n = RegisterTransform n
let op_register_on s n = RegisterOn (s, n)
let op_dispose n = DisposeTransform n
let op_reload_self = ReloadSelf
let op_reload_on s = ReloadOn s

let ops1 a = [ a ]
let ops2 a b = [ a; b ]
let ops3 a b c = [ a; b; c ]
let ops0 = []

(* ---------- A: Json helpers ---------- *)

let deep_text depth =
  let b = Buffer.create (2 * depth + 1) in
  for _ = 1 to depth do
    Buffer.add_char b '['
  done;
  Buffer.add_char b '1';
  for _ = 1 to depth do
    Buffer.add_char b ']'
  done;
  Buffer.contents b

let sec_a () =
  let v1 = j "{\"a\":1,\"a\":2,\"b\":3}" in
  show_opt_json "a01.field" (P.field "a" v1);
  show_opt_str "a01.strfield" (P.string_field "a" v1);
  let v2 = j "{\"s\":\"x\",\"n\":7}" in
  show_opt_str "a01.strfield2" (P.string_field "s" v2);
  show_opt_str "a01.strfield3" (P.string_field "n" v2);
  show_opt_json "a01.missing" (P.field "zzz" v2);
  let v3 = j "[1,2]" in
  show_opt_json "a01.nonobj" (P.field "a" v3)

let sec_a2 () =
  let nine = j "9" in
  show_json "a02.set" (P.set_field "a" nine (j "{\"a\":1,\"b\":2,\"a\":3}"));
  show_json "a02.setarr" (P.set_field "a" nine (j "[1,2]"));
  show_json "a02.setnull" (P.set_field "a" nine (j "null"));
  show_json "a02.setnew" (P.set_field "a" nine (j "{\"b\":2}"));
  show_json "a02.setstr" (P.set_field "a" nine (j "\"str\""))

let sec_a3 () =
  show_json "a03.clone" (P.clone (j "{\"a\":1,\"a\":2}"));
  show_json "a03.numbers"
    (P.clone (j "{\"n\":2.50,\"m\":1e2,\"k\":-0,\"big\":123456789012345678}"));
  show_json "a03.escapes" (P.clone (j "{\"s\":\"a\\nb\\u0041\\\\\"}"));
  show_json "a03.mixed" (P.clone (j "[true,false,null,{\"x\":[]}]"))

let sec_a4 () =
  let v = j (deep_text 600) in
  let c = P.clone v in
  out2 "a04.deeplen" (string_of_int (String.length (js c)));
  show_json "a04.deep" c;
  show_json "a04.shallow" (j (deep_text 3))

(* ---------- B: agent editor ---------- *)

let sec_b1 () =
  let editor, get = P.agent_editor P.empty_agents in
  let u = upd2 (u_set "mode" (j "\"primary\"")) (u_set "name" (j "\"Build\"")) in
  show_raised "b01.update"
    (attempt (fun () -> editor.agent_update "build" (upd_fn u)));
  show_agent_state "b01.state" (get ());
  show_list "b01.list" (editor.agent_list ());
  show_opt_json "b01.get" (editor.agent_get "build");
  show_opt_json "b01.getmissing" (editor.agent_get "nope")

let sec_b2 () =
  let seed = P.agent_state_of_json (j "{\"agents\":[{\"id\":\"a\",\"x\":1},{\"id\":\"b\",\"x\":2}]}") in
  let editor, get = P.agent_editor seed in
  let repl = j "{\"id\":\"zzz\",\"y\":3}" in
  show_raised "b02.update"
    (attempt (fun () -> editor.agent_update "a" (upd_fn (upd1 (u_replace repl)))));
  show_agent_state "b02.state" (get ());
  let u2 = upd2 (u_rm "x") (u_set "id" repl) in
  show_raised "b02.update2"
    (attempt (fun () -> editor.agent_update "b" (upd_fn u2)));
  show_agent_state "b02.state2" (get ())

let sec_b3 () =
  let seed = P.agent_state_of_json (j "{\"agents\":[{\"id\":\"a\",\"x\":1}]}") in
  let editor, get = P.agent_editor seed in
  show_raised "b03.update"
    (attempt
       (fun () ->
         editor.agent_update "a" (upd_fn (upd1 (u_replace (j "\"plain\""))))));
  show_agent_state "b03.state" (get ());
  show_list "b03.list" (editor.agent_list ());
  show_opt_json "b03.get" (editor.agent_get "a")

let sec_b4 () =
  let editor, get = P.agent_editor P.empty_agents in
  show_raised "b04.update"
    (attempt
       (fun () -> editor.agent_update "new" (upd_fn (upd1 (u_raise "boom1")))));
  show_agent_state "b04.state" (get ());
  let seed = P.agent_state_of_json (j "{\"agents\":[{\"id\":\"a\",\"x\":1}]}") in
  let editor2, get2 = P.agent_editor seed in
  let u2 = upd2 (u_set "x" (j "9")) (u_raise "boom2") in
  show_raised "b04.update2"
    (attempt (fun () -> editor2.agent_update "a" (upd_fn u2)));
  show_agent_state "b04.state2" (get2 ())

let sec_b5 () =
  let seed =
    P.agent_state_of_json
      (j "{\"agents\":[{\"id\":\"a\"},{\"id\":\"b\"},{\"id\":\"a\",\"v\":2}]}")
  in
  let editor, get = P.agent_editor seed in
  editor.agent_default (Some "b");
  show_agent_state "b05.default" (get ());
  editor.agent_remove "a";
  show_agent_state "b05.removed" (get ());
  editor.agent_default None;
  show_agent_state "b05.cleared" (get ());
  editor.agent_remove "ghost";
  show_agent_state "b05.removeghost" (get ())

let selected_case tag seed =
  let state = P.agent_state_of_json seed in
  show_opt_json (tag ^ ".selected") (P.agent_selected_default state);
  show_list (tag ^ ".sorted") (P.agent_list_sorted state)

let sec_b6 () =
  selected_case "b06.subdefault"
    (j "{\"agents\":[{\"id\":\"plan\",\"mode\":\"subagent\"},{\"id\":\"build\"}],\"default\":\"plan\"}");
  selected_case "b06.hiddendefault"
    (j "{\"agents\":[{\"id\":\"plan\",\"hidden\":true},{\"id\":\"build\"}],\"default\":\"plan\"}");
  selected_case "b06.first"
    (j "{\"agents\":[{\"id\":\"plan\",\"mode\":\"subagent\"},{\"id\":\"ask\"}]}");
  selected_case "b06.none"
    (j "{\"agents\":[{\"id\":\"plan\",\"mode\":\"subagent\"},{\"id\":\"ask\",\"hidden\":true}]}");
  selected_case "b06.ghostdefault"
    (j "{\"agents\":[{\"id\":\"build\",\"hidden\":false},{\"id\":\"plan\"}],\"default\":\"ghost\"}")

let sec_b7 () =
  selected_case "b07.dup"
    (j "{\"agents\":{\"a\":{\"id\":\"a\",\"v\":1},\"b\":{\"id\":\"b\"},\"a\":{\"id\":\"a\",\"v\":2}},\"default\":\"a\"}");
  selected_case "b07.noid" (j "{\"agents\":{\"x\":{\"v\":1},\"y\":{\"id\":\"y\"}}}");
  selected_case "b07.buildfirst"
    (j "{\"agents\":[{\"id\":\"z\"},{\"id\":\"build\"},{\"id\":\"a\"}]}");
  selected_case "b07.buildsub"
    (j "{\"agents\":[{\"id\":\"build\",\"mode\":\"subagent\"},{\"id\":\"plan\"}]}");
  selected_case "b07.hiddenstr"
    (j "{\"agents\":[{\"id\":\"a\",\"hidden\":\"yes\"},{\"id\":\"b\"}]}")

(* ---------- C: command editor ---------- *)

let sec_c1 () =
  let editor, get = P.command_editor [] in
  editor.command_add (j "{\"name\":\"run\",\"description\":\"Run it\",\"extra\":1}");
  show_fields "c01.add" (get ());
  editor.command_add (j "{\"name\":\"test\"}");
  show_fields "c01.nodesc" (get ());
  editor.command_add (j "{\"name\":\"num\",\"description\":42}");
  show_fields "c01.numdesc" (get ())

let sec_c2 () =
  let editor, get = P.command_editor [] in
  editor.command_add (j "{\"name\":\"run\",\"description\":\"one\"}");
  editor.command_add (j "{\"description\":\"noname\"}");
  editor.command_add (j "{\"name\":7,\"description\":\"bad\"}");
  editor.command_add (j "\"str\"");
  show_fields "c02.noops" (get ());
  editor.command_add (j "{\"name\":\"run\",\"description\":\"two\"}");
  editor.command_add (j "{\"name\":\"lint\"}");
  show_fields "c02.replace" (get ());
  out2 "c02.notfound" (esc (P.command_not_found "run"));
  out2 "c02.notfound2" (esc (P.command_not_found ""))

(* ---------- D: skill editor ---------- *)

let sec_d1 () =
  let editor, get = P.skill_editor [] in
  editor.skill_add (j "{\"id\":\"s1\",\"title\":\"One\"}");
  show_fields "d01.nocontent" (get ());
  editor.skill_add (j "{\"id\":\"s2\",\"content\":42}");
  show_fields "d01.numcontent" (get ());
  editor.skill_add (j "{\"id\":\"s3\",\"content\":\"body\"}");
  editor.skill_add (j "{\"title\":\"noid\"}");
  show_fields "d01.adds" (get ());
  show_list "d01.list" (editor.skill_list ());
  show_opt_json "d01.get" (editor.skill_get "s2")

let sec_d2 () =
  let editor, get = P.skill_editor [] in
  show_raised "d02.absent"
    (attempt
       (fun () -> editor.skill_update "ghost" (upd_fn (upd1 (u_raise "boom3")))));
  editor.skill_add (j "{\"id\":\"s1\",\"content\":\"old\"}");
  let u2 = upd2 (u_set "content" (j "\"new\"")) (u_set "id" (j "\"new\"")) in
  show_raised "d02.update"
    (attempt (fun () -> editor.skill_update "s1" (upd_fn u2)));
  show_fields "d02.state" (get ());
  show_raised "d02.raise"
    (attempt
       (fun () -> editor.skill_update "s1" (upd_fn (upd1 (u_raise "boom4")))));
  show_fields "d02.state2" (get ());
  editor.skill_remove "s1";
  show_fields "d02.removed" (get ())

let sec_d3 () =
  let seed =
    P.skill_state_of_json
      (j "[{\"id\":\"s1\",\"content\":\"a\"},{\"id\":\"s1\",\"content\":\"b\"},{\"id\":\"s2\"}]")
  in
  let editor, get = P.skill_editor seed in
  editor.skill_add (j "{\"id\":\"s1\",\"content\":\"c\"}");
  show_fields "d03.replaceall" (get ());
  show_raised "d03.update"
    (attempt
       (fun () ->
         editor.skill_update "s1" (upd_fn (upd1 (u_set "content" (j "\"z\""))))));
  show_fields "d03.state" (get ());
  editor.skill_remove "s1";
  show_fields "d03.removed" (get ())

(* ---------- E: provider editor ---------- *)

let record_from x =
  match P.provider_record_of_json x with
  | Some r -> r
  | None -> { provider = Json.Null; models = []; source_connection = None }

let sec_e1 () =
  let editor, get = P.provider_editor [] in
  editor.provider_add
    (record_from
       (j "{\"provider\":{\"id\":\"p1\",\"name\":\"P1\"},\"models\":{\"m1\":{\"id\":\"m1\"}},\"sourceConnection\":{\"kind\":\"env\"}}"));
  show_provider_state "e01.add" (get ());
  editor.provider_add
    (record_from (j "{\"provider\":{\"name\":\"noid\"},\"models\":{}}"));
  show_provider_state "e01.noid" (get ());
  editor.provider_add
    (record_from
       (j "{\"provider\":{\"id\":\"p1\",\"name\":\"P1b\"},\"models\":{}}"));
  show_provider_state "e01.replace" (get ());
  show_records "e01.list" (editor.provider_list ());
  show_opt_record "e01.get" (editor.provider_get "p1");
  show_opt_record "e01.getmissing" (editor.provider_get "ghost")

let sec_e2 () =
  let editor, get = P.provider_editor [] in
  show_raised "e02.create"
    (attempt
       (fun () ->
         editor.provider_update "p9"
           (upd_fn (upd1 (u_set "name" (j "\"Made\""))))));
  show_provider_state "e02.state" (get ());
  show_raised "e02.raise"
    (attempt
       (fun () ->
         editor.provider_update "p10" (upd_fn (upd1 (u_raise "boom5")))));
  show_provider_state "e02.entrypersists" (get ());
  let u3 = upd2 (u_set "name" (j "\"Made\"")) (u_raise "boom6") in
  show_raised "e02.raise2"
    (attempt (fun () -> editor.provider_update "p9" (upd_fn u3)));
  show_provider_state "e02.state3" (get ())

let sec_e3 () =
  let editor, get = P.provider_editor [] in
  editor.provider_models_set "p1"
    (models_of
       (j "[{\"id\":\"m1\",\"v\":1},{\"name\":\"noid\"},{\"id\":\"m1\",\"v\":2},\"str\",{\"id\":\"m2\"}]"));
  show_provider_state "e03.set" (get ());
  editor.provider_models_set "p1" (models_of (j "[]"));
  show_provider_state "e03.clear" (get ());
  editor.provider_models_set "p2" (models_of (j "{\"id\":\"solo\"}"));
  show_provider_state "e03.nonarray" (get ())

let sec_e4 () =
  let editor, get = P.provider_editor [] in
  show_raised "e04.create"
    (attempt
       (fun () -> editor.provider_models_update "p1" "m1" (upd_fn upd0)));
  show_provider_state "e04.state" (get ());
  let u = upd2 (u_set "providerID" (j "\"other\"")) (u_set "id" (j "\"other\"")) in
  show_raised "e04.update"
    (attempt (fun () -> editor.provider_models_update "p1" "m1" (upd_fn u)));
  show_provider_state "e04.pidnotforced" (get ());
  show_raised "e04.nonobj"
    (attempt
       (fun () ->
         editor.provider_models_update "p1" "m2"
           (upd_fn (upd1 (u_replace (j "\"plain\""))))));
  show_provider_state "e04.state3" (get ())

let sec_e5 () =
  let editor, get = P.provider_editor [] in
  editor.provider_models_remove "ghost" "m1";
  show_provider_state "e05.absent" (get ());
  show_raised "e05.raise"
    (attempt
       (fun () ->
         editor.provider_models_update "p7" "m1"
           (upd_fn (upd1 (u_raise "boom7")))));
  show_provider_state "e05.entrypersists" (get ());
  show_raised "e05.addmodel"
    (attempt
       (fun () -> editor.provider_models_update "p7" "m1" (upd_fn upd0)));
  editor.provider_models_remove "p7" "m1";
  show_provider_state "e05.removed" (get ());
  editor.provider_remove "p7";
  show_provider_state "e05.providerremoved" (get ())

let sec_e6 () =
  let seed =
    P.provider_state_of_json
      (j "{\"p1\":{\"provider\":{\"id\":\"p1\"},\"models\":{}},\"p1\":{\"provider\":{\"id\":\"p1\",\"v\":2},\"models\":{}}}")
  in
  let editor, get = P.provider_editor seed in
  show_raised "e06.update"
    (attempt
       (fun () ->
         editor.provider_update "p1"
           (upd_fn (upd1 (u_set "name" (j "\"Both\""))))));
  show_provider_state "e06.replaceall" (get ());
  show_opt_record "e06.getfirst" (editor.provider_get "p1");
  editor.provider_remove "p1";
  show_provider_state "e06.removed" (get ())

(* ---------- F: model editor ---------- *)

let model_state_from providers model =
  P.model_state_of_json (P.provider_state_of_json providers) model

let show_default tag = function
  | Some (p, m) -> out3 tag "some" (esc p ^ "," ^ esc m)
  | None -> out2 tag "none"

let sec_f1 () =
  let providers =
    j "{\"p1\":{\"provider\":{\"id\":\"p1\"},\"models\":{}},\"p2\":{\"provider\":{\"id\":\"p2\"},\"models\":{}}}"
  in
  let model =
    j "{\"models\":{\"p1\":{\"m1\":{\"id\":\"m1\"},\"m2\":{\"id\":\"m2\"}},\"p1\":{\"m9\":{\"id\":\"m9\"}},\"p2\":[{\"id\":\"m3\"},{\"name\":\"x\"}]},\"defaultModel\":{\"providerID\":\"p2\",\"modelID\":\"m3\"}}"
  in
  let editor, get = P.model_editor (model_state_from providers model) in
  show_model_state "f01.state" (get ());
  show_list "f01.listall" (editor.model_list None);
  show_list "f01.listp1" (editor.model_list (Some "p1"));
  show_list "f01.listghost" (editor.model_list (Some "ghost"));
  show_opt_json "f01.getdup" (editor.model_get "p1" "m9");
  show_opt_json "f01.get" (editor.model_get "p2" "m3");
  show_default "f01.default" (editor.model_default_get ())

let sec_f2 () =
  let model =
    j "{\"models\":{\"p1\":{\"m1\":{\"id\":\"m1\",\"providerID\":\"p1\",\"v\":1}}}}"
  in
  let editor, get = P.model_editor (model_state_from (j "{}") model) in
  show_raised "f02.absentprovider"
    (attempt
       (fun () ->
         editor.model_update "ghost" "m1" (upd_fn (upd1 (u_raise "boom8")))));
  let u =
    upd3 (u_set "providerID" (j "\"other\"")) (u_set "id" (j "\"other\""))
      (u_set "v" (j "\"other\""))
  in
  show_raised "f02.update"
    (attempt (fun () -> editor.model_update "p1" "m1" (upd_fn u)));
  show_model_state "f02.forced" (get ());
  show_raised "f02.create"
    (attempt
       (fun () ->
         editor.model_update "p1" "m2"
           (upd_fn (upd1 (u_replace (j "{\"id\":\"z\",\"extra\":true}"))))));
  show_model_state "f02.state" (get ())

let sec_f3 () =
  let providers =
    j "{\"p1\":{\"provider\":{\"id\":\"p1\",\"name\":\"P\"},\"models\":{\"m1\":{\"id\":\"m1\"}},\"sourceConnection\":null}}"
  in
  let model = j "{\"models\":{\"p1\":{\"m1\":{\"id\":\"m1\"},\"m2\":{\"id\":\"m2\"}}}}" in
  let editor, get = P.model_editor (model_state_from providers model) in
  editor.model_remove "ghost" "m1";
  editor.model_remove "p1" "m1";
  show_model_state "f03.removed" (get ());
  editor.model_default_set "p1" "m2";
  show_model_state "f03.default" (get ());
  show_records "f03.providers" (editor.model_provider_list ());
  show_opt_record "f03.providerget" (editor.model_provider_get "p1");
  show_raised "f03.raise"
    (attempt
       (fun () ->
         editor.model_update "p1" "m2" (upd_fn (upd1 (u_raise "boom9")))));
  show_model_state "f03.state3" (get ())

let sec_f4 () =
  let model =
    j "{\"models\":{\"p1\":{\"m1\":{\"id\":\"m1\"}},\"p1\":{\"m2\":{\"id\":\"m2\"}}}}"
  in
  let editor, get = P.model_editor (model_state_from (j "{}") model) in
  show_raised "f04.update"
    (attempt
       (fun () ->
         editor.model_update "p1" "m3" (upd_fn (upd1 (u_set "v" (j "5"))))));
  show_model_state "f04.replaceall" (get ());
  show_list "f04.list" (editor.model_list None)

(* ---------- G: simple registry ---------- *)

type ('e, 's) simple = {
  reg : 'e P.registry;
  result : 's ref;
  disposers : (int * (unit -> unit)) list ref;
  next_id : int ref;
  op_sets : eop list list ref;
}

let simple_register s cb =
  let id = !(s.next_id) in
  s.next_id := id + 1;
  let dispose = P.register s.reg cb in
  s.disposers := !(s.disposers) @ [ (id, dispose) ];
  id

let simple_dispose s id =
  match List.assoc_opt id !(s.disposers) with
  | Some dispose -> dispose ()
  | None -> ()

let simple_add_op_set s ops =
  s.op_sets := !(s.op_sets) @ [ ops ];
  List.length !(s.op_sets) - 1

let rec apply_simple_agent s (editor : P.agent_editor) = function
  | AgentUpdate (id, u) -> editor.agent_update id (upd_fn u)
  | AgentDefault d -> editor.agent_default d
  | AgentRemove id -> editor.agent_remove id
  | RaiseOp m -> failwith m
  | RegisterTransform n ->
      ignore
        (simple_register s (fun ed ->
             List.iter (apply_simple_agent s ed) (List.nth !(s.op_sets) n)))
  | DisposeTransform n -> simple_dispose s n
  | _ -> ()

let rec apply_simple_command s (editor : P.command_editor) = function
  | CommandAdd x -> editor.command_add x
  | RaiseOp m -> failwith m
  | RegisterTransform n ->
      ignore
        (simple_register s (fun ed ->
             List.iter (apply_simple_command s ed) (List.nth !(s.op_sets) n)))
  | DisposeTransform n -> simple_dispose s n
  | _ -> ()

let rec apply_simple_skill s (editor : P.skill_editor) = function
  | SkillAdd x -> editor.skill_add x
  | SkillUpdate (id, u) -> editor.skill_update id (upd_fn u)
  | SkillRemove id -> editor.skill_remove id
  | RaiseOp m -> failwith m
  | RegisterTransform n ->
      ignore
        (simple_register s (fun ed ->
             List.iter (apply_simple_skill s ed) (List.nth !(s.op_sets) n)))
  | DisposeTransform n -> simple_dispose s n
  | _ -> ()

let rec apply_simple_provider s (editor : P.provider_editor) = function
  | ProviderAdd r -> editor.provider_add r
  | ProviderUpdate (id, u) -> editor.provider_update id (upd_fn u)
  | ProviderRemove id -> editor.provider_remove id
  | ModelsSet (id, xs) -> editor.provider_models_set id xs
  | ModelsUpdate (p, m, u) -> editor.provider_models_update p m (upd_fn u)
  | ModelsRemove (p, m) -> editor.provider_models_remove p m
  | RaiseOp m -> failwith m
  | RegisterTransform n ->
      ignore
        (simple_register s (fun ed ->
             List.iter (apply_simple_provider s ed) (List.nth !(s.op_sets) n)))
  | DisposeTransform n -> simple_dispose s n
  | _ -> ()

let rec apply_simple_model s (editor : P.model_editor) = function
  | ModelUpdate (p, m, u) -> editor.model_update p m (upd_fn u)
  | ModelRemove (p, m) -> editor.model_remove p m
  | ModelDefault (p, m) -> editor.model_default_set p m
  | RaiseOp m -> failwith m
  | RegisterTransform n ->
      ignore
        (simple_register s (fun ed ->
             List.iter (apply_simple_model s ed) (List.nth !(s.op_sets) n)))
  | DisposeTransform n -> simple_dispose s n
  | _ -> ()

let make_simple_agent seed =
  let result = ref seed in
  let get_ref = ref (fun () -> seed) in
  let reg =
    P.registry (fun () ->
        let editor, get = P.agent_editor seed in
        get_ref := get;
        editor)
  in
  let s =
    { reg; result; disposers = ref []; next_id = ref 1; op_sets = ref [] }
  in
  (s, get_ref)

let simple_rebuild_agent s get_ref =
  attempt (fun () ->
      ignore (P.rebuild s.reg);
      s.result := !get_ref ())

let make_simple_fields seed make_editor =
  let result = ref seed in
  let get_ref = ref (fun () -> seed) in
  let reg =
    P.registry (fun () ->
        let editor, get = make_editor seed in
        get_ref := get;
        editor)
  in
  let s =
    { reg; result; disposers = ref []; next_id = ref 1; op_sets = ref [] }
  in
  (s, get_ref)

let simple_rebuild_fields s get_ref =
  attempt (fun () ->
      ignore (P.rebuild s.reg);
      s.result := !get_ref ())

let sec_g1 () =
  let s, get_ref = make_simple_agent P.empty_agents in
  let u = upd1 (u_set "name" (j "\"Build\"")) in
  let id1 =
    simple_register s (fun ed ->
        List.iter (apply_simple_agent s ed) (ops1 (op_agent_update "build" u)))
  in
  out2 "g01.id1" (string_of_int id1);
  let id2 =
    simple_register s (fun ed ->
        List.iter (apply_simple_agent s ed)
          (ops1 (op_agent_default true "build")))
  in
  out2 "g01.id2" (string_of_int id2);
  show_raised "g01.rebuild" (simple_rebuild_agent s get_ref);
  show_agent_state "g01.state" !(s.result);
  simple_dispose s id1;
  show_raised "g01.rebuild2" (simple_rebuild_agent s get_ref);
  show_agent_state "g01.state2" !(s.result);
  show_raised "g01.reload" (simple_rebuild_agent s get_ref);
  show_agent_state "g01.state3" !(s.result)

let sec_g2 () =
  let s, get_ref = make_simple_agent P.empty_agents in
  let u1 = upd1 (u_set "x" (j "1")) in
  let u2 = upd1 (u_set "x" (j "2")) in
  let u3 = upd1 (u_set "x" (j "3")) in
  let id1 =
    simple_register s (fun ed ->
        List.iter (apply_simple_agent s ed) (ops1 (op_agent_update "a" u1)))
  in
  let id2 =
    simple_register s (fun ed ->
        List.iter (apply_simple_agent s ed) (ops1 (op_agent_update "a" u2)))
  in
  let id3 =
    simple_register s (fun ed ->
        List.iter (apply_simple_agent s ed) (ops1 (op_agent_update "a" u3)))
  in
  show_ints "g02.ids" [ id1; id2; id3 ];
  show_raised "g02.rebuild" (simple_rebuild_agent s get_ref);
  show_agent_state "g02.state" !(s.result);
  simple_dispose s id2;
  simple_dispose s id2;
  show_raised "g02.rebuild2" (simple_rebuild_agent s get_ref);
  show_agent_state "g02.state2" !(s.result);
  let id4 =
    simple_register s (fun ed ->
        List.iter (apply_simple_agent s ed) (ops1 (op_agent_update "a" u2)))
  in
  out2 "g02.id4" (string_of_int id4);
  show_raised "g02.rebuild3" (simple_rebuild_agent s get_ref);
  show_agent_state "g02.state3" !(s.result)

let sec_g3 () =
  let s, get_ref = make_simple_agent P.empty_agents in
  let u = upd1 (u_set "v" (j "1")) in
  ignore
    (simple_register s (fun ed ->
         List.iter (apply_simple_agent s ed) (ops1 (op_agent_update "a" u))));
  show_raised "g03.rebuild" (simple_rebuild_agent s get_ref);
  show_agent_state "g03.state" !(s.result);
  ignore
    (simple_register s (fun ed ->
         List.iter (apply_simple_agent s ed) (ops1 (op_raise "boom10"))));
  show_raised "g03.raise" (simple_rebuild_agent s get_ref);
  show_agent_state "g03.state2" !(s.result);
  let s2, get_ref2 = make_simple_agent P.empty_agents in
  show_raised "g03.empty" (simple_rebuild_agent s2 get_ref2);
  show_agent_state "g03.state3" !(s2.result)

let sec_g4 () =
  let s, get_ref = make_simple_agent P.empty_agents in
  let u1 = upd1 (u_set "v" (j "1")) in
  let u2 = upd1 (u_set "v" (j "2")) in
  let inner = simple_add_op_set s (ops1 (op_agent_update "b" u2)) in
  ignore
    (simple_register s (fun ed ->
         List.iter (apply_simple_agent s ed)
           (ops2 (op_agent_update "a" u1) (op_register inner))));
  show_raised "g04.rebuild" (simple_rebuild_agent s get_ref);
  show_agent_state "g04.state" !(s.result);
  show_raised "g04.rebuild2" (simple_rebuild_agent s get_ref);
  show_agent_state "g04.state2" !(s.result)

let sec_g5 () =
  let s, get_ref = make_simple_agent P.empty_agents in
  let u1 = upd1 (u_set "v" (j "1")) in
  let u2 = upd1 (u_set "v" (j "2")) in
  ignore
    (simple_register s (fun ed ->
         List.iter (apply_simple_agent s ed)
           (ops2 (op_dispose 2) (op_agent_update "a" u1))));
  ignore
    (simple_register s (fun ed ->
         List.iter (apply_simple_agent s ed) (ops1 (op_agent_update "b" u2))));
  show_raised "g05.rebuild" (simple_rebuild_agent s get_ref);
  show_agent_state "g05.state" !(s.result);
  show_raised "g05.rebuild2" (simple_rebuild_agent s get_ref);
  show_agent_state "g05.state2" !(s.result)

let sec_g6 () =
  let s, get_ref = make_simple_fields [] P.command_editor in
  ignore
    (simple_register s (fun ed ->
         List.iter (apply_simple_command s ed)
           (ops2
              (op_command_add (j "{\"name\":\"run\",\"description\":\"R\"}"))
              (op_command_add (j "{\"name\":\"test\"}")))));
  show_raised "g06.rebuild" (simple_rebuild_fields s get_ref);
  show_fields "g06.state" !(s.result);
  let s2, get_ref2 = make_simple_fields [] P.provider_editor in
  ignore
    (simple_register s2 (fun ed ->
         List.iter (apply_simple_provider s2 ed)
           (ops1
              (op_models_set "p1"
                 (models_of (j "[{\"id\":\"m1\"},{\"id\":\"m2\"}]"))))));
  show_raised "g06.rebuild2" (simple_rebuild_fields s2 get_ref2);
  show_provider_state "g06.state2" !(s2.result)

let sec_g7 () =
  let seed =
    P.model_state_of_json [] (j "{\"models\":{\"p1\":{}},\"providers\":{}}")
  in
  let s, get_ref = make_simple_fields seed P.model_editor in
  ignore
    (simple_register s (fun ed ->
         List.iter (apply_simple_model s ed)
           (ops2 (op_model_update "p1" "m1" upd0) (op_model_default "p1" "m1"))));
  show_raised "g07.rebuild" (simple_rebuild_fields s get_ref);
  show_model_state "g07.state" !(s.result);
  let s2, get_ref2 = make_simple_fields [] P.skill_editor in
  ignore
    (simple_register s2 (fun ed ->
         List.iter (apply_simple_skill s2 ed)
           (ops2 (op_skill_add (j "{\"id\":\"s1\"}")) op_reload_self)));
  show_raised "g07.rebuild2" (simple_rebuild_fields s2 get_ref2);
  show_fields "g07.state2" !(s2.result)

(* ---------- H: reverse_handler ---------- *)

type rule = RDefault | ROk of json | RErr of string | RParams

let make_client rules =
  let log = ref [] in
  let call label params =
    log := !log @ [ label ^ "|" ^ js params ];
    match List.assoc_opt label rules with
    | Some (ROk v) -> Ok v
    | Some (RErr e) -> Error e
    | Some RParams -> Ok params
    | Some RDefault | None ->
        Ok
          (Json.Object
             [ ("method", Json.String label); ("params", params) ])
  in
  let client : P.client =
    {
      session = (fun name params -> call ("session:" ^ name) params);
      credential_activate = call "credential.activate";
      agent_list = call "agent.list";
      agent_get = (fun id -> call "agent.get" (Json.String id));
      provider_list = (fun () -> call "provider.list" Json.Null);
      provider_get = (fun id -> call "provider.get" (Json.String id));
      model_list = call "model.list";
      model_default = (fun () -> call "model.default" Json.Null);
      command_list = (fun () -> call "command.list" Json.Null);
      reload = (fun d -> call "reload" (Json.String d));
    }
  in
  (client, log)

let client_case client tag method_name params =
  show_result tag (P.reverse_handler client method_name params)

let client_log tag log =
  show_strs (tag ^ ".log") !log;
  log := []

let sec_h1 () =
  let client, log = make_client [] in
  let p1 = j "{\"x\":1}" in
  client_case client "h01.list" "session.list" p1;
  client_case client "h01.create" "session.create" p1;
  client_case client "h01.wait" "session.wait" p1;
  client_case client "h01.unknown" "session.frobnicate" p1;
  client_log "h01" log

let sec_h2 () =
  let client, log = make_client [] in
  client_case client "h02.rename" "session.command"
    (j "{\"name\":\"run\",\"args\":[1]}");
  client_case client "h02.noname" "session.command" (j "{\"command\":\"x\"}");
  client_case client "h02.numnname" "session.command" (j "{\"name\":123}");
  client_case client "h02.strparams" "session.command" (j "\"str\"");
  client_case client "h02.both" "session.command"
    (j "{\"name\":\"a\",\"command\":\"b\"}");
  client_log "h02" log

let sec_h3 () =
  let client, log = make_client [] in
  let p1 = j "{}" in
  client_case client "h03.formlist" "session.form.list" p1;
  client_case client "h03.formreply" "session.form.reply" p1;
  client_case client "h03.formbogus" "session.form.bogus" p1;
  client_case client "h03.form2" "session.form" p1;
  client_case client "h03.entryput" "session.instructions.entry.put" p1;
  client_case client "h03.entrybogus" "session.instructions.entry.bogus" p1;
  client_case client "h03.entry3" "session.instructions.entry" p1;
  client_case client "h03.instructions2" "session.instructions" p1;
  client_log "h03" log

let sec_h4 () =
  let client, log = make_client [] in
  client_case client "h04.activate" "credential.activate" (j "{\"token\":\"t\"}");
  client_case client "h04.deactivate" "credential.deactivate" (j "{\"token\":\"t\"}");
  let p2 = j "{\"agentID\":\"build\"}" in
  client_case client "h04.agentlist" "agent.list" p2;
  client_case client "h04.agentget" "agent.get" p2;
  client_case client "h04.agentgetmissing" "agent.get" (j "{}");
  client_case client "h04.agentgetnum" "agent.get" (j "{\"agentID\":5}");
  client_log "h04" log

let sec_h5 () =
  let client, log = make_client [] in
  let p1 = j "{\"providerID\":\"p1\"}" in
  client_case client "h05.providerlist" "provider.list" p1;
  client_case client "h05.providerget" "provider.get" p1;
  client_case client "h05.providergetmissing" "provider.get" (j "{}");
  client_case client "h05.modellist" "model.list" p1;
  client_case client "h05.modeldefault" "model.default" p1;
  client_case client "h05.commandlist" "command.list" p1;
  client_log "h05" log

let sec_h6 () =
  let client, log = make_client [] in
  let p1 = j "{}" in
  client_case client "h06.agentreload" "agent.reload" p1;
  client_case client "h06.commandreload" "command.reload" p1;
  client_case client "h06.providerreload" "provider.reload" p1;
  client_case client "h06.modelreload" "model.reload" p1;
  client_case client "h06.skillreload" "skill.reload" p1;
  client_case client "h06.sessionreload" "session.reload" p1;
  client_case client "h06.credentialreload" "credential.reload" p1;
  client_log "h06" log

let sec_h7 () =
  let client, log = make_client [] in
  let p1 = j "{}" in
  client_case client "h07.foobar" "foo.bar" p1;
  client_case client "h07.agentgetx" "agent.get.x" p1;
  client_case client "h07.empty" "" p1;
  client_case client "h07.dots" "a..b" p1;
  client_case client "h07.sessiondot" "session..list" p1;
  client_case client "h07.single" "agent" p1;
  client_case client "h07.trailing" "agent.list." p1;
  client_case client "h07.leading" ".agent.list" p1;
  client_log "h07" log

let sec_h8 () =
  let client, log =
    make_client
      [
        ("session:list", RErr "net down");
        ("agent.list", ROk (j "{\"agents\":[]}"));
        ("model.list", RParams);
        ("provider.list", RDefault);
      ]
  in
  let p1 = j "{\"q\":1}" in
  client_case client "h08.sessionerr" "session.list" p1;
  client_case client "h08.agentok" "agent.list" p1;
  client_case client "h08.modelparams" "model.list" p1;
  client_case client "h08.providerdefault" "provider.list" p1;
  client_case client "h08.commanddefault" "command.list" p1;
  client_log "h08" log

let sec_h9 () =
  show_strs "h09.sessionmethods" P.session_methods;
  show_strs "h09.formmethods" P.session_form_methods;
  show_strs "h09.instrmethods" P.session_instruction_methods;
  show_strs "h09.credmethods" P.credential_methods;
  show_result "h09.notfound" (P.not_found "Agent" "x1")

(* ---------- I: State / domain registry ---------- *)

type world = {
  registry : P.domain_registry;
  reports : string list ref;
  disposers : (unit -> unit) list ref;
  snapshots : (unit -> unit) list ref;
  groups : P.State.group list ref;
  op_sets : eop list list ref;
  action_sets : action list list ref;
  scratch : int list ref;
  notify_raises : string array;
  notify_calls : int array;
}

and action =
  | ATransform of int * int
  | ADispose of int
  | AReload of int
  | ARaise of string
  | ABatch of bool * int
  | AWithGroup of int * int
  | AGet of int
  | ASetNotifyRaise of int * string
  | ACreateGroup of int * string
  | AApplySnapshot of json
  | ADisposeSnapshot of int

let make_registry seed =
  let events = ref [] in
  let notify_calls = Array.make 5 0 in
  let notify_raises = Array.make 5 "" in
  let publish idx event =
    events := !events @ [ event ];
    if notify_raises.(idx) <> "" then failwith notify_raises.(idx)
  in
  let seed_field name =
    Option.value (P.field name seed) ~default:(Json.Object [])
  in
  let agent_seed = P.agent_state_of_json (seed_field "agent") in
  let command_seed = P.command_state_of_json (seed_field "command") in
  let skill_seed = P.skill_state_of_json (seed_field "skill") in
  let provider_seed = P.provider_state_of_json (seed_field "provider") in
  let model_seed = P.model_state_of_json provider_seed (seed_field "model") in
  let counted idx notify cell =
    notify_calls.(idx) <- notify_calls.(idx) + 1;
    notify cell
  in
  let registry : P.domain_registry =
    {
      agents =
        P.State.create ~name:"agent"
          ~initial:(fun () -> ref agent_seed)
          ~editor:P.agent_editor_ref
          ~notify:
            (counted 0
               (P.State.changes
                  (fun cell -> Json.Array (P.agent_list_sorted !cell))
                  (fun _ -> publish 0 "agent.updated")))
          ();
      commands =
        P.State.create ~name:"command"
          ~initial:(fun () -> ref command_seed)
          ~editor:P.command_editor_ref
          ~notify:
            (counted 1
               (P.State.changes
                  (fun cell -> Json.Array (List.map snd !cell))
                  (fun _ -> publish 1 "command.updated")))
          ();
      skills =
        P.State.create ~name:"skill"
          ~initial:(fun () -> ref skill_seed)
          ~editor:P.skill_editor_ref
          ~notify:
            (counted 2
               (P.State.changes
                  (fun cell -> Json.Array (List.map snd !cell))
                  (fun _ -> publish 2 "skill.updated")))
          ();
      providers =
        P.State.create ~name:"provider"
          ~initial:(fun () -> ref provider_seed)
          ~editor:P.provider_editor_ref
          ~notify:(counted 3 (fun _ -> publish 3 "provider.updated"))
          ();
      models =
        P.State.create ~name:"model"
          ~initial:(fun () -> ref model_seed)
          ~editor:P.model_editor_ref
          ~notify:(counted 4 (fun _ -> publish 4 "model.updated"))
          ();
      events;
    }
  in
  (registry, notify_calls, notify_raises)

let world_new seed =
  let registry, notify_calls, notify_raises = make_registry seed in
  {
    registry;
    reports = ref [];
    disposers = ref [];
    snapshots = ref [];
    groups = ref [];
    op_sets = ref [];
    action_sets = ref [];
    scratch = ref [];
    notify_raises;
    notify_calls;
  }

let add_op_set w ops =
  w.op_sets := !(w.op_sets) @ [ ops ];
  List.length !(w.op_sets) - 1

let add_action_set w actions =
  w.action_sets := !(w.action_sets) @ [ actions ];
  List.length !(w.action_sets) - 1

let dispose_slot w n =
  if n >= 0 && n < List.length !(w.disposers) then
    (List.nth !(w.disposers) n) ()

let reload_state w = function
  | 0 -> P.State.reload w.registry.agents
  | 1 -> P.State.reload w.registry.commands
  | 2 -> P.State.reload w.registry.skills
  | 3 -> P.State.reload w.registry.providers
  | _ -> P.State.reload w.registry.models

let get_state w = function
  | 0 -> ignore (P.State.get w.registry.agents)
  | 1 -> ignore (P.State.get w.registry.commands)
  | 2 -> ignore (P.State.get w.registry.skills)
  | 3 -> ignore (P.State.get w.registry.providers)
  | _ -> ignore (P.State.get w.registry.models)

let revision_of w = function
  | 0 -> P.State.revision w.registry.agents
  | 1 -> P.State.revision w.registry.commands
  | 2 -> P.State.revision w.registry.skills
  | 3 -> P.State.revision w.registry.providers
  | _ -> P.State.revision w.registry.models

let rec register_transform w idx op_set =
  let ops = List.nth !(w.op_sets) op_set in
  let dispose =
    match idx with
    | 0 ->
        P.State.transform w.registry.agents (fun editor ->
            List.iter (apply_agent_op w editor) ops)
    | 1 ->
        P.State.transform w.registry.commands (fun editor ->
            List.iter (apply_command_op w editor) ops)
    | 2 ->
        P.State.transform w.registry.skills (fun editor ->
            List.iter (apply_skill_op w editor) ops)
    | 3 ->
        P.State.transform w.registry.providers (fun editor ->
            List.iter (apply_provider_op w editor) ops)
    | _ ->
        P.State.transform w.registry.models (fun editor ->
            List.iter (apply_model_op w editor) ops)
  in
  w.disposers := !(w.disposers) @ [ dispose ];
  List.length !(w.disposers) - 1

and control_op w self_idx = function
  | RegisterTransform n -> ignore (register_transform w self_idx n)
  | RegisterOn (s, n) -> ignore (register_transform w s n)
  | DisposeTransform n -> dispose_slot w n
  | ReloadSelf -> reload_state w self_idx
  | ReloadOn s -> reload_state w s
  | _ -> ()

and apply_agent_op w (editor : P.agent_editor) = function
  | AgentUpdate (id, u) -> editor.agent_update id (upd_fn u)
  | AgentDefault d -> editor.agent_default d
  | AgentRemove id -> editor.agent_remove id
  | RaiseOp m -> failwith m
  | (RegisterTransform _ | RegisterOn _ | DisposeTransform _ | ReloadSelf
    | ReloadOn _) as op ->
      control_op w 0 op
  | _ -> ()

and apply_command_op w (editor : P.command_editor) = function
  | CommandAdd x -> editor.command_add x
  | RaiseOp m -> failwith m
  | (RegisterTransform _ | RegisterOn _ | DisposeTransform _ | ReloadSelf
    | ReloadOn _) as op ->
      control_op w 1 op
  | _ -> ()

and apply_skill_op w (editor : P.skill_editor) = function
  | SkillAdd x -> editor.skill_add x
  | SkillUpdate (id, u) -> editor.skill_update id (upd_fn u)
  | SkillRemove id -> editor.skill_remove id
  | RaiseOp m -> failwith m
  | (RegisterTransform _ | RegisterOn _ | DisposeTransform _ | ReloadSelf
    | ReloadOn _) as op ->
      control_op w 2 op
  | _ -> ()

and apply_provider_op w (editor : P.provider_editor) = function
  | ProviderAdd r -> editor.provider_add r
  | ProviderUpdate (id, u) -> editor.provider_update id (upd_fn u)
  | ProviderRemove id -> editor.provider_remove id
  | ModelsSet (id, xs) -> editor.provider_models_set id xs
  | ModelsUpdate (p, m, u) -> editor.provider_models_update p m (upd_fn u)
  | ModelsRemove (p, m) -> editor.provider_models_remove p m
  | RaiseOp m -> failwith m
  | (RegisterTransform _ | RegisterOn _ | DisposeTransform _ | ReloadSelf
    | ReloadOn _) as op ->
      control_op w 3 op
  | _ -> ()

and apply_model_op w (editor : P.model_editor) = function
  | ModelUpdate (p, m, u) -> editor.model_update p m (upd_fn u)
  | ModelRemove (p, m) -> editor.model_remove p m
  | ModelDefault (p, m) -> editor.model_default_set p m
  | RaiseOp m -> failwith m
  | (RegisterTransform _ | RegisterOn _ | DisposeTransform _ | ReloadSelf
    | ReloadOn _) as op ->
      control_op w 4 op
  | _ -> ()

let rec run_action w = function
  | ATransform (idx, op_set) ->
      let slot = register_transform w idx op_set in
      w.scratch := !(w.scratch) @ [ slot ]
  | ADispose n -> dispose_slot w n
  | AReload idx -> reload_state w idx
  | ARaise m -> failwith m
  | ABatch (shutdown, aset) ->
      P.State.run_batch shutdown (fun () ->
          List.iter (run_action w) (List.nth !(w.action_sets) aset))
  | AWithGroup (gid, aset) ->
      P.State.with_group (List.nth !(w.groups) gid) (fun () ->
          List.iter (run_action w) (List.nth !(w.action_sets) aset))
  | AGet idx -> get_state w idx
  | ASetNotifyRaise (idx, msg) -> w.notify_raises.(idx) <- msg
  | ACreateGroup (kind, report_raise) ->
      let group =
        P.State.group (fun failure refresh ->
            w.reports :=
              !(w.reports)
              @ [
                  failure.P.State.state ^ "|"
                  ^ Printexc.to_string failure.P.State.cause;
                ];
            if report_raise <> "" then failwith report_raise;
            if kind = 1 then refresh ())
      in
      w.groups := !(w.groups) @ [ group ];
      w.scratch := !(w.scratch) @ [ List.length !(w.groups) - 1 ]
  | AApplySnapshot snap ->
      let dispose =
        P.apply_snapshot w.registry
          ~report:(fun state cause ->
            w.reports := !(w.reports) @ [ state ^ "|" ^ cause ])
          snap
      in
      w.snapshots := !(w.snapshots) @ [ dispose ];
      w.scratch := !(w.scratch) @ [ List.length !(w.snapshots) - 1 ]
  | ADisposeSnapshot h -> (List.nth !(w.snapshots) h) ()

let run_acts w actions = attempt (fun () -> List.iter (run_action w) actions)

let act_transform idx os = ATransform (idx, os)
let act_dispose n = ADispose n
let act_reload idx = AReload idx
let act_raise m = ARaise m
let act_batch sh aset = ABatch (sh, aset)
let act_with_group g aset = AWithGroup (g, aset)
let act_get idx = AGet idx
let act_set_notify_raise idx m = ASetNotifyRaise (idx, m)
let act_create_group k m = ACreateGroup (k, m)
let act_snapshot x = AApplySnapshot x
let act_dispose_snapshot h = ADisposeSnapshot h

let acts1 a = [ a ]
let acts2 a b = [ a; b ]
let acts3 a b c = [ a; b; c ]
let acts4 a b c d = [ a; b; c; d ]
let acts5 a b c d e = [ a; b; c; d; e ]

let world_show tag w =
  (match attempt_val (fun () -> P.registry_seed_json w.registry) with
   | OOk v -> out2 (tag ^ ".seed") (js v)
   | ORaised t -> out3 (tag ^ ".seed") "RAISED" (esc t));
  show_strs (tag ^ ".events") (P.registry_events w.registry);
  show_strs (tag ^ ".reports") !(w.reports);
  show_ints (tag ^ ".rev") (List.map (revision_of w) [ 0; 1; 2; 3; 4 ]);
  show_ints (tag ^ ".notify") (Array.to_list w.notify_calls);
  show_ints (tag ^ ".scratch") !(w.scratch)

let show_agent tag w =
  match attempt_val (fun () -> P.registry_agents w.registry) with
  | ORaised t -> out3 tag "RAISED" (esc t)
  | OOk state ->
      show_agent_state (tag ^ ".state") state;
      show_list (tag ^ ".sorted") (P.agent_list_sorted state);
      show_opt_json (tag ^ ".selected") (P.agent_selected_default state)

let show_fields_state tag w idx =
  let get_fields () =
    if idx = 1 then P.registry_commands w.registry
    else P.registry_skills w.registry
  in
  match attempt_val get_fields with
  | ORaised t -> out3 tag "RAISED" (esc t)
  | OOk fields ->
      show_fields (tag ^ ".state") fields;
      show_list (tag ^ ".list") (List.map snd fields)

let show_provider tag w =
  match attempt_val (fun () -> P.registry_providers w.registry) with
  | ORaised t -> out3 tag "RAISED" (esc t)
  | OOk state -> show_provider_state (tag ^ ".state") state

let show_model tag w =
  match attempt_val (fun () -> P.registry_models w.registry) with
  | ORaised t -> out3 tag "RAISED" (esc t)
  | OOk state ->
      show_model_state (tag ^ ".state") state;
      let editor, _get = P.model_editor state in
      show_list (tag ^ ".list") (editor.model_list None);
      show_default (tag ^ ".default") (editor.model_default_get ())

let sec_i1 () =
  let w =
    world_new
      (j "{\"agent\":{\"agents\":[{\"id\":\"a\",\"v\":1},{\"name\":\"noid\"},{\"id\":\"a\",\"v\":2}],\"default\":\"a\"},\"command\":[{\"name\":\"run\"},{\"x\":1}],\"skill\":[{\"id\":\"s1\"}],\"provider\":[{\"provider\":{\"id\":\"p1\"},\"models\":[{\"id\":\"m1\"}]},{\"provider\":{\"name\":\"noid\"}},{\"models\":{}}],\"model\":{\"models\":{\"p1\":[{\"id\":\"m1\"}],\"p2\":{\"m2\":{\"id\":\"m2\"}},\"p3\":7},\"defaultModel\":{\"providerID\":\"p1\"}}}")
  in
  world_show "i01" w;
  show_agent "i01.agent" w;
  show_provider "i01.provider" w;
  show_model "i01.model" w

let sec_i2 () =
  let w =
    world_new
      (j "{\"agent\":{\"agents\":{\"a\":{\"id\":\"a\",\"v\":1},\"a\":{\"id\":\"a\",\"v\":2}}},\"command\":{\"run\":{\"name\":\"run\"}},\"skill\":{\"s1\":{\"id\":\"s1\",\"content\":\"c\"}},\"provider\":{\"key1\":{\"provider\":{\"id\":\"other\"},\"models\":{\"m1\":{\"id\":\"m1\"}},\"sourceConnection\":null},\"bad\":{\"models\":{}}},\"model\":{\"models\":{\"key1\":{\"m1\":{\"id\":\"m1\"}}},\"defaultModel\":{\"providerID\":\"key1\",\"modelID\":\"m1\"}}}")
  in
  world_show "i02" w;
  show_fields_state "i02.command" w 1;
  show_fields_state "i02.skill" w 2

let sec_i3 () =
  let w = world_new (j "{}") in
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "x" u)) in
  show_raised "i03.t1" (run_acts w (acts1 (act_transform 0 os1)));
  world_show "i03.after1" w;
  let os2 = add_op_set w (ops1 (op_agent_update "x" u)) in
  show_raised "i03.t2" (run_acts w (acts1 (act_transform 0 os2)));
  world_show "i03.after2" w;
  let os3 = add_op_set w (ops1 (op_provider_update "p1" upd0)) in
  show_raised "i03.t3" (run_acts w (acts1 (act_transform 3 os3)));
  world_show "i03.after3" w;
  let os4 = add_op_set w (ops1 (op_provider_update "p1" upd0)) in
  show_raised "i03.t4" (run_acts w (acts1 (act_transform 3 os4)));
  world_show "i03.after4" w

let sec_i4 () =
  let w = world_new (j "{}") in
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "x" u)) in
  show_raised "i04.t1" (run_acts w (acts1 (act_transform 0 os1)));
  world_show "i04.after1" w;
  show_raised "i04.dispose" (run_acts w (acts1 (act_dispose 0)));
  world_show "i04.after2" w;
  show_raised "i04.dispose2" (run_acts w (acts1 (act_dispose 0)));
  world_show "i04.after3" w;
  show_raised "i04.reload" (run_acts w (acts1 (act_reload 0)));
  world_show "i04.after4" w

let sec_i5 () =
  let w = world_new (j "{}") in
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "a" u)) in
  let os2 = add_op_set w (ops1 (op_agent_update "b" u)) in
  let aset =
    add_action_set w
      (acts5 (act_transform 0 os1) (act_transform 0 os2) (act_get 0)
         (act_reload 1) (act_transform 0 os1))
  in
  show_raised "i05.batch" (run_acts w (acts1 (act_batch false aset)));
  world_show "i05.after" w;
  show_agent "i05.agent" w

let sec_i6 () =
  let w = world_new (j "{}") in
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "a" u)) in
  let os2 = add_op_set w (ops1 (op_skill_add (j "{\"id\":\"s1\"}"))) in
  let inner_set = add_action_set w (acts1 (act_transform 0 os1)) in
  let outer_set =
    add_action_set w (acts2 (act_batch false inner_set) (act_transform 2 os2))
  in
  show_raised "i06.batch" (run_acts w (acts1 (act_batch false outer_set)));
  world_show "i06.after" w

let sec_i7 () =
  let w = world_new (j "{}") in
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "a" u)) in
  let aset = add_action_set w (acts2 (act_transform 0 os1) (act_raise "runboom")) in
  show_raised "i07.batch" (run_acts w (acts1 (act_batch false aset)));
  world_show "i07.after" w;
  show_agent "i07.agent" w

let sec_i8 () =
  let w = world_new (j "{}") in
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "a" u)) in
  show_raised "i08.transform"
    (run_acts w (acts2 (act_set_notify_raise 0 "pubfail") (act_transform 0 os1)));
  world_show "i08.after" w;
  show_agent "i08.agent" w;
  show_raised "i08.reload"
    (run_acts w (acts2 (act_set_notify_raise 0 "") (act_reload 0)));
  world_show "i08.after2" w

let sec_i9 () =
  let w = world_new (j "{}") in
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "a" u)) in
  let os2 = add_op_set w (ops1 (op_provider_update "p1" upd0)) in
  let aset = add_action_set w (acts2 (act_transform 0 os1) (act_transform 3 os2)) in
  show_raised "i09.batch"
    (run_acts w (acts2 (act_set_notify_raise 0 "pubfail") (act_batch false aset)));
  world_show "i09.after" w

let sec_i9b () =
  let w = world_new (j "{}") in
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "a" u)) in
  let aset = add_action_set w (acts2 (act_transform 0 os1) (act_raise "runboom")) in
  show_raised "i09b.batch"
    (run_acts w (acts2 (act_set_notify_raise 0 "pubfail") (act_batch false aset)));
  world_show "i09b.after" w

let sec_i10 () =
  let w = world_new (j "{\"agent\":{\"agents\":[{\"id\":\"seed\"}]}}") in
  show_agent "i10.before" w;
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "a" u)) in
  let aset = add_action_set w (acts2 (act_transform 0 os1) (act_reload 3)) in
  show_raised "i10.shutdown" (run_acts w (acts1 (act_batch true aset)));
  world_show "i10.after" w;
  show_agent "i10.agent" w;
  let os2 = add_op_set w (ops1 (op_agent_update "b" u)) in
  show_raised "i10.afterclose"
    (run_acts w (acts3 (act_transform 0 os2) (act_reload 0) (act_get 0)));
  world_show "i10.after2" w;
  show_agent "i10.agent2" w

let sec_i11 () =
  let w = world_new (j "{}") in
  show_raised "i11.group" (run_acts w (acts1 (act_create_group 1 "")));
  let os1 = add_op_set w (ops1 (op_raise "boom11")) in
  let aset = add_action_set w (acts1 (act_transform 0 os1)) in
  show_raised "i11.transform" (run_acts w (acts1 (act_with_group 0 aset)));
  out2 "i11.failed"
    (string_of_bool (P.State.group_failed (List.nth !(w.groups) 0)));
  world_show "i11.after" w;
  show_agent "i11.agent" w;
  let u = upd1 (u_set "v" (j "1")) in
  let os2 = add_op_set w (ops1 (op_agent_update "x" u)) in
  let aset2 = add_action_set w (acts1 (act_transform 0 os2)) in
  show_raised "i11.failedregister"
    (run_acts w (acts1 (act_with_group 0 aset2)));
  world_show "i11.after2" w;
  show_raised "i11.disposefailed" (run_acts w (acts1 (act_dispose 1)));
  world_show "i11.after3" w

let sec_i12 () =
  let w = world_new (j "{}") in
  ignore (run_acts w (acts1 (act_create_group 1 "")));
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "a1" u)) in
  let os2 = add_op_set w (ops1 (op_command_add (j "{\"name\":\"c1\"}"))) in
  let aset = add_action_set w (acts2 (act_transform 0 os1) (act_transform 1 os2)) in
  show_raised "i12.register" (run_acts w (acts1 (act_with_group 0 aset)));
  world_show "i12.after1" w;
  let os3 = add_op_set w (ops1 (op_raise "boom12")) in
  let aset2 = add_action_set w (acts1 (act_transform 2 os3)) in
  show_raised "i12.throw" (run_acts w (acts1 (act_with_group 0 aset2)));
  out2 "i12.failed"
    (string_of_bool (P.State.group_failed (List.nth !(w.groups) 0)));
  world_show "i12.after2" w;
  show_agent "i12.agent" w;
  show_fields_state "i12.command" w 1

let sec_i13 () =
  let w = world_new (j "{}") in
  let os1 = add_op_set w (ops1 (op_raise "boom13")) in
  show_raised "i13.transform" (run_acts w (acts1 (act_transform 0 os1)));
  world_show "i13.after" w;
  show_raised "i13.get" (run_acts w (acts1 (act_get 0)));
  show_agent "i13.agent" w

let sec_i14 () =
  let w = world_new (j "{}") in
  let u = upd1 (u_raise "boom14") in
  let os1 = add_op_set w (ops1 (op_provider_update "p7" u)) in
  show_raised "i14.transform" (run_acts w (acts1 (act_transform 3 os1)));
  world_show "i14.after" w;
  show_provider "i14.provider" w

let sec_i15 () =
  let w = world_new (j "{}") in
  show_raised "i15.reloads"
    (run_acts w (acts4 (act_reload 1) (act_reload 1) (act_reload 3) (act_reload 3)));
  world_show "i15.after" w;
  show_raised "i15.reloads2" (run_acts w (acts2 (act_reload 0) (act_reload 4)));
  world_show "i15.after2" w

let sec_i16 () =
  let w = world_new (j "{}") in
  out2 "i16.rev0" (string_of_int (revision_of w 0));
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "a" u)) in
  ignore (run_acts w (acts1 (act_transform 0 os1)));
  out2 "i16.rev1" (string_of_int (revision_of w 0));
  ignore (run_acts w (acts1 (act_get 0)));
  out2 "i16.rev2" (string_of_int (revision_of w 0));
  ignore (run_acts w (acts1 (act_reload 0)));
  out2 "i16.rev3" (string_of_int (revision_of w 0));
  ignore (run_acts w (acts1 (act_dispose 0)));
  out2 "i16.rev4" (string_of_int (revision_of w 0));
  world_show "i16.after" w

let sec_i17 () =
  let w = world_new (j "{}") in
  let cmd_set = add_op_set w (ops1 (op_command_add (j "{\"name\":\"c1\"}"))) in
  let os1 = add_op_set w (ops2 (op_register_on 1 cmd_set) (op_reload_on 3)) in
  show_raised "i17.transform" (run_acts w (acts1 (act_transform 0 os1)));
  world_show "i17.after" w;
  show_fields_state "i17.command" w 1;
  show_raised "i17.get" (run_acts w (acts1 (act_get 0)));
  world_show "i17.after2" w

let sec_i18 () =
  let w = world_new (j "{}") in
  ignore (run_acts w (acts1 (act_create_group 0 "")));
  let os1 = add_op_set w (ops1 (op_raise "boom18")) in
  let aset = add_action_set w (acts1 (act_transform 0 os1)) in
  show_raised "i18.transform" (run_acts w (acts1 (act_with_group 0 aset)));
  out2 "i18.failed"
    (string_of_bool (P.State.group_failed (List.nth !(w.groups) 0)));
  world_show "i18.after" w;
  show_agent "i18.agent" w

let sec_i19 () =
  let w = world_new (j "{}") in
  ignore (run_acts w (acts1 (act_create_group 1 "reportboom")));
  let os1 = add_op_set w (ops1 (op_raise "boom19")) in
  let aset = add_action_set w (acts1 (act_transform 0 os1)) in
  show_raised "i19.transform" (run_acts w (acts1 (act_with_group 0 aset)));
  out2 "i19.failed"
    (string_of_bool (P.State.group_failed (List.nth !(w.groups) 0)));
  world_show "i19.after" w;
  show_agent "i19.agent" w

let sec_i20 () =
  let w = world_new (j "{}") in
  let snap = j "{\"agent\":{\"agents\":[{\"id\":\"a\"}]}}" in
  let aset = add_action_set w (acts2 (act_snapshot snap) (act_raise "batchboom")) in
  show_raised "i20.batch" (run_acts w (acts1 (act_batch false aset)));
  world_show "i20.after" w;
  show_agent "i20.agent" w

let sec_i21 () =
  let reports = ref [] in
  let anon =
    P.State.create ~name:"anon"
      ~initial:(fun () -> ref P.empty_agents)
      ~editor:P.agent_editor_ref ()
  in
  out2 "i21.idx" "0";
  let u = upd1 (u_set "v" (j "1")) in
  let apply_anon (editor : P.agent_editor) = function
    | AgentUpdate (id, u) -> editor.agent_update id (upd_fn u)
    | RaiseOp m -> failwith m
    | _ -> ()
  in
  show_raised "i21.transform"
    (attempt (fun () ->
         ignore
           (P.State.transform anon (fun editor ->
                List.iter (apply_anon editor) (ops1 (op_agent_update "a" u))))));
  show_raised "i21.get" (attempt (fun () -> ignore (P.State.get anon)));
  show_agent_state "i21.state" !(P.State.get anon);
  out2 "i21.rev" (string_of_int (P.State.revision anon));
  let group =
    P.State.group (fun failure refresh ->
        reports :=
          !reports
          @ [
              failure.P.State.state ^ "|"
              ^ Printexc.to_string failure.P.State.cause;
            ];
        refresh ())
  in
  show_raised "i21.throw"
    (attempt (fun () ->
         P.State.with_group group (fun () ->
             ignore
               (P.State.transform anon (fun editor ->
                    List.iter (apply_anon editor) (ops1 (op_raise "boom21")))))));
  show_strs "i21.reports" !reports;
  show_strs "i21.events" [];
  show_raised "i21.get2" (attempt (fun () -> ignore (P.State.get anon)));
  show_agent_state "i21.state2" !(P.State.get anon)

let sec_i22 () =
  let w =
    world_new
      (j "{\"agent\":{\"agents\":[{\"id\":\"build\"}]},\"provider\":{\"p1\":{\"provider\":{\"id\":\"p1\"},\"models\":{}}},\"model\":{\"models\":{\"p1\":{}}}}")
  in
  let s1 = P.registry_seed_json w.registry in
  show_raised "i22.seed1r" ROK;
  show_json "i22.seed1" s1;
  let w2 = world_new s1 in
  let s2 = P.registry_seed_json w2.registry in
  show_raised "i22.seed2r" ROK;
  show_json "i22.seed2" s2;
  out2 "i22.equal" (string_of_bool (js s1 = js s2))

(* ---------- J: apply_snapshot ---------- *)

let sec_j1 () =
  let w =
    world_new
      (j "{\"agent\":{\"agents\":[{\"id\":\"build\",\"name\":\"Old\"}],\"default\":\"build\"},\"provider\":{\"p1\":{\"provider\":{\"id\":\"p1\"},\"models\":{\"m1\":{\"id\":\"m1\"}}}},\"model\":{\"models\":{\"p1\":{\"m1\":{\"id\":\"m1\"}}}}}")
  in
  world_show "j01.before" w;
  let snap =
    j "{\"agent\":{\"agents\":[{\"id\":\"build\",\"name\":\"New\"},{\"id\":\"plan\"}],\"default\":\"plan\"},\"command\":[{\"name\":\"run\",\"description\":\"d\"}],\"skill\":[{\"id\":\"s1\"}],\"provider\":{\"p2\":{\"provider\":{\"id\":\"p2\"},\"models\":{\"m9\":{\"id\":\"m9\"}}}},\"model\":{\"models\":{\"p1\":{\"m2\":{\"id\":\"m2\"}}},\"defaultModel\":{\"providerID\":\"p1\",\"modelID\":\"m2\"}}}"
  in
  show_raised "j01.apply" (run_acts w (acts1 (act_snapshot snap)));
  world_show "j01.after" w;
  show_raised "j01.dispose" (run_acts w (acts1 (act_dispose_snapshot 0)));
  world_show "j01.after2" w;
  show_raised "j01.dispose2" (run_acts w (acts1 (act_dispose_snapshot 0)));
  world_show "j01.after3" w

let sec_j2 () =
  let w =
    world_new (j "{\"agent\":{\"agents\":[{\"id\":\"build\"}],\"default\":\"build\"}}")
  in
  show_raised "j02.apply"
    (run_acts w (acts1 (act_snapshot (j "{\"agent\":{\"agents\":[{\"id\":\"plan\"}]}}"))));
  show_agent "j02.agent" w;
  show_raised "j02.apply2"
    (run_acts w
       (acts1 (act_snapshot (j "{\"agent\":{\"agents\":[],\"default\":\"plan\"}}"))));
  show_agent "j02.agent2" w;
  world_show "j02.after" w

let sec_j3 () =
  let w = world_new (j "{\"model\":{\"models\":{\"p1\":{}}}}") in
  let snap =
    j "{\"model\":{\"models\":{\"ghost\":{\"m\":{\"id\":\"m\"}},\"p1\":{\"m1\":{\"id\":\"m1\"}}},\"defaultModel\":{\"providerID\":\"ghost\",\"modelID\":\"m\"}}}"
  in
  show_raised "j03.apply" (run_acts w (acts1 (act_snapshot snap)));
  show_model "j03.model" w;
  world_show "j03.after" w

let sec_j4 () =
  let w = world_new (j "{}") in
  let snap =
    j "{\"agent\":{\"agents\":[{\"id\":\"a\"}]},\"command\":[{\"name\":\"run\"}]}"
  in
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops1 (op_agent_update "z" u)) in
  let aset = add_action_set w (acts2 (act_snapshot snap) (act_transform 0 os1)) in
  show_raised "j04.batch" (run_acts w (acts1 (act_batch false aset)));
  world_show "j04.after" w;
  show_agent "j04.agent" w

let sec_j5 () =
  let w = world_new (j "{}") in
  show_raised "j05.empty" (run_acts w (acts1 (act_snapshot (j "{}"))));
  world_show "j05.after" w;
  let snap2 =
    j "{\"skill\":{\"s1\":{\"id\":\"s1\",\"content\":\"x\"}},\"provider\":[{\"provider\":{\"id\":\"p1\"},\"models\":[]}]}"
  in
  show_raised "j05.apply2" (run_acts w (acts1 (act_snapshot snap2)));
  world_show "j05.after2" w;
  show_raised "j05.dispose" (run_acts w (acts1 (act_dispose_snapshot 1)));
  world_show "j05.after3" w

(* ---------- L: version restart ---------- *)

let sec_l1 () =
  let w = world_new (j "{}") in
  let u1 = upd1 (u_set "v" (j "1")) in
  let u2 = upd1 (u_set "v" (j "2")) in
  let os2 = add_op_set w (ops1 (op_agent_update "b" u2)) in
  show_raised "l01.t1" (run_acts w (acts1 (act_transform 0 os2)));
  world_show "l01.after1" w;
  let os1 = add_op_set w (ops2 (op_agent_update "a" u1) (op_dispose 0)) in
  show_raised "l01.t2" (run_acts w (acts1 (act_transform 0 os1)));
  world_show "l01.after2" w;
  show_agent "l01.agent" w;
  show_raised "l01.get" (run_acts w (acts1 (act_get 0)));
  world_show "l01.after3" w

let sec_l2 () =
  let w = world_new (j "{}") in
  let u = upd1 (u_set "v" (j "1")) in
  let os1 = add_op_set w (ops2 (op_agent_update "a" u) (op_reload_on 1)) in
  show_raised "l02.t1" (run_acts w (acts1 (act_transform 0 os1)));
  world_show "l02.after1" w;
  show_raised "l02.get" (run_acts w (acts1 (act_get 0)));
  world_show "l02.after2" w

let () =
  sec_a ();
  sec_a2 ();
  sec_a3 ();
  sec_a4 ();
  sec_b1 ();
  sec_b2 ();
  sec_b3 ();
  sec_b4 ();
  sec_b5 ();
  sec_b6 ();
  sec_b7 ();
  sec_c1 ();
  sec_c2 ();
  sec_d1 ();
  sec_d2 ();
  sec_d3 ();
  sec_e1 ();
  sec_e2 ();
  sec_e3 ();
  sec_e4 ();
  sec_e5 ();
  sec_e6 ();
  sec_f1 ();
  sec_f2 ();
  sec_f3 ();
  sec_f4 ();
  sec_g1 ();
  sec_g2 ();
  sec_g3 ();
  sec_g4 ();
  sec_g5 ();
  sec_g6 ();
  sec_g7 ();
  sec_h1 ();
  sec_h2 ();
  sec_h3 ();
  sec_h4 ();
  sec_h5 ();
  sec_h6 ();
  sec_h7 ();
  sec_h8 ();
  sec_h9 ();
  sec_i1 ();
  sec_i2 ();
  sec_i3 ();
  sec_i4 ();
  sec_i5 ();
  sec_i6 ();
  sec_i7 ();
  sec_i8 ();
  sec_i9 ();
  sec_i9b ();
  sec_i10 ();
  sec_i11 ();
  sec_i12 ();
  sec_i13 ();
  sec_i14 ();
  sec_i15 ();
  sec_i16 ();
  sec_i17 ();
  sec_i18 ();
  sec_i19 ();
  sec_i20 ();
  sec_i21 ();
  sec_i22 ();
  sec_j1 ();
  sec_j2 ();
  sec_j3 ();
  sec_j4 ();
  sec_j5 ();
  sec_l1 ();
  sec_l2 ()
