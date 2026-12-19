(* Differential oracle for the live_overlay crate: canonical
   rendering identical to live_overlay_harness.sla, computed by
   the OCaml original (lib/message.ml + lib/live_overlay.ml). *)

open Message

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 && b <> 34 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else if b = 34 then Buffer.add_string buf "\\\""
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let qs s = "\"" ^ esc s ^ "\""
let bs = function true -> "true" | false -> "false"
let is = string_of_int
let us b = Int64.to_string (Int64.of_int b)
let bits f = Int64.to_string (Int64.bits_of_float f)

let opt_s = function Some s -> qs s | None -> "-"
let opt_i = function Some n -> is n | None -> "-"
let opt_b = function Some b -> bs b | None -> "-"
let opt_bits = function Some f -> bits f | None -> "-"

let rec r_json = function
  | Null -> "null"
  | Bool b -> bs b
  | Int n -> is n
  | Float f -> "f" ^ bits f
  | String s -> qs s
  | Array items -> "[" ^ String.concat "," (List.map r_json items) ^ "]"
  | Object fields -> r_fields fields

and r_fields fields =
  "{"
  ^ String.concat ","
      (List.map (fun (k, v) -> qs k ^ ":" ^ r_json v) fields)
  ^ "}"

let r_opt_fields = function Some f -> r_fields f | None -> "-"

let r_opt_jsons = function
  | Some items -> "[" ^ String.concat "," (List.map r_json items) ^ "]"
  | None -> "-"

let r_error (e : error) =
  Printf.sprintf "err(%s,%s,%s,%s)" (qs e.type_) (qs e.message)
    (opt_i e.status) (opt_i e.retryAfterMs)

let r_opt_error = function Some e -> r_error e | None -> "-"

let r_tokens (t : tokens) =
  Printf.sprintf "tok(%s,%s,%s,%s,%s)" (bits t.input) (bits t.output)
    (bits t.reasoning) (bits t.cache_read) (bits t.cache_write)

let r_opt_tokens = function Some t -> r_tokens t | None -> "-"

let r_model (m : model_ref) =
  Printf.sprintf "model(%s,%s,%s)" (qs m.id) (qs m.providerID) (opt_s m.variant)

let r_opt_model = function Some m -> r_model m | None -> "-"

let r_tool_content = function
  | ToolText { text } -> "tt(" ^ qs text ^ ")"
  | ToolFile { uri; mime; name } ->
      Printf.sprintf "tf(%s,%s,%s)" (qs uri) (qs mime) (opt_s name)

let r_tool_contents cs =
  "[" ^ String.concat "," (List.map r_tool_content cs) ^ "]"

let r_tool_state = function
  | Streaming { input } -> "streaming(" ^ qs input ^ ")"
  | Running { input; metadata; data } ->
      Printf.sprintf "running(%s,%s,%s)" (r_fields input) (r_fields metadata)
        (match data with Some j -> r_json j | None -> "-")
  | Completed { input; content; metadata } ->
      Printf.sprintf "completed(%s,%s,%s)" (r_fields input)
        (r_tool_contents content) (r_opt_fields metadata)
  | Error { input; error; content; metadata } ->
      Printf.sprintf "error(%s,%s,%s,%s)" (r_fields input) (r_error error)
        (match content with Some cs -> r_tool_contents cs | None -> "-")
        (r_opt_fields metadata)

let r_content = function
  | Text { text; native } ->
      Printf.sprintf "text(%s,%s)" (qs text) (r_opt_fields native)
  | Reasoning { text; native; time_created; time_completed } ->
      Printf.sprintf "reasoning(%s,%s,%s,%s)" (qs text) (r_opt_fields native)
        (match time_created with Some n -> Int64.to_string n | None -> "-")
        (match time_completed with Some n -> Int64.to_string n | None -> "-")
  | Compaction_part { provider; id; encrypted; text } ->
      Printf.sprintf "cpart(%s,%s,%s,%s)" (qs provider) (opt_s id)
        (opt_s encrypted) (opt_s text)
  | Tool { id; name; executed; native; state; time_created; time_ran; time_completed } ->
      Printf.sprintf "tool(%s,%s,%s,%s,%s,%s,%s,%s)" (qs id) (qs name)
        (opt_b executed) (r_opt_fields native) (r_tool_state state)
        (Int64.to_string time_created)
        (match time_ran with Some n -> Int64.to_string n | None -> "-")
        (match time_completed with Some n -> Int64.to_string n | None -> "-")

let r_base (b : base) =
  Printf.sprintf "base(%s,%s,%s)" (qs b.id) (r_opt_fields b.metadata)
    (Int64.to_string b.time_created)

let r_snapshot = function
  | Some (sn : assistant_snapshot) ->
      Printf.sprintf "snap(%s,%s,%s)" (opt_s sn.start) (opt_s sn.end_)
        (match sn.files with
         | Some fs -> "[" ^ String.concat "," (List.map qs fs) ^ "]"
         | None -> "-")
  | None -> "-"

let r_retry = function
  | Some (r : assistant_retry) ->
      Printf.sprintf "retry(%s,%s,%s)" (is r.attempt) (Int64.to_string r.at)
        (r_error r.error)
  | None -> "-"

let r_message = function
  | Assistant m ->
      Printf.sprintf
        "assistant(%s,%s,%s,%s,[%s],%s,%s,%s,%s,%s,%s,%s,%s,%s,%s,%s)"
        (r_base m.base) (qs m.agent) (r_model m.model) (opt_s m.credentialID)
        (String.concat "," (List.map r_content m.content))
        (r_snapshot m.snapshot) (opt_s m.finish) (opt_s m.rawFinish)
        (r_opt_fields m.native) (opt_bits m.cost) (r_opt_tokens m.tokens)
        (r_opt_error m.error) (r_retry m.retry)
        (match m.time_first_token with Some n -> Int64.to_string n | None -> "-")
        (match m.time_streamed with Some n -> Int64.to_string n | None -> "-")
        (match m.time_completed with Some n -> Int64.to_string n | None -> "-")
  | User u ->
      Printf.sprintf "user(%s,%s,%s,%s,%s)" (r_base u.base) (qs u.text)
        (r_opt_jsons u.files) (r_opt_jsons u.agents) (r_opt_jsons u.skills)
  | System x ->
      Printf.sprintf "system(%s,%s,%s)" (r_base x.base) (qs x.text)
        (opt_s x.description)
  | Synthetic x ->
      Printf.sprintf "synthetic(%s,%s,%s)" (r_base x.base) (qs x.text)
        (opt_s x.description)
  | AgentSelected x ->
      Printf.sprintf "agentselected(%s,%s,%s)" (r_base x.base) (qs x.agent)
        (opt_s x.previous)
  | ModelSelected x ->
      Printf.sprintf "modelselected(%s,%s,%s)" (r_base x.base)
        (r_model x.model) (r_opt_model x.previous)
  | Idle x ->
      Printf.sprintf "idle(%s,%s,%s)" (r_base x.base) (qs x.outcome)
        (r_opt_error x.error)
  | Compaction x ->
      let st =
        match x.status with
        | Compaction_running { summary } -> "crunning(" ^ qs summary ^ ")"
        | Compaction_completed c ->
            Printf.sprintf "ccompleted(%s,%s,%s,%s,%s,%s,%s)"
              (r_opt_model c.model) (opt_s c.credentialID)
              (r_opt_jsons c.native_messages) (r_fields c.native_extra)
              (qs c.summary) (opt_bits c.cost) (r_opt_tokens c.tokens)
        | Compaction_failed f ->
            Printf.sprintf "cfailed(%s,%s,%s)" (r_error f.error)
              (opt_bits f.cost) (r_opt_tokens f.tokens)
      in
      Printf.sprintf "compaction(%s,%s,%s)" (r_base x.base) (qs x.reason) st
  | LocationSwitched x ->
      let loc (l : location_ref) =
        Printf.sprintf "loc(%s,%s)" (qs l.directory) (opt_s l.workspaceID)
      in
      Printf.sprintf "locationswitched(%s,%s,%s,%s,%s)" (r_base x.base)
        (loc x.location) (opt_s x.projectID) (opt_s x.subpath)
        (match x.previous with
         | Some (l, p, s) ->
             Printf.sprintf "prev(%s,%s,%s)" (loc l) (opt_s p) (opt_s s)
         | None -> "-")
  | Skill x ->
      Printf.sprintf "skill(%s,%s,%s,%s)" (r_base x.base) (qs x.skill)
        (qs x.name) (qs x.text)
  | Shell x ->
      Printf.sprintf "shell(%s,%s,%s,%s,%s,%s,%s)" (r_base x.base)
        (qs x.shellID) (qs x.command) (qs x.status) (opt_bits x.exit)
        (match x.output with
         | Some o ->
             Printf.sprintf "out(%s,%s,%s,%s)" (qs o.output) (is o.cursor)
               (is o.size) (bs o.truncated)
         | None -> "-")
        (match x.time_completed with Some n -> Int64.to_string n | None -> "-")

let jf k v = (k, v)
let base1 id : base = { id; metadata = None; time_created = 1000L }
let text_part t = Text { text = t; native = None }

let tool_running id meta =
  Tool
    {
      id;
      name = "bash";
      executed = None;
      native = None;
      state =
        Running
          {
            input = [ jf "cmd" (String "ls"); jf "n" (Int 3) ];
            metadata = meta;
            data = None;
          };
      time_created = 2000L;
      time_ran = Some 2001L;
      time_completed = None;
    }

let tool_completed id =
  Tool
    {
      id;
      name = "read";
      executed = Some true;
      native = None;
      state =
        Completed
          {
            input = [ jf "path" (String "/x"); jf "k" (Bool true) ];
            content =
              [
                ToolText { text = "done" };
                ToolFile { uri = "file:///x"; mime = "text/plain"; name = Some "x.txt" };
              ];
            metadata = Some [ jf "m" (Int 1); jf "z" Null ];
          };
      time_created = 3000L;
      time_ran = Some 3001L;
      time_completed = Some 3002L;
    }

let tool_streaming id =
  Tool
    {
      id;
      name = "edit";
      executed = Some false;
      native = Some [ jf "nv" (String "v"); jf "w" (Float 1.0) ];
      state = Streaming { input = "{\"par" };
      time_created = 4000L;
      time_ran = None;
      time_completed = None;
    }

let assistant1 id content =
  Assistant
    {
      base =
        {
          id;
          metadata = Some [ jf "src" (String "live"); jf "n" (Int 7) ];
          time_created = 1000L;
        };
      agent = "build";
      model = { id = "m1"; providerID = "prov"; variant = Some "high" };
      credentialID = Some "cred1";
      content;
      snapshot =
        Some { start = Some "s0"; end_ = None; files = Some [ "a.txt"; "b.txt" ] };
      finish = Some "stop";
      rawFinish = Some "end_turn";
      native = None;
      cost = Some 1.5;
      tokens =
        Some
          {
            input = 2.0;
            output = 1.0;
            reasoning = 0.0;
            cache_read = 2.0;
            cache_write = 1.0;
          };
      error = None;
      retry =
        Some
          {
            attempt = 2;
            at = 5000L;
            error =
              {
                type_ = "provider.transport";
                message = "boom";
                status = Some 503;
                retryAfterMs = Some 250;
              };
          };
      time_first_token = Some 1100L;
      time_streamed = Some 1200L;
      time_completed = Some 1300L;
    }

let content_a =
  [
    text_part "first";
    tool_running "c1" [ jf "a" (Int 1); jf "b" (Int 2) ];
    text_part "second";
    Reasoning
      {
        text = "think";
        native = None;
        time_created = Some 1500L;
        time_completed = Some 1600L;
      };
    text_part "third";
  ]

let content_b =
  [
    tool_completed "c2";
    tool_streaming "c3";
    tool_running "c1" [ jf "a" (Int 1); jf "b" (Int 2); jf "c" (Int 3) ];
    Compaction_part
      {
        provider = "anthropic";
        id = Some "cp1";
        encrypted = None;
        text = Some "sum";
      };
  ]

let show tag m = Printf.printf "%s=%s\n" tag (r_message m)

let () =
  let module LT = Live_overlay.Live_text in
  let module LTM = Live_overlay.Live_tool_metadata in
  show "lt_before" (LT.overlay (assistant1 "m1" content_a));
  LT.set "m1" "hel";
  LT.append "m1" "lo";
  show "lt_live" (LT.overlay (assistant1 "m1" content_a));
  LT.append "unknown" "zzz";
  show "lt_unknown_append" (LT.overlay (assistant1 "unknown" content_a));
  LT.set "m1" "reset";
  show "lt_reset" (LT.overlay (assistant1 "m1" content_a));
  show "lt_notext" (LT.overlay (assistant1 "m1" content_b));
  show "lt_wrongid" (LT.overlay (assistant1 "m2" content_a));
  LT.clear "m1";
  show "lt_cleared" (LT.overlay (assistant1 "m1" content_a));
  LT.clear "m1";
  show "lt_cleared2" (LT.overlay (assistant1 "m1" content_a));
  LT.set "m1" "";
  show "lt_empty" (LT.overlay (assistant1 "m1" content_a));
  show "lt_emptycontent" (LT.overlay (assistant1 "m1" []));
  Printf.printf "merge1=%s\n"
    (r_fields
       (LTM.merge [ jf "a" (Int 1); jf "b" (Int 2) ]
          [ jf "b" (Int 3); jf "c" (Int 4) ]));
  Printf.printf "merge2=%s\n"
    (r_fields
       (LTM.merge [ jf "a" (Int 1); jf "b" (Int 2) ]
          [ jf "b" (Int 3); jf "b" (Int 9) ]));
  Printf.printf "merge3=%s\n"
    (r_fields
       (LTM.merge [ jf "a" (Int 1); jf "b" (Int 2) ]
          [ jf "c" (Int 4); jf "c" (Int 5) ]));
  Printf.printf "merge4=%s\n"
    (r_fields (LTM.merge [] [ jf "x" (Int 1); jf "y" (Int 2) ]));
  Printf.printf "merge5=%s\n"
    (r_fields (LTM.merge [ jf "x" (Int 1); jf "y" (Int 2) ] []));
  Printf.printf "merge6=%s\n" (r_fields (LTM.merge [] []));
  show "ltm_before" (LTM.overlay (assistant1 "m1" content_b));
  LTM.set "m1" "c1" [ jf "b" (Int 20); jf "d" (Int 40) ];
  show "ltm_live" (LTM.overlay (assistant1 "m1" content_b));
  LTM.set "m1" "c1" [ jf "e" (Int 50); jf "a" (Int 10) ];
  show "ltm_replace" (LTM.overlay (assistant1 "m1" content_b));
  LTM.set "m1" "cX" [ jf "q" (Int 1); jf "r" (Int 2) ];
  show "ltm_othercall" (LTM.overlay (assistant1 "m1" content_b));
  LTM.clear ~call_id:"c1" "m1";
  show "ltm_clearcall" (LTM.overlay (assistant1 "m1" content_b));
  LTM.clear ~call_id:"cX" "m1";
  show "ltm_clearempty" (LTM.overlay (assistant1 "m1" content_b));
  LTM.set "m1" "c1" [ jf "b" (Int 20); jf "d" (Int 40) ];
  LTM.clear "m1";
  show "ltm_clearall" (LTM.overlay (assistant1 "m1" content_b));
  LTM.clear "nope";
  LTM.clear ~call_id:"c1" "nope";
  show "ltm_clearunknown" (LTM.overlay (assistant1 "m1" content_b));
  show "ltm_wrongid" (LTM.overlay (assistant1 "m2" content_b));
  LT.set "u1" "live";
  LTM.set "u1" "c1" [ jf "b" (Int 20); jf "d" (Int 40) ];
  let user =
    User
      {
        base = base1 "u1";
        text = "hello";
        files = Some [ String "f1" ];
        agents = None;
        skills = Some [ Int 5; Bool false ];
      }
  in
  show "pt_user_lt" (LT.overlay user);
  show "pt_user_ltm" (LTM.overlay user);
  show "pt_system"
    (LT.overlay (System { base = base1 "u1"; text = "sys"; description = Some "d" }));
  show "pt_synthetic"
    (LTM.overlay (Synthetic { base = base1 "u1"; text = "syn"; description = None }));
  show "pt_idle"
    (LT.overlay
       (Idle
          {
            base = base1 "u1";
            outcome = "completed";
            error =
              Some
                {
                  type_ = "unknown";
                  message = "x";
                  status = None;
                  retryAfterMs = None;
                };
          }));
  show "pt_shell"
    (LTM.overlay
       (Shell
          {
            base = base1 "u1";
            shellID = "sh1";
            command = "ls -la";
            status = "exited";
            exit = Some 0.0;
            output =
              Some { output = "out"; cursor = 3; size = 10; truncated = true };
            time_completed = Some 9000L;
          }));
  show "pt_compaction"
    (LT.overlay
       (Compaction
          {
            base = base1 "u1";
            reason = "auto";
            status =
              Compaction_completed
                {
                  model =
                    Some { id = "m9"; providerID = "p9"; variant = None };
                  credentialID = None;
                  native_messages = Some [ String "f1" ];
                  native_extra = [ jf "k" (String "v"); jf "n" (Int 1) ];
                  summary = "sum";
                  cost = Some 1.0;
                  tokens = None;
                };
          }));
  show "pt_location"
    (LTM.overlay
       (LocationSwitched
          {
            base = base1 "u1";
            location = { directory = "/tmp/a"; workspaceID = Some "wrk_1" };
            projectID = Some "prj";
            subpath = None;
            previous =
              Some
                ( { directory = "/tmp/b"; workspaceID = None },
                  None,
                  Some "sub" );
          }));
  show "pt_skill"
    (LT.overlay
       (Skill { base = base1 "u1"; skill = "sk"; name = "Skill"; text = "body" }));
  show "pt_agentselected"
    (LTM.overlay
       (AgentSelected
          { base = base1 "u1"; agent = "plan"; previous = Some "build" }));
  show "pt_modelselected"
    (LT.overlay
       (ModelSelected
          {
            base = base1 "u1";
            model = { id = "m2"; providerID = "p2"; variant = None };
            previous =
              Some { id = "m1"; providerID = "p1"; variant = Some "low" };
          }));
  let kind_of = function
    | User _ -> 0
    | Assistant _ -> 1
    | System _ -> 2
    | Synthetic _ -> 3
    | AgentSelected _ -> 4
    | ModelSelected _ -> 5
    | Idle _ -> 6
    | Compaction _ -> 7
    | LocationSwitched _ -> 8
    | Skill _ -> 9
    | Shell _ -> 10
  in
  Printf.printf "pt_handle_lt=%d\n" (kind_of (LT.overlay user));
  Printf.printf "pt_handle_ltm=%d\n" (kind_of (LTM.overlay user))
