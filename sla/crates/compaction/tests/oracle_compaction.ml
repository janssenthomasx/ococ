(* Differential oracle for compaction: runs the real
   lib/compaction.ml (oracle_src copy) over the case list
   mirrored in compaction_harness.sla and prints one escaped
   line per observation. Generated message ids and host-clock
   stamps are normalized (NEW / NOW) on both sides. *)

module C = Compaction

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code < 32 || code > 126 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" code)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let opt = function None -> "-" | Some s -> esc s
let opt_int = function None -> "-" | Some n -> string_of_int n
let bool_s b = if b then "1" else "0"
let float_s f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let opt_float = function None -> "-" | Some f -> float_s f

let line key value = print_endline (key ^ "=" ^ value)

let rec show_json = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> "i" ^ string_of_int i
  | Message.Float f -> "f" ^ float_s f
  | Message.String s -> "s:" ^ esc s
  | Message.Array items ->
      "[" ^ String.concat ";" (List.map show_json items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ show_json v) fields)
      ^ "}"

let rec show_json_t = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number raw -> "n:" ^ esc raw
  | Json.String s -> "s:" ^ esc s
  | Json.Array items ->
      "[" ^ String.concat ";" (List.map show_json_t items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ show_json_t v) fields)
      ^ "}"

let show_buffer = function
  | None -> "-"
  | Some (C.Percent p) -> "pct:" ^ float_s p
  | Some (C.Tokens n) -> "tok:" ^ string_of_int n

let show_settings (s : C.settings) =
  String.concat ":"
    [
      bool_s s.auto;
      show_buffer s.buffer;
      string_of_int s.keep;
      bool_s s.background;
    ]

let show_estimate (e : C.estimate) =
  string_of_int e.measured ^ "+" ^ string_of_int e.estimated

let show_model (m : Message.model_ref) =
  esc m.id ^ "/" ^ esc m.providerID ^ "#" ^ opt m.variant

let show_error (e : Message.error) =
  String.concat ":"
    [ esc e.type_; esc e.message; opt_int e.status;
      opt_int e.retryAfterMs ]

let show_tokens (t : Message.tokens) =
  String.concat ":"
    (List.map float_s
       [ t.input; t.output; t.reasoning; t.cache_read; t.cache_write ])

let fixed_time = 1700000000000L

let show_id id =
  let starts prefix =
    String.length id >= String.length prefix
    && String.sub id 0 (String.length prefix) = prefix
  in
  if (starts "msg_" && String.length id = 30) || starts "msg_gen"
  then "NEW"
  else esc id

let show_time t =
  if t = fixed_time then Int64.to_string t else "NOW"

let show_opt_time = function
  | None -> "-"
  | Some t -> Int64.to_string t

let show_fields fields =
  "{"
  ^ String.concat ";"
      (List.map (fun (k, v) -> esc k ^ "=" ^ show_json v) fields)
  ^ "}"

let show_opt_fields = function
  | None -> "-"
  | Some fields -> show_fields fields

let show_base (b : Message.base) =
  show_id b.id ^ "@" ^ show_time b.time_created ^ " meta="
  ^ show_opt_fields b.metadata

let show_tool_content = function
  | Message.ToolText { text } -> "text:" ^ esc text
  | Message.ToolFile { uri; mime; name } ->
      "file:" ^ esc uri ^ ":" ^ esc mime ^ ":" ^ opt name

let show_tool_state = function
  | Message.Streaming { input } -> "streaming:" ^ esc input
  | Message.Running { input; metadata; data } ->
      "running:" ^ show_fields input ^ ":" ^ show_fields metadata
      ^ ":"
      ^ (match data with None -> "-" | Some j -> show_json j)
  | Message.Completed { input; content; metadata } ->
      "completed:" ^ show_fields input ^ ":["
      ^ String.concat "|" (List.map show_tool_content content)
      ^ "]:" ^ show_opt_fields metadata
  | Message.Error { input; error; content; metadata } ->
      "error:" ^ show_fields input ^ ":" ^ show_error error ^ ":"
      ^ (match content with
         | None -> "-"
         | Some items ->
             "[" ^ String.concat "|" (List.map show_tool_content items)
             ^ "]")
      ^ ":" ^ show_opt_fields metadata

let show_content = function
  | Message.Text { text; native } ->
      "text:" ^ esc text ^ ":native=" ^ show_opt_fields native
  | Message.Reasoning { text; native; time_created; time_completed } ->
      "reasoning:" ^ esc text ^ ":native=" ^ show_opt_fields native
      ^ ":tc=" ^ show_opt_time time_created ^ ":td="
      ^ show_opt_time time_completed
  | Message.Compaction_part { provider; id; encrypted; text } ->
      "compaction:" ^ esc provider ^ ":" ^ opt id ^ ":"
      ^ opt encrypted ^ ":" ^ opt text
  | Message.Tool tool ->
      "tool:" ^ esc tool.id ^ ":" ^ esc tool.name ^ ":exec="
      ^ (match tool.executed with
         | None -> "-"
         | Some b -> bool_s b)
      ^ ":native=" ^ show_opt_fields tool.native ^ ":"
      ^ show_tool_state tool.state ^ ":tc="
      ^ show_time tool.time_created ^ ":ran="
      ^ show_opt_time tool.time_ran ^ ":done="
      ^ show_opt_time tool.time_completed

let show_comp_status = function
  | Message.Compaction_running { summary } ->
      "running:" ^ esc summary
  | Message.Compaction_completed c ->
      "completed:model="
      ^ (match c.model with None -> "-" | Some m -> show_model m)
      ^ ":cred=" ^ opt c.credentialID ^ ":native="
      ^ (match c.native_messages with
         | None -> "-"
         | Some items ->
             "[" ^ String.concat ";" (List.map show_json items) ^ "]")
      ^ ":extra=" ^ show_fields c.native_extra ^ ":summary="
      ^ esc c.summary ^ ":cost=" ^ opt_float c.cost ^ ":tokens="
      ^ (match c.tokens with
         | None -> "-"
         | Some t -> show_tokens t)
  | Message.Compaction_failed f ->
      "failed:" ^ show_error f.error ^ ":cost=" ^ opt_float f.cost
      ^ ":tokens="
      ^ (match f.tokens with
         | None -> "-"
         | Some t -> show_tokens t)

let show_message = function
  | Message.User u ->
      "user:" ^ show_base u.base ^ ":text=" ^ esc u.text
      ^ ":files="
      ^ (match u.files with
         | None -> "-"
         | Some items ->
             "[" ^ String.concat ";" (List.map show_json items) ^ "]")
      ^ ":agents="
      ^ (match u.agents with
         | None -> "-"
         | Some items ->
             "[" ^ String.concat ";" (List.map show_json items) ^ "]")
      ^ ":skills="
      ^ (match u.skills with
         | None -> "-"
         | Some items ->
             "[" ^ String.concat ";" (List.map show_json items) ^ "]")
  | Message.Assistant a ->
      "assistant:" ^ show_base a.base ^ ":agent=" ^ esc a.agent
      ^ ":model=" ^ show_model a.model ^ ":cred=" ^ opt a.credentialID
      ^ ":content=["
      ^ String.concat "|" (List.map show_content a.content)
      ^ "]:snapshot="
      ^ (match a.snapshot with
         | None -> "-"
         | Some s ->
             opt s.start ^ ":" ^ opt s.end_ ^ ":"
             ^ (match s.files with
                | None -> "-"
                | Some files ->
                    "[" ^ String.concat ";" (List.map esc files) ^ "]"))
      ^ ":finish=" ^ opt a.finish ^ ":raw=" ^ opt a.rawFinish
      ^ ":native=" ^ show_opt_fields a.native ^ ":cost="
      ^ opt_float a.cost ^ ":tokens="
      ^ (match a.tokens with
         | None -> "-"
         | Some t -> show_tokens t)
      ^ ":error="
      ^ (match a.error with None -> "-" | Some e -> show_error e)
      ^ ":retry="
      ^ (match a.retry with
         | None -> "-"
         | Some r ->
             string_of_int r.attempt ^ "@" ^ Int64.to_string r.at
             ^ ":" ^ show_error r.error)
      ^ ":tft=" ^ show_opt_time a.time_first_token ^ ":ts="
      ^ show_opt_time a.time_streamed ^ ":tc="
      ^ show_opt_time a.time_completed
  | Message.System s ->
      "system:" ^ show_base s.base ^ ":text=" ^ esc s.text
      ^ ":desc=" ^ opt s.description
  | Message.Synthetic s ->
      "synthetic:" ^ show_base s.base ^ ":text=" ^ esc s.text
      ^ ":desc=" ^ opt s.description
  | Message.AgentSelected s ->
      "agent-selected:" ^ show_base s.base ^ ":agent=" ^ esc s.agent
      ^ ":prev=" ^ opt s.previous
  | Message.ModelSelected s ->
      "model-selected:" ^ show_base s.base ^ ":model="
      ^ show_model s.model ^ ":prev="
      ^ (match s.previous with
         | None -> "-"
         | Some m -> show_model m)
  | Message.Idle s ->
      "idle:" ^ show_base s.base ^ ":outcome=" ^ esc s.outcome
      ^ ":error="
      ^ (match s.error with None -> "-" | Some e -> show_error e)
  | Message.Compaction c ->
      "compaction:" ^ show_base c.base ^ ":reason=" ^ esc c.reason
      ^ ":" ^ show_comp_status c.status
  | Message.LocationSwitched s ->
      "location:" ^ show_base s.base ^ ":dir="
      ^ esc s.location.directory ^ ":ws="
      ^ opt s.location.workspaceID ^ ":project=" ^ opt s.projectID
      ^ ":subpath=" ^ opt s.subpath ^ ":prev="
      ^ (match s.previous with
         | None -> "-"
         | Some (loc, project, subpath) ->
             esc loc.directory ^ ":" ^ opt loc.workspaceID ^ ":"
             ^ opt project ^ ":" ^ opt subpath)
  | Message.Skill s ->
      "skill:" ^ show_base s.base ^ ":skill=" ^ esc s.skill
      ^ ":name=" ^ esc s.name ^ ":text=" ^ esc s.text
  | Message.Shell s ->
      "shell:" ^ show_base s.base ^ ":id=" ^ esc s.shellID
      ^ ":cmd=" ^ esc s.command ^ ":status=" ^ esc s.status
      ^ ":exit=" ^ opt_float s.exit ^ ":output="
      ^ (match s.output with
         | None -> "-"
         | Some o ->
             esc o.output ^ ":" ^ string_of_int o.cursor ^ ":"
             ^ string_of_int o.size ^ ":" ^ bool_s o.truncated)
      ^ ":tc=" ^ show_opt_time s.time_completed

let show_entry = function
  | C.Message message -> "msg(" ^ show_message message ^ ")"
  | C.Compaction message ->
      "comp("
      ^ show_message
          (Message.Compaction
             {
               base = message.base;
               reason = C.reason_to_string message.reason;
               status =
                 (match message.status with
                  | C.Running { summary } ->
                      Message.Compaction_running { summary }
                  | C.Completed c ->
                      Message.Compaction_completed
                        {
                          model = c.model;
                          credentialID = c.credentialID;
                          native_messages = c.native_messages;
                          native_extra = [];
                          summary = c.summary;
                          cost = c.cost;
                          tokens = c.tokens;
                        }
                  | C.Failed f ->
                      Message.Compaction_failed
                        { error = f.error; cost = f.cost; tokens = f.tokens });
             })
      ^ ")"

let show_entries entries =
  string_of_int (List.length entries)
  ^ ":["
  ^ String.concat "\n" (List.map show_entry entries)
  ^ "]"

let show_history history =
  string_of_int (List.length history)
  ^ ":["
  ^ String.concat "\n" (List.map show_message history)
  ^ "]"

(* ---------- builders (mirrored in the SLA harness) ---------- *)

let base id : Message.base =
  { id; metadata = None; time_created = fixed_time }

let base_meta id metadata : Message.base =
  { id; metadata = Some metadata; time_created = fixed_time }

let model id provider variant : Message.model_ref =
  { id; providerID = provider; variant }

let tokens input output reasoning cache_read cache_write :
    Message.tokens =
  { input; output; reasoning; cache_read; cache_write }

let error type_ message : Message.error =
  { type_; message; status = None; retryAfterMs = None }

let user id text : Message.t =
  Message.User
    { base = base id; text; files = None; agents = None; skills = None }

let assistant id agent model_ref content : Message.t =
  Message.Assistant
    {
      base = base id;
      agent;
      model = model_ref;
      credentialID = None;
      content;
      snapshot = None;
      finish = None;
      rawFinish = None;
      native = None;
      cost = None;
      tokens = None;
      error = None;
      retry = None;
      time_first_token = None;
      time_streamed = None;
      time_completed = None;
    }

let system id text : Message.t =
  Message.System { base = base id; text; description = None }

let synthetic id text : Message.t =
  Message.Synthetic { base = base id; text; description = None }

let shell id command output : Message.t =
  Message.Shell
    {
      base = base id;
      shellID = "sh1";
      command;
      status = "exited";
      exit = Some 0.;
      output =
        Some
          {
            output;
            cursor = String.length output;
            size = String.length output;
            truncated = false;
          };
      time_completed = Some fixed_time;
    }

let compaction_msg id reason status : Message.t =
  Message.Compaction { base = base id; reason; status }

let completed_status summary : Message.compaction_status =
  Message.Compaction_completed
    {
      model = None;
      credentialID = None;
      native_messages = None;
      native_extra = [];
      summary;
      cost = None;
      tokens = None;
    }

let c_text text : Message.assistant_content =
  Message.Text { text; native = None }

let c_reasoning text : Message.assistant_content =
  Message.Reasoning
    { text; native = None; time_created = None; time_completed = None }

let c_tool id name state : Message.assistant_content =
  Message.Tool
    {
      id;
      name;
      executed = None;
      native = None;
      state;
      time_created = fixed_time;
      time_ran = None;
      time_completed = None;
    }

let st_streaming input : Message.tool_state =
  Message.Streaming { input }

let st_running input : Message.tool_state =
  Message.Running { input; metadata = []; data = None }

let st_completed input content : Message.tool_state =
  Message.Completed { input; content; metadata = None }

let st_error input err : Message.tool_state =
  Message.Error { input; error = err; content = None; metadata = None }

let tc_text text : Message.tool_content = Message.ToolText { text }

let tc_file uri mime name : Message.tool_content =
  Message.ToolFile { uri; mime; name }

let entries_of history = List.map C.entry_of_message history

let with_metadata message metadata =
  let set (b : Message.base) = { b with metadata = Some metadata } in
  match message with
  | Message.User u -> Message.User { u with base = set u.base }
  | Message.Assistant a ->
      Message.Assistant { a with base = set a.base }
  | Message.System s -> Message.System { s with base = set s.base }
  | Message.Synthetic s ->
      Message.Synthetic { s with base = set s.base }
  | Message.AgentSelected s ->
      Message.AgentSelected { s with base = set s.base }
  | Message.ModelSelected s ->
      Message.ModelSelected { s with base = set s.base }
  | Message.Idle s -> Message.Idle { s with base = set s.base }
  | Message.Compaction c ->
      Message.Compaction { c with base = set c.base }
  | Message.LocationSwitched s ->
      Message.LocationSwitched { s with base = set s.base }
  | Message.Skill s -> Message.Skill { s with base = set s.base }
  | Message.Shell s -> Message.Shell { s with base = set s.base }

let with_user_files message files =
  match message with
  | Message.User u -> Message.User { u with files = Some files }
  | other -> other

let with_user_skills message skills =
  match message with
  | Message.User u -> Message.User { u with skills = Some skills }
  | other -> other

let with_assistant_tokens message tokens =
  match message with
  | Message.Assistant a ->
      Message.Assistant { a with tokens = Some tokens }
  | other -> other

let with_assistant_error message err =
  match message with
  | Message.Assistant a ->
      Message.Assistant { a with error = Some err }
  | other -> other

(* ---------- section 1: settings ---------- *)

let section_settings () =
  line "default_settings" (show_settings C.default_settings);
  let percents =
    [
      ""; "%"; "5%"; "15%"; "99%"; "100%"; "0%"; "01%"; "1.5%";
      "12.34%"; "123%"; "1.%"; ".5%"; "5%%"; " 5%"; "5 %";
      "9.999999999999999999%"; "1e1%"; "-5%"; "5.5.5%"; "00.5%";
      "10.0%"; "0.5%"; "99.99%"; "5a%"; "a5%";
    ]
  in
  List.iteri
    (fun i text ->
      line
        ("parse_percent_" ^ string_of_int i)
        (esc text ^ "->"
        ^ (match C.parse_percent text with
           | None -> "-"
           | Some p -> float_s p)))
    percents;
  let buffers =
    [
      Json.String "15%"; Json.String "x"; Json.Number "100";
      Json.Number "0"; Json.Number "-1"; Json.Number "1.5";
      Json.Number "1e3"; Json.Number "9007199254740992";
      Json.Number "9007199254740991"; Json.Bool true; Json.Null;
      Json.Array []; Json.Object []; Json.Number " 12";
      Json.Number "12 "; Json.Number "1_000"; Json.Number "0x10";
      Json.Number "inf"; Json.Number "nan"; Json.Number "+7";
      Json.Number "-0"; Json.Number "1e100"; Json.String "5";
    ]
  in
  List.iteri
    (fun i value ->
      line
        ("buffer_of_json_" ^ string_of_int i)
        (show_json_t value ^ "->" ^ show_buffer (C.buffer_of_json value)))
    buffers;
  List.iteri
    (fun i value ->
      line
        ("non_negative_int_" ^ string_of_int i)
        (show_json_t value ^ "->"
        ^ opt_int (C.non_negative_int value)))
    buffers;
  let settings_cases =
    [
      Json.Null; Json.Bool true; Json.Number "3"; Json.String "x";
      Json.Array []; Json.Object [];
      Json.Object
        [
          ("auto", Json.Bool false);
          ("background", Json.Bool false);
          ("keep", Json.Object [ ("tokens", Json.Number "5000") ]);
          ("buffer", Json.String "20%");
        ];
      Json.Object
        [
          ("preserve_recent_tokens", Json.Number "7000");
          ("reserved", Json.Number "9000");
        ];
      Json.Object
        [
          ("keep", Json.Object [ ("tokens", Json.Number "-1") ]);
          ("preserve_recent_tokens", Json.Number "7000");
          ("buffer", Json.String "bad");
          ("reserved", Json.String "10%");
        ];
      Json.Object
        [
          ("keep", Json.Object [ ("tokens", Json.Number "5000") ]);
          ("preserve_recent_tokens", Json.Number "7000");
          ("buffer", Json.Number "1000");
          ("reserved", Json.Number "9000");
        ];
      Json.Object
        [
          ("keep", Json.Number "5000");
          ("auto", Json.String "yes");
          ("background", Json.Number "1");
          ("prune", Json.Bool true);
          ("tail_turns", Json.Number "3");
        ];
      Json.Object
        [
          ("keep", Json.Object [ ("tokens", Json.String "5000") ]);
          ("keep", Json.Object [ ("tokens", Json.Number "1111") ]);
        ];
      Json.Object
        [
          ("auto", Json.Bool false); ("auto", Json.Bool true);
          ("buffer", Json.Number "0");
        ];
      Json.Object
        [ ("keep", Json.Object []); ("buffer", Json.Null) ];
    ]
  in
  List.iteri
    (fun i value ->
      line
        ("settings_of_json_" ^ string_of_int i)
        (show_settings (C.settings_of_json value)))
    settings_cases;
  let configs =
    [
      { Config.extra = [] };
      {
        Config.extra =
          [
            ( "compaction",
              Json.Object [ ("auto", Json.Bool false) ] );
          ];
      };
      { Config.extra = [ ("compaction", Json.Number "3") ] };
      {
        Config.extra =
          [
            ("other", Json.Bool true);
            ( "compaction",
              Json.Object
                [ ("keep", Json.Object [ ("tokens", Json.Number "42") ]) ]
            );
            ("compaction", Json.Object [ ("auto", Json.Bool false) ]);
          ];
      };
    ]
  in
  List.iteri
    (fun i config ->
      line
        ("settings_of_config_" ^ string_of_int i)
        (show_settings (C.settings_of_config config)))
    configs

(* ---------- section 2: constants / estimate / limit ---------- *)

let section_estimate () =
  line "shrink_steps"
    (String.concat ";" (List.map float_s C.shrink_steps));
  line "constants"
    (String.concat ":"
       [
         string_of_int C.reserve_min; float_s C.reserve_share;
         string_of_int C.unknown_window;
         string_of_int C.summary_output_floor;
         string_of_int C.transcript_clip;
         string_of_int C.image_token_estimate;
         string_of_int C.pdf_token_estimate;
         string_of_int C.video_base64_per_token;
         string_of_int C.audio_base64_per_token;
         string_of_int C.precompute_lead;
         string_of_int C.cache_lifetime_ms;
         string_of_int C.cache_margin_ms;
         float_s C.precomputed_tail_share;
         string_of_int C.precompute_max_failures;
         string_of_int C.tool_output_max_chars;
         string_of_int C.outputs_clipped;
         string_of_int C.outputs_removed; string_of_int C.user_only;
         string_of_int C.omitted_level;
         String.concat "," (List.map string_of_int C.transcript_levels);
         string_of_int C.output_token_fallback;
         string_of_int C.output_token_max;
         string_of_int C.output_token_min; float_s C.estimate_error;
       ]);
  let texts =
    [
      ""; "a"; "ab"; "abc"; "abcd"; "abcdef"; "abcdefghij";
      "\xc3\xa9"; "\xe2\x82\xac"; "\xf0\x9f\x98\x80"; "\xff";
      "\xc3"; "a\xf0\x9f\x98\x80b"; "\xf0\x9f"; "\xe2\x82";
      String.make 100 'x';
    ]
  in
  List.iteri
    (fun i text ->
      line
        ("utf16_" ^ string_of_int i)
        (string_of_int (C.utf16_length text) ^ ":"
        ^ string_of_int (C.estimate_text text)))
    texts;
  let media =
    [
      ("image/png", 0); ("IMAGE/PNG", 100); ("image", 100);
      ("application/pdf", 5); ("Application/PDF", 5);
      ("video/mp4", 0); ("video/mp4", 1); ("video/mp4", 499);
      ("video/mp4", 500); ("video/mp4", 501);
      ("video/mp4", 100000); ("audio/mpeg", 0);
      ("audio/mpeg", 649); ("audio/mpeg", 650);
      ("audio/mpeg", 651); ("audio/mpeg", 100000);
      ("text/plain", 1000); ("", 1000); ("video/", -100);
      ("audio/", -100);
    ]
  in
  List.iteri
    (fun i (mime, length) ->
      line
        ("estimate_media_" ^ string_of_int i)
        (string_of_int (C.estimate_media ~mime ~base64_length:length)))
    media;
  let limits =
    [
      { C.context = 0; input = 0; output = 0 };
      { C.context = 200000; input = 0; output = 0 };
      { C.context = 0; input = 100000; output = 0 };
      { C.context = 200000; input = 100000; output = 0 };
      { C.context = 100000; input = 200000; output = 0 };
      { C.context = 1000; input = 0; output = 0 };
      { C.context = 32000; input = 0; output = 0 };
      { C.context = 31999; input = 0; output = 0 };
      { C.context = -5; input = -10; output = 0 };
      { C.context = 200000; input = 200000; output = 8192 };
    ]
  in
  let buffers =
    [
      None; Some (C.Percent 10.); Some (C.Percent 100.);
      Some (C.Percent 150.); Some (C.Tokens 1000);
      Some (C.Tokens 200000); Some (C.Tokens 199999);
      Some (C.Tokens 0); Some (C.Percent 0.5);
    ]
  in
  List.iteri
    (fun i limit ->
      line
        ("input_window_" ^ string_of_int i)
        (string_of_int (C.input_window limit));
      List.iteri
        (fun j buffer ->
          line
            ("ceiling_" ^ string_of_int i ^ "_" ^ string_of_int j)
            (float_s (C.calculate_ceiling limit buffer) ^ ":"
            ^ string_of_int (C.cap limit buffer)))
        buffers;
      List.iteri
        (fun j output ->
          line
            ("summary_room_" ^ string_of_int i ^ "_" ^ string_of_int j)
            (string_of_int (C.summary_room ~output limit)))
        [ 16000; 0; 100000; -5; 8000 ];
      line
        ("summary_room_default_" ^ string_of_int i)
        (string_of_int (C.summary_room limit)))
    limits;
  let output_cases =
    [
      ({ C.context = 200000; input = 0; output = 0 }, None, 0.);
      ({ C.context = 200000; input = 0; output = 8192 }, None, 0.);
      ({ C.context = 200000; input = 0; output = 999999 }, None, 0.);
      ( { C.context = 0; input = 0; output = 8192 },
        Some { C.measured = 1000; estimated = 1000 }, 0. );
      ( { C.context = 200000; input = 0; output = 8192 },
        Some { C.measured = 1000; estimated = 1000 }, 0. );
      ( { C.context = 200000; input = 0; output = 8192 },
        Some { C.measured = 195000; estimated = 1000 }, 0. );
      ( { C.context = 200000; input = 0; output = 8192 },
        Some { C.measured = 1000; estimated = 1000 }, 0.5 );
      ( { C.context = 200000; input = 0; output = 8192 },
        Some { C.measured = 1000; estimated = 1000 }, 1. );
      ( { C.context = 200000; input = 0; output = 8192 },
        Some { C.measured = 1000; estimated = 1000 }, -0.5 );
      ( { C.context = 200000; input = 0; output = 8192 },
        Some { C.measured = 0; estimated = 0 }, 2. );
      ( { C.context = 10000; input = 0; output = 0 },
        Some { C.measured = 9000; estimated = 500 }, 0. );
    ]
  in
  List.iteri
    (fun i (limit, input, headroom) ->
      line
        ("output_limit_" ^ string_of_int i)
        (string_of_int
           (C.output_limit ?input_tokens:input ~headroom limit));
      line
        ("fit_output_" ^ string_of_int i)
        (string_of_int (C.fit_output ~current:64000 limit input)
        ^ ":"
        ^ string_of_int (C.fit_output ~current:100 limit input)
        ^ ":"
        ^ string_of_int (C.fit_output ~current:64000 limit None)))
    output_cases;
  line "total"
    (string_of_int
       (C.total { C.measured = 100; estimated = 23 }))

(* ---------- section 3: compaction message / json ---------- *)

let section_message () =
  line "reason_strings"
    (C.reason_to_string C.Auto ^ ":" ^ C.reason_to_string C.Manual);
  let running : C.compaction_message =
    {
      base = base "c1";
      reason = C.Auto;
      status = C.Running { summary = "partial" };
    }
  in
  let completed : C.compaction_message =
    {
      base =
        base_meta "c2"
          [
            ("keepID", Message.String "u9");
            ("recent", Message.String "kept text");
            ("other", Message.Int 3);
          ];
      reason = C.Manual;
      status =
        C.Completed
          {
            model = Some (model "m1" "prov" (Some "fast"));
            credentialID = Some "cred1";
            native_messages =
              Some
                [
                  Message.Object
                    [
                      ("role", Message.String "user");
                      ("content", Message.String "hi");
                    ];
                ];
            summary = "the summary";
            cost = Some 1.25;
            tokens = Some (tokens 100. 50. 10. 20. 5.);
          };
    }
  in
  let completed_bare : C.compaction_message =
    {
      base = base "c3";
      reason = C.Auto;
      status =
        C.Completed
          {
            model = None;
            credentialID = None;
            native_messages = None;
            summary = "";
            cost = None;
            tokens = None;
          };
    }
  in
  let failed : C.compaction_message =
    {
      base = base "c4";
      reason = C.Manual;
      status =
        C.Failed
          {
            error =
              {
                type_ = "compaction.failed";
                message = "boom";
                status = Some 500;
                retryAfterMs = Some 250;
              };
            cost = Some 0.5;
            tokens = Some (tokens 1. 2. 3. 4. 5.);
          };
    }
  in
  List.iteri
    (fun i message ->
      line
        ("status_string_" ^ string_of_int i)
        (C.status_to_string message.C.status);
      line
        ("compaction_to_json_" ^ string_of_int i)
        (show_json (C.compaction_to_json message));
      line
        ("keep_id_" ^ string_of_int i)
        (opt (C.keep_id message) ^ ":" ^ esc (C.kept_text message)
        ^ ":"
        ^ opt (C.metadata_string "other" message)
        ^ ":"
        ^ opt (C.metadata_string "missing" message)))
    [ running; completed; completed_bare; failed ];
  line "tokens_to_json"
    (show_json (C.tokens_to_json (tokens 1.5 0. 100000. 0.25 3.)));
  line "error_to_json_bare"
    (show_json (C.error_to_json (error "t" "m")));
  line "error_to_json_full"
    (show_json
       (C.error_to_json
          {
            type_ = "t";
            message = "m";
            status = Some 429;
            retryAfterMs = None;
          }));
  line "model_ref_to_json"
    (show_json (C.model_ref_to_json (model "m" "p" None))
    ^ "|"
    ^ show_json (C.model_ref_to_json (model "m" "p" (Some "v"))));
  let entry_cases =
    [
      [];
      [ C.Compaction completed ];
      [ C.Compaction running; C.Compaction completed ];
      [ C.Message (user "u1" "hi"); C.Compaction completed ];
      [ C.Compaction failed ];
      [ C.Compaction completed_bare ];
    ]
  in
  List.iteri
    (fun i entries ->
      line
        ("previous_" ^ string_of_int i)
        ((match C.previous_compaction entries with
          | None -> "-"
          | Some m -> esc m.base.id)
        ^ ":" ^ opt (C.previous_summary entries));
      List.iteri
        (fun j entry ->
          line
            ("entry_flags_" ^ string_of_int i ^ "_" ^ string_of_int j)
            (esc (C.entry_id entry) ^ ":"
            ^ bool_s (C.is_completed_compaction entry)
            ^ ":"
            ^ bool_s (C.is_native_compaction entry)))
        entries)
    entry_cases

(* ---------- section 4: recent text / jobs / checkpoint ---------- *)

let section_recent () =
  let texts =
    [
      ""; "abc"; "\xc3\xa9\xe2\x82\xac\xf0\x9f\x98\x80x"; "\xff\xfe";
      "a\xc3"; String.make 10 'y';
    ]
  in
  List.iteri
    (fun i text ->
      List.iteri
        (fun j count ->
          line
            ("utf8_prefix_bytes_" ^ string_of_int i ^ "_"
            ^ string_of_int j)
            (string_of_int (C.utf8_prefix_bytes text count)))
        [ 0; 1; 2; 5; 100 ];
      line
        ("codepoint_count_" ^ string_of_int i)
        (string_of_int (C.codepoint_count text)))
    texts;
  line "truncate_tool_output_exact"
    (esc (C.truncate_tool_output (String.make 1250 'a')));
  line "truncate_tool_output_over"
    (esc (C.truncate_tool_output (String.make 1251 'a')));
  line "truncate_tool_output_unicode"
    (esc
       (C.truncate_tool_output
          (String.concat "" (List.init 1251 (fun _ -> "\xc3\xa9")))));
  line "truncate_tool_output_short"
    (esc (C.truncate_tool_output "short"));
  line "serialize_tool_content"
    (esc
       (C.serialize_tool_content
          [
            tc_text "one";
            tc_file "uri1" "image/png" (Some "pic.png");
            tc_file "uri2" "text/plain" None;
            tc_text "";
          ])
    ^ "|"
    ^ esc (C.serialize_tool_content []));
  let skill_json name text =
    Message.Object
      [ ("name", Message.String name); ("text", Message.String text) ]
  in
  let file_json fields = Message.Object fields in
  let messages =
    [
      user "u1" "hello";
      with_user_skills (user "u2" "with skills")
        [
          skill_json "s1" "skill text";
          Message.Object [ ("name", Message.String "s2") ];
          Message.String "junk";
          skill_json "s3" "more";
        ];
      with_user_files (user "u3" "with files")
        [
          file_json
            [
              ("mime", Message.String "image/png");
              ("name", Message.String "a.png");
            ];
          file_json
            [
              ("mime", Message.String "text/plain");
              ( "source",
                Message.Object
                  [
                    ("type", Message.String "uri");
                    ("uri", Message.String "file:///tmp/x");
                  ] );
            ];
          file_json
            [
              ( "source",
                Message.Object
                  [ ("type", Message.String "inline") ] );
            ];
          file_json [];
          Message.String "junk";
        ];
      assistant "a1" "build" (model "m" "p" None)
        [
          c_text "answer";
          c_reasoning "thinking";
          Message.Compaction_part
            {
              provider = "prov";
              id = Some "cp1";
              encrypted = Some "enc";
              text = Some "sum";
            };
          c_tool "t1" "read"
            (st_completed
               [ ("path", Message.String "/tmp/x") ]
               [ tc_text "file body" ]);
          c_tool "t2" "bash" (st_streaming "{\"cmd\":");
          c_tool "t3" "bash"
            (st_running [ ("cmd", Message.String "ls") ]);
          c_tool "t4" "bash"
            (st_error [ ("cmd", Message.String "rm") ]
               (error "tool.error" "denied"));
        ];
      synthetic "s1" "synthetic note";
      system "sys1" "system prompt";
      Message.LocationSwitched
        {
          base = base "l1";
          location = { directory = "/work"; workspaceID = None };
          projectID = None;
          subpath = None;
          previous = None;
        };
      Message.Skill
        {
          base = base "sk1";
          skill = "sk";
          name = "My Skill";
          text = "skill body";
        };
      shell "sh1" "ls -la" "output here";
      with_metadata (shell "sh2" "sleep 1" "done")
        [ ("background", Message.Bool true) ];
      shell "sh3" "cat big" (String.make 2000 'z');
      Message.AgentSelected
        { base = base "ag1"; agent = "plan"; previous = None };
      Message.ModelSelected
        {
          base = base "ms1";
          model = model "m" "p" None;
          previous = None;
        };
      Message.Idle { base = base "i1"; outcome = "done"; error = None };
      compaction_msg "c1" "auto" (completed_status "summary");
    ]
  in
  List.iteri
    (fun i message ->
      line
        ("message_to_text_" ^ string_of_int i)
        (esc (C.message_to_text (C.entry_of_message message))))
    messages;
  let cleans =
    [
      ""; "  hello   world  "; "a\tb\nc\rd"; "   "; "one";
      "\n\nlead and trail\n\n";
    ]
  in
  List.iteri
    (fun i text ->
      line ("clean_text_" ^ string_of_int i) (esc (C.clean_text text)))
    cleans;
  let truncates =
    [
      ("hello world", 20); ("hello world", 5); ("hello", 5);
      ("hello", 1); ("hello", 0); ("hello", -1);
      ("\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9", 3);
      ("\xff\xfe\xfdabc", 4); ("", 3);
    ]
  in
  List.iteri
    (fun i (text, max) ->
      line
        ("truncate_text_" ^ string_of_int i)
        (esc (C.truncate_text text max)))
    truncates;
  let subagents_meta =
    [
      ( "subagents",
        Message.Array
          [
            Message.Object
              [
                ("id", Message.String "ses_1");
                ("status", Message.String "running");
                ("agent", Message.String "explore");
                ("title", Message.String "Find things");
              ];
            Message.Object
              [
                ("id", Message.String "ses_2");
                ("status", Message.String "idle");
              ];
            Message.Object
              [
                ("id", Message.String "ses_3");
                ("status", Message.String "done");
                ("title", Message.String "ignored");
              ];
            Message.Object [ ("status", Message.String "running") ];
            Message.Object
              [
                ("id", Message.String "ses_4");
                ("status", Message.String "running");
                ("title", Message.String "");
              ];
            Message.String "junk";
          ] );
      ( "background",
        Message.Array
          [
            Message.Object
              [
                ("kind", Message.String "codemode");
                ("jobID", Message.String "job1");
              ];
            Message.Object
              [
                ("kind", Message.String "shell");
                ("shellID", Message.String "sh9");
                ("command", Message.String "  make   test\n now ");
              ];
            Message.Object
              [
                ("kind", Message.String "image");
                ("model", Message.String "img-model");
                ("path", Message.String "/tmp/i.png");
              ];
            Message.Object
              [
                ("kind", Message.String "video");
                ("path", Message.String "/tmp/v.mp4");
              ];
            Message.Object
              [
                ("kind", Message.String "subagent");
                ("agent", Message.String "general");
                ("childSessionID", Message.String "ses_9");
                ("description", Message.String " do   the thing ");
              ];
            Message.Object [ ("kind", Message.String "mystery") ];
            Message.Object [];
          ] );
    ]
  in
  let comp_with_lists : C.compaction_message =
    {
      base = base_meta "c9" subagents_meta;
      reason = C.Auto;
      status =
        C.Completed
          {
            model = None;
            credentialID = None;
            native_messages = None;
            summary = "sum";
            cost = None;
            tokens = None;
          };
    }
  in
  let comp_no_lists : C.compaction_message =
    { comp_with_lists with base = base "c10" }
  in
  line "format_subagents" (esc (C.format_subagents comp_with_lists));
  line "format_background" (esc (C.format_background comp_with_lists));
  line "format_subagents_empty"
    (esc (C.format_subagents comp_no_lists));
  line "format_background_empty"
    (esc (C.format_background comp_no_lists));
  line "notes" (esc C.subagents_note ^ "|" ^ esc C.background_note);
  line "checkpoint_lists"
    (String.concat "|"
       (List.map
          (fun (block, note) -> esc block ^ "~" ^ esc note)
          (C.checkpoint_lists comp_with_lists)));
  line "checkpoint_text_none"
    (esc (C.checkpoint_text ~summary:"S" ~kept:"" ()));
  line "checkpoint_text_kept"
    (esc (C.checkpoint_text ~summary:"S" ~kept:"K" ()));
  line "checkpoint_text_one_list"
    (esc
       (C.checkpoint_text
          ~lists:[ ("<subagents>x</subagents>", C.subagents_note) ]
          ~summary:"S" ~kept:"K" ()));
  line "checkpoint_text_two_lists"
    (esc
       (C.checkpoint_text ~lists:(C.checkpoint_lists comp_with_lists)
          ~summary:"S" ~kept:"" ()));
  line "checkpoint_text_empty_block"
    (esc
       (C.checkpoint_text
          ~lists:[ ("", C.subagents_note) ] ~summary:"S" ~kept:"" ()))

(* ---------- section 5: shaped estimate / trigger ---------- *)

let section_shaped () =
  line "prompt_tokens"
    (string_of_int (C.prompt_tokens (tokens 100.9 50. 10. 20.5 5.)));
  let model_ref = model "m1" "prov" (Some "fast") in
  let measured_assistant =
    with_assistant_tokens
      (assistant "a1" "build" model_ref [ c_text "done" ])
      (tokens 1000. 100. 10. 200. 50.)
  in
  let measured_cases =
    [
      measured_assistant;
      with_assistant_tokens
        (assistant "a2" "build" (model "m1" "other" None)
           [ c_text "x" ])
        (tokens 1000. 0. 0. 0. 0.);
      with_assistant_error measured_assistant (error "t" "m");
      assistant "a3" "build" model_ref [ c_text "x" ];
      with_assistant_tokens
        (assistant "a4" "build" model_ref [ c_text "x" ])
        (tokens 0. 100. 0. 0. 0.);
      user "u1" "hi";
    ]
  in
  List.iteri
    (fun i message ->
      line
        ("has_measured_" ^ string_of_int i)
        (bool_s
           (C.has_measured_prompt model_ref
              (C.entry_of_message message))))
    measured_cases;
  let parts =
    [
      Message.Object
        [ ("type", Message.String "text");
          ("text", Message.String "hello world") ];
      Message.Object
        [ ("type", Message.String "reasoning");
          ("text", Message.String "thinking hard") ];
      Message.Object
        [ ("type", Message.String "compaction");
          ("text", Message.String "summary text") ];
      Message.Object [ ("type", Message.String "effort") ];
      Message.Object
        [
          ("type", Message.String "media");
          ( "media",
            Message.Object
              [
                ("mediaType", Message.String "image/png");
                ("data", Message.String "aGVsbG8=");
              ] );
        ];
      Message.Object
        [
          ("type", Message.String "media");
          ( "media",
            Message.Object
              [
                ("mediaType", Message.String "video/mp4");
                ("url", Message.String "https://example.com/v");
              ] );
        ];
      Message.Object
        [ ("type", Message.String "media");
          ("media", Message.String "junk") ];
      Message.Object [ ("type", Message.String "media") ];
      Message.Object
        [
          ("type", Message.String "tool-call");
          ("name", Message.String "read");
          ( "input",
            Message.Object [ ("path", Message.String "/tmp/x") ] );
        ];
      Message.Object
        [ ("type", Message.String "tool-call");
          ("name", Message.String "read") ];
      Message.Object
        [
          ("type", Message.String "tool-result");
          ( "result",
            Message.Object
              [
                ("type", Message.String "content");
                ( "value",
                  Message.Array
                    [
                      Message.Object
                        [
                          ("type", Message.String "text");
                          ("text", Message.String "result body");
                        ];
                      Message.Object
                        [
                          ("type", Message.String "file");
                          ("mime", Message.String "image/png");
                          ("uri", Message.String "data:xyz");
                        ];
                    ] );
              ] );
        ];
      Message.Object
        [
          ("type", Message.String "tool-result");
          ( "result",
            Message.Object
              [ ("value", Message.String "plain result") ] );
        ];
      Message.Object
        [
          ("type", Message.String "tool-result");
          ( "result",
            Message.Object
              [
                ( "value",
                  Message.Object [ ("ok", Message.Bool true) ] );
              ] );
        ];
      Message.Object
        [ ("type", Message.String "tool-result");
          ("result", Message.Object []) ];
      Message.Object [ ("type", Message.String "mystery") ];
      Message.String "junk";
      Message.Object [];
    ]
  in
  List.iteri
    (fun i part ->
      line
        ("estimate_part_" ^ string_of_int i)
        (string_of_int (C.estimate_part_json part)))
    parts;
  let native_messages =
    [
      Message.Object
        [
          ("role", Message.String "user");
          ( "content",
            Message.Array
              [
                Message.Object
                  [ ("type", Message.String "text");
                    ("text", Message.String "hello") ];
              ] );
        ];
      Message.Object
        [ ("role", Message.String "user");
          ("content", Message.String "plain") ];
      Message.Object [ ("role", Message.String "user") ];
      Message.String "junk";
    ]
  in
  List.iteri
    (fun i message ->
      line
        ("estimate_message_json_" ^ string_of_int i)
        (string_of_int (C.estimate_message_json message)))
    native_messages;
  List.iteri
    (fun i mime ->
      line
        ("is_media_mime_" ^ string_of_int i)
        (bool_s (C.is_media_mime mime)))
    [
      "image/png"; "image/jpeg"; "image/gif"; "image/webp";
      "application/pdf"; "audio/mpeg"; "video/mp4"; "image/bmp";
      "text/plain"; "IMAGE/PNG"; "";
    ];
  let attachments =
    [
      Message.Object
        [
          ("mime", Message.String "text/plain");
          ("name", Message.String "notes.txt");
          ("description", Message.String "the notes");
          ("data", Message.String "aGVsbG8gd29ybGQ=");
        ];
      Message.Object
        [
          ("mime", Message.String "application/x-directory");
          ( "source",
            Message.Object
              [ ("uri", Message.String "file:///tmp/dir") ] );
          ("data", Message.String "");
        ];
      Message.Object
        [
          ("mime", Message.String "image/png");
          ("data", Message.String "aGVsbG8=");
        ];
      Message.Object
        [
          ("mime", Message.String "application/zip");
          ("data", Message.String "aGVsbG8=");
        ];
      Message.Object [];
      Message.String "junk";
    ]
  in
  List.iteri
    (fun i file ->
      line
        ("estimate_attachment_" ^ string_of_int i)
        (string_of_int (C.estimate_attachment file)))
    attachments;
  line "estimate_tool_content"
    (string_of_int (C.estimate_tool_content [ tc_text "hello" ])
    ^ ":"
    ^ string_of_int
        (C.estimate_tool_content
           [ tc_text "hello"; tc_file "uri" "image/png" None ])
    ^ ":"
    ^ string_of_int (C.estimate_tool_content []));
  let native_compaction =
    compaction_msg "c1" "auto"
      (Message.Compaction_completed
         {
           model = Some model_ref;
           credentialID = None;
           native_messages = Some native_messages;
           native_extra = [];
           summary = "s";
           cost = None;
           tokens = None;
         })
  in
  let summary_compaction =
    with_metadata
      (compaction_msg "c2" "manual" (completed_status "the summary"))
      [ ("recent", Message.String "kept") ]
  in
  let tool_executed =
    Message.Tool
      {
        id = "t9";
        name = "search";
        executed = Some true;
        native = None;
        state =
          st_completed [] [ tc_text "hosted result" ];
        time_created = fixed_time;
        time_ran = None;
        time_completed = None;
      }
  in
  let entry_messages =
    [
      native_compaction;
      summary_compaction;
      compaction_msg "c3" "auto"
        (Message.Compaction_running { summary = "p" });
      compaction_msg "c4" "auto"
        (Message.Compaction_failed
           { error = error "t" "m"; cost = None; tokens = None });
      with_user_files
        (with_user_skills (user "u1" "question")
           [
             Message.Object
               [
                 ("name", Message.String "s");
                 ("text", Message.String "skill body text");
               ];
           ])
        [
          Message.Object
            [
              ("mime", Message.String "text/plain");
              ("name", Message.String "f.txt");
              ("data", Message.String "aGVsbG8=");
            ];
        ];
      assistant "a1" "build" model_ref
        [
          c_text "answer text";
          c_reasoning "reasoning text";
          Message.Compaction_part
            {
              provider = "prov";
              id = None;
              encrypted = Some "enc";
              text = Some "compaction text";
            };
          c_tool "t1" "read"
            (st_completed
               [ ("path", Message.String "/x") ]
               [ tc_text "body" ]);
          c_tool "t2" "bash"
            (Message.Error
               {
                 input = [ ("cmd", Message.String "ls") ];
                 error = error "tool.error" "denied";
                 content = Some [ tc_text "partial" ];
                 metadata = None;
               });
          tool_executed;
          c_tool "t3" "bash" (st_streaming "partial input");
        ];
      system "sys1" "system text";
      synthetic "s1" "synthetic text";
      Message.Skill
        {
          base = base "sk1";
          skill = "sk";
          name = "Skill";
          text = "skill text";
        };
      Message.LocationSwitched
        {
          base = base "l1";
          location = { directory = "/work"; workspaceID = None };
          projectID = None;
          subpath = None;
          previous = None;
        };
      shell "sh1" "ls" "output";
      with_metadata (shell "sh2" "sleep" "done")
        [ ("background", Message.Bool true) ];
      Message.AgentSelected
        { base = base "ag1"; agent = "plan"; previous = None };
      Message.Idle { base = base "i1"; outcome = "done"; error = None };
    ]
  in
  List.iteri
    (fun i message ->
      let entry = C.entry_of_message message in
      line
        ("estimate_entry_" ^ string_of_int i)
        (string_of_int (C.estimate_entry entry)
        ^ ":"
        ^ string_of_int (C.estimate_entry ~anchor:true entry)))
    entry_messages;
  let history_entries =
    entries_of
      [
        user "u1" "first question";
        measured_assistant;
        user "u2" "second question";
        assistant "a9" "build" model_ref [ c_text "second answer" ];
      ]
  in
  line "estimate_request"
    (string_of_int
       (C.estimate_request ~system:[ "system prompt" ]
          ~tools:[ "tool def" ] history_entries));
  line "estimate_prompt_anchor"
    (show_estimate
       (C.estimate_prompt ~system:[ "system prompt" ]
          ~tools:[ "tool def" ] ~model:model_ref history_entries));
  line "estimate_prompt_no_anchor"
    (show_estimate
       (C.estimate_prompt ~system:[ "system prompt" ] ~model:model_ref
          (entries_of [ user "u1" "hi" ])));
  line "measured_prompt"
    ((match
        C.measured_prompt ~model:model_ref history_entries
      with
      | None -> "-"
      | Some e -> show_estimate e)
    ^ "|"
    ^ (match
         C.measured_prompt
           ~model:(model "m1" "prov" (Some "slow"))
           history_entries
       with
       | None -> "-"
       | Some e -> show_estimate e)
    ^ "|"
    ^ (match
         C.measured_prompt
           ~model:(model "m2" "prov" (Some "fast"))
           history_entries
       with
       | None -> "-"
       | Some e -> show_estimate e)
    ^ "|"
    ^ (match
         C.measured_prompt ~model:model_ref
           (entries_of [ user "u1" "hi" ])
       with
       | None -> "-"
       | Some e -> show_estimate e));
  line "estimate_context"
    (string_of_int
       (C.estimate_context ~model:model_ref history_entries));
  let due_cases =
    [
      (history_entries, 1000., { C.measured = 900; estimated = 100 });
      (history_entries, 1000., { C.measured = 900; estimated = 99 });
      ( entries_of
          [ user "u1" "hi"; summary_compaction ],
        10., { C.measured = 100; estimated = 0 } );
      ( entries_of [ native_compaction; user "u1" "hi" ],
        10., { C.measured = 100; estimated = 0 } );
      ( entries_of
          [ native_compaction; measured_assistant ],
        10., { C.measured = 100; estimated = 0 } );
      ([], 0., { C.measured = 0; estimated = 0 });
    ]
  in
  List.iteri
    (fun i (entries, ceiling, estimate) ->
      line
        ("due_" ^ string_of_int i)
        (bool_s (C.due ~model:model_ref ~ceiling ~estimate entries)))
    due_cases;
  List.iteri
    (fun i (ceiling, cycle_start, total) ->
      line
        ("precompute_due_" ^ string_of_int i)
        (bool_s
           (C.precompute_due ~ceiling ~cycle_start
              ~estimate_total:total)))
    [
      (100000., 0, 40000); (100000., 0, 39999);
      (100000., 90000, 94999); (100000., 90000, 95000);
      (1000., 0, 500); (1000., 0, 499);
    ];
  List.iteri
    (fun i budget ->
      line
        ("tail_limit_" ^ string_of_int i)
        (string_of_int (C.tail_limit budget)))
    [ 0; 100; 101; 15000; -100 ];
  List.iteri
    (fun i from_index ->
      line
        ("tail_tokens_" ^ string_of_int i)
        (string_of_int (C.tail_tokens history_entries from_index)))
    [ 0; 2; 4; 10; -1 ];
  let ttls =
    [
      None; Some "5m"; Some "1h"; Some "30s"; Some "500ms";
      Some "2d"; Some "0m"; Some "-5m"; Some "+5m"; Some "1_0m";
      Some "0x10m"; Some "5"; Some "m"; Some "5x"; Some "5mm";
      Some " 5m"; Some "999999999999999999999d"; Some "5M";
      Some "5mms"; Some "0b101s"; Some "0o17s"; Some "1__0s";
      Some "10_s"; Some "_10s";
    ]
  in
  List.iteri
    (fun i ttl ->
      line
        ("cache_lifetime_" ^ string_of_int i)
        (string_of_int (C.cache_lifetime ttl)))
    ttls

(* ---------- section 6: split / recent / retained ---------- *)

let section_split () =
  let automation =
    with_metadata (synthetic "s1" "auto task")
      [ ("source", Message.String "automation") ]
  in
  List.iteri
    (fun i message ->
      line
        ("is_task_input_" ^ string_of_int i)
        (bool_s (C.is_task_input (C.entry_of_message message))))
    [
      user "u1" "hi"; automation; synthetic "s2" "note";
      with_metadata (synthetic "s3" "note")
        [ ("source", Message.String "other") ];
      assistant "a1" "build" (model "m" "p" None) [ c_text "x" ];
    ];
  List.iteri
    (fun i (sizes, budget) ->
      line
        ("oldest_to_drop_" ^ string_of_int i)
        (string_of_int (C.oldest_to_drop sizes budget)))
    [
      ([], 100); ([ 10; 10; 10 ], 100); ([ 10; 10; 10 ], 20);
      ([ 10; 10; 10 ], 19); ([ 0; 0; 5 ], 5); ([ 5 ], 0);
      ([ 5; 5 ], -1); ([ 100; 1; 1 ], 2);
    ];
  let big_text = String.make 400 'x' in
  let conversation =
    [
      user "u1" "first question";
      assistant "a1" "build" (model "m" "p" None)
        [ c_text big_text ];
      user "u2" "second question";
      assistant "a2" "build" (model "m" "p" None)
        [ c_text "short answer" ];
      user "u3" "third question";
    ]
  in
  let show_split = function
    | None -> "-"
    | Some (split : C.split) ->
        opt split.keep_id ^ ":" ^ esc split.kept_text
  in
  List.iteri
    (fun i keep ->
      line
        ("split_conversation_" ^ string_of_int i)
        (show_split
           (C.split_conversation (entries_of conversation) keep)))
    [ 15000; 100; 10; 0; -5; 120 ];
  line "split_empty"
    (show_split (C.split_conversation [] 100));
  line "split_no_text"
    (show_split
       (C.split_conversation
          (entries_of [ system "sys1" "prompt" ]) 100));
  line "split_single"
    (show_split
       (C.split_conversation (entries_of [ user "u1" "only" ]) 100));
  line "split_previous_kept"
    (show_split
       (C.split_conversation
          (entries_of
             [
               with_metadata
                 (compaction_msg "c1" "auto"
                    (completed_status "summary"))
                 [ ("recent", Message.String "old kept") ];
               user "u1" "only question";
             ])
          100));
  line "split_previous_no_kept"
    (show_split
       (C.split_conversation
          (entries_of
             [
               compaction_msg "c1" "auto" (completed_status "summary");
               user "u1" "only question";
             ])
          100));
  let recent_history =
    [
      user "u1" "first";
      assistant "a1" "build" (model "m" "p" None) [ c_text "ans" ];
      with_user_skills (user "u2" "second")
        [
          Message.Object
            [
              ("name", Message.String "s");
              ("text", Message.String "skill");
            ];
        ];
      automation;
      synthetic "s9" "not a task";
      user "u3" big_text;
    ]
  in
  List.iteri
    (fun i keep ->
      line
        ("recent_user_messages_" ^ string_of_int i)
        (show_entries
           (C.recent_user_messages (entries_of recent_history) keep)))
    [ 15000; 10; 0; 110 ];
  let retained_cases =
    [
      user "u1" "hello";
      user "u2" "";
      with_user_files (user "u3" "with files")
        [
          Message.Object
            [
              ("mime", Message.String "text/plain");
              ("name", Message.String "f.txt");
              ("data", Message.String "aGVsbG8=");
            ];
          Message.Object
            [
              ("mime", Message.String "image/png");
              ("name", Message.String "i.png");
              ("data", Message.String "aGVsbG8=");
            ];
          Message.Object
            [
              ("mime", Message.String "application/zip");
              ("data", Message.String "aGVsbG8=");
            ];
          Message.Object
            [
              ("mime", Message.String "audio/mpeg");
              ("data", Message.String "aGVsbG8=");
            ];
        ];
      synthetic "s1" "auto text";
      synthetic "s2" "";
      assistant "a1" "build" (model "m" "p" None) [ c_text "x" ];
    ]
  in
  List.iteri
    (fun i message ->
      line
        ("retained_message_json_" ^ string_of_int i)
        (match
           C.retained_message_json (C.entry_of_message message)
         with
         | None -> "-"
         | Some json -> show_json json))
    retained_cases;
  line "retained_window_json"
    ("["
    ^ String.concat ";"
        (List.map show_json
           (C.retained_window_json (entries_of recent_history) 15000))
    ^ "]")

(* ---------- section 7: summary prompt / errors ---------- *)

let section_prompt () =
  line "summary_template" (esc C.summary_template);
  line "summary_rules" (esc C.summary_rules);
  List.iteri
    (fun i (legacy, jobs, update) ->
      line
        ("build_prompt_" ^ string_of_int i)
        (esc (C.build_prompt ~legacy ~jobs ~update ())))
    [
      (false, false, false); (false, false, true);
      (true, false, true); (false, true, false);
      (false, true, true); (true, true, true);
      (true, false, false); (true, true, false);
    ];
  line "nudge" (esc C.nudge);
  line "legacy_heading" (esc C.legacy_heading);
  List.iteri
    (fun i text ->
      line
        ("is_legacy_summary_" ^ string_of_int i)
        (bool_s (C.is_legacy_summary text)))
    [
      "## Additional Context\nstuff"; "prefix ## Additional Context";
      "## Objective"; ""; "## Additional Contex";
    ];
  List.iteri
    (fun i text ->
      line
        ("summary_filled_" ^ string_of_int i)
        (bool_s (C.summary_filled text)))
    [
      "## Objective\n- x"; "  ## Objective  \n- x";
      "## objective\n- x"; "no headings"; "";
      "text\n### Completed\n- y"; "## Next Move";
      "\t## Requirements\r\n- z";
    ];
  line "nothing_to_compact" (show_error C.nothing_to_compact);
  List.iteri
    (fun i text ->
      line
        ("summary_rejected_" ^ string_of_int i)
        (show_error (C.summary_rejected text)))
    [ ""; "   \n\t"; "some reply" ];
  line "summary_output_limit" (show_error C.summary_output_limit);
  line "interrupted" (show_error C.interrupted);
  line "cannot_reduce" (show_error C.cannot_reduce)

(* ---------- section 8: transcript ---------- *)

let section_transcript () =
  line "clip_short" (esc (C.clip "short"));
  line "clip_exact" (esc (C.clip (String.make 2000 'a')));
  line "clip_over" (esc (C.clip (String.make 2001 'a')));
  line "clip_unicode"
    (esc
       (C.clip
          (String.concat "" (List.init 2500 (fun _ -> "\xc3\xa9")))));
  let big = String.make 3000 'b' in
  let messages =
    [
      user "u1" big;
      synthetic "s1" "synthetic note";
      assistant "a1" "build" (model "m" "p" None)
        [
          c_text "answer";
          c_text "";
          c_reasoning "thinking";
          c_tool "t1" "read"
            (st_completed
               [ ("path", Message.String big) ]
               [ tc_text big ]);
          c_tool "t2" "bash"
            (st_error [] (error "tool.error" big));
          c_tool "t3" "bash" (st_streaming "partial");
          c_tool "t4" "bash" (st_running []);
        ];
      Message.LocationSwitched
        {
          base = base "l1";
          location = { directory = "/work"; workspaceID = None };
          projectID = None;
          subpath = None;
          previous = None;
        };
      Message.Skill
        {
          base = base "sk1";
          skill = "sk";
          name = "Skill";
          text = "body";
        };
      shell "sh1" "cat big" big;
      with_metadata (shell "sh2" "sleep" "done")
        [ ("background", Message.Bool true) ];
      system "sys1" "prompt";
      compaction_msg "c1" "auto" (completed_status "summary");
      Message.Idle { base = base "i1"; outcome = "done"; error = None };
    ]
  in
  List.iteri
    (fun i message ->
      let entry = C.entry_of_message message in
      List.iteri
        (fun level _ ->
          line
            ("flatten_entry_" ^ string_of_int i ^ "_"
            ^ string_of_int level)
            (esc (C.flatten_entry level entry)))
        [ 0; 1; 2; 3; 4; 5 ])
    messages;
  let exchange n =
    [
      user ("u" ^ string_of_int n)
        ("question " ^ string_of_int n ^ " " ^ String.make 200 'q');
      assistant
        ("a" ^ string_of_int n)
        "build" (model "m" "p" None)
        [
          c_tool
            ("t" ^ string_of_int n)
            "read"
            (st_completed [] [ tc_text (String.make 400 'r') ]);
          c_text ("answer " ^ string_of_int n);
        ];
    ]
  in
  let history = exchange 1 @ exchange 2 @ exchange 3 in
  let show_flatten = function
    | None -> "-"
    | Some (text, omitted) ->
        string_of_int omitted ^ ":" ^ esc text
  in
  List.iteri
    (fun i target ->
      line
        ("flatten_and_drop_" ^ string_of_int i)
        (show_flatten
           (C.flatten_and_drop_oldest ~target (entries_of history))))
    [ 100000; 300; 150; 80; 40; 10; 0; -5 ];
  line "flatten_lead_recent"
    (show_flatten
       (C.flatten_and_drop_oldest ~lead:"checkpoint lead text"
          ~recent:"recent kept text" ~target:200
          (entries_of history)));
  line "flatten_recent_omitted"
    (show_flatten
       (C.flatten_and_drop_oldest ~recent:(String.make 400 'k')
          ~target:60 (entries_of history)));
  line "flatten_empty"
    (show_flatten (C.flatten_and_drop_oldest ~target:100 []));
  line "flatten_no_render"
    (show_flatten
       (C.flatten_and_drop_oldest ~target:100
          (entries_of [ system "sys1" "prompt" ])));
  line "flatten_lead_only_recent"
    (show_flatten
       (C.flatten_and_drop_oldest ~recent:"only recent" ~target:100
          []))

(* ---------- section 9: plan ---------- *)

let section_plan () =
  List.iteri
    (fun i (cap, total) ->
      line
        ("overflow_budget_" ^ string_of_int i)
        (string_of_int (C.overflow_budget ~cap ~estimate_total:total)))
    [ (100000, 200000); (100000, 50000); (0, 100); (100, 0) ];
  List.iteri
    (fun i rejections ->
      line
        ("next_shrink_target_" ^ string_of_int i)
        (opt_int (C.next_shrink_target ~rejections ~rejected:100000)))
    [ 0; 1; 2; 3; 4 ];
  let model_ref = model "m1" "prov" None in
  let limit = { C.context = 200000; input = 0; output = 8192 } in
  let history =
    [
      user "u1" "question";
      with_assistant_tokens
        (assistant "a1" "build" model_ref [ c_text "answer" ])
        (tokens 190000. 100. 0. 0. 0.);
      user "u2" "follow up";
    ]
  in
  let legacy_history =
    compaction_msg "c1" "auto"
      (completed_status "## Additional Context\nold")
    :: history
  in
  let show_plan = function
    | C.Skipped -> "skipped"
    | C.Proceed p ->
        "proceed:" ^ string_of_int p.budget ^ ":"
        ^ (match p.split with
           | None -> "-"
           | Some split ->
               opt split.keep_id ^ ":" ^ esc split.kept_text)
        ^ ":" ^ bool_s p.update ^ ":" ^ esc p.prompt
  in
  let settings_auto = C.default_settings in
  let settings_off = { C.default_settings with auto = false } in
  let estimate = { C.measured = 190100; estimated = 100 } in
  let small_estimate = { C.measured = 100; estimated = 10 } in
  List.iteri
    (fun i (settings, reason, est, hist, jobs) ->
      line
        ("plan_" ^ string_of_int i)
        (show_plan
           (C.plan ~jobs ~settings ~limit ~model:model_ref ~reason
              ~estimate:est (entries_of hist))))
    [
      (settings_auto, C.Auto_trigger, estimate, history, false);
      (settings_auto, C.Auto_trigger, small_estimate, history, false);
      (settings_off, C.Auto_trigger, estimate, history, false);
      (settings_off, C.Overflow_trigger, estimate, history, false);
      (settings_off, C.Manual_trigger, small_estimate, history, false);
      (settings_auto, C.Overflow_trigger, estimate, history, false);
      (settings_auto, C.Manual_trigger, estimate, legacy_history, true);
      (settings_auto, C.Manual_trigger, estimate, [], false);
    ]

(* ---------- section 10: history window / dedupe ---------- *)

let section_window () =
  let model_ref = model "m1" "prov" (Some "fast") in
  let kinds_history =
    [
      user "u1" "hi";
      assistant "a1" "build" model_ref [ c_text "answer" ];
      system "sys1" "prompt";
      synthetic "s1" "note";
      Message.AgentSelected
        { base = base "ag1"; agent = "plan"; previous = None };
      Message.ModelSelected
        { base = base "ms1"; model = model_ref; previous = None };
      Message.Idle { base = base "i1"; outcome = "done"; error = None };
      compaction_msg "c1" "manual" (completed_status "summary");
      compaction_msg "c2" "weird"
        (Message.Compaction_running { summary = "p" });
      compaction_msg "c3" "auto"
        (Message.Compaction_failed
           { error = error "t" "m"; cost = None; tokens = None });
      Message.LocationSwitched
        {
          base = base "l1";
          location =
            { directory = "/work"; workspaceID = Some "ws1" };
          projectID = Some "proj";
          subpath = Some "sub";
          previous =
            Some
              ( { directory = "/old"; workspaceID = None },
                Some "oldproj", None );
        };
      Message.Skill
        {
          base = base "sk1";
          skill = "sk";
          name = "Skill";
          text = "body";
        };
      shell "sh1" "ls" "out";
    ]
  in
  line "entries_of_history"
    (show_entries (C.entries_of_history kinds_history));
  let checkpoint keep_id recent =
    let metadata =
      (match keep_id with
       | Some id -> [ ("keepID", Message.String id) ]
       | None -> [])
      @ (match recent with
         | Some text -> [ ("recent", Message.String text) ]
         | None -> [])
    in
    with_metadata
      (compaction_msg "c1" "auto" (completed_status "the summary"))
      metadata
  in
  let window_cases =
    [
      [ user "u1" "hi"; assistant "a1" "build" model_ref [ c_text "a" ] ];
      [
        user "u1" "first";
        assistant "a1" "build" model_ref [ c_text "answer" ];
        checkpoint (Some "u1") None;
        user "u2" "second";
      ];
      [
        user "u1" "first";
        checkpoint (Some "u1") (Some "stored recent");
        user "u2" "second";
      ];
      [
        user "u1" "first";
        checkpoint (Some "missing") None;
        user "u2" "second";
      ];
      [ checkpoint None None; user "u2" "second" ];
      [
        user "u1" "first";
        checkpoint (Some "u1") None;
        user "u2" "second";
        checkpoint (Some "u2") None;
        user "u3" "third";
      ];
      [
        compaction_msg "c0" "auto"
          (Message.Compaction_running { summary = "p" });
        user "u1" "hi";
        compaction_msg "c9" "auto"
          (Message.Compaction_failed
             { error = error "t" "m"; cost = None; tokens = None });
      ];
    ]
  in
  List.iteri
    (fun i history ->
      line
        ("window_entries_" ^ string_of_int i)
        (show_entries (C.window_entries history));
      line
        ("window_history_" ^ string_of_int i)
        (show_history (C.window_history history)))
    window_cases;
  (* native window decode *)
  let native_messages =
    [
      Message.Object
        [
          ("role", Message.String "user");
          ( "content",
            Message.Array
              [
                Message.Object
                  [ ("type", Message.String "text");
                    ("text", Message.String "hello ") ];
                Message.Object
                  [ ("type", Message.String "text");
                    ("text", Message.String "world") ];
                Message.Object
                  [
                    ("type", Message.String "media");
                    ("filename", Message.String "pic.png");
                    ( "media",
                      Message.Object
                        [
                          ("type", Message.String "base64");
                          ("data", Message.String "aGVsbG8=");
                          ("mediaType", Message.String "image/png");
                        ] );
                  ];
                Message.Object
                  [
                    ("type", Message.String "media");
                    ( "media",
                      Message.Object
                        [
                          ("type", Message.String "url");
                          ("url", Message.String "https://x/y.png");
                        ] );
                  ];
                Message.Object
                  [
                    ("type", Message.String "media");
                    ( "media",
                      Message.Object
                        [ ("type", Message.String "ref") ] );
                  ];
              ] );
        ];
      Message.Object
        [
          ("role", Message.String "assistant");
          ( "content",
            Message.Array
              [
                Message.Object
                  [ ("type", Message.String "text");
                    ("text", Message.String "working") ];
                Message.Object
                  [
                    ("type", Message.String "reasoning");
                    ("text", Message.String "thinking");
                    ("encrypted", Message.String "enc123");
                  ];
                Message.Object
                  [
                    ("type", Message.String "compaction");
                    ("provider", Message.String "prov");
                    ("id", Message.String "cp1");
                    ("encrypted", Message.String "enc");
                    ("text", Message.String "sum");
                  ];
                Message.Object
                  [
                    ("type", Message.String "tool-call");
                    ("id", Message.String "call1");
                    ("name", Message.String "read");
                    ("providerExecuted", Message.Bool true);
                    ( "input",
                      Message.Object
                        [ ("path", Message.String "/tmp/x") ] );
                  ];
                Message.Object
                  [
                    ("type", Message.String "tool-result");
                    ("id", Message.String "call1");
                    ("name", Message.String "read");
                    ( "result",
                      Message.Object
                        [
                          ("type", Message.String "content");
                          ( "value",
                            Message.Array
                              [
                                Message.Object
                                  [
                                    ("type", Message.String "text");
                                    ("text", Message.String "body");
                                  ];
                                Message.Object
                                  [
                                    ("type", Message.String "file");
                                    ("uri", Message.String "u1");
                                  ];
                              ] );
                        ] );
                  ];
                Message.Object
                  [
                    ("type", Message.String "tool-call");
                    ("name", Message.String "bash");
                    ("input", Message.String "ls -la");
                  ];
                Message.Object
                  [
                    ("type", Message.String "tool-result");
                    ("id", Message.String "orphan");
                    ("name", Message.String "bash");
                    ( "result",
                      Message.Object
                        [ ("value", Message.String "orphan result") ]
                    );
                  ];
                Message.Object [ ("type", Message.String "mystery") ];
              ] );
        ];
      Message.Object
        [
          ("role", Message.String "tool");
          ( "content",
            Message.Array
              [
                Message.Object
                  [
                    ("type", Message.String "tool-result");
                    ("id", Message.String "call2");
                    ("name", Message.String "grep");
                    ( "result",
                      Message.Object
                        [
                          ( "value",
                            Message.Object
                              [ ("matches", Message.Int 3) ] );
                        ] );
                  ];
              ] );
        ];
      Message.Object
        [
          ("role", Message.String "system");
          ("content", Message.String "native system");
        ];
      Message.Object
        [ ("role", Message.String "user");
          ("content", Message.String "") ];
      Message.Object
        [ ("role", Message.String "mystery");
          ("content", Message.String "ignored") ];
      Message.String "junk";
    ]
  in
  let native_checkpoint =
    with_metadata
      (compaction_msg "cn" "auto"
         (Message.Compaction_completed
            {
              model = Some model_ref;
              credentialID = Some "cred";
              native_messages = Some native_messages;
              native_extra = [ ("keep", Message.Bool true) ];
              summary = "native summary";
              cost = None;
              tokens = None;
            }))
      [
        ( "subagents",
          Message.Array
            [
              Message.Object
                [
                  ("id", Message.String "ses_1");
                  ("status", Message.String "running");
                ];
            ] );
      ]
  in
  line "window_history_native"
    (show_history
       (C.window_history
          [
            user "u0" "before";
            native_checkpoint;
            user "u9" "after";
            compaction_msg "cx" "auto"
              (Message.Compaction_running { summary = "p" });
          ]));
  line "window_entries_native"
    (show_entries
       (C.window_entries
          [ user "u0" "before"; native_checkpoint; user "u9" "after" ]));
  (* dedupe *)
  let dup_history =
    [
      assistant "a1" "build" model_ref
        [
          c_tool "call_0" "read" (st_streaming "partial");
          c_tool "" "bash" (st_completed [] [ tc_text "x" ]);
        ];
      user "u1" "next";
      assistant "a2" "build" model_ref
        [
          c_tool "call_0" "read"
            (st_completed
               [ ("path", Message.String "/x") ]
               [ tc_text "settled" ]);
          c_tool "call_1" "bash"
            (st_completed [] [ tc_text "first" ]);
        ];
      assistant "a3" "build" model_ref
        [
          c_tool "call_0" "read" (st_running []);
          c_tool "call_1" "bash"
            (st_error [] (error "tool.error" "failed"));
          c_tool "call_2" "grep"
            (st_completed [] []);
        ];
      assistant "a4" "build" model_ref
        [
          c_tool "call_2" "grep"
            (st_completed
               [ ("pattern", Message.String "x") ]
               []);
          c_tool "call_3" "edit"
            (st_error [] (error "tool.error" "nope"));
        ];
      assistant "a5" "build" model_ref
        [
          c_tool "call_3" "edit"
            (st_completed
               [ ("path", Message.String "/y") ]
               []);
        ];
    ]
  in
  line "dedupe_tool_calls"
    (show_history (C.dedupe_tool_calls dup_history));
  line "dedupe_empty" (show_history (C.dedupe_tool_calls []))

let () =
  section_settings ();
  section_estimate ();
  section_message ();
  section_recent ();
  section_shaped ();
  section_split ();
  section_prompt ();
  section_transcript ();
  section_plan ();
  section_window ()
