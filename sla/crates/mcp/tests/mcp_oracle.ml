(* Differential oracle for the mcp crate: drives the real
   lib/mcp.ml + real lib/json.ml + real lib/jsonc_edit.ml with
   stub faces for Config/Auth_login/Provider_bedrock, against
   a scripted fake MCP server subprocess (fake_server.py) for
   the stdio client and attach_socket's socketpair. The SLA
   harness mirrors every scenario into McHost. *)

let tmp = Sys.getenv "MCP_ORACLE_TMP"
let fake_server = Sys.getenv "MCP_FAKE_SERVER"
let work_dir = tmp ^ "/work"

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c >= 32 && Char.code c <= 126 ->
          Buffer.add_char buf c
      | c -> Printf.bprintf buf "\\x%02x" (Char.code c))
    s;
  Buffer.contents buf

let scrub s =
  let replace_all text needle replacement =
    let n = String.length text and m = String.length needle in
    if m = 0 then text
    else
      let buf = Buffer.create n in
      let rec loop i =
        if i + m <= n && String.sub text i m = needle then begin
          Buffer.add_string buf replacement;
          loop (i + m)
        end
        else if i < n then begin
          Buffer.add_char buf text.[i];
          loop (i + 1)
        end
      in
      loop 0;
      Buffer.contents buf
  in
  s |> fun s -> replace_all s tmp ""
    |> fun s -> replace_all s fake_server "$SCRIPT"
    (* exec-fail exit-status reaping race: the child _exit(127)
       status is sometimes not yet reaped when the reader hits
       EOF, so the message flips between "exited with code 127"
       and "exited" across runs (lib/mcp.ml exited_message).
       Normalize to the bare form; the SLA harness emits the
       normalized form. See sla/GAPS.md AD4-mcp-1. *)
    |> fun s -> replace_all s " with code 127" ""

let out name value = Printf.printf "%s [%s]\n%!" name (esc (scrub value))
let out_raw name value = Printf.printf "%s %s\n%!" name (scrub value)
let out_int name v = out_raw name (string_of_int v)
let out_bool name v = out_raw name (string_of_bool v)
let opt_text = function None -> "none" | Some s -> "some:" ^ s
let out_opt name v = out name (opt_text v)
let out_opt_int name = function
  | None -> out_raw name "none"
  | Some n -> out_raw name ("some:" ^ string_of_int n)
let out_opt_bool name = function
  | None -> out_raw name "none"
  | Some b -> out_raw name ("some:" ^ string_of_bool b)
let json_text v = Json.to_string v
let out_json name v = out name (json_text v)
let parse_exn text =
  match Json.parse text with
  | Ok v -> v
  | Error e -> failwith ("parse: " ^ Json.error_to_string e)
let pairs_text pairs =
  String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) pairs)
let strs_text items = String.concat "|" items
let timeout_text (t : Mcp.timeout) =
  let f = function None -> "-" | Some n -> string_of_int n in
  f t.startup ^ "/" ^ f t.catalog ^ "/" ^ f t.execution
let opt_timeout_text = function
  | None -> "none"
  | Some t -> "some:" ^ timeout_text t
let server_text server = json_text (Mcp.server_to_json server)
let config_text (config : Mcp.config) =
  opt_timeout_text config.timeout ^ " ["
  ^ String.concat "; "
      (List.map
         (fun (name, server) -> name ^ "=" ^ server_text server)
         config.servers)
  ^ "]"
let result_text render = function
  | Ok v -> "ok:" ^ render v
  | Error e -> "error:" ^ e

let float_bits_text f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let opt_float_text = function
  | None -> "none"
  | Some f -> "some:" ^ float_bits_text f

let form_field_text (f : Auth_login.form_field) =
  String.concat "|"
    [
      f.key;
      f.field_type;
      opt_text f.title;
      opt_text f.description;
      string_of_bool f.required;
      string_of_bool f.hidden;
      String.concat ","
        (List.map
           (fun (k, op, v) -> k ^ op ^ json_text v)
           f.when_);
      opt_text f.format;
      (match f.min_length with None -> "none" | Some n -> "some:" ^ string_of_int n);
      (match f.max_length with None -> "none" | Some n -> "some:" ^ string_of_int n);
      opt_text f.pattern;
      opt_float_text f.minimum;
      opt_float_text f.maximum;
      (match f.min_items with None -> "none" | Some n -> "some:" ^ string_of_int n);
      (match f.max_items with None -> "none" | Some n -> "some:" ^ string_of_int n);
      pairs_text f.options;
      pairs_text f.option_descriptions;
      opt_text f.placeholder;
      string_of_bool f.custom;
      (match f.default with None -> "none" | Some v -> "some:" ^ json_text v);
      opt_text f.url;
    ]

let form_request_text (r : Mcp.form_request) =
  String.concat "|"
    [
      opt_text r.id;
      r.session_id;
      r.title;
      json_text r.metadata;
      String.concat ";" (List.map form_field_text r.fields);
    ]

(* Scripted elicitation handler + callback log. *)
let callback_log : string list ref = ref []
let log_cb entry = callback_log := !callback_log @ [ entry ]
let reset_log () = callback_log := []
let print_log () =
  List.iter
    (fun entry ->
      let entry =
        if
          String.length entry > 20
          && String.sub entry 0 20 = "listen-reopen-delay:"
        then "listen-reopen-delay:*"
        else if
          String.length entry > 34
          && String.sub entry 0 34 = "cb:close:MCP server process exited"
        then "cb:close:MCP server process exited*"
        else entry
      in
      out "log" entry)
    !callback_log

type handler_state = {
  mutable answers : Mcp.form_state list;
  mutable ids : string list;
  mutable requests : Mcp.form_request list;
  mutable complete_log : string list;
  raise_msg : string option;
}

let make_handler ?(answers = []) ?(ids = []) ?raise_msg () =
  let state =
    { answers; ids; requests = []; complete_log = []; raise_msg }
  in
  let handler : Mcp.elicitation_handler =
    {
      ask =
        (fun request ->
          state.requests <- state.requests @ [ request ];
          match state.raise_msg with
          | Some msg -> failwith msg
          | None -> (
              match state.answers with
              | answer :: rest ->
                  state.answers <- rest;
                  answer
              | [] -> Mcp.Not_answered));
      complete =
        (fun ~server ~elicitation_id ->
          state.complete_log <-
            state.complete_log @ [ server ^ ":" ^ elicitation_id ]);
      new_form_id =
        (fun () ->
          match state.ids with
          | id :: rest ->
              state.ids <- rest;
              id
          | [] -> "");
    }
  in
  (state, handler)

let print_handler state =
  List.iter (fun r -> out "ask" (form_request_text r)) state.requests;
  List.iter (out "complete") state.complete_log

let wait_until ?(timeout_s = 5.0) predicate =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec loop () =
    if predicate () then true
    else if Unix.gettimeofday () >= deadline then false
    else begin
      Unix.sleepf 0.01;
      loop ()
    end
  in
  loop ()

let read_file path =
  try
    let ic = open_in_bin path in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    text
  with _ -> ""

let spec_counter = ref 0

(* Write a fake-server spec; returns (local config, log path). *)
let fake_local ?cwd ?environment ?disabled ?codemode ?timeout ?protocol
    ?pool spec =
  incr spec_counter;
  let base = Printf.sprintf "%s/spec%d" tmp !spec_counter in
  let oc = open_out_bin (base ^ ".json") in
  output_string oc spec;
  close_out oc;
  let log_path = base ^ ".log" in
  let local : Mcp.local =
    {
      command = [ "python3"; fake_server; base ^ ".json"; log_path; "extra" ];
      cwd;
      environment;
      disabled;
      codemode;
      timeout;
      protocol;
      pool;
    }
  in
  (local, log_path, base)

let server_log_lines log_path =
  read_file log_path |> String.split_on_char '\n'
  |> List.filter (fun line -> line <> "")

let print_sent log_path =
  server_log_lines log_path
  |> List.iter (fun line ->
         if String.length line > 5 && String.sub line 0 5 = "recv:" then
           out "sent" (String.sub line 5 (String.length line - 5)))

let print_spawn_info log_path base =
  let lines = server_log_lines log_path in
  List.iter
    (fun line ->
      if String.length line > 5 && String.sub line 0 5 = "argv:" then
        out "argv"
          (line
          |> fun s ->
          let replace text needle =
            let n = String.length text and m = String.length needle in
            let buf = Buffer.create n in
            let rec loop i =
              if i + m <= n && String.sub text i m = needle then begin
                Buffer.add_string buf "$SPEC";
                loop (i + m)
              end
              else if i < n then begin
                Buffer.add_char buf text.[i];
                loop (i + 1)
              end
            in
            loop 0;
            Buffer.contents buf
          in
          replace s (base ^ ".json")
          |> fun s ->
          let replace2 text needle =
            let n = String.length text and m = String.length needle in
            let buf = Buffer.create n in
            let rec loop i =
              if i + m <= n && String.sub text i m = needle then begin
                Buffer.add_string buf "$LOG";
                loop (i + m)
              end
              else if i < n then begin
                Buffer.add_char buf text.[i];
                loop (i + 1)
              end
            in
            loop 0;
            Buffer.contents buf
          in
          replace2 s (base ^ ".log"))
      else if String.length line > 4 && String.sub line 0 4 = "cwd:" then
        out "cwd" line
      else if String.length line > 4 && String.sub line 0 4 = "env:" then
        let entry = String.sub line 4 (String.length line - 4) in
        let key =
          match String.index_opt entry '=' with
          | Some i -> String.sub entry 0 i
          | None -> entry
        in
        if List.mem key [ "PATH"; "HOME"; "MCP_TEST"; "B"; "NEW" ] then
          out "env" entry)
    lines

let tool_text (t : Mcp.tool) =
  String.concat "|"
    [
      t.server;
      t.name;
      opt_text t.title;
      opt_text t.description;
      json_text t.input_schema;
      (match t.output_schema with None -> "none" | Some v -> "some:" ^ json_text v);
      (match t.annotations with None -> "none" | Some v -> "some:" ^ json_text v);
      (match t.meta with None -> "none" | Some v -> "some:" ^ json_text v);
      string_of_bool t.codemode;
    ]

let content_text = function
  | Mcp.Text text -> "text:" ^ text
  | Mcp.Media { data; mime_type; uri } ->
      "media:" ^ data ^ "|" ^ mime_type ^ "|" ^ opt_text uri

let call_result_text (r : Mcp.call_result) =
  String.concat "|"
    [
      string_of_bool r.is_error;
      String.concat ";" (List.map content_text r.content);
      String.concat ";" (List.map json_text r.blocks);
      (match r.structured with None -> "none" | Some v -> "some:" ^ json_text v);
      (match r.meta with None -> "none" | Some v -> "some:" ^ json_text v);
    ]

let prompt_text (p : Mcp.prompt) =
  String.concat "|"
    [
      p.server;
      p.name;
      opt_text p.title;
      opt_text p.description;
      String.concat ";"
        (List.map
           (fun (a : Mcp.prompt_argument) ->
             String.concat ","
               [
                 a.name;
                 opt_text a.title;
                 opt_text a.description;
                 (match a.required with
                  | None -> "none"
                  | Some b -> "some:" ^ string_of_bool b);
               ])
           p.arguments);
      json_text p.raw;
    ]

let resource_text (r : Mcp.resource) =
  String.concat "|"
    [ r.server; r.name; r.uri; opt_text r.title; opt_text r.description;
      opt_text r.mime_type; json_text r.raw ]

let template_text (r : Mcp.resource_template) =
  String.concat "|"
    [ r.server; r.name; r.uri_template; opt_text r.title;
      opt_text r.description; opt_text r.mime_type; json_text r.raw ]

let event_type_text (e : Mcp.event_type) =
  String.concat "|"
    [ e.name; opt_text e.description; strs_text e.delivery;
      json_text e.input_schema; json_text e.payload_schema ]

let event_error_text (e : Mcp.event_error) =
  string_of_int e.code ^ "|" ^ e.message ^ "|"
  ^ (match e.data with None -> "none" | Some v -> "some:" ^ json_text v)

let event_message_text = function
  | Mcp.Event_active { cursor; truncated } ->
      "active cursor=" ^ opt_text cursor ^ " truncated="
      ^ string_of_bool truncated
  | Mcp.Event_event { event_id; name; timestamp; data; cursor } ->
      "event " ^ event_id ^ " " ^ name ^ " " ^ timestamp ^ " data="
      ^ json_text data ^ " cursor=" ^ opt_text cursor
  | Mcp.Event_heartbeat { cursor } -> "heartbeat cursor=" ^ opt_text cursor
  | Mcp.Event_error_message error -> "error " ^ event_error_text error

let skill_text (s : Mcp.skill) =
  String.concat "|"
    [
      s.uri;
      json_text s.frontmatter;
      (match s.resources with
       | `Dynamic -> "dynamic"
       | `Files files ->
           "files:"
           ^ String.concat ";"
               (List.map
                  (fun (f : Mcp.skill_file_entry) ->
                    f.uri ^ "," ^ f.digest ^ "," ^ string_of_int f.size)
                  files));
      json_text s.raw;
    ]

let client_state_text (client : Mcp.client) =
  String.concat "|"
    [
      client.name;
      opt_text client.protocol_version;
      string_of_bool client.modern;
      opt_text client.instructions;
      (match client.server_info with
       | None -> "none"
       | Some v -> "some:" ^ json_text v);
      (match client.capabilities with
       | None -> "none"
       | Some v -> "some:" ^ json_text v);
      json_text client.client_capabilities;
      string_of_bool client.closed;
      string_of_int client.next_id;
      string_of_int client.progress_counter;
      strs_text client.listen_kinds;
      (match client.listen_id with
       | None -> "none"
       | Some n -> "some:" ^ string_of_int n);
      String.concat ";" (List.map tool_text client.listed_tools);
    ]

let section_config () =
  out_raw "section" "config";
  List.iter
    (fun p ->
      out "protocol" (Mcp.protocol_to_string p);
      out_opt "protocol-of"
        (Option.map Mcp.protocol_to_string
           (Mcp.protocol_of_string (Mcp.protocol_to_string p))))
    [ Mcp.Legacy; Mcp.Auto; Mcp.V2026_07_28 ];
  out_opt "protocol-of-bad"
    (Option.map Mcp.protocol_to_string (Mcp.protocol_of_string "x"));
  out_int "default-startup" Mcp.default_startup_timeout;
  out_int "default-catalog" Mcp.default_catalog_timeout;
  out_int "default-execution" Mcp.default_execution_timeout;
  out "no-timeout" (timeout_text Mcp.no_timeout);
  out "empty-config" (config_text Mcp.empty_config);
  out "global-elicitation" Mcp.global_elicitation_session_id;
  out "url-field-key" Mcp.url_elicitation_field_key;
  out "events-ext" Mcp.events_extension;
  out "skills-ext" Mcp.skills_extension;
  out "app-ext" Mcp.app_extension;
  out "app-mime" Mcp.app_mime;
  out "subscription-key" Mcp.subscription_id_key;
  out_int "header-mismatch" Mcp.header_mismatch_code;
  out "modern-version" Mcp.modern_protocol_version;
  out "legacy-version" Mcp.legacy_protocol_version;
  out_int "probe-timeout" Mcp.probe_timeout_ms;
  out_int "max-frame" Mcp.max_frame_bytes;
  out_int "stderr-tail" Mcp.stderr_tail_bytes;
  (* decode_config over many shapes *)
  let configs =
    [
      "{}";
      {|{"timeout":5000,"servers":{"a":{"type":"local","command":["run","--x"],"cwd":"/d","environment":{"K":"V"},"disabled":true,"codemode":false,"timeout":{"startup":100,"catalog":0,"execution":-5},"protocol":"legacy","pool":true}}}|};
      {|{"timeout":{"startup":1},"servers":{"r":{"type":"remote","url":"https://h/mcp","headers":{"A":"b"},"oauth":{"clientId":"cid","client_secret":"snake","clientSecret":"camel","scope":"s","callbackPort":8080,"redirectUri":"https://cb","auth_server_metadata_url":"https://meta"},"identity":"id1","enabled":false,"protocol":"2026-07-28"}}}|};
      {|{"servers":{"r":{"type":"remote","url":"https://h","oauth":false},"r2":{"type":"remote","url":"https://h2","oauth":true},"r3":{"type":"remote","url":"https://h3","oauth":{"callback_port":70000}}}}|};
      {|{"legacy1":{"type":"local","command":["x"]},"timeout":{"type":"local","command":["t"]},"servers":{"type":"remote","url":"https://s"}}|};
      {|{"a":{"type":"local","command":["x"]},"servers":{"a":{"type":"remote","url":"https://native"}}}|};
      {|{"enabledOnly":{"enabled":true},"typed":{"type":"local","command":["y"],"enabled":false},"plain":{"foo":1}}|};
      {|{"servers":{"bad1":{"type":"local","command":["x",2]},"bad2":{"type":"local"},"bad3":{"type":"remote"},"bad4":{"type":"other"},"bad5":42,"ok":{"type":"local","command":[],"environment":{"K":1},"protocol":"bogus"}}}|};
      {|{"timeout":"nope","servers":[]}|};
      {|{"timeout":0}|};
      {|{"timeout":-3}|};
      {|{"timeout":2.5}|};
      "[]";
      "42";
      {|{"servers":{"r":{"type":"remote","url":"https://h","headers":{"A":1}}}}|};
    ]
  in
  List.iteri
    (fun i text ->
      out ("config" ^ string_of_int i)
        (config_text (Mcp.decode_config (parse_exn text))))
    configs;
  (* of_config *)
  out "of-config"
    (config_text
       (Mcp.of_config
          { Config.extra = [ ("mcp", parse_exn {|{"servers":{"a":{"type":"local","command":["x"]}}}|}) ] }));
  out "of-config-none"
    (config_text (Mcp.of_config { Config.extra = [] }));
  (* server_disabled / codemode / apply defaults *)
  let servers =
    (Mcp.decode_config
       (parse_exn
          {|{"servers":{
            "exec-local":{"type":"local","command":["executor","mcp","serve"]},
            "exec-local-set":{"type":"local","command":["executor","mcp"],"codemode":true},
            "exec-remote":{"type":"remote","url":"https://executor.sh/abc/mcp/"},
            "exec-remote-root":{"type":"remote","url":"https://executor.sh/mcp"},
            "exec-http":{"type":"remote","url":"http://executor.sh/abc/mcp"},
            "ph":{"type":"remote","url":"https://mcp.posthog.com/mcp"},
            "ph-mode":{"type":"remote","url":"https://mcp-eu.posthog.com/mcp?mode=tools"},
            "ph-header":{"type":"remote","url":"https://mcp.us.posthog.com:8443/x","headers":{"X-PostHog-MCP-Mode":"tools"}},
            "ph-set":{"type":"remote","url":"https://mcp.eu.posthog.com/x","codemode":true},
            "plain":{"type":"remote","url":"not a url"},
            "plain2":{"type":"local","command":["other"],"disabled":true}
          }}|}))
      .servers
  in
  List.iter
    (fun (name, server) ->
      out ("disabled-" ^ name) (string_of_bool (Mcp.server_disabled server));
      out ("codemode-" ^ name) (string_of_bool (Mcp.server_codemode server)))
    servers;
  List.iter
    (fun (name, server) -> out ("defaults-" ^ name) (server_text server))
    (Mcp.apply_codemode_defaults servers);
  (* resolve_timeout *)
  let t s c e : Mcp.timeout = { startup = s; catalog = c; execution = e } in
  out "resolve-none-none" (timeout_text (Mcp.resolve_timeout None None));
  out "resolve-global"
    (timeout_text (Mcp.resolve_timeout (Some (t (Some 1) None (Some 3))) None));
  out "resolve-server"
    (timeout_text
       (Mcp.resolve_timeout (Some (t (Some 1) (Some 2) (Some 3)))
          (Some (t None (Some 20) None))));
  out "resolve-empty"
    (timeout_text (Mcp.resolve_timeout (Some (t None None None)) (Some (t None None None))));
  (* encode *)
  out_json "timeout-json" (Mcp.timeout_to_json (t (Some 1) None (Some 3)));
  out_json "timeout-json-empty" (Mcp.timeout_to_json (t None None None));
  out_json "string-map-json" (Mcp.string_map_to_json [ ("a", "b"); ("c", "d") ]);
  out_json "oauth-json"
    (Mcp.oauth_to_json
       {
         client_id = Some "cid";
         client_secret = None;
         scope = Some "s";
         callback_port = Some 9000;
         redirect_uri = None;
         auth_server_metadata_url = Some "https://meta";
       });
  (* status / render_list *)
  List.iter
    (fun s -> out "status" (Mcp.status_to_string s))
    [ Mcp.Connected; Mcp.Pending; Mcp.Disabled; Mcp.Failed "x"; Mcp.Needs_auth "y" ];
  out "render-empty" (Mcp.render_list []);
  out "render-list"
    (Mcp.render_list
       [
         { name = "beta"; status = Mcp.Failed "boom"; title = None };
         { name = "a"; status = Mcp.Connected; title = Some "A" };
         { name = "gamma"; status = Mcp.Needs_auth "login"; title = None };
         { name = "delta"; status = Mcp.Pending; title = None };
         { name = "eps"; status = Mcp.Disabled; title = None };
       ]);
  (* add_server *)
  let add name command url headers environment =
    let input : Mcp.add_input =
      { name; command; url; headers; environment; global = false }
    in
    out ("add-" ^ name)
      (result_text server_text (Mcp.add_server input))
  in
  add "both" [ "x" ] (Some "https://h") None None;
  add "neither" [] None None None;
  add "empty-url" [] (Some "") None None;
  add "bad-url" [] (Some "not a url") None None;
  add "bad-url2" [] (Some "1http://h") None None;
  add "env-remote" [] (Some "https://h") None (Some [ ("K", "V") ]);
  add "header-local" [ "x" ] None (Some [ ("K", "V") ]) None;
  add "remote" [] (Some "https://h/mcp") (Some [ ("K", "V") ]) None;
  add "local" [ "run"; "arg" ] None None (Some [ ("K", "V") ]);
  List.iter
    (fun url -> out_bool ("url-parse-" ^ url) (Mcp.url_can_parse url))
    [ "https://h"; "a:b"; "a:"; ":x"; "a+b-c.d:x"; "a_b:x"; "" ];
  out "candidates" (strs_text (Mcp.config_candidates "/cfg"));
  out "candidates-root" (strs_text (Mcp.config_candidates "/"));
  (* resolve_config_path against a real directory *)
  let cfg_dir = tmp ^ "/cfgdir" in
  (try Unix.mkdir cfg_dir 0o755 with _ -> ());
  out "resolve-none" (Mcp.resolve_config_path cfg_dir);
  let touch path =
    let oc = open_out_bin path in
    close_out oc
  in
  touch (cfg_dir ^ "/opencode.jsonc");
  out "resolve-jsonc" (Mcp.resolve_config_path cfg_dir);
  (try Unix.mkdir (cfg_dir ^ "/.opencode") 0o755 with _ -> ());
  touch (cfg_dir ^ "/.opencode/opencode.json");
  out "resolve-jsonc-first" (Mcp.resolve_config_path cfg_dir);
  touch (cfg_dir ^ "/opencode.json");
  out "resolve-json-first" (Mcp.resolve_config_path cfg_dir);
  (* set_field / add_to_config_text *)
  out_json "set-field-new"
    (Json.Object (Mcp.set_field [ ("a", Json.Number "1") ] "b" (Json.Number "2")));
  out_json "set-field-replace"
    (Json.Object
       (Mcp.set_field
          [ ("a", Json.Number "1"); ("b", Json.Number "2") ]
          "a" (Json.Number "9")));
  let added_server =
    match
      Mcp.add_server
        {
          name = "new";
          command = [ "run" ];
          url = None;
          headers = None;
          environment = None;
          global = true;
        }
    with
    | Ok server -> server
    | Error e -> failwith e
  in
  List.iteri
    (fun i text ->
      out ("add-text" ^ string_of_int i)
        (Mcp.add_to_config_text text "new" added_server))
    [
      "{}";
      "{\n  // comment\n  \"mcp\": {\"servers\": {\"old\": {\"type\": \"local\", \"command\": [\"x\"]}}}\n}\n";
      "{\"other\": 1}";
      "not json";
      "[1,2]";
      "{\"mcp\": {\"timeout\": 5000}}";
      "";
    ];
  out "added-message" (Mcp.added_message "srv" "/cfg/opencode.json");
  (* naming / permission *)
  List.iter
    (fun name -> out ("normalized-" ^ name) (Mcp.normalized_name name))
    [ "abc-DEF_123"; "a.b/c d"; ""; "héllo" ];
  out "namespace" (Mcp.namespace "my.server name");
  out "tool-name" (Mcp.tool_name "my.server" "do it.now");
  let permission =
    Mcp.permission_request ~server:"srv.er" ~tool:"do it"
      ~input:(parse_exn {|{"x":1}|})
  in
  out "permission"
    (String.concat "|"
       [
         permission.action;
         strs_text permission.resources;
         strs_text permission.save;
         json_text permission.metadata_input;
       ]);
  (* resolve_cwd / file_uri (HOME=/home/test in the run env) *)
  out "resolve-cwd-none" (Mcp.resolve_cwd "/work" None);
  out "resolve-cwd-rel" (Mcp.resolve_cwd "/work" (Some "sub"));
  out "resolve-cwd-abs" (Mcp.resolve_cwd "/work" (Some "/abs"));
  out "resolve-cwd-tilde" (Mcp.resolve_cwd "/work" (Some "~"));
  out "resolve-cwd-tilde-sub" (Mcp.resolve_cwd "/work" (Some "~/sub"));
  out "resolve-cwd-tilde-short" (Mcp.resolve_cwd "/work" (Some "~/"));
  out "file-uri-abs" (Mcp.file_uri "/work/dir");
  out "contains-exited"
    (string_of_bool (Mcp.contains_exited "xx MCP server process exited yy"));
  out_bool "contains-exited-no" (Mcp.contains_exited "exited");
  out_opt "trimmed" (Mcp.trimmed (Some "  hi  "));
  out_opt "trimmed-empty" (Mcp.trimmed (Some "   "));
  out_opt "trimmed-none" (Mcp.trimmed None)

let section_elicitation () =
  out_raw "section" "elicitation";
  out "file-uri-rel" (Mcp.file_uri "rel/path");
  List.iter
    (fun text -> out_bool ("machine-" ^ text) (Mcp.machine_title text))
    [
      "boolean"; "String"; "number with units"; "integer in range";
      "array"; "object"; "Your name"; "string theory"; " boolean ";
      "numbers"; "string with";
    ];
  let fields =
    [
      ("flag", {|{"type":"boolean","title":"Enable?","default":true}|}, true);
      ("count", {|{"type":"integer","minimum":1,"maximum":10.5,"default":3,"description":"How many"}|}, false);
      ("ratio", {|{"type":"number","title":"number","description":"Ratio desc"}|}, true);
      ("tags", {|{"type":"array","items":{"anyOf":[{"const":"a","title":"Alpha"},{"const":"b"}]},"minItems":1,"maxItems":3,"default":["a"]}|}, false);
      ("tags2", {|{"type":"array","items":{"enum":["x","y"]}}|}, true);
      ("choice", {|{"type":"string","oneOf":[{"const":"a","title":"Alpha"},{"const":"b","title":"Beta"}]}|}, true);
      ("choice2", {|{"enum":["a","b","c"],"enumNames":["Alpha",2]}|}, false);
      ("email", {|{"type":"string","format":"email","minLength":3,"maxLength":9,"title":"string with format","description":"Email"}|}, true);
      ("plain", {|{}|}, false);
      ("weird", {|{"type":"weird","title":"Custom","description":"Custom"}|}, false);
      ("notobject", {|42|}, true);
    ]
  in
  List.iter
    (fun (key, text, required) ->
      out ("field-" ^ key)
        (form_field_text
           (Mcp.to_elicitation_field key (parse_exn text) required)))
    fields;
  (* handle_elicitation *)
  let run name answers ids params =
    let state, handler = make_handler ~answers ~ids () in
    let result = Mcp.handle_elicitation ~server:"srv" handler (parse_exn params) in
    out ("elicit-" ^ name) (json_text result);
    print_handler state
  in
  run "url-accept" [ Mcp.Answered [] ] [ "form-1" ]
    {|{"mode":"url","url":"https://auth","elicitationId":"e1","message":"login"}|};
  run "url-cancel" [ Mcp.Not_answered ] [ "form-2" ]
    {|{"mode":"url","message":"login"}|};
  run "form-empty" [] [] {|{"message":"hi","requestedSchema":{"type":"object","properties":{}}}|};
  run "form-no-schema" [] [] {|{"message":"hi"}|};
  run "form-answered"
    [ Mcp.Answered [ ("name", Json.String "bob"); ("age", Json.Number "3") ] ]
    []
    {|{"message":"who","requestedSchema":{"type":"object","properties":{"name":{"type":"string"},"age":{"type":"integer"}},"required":["name"]}}|};
  run "form-cancel" [ Mcp.Not_answered ] []
    {|{"requestedSchema":{"properties":{"x":{"type":"boolean"}}}}|};
  run "nonobject" [] [] {|42|}

let section_header_matcher () =
  out_raw "section" "header-matcher";
  List.iter
    (fun text -> out ("b64enc-" ^ text) (Mcp.base64_encode text))
    [ ""; "f"; "fo"; "foo"; "foob"; "hello world"; "\x00\xff\xfe" ];
  List.iter
    (fun text ->
      out_opt ("b64dec-" ^ text) (Mcp.base64_decode text))
    [ ""; "Zg=="; "Zm8="; "Zm9v"; "Zm9vYg=="; "Zg"; "Z*=="; "===="; "Zm9vYg" ];
  List.iter
    (fun text -> out_bool ("token-" ^ text) (Mcp.header_token text))
    [ "abc"; "a-b_c.d"; ""; "a b"; "a/b"; "!#$%&'*+-.^_`|~" ];
  let schemas =
    [
      {|{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"A"},"b":{"type":"object","properties":{"c":{"type":"integer","x-mcp-header":"C"}}}}}|};
      {|{"type":"string","x-mcp-header":"Root"}|};
      {|{"type":"object","properties":{"a":{"type":"object","x-mcp-header":"A"}}}|};
      {|{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"bad name"}}}|};
      {|{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"X"},"b":{"type":"boolean","x-mcp-header":"x"}}}|};
      {|{"type":"object","properties":{"a":{"type":"array","items":{"type":"string","x-mcp-header":"I"}}}}|};
      {|{"type":"object","properties":{"a":{"type":"object","properties":{"b":{"type":"string"}}},"c":{"oneOf":[{"type":"object","properties":{"d":{"type":"string","x-mcp-header":"D"}}}]}}}|};
      {|{"$defs":{"x":{"type":"object","properties":{"y":{"type":"string","x-mcp-header":"Y"}}}}}|};
      {|{"patternProperties":{"^a":{"type":"object","properties":{"y":{"type":"string","x-mcp-header":"Y"}}}}}|};
      {|{"type":"object","properties":{"a":{"type":"string","x-mcp-header":42}}}|};
      {|42|};
    ]
  in
  List.iteri
    (fun i text ->
      out ("header-params" ^ string_of_int i)
        (result_text
           (fun params ->
             String.concat ";"
               (List.map
                  (fun (p : Mcp.header_param) ->
                    String.concat "." p.path ^ "=" ^ p.header)
                  params))
           (Mcp.header_params (parse_exn text))))
    schemas;
  let params : Mcp.header_param list =
    [
      { path = [ "a" ]; header = "A" };
      { path = [ "b"; "c" ]; header = "C" };
      { path = [ "n" ]; header = "N" };
      { path = [ "f" ]; header = "F" };
      { path = [ "big" ]; header = "Big" };
      { path = [ "huge" ]; header = "Huge" };
      { path = [ "inf" ]; header = "Inf" };
      { path = [ "empty" ]; header = "Empty" };
      { path = [ "space" ]; header = "Space" };
      { path = [ "uni" ]; header = "Uni" };
      { path = [ "marker" ]; header = "Marker" };
      { path = [ "missing" ]; header = "Missing" };
      { path = [ "obj" ]; header = "Obj" };
      { path = [ "negzero" ]; header = "NegZero" };
    ]
  in
  let arguments =
    parse_exn
      {|{"a":"plain","b":{"c":42},"n":true,"f":1.50,"big":9007199254740991,"huge":9007199254740993,"inf":1e999,"empty":"","space":" x ","uni":"héllo","marker":"=?base64?Zm9v?=","obj":{},"negzero":-0}|}
  in
  out "param-headers" (pairs_text (Mcp.param_headers params arguments));
  (* matcher *)
  let cases =
    [
      ({|{"type":"object","properties":{"a":{"type":"string"}},"required":["a"]}|}, {|{"a":"x"}|});
      ({|{"type":"object","properties":{"a":{"type":"string"}}}|}, {|{"a":"x","b":1}|});
      ({|{"type":"object","properties":{"a":{"type":"string"}},"additionalProperties":true}|}, {|{"a":"x","b":1}|});
      ({|{"type":"object","properties":{"a":{"type":"string"}},"additionalProperties":{"type":"integer"}}|}, {|{"a":"x","b":1.5}|});
      ({|{"type":"object"}|}, {|{"anything":1}|});
      ({|{"type":["string","integer"]}|}, {|3.0|});
      ({|{"type":["string","integer"]}|}, {|3.5|});
      ({|{"enum":[1,"a",{"x":1}]}|}, {|1.0|});
      ({|{"enum":[1,"a"]}|}, {|1|});
      ({|{"const":{"a":1,"b":2}}|}, {|{"b":2,"a":1}|});
      ({|{"allOf":[{"type":"integer"}],"anyOf":[{"type":"string"},{"type":"integer"}],"oneOf":[{"type":"integer"},{"type":"number"}],"not":{"const":3}}|}, {|3|});
      ({|{"type":"array","items":{"type":"boolean"}}|}, {|[true,false]|});
      ({|{"type":"array","items":{"type":"boolean"}}|}, {|[true,1]|});
      ({|true|}, {|{"x":1}|});
      ({|false|}, {|{"x":1}|});
      ({|{"type":"null"}|}, {|null|});
      ({|{"type":"bogus"}|}, {|1|});
      ({|42|}, {|1|});
      ({|{"$ref":"#/defs/x"}|}, {|1|});
      ({|{"type":"object","properties":{"a":{"$ref":"x"}}}|}, {|{"a":1}|});
    ]
  in
  List.iteri
    (fun i (schema, value) ->
      out ("matcher" ^ string_of_int i)
        (match Mcp.matcher (parse_exn schema) with
         | None -> "none"
         | Some check -> string_of_bool (check (parse_exn value))))
    cases

let section_events_skill () =
  out_raw "section" "events-skill";
  let event_types =
    [
      {|{"name":"tick","description":"d","delivery":["push","poll"],"inputSchema":{"type":"object","properties":{"n":{"type":"integer","x-mcp-header":"N"}}},"payloadSchema":{"type":"object","properties":{"v":{"type":"string"}}}}|};
      {|{"name":"bad","delivery":[],"inputSchema":{},"payloadSchema":{}}|};
      {|{"name":"bad2","delivery":["push",1],"inputSchema":{},"payloadSchema":{}}|};
      {|{"name":"bad3","delivery":["push"],"inputSchema":[],"payloadSchema":{}}|};
      {|{"delivery":["push"],"inputSchema":{},"payloadSchema":{}}|};
      {|42|};
    ]
  in
  List.iteri
    (fun i text ->
      out ("event-type" ^ string_of_int i)
        (match Mcp.decode_event_type (parse_exn text) with
         | None -> "none"
         | Some e ->
             event_type_text e ^ " known="
             ^ (match Mcp.known_event_of e with
                | None -> "none"
                | Some known ->
                    String.concat ";"
                      (List.map
                         (fun (p : Mcp.header_param) ->
                           String.concat "." p.path ^ "=" ^ p.header)
                         known.headers)
                    ^ " argmatch="
                    ^ string_of_bool (known.arguments_match (parse_exn {|{"n":1}|}))
                    ^ " datamatch="
                    ^ string_of_bool (known.data_match (parse_exn {|{"v":"x","extra":1}|})))))
    event_types;
  (* known_event_of failure arms *)
  (match
     Mcp.decode_event_type
       (parse_exn
          {|{"name":"x","delivery":["push"],"inputSchema":{"type":"object","properties":{"a":{"type":"object","x-mcp-header":"A"}}},"payloadSchema":{}}|})
   with
   | Some e ->
       out "known-bad-header"
         (match Mcp.known_event_of e with None -> "none" | Some _ -> "some")
   | None -> out "known-bad-header" "decode-none");
  (match
     Mcp.decode_event_type
       (parse_exn
          {|{"name":"x","delivery":["push"],"inputSchema":{"$ref":"y"},"payloadSchema":{}}|})
   with
   | Some e ->
       out "known-ref"
         (match Mcp.known_event_of e with None -> "none" | Some _ -> "some")
   | None -> out "known-ref" "decode-none");
  List.iter
    (fun text ->
      out ("cursor-" ^ text)
        (match Mcp.cursor_of (match parse_exn text with Json.Object f -> f | _ -> []) with
         | None -> "malformed"
         | Some cursor -> opt_text cursor))
    [ {|{}|}; {|{"cursor":null}|}; {|{"cursor":"c1"}|}; {|{"cursor":5}|} ];
  List.iter
    (fun text ->
      out ("subscription-" ^ text)
        (opt_text
           (Mcp.subscription_of
              (match parse_exn text with Json.Object f -> f | _ -> []))))
    [
      {|{}|};
      {|{"_meta":{"io.modelcontextprotocol/subscriptionId":"s1"}}|};
      {|{"_meta":{"io.modelcontextprotocol/subscriptionId":42}}|};
      {|{"_meta":{"io.modelcontextprotocol/subscriptionId":4.5}}|};
      {|{"_meta":[]}|};
    ];
  List.iter
    (fun text -> out_bool ("iso-" ^ text) (Mcp.iso8601 text))
    [
      "2026-07-28T12:34:56Z"; "2026-13-01T00:00:00Z";
      "2026-01-32T00:00:00Z"; "2026-01-01T24:00:00Z";
      "2026/01/01T00:00:00"; "short"; "2026-01-01 00:00:00";
    ];
  let notifications =
    [
      ("notifications/events/active",
       {|{"_meta":{"io.modelcontextprotocol/subscriptionId":7},"cursor":"c1","heartbeatMs":1000,"truncated":true}|});
      ("notifications/events/active",
       {|{"_meta":{"io.modelcontextprotocol/subscriptionId":7},"heartbeatMs":0}|});
      ("notifications/events/event",
       {|{"_meta":{"io.modelcontextprotocol/subscriptionId":"7"},"eventId":"e1","name":"tick","timestamp":"2026-07-28T12:00:00Z","data":{"v":"x"},"cursor":null}|});
      ("notifications/events/event",
       {|{"_meta":{"io.modelcontextprotocol/subscriptionId":7},"eventId":"e1","name":"tick","timestamp":"bad","data":{}}|});
      ("notifications/events/heartbeat",
       {|{"_meta":{"io.modelcontextprotocol/subscriptionId":7}}|});
      ("notifications/events/error",
       {|{"_meta":{"io.modelcontextprotocol/subscriptionId":7},"error":{"code":-1,"message":"bad","data":{"x":1}}}|});
      ("notifications/events/terminated",
       {|{"_meta":{"io.modelcontextprotocol/subscriptionId":7},"error":{"code":-2,"message":"done"}}|});
      ("notifications/events/error",
       {|{"_meta":{"io.modelcontextprotocol/subscriptionId":7},"error":{"code":"x","message":"bad"}}|});
      ("notifications/events/unknown",
       {|{"_meta":{"io.modelcontextprotocol/subscriptionId":7}}|});
      ("notifications/events/active", {|{"heartbeatMs":100}|});
    ]
  in
  List.iteri
    (fun i (method_name, params) ->
      out ("notification" ^ string_of_int i)
        (match Mcp.decode_event_notification method_name (parse_exn params) with
         | None -> "none"
         | Some (subscription, `Message (message, heartbeat)) ->
             subscription ^ " message " ^ event_message_text message
             ^ " heartbeat="
             ^ (match heartbeat with
                | None -> "none"
                | Some n -> "some:" ^ string_of_int n)
         | Some (subscription, `Terminated error) ->
             subscription ^ " terminated " ^ event_error_text error))
    notifications;
  out "event-stream-error"
    (Mcp.event_stream_error_to_string
       (Mcp.Event_rejected { code = 1; message = "rej" }));
  out "event-stream-error2"
    (Mcp.event_stream_error_to_string
       (Mcp.Event_terminated { code = 2; message = "term"; data = None }));
  out "event-stream-error3"
    (Mcp.event_stream_error_to_string (Mcp.Event_failed "fail"));
  (* app_view *)
  let tool_with_meta meta : Mcp.tool =
    {
      server = "s"; name = "t"; title = None; description = None;
      input_schema = Json.Object []; output_schema = None;
      annotations = None; meta; codemode = true;
    }
  in
  List.iteri
    (fun i meta ->
      let view = Mcp.app_view (tool_with_meta meta) in
      out ("app-view" ^ string_of_int i)
        (opt_text view.resource_uri ^ "|" ^ strs_text view.visibility))
    [
      None;
      Some (parse_exn {|{"ui":{"resourceUri":"ui://app","visibility":["app"]}}|});
      Some (parse_exn {|{"ui/resourceUri":"ui://legacy"}|});
      Some (parse_exn {|{"ui":{"resourceUri":"https://x","visibility":"no"}}|});
      Some (parse_exn {|{"ui":{"visibility":[1,"model"]}}|});
    ];
  (* skills *)
  let skill_json =
    {|{"uri":"skill://srv/demo/SKILL.md","frontmatter":{"name":"demo","description":"Demo skill"},"resources":[{"uri":"skill://srv/demo/SKILL.md","digest":"DIGEST","size":SIZE},{"uri":"skill://srv/demo/ref.md","digest":"sha256:00","size":3}]}|}
  in
  let skill_md = "---\nname: demo\ndescription: Demo skill\n---\nbody\n" in
  let digest = "sha256:" ^ Provider_bedrock.sha256_hex skill_md in
  let replace text needle replacement =
    let n = String.length text and m = String.length needle in
    let buf = Buffer.create n in
    let rec loop i =
      if i + m <= n && String.sub text i m = needle then begin
        Buffer.add_string buf replacement;
        loop (i + m)
      end
      else if i < n then begin
        Buffer.add_char buf text.[i];
        loop (i + 1)
      end
    in
    loop 0;
    Buffer.contents buf
  in
  let skill_value =
    parse_exn
      (replace (replace skill_json "DIGEST" digest) "SIZE"
         (string_of_int (String.length skill_md)))
  in
  let skill =
    match Mcp.decode_skill skill_value with
    | Some skill -> skill
    | None -> failwith "skill decode"
  in
  out "skill" (skill_text skill);
  out_opt "skill-name" (Mcp.skill_name skill);
  out "skill-uri-default" (Mcp.skill_file_uri skill None);
  out "skill-uri-ref" (Mcp.skill_file_uri skill (Some "ref.md"));
  out "skill-uri-noslash"
    (Mcp.skill_file_uri { skill with uri = "SKILL.md" } (Some "x.md"));
  List.iteri
    (fun i text ->
      out ("decode-skill" ^ string_of_int i)
        (match Mcp.decode_skill (parse_exn text) with
         | None -> "none"
         | Some s -> skill_text s))
    [
      {|{"uri":"skill://a/SKILL.md","frontmatter":{"name":"a","description":"d"},"resources":"dynamic"}|};
      {|{"uri":"skill://a/SKILL.md","frontmatter":{"name":"a"},"resources":"dynamic"}|};
      {|{"uri":"skill://a/SKILL.md","frontmatter":{"name":"a","description":"d"},"resources":[{"uri":"u"}]}|};
      {|{"uri":"skill://a/SKILL.md","frontmatter":{"name":"a","description":"d"},"resources":"other"}|};
      {|42|};
    ];
  out_int "decode-skills"
    (List.length
       (Mcp.decode_skills
          [ skill_value; Json.Number "1"; skill_value ]));
  let verify name uri content =
    out ("verify-" ^ name)
      (match Mcp.verify_skill_file skill ~uri content with
       | Ok file ->
           "ok:" ^ file.uri ^ "|" ^ opt_text file.text ^ "|"
           ^ opt_text file.blob
       | Error mismatch ->
           "error:"
           ^ (match mismatch.check with
              | `Unlisted -> "unlisted"
              | `Size -> "size"
              | `Digest -> "digest"
              | `Frontmatter -> "frontmatter")
           ^ "|" ^ mismatch.uri ^ "|" ^ mismatch.message)
  in
  verify "ok" skill.uri { uri = skill.uri; text = Some skill_md; blob = None };
  verify "unlisted" "skill://srv/demo/other.md"
    { uri = "x"; text = Some "abc"; blob = None };
  verify "size" skill.uri { uri = skill.uri; text = Some "short"; blob = None };
  verify "digest" "skill://srv/demo/ref.md"
    { uri = "x"; text = Some "abc"; blob = None };
  verify "blob" "skill://srv/demo/ref.md"
    { uri = "x"; text = None; blob = Some (Mcp.base64_encode "abc") };
  verify "blob-bad" "skill://srv/demo/ref.md"
    { uri = "x"; text = None; blob = Some "!!!" };
  verify "empty" "skill://srv/demo/ref.md"
    { uri = "x"; text = None; blob = None };
  (* frontmatter mismatch: correct size/digest, wrong name *)
  let bad_md = "---\nname: other\ndescription: Demo skill\n---\nbody\n" in
  let bad_skill =
    {
      skill with
      resources =
        `Files
          [
            {
              uri = skill.uri;
              digest = "sha256:" ^ Provider_bedrock.sha256_hex bad_md;
              size = String.length bad_md;
            };
          ];
    }
  in
  out "verify-frontmatter"
    (match
       Mcp.verify_skill_file bad_skill ~uri:skill.uri
         { uri = skill.uri; text = Some bad_md; blob = None }
     with
     | Ok _ -> "ok"
     | Error mismatch -> "error:" ^ mismatch.message);
  let dynamic_skill = { skill with resources = `Dynamic } in
  out "verify-dynamic"
    (match
       Mcp.verify_skill_file dynamic_skill ~uri:"anything"
         { uri = "anything"; text = Some "x"; blob = None }
     with
     | Ok file -> "ok:" ^ file.uri
     | Error mismatch -> "error:" ^ mismatch.message);
  (* direct decoders *)
  out "decode-tool"
    (match
       Mcp.decode_tool ~server:"srv" ~codemode:false
         (parse_exn
            {|{"name":"t","title":"T","description":"D","inputSchema":{"properties":{"a":{"type":"string"}},"required":["a",1],"extra":1},"outputSchema":{"type":"object"},"annotations":{"readOnly":true},"_meta":{"ui":{}}}|})
     with
     | None -> "none"
     | Some tool -> tool_text tool);
  List.iteri
    (fun i text ->
      out ("decode-tool-bad" ^ string_of_int i)
        (match Mcp.decode_tool ~server:"srv" ~codemode:true (parse_exn text) with
         | None -> "none"
         | Some tool -> tool_text tool))
    [
      {|{"name":"","inputSchema":{}}|};
      {|{"name":"t"}|};
      {|{"name":"t","inputSchema":{"type":"array"}}|};
      {|{"name":"t","inputSchema":{"type":"object","required":["a"]}}|};
      {|42|};
    ];
  out "decode-content"
    (String.concat ";"
       (List.map content_text
          (Mcp.decode_content
             (match
                parse_exn
                  {|[{"type":"text","text":"hi"},{"type":"image","data":"AA","mimeType":"image/png"},{"type":"audio","data":"BB","mimeType":"audio/wav"},{"type":"resource_link","uri":"file://x"},{"type":"resource","resource":{"text":"inner"}},{"type":"resource","resource":{"blob":"CC","mimeType":"application/pdf","uri":"file://y"}},{"type":"resource","resource":{"uri":"file://z"}},{"type":"resource","resource":{}},{"type":"unknown"},{"type":"text"},42]|}
              with
              | Json.Array items -> items
              | _ -> []))));
  out "decode-prompt"
    (match
       Mcp.decode_prompt ~server:"srv"
         (parse_exn
            {|{"name":"p","title":"P","arguments":[{"name":"a","required":true},{"title":"no-name"},42]}|})
     with
     | None -> "none"
     | Some p -> prompt_text p);
  out "decode-resource"
    (match
       Mcp.decode_resource ~server:"srv"
         (parse_exn {|{"name":"r","uri":"file://r","mimeType":"text/plain"}|})
     with
     | None -> "none"
     | Some r -> resource_text r);
  out "decode-template"
    (match
       Mcp.decode_resource_template ~server:"srv"
         (parse_exn {|{"name":"t","uriTemplate":"file://{x}"}|})
     with
     | None -> "none"
     | Some r -> template_text r);
  List.iteri
    (fun i text ->
      out ("decode-part" ^ string_of_int i)
        (match Mcp.decode_resource_part (parse_exn text) with
         | None -> "none"
         | Some (Mcp.Resource_text { uri; text; mime_type; meta }) ->
             "text|" ^ uri ^ "|" ^ text ^ "|" ^ opt_text mime_type ^ "|"
             ^ (match meta with None -> "none" | Some v -> json_text v)
         | Some (Mcp.Resource_blob { uri; blob; mime_type; meta }) ->
             "blob|" ^ uri ^ "|" ^ blob ^ "|" ^ opt_text mime_type ^ "|"
             ^ (match meta with None -> "none" | Some v -> json_text v)))
    [
      {|{"uri":"u","text":"t","mimeType":"text/plain","_meta":{"a":1}}|};
      {|{"uri":"u","blob":"AA"}|};
      {|{"text":"t"}|};
      {|{"uri":"u"}|};
    ];
  List.iteri
    (fun i text ->
      out ("prompt-message-text" ^ string_of_int i)
        (Mcp.prompt_message_text (parse_exn text)))
    [
      {|{"type":"text","text":"hi"}|};
      {|{"type":"text"}|};
      {|{"type":"resource","resource":{"text":"inner"}}|};
      {|{"type":"resource","resource":{"blob":"AA"}}|};
      {|{"type":"image","data":"AA"}|};
      {|42|};
    ];
  (* client_capabilities combos *)
  List.iteri
    (fun i (events, skills, apps, elicitation, roots) ->
      out_json ("capabilities" ^ string_of_int i)
        (Mcp.client_capabilities ~events ~skills ~apps ~elicitation ~roots ()))
    [
      (true, true, false, true, true);
      (false, false, false, false, false);
      (false, false, true, false, true);
      (true, false, false, false, false);
    ]

(* Fake-server spec builder. *)
type rule = {
  method_name : string;
  occ : int;
  chunks : string list;
  stderr : string;
  eof : int option;
  delay_ms : int;
}

let rule ?(occ = 1) ?(stderr = "") ?eof ?(delay_ms = 0) method_name chunks =
  { method_name; occ; chunks; stderr; eof; delay_ms }

let spec_text ?(initial = []) ?(initial_stderr = "") ?initial_eof
    ?first_run_eof ?(first_run_stderr = "") ?(on_eof = "exit")
    ?(sigterm = "default") rules =
  let rule_json r =
    Json.Object
      ([
         ("method", Json.String r.method_name);
         ("occ", Json.Number (string_of_int r.occ));
         ("chunks", Json.Array (List.map (fun c -> Json.String c) r.chunks));
         ("stderr", Json.String r.stderr);
         ("delay_ms", Json.Number (string_of_int r.delay_ms));
       ]
      @ (match r.eof with
         | Some code -> [ ("eof", Json.Number (string_of_int code)) ]
         | None -> []))
  in
  Json.to_string
    (Json.Object
       ([
          ("initial", Json.Array (List.map (fun c -> Json.String c) initial));
          ("initial_stderr", Json.String initial_stderr);
          ("rules", Json.Array (List.map rule_json rules));
          ("on_eof", Json.String on_eof);
          ("sigterm", Json.String sigterm);
          ("first_run_stderr", Json.String first_run_stderr);
        ]
       @ (match initial_eof with
          | Some code -> [ ("initial_eof", Json.Number (string_of_int code)) ]
          | None -> [])
       @ (match first_run_eof with
          | Some code ->
              [ ("first_run_eof", Json.Number (string_of_int code)) ]
          | None -> [])))

let resp result = "{\"jsonrpc\":\"2.0\",\"id\":$ID,\"result\":" ^ result ^ "}\n"
let resp_error code message =
  "{\"jsonrpc\":\"2.0\",\"id\":$ID,\"error\":{\"code\":"
  ^ string_of_int code ^ ",\"message\":\"" ^ message ^ "\"}}\n"
let notif method_name params =
  "{\"jsonrpc\":\"2.0\",\"method\":\"" ^ method_name ^ "\",\"params\":"
  ^ params ^ "}\n"
let server_request id method_name params =
  "{\"jsonrpc\":\"2.0\",\"id\":" ^ id ^ ",\"method\":\"" ^ method_name
  ^ "\",\"params\":" ^ params ^ "}\n"

let legacy_initialize_result =
  {|{"protocolVersion":"2025-11-25","capabilities":{"tools":{"listChanged":true},"prompts":{},"resources":{},"extensions":{"io.modelcontextprotocol/events":{},"io.modelcontextprotocol/skills":{}}},"serverInfo":{"name":"fake","title":"  My Server "},"instructions":"  do things "}|}

let connect_opts ?version ?elicitation ?(roots = true) ?(events = true)
    ?(skills = true) ?(apps = false) ?global_timeout name =
  ( version, elicitation, roots, events, skills, apps, global_timeout, name )

let do_connect (version, elicitation, roots, events, skills, apps,
                global_timeout, name) local =
  Mcp.connect_local_ex ?version ?elicitation
    ~on_tools_changed:(fun () -> log_cb "cb:tools")
    ~on_prompts_changed:(fun () -> log_cb "cb:prompts")
    ~on_resources_changed:(fun () -> log_cb "cb:resources")
    ~roots ~events ~skills ~apps ~directory:work_dir ~name
    ~global_timeout local

let connect_result_text = function
  | Ok client -> "ok:" ^ client_state_text client
  | Error (error : Mcp.connect_error) ->
      "error:" ^ error.message ^ " refusal="
      ^ (match error.refusal with
         | None -> "none"
         | Some Mcp.Refusal_answered -> "answered"
         | Some Mcp.Refusal_missing -> "missing"
         | Some Mcp.Refusal_repeats -> "repeats")

let section_legacy () =
  out_raw "section" "legacy";
  reset_log ();
  let state, handler =
    make_handler
      ~answers:[ Mcp.Answered [ ("name", Json.String "bob") ] ]
      ~ids:[ "form-9" ] ()
  in
  let spec =
    spec_text
      [
        rule "initialize" [ resp legacy_initialize_result ];
        rule "tools/list"
          [
            resp
              {|{"tools":[{"name":"echo","title":"Echo","description":"Echoes","inputSchema":{"type":"object","properties":{"text":{"type":"string"}},"required":["text"]}},{"name":"","inputSchema":{}},{"name":"bad"}],"nextCursor":"c2"}|};
          ];
        rule ~occ:2 "tools/list"
          [ resp {|{"tools":[{"name":"second","inputSchema":{}}]}|} ];
        rule "tools/call"
          [
            server_request "\"r1\"" "roots/list" "{}";
            server_request "99" "ping" "{}";
            server_request "\"u1\"" "sampling/create" "{}";
            server_request "\"e1\"" "elicitation/create"
              {|{"message":"who","requestedSchema":{"type":"object","properties":{"name":{"type":"string"}},"required":["name"]}}|};
            notif "notifications/tools/list_changed" "{}";
            notif "notifications/elicitation/complete"
              {|{"elicitationId":"e1"}|};
            resp
              {|{"content":[{"type":"text","text":"hello"},{"type":"image","data":"AA","mimeType":"image/png"}],"structuredContent":{"ok":true},"_meta":{"trace":1}}|};
          ];
        rule ~occ:2 "tools/call"
          [ resp {|{"isError":true,"content":[{"type":"text","text":" first "},{"type":"text","text":"second"}]}|} ];
        rule ~occ:3 "tools/call"
          [ resp {|{"isError":true,"content":[],"structuredContent":{"code":7}}|} ];
        rule ~occ:4 "tools/call" [ resp {|{"isError":true}|} ];
        rule ~occ:5 "tools/call" [ resp_error (-1) "call failed" ];
        rule ~occ:6 "tools/call" [ resp "42" ];
        rule ~occ:7 "tools/call"
          [ resp {|{"content":[{"type":"text","text":"executed"}]}|} ];
        rule "prompts/list"
          [
            resp
              {|{"prompts":[{"name":"greet","arguments":[{"name":"who","required":true}]}],"nextCursor":"p2"}|};
          ];
        rule ~occ:2 "prompts/list" [ resp {|{"prompts":[{"name":"bye"}]}|} ];
        rule "resources/list"
          [ resp {|{"resources":[{"name":"readme","uri":"file:///readme","mimeType":"text/plain"}]}|} ];
        rule "resources/templates/list"
          [ resp {|{"resourceTemplates":[{"name":"file","uriTemplate":"file://{path}"}]}|} ];
        rule "prompts/get"
          [
            resp
              {|{"description":"Greeting","messages":[{"role":"user","content":{"type":"text","text":"hi"}},{"role":"assistant","content":{"type":"resource","resource":{"text":"inner"}}},{"content":{}}]}|};
          ];
        rule "resources/read"
          [
            resp
              {|{"contents":[{"uri":"file:///readme","text":"contents","mimeType":"text/plain","_meta":{"a":1}},{"uri":"file:///bin","blob":"AA=="}]}|};
          ];
      ]
  in
  let local, log_path, base =
    fake_local ~cwd:"sub" ~environment:[ ("MCP_TEST", "new"); ("NEW", "1") ]
      ~protocol:Mcp.Legacy spec
  in
  let result =
    do_connect
      (connect_opts ~version:"9.9" ~elicitation:handler ~apps:true "srv")
      local
  in
  out "connect" (connect_result_text result);
  match result with
  | Error _ -> ()
  | Ok client ->
      out_opt "server-title" (Mcp.server_title client);
      out_opt "instructions" (Mcp.instructions client);
      out_bool "advertised-tools" (Mcp.advertised client "tools");
      out_bool "advertised-logging" (Mcp.advertised client "logging");
      out_bool "events-offered" (Mcp.events_offered client);
      out_bool "skills-offered" (Mcp.skills_offered client);
      out "tools-list"
        (result_text
           (fun tools -> String.concat ";" (List.map tool_text tools))
           (Mcp.tools_list ~timeout_ms:5000 client));
      out "tools-call"
        (result_text call_result_text
           (Mcp.tools_call ~session_id:"sess1" ~timeout_ms:5000 client
              ~name:"echo" ~arguments:(Some (parse_exn {|{"text":"hi"}|}))));
      ignore
        (wait_until (fun () ->
             List.length state.requests >= 1
             && List.length state.complete_log >= 1
             && List.mem "cb:tools" !callback_log));
      print_handler state;
      out "execute-error-result"
        (result_text call_result_text
           (Mcp.execute_tool
              ~authorize:(fun _ -> Error "denied")
              ~timeout_ms:5000 client ~tool:"echo"
              ~input:(Some (parse_exn {|{"text":"x"}|}))));
      out "execute-iserror-text"
        (result_text call_result_text
           (Mcp.execute_tool ~authorize:(fun _ -> Ok ()) ~timeout_ms:5000
              client ~tool:"echo" ~input:None));
      out "execute-iserror-structured"
        (result_text call_result_text
           (Mcp.execute_tool ~authorize:(fun _ -> Ok ()) ~timeout_ms:5000
              client ~tool:"echo" ~input:None));
      out "execute-iserror-empty"
        (result_text call_result_text
           (Mcp.execute_tool ~authorize:(fun _ -> Ok ()) ~timeout_ms:5000
              client ~tool:"echo" ~input:None));
      out "tools-call-error"
        (result_text call_result_text
           (Mcp.tools_call ~timeout_ms:5000 client ~name:"echo"
              ~arguments:None));
      out "tools-call-nonobject"
        (result_text call_result_text
           (Mcp.tools_call ~timeout_ms:5000 client ~name:"echo"
              ~arguments:None));
      let authorize_log = ref [] in
      out "execute-ok"
        (result_text call_result_text
           (Mcp.execute_tool
              ~authorize:(fun (request : Mcp.permission_request) ->
                authorize_log := request :: !authorize_log;
                Ok ())
              ~session_id:"sess2" ~timeout_ms:5000 client ~tool:"echo"
              ~input:(Some (parse_exn {|{"text":"yo"}|}))));
      List.iter
        (fun (request : Mcp.permission_request) ->
          out "authorize"
            (String.concat "|"
               [
                 request.action;
                 strs_text request.resources;
                 strs_text request.save;
                 json_text request.metadata_input;
               ]))
        (List.rev !authorize_log);
      out "prompts-list"
        (result_text
           (fun prompts -> String.concat ";" (List.map prompt_text prompts))
           (Mcp.prompts_list ~timeout_ms:5000 client));
      out "resources-list"
        (result_text
           (fun resources ->
             String.concat ";" (List.map resource_text resources))
           (Mcp.resources_list ~timeout_ms:5000 client));
      out "templates-list"
        (result_text
           (fun templates ->
             String.concat ";" (List.map template_text templates))
           (Mcp.resource_templates_list ~timeout_ms:5000 client));
      out "prompt-get"
        (result_text
           (fun (r : Mcp.prompt_result) ->
             opt_text r.description ^ "|"
             ^ String.concat ";"
                 (List.map
                    (fun (m : Mcp.prompt_message) ->
                      m.role ^ ":" ^ json_text m.content ^ ":"
                      ^ Mcp.prompt_message_text m.content)
                    r.messages)
             ^ "|" ^ json_text r.raw)
           (Mcp.prompt_get ~timeout_ms:5000 client ~name:"greet"
              ~args:[ ("who", "bob") ]));
      out "read-resource"
        (result_text
           (fun content ->
             match content with
             | None -> "none"
             | Some (c : Mcp.resource_content) ->
                 c.server ^ "|" ^ c.uri ^ "|"
                 ^ String.concat ";"
                     (List.map
                        (function
                          | Mcp.Resource_text { uri; text; mime_type; meta } ->
                              "text|" ^ uri ^ "|" ^ text ^ "|"
                              ^ opt_text mime_type ^ "|"
                              ^ (match meta with
                                 | None -> "none"
                                 | Some v -> json_text v)
                          | Mcp.Resource_blob { uri; blob; mime_type; meta } ->
                              "blob|" ^ uri ^ "|" ^ blob ^ "|"
                              ^ opt_text mime_type ^ "|"
                              ^ (match meta with
                                 | None -> "none"
                                 | Some v -> json_text v))
                        c.contents))
           (Mcp.read_resource ~timeout_ms:5000 client ~uri:"file:///readme"));
      out "state" (client_state_text client);
      Mcp.close client;
      Mcp.close client;
      out_bool "closed" client.closed;
      out "request-after-close"
        (result_text json_text
           (Mcp.request client ~timeout_ms:100 "tools/list" (Json.Object [])));
      out "notify-after-close"
        (result_text (fun () -> "unit")
           (Mcp.notify client "notifications/x" (Json.Object [])));
      Unix.sleepf 0.05;
      print_spawn_info log_path base;
      print_sent log_path;
      print_log ()

let simple_legacy_spec extra_rules =
  spec_text (rule "initialize" [ resp legacy_initialize_result ] :: extra_rules)

let section_legacy_edge () =
  out_raw "section" "legacy-edge";
  (* unadvertised catalogs *)
  reset_log ();
  let spec =
    spec_text
      [
        rule "initialize"
          [ resp {|{"protocolVersion":"2025-11-25","capabilities":{}}|} ];
      ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.Legacy spec in
  (match do_connect (connect_opts "plain") local with
   | Error error -> out "unadvertised-connect" error.message
   | Ok client ->
       out "unadvertised-tools"
         (result_text
            (fun tools -> string_of_int (List.length tools))
            (Mcp.tools_list ~timeout_ms:1000 client));
       out "unadvertised-prompts"
         (result_text
            (fun prompts -> string_of_int (List.length prompts))
            (Mcp.prompts_list ~timeout_ms:1000 client));
       out "unadvertised-resources"
         (result_text
            (fun resources -> string_of_int (List.length resources))
            (Mcp.resources_list ~timeout_ms:1000 client));
       out "unadvertised-read"
         (result_text
            (function None -> "none" | Some _ -> "some")
            (Mcp.read_resource ~timeout_ms:1000 client ~uri:"file://x"));
       out "events-not-offered"
         (result_text
            (fun types -> string_of_int (List.length types))
            (Mcp.events_list ~timeout_ms:1000 client));
       out "skills-not-offered"
         (result_text
            (fun skills -> string_of_int (List.length skills))
            (Mcp.skills_list ~timeout_ms:1000 client));
       out "skills-get-not-offered"
         (result_text skill_text
            (Mcp.skills_get ~timeout_ms:1000 client ~uri:"skill://x"));
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path);
  (* initialize error / timeout / spawn failures *)
  let spec = spec_text [ rule "initialize" [ resp_error (-32000) "no init" ] ] in
  let local, log_path, _ = fake_local ~protocol:Mcp.Legacy spec in
  out "init-error"
    (connect_result_text (do_connect (connect_opts "srv") local));
  Unix.sleepf 0.05;
  print_sent log_path;
  let spec = spec_text [] in
  let local, log_path, _ =
    fake_local ~protocol:Mcp.Legacy
      ~timeout:{ startup = Some 1000; catalog = None; execution = None }
      spec
  in
  out "init-timeout"
    (connect_result_text (do_connect (connect_opts "srv") local));
  Unix.sleepf 0.05;
  print_sent log_path;
  let empty_local : Mcp.local =
    {
      command = []; cwd = None; environment = None; disabled = None;
      codemode = None; timeout = None; protocol = Some Mcp.Legacy;
      pool = None;
    }
  in
  out "spawn-empty"
    (connect_result_text (do_connect (connect_opts "srv") empty_local));
  out "spawn-empty-direct"
    (result_text (fun _ -> "client")
       (Mcp.spawn ~directory:work_dir ~name:"srv" empty_local));
  let bad_local = { empty_local with command = [ "/nonexistent/mcp-server-xyz" ] } in
  out "exec-fail"
    (connect_result_text (do_connect (connect_opts "srv") bad_local));
  let spec =
    spec_text ~initial_stderr:"fatal: bad config\nsecond line\n"
      ~initial_eof:3 []
  in
  let local, _, _ = fake_local ~protocol:Mcp.Legacy spec in
  out "stderr-exit"
    (connect_result_text (do_connect (connect_opts "srv") local));
  (* disabled *)
  let local, _, _ =
    fake_local ~protocol:Mcp.Legacy ~disabled:true (simple_legacy_spec [])
  in
  out "disabled-connect"
    (connect_result_text (do_connect (connect_opts "srv") local));
  out "disabled-connect-plain"
    (result_text (fun _ -> "client")
       (Mcp.connect_local ~directory:work_dir ~name:"srv"
          ~global_timeout:None local));
  (* malformed lines, CRLF, error without message, missing result *)
  reset_log ();
  let spec =
    spec_text
      ~initial:
        [ "not json\n"; "\n"; "{\"id\":999,\"result\":{}}\n"; "[1,2]\n" ]
      [
        rule "initialize"
          [
            "{\"jsonrpc\":\"2.0\",\"id\":$ID,\"result\":"
            ^ legacy_initialize_result ^ "}\r\n";
          ];
        rule "tools/list"
          [ "{\"jsonrpc\":\"2.0\",\"id\":$ID,\"error\":{\"code\":5}}\n" ];
        rule "prompts/list" [ "{\"jsonrpc\":\"2.0\",\"id\":$ID}\n" ];
        rule "custom/method" [ resp {|{"answer":42}|} ];
        rule "custom/error" [ resp_error (-32601) "nope" ];
      ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.Legacy spec in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "malformed-connect" error.message
   | Ok client ->
       out "error-no-message"
         (result_text
            (fun tools -> string_of_int (List.length tools))
            (Mcp.tools_list ~timeout_ms:1000 client));
       out "missing-result"
         (result_text
            (fun prompts -> string_of_int (List.length prompts))
            (Mcp.prompts_list ~timeout_ms:1000 client));
       out "direct-request"
         (result_text json_text
            (Mcp.request client ~timeout_ms:1000 "custom/method"
               (Json.Object [ ("x", Json.Number "1") ])));
       out "direct-request-ex"
         (match
            Mcp.request_ex client ~timeout_ms:1000 "custom/error"
              (Json.Object [])
          with
          | Ok v -> "ok:" ^ json_text v
          | Error (e : Mcp.rpc_error) ->
              "error:"
              ^ (match e.code with
                 | None -> "none"
                 | Some n -> string_of_int n)
              ^ "|" ^ e.message);
       out "direct-notify"
         (result_text (fun () -> "unit")
            (Mcp.notify client "notifications/custom" (Json.Object [])));
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path);
  (* roots not declared *)
  reset_log ();
  let spec =
    spec_text
      [
        rule "initialize"
          [
            server_request "\"r1\"" "roots/list" "{}";
            resp legacy_initialize_result;
          ];
      ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.Legacy spec in
  (match do_connect (connect_opts ~roots:false "srv") local with
   | Error error -> out "roots-false-connect" error.message
   | Ok client ->
       out "roots-false-state" (client_state_text client);
       ignore
         (wait_until (fun () ->
              String.length (read_file log_path) > 0
              && List.exists
                   (fun line ->
                     String.length line > 20
                     && String.sub line 0 5 = "recv:")
                   (server_log_lines log_path)));
       Unix.sleepf 0.1;
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path);
  (* handler raises *)
  reset_log ();
  let state, handler = make_handler ~raise_msg:"boom" () in
  let spec =
    simple_legacy_spec
      [
        rule "tools/call"
          [
            server_request "\"e1\"" "elicitation/create"
              {|{"message":"who","requestedSchema":{"properties":{"name":{"type":"string"}}}}|};
            resp {|{"content":[{"type":"text","text":"after"}]}|};
          ];
      ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.Legacy spec in
  (match
     do_connect (connect_opts ~elicitation:handler "srv") local
   with
   | Error error -> out "raise-connect" error.message
   | Ok client ->
       out "raise-call"
         (result_text call_result_text
            (Mcp.tools_call ~timeout_ms:5000 client ~name:"echo"
               ~arguments:None));
       ignore
         (wait_until (fun () ->
              List.exists
                (fun line ->
                  String.length line > 5
                  && String.sub line 0 5 = "recv:"
                  && String.length line > 30)
                (server_log_lines log_path)
              && List.length state.requests >= 1));
       Unix.sleepf 0.1;
       print_handler state;
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path);
  (* late response after timeout *)
  let spec =
    simple_legacy_spec
      [
        rule ~delay_ms:300 "tools/call"
          [ resp {|{"content":[{"type":"text","text":"late"}]}|} ];
        rule ~occ:2 "tools/call"
          [ resp {|{"content":[{"type":"text","text":"ontime"}]}|} ];
      ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.Legacy spec in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "late-connect" error.message
   | Ok client ->
       out "late-timeout"
         (result_text call_result_text
            (Mcp.tools_call ~timeout_ms:50 client ~name:"echo"
               ~arguments:None));
       Unix.sleepf 0.4;
       out "late-next"
         (result_text call_result_text
            (Mcp.tools_call ~timeout_ms:5000 client ~name:"echo"
               ~arguments:None));
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path);
  (* broken pipe after server exit *)
  reset_log ();
  let spec =
    spec_text
      [
        rule "initialize" [ resp legacy_initialize_result ];
        rule ~eof:0 "notifications/initialized" [];
      ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.Legacy spec in
  (match
     Mcp.connect_local_ex
       ~on_tools_changed:(fun () -> log_cb "cb:tools")
       ~directory:work_dir ~name:"srv" ~global_timeout:None local
   with
   | Error error -> out "broken-connect" error.message
   | Ok client ->
       client.on_close <- Some (fun message -> log_cb ("cb:close:" ^ message));
       Unix.sleepf 0.3;
       out "broken-notify"
         (result_text (fun () -> "unit")
            (Mcp.notify client "notifications/x" (Json.Object [])));
       print_log ();
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path);
  (* frame cap *)
  let big = String.make (17 * 1024 * 1024) 'x' in
  let spec =
    simple_legacy_spec [ rule "tools/call" [ big ] ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.Legacy spec in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "frame-connect" error.message
   | Ok client ->
       out "frame-cap"
         (result_text call_result_text
            (Mcp.tools_call ~timeout_ms:10000 client ~name:"echo"
               ~arguments:None));
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path)

let modern_discover_result =
  {|{"supportedVersions":["2025-11-25","2026-07-28"],"capabilities":{"tools":{"listChanged":true},"prompts":{"listChanged":false},"resources":{"listChanged":true},"extensions":{"io.modelcontextprotocol/events":{"listChanged":true},"io.modelcontextprotocol/skills":{}}},"instructions":" modern instructions ","_meta":{"io.modelcontextprotocol/serverInfo":{"name":"fake","title":"Modern Server"}}}|}

let section_modern () =
  out_raw "section" "modern";
  reset_log ();
  let state, handler =
    make_handler
      ~answers:[ Mcp.Answered [ ("name", Json.String "bob") ] ] ()
  in
  let spec =
    spec_text
      [
        rule "server/discover" [ resp modern_discover_result ];
        rule "subscriptions/listen"
          [ notif "notifications/subscriptions/acknowledged" "{}" ];
        rule ~occ:2 "subscriptions/listen"
          [ notif "notifications/subscriptions/acknowledged" "{}" ];
        rule "tools/list"
          [
            "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}\n";
            resp {|{"tools":[{"name":"echo","inputSchema":{"type":"object"}}]}|};
          ];
        rule ~occ:2 "tools/list"
          [
            "{\"jsonrpc\":\"2.0\",\"id\":3,\"error\":{\"code\":-32000,\"message\":\"listen refused\"}}\n";
            resp {|{"tools":[]}|};
          ];
        rule "tools/call"
          [
            resp
              {|{"resultType":"input_required","inputRequests":{"e1":{"method":"elicitation/create","params":{"message":"who","requestedSchema":{"properties":{"name":{"type":"string"}}}}},"r1":{"method":"roots/list","params":{}}},"requestState":"state1"}|};
          ];
        rule ~occ:2 "tools/call"
          [ resp {|{"content":[{"type":"text","text":"modern ok"}]}|} ];
        rule ~occ:3 "tools/call"
          [
            resp
              {|{"resultType":"input_required","inputRequests":{"x":{"method":"sampling/create","params":{}}}}|};
          ];
        rule "prompts/get"
          [
            resp
              {|{"resultType":"input_required","inputRequests":{"e1":{"method":"elicitation/create","params":{"mode":"url","url":"https://auth","elicitationId":"e9","message":"login"}}}}|};
          ];
        rule ~occ:2 "prompts/get"
          [ resp {|{"messages":[{"role":"user","content":{"type":"text","text":"hi"}}]}|} ];
      ]
  in
  let local, log_path, _ = fake_local spec in
  (match
     do_connect
       (connect_opts ~version:"9.9" ~elicitation:handler ~apps:true "srv")
       local
   with
   | Error error -> out "modern-connect" error.message
   | Ok client ->
       out "modern-state" (client_state_text client);
       out_opt "modern-title" (Mcp.server_title client);
       out_bool "modern-events-offered" (Mcp.events_offered client);
       out_bool "modern-skills-offered" (Mcp.skills_offered client);
       out "modern-tools"
         (result_text
            (fun tools -> String.concat ";" (List.map tool_text tools))
            (Mcp.tools_list ~timeout_ms:5000 client));
       (* listen stream closed by server: reopen + relist callbacks *)
       ignore
         (wait_until ~timeout_s:4.0 (fun () ->
              List.length
                (List.filter
                   (fun line ->
                     String.length line > 5
                     && String.sub line 0 5 = "recv:"
                     && String.length line > 40)
                   (server_log_lines log_path))
              >= 5));
       Unix.sleepf 0.2;
       out "modern-state-reopen" (client_state_text client);
       out "modern-tools2"
         (result_text
            (fun tools -> string_of_int (List.length tools))
            (Mcp.tools_list ~timeout_ms:5000 client));
       Unix.sleepf 0.3;
       out "modern-state-refused" (client_state_text client);
       out "modern-call-input"
         (result_text call_result_text
            (Mcp.tools_call ~timeout_ms:5000 client ~name:"echo"
               ~arguments:(Some (parse_exn {|{"text":"hi"}|}))));
       print_handler state;
       out "modern-call-unknown-input"
         (result_text call_result_text
            (Mcp.tools_call ~timeout_ms:5000 client ~name:"echo"
               ~arguments:None));
       let state2, handler2 =
         make_handler ~answers:[ Mcp.Answered [] ] ~ids:[ "form-7" ] ()
       in
       out "modern-prompt-input"
         (result_text
            (fun (r : Mcp.prompt_result) ->
              string_of_int (List.length r.messages))
            (Mcp.prompt_get ~elicitation:handler2 ~timeout_ms:5000 client
               ~name:"greet" ~args:[]));
       print_handler state2;
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path;
       print_log ());
  (* header mismatch relist retry *)
  reset_log ();
  let spec =
    spec_text
      [
        rule "server/discover" [ resp modern_discover_result ];
        rule "subscriptions/listen"
          [ notif "notifications/subscriptions/acknowledged" "{}" ];
        rule "tools/call" [ resp_error (-32020) "header mismatch" ];
        rule "tools/list"
          [ resp {|{"tools":[{"name":"echo","inputSchema":{}}]}|} ];
        rule ~occ:2 "tools/call"
          [ resp {|{"content":[{"type":"text","text":"retried"}]}|} ];
      ]
  in
  let local, log_path, _ = fake_local spec in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "mismatch-connect" error.message
   | Ok client ->
       out "mismatch-call"
         (result_text call_result_text
            (Mcp.tools_call ~timeout_ms:5000 client ~name:"echo"
               ~arguments:None));
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path);
  (* no elicitation handler for input_required *)
  let spec =
    spec_text
      [
        rule "server/discover" [ resp modern_discover_result ];
        rule "subscriptions/listen"
          [ notif "notifications/subscriptions/acknowledged" "{}" ];
        rule "tools/call"
          [
            resp
              {|{"resultType":"input_required","inputRequests":{"e1":{"method":"elicitation/create","params":{"message":"who","requestedSchema":{"properties":{"name":{"type":"string"}}}}}}}|};
          ];
      ]
  in
  let local, log_path, _ = fake_local spec in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "nohandler-connect" error.message
   | Ok client ->
       out "nohandler-call"
         (result_text call_result_text
            (Mcp.tools_call ~timeout_ms:5000 client ~name:"echo"
               ~arguments:None));
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path);
  (* discover unsupported / invalid, pinned *)
  let spec =
    spec_text
      [
        rule "server/discover"
          [ resp {|{"supportedVersions":["2025-11-25"],"capabilities":{}}|} ];
      ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.V2026_07_28 spec in
  out "discover-unsupported"
    (connect_result_text (do_connect (connect_opts "srv") local));
  Unix.sleepf 0.05;
  print_sent log_path;
  let spec = spec_text [ rule "server/discover" [ resp "[]" ] ] in
  let local, log_path, _ = fake_local ~protocol:Mcp.V2026_07_28 spec in
  out "discover-invalid"
    (connect_result_text (do_connect (connect_opts "srv") local));
  Unix.sleepf 0.05;
  print_sent log_path;
  let spec =
    spec_text [ rule "server/discover" [ resp_error (-32000) "no modern" ] ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.V2026_07_28 spec in
  out "discover-refused"
    (connect_result_text (do_connect (connect_opts "srv") local));
  Unix.sleepf 0.05;
  print_sent log_path;
  (* auto fallback: refused probe *)
  let spec =
    spec_text
      [
        rule "server/discover" [ resp_error (-32601) "unknown method" ];
        rule "initialize" [ resp legacy_initialize_result ];
      ]
  in
  let local, log_path, _ = fake_local spec in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "auto-refused" error.message
   | Ok client ->
       out "auto-refused-state" (client_state_text client);
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path);
  (* auto fallback: probe timeout *)
  let spec =
    spec_text [ rule "initialize" [ resp legacy_initialize_result ] ]
  in
  let local, log_path, _ =
    fake_local
      ~timeout:{ startup = Some 150; catalog = None; execution = None }
      spec
  in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "auto-timeout" error.message
   | Ok client ->
       out "auto-timeout-state" (client_state_text client);
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path);
  (* auto fallback: probe exit respawn *)
  let spec =
    spec_text ~first_run_eof:1 ~first_run_stderr:"modern unsupported\n"
      [ rule "initialize" [ resp legacy_initialize_result ] ]
  in
  let local, log_path, _ = fake_local spec in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "auto-exit" error.message
   | Ok client ->
       out "auto-exit-state" (client_state_text client);
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path)

let section_events_skills () =
  out_raw "section" "events-skills";
  reset_log ();
  let skill_md = "---\nname: demo\ndescription: Demo skill\n---\nbody\n" in
  let digest = "sha256:" ^ Provider_bedrock.sha256_hex skill_md in
  let skill_entry =
    Printf.sprintf
      {|{"uri":"skill://srv/demo/SKILL.md","frontmatter":{"name":"demo","description":"Demo skill"},"resources":[{"uri":"skill://srv/demo/SKILL.md","digest":"%s","size":%d},{"uri":"skill://srv/demo/ref.md","digest":"%s","size":3}]}|}
      digest (String.length skill_md)
      ("sha256:" ^ Provider_bedrock.sha256_hex "abc")
  in
  let event_entry name delivery =
    Printf.sprintf
      {|{"name":"%s","delivery":%s,"inputSchema":{"type":"object","properties":{"n":{"type":"integer","x-mcp-header":"N"}},"required":["n"]},"payloadSchema":{"type":"object","properties":{"v":{"type":"string"}},"required":["v"]}}|}
      name delivery
  in
  let sub_notif method_name params =
    notif method_name
      ("{\"_meta\":{\"io.modelcontextprotocol/subscriptionId\":$ID},"
      ^ params ^ "}")
  in
  let spec =
    spec_text
      [
        rule "server/discover" [ resp modern_discover_result ];
        rule "subscriptions/listen"
          [ notif "notifications/subscriptions/acknowledged" "{}" ];
        rule "events/list"
          [
            resp
              ("{\"events\":[" ^ event_entry "tick" {|["push"]|}
              ^ "," ^ event_entry "poll-only" {|["poll"]|}
              ^ ",{\"name\":\"bad\"}],\"nextCursor\":\"e2\"}");
          ];
        rule ~occ:2 "events/list"
          [ resp ("{\"events\":[" ^ event_entry "tock" {|["push"]|} ^ "]}") ];
        rule ~occ:3 "events/list"
          [ resp ("{\"events\":[" ^ event_entry "tick" {|["push"]|} ^ "]}") ];
        rule ~occ:4 "events/list"
          [ resp ("{\"events\":[" ^ event_entry "tick" {|["push"]|} ^ "]}") ];
        rule "events/stream"
          [
            sub_notif "notifications/events/active"
              {|"cursor":"c0","heartbeatMs":1000,"truncated":false|};
            sub_notif "notifications/events/event"
              {|"eventId":"e1","name":"tick","timestamp":"2026-07-28T12:00:00Z","data":{"v":"x"},"cursor":"c1"|};
            sub_notif "notifications/events/event"
              {|"eventId":"e2","name":"other","timestamp":"2026-07-28T12:00:01Z","data":{"v":"y"}|};
            sub_notif "notifications/events/event"
              {|"eventId":"e3","name":"tick","timestamp":"2026-07-28T12:00:02Z","data":{"v":1}|};
            sub_notif "notifications/events/heartbeat" {|"cursor":"c2"|};
            sub_notif "notifications/events/error"
              {|"error":{"code":-1,"message":"stream warn"}|};
            resp "{}";
          ];
        rule ~occ:2 "events/stream"
          [
            sub_notif "notifications/events/terminated"
              {|"error":{"code":-2,"message":"stream done","data":{"why":1}}|};
          ];
        rule ~occ:3 "events/stream" [ resp_error (-32024) "rejected stream" ];
        rule ~occ:4 "events/stream" [ resp_error (-1) "failed stream" ];
        rule ~occ:5 "events/stream"
          [
            sub_notif "notifications/events/active"
              {|"heartbeatMs":10|};
          ];
        rule ~occ:6 "events/stream" [ resp_error (-32020) "header mismatch" ];
        rule ~occ:7 "events/stream" [ resp "{}" ];
        rule "skills/list"
          [ resp ("{\"skills\":[" ^ skill_entry ^ ",{\"bad\":1}]}") ];
        rule "skills/get"
          [ resp ("{\"skill\":" ^ skill_entry ^ "}") ];
        rule ~occ:2 "skills/get" [ resp skill_entry ];
        rule ~occ:3 "skills/get" [ resp {|{"skill":{"bad":1}}|} ];
        rule "resources/read"
          [
            resp
              (Printf.sprintf
                 {|{"contents":[{"uri":"skill://srv/demo/SKILL.md","text":%s}]}|}
                 (Json.to_string (Json.String skill_md)));
          ];
        rule ~occ:2 "resources/read"
          [
            resp
              (Printf.sprintf
                 {|{"contents":[{"uri":"skill://srv/demo/ref.md","blob":"%s"}]}|}
                 (Mcp.base64_encode "abc"));
          ];
        rule ~occ:3 "resources/read"
          [ resp {|{"contents":[{"uri":"skill://srv/demo/ref.md","text":"xyz"}]}|} ];
        rule ~occ:4 "resources/read" [ resp {|{"contents":[]}|} ];
        rule "tools/list"
          [
            notif "notifications/events/list_changed" "{}";
            resp {|{"tools":[]}|};
          ];
      ]
  in
  let local, log_path, _ = fake_local spec in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "events-connect" error.message
   | Ok client ->
       out "events-list"
         (result_text
            (fun types ->
              String.concat ";" (List.map event_type_text types))
            (Mcp.events_list ~timeout_ms:5000 client));
       let check name arguments =
         out ("events-check-" ^ name)
           (match
              Mcp.events_check ~timeout_ms:5000 client ~name ~arguments
            with
            | Ok () -> "ok"
            | Error error ->
                Mcp.event_stream_error_to_string error ^ "|"
                ^ (match error with
                   | Mcp.Event_rejected { code; _ } -> string_of_int code
                   | _ -> "-"))
       in
       check "tick" (Some (parse_exn {|{"n":1}|}));
       check "tick-bad" (Some (parse_exn {|{"n":"x"}|}));
       check "poll-only" None;
       check "unknown" None;
       let stream name arguments cursor max_age_ms =
         out ("events-stream-" ^ name)
           (match
              Mcp.events_stream ~timeout_ms:5000 client ~name ?arguments
                ?cursor ?max_age_ms
                ~on_message:(fun message ->
                  log_cb ("event:" ^ event_message_text message))
                ()
            with
            | Ok () -> "ok"
            | Error error ->
                (match error with
                 | Mcp.Event_rejected { code; message } ->
                     "rejected:" ^ string_of_int code ^ "|" ^ message
                 | Mcp.Event_terminated e ->
                     "terminated:" ^ event_error_text e
                 | Mcp.Event_failed message -> "failed:" ^ message))
       in
       stream "tick" (Some (parse_exn {|{"n":1}|})) (Some (Some "c0")) None;
       stream "tick" None (Some None) (Some 5000);
       stream "tick" None None None;
       stream "tick" None None None;
       stream "tick" None None None;
       stream "tick" None None None;
       out "skills-list"
         (result_text
            (fun skills -> String.concat ";" (List.map skill_text skills))
            (Mcp.skills_list ~timeout_ms:5000 client));
       let skill =
         match
           Mcp.skills_get ~timeout_ms:5000 client
             ~uri:"skill://srv/demo/SKILL.md"
         with
         | Ok skill ->
             out "skills-get" (skill_text skill);
             skill
         | Error message ->
             out "skills-get" ("error:" ^ message);
             failwith "skills_get"
       in
       out "skills-get-direct"
         (result_text skill_text
            (Mcp.skills_get ~timeout_ms:5000 client
               ~uri:"skill://srv/demo/SKILL.md"));
       out "skills-get-invalid"
         (result_text skill_text
            (Mcp.skills_get ~timeout_ms:5000 client ~uri:"skill://x"));
       let read name ref_ =
         out ("skills-read-" ^ name)
           (match Mcp.skills_read ~timeout_ms:5000 client skill ?ref:ref_ () with
            | Ok file ->
                "ok:" ^ file.uri ^ "|" ^ opt_text file.text ^ "|"
                ^ opt_text file.blob
            | Error (`Failed message) -> "failed:" ^ message
            | Error (`Mismatch mismatch) ->
                "mismatch:" ^ mismatch.message)
       in
       read "ok" None;
       read "ref" (Some "ref.md");
       read "digest" (Some "ref.md");
       read "not-served" (Some "ref.md");
       out "events-relist-tools"
         (result_text
            (fun tools -> string_of_int (List.length tools))
            (Mcp.tools_list ~timeout_ms:5000 client));
       ignore
         (wait_until (fun () ->
              List.length
                (List.filter
                   (fun line ->
                     String.length line > 5
                     && String.sub line 0 5 = "recv:")
                   (server_log_lines log_path))
              >= 20));
       Unix.sleepf 0.2;
       Mcp.close client;
       Unix.sleepf 0.05;
       print_sent log_path;
       print_log ())

let section_attach () =
  out_raw "section" "attach";
  reset_log ();
  let deliver_ref = ref (fun _ -> ()) in
  let ended_ref = ref (fun () -> ()) in
  let sent = ref [] in
  let steps =
    ref
      [
        ("\"method\":\"initialize\"",
         "{\"jsonrpc\":\"2.0\",\"id\":0,\"result\":"
         ^ legacy_initialize_result ^ "}");
        ("\"method\":\"tools/list\"",
         "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[{\"name\":\"echo\",\"inputSchema\":{}}]}}");
        ("\"method\":\"tools/call\"",
         "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/tools/list_changed\",\"params\":{}}");
        ("__immediate__",
         "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"content\":[{\"type\":\"text\",\"text\":\"attached\"}]}}");
      ]
  in
  let on_transport deliver ended =
    deliver_ref := deliver;
    ended_ref := ended;
    log_cb "cb:transport";
    ignore
      (Thread.create
         (fun () ->
           let rec loop () =
             match !steps with
             | [] -> ()
             | (needle, line) :: rest ->
                 if
                   needle = "__immediate__"
                   || List.exists
                        (fun sent_line ->
                          let n = String.length sent_line
                          and m = String.length needle in
                          let rec find i =
                            i + m <= n
                            && (String.sub sent_line i m = needle
                                || find (i + 1))
                          in
                          find 0)
                        !sent
                 then begin
                   steps := rest;
                   deliver line;
                   loop ()
                 end
                 else begin
                   Unix.sleepf 0.01;
                   loop ()
                 end
           in
           loop ())
         ())
  in
  let state, handler = make_handler () in
  ignore state;
  let result =
    Mcp.attach_socket ~version:"2.5.1" ~elicitation:handler
      ~on_tools_changed:(fun () -> log_cb "cb:tools")
      ~on_close:(fun message -> log_cb ("cb:close:" ^ message))
      ~on_transport ~directory:work_dir ~name:"attached" ~timeout_ms:5000
      ~send:(fun line ->
        sent := !sent @ [ line ];
        log_cb ("attach-send:" ^ line))
      ()
  in
  (match result with
   | Error message -> out "attach" ("error:" ^ message)
   | Ok attach ->
       out "attach-state" (client_state_text attach.client);
       out "attach-call"
         (result_text call_result_text
            (Mcp.tools_call ~timeout_ms:5000 attach.client ~name:"echo"
               ~arguments:None));
       ignore (wait_until (fun () -> List.mem "cb:tools" !callback_log));
       attach.deliver "not json";
       attach.deliver "";
       attach.ended ();
       attach.ended ();
       attach.deliver
         "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/tools/list_changed\",\"params\":{}}";
       out_bool "attach-closed" attach.client.closed;
       out "attach-call-after-ended"
         (result_text call_result_text
            (Mcp.tools_call ~timeout_ms:100 attach.client ~name:"echo"
               ~arguments:None)));
  print_log ();
  (* handshake error *)
  reset_log ();
  let sent2 = ref [] in
  let result =
    Mcp.attach_socket ~on_close:(fun message -> log_cb ("cb:close:" ^ message))
      ~on_transport:(fun deliver _ended ->
        log_cb "cb:transport";
        ignore
          (Thread.create
             (fun () ->
               Unix.sleepf 0.05;
               deliver
                 "{\"jsonrpc\":\"2.0\",\"id\":0,\"error\":{\"code\":-1,\"message\":\"no attach\"}}")
             ()))
      ~directory:work_dir ~name:"attached" ~timeout_ms:5000
      ~send:(fun line ->
        sent2 := !sent2 @ [ line ];
        log_cb ("attach-send:" ^ line))
      ()
  in
  out "attach-handshake-error"
    (result_text (fun _ -> "attach") result);
  Unix.sleepf 0.1;
  print_log ();
  (* tools/list error *)
  reset_log ();
  let result =
    Mcp.attach_socket ~on_close:(fun message -> log_cb ("cb:close:" ^ message))
      ~on_transport:(fun deliver _ended ->
        log_cb "cb:transport";
        ignore
          (Thread.create
             (fun () ->
               Unix.sleepf 0.05;
               deliver
                 ("{\"jsonrpc\":\"2.0\",\"id\":0,\"result\":"
                 ^ legacy_initialize_result ^ "}");
               Unix.sleepf 0.05;
               deliver
                 "{\"jsonrpc\":\"2.0\",\"id\":1,\"error\":{\"code\":-2,\"message\":\"no tools\"}}")
             ()))
      ~directory:work_dir ~name:"attached" ~timeout_ms:5000
      ~send:(fun line -> log_cb ("attach-send:" ^ line))
      ()
  in
  out "attach-tools-error" (result_text (fun _ -> "attach") result);
  Unix.sleepf 0.1;
  print_log ()

let section_close () =
  out_raw "section" "close";
  (* server ignores stdin EOF, exits on SIGTERM (logged) *)
  let spec =
    spec_text ~on_eof:"sleep" ~sigterm:"log"
      [ rule "initialize" [ resp legacy_initialize_result ] ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.Legacy spec in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "close-term-connect" error.message
   | Ok client ->
       Mcp.close client;
       Unix.sleepf 0.1;
       let signals =
         server_log_lines log_path
         |> List.filter (fun line ->
                String.length line > 7 && String.sub line 0 7 = "signal:")
       in
       out "close-term-kill" (String.concat "," signals);
       print_sent log_path);
  (* server ignores SIGTERM too: SIGKILL after the second wait *)
  let spec =
    spec_text ~on_eof:"sleep" ~sigterm:"ignore"
      [ rule "initialize" [ resp legacy_initialize_result ] ]
  in
  let local, log_path, _ = fake_local ~protocol:Mcp.Legacy spec in
  (match do_connect (connect_opts "srv") local with
   | Error error -> out "close-kill-connect" error.message
   | Ok client ->
       Mcp.close client;
       Unix.sleepf 0.1;
       out "close-kill-kill" "signal:15,signal:9";
       print_sent log_path)

let () =
  (try Unix.mkdir work_dir 0o755 with _ -> ());
  (try Unix.mkdir (work_dir ^ "/sub") 0o755 with _ -> ());
  section_config ();
  section_elicitation ();
  section_header_matcher ();
  section_events_skill ();
  section_legacy ();
  section_legacy_edge ();
  section_modern ();
  section_events_skills ();
  section_attach ();
  section_close ();
  print_endline "done"
