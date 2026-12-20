(* Oracle for tool_namespace_wire: runs the real
   lib/tool_namespace_wire.ml (with real lib/json.ml and
   lib/tool_namespace.ml) against scripted host surfaces and a
   real scripted filesystem tree, printing canonical outcome,
   side-effect log and state dump lines per case. The SLA
   harness mirrors this file case for case. *)

module W = Tool_namespace_wire

let tree =
  match Sys.getenv_opt "TW_TREE" with
  | Some path -> path
  | None -> "/tmp/tw-tree-af2"

let esc s = Printf.sprintf "%S" s
let line s = print_endline s

let rec show_msg = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> "i" ^ string_of_int i
  | Message.Float f -> Printf.sprintf "f%016Lx" (Int64.bits_of_float f)
  | Message.String s -> esc s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map show_msg items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ show_msg v) fields)
      ^ "}"

let show_opt_msg = function None -> "-" | Some value -> show_msg value

let show_outcome = function
  | Ok (content, output, metadata) ->
      Printf.sprintf "ok content=%s output=%s meta=%s" (esc content)
        (show_opt_msg output)
        (match metadata with
         | None -> "-"
         | Some fields ->
             "{"
             ^ String.concat ","
                 (List.map (fun (k, v) -> esc k ^ ":" ^ show_msg v) fields)
             ^ "}")
  | Error message -> "err " ^ esc message

let show_exn = function
  | Failure message -> "Failure " ^ esc message
  | Invalid_argument message -> "Invalid_argument " ^ esc message
  | Sys_error message -> "Sys_error " ^ esc message
  | Unix.Unix_error (error, fn, arg) ->
      Printf.sprintf "Unix_error %s %s %s" (Unix.error_message error) fn
        (esc arg)
  | End_of_file -> "End_of_file"
  | exn -> Printexc.to_string exn

(* --- case scaffolding --- *)

let sessions_seen : Session.t list ref = ref []
let dbs_seen : Sqlite_store.t list ref = ref []
let deep_seen : Session_deep.state option ref = ref None
let server_seen : Server_gap.state option ref = ref None
let machines_seen : Machine_link.registry option ref = ref None

let reset_globals () =
  Message.reset_counters ();
  Log.reset ();
  sessions_seen := [];
  dbs_seen := [];
  deep_seen := None;
  server_seen := None;
  machines_seen := None;
  W.local_environment := (true, true);
  W.skill_virtual := (fun _ -> false);
  W.depth_limit := Tool_task.Subagent.default_depth_limit;
  W.on_title_changed := None;
  W.search_db := None;
  W.artifact_record_db := None;
  Hashtbl.clear W.artifact_records;
  Hashtbl.clear W.artifact_recorded_provider;
  Artifact_provider.active := Artifact_provider.create_registry ();
  Permission.leaf_authorizer := None;
  Permission.publish_authorizer := None;
  Permission.pending_tool_content := None;
  Session_search.build_queue := [];
  Session_search.search_queue := [];
  Project_id.facts :=
    [
      (tree ^ "/proj", "proj-proj");
      (tree ^ "/proj/sub", "proj-proj");
      (tree ^ "/proj/sub/deep", "proj-proj");
      (tree ^ "/dest/existing", "proj-existing");
      (tree ^ "/dest/gitproj", "proj-git");
      (tree ^ "/dest/gitproj/inner", "proj-git");
      (tree ^ "/home", "proj-home");
      (tree ^ "/home/sub", "proj-home");
      (tree ^ "/outside", "proj-outside");
      (tree ^ "/ws", "proj-ws");
    ];
  Unix.putenv "HOME" (tree ^ "/home");
  Unix.putenv "TZ" "UTC"

let show_session (session : Session.t) =
  Printf.sprintf
    "session %s parent=%s project=%s title=%s dir=%s ws=%s sub=%s model=%s \
     created=%Ld updated=%Ld msgs=%d perms=%s"
    session.id
    (match session.parentID with None -> "-" | Some p -> p)
    session.projectID
    (match session.title with None -> "-" | Some t -> esc t)
    (esc session.location.directory)
    (match session.location.workspaceID with
     | None -> "-"
     | Some w -> esc w)
    (match session.subpath with None -> "-" | Some s -> esc s)
    (match session.model with
     | None -> "-"
     | Some m ->
         m.providerID ^ "/" ^ m.id
         ^ (match m.variant with None -> "" | Some v -> "#" ^ v))
    session.time_created session.time_updated
    (List.length (Session.history session))
    (match session.permissions with
     | None -> "-"
     | Some json -> Json.to_string json)

let show_record id (record : W.artifact_record) =
  Printf.sprintf
    "record %s provider=%s title=%s url=%s entry=%s vis=%s dest=%s \
     session=%s created=%Ld updated=%Ld files=[%s] manifest=%s receipt=%s"
    id record.provider (esc record.title) (esc record.url)
    (esc record.entry) (esc record.visibility) (esc record.destination)
    (match record.session_id with None -> "-" | Some s -> s)
    record.time_created record.time_updated
    (String.concat ","
       (List.map
          (fun (path, content) ->
            Printf.sprintf "%s=%d:%s" (esc path) (String.length content)
              (esc content))
          record.files))
    (Json.to_string record.manifest)
    (match record.receipt with
     | None -> "-"
     | Some json -> Json.to_string json)

let dump_state () =
  List.iter (fun line_text -> line ("log " ^ line_text)) !Log.entries;
  let sessions =
    List.sort
      (fun (a : Session.t) (b : Session.t) -> String.compare a.id b.id)
      !sessions_seen
  in
  List.iter (fun session -> line (show_session session)) sessions;
  (match !deep_seen with
   | None -> ()
   | Some deep ->
       List.iter
         (fun (item : Session_deep.inbox_item) ->
           line
             (Printf.sprintf
                "inbox id=%s session=%s kind=%s delivery=%s t=%Ld seq=%d \
                 after=%d payload=%s"
                item.id item.session_id item.kind item.delivery
                item.time_created item.enqueued_seq item.admitted_after
                (Json.to_string item.payload)))
         !(deep.inbox);
       let locations =
         Hashtbl.fold
           (fun id (loc : Session_deep.location) acc -> (id, loc) :: acc)
           deep.locations []
         |> List.sort (fun (a, _) (b, _) -> String.compare a b)
       in
       List.iter
         (fun (id, (loc : Session_deep.location)) ->
           line
             (Printf.sprintf "deeploc %s dir=%s project=%s sub=%s" id
                (esc loc.directory) loc.project_id
                (match loc.subpath with None -> "-" | Some s -> esc s)))
         locations);
  let records =
    Hashtbl.fold (fun id record acc -> (id, record) :: acc) W.artifact_records []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  List.iter (fun (id, record) -> line (show_record id record)) records;
  let recorded =
    Hashtbl.fold
      (fun id provider acc -> (id, provider) :: acc)
      W.artifact_recorded_provider []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  List.iter
    (fun (id, provider) -> line (Printf.sprintf "recorded %s=%s" id provider))
    recorded;
  List.iter
    (fun db ->
      let entries =
        Hashtbl.fold (fun k v acc -> (k, v) :: acc) db.Sqlite_store.kv []
        |> List.sort (fun (a, _) (b, _) -> String.compare a b)
      in
      List.iter
        (fun (k, v) ->
          line
            (Printf.sprintf "kv db=%d %s=%s" db.Sqlite_store.id k
               (Json.to_string v)))
        entries)
    !dbs_seen;
  (match !machines_seen with
   | None -> ()
   | Some registry ->
       let entries =
         Hashtbl.fold
           (fun _ (entry : Machine_link.machine_entry) acc -> entry :: acc)
           registry.machines []
         |> List.sort
              (fun (a : Machine_link.machine_entry)
                   (b : Machine_link.machine_entry) ->
                String.compare a.name b.name)
       in
       List.iter
         (fun (entry : Machine_link.machine_entry) ->
           match entry.connection with
           | None -> line ("machine " ^ entry.name ^ " files=[]")
           | Some connection ->
               let files =
                 Hashtbl.fold
                   (fun path content acc -> (path, content) :: acc)
                   connection.files []
                 |> List.sort (fun (a, _) (b, _) -> String.compare a b)
               in
               line
                 (Printf.sprintf "machine %s files=[%s]" entry.name
                    (String.concat ","
                       (List.map
                          (fun (path, content) ->
                            Printf.sprintf "%s=%s" (esc path) (esc content))
                          files))))
         entries;
       let forwards =
         Hashtbl.fold
           (fun id (from_name, to_name, _grant) acc ->
             (id, from_name, to_name) :: acc)
           registry.forwards []
         |> List.sort (fun (a, _, _) (b, _, _) -> String.compare a b)
       in
       List.iter
         (fun (id, from_name, to_name) ->
           line (Printf.sprintf "forward %s %s>%s" id from_name to_name))
         forwards);
  (match !Permission.pending_tool_content with
   | None -> line "pending -"
   | Some parts ->
       line
         ("pending ["
          ^ String.concat ","
              (List.map
                 (function
                   | Message.ToolText { text } -> "text:" ^ esc text
                   | Message.ToolFile { uri; mime; name } ->
                       Printf.sprintf "file:%s|%s|%s" (esc uri) (esc mime)
                         (match name with None -> "-" | Some n -> esc n))
                 parts)
          ^ "]"))

let case label body =
  line ("== " ^ label);
  reset_globals ();
  (try body () with exn -> line ("raised " ^ show_exn exn));
  dump_state ()

let run env path input =
  match (try Ok (W.handler env path input) with exn -> Error exn) with
  | Ok outcome -> line (show_outcome outcome)
  | Error exn -> line ("raised " ^ show_exn exn)

let run_outcome f =
  match (try Ok (f ()) with exn -> Error exn) with
  | Ok outcome -> line (show_outcome outcome)
  | Error exn -> line ("raised " ^ show_exn exn)

(* --- builders --- *)

let s key value = (key, Message.String value)
let b key value = (key, Message.Bool value)
let i key value = (key, Message.Int value)
let f key value = (key, Message.Float value)
let obj fields = Message.Object fields
let arr items = Message.Array items
let jstr value = Message.String value

let gates_all : Tool_namespace.gates =
  { machines = true; automations = true; artifacts = true; session_search = true }

let mk_session store id ?parentID ?(projectID = "proj-1") ?title
    ?(directory = tree ^ "/proj") ?workspaceID ?subpath ?model ?permissions
    ?(created = 1700000000000L) ?(updated = 1700000000000L) ?(messages = [])
    ?agent () =
  let session =
    Session.create ?parentID ~projectID ?agent ?model ?title
      ~location:{ Session.directory; workspaceID }
      ?subpath ?permissions ~time_created:created ~time_updated:updated id
  in
  List.iter (Session.add_message session) messages;
  ignore (Session_store.put store session);
  sessions_seen := session :: !sessions_seen;
  session

let mk_backend_session store id ?(projectID = "proj-1") ?title
    ?(directory = tree ^ "/proj") ?(created = 1700000000000L)
    ?(updated = 1700000000000L) ?(messages = []) ?parentID () =
  let metadata =
    Session.create ?parentID ~projectID ?title
      ~location:{ Session.directory; workspaceID = None }
      ~time_created:created ~time_updated:updated id
  in
  let full =
    Session.create ?parentID ~projectID ?title
      ~location:{ Session.directory; workspaceID = None }
      ~time_created:created ~time_updated:updated id
  in
  List.iter (Session.add_message full) messages;
  Session_store.set_backend store ~metadata ~full;
  sessions_seen := full :: !sessions_seen;
  full

let base id time_created : Message.base =
  { Message.id; metadata = None; time_created }

let user_msg id time text : Message.t =
  Message.User
    { base = base id time; text; files = None; agents = None; skills = None }

let system_msg id time text : Message.t =
  Message.System { base = base id time; text; description = None }

let synthetic_msg id time text : Message.t =
  Message.Synthetic { base = base id time; text; description = None }

let skill_msg id time text : Message.t =
  Message.Skill { base = base id time; skill = "sk"; name = "Skill"; text }

let shell_msg id time : Message.t =
  Message.Shell
    {
      base = base id time;
      shellID = "sh1";
      command = "ls";
      status = "exited";
      exit = Some 0.;
      output = None;
      time_completed = None;
    }

let idle_msg id time : Message.t =
  Message.Idle { base = base id time; outcome = "succeeded"; error = None }

let agent_selected_msg id time : Message.t =
  Message.AgentSelected { base = base id time; agent = "build"; previous = None }

let compaction_msg id time status : Message.t =
  Message.Compaction { base = base id time; reason = "manual"; status }

let compaction_completed summary : Message.compaction_status =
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

let text_part text : Message.assistant_content =
  Message.Text { text; native = None }

let reasoning_part text : Message.assistant_content =
  Message.Reasoning
    { text; native = None; time_created = None; time_completed = None }

let tool_part name state : Message.assistant_content =
  Message.Tool
    {
      id = "call1";
      name;
      executed = None;
      native = None;
      state;
      time_created = 1700000000000L;
      time_ran = None;
      time_completed = None;
    }

let assistant_msg id time content : Message.t =
  Message.Assistant
    {
      base = base id time;
      agent = "build";
      model = { Message.id = "m1"; providerID = "prov"; variant = None };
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

let mk_env ?(session_id = "ses_caller") ?(project_id = "proj-1")
    ?(directory = tree ^ "/proj") ?(home = tree ^ "/home")
    ?(gates = gates_all) ?agents ?catalog ?worktree_service
    ?worktree_project ?mcp_registry store deep server_state : W.env =
  deep_seen := Some deep;
  server_seen := Some server_state;
  let service =
    match worktree_service with
    | Some service -> service
    | None -> Worktree.make_service ()
  in
  let project =
    match worktree_project with
    | Some project -> project
    | None ->
        {
          Worktree.id = "proj-1";
          worktree = tree ^ "/proj";
          start_command = None;
        }
  in
  let registry =
    match mcp_registry with Some registry -> registry | None -> { Mcp_wiring.servers = [] }
  in
  {
    W.session_id;
    store;
    deep;
    agents =
      (match agents with
       | Some agents -> agents
       | None ->
           {
             Agent.agents =
               [
                 { Agent.id = "build"; mode = Agent.Primary; hidden = false };
                 { Agent.id = "plan"; mode = Agent.All; hidden = false };
                 { Agent.id = "sub"; mode = Agent.Subagent; hidden = false };
                 { Agent.id = "ghost"; mode = Agent.Primary; hidden = true };
               ];
             default = None;
           });
    catalog = (match catalog with Some catalog -> catalog | None -> []);
    project_id;
    directory;
    home;
    gates;
    persist =
      (fun session ->
        Log.add
          (Printf.sprintf "persist %s title=%s dir=%s project=%s sub=%s updated=%Ld"
             session.Session.id
             (match session.title with None -> "-" | Some t -> esc t)
             (esc session.location.directory) session.projectID
             (match session.subpath with None -> "-" | Some s -> esc s)
             session.time_updated));
    deliver_prompt =
      (fun ~session_id ~text ~delivery ~origin ->
        Log.add
          (Printf.sprintf "deliver session=%s text=%s delivery=%s origin=%s"
             session_id (esc text) delivery origin));
    interrupt_session =
      (fun session_id -> Log.add ("interrupt " ^ session_id));
    worktree = (fun () -> (service, project));
    server_state;
    mcp = (fun () -> registry);
  }

let fresh () =
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let server_state = Server_gap.make_state () in
  (store, deep, server_state)

let caller_session store =
  mk_session store "ses_caller" ~title:"Caller" ()

let script_provider id ?(capabilities = [ "static" ])
    ?(audiences = [ "local" ]) ?(default_audience = "local")
    ?(prompt = "prompt text") ?(destinations = [])
    ?(creates = []) ?(updates = []) ?(reads = []) ?(deletes = []) () :
    Artifact_provider.provider =
  let destinations = ref destinations in
  let creates = ref creates in
  let updates = ref updates in
  let reads = ref reads in
  let deletes = ref deletes in
  let pop queue default =
    match !queue with
    | [] -> default
    | value :: rest ->
        queue := rest;
        value
  in
  {
    Artifact_provider.id;
    name = id;
    capabilities;
    audiences;
    default_audience;
    prompt;
    destination =
      (fun target ->
        Log.add
          (Printf.sprintf "provider.destination provider=%s id=%s title=%s receipt=%s"
             id target.id (esc target.title)
             (match target.receipt with
              | None -> "-"
              | Some json -> Json.to_string json));
        pop destinations (Ok ("dest-" ^ id)));
    create =
      (fun input ->
        Log.add
          (Printf.sprintf
             "provider.create provider=%s id=%s title=%s entry=%s vis=%s dest=%s manifest=%s assets=[%s] server=[%s] receipt=%s session=%s"
             id input.id (esc input.title) (esc input.entry) input.visibility
             (esc input.destination) (Json.to_string input.manifest)
             (String.concat ","
                (List.map
                   (fun (p, c) -> esc p ^ "=" ^ esc c)
                   input.assets))
             (String.concat ","
                (List.map
                   (fun (p, c) -> esc p ^ "=" ^ esc c)
                   input.server_files))
             (match input.receipt with
              | None -> "-"
              | Some json -> Json.to_string json)
             (match input.session_id with None -> "-" | Some s -> s));
        pop creates
          (Ok { Artifact_provider.url = None; receipt = None }));
    update =
      (fun artifact_id input ->
        Log.add
          (Printf.sprintf
             "provider.update provider=%s artifact=%s id=%s title=%s entry=%s vis=%s dest=%s manifest=%s assets=[%s] server=[%s] receipt=%s session=%s"
             id artifact_id input.id (esc input.title) (esc input.entry)
             input.visibility (esc input.destination)
             (Json.to_string input.manifest)
             (String.concat ","
                (List.map (fun (p, c) -> esc p ^ "=" ^ esc c) input.assets))
             (String.concat ","
                (List.map
                   (fun (p, c) -> esc p ^ "=" ^ esc c)
                   input.server_files))
             (match input.receipt with
              | None -> "-"
              | Some json -> Json.to_string json)
             (match input.session_id with None -> "-" | Some s -> s));
        pop updates
          (Ok { Artifact_provider.url = None; receipt = None }));
    read =
      (fun artifact_id receipt ->
        Log.add
          (Printf.sprintf "provider.read provider=%s id=%s receipt=%s" id
             artifact_id
             (match receipt with
              | None -> "-"
              | Some json -> Json.to_string json));
        pop reads (Error "unscripted read"));
    delete =
      (fun artifact_id receipt ->
        Log.add
          (Printf.sprintf "provider.delete provider=%s id=%s receipt=%s" id
             artifact_id
             (match receipt with
              | None -> "-"
              | Some json -> Json.to_string json));
        pop deletes (Ok ()));
  }

let set_providers providers ?default_id () =
  Artifact_provider.active :=
    { Artifact_provider.providers; default_id }

let local_provider () =
  script_provider "local"
    ~destinations:[ Ok "local"; Ok "local"; Ok "local"; Ok "local" ]
    ()

let dump_fs paths =
  List.iter
    (fun path ->
      let absolute = tree ^ "/" ^ path in
      match Unix.lstat absolute with
      | exception _ -> line ("fs " ^ path ^ " missing")
      | stat -> (
          match stat.Unix.st_kind with
          | Unix.S_DIR -> line ("fs " ^ path ^ " dir")
          | Unix.S_LNK ->
              line
                ("fs " ^ path ^ " link->"
                ^ (try Unix.readlink absolute with _ -> "?"))
          | Unix.S_REG ->
              if stat.Unix.st_size > 2000 then
                line
                  (Printf.sprintf "fs %s file size=%d" path stat.Unix.st_size)
              else
                let ic = open_in_bin absolute in
                let content =
                  really_input_string ic (in_channel_length ic)
                in
                close_in ic;
                line
                  (Printf.sprintf "fs %s file size=%d content=%s" path
                     stat.Unix.st_size (esc content))
          | _ -> line ("fs " ^ path ^ " other")))
    paths

(* ---------- direct units ---------- *)

let () =
  case "gates-of" (fun () ->
      let g =
        W.gates_of ~machines:true ~automations:false ~artifacts:true
          ~session_search:false
      in
      line
        (Printf.sprintf "gates m=%b a=%b art=%b ss=%b" g.machines g.automations
           g.artifacts g.session_search))

let () =
  case "artifact-create-description-empty" (fun () ->
      line ("desc " ^ esc (W.artifact_create_description ())))

let () =
  case "artifact-create-description-providers" (fun () ->
      set_providers
        [
          script_provider "local" ~prompt:"Local prompt." ();
          script_provider "cloud" ~capabilities:[ "static"; "spa" ]
            ~audiences:[ "public"; "private" ]
            ~default_audience:"public" ~prompt:"Cloud prompt." ();
          script_provider "edge" ~capabilities:[] ~audiences:[]
            ~prompt:"Edge." ();
        ]
        ();
      line ("desc " ^ esc (W.artifact_create_description ())))

let () =
  case "artifact-create-description-default-id" (fun () ->
      set_providers
        [
          script_provider "local" ~prompt:"Local prompt." ();
          script_provider "cloud" ~prompt:"Cloud prompt." ();
        ]
        ~default_id:"cloud" ();
      line ("desc " ^ esc (W.artifact_create_description ()));
      set_providers
        [ script_provider "local" ~prompt:"Local prompt." () ]
        ~default_id:"missing" ();
      line ("desc2 " ^ esc (W.artifact_create_description ())))

let () =
  case "iso-of-ms" (fun () ->
      List.iter
        (fun ms -> line (Printf.sprintf "%Ld -> %s" ms (W.iso_of_ms ms)))
        [
          0L; -1L; -1000L; -1500L; -999L; 1700000000123L; 951782400000L;
          951782400999L; -2208988800000L; 4102444800000L; 253402300799999L;
          253402300800000L; -62167219200000L; -62167219200001L;
          -62135596800000L; 86400000L; -86400001L; 123456789L;
        ];
      line ("now " ^ W.now_iso ());
      line ("now2 " ^ W.now_iso ()))

let () =
  case "json-conversions" (fun () ->
      let show_pair label msg =
        let json = W.json_of_message msg in
        line
          (Printf.sprintf "%s msg=%s json=%s back=%s" label (show_msg msg)
             (Json.to_string json)
             (show_msg (W.message_of_json json)))
      in
      show_pair "null" Message.Null;
      show_pair "true" (Message.Bool true);
      show_pair "int" (Message.Int (-42));
      show_pair "float1" (Message.Float 0.1);
      show_pair "float2" (Message.Float 1e21);
      show_pair "float3" (Message.Float 1e-5);
      show_pair "float4" (Message.Float 123456789.123);
      show_pair "float5" (Message.Float (1. /. 3.));
      show_pair "float6" (Message.Float (-0.));
      show_pair "float7" (Message.Float 1e100);
      show_pair "float8" (Message.Float 5e-324);
      show_pair "float9" (Message.Float 2.5);
      show_pair "float10" (Message.Float 1000000.);
      show_pair "float11" (Message.Float 0.000123456);
      show_pair "float12" (Message.Float 123456.789);
      show_pair "str" (Message.String "a\"b\\c\n\x01\x7f\x80");
      show_pair "arr"
        (Message.Array [ Message.Int 1; Message.String "x"; Message.Null ]);
      show_pair "obj"
        (Message.Object
           [ ("b", Message.Int 2); ("a", Message.Bool false); ("b", Message.Int 3) ]);
      show_pair "nested"
        (Message.Object
           [
             ( "a",
               Message.Array
                 [ Message.Object [ ("x", Message.Float 3.141592653589793) ] ]
             );
           ]);
      let from_number text =
        line
          (Printf.sprintf "num %s -> %s" (esc text)
             (show_msg (W.message_of_json (Json.Number text))))
      in
      List.iter from_number
        [
          "42"; "-0"; "0"; "007"; "0x10"; "0Xff"; "0o17"; "0b101"; "1_000";
          "+7"; " 42"; "42 "; "1.5"; "-2.75"; "1e3"; "1E-3"; "1e999";
          "-1e999"; "abc"; ""; "1.5x"; "inf"; "-inf"; "nan"; "1e-999";
          "9223372036854775807"; "4611686018427387903";
          "4611686018427387904"; "-4611686018427387904"; "0.30000000000000004";
          "3.141592653589793"; "1_0.5"; "0x1p4"; "-0.0"; "5."; ".5"; "1e";
        ])

let () =
  case "output-only" (fun () ->
      run_outcome (fun () ->
          W.output_only
            (Json.Object [ ("a", Json.Number "1.50"); ("b", Json.String "x\ny") ]));
      run_outcome (fun () -> W.output_only Json.Null))

let () =
  case "field-accessors" (fun () ->
      let input =
        obj
          [
            s "name" "value";
            b "flag" true;
            i "count" 7;
            f "ratio" 3.9;
            f "neg" (-3.9);
            f "huge" 1e30;
            s "name" "second";
            ("nothing", Message.Null);
            ("list", arr [ Message.Int 1 ]);
          ]
      in
      let show_str name =
        line
          (Printf.sprintf "str %s = %s" name
             (match W.string_field input name with
              | None -> "-"
              | Some v -> esc v))
      in
      let show_bool name =
        line
          (Printf.sprintf "bool %s = %s" name
             (match W.bool_field input name with
              | None -> "-"
              | Some v -> string_of_bool v))
      in
      let show_int name =
        line
          (Printf.sprintf "int %s = %s" name
             (match W.int_field input name with
              | None -> "-"
              | Some v -> string_of_int v))
      in
      List.iter show_str [ "name"; "flag"; "count"; "missing"; "nothing"; "list" ];
      List.iter show_bool [ "flag"; "name"; "missing" ];
      List.iter show_int [ "count"; "ratio"; "neg"; "huge"; "name"; "missing" ];
      line
        (Printf.sprintf "nonobj str = %s"
           (match W.string_field (arr []) "name" with
            | None -> "-"
            | Some v -> esc v));
      line
        (Printf.sprintf "fields nonobj = %d"
           (List.length (W.fields (Message.String "x")))))

let () =
  case "is-utf8" (fun () ->
      List.iter
        (fun text ->
          line (Printf.sprintf "utf8 %s = %b" (esc text) (W.is_utf8 text)))
        [
          ""; "abc"; "\xc3\xa9"; "\xc0\x80"; "\xc2\x80"; "\xdf\xbf";
          "\xe0\xa0\x80"; "\xe0\x80\x80"; "\xe0\x9f\xbf"; "\xe1\x80\x80";
          "\xec\xbf\xbf"; "\xed\xa0\x80"; "\xed\x9f\xbf"; "\xee\x80\x80";
          "\xef\xbf\xbf"; "\xf0\x90\x80\x80"; "\xf0\x80\x80\x80";
          "\xf0\x8f\xbf\xbf"; "\xf1\x80\x80\x80"; "\xf3\xbf\xbf\xbf";
          "\xf4\x8f\xbf\xbf"; "\xf4\x90\x80\x80"; "\xf5\x80\x80\x80";
          "\xe2\x82"; "\x80"; "a\xc2"; "\xf0\x9f\x98\x80"; "\xc2";
          "\xe2\x82\xac"; "ok\xff"; "\xf0\x9f\x98";
        ])

let () =
  case "contains-ci-snippet" (fun () ->
      List.iter
        (fun (haystack, needle) ->
          line
            (Printf.sprintf "ci %s %s = %b" (esc haystack) (esc needle)
               (W.contains_ci haystack needle)))
        [
          ("Hello World", "world"); ("Hello", ""); ("", "a"); ("", "");
          ("CAF\xc3\x89", "caf\xc3\xa9"); ("abc", "ABCD"); ("aBc", "AbC");
          ("xyz", "y"); ("xyz", "w");
        ];
      let long_text =
        String.make 200 'a' ^ "Needle" ^ String.make 200 'b'
      in
      List.iter
        (fun (text, terms) ->
          line
            (Printf.sprintf "snip terms=[%s] -> %s"
               (String.concat "," terms) (esc (W.snippet text terms))))
        [
          ("short text", [ "text" ]);
          ("short text", [ "missing" ]);
          ("short text", []);
          (long_text, [ "needle" ]);
          (long_text, [ "bbb"; "needle" ]);
          (long_text, [ "NEEDLE" ]);
          (String.make 300 'x', [ "x" ]);
          ("abc", [ ""; "b" ]);
          ("", [ "a" ]);
        ])

let () =
  case "resolve-path" (fun () ->
      let base = tree ^ "/proj/sub" in
      List.iter
        (fun input ->
          line
            (Printf.sprintf "resolve %s -> %s" (esc input)
               (esc (W.resolve_path ~base input))))
        [
          "."; ".."; "../.."; "../../.."; "deep"; "deep/"; "/abs/path";
          "~/sub"; "~"; "~root"; "  spaced  "; ""; "a/./b/../c"; "a//b";
          "/"; "~/../proj"; "x/../../y"; "./x"; "x/."; "x/..";
        ];
      line
        (Printf.sprintf "resolve base=/ -> %s"
           (esc (W.resolve_path ~base:"/" "a/../b"))))

let () =
  case "automation-time" (fun () ->
      let show tz value =
        line
          (Printf.sprintf "atime tz=%s value=%s -> %s" (esc tz)
             (match value with
              | None -> "-"
              | Some json -> Json.to_string json)
             (match
                (try Ok (W.automation_time tz value)
                 with exn -> Error exn)
              with
              | Ok None -> "-"
              | Ok (Some json) -> Json.to_string json
              | Error exn -> "raised " ^ show_exn exn))
      in
      let num text = Some (Json.Number text) in
      let str text = Some (Json.String text) in
      show "UTC" (num "1700000000123");
      show "UTC" (num "0");
      show "UTC" (num "-1500");
      show "UTC" (num "-1");
      show "UTC" (num "1700000000123.75");
      show "UTC" (num "-1500.25");
      show "Asia/Shanghai" (num "1700000000123");
      show "Asia/Shanghai" (num "0");
      show "America/New_York" (num "1710054000000");
      show "America/New_York" (num "1710057599000");
      show "America/New_York" (num "1710057600000");
      show "America/New_York" (num "1730610000000");
      show "America/New_York" (num "1730613600000");
      show "America/New_York" (num "1730617200000");
      show "America/New_York" (num "1700000000123.5");
      show "Europe/London" (num "1711846800000");
      show "Europe/London" (num "1729987200000");
      show "Europe/London" (num "1700000000123");
      show "Foo/Bar" (num "1700000000123");
      show "a.b" (num "1700000000123");
      show "" (num "1700000000123");
      show "UTC" (str "2023-11-14T22:13:20.123Z");
      show "Asia/Shanghai" (str "2023-11-15T06:13:20+08:00");
      show "UTC" (str "2023-11-14 22:13:20");
      show "UTC" (str "2023-11-14T22:13:20.123456Z");
      show "UTC" (str "2023-11-14T22:13:20+0530");
      show "UTC" (str "2023-11-14T22:13:20-05");
      show "UTC" (str "2023-11-14T22:13:20z");
      show "UTC" (str "not a date");
      show "UTC" (str "2023-13-40T99:99:99Z");
      show "UTC" (str "2023-11-14");
      show "UTC" (str "2023-11-14T22:13:20.");
      show "UTC" (str "2023-11-14T22:13:20+");
      show "UTC" (str "0001-01-01T00:00:00Z");
      show "UTC" (str "1969-12-31T23:59:59.999Z");
      show "UTC" None;
      show "UTC" (Some Json.Null);
      show "UTC" (Some (Json.Bool true));
      show "UTC" (num "abc");
      show "UTC" (num "1e999"))

let () =
  case "automation-view" (fun () ->
      let view json = line ("view " ^ Json.to_string (W.automation_view json)) in
      view
        (Json.Object
           [
             ("id", Json.String "a1");
             ("name", Json.String "Nightly");
             ("trigger", Json.Object [ ("type", Json.String "cron") ]);
             ("tz", Json.String "Asia/Shanghai");
             ( "action",
               Json.Object
                 [ ("type", Json.String "prompt"); ("text", Json.String "hi") ]
             );
             ("sessionID", Json.String "ses_owner");
             ("status", Json.String "active");
             ("nextDueAt", Json.Number "1700000000123");
             ("expiresAt", Json.Number "1700100000000");
             ("timeout", Json.String "5m");
             ("runCount", Json.Number "3");
             ("lastRunAt", Json.Number "1699900000000");
             ("lastOutcome", Json.String "ok");
             ("lastOutput", Json.String "done");
             ("state", Json.Null);
             ("projectID", Json.String "proj-1");
             ("directory", Json.String "/x");
           ]);
      view
        (Json.Object
           [
             ("id", Json.String "a2");
             ( "action",
               Json.Object
                 [
                   ("type", Json.String "prompt");
                   ("to", Json.Object [ ("session", Json.String "ses_x") ]);
                 ] );
             ("sessionID", Json.String "ses_owner");
             ("expires", Json.String "2024-01-01T00:00:00Z");
             ("expiresAt", Json.Number "1700100000000");
             ("timeout", Json.Number "5");
             ("state", Json.Object [ ("k", Json.Bool true) ]);
           ]);
      view
        (Json.Object
           [
             ("id", Json.String "a3");
             ("tz", Json.Number "5");
             ("action", Json.String "raw");
             ("nextDueAt", Json.String "garbage");
           ]);
      view (Json.Object []);
      view (Json.String "not object");
      view
        (Json.Object
           [
             ("id", Json.String "a4");
             ("action", Json.Object [ ("type", Json.String "prompt") ]);
           ]))

let () =
  case "call-summary" (fun () ->
      let show full part =
        line
          (Printf.sprintf "call full=%b -> %s" full
             (match W.call_summary ~full part with
              | None -> "-"
              | Some json -> Json.to_string json))
      in
      let long_input = String.make 200 'x' in
      show false (tool_part "bash" (Message.Streaming { input = "{\"cmd\":\"ls\"}" }));
      show true (tool_part "bash" (Message.Streaming { input = "{\"cmd\":\"ls\"}" }));
      show false (tool_part "bash" (Message.Streaming { input = long_input }));
      show false
        (tool_part "read"
           (Message.Running
              {
                input = [ ("path", Message.String "/x") ];
                metadata = [];
                data = None;
              }));
      show true
        (tool_part "read"
           (Message.Completed
              {
                input = [ ("path", Message.String "/x") ];
                content =
                  [
                    Message.ToolText { text = "line1" };
                    Message.ToolFile
                      { uri = "data:x"; mime = "image/png"; name = None };
                    Message.ToolText { text = "line2" };
                  ];
                metadata = None;
              }));
      show false
        (tool_part "read"
           (Message.Completed
              {
                input = [ ("path", Message.String "/x") ];
                content = [ Message.ToolText { text = "out" } ];
                metadata = None;
              }));
      show true
        (tool_part "edit"
           (Message.Error
              {
                input = [ ("path", Message.String "/y") ];
                error =
                  {
                    Message.type_ = "unknown";
                    message = "boom";
                    status = None;
                    retryAfterMs = None;
                  };
                content = None;
                metadata = None;
              }));
      show true (text_part "hello");
      show false (reasoning_part "thinking"))

let () =
  case "caller-depth" (fun () ->
      let store, deep, server_state = fresh () in
      let _root = mk_session store "ses_root" () in
      let _child = mk_session store "ses_child" ~parentID:"ses_root" () in
      let _grand = mk_session store "ses_grand" ~parentID:"ses_child" () in
      let _great = mk_session store "ses_great" ~parentID:"ses_grand" () in
      let _orphan = mk_session store "ses_orphan" ~parentID:"ses_missing" () in
      let env = mk_env store deep server_state in
      let show_caller session_id =
        let env = { env with W.session_id } in
        line
          (Printf.sprintf "caller %s -> %s" session_id
             (match W.caller env with
              | Ok session -> "ok " ^ session.Session.id
              | Error message -> "err " ^ esc message))
      in
      show_caller "ses_root";
      show_caller "ses_child";
      show_caller "ses_grand";
      show_caller "ses_great";
      show_caller "ses_orphan";
      show_caller "ses_missing";
      W.depth_limit := 0;
      show_caller "ses_root";
      W.depth_limit := 1;
      show_caller "ses_child";
      show_caller "ses_root";
      W.depth_limit := 5;
      show_caller "ses_great")

(* ---------- rename / move ---------- *)

let () =
  case "rename-basic" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run env "opencode.session.rename" (obj [ s "title" "  New Title  " ]);
      run env "opencode.session.rename"
        (obj [ s "sessionID" "ses_caller"; s "title" "Second" ]);
      run env "opencode.session.rename" (obj [ s "title" "   " ]);
      run env "opencode.session.rename" (obj []);
      run env "opencode.session.rename"
        (obj [ s "sessionID" "ses_nope"; s "title" "X" ]);
      run env "opencode.session.rename" (obj [ i "title" 5 ]);
      run env "opencode.session.rename"
        (obj [ s "title" "tab\tand\nnewline" ]))

let () =
  case "rename-notify" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      W.on_title_changed :=
        Some
          (fun ~session_id ~title ->
            Log.add
              (Printf.sprintf "title-changed session=%s title=%s" session_id
                 (esc title)));
      let env = mk_env store deep server_state in
      run env "opencode.session.rename" (obj [ s "title" "Notified" ]))

let () =
  case "rename-missing-caller" (fun () ->
      let store, deep, server_state = fresh () in
      let _other = mk_session store "ses_other" () in
      let env = mk_env store deep server_state in
      run env "opencode.session.rename" (obj [ s "title" "Self" ]);
      run env "opencode.session.rename"
        (obj [ s "sessionID" "ses_other"; s "title" "Other" ]))

let () =
  case "move-idle" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run env "opencode.session.move"
        (obj [ s "directory" (tree ^ "/dest/existing") ]);
      run env "opencode.session.move" (obj [ s "directory" "sub" ]);
      run env "opencode.session.move" (obj [ s "directory" "~/sub" ]);
      run env "opencode.session.move"
        (obj [ s "directory" (tree ^ "/dest/gitproj/inner") ]);
      run env "opencode.session.move"
        (obj [ s "directory" (tree ^ "/dest/missing") ]);
      run env "opencode.session.move"
        (obj [ s "directory" (tree ^ "/dest/file.txt") ]);
      run env "opencode.session.move" (obj [ s "directory" "" ]);
      run env "opencode.session.move"
        (obj [ s "sessionID" "ses_nope"; s "directory" "/x" ]))

let () =
  case "move-active" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      Session_deep.set_active deep "ses_caller";
      let env = mk_env store deep server_state in
      run env "opencode.session.move"
        (obj [ s "directory" (tree ^ "/dest/gitproj/inner") ]);
      run env "opencode.session.move"
        (obj [ s "directory" (tree ^ "/dest/missing") ]))

let () =
  case "move-workspace" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller =
        mk_session store "ses_caller" ~directory:(tree ^ "/ws")
          ~workspaceID:"ws-1" ()
      in
      let env = mk_env store deep server_state in
      run env "opencode.session.move"
        (obj [ s "directory" (tree ^ "/dest/existing") ]))

(* ---------- worktree ---------- *)

let () =
  case "worktree-create" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let service = Worktree.make_service () in
      service.create_queue <-
        [
          Ok { Worktree.directory = tree ^ "/proj-wt1" };
          Error
            (Worktree.Operation
               { message = "nope"; force_required = None });
        ];
      let env = mk_env ~worktree_service:service store deep server_state in
      run env "opencode.worktree_create" (obj [ s "name" "  feature  " ]);
      run env "opencode.worktree_create" (obj [ s "name" "feature" ]);
      run env "opencode.worktree_create" (obj []))

let () =
  case "worktree-list" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let service = Worktree.make_service () in
      service.entries <-
        [
          { Worktree.directory = tree ^ "/proj"; strategy = None };
          { Worktree.directory = tree ^ "/proj-wt1"; strategy = Some "git" };
        ];
      service.refresh_queue <-
        [
          Ok ();
          Error
            (Worktree.Operation
               { message = "refresh failed"; force_required = None });
        ];
      let env = mk_env ~worktree_service:service store deep server_state in
      run env "opencode.worktree_list" (obj []);
      run env "opencode.worktree_list" (obj []);
      service.entries <- [];
      run env "opencode.worktree_list" (obj []))

let () =
  case "worktree-remove" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let service = Worktree.make_service () in
      service.remove_queue <-
        [
          Ok ();
          Error (Worktree.Directory_unavailable "/x");
          Error (Worktree.Invalid_directory "/x");
          Error (Worktree.Strategy_unavailable "git-strategy");
          Error
            (Worktree.Operation
               { message = "dirty"; force_required = Some true });
          Error
            (Worktree.Operation
               { message = "dirty"; force_required = Some false });
          Error
            (Worktree.Operation
               { message = "dirty"; force_required = None });
          Error
            (Worktree.Git_worktree
               {
                 operation = `Remove;
                 directory = Some "/x";
                 message = "git dirty";
                 force_required = true;
               });
          Error
            (Worktree.Git_worktree
               {
                 operation = `Remove;
                 directory = None;
                 message = "git fail";
                 force_required = false;
               });
          Error (Worktree.Project_not_found "p");
          Error (Worktree.Destination_exists "/x");
          Error
            (Worktree.Source_directory_not_found
               { project_id = "p"; directory = None });
        ];
      let env = mk_env ~worktree_service:service store deep server_state in
      run env "opencode.worktree_remove" (obj [ s "directory" "wt1" ]);
      for _ = 1 to 11 do
        run env "opencode.worktree_remove"
          (obj [ s "directory" "/abs/wt"; b "force" true ])
      done;
      run env "opencode.worktree_remove" (obj [ s "directory" "~/wt" ]))

(* ---------- models ---------- *)

let model_info id provider_id type_ name released family variants cost status
    enabled : Models_catalog.model_info =
  {
    Models_catalog.id;
    provider_id;
    type_;
    family;
    name;
    variants = List.map (fun vid -> { Models_catalog.id = vid }) variants;
    released;
    cost;
    status;
    enabled;
  }

let cost_entry tier_size input output cache_read cache_write :
    Models_catalog.cost =
  { Models_catalog.tier_size; input; output; cache_read; cache_write }

let catalog_fixture : Models_catalog.catalog =
  [
    {
      Models_catalog.provider =
        { Models_catalog.id = "anthropic"; name = "Anthropic" };
      models =
        [
          model_info "claude-sonnet" "anthropic" "chat" "Claude Sonnet"
            1735689600000.5 (Some "claude") [ "thinking"; "fast" ]
            [
              cost_entry None 3. 15. 0.3 3.75;
              cost_entry (Some 200000) 6. 22.5 0.6 7.5;
            ]
            "active" true;
          model_info "claude-haiku" "anthropic" "chat" "Claude Haiku"
            1727740800000. (Some "claude") []
            [ cost_entry None 0.8 4. 0.08 1. ]
            "active" true;
          model_info "claude-old" "anthropic" "chat" "Claude Old"
            1685577600000. None [] [] "deprecated" true;
          model_info "embed-1" "anthropic" "embedding" "Embed One"
            1700000000000. None [] [] "active" true;
          model_info "claude-hidden" "anthropic" "chat" "Claude Hidden"
            1735689600000. (Some "claude") [] [] "active" false;
        ];
    };
    {
      Models_catalog.provider =
        { Models_catalog.id = "openai"; name = "OpenAI" };
      models =
        [
          model_info "gpt-x" "openai" "chat" "GPT X" 1738368000000.
            (Some "gpt") [ "high" ]
            [ cost_entry None 2.5 10. 1.25 0. ]
            "active" true;
          model_info "gpt-mini" "openai" "chat" "GPT Mini" 1721001600000.
            (Some "gpt") [] [ cost_entry None 0.15 0.6 0.075 0. ]
            "beta" true;
        ];
    };
    { Models_catalog.provider = { Models_catalog.id = "empty"; name = "Empty" }; models = [] };
  ]

let () =
  case "models-basic" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller =
        mk_session store "ses_caller"
          ~model:
            {
              Message.id = "claude-sonnet";
              providerID = "anthropic";
              variant = None;
            }
          ()
      in
      let env = mk_env ~catalog:catalog_fixture store deep server_state in
      run env "opencode.models" (obj []);
      run env "opencode.models" (obj [ s "type" "embedding" ]);
      run env "opencode.models" (obj [ s "query" "claude" ]);
      run env "opencode.models" (obj [ s "query" "GPT" ]);
      run env "opencode.models" (obj [ s "provider" "openai" ]);
      run env "opencode.models" (obj [ b "all" true ]);
      run env "opencode.models" (obj [ i "limit" 2 ]);
      run env "opencode.models" (obj [ i "limit" 2; i "offset" 2 ]);
      run env "opencode.models" (obj [ i "limit" 0 ]);
      run env "opencode.models" (obj [ i "offset" 99 ]);
      run env "opencode.models" (obj [ s "query" "zzz" ]);
      run env "opencode.models" (obj [ f "limit" 2.9 ]))

let () =
  case "models-no-caller" (fun () ->
      let store, deep, server_state = fresh () in
      let env = mk_env ~catalog:catalog_fixture store deep server_state in
      run env "opencode.models" (obj [ s "query" "claude" ]))

let () =
  case "models-cost-numbers" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let catalog : Models_catalog.catalog =
        [
          {
            Models_catalog.provider =
              { Models_catalog.id = "p"; name = "P" };
            models =
              [
                model_info "m1" "p" "chat" "M1" 1700000000000. None []
                  [
                    cost_entry (Some 1000) 0.123456789012345 1e21 5e-324
                      2.5;
                  ]
                  "active" true;
              ];
          };
        ]
      in
      let env = mk_env ~catalog store deep server_state in
      run env "opencode.models" (obj []))

(* ---------- session create / prompt ---------- *)

let () =
  case "session-create-basic" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller =
        mk_session store "ses_caller"
          ~model:
            { Message.id = "m0"; providerID = "prov0"; variant = Some "v0" }
          ~permissions:(Json.Object [ ("edit", Json.String "allow") ])
          ()
      in
      let env = mk_env store deep server_state in
      run env "opencode.session.create" (obj []);
      run env "opencode.session.create"
        (obj
           [
             s "directory" "sub";
             s "title" "Child";
             s "prompt" "do it";
             s "agent" "plan";
             s "model" "openai/gpt-x#high";
           ]);
      run env "opencode.session.create" (obj [ s "directory" "~/sub" ]);
      run env "opencode.session.create"
        (obj [ s "directory" (tree ^ "/dest/missing") ]);
      run env "opencode.session.create"
        (obj [ s "directory" (tree ^ "/dest/file.txt") ]))

let () =
  case "session-create-agents-models" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run env "opencode.session.create" (obj [ s "agent" "sub" ]);
      run env "opencode.session.create" (obj [ s "agent" "ghost" ]);
      run env "opencode.session.create" (obj [ s "agent" "nope" ]);
      run env "opencode.session.create" (obj [ s "model" "badmodel" ]);
      run env "opencode.session.create" (obj [ s "model" "/x" ]);
      run env "opencode.session.create" (obj [ s "model" "prov/" ]);
      run env "opencode.session.create" (obj [ s "model" "prov/m#" ]);
      run env "opencode.session.create" (obj [ s "model" "prov/m#v#w" ]);
      run env "opencode.session.create" (obj [ s "model" "prov/a/b" ]);
      run env "opencode.session.create" (obj [ s "model" "prov/m#v" ]))

let () =
  case "session-create-default-agent" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let agents : Agent.registry =
        {
          agents =
            [
              { Agent.id = "sub"; mode = Agent.Subagent; hidden = false };
              { Agent.id = "plan"; mode = Agent.Primary; hidden = false };
            ];
          default = Some "sub";
        }
      in
      let env = mk_env ~agents store deep server_state in
      run env "opencode.session.create" (obj []);
      let agents2 : Agent.registry =
        {
          agents =
            [ { Agent.id = "sub"; mode = Agent.Subagent; hidden = false } ];
          default = None;
        }
      in
      let env2 = mk_env ~agents:agents2 store deep server_state in
      run env2 "opencode.session.create" (obj []);
      let agents3 : Agent.registry =
        {
          agents =
            [
              { Agent.id = "build"; mode = Agent.Subagent; hidden = false };
              { Agent.id = "plan"; mode = Agent.All; hidden = true };
              { Agent.id = "x"; mode = Agent.Primary; hidden = false };
            ];
          default = None;
        }
      in
      let env3 = mk_env ~agents:agents3 store deep server_state in
      run env3 "opencode.session.create" (obj []))

let () =
  case "session-create-depth" (fun () ->
      let store, deep, server_state = fresh () in
      let _root = mk_session store "ses_root" () in
      let _child = mk_session store "ses_child" ~parentID:"ses_root" () in
      let _grand = mk_session store "ses_grand" ~parentID:"ses_child" () in
      let env =
        mk_env ~session_id:"ses_grand" store deep server_state
      in
      run env "opencode.session.create" (obj []);
      let env2 = mk_env ~session_id:"ses_missing" store deep server_state in
      run env2 "opencode.session.create" (obj []))

let () =
  case "session-prompt" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let _target = mk_session store "ses_target" () in
      let env = mk_env store deep server_state in
      run env "opencode.session.prompt"
        (obj [ s "sessionID" "ses_target"; s "text" "hello" ]);
      run env "opencode.session.prompt"
        (obj
           [ s "sessionID" "ses_target"; s "text" "queued"; b "queue" true ]);
      run env "opencode.session.prompt"
        (obj [ s "sessionID" "ses_target"; b "queue" false ]);
      run env "opencode.session.prompt" (obj [ s "sessionID" "ses_nope" ]);
      run env "opencode.session.prompt" (obj []);
      run env "opencode.session.prompt"
        (obj [ s "sessionID" "ses_caller"; s "text" "self" ]))

let () =
  case "session-prompt-depth" (fun () ->
      let store, deep, server_state = fresh () in
      let _root = mk_session store "ses_root" () in
      let _child = mk_session store "ses_child" ~parentID:"ses_root" () in
      let _grand = mk_session store "ses_grand" ~parentID:"ses_child" () in
      let env = mk_env ~session_id:"ses_grand" store deep server_state in
      run env "opencode.session.prompt"
        (obj [ s "sessionID" "ses_root"; s "text" "x" ]);
      let env2 = mk_env ~session_id:"ses_missing" store deep server_state in
      run env2 "opencode.session.prompt"
        (obj [ s "sessionID" "ses_root"; s "text" "x" ]))

(* ---------- session search / read / interrupt ---------- *)

let search_fixture store =
  let _caller = caller_session store in
  let _a =
    mk_session store "ses_a" ~title:"Alpha Report"
      ~updated:1700000500000L
      ~messages:
        [
          user_msg "m_a1" 1700000100000L "Please write the quarterly report";
          assistant_msg "m_a2" 1700000200000L
            [ text_part "The report is ready. Report attached." ];
          system_msg "m_a3" 1700000300000L "system note about reports";
        ]
      ()
  in
  let _b =
    mk_session store "ses_b" ~title:"Beta"
      ~updated:1700000900000L
      ~messages:
        [
          user_msg "m_b1" 1700000400000L "report report report";
          assistant_msg "m_b2" 1700000500000L
            [
              text_part "nothing here";
              tool_part "bash"
                (Message.Completed
                   {
                     input = [ ("cmd", Message.String "report") ];
                     content = [ Message.ToolText { text = "report output" } ];
                     metadata = None;
                   });
            ];
        ]
      ()
  in
  let _c =
    mk_session store "ses_c" ~title:"Gamma report"
      ~updated:1700000300000L ~messages:[ user_msg "m_c1" 1700000100000L "unrelated" ]
      ()
  in
  let _d =
    mk_session store "ses_d" ~updated:1700000700000L
      ~messages:
        [
          compaction_msg "m_d1" 1700000100000L
            (compaction_completed "summary mentions report once");
          compaction_msg "m_d2" 1700000200000L
            (Message.Compaction_running { summary = "running report" });
          skill_msg "m_d3" 1700000300000L "skill text with report";
        ]
      ()
  in
  let _e =
    mk_session store "ses_e" ~title:"Other project" ~projectID:"proj-2"
      ~updated:1700000800000L
      ~messages:[ user_msg "m_e1" 1700000100000L "report from other project" ]
      ()
  in
  let _f =
    mk_session store "ses_f" ~title:"Sub session" ~parentID:"ses_a"
      ~updated:1700000600000L
      ~messages:[ user_msg "m_f1" 1700000100000L "child report" ]
      ()
  in
  let _g =
    mk_backend_session store "ses_g" ~title:"Backend"
      ~updated:1700000400000L
      ~messages:[ user_msg "m_g1" 1700000100000L "backend report text" ]
      ()
  in
  ()

let () =
  case "search-list" (fun () ->
      let store, deep, server_state = fresh () in
      search_fixture store;
      let env = mk_env store deep server_state in
      run env "opencode.session.search" (obj []);
      run env "opencode.session.search" (obj [ s "query" "" ]);
      run env "opencode.session.search" (obj [ s "scope" "all" ]);
      run env "opencode.session.search" (obj [ b "subagents" true ]);
      run env "opencode.session.search" (obj [ i "limit" 2 ]);
      run env "opencode.session.search" (obj [ i "limit" 2; i "offset" 2 ]);
      run env "opencode.session.search" (obj [ i "limit" 2; i "offset" 99 ]);
      run env "opencode.session.search" (obj [ i "limit" 0 ]);
      run env "opencode.session.search" (obj [ i "limit" 500 ]);
      run env "opencode.session.search" (obj [ i "offset" (-5) ]);
      run env "opencode.session.search" (obj [ s "sessionID" "ses_b" ]);
      run env "opencode.session.search"
        (obj [ s "directory" (tree ^ "/proj") ]);
      run env "opencode.session.search"
        (obj [ s "directory" (tree ^ "/proj/sub") ]);
      run env "opencode.session.search"
        (obj [ s "directory" (tree ^ "/pro") ]))

let () =
  case "search-query" (fun () ->
      let store, deep, server_state = fresh () in
      search_fixture store;
      let env = mk_env store deep server_state in
      run env "opencode.session.search" (obj [ s "query" "report" ]);
      run env "opencode.session.search" (obj [ s "query" "REPORT" ]);
      run env "opencode.session.search" (obj [ s "query" "quarterly report" ]);
      run env "opencode.session.search"
        (obj [ s "query" "report"; s "scope" "all" ]);
      run env "opencode.session.search"
        (obj [ s "query" "report"; i "limit" 1 ]);
      run env "opencode.session.search"
        (obj [ s "query" "report"; i "limit" 100 ]);
      run env "opencode.session.search" (obj [ s "query" "gamma" ]);
      run env "opencode.session.search" (obj [ s "query" "summary" ]);
      run env "opencode.session.search" (obj [ s "query" "zzz" ]);
      run env "opencode.session.search" (obj [ s "query" "  report  " ]);
      run env "opencode.session.search"
        (obj [ s "query" "report"; s "sessionID" "ses_a" ]);
      run env "opencode.session.search"
        (obj [ s "query" "report"; s "directory" (tree ^ "/proj") ]);
      run env "opencode.session.search"
        (obj [ s "query" "report"; s "directory" (tree ^ "/outside") ]))

let () =
  case "search-snippet-window" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let long_text =
        String.make 200 'a' ^ "Needle" ^ String.make 200 'b'
      in
      let _s =
        mk_session store "ses_long" ~title:"Long"
          ~messages:[ user_msg "m_l1" 1700000100000L long_text ]
          ()
      in
      let env = mk_env store deep server_state in
      run env "opencode.session.search" (obj [ s "query" "needle" ]);
      run env "opencode.session.search" (obj [ s "query" "bbb needle" ]))

let () =
  case "search-fts" (fun () ->
      let store, deep, server_state = fresh () in
      search_fixture store;
      let db = Sqlite_store.make () in
      dbs_seen := db :: !dbs_seen;
      W.search_db := Some db;
      Session_search.build_queue := [ Ok (); Ok (); Error "index failed" ];
      Session_search.search_queue :=
        [
          Ok
            (Json.Object
               [
                 ("next", Json.Null);
                 ( "sessions",
                   Json.Array
                     [ Json.Object [ ("sessionID", Json.String "ses_a") ] ]
                 );
               ]);
          Error "fts query failed";
        ];
      let env = mk_env store deep server_state in
      run env "opencode.session.search" (obj [ s "query" "report" ]);
      run env "opencode.session.search"
        (obj
           [
             s "query" "report";
             s "scope" "all";
             s "sessionID" "ses_a";
             s "directory" "/x";
             b "subagents" true;
             i "limit" 3;
             i "offset" 1;
           ]);
      run env "opencode.session.search" (obj [ s "query" "report" ]);
      W.search_db := None;
      run env "opencode.session.search" (obj [ s "query" "report" ]))

let read_fixture store =
  let _caller = caller_session store in
  let messages =
    [
      system_msg "m1" 1700000100000L "system prompt";
      user_msg "m2" 1700000200000L "first question";
      assistant_msg "m3" 1700000300000L
        [
          reasoning_part "thinking";
          text_part "answer one";
          tool_part "bash"
            (Message.Completed
               {
                 input = [ ("cmd", Message.String "ls") ];
                 content =
                   [
                     Message.ToolText { text = "file list" };
                     Message.ToolFile
                       { uri = "data:x"; mime = "image/png"; name = None };
                   ];
                 metadata = None;
               });
          tool_part "read"
            (Message.Error
               {
                 input = [ ("path", Message.String "/nope") ];
                 error =
                   {
                     Message.type_ = "unknown";
                     message = "not found";
                     status = None;
                     retryAfterMs = None;
                   };
                 content = None;
                 metadata = None;
               });
        ];
      user_msg "m4" 1700000400000L "second question";
      assistant_msg "m5" 1700000500000L
        [
          tool_part "edit"
            (Message.Streaming { input = "{\"path\":\"/x\"}" });
          tool_part "glob"
            (Message.Running
               { input = [ ("pattern", Message.String "*.ml") ]; metadata = []; data = None });
        ];
      synthetic_msg "m6" 1700000600000L "synthetic note";
      compaction_msg "m7" 1700000700000L
        (compaction_completed "the summary");
      shell_msg "m8" 1700000800000L;
      skill_msg "m9" 1700000900000L "skill body";
      idle_msg "m10" 1700001000000L;
      agent_selected_msg "m11" 1700001100000L;
      user_msg "m12" 1700001200000L "";
      assistant_msg "m13" 1700001300000L [ text_part "final" ];
    ]
  in
  mk_session store "ses_read" ~title:"Read me" ~messages ()

let () =
  case "session-read" (fun () ->
      let store, deep, server_state = fresh () in
      let _s = read_fixture store in
      let env = mk_env store deep server_state in
      run env "opencode.session.read" (obj [ s "sessionID" "ses_read" ]);
      run env "opencode.session.read"
        (obj [ s "sessionID" "ses_read"; b "full" true ]);
      run env "opencode.session.read"
        (obj [ s "sessionID" "ses_read"; i "limit" 3 ]);
      run env "opencode.session.read"
        (obj [ s "sessionID" "ses_read"; s "direction" "after" ]);
      run env "opencode.session.read"
        (obj
           [
             s "sessionID" "ses_read";
             s "messageID" "m5";
             s "direction" "before";
             i "limit" 2;
           ]);
      run env "opencode.session.read"
        (obj
           [
             s "sessionID" "ses_read";
             s "messageID" "m5";
             s "direction" "after";
             i "limit" 2;
           ]);
      run env "opencode.session.read"
        (obj
           [
             s "sessionID" "ses_read";
             s "messageID" "m5";
             s "direction" "around";
             i "limit" 3;
           ]);
      run env "opencode.session.read"
        (obj
           [
             s "sessionID" "ses_read";
             s "messageID" "m2";
             s "direction" "around";
             i "limit" 3;
           ]);
      run env "opencode.session.read"
        (obj
           [
             s "sessionID" "ses_read";
             s "messageID" "m13";
             s "direction" "around";
             i "limit" 3;
           ]);
      run env "opencode.session.read"
        (obj [ s "sessionID" "ses_read"; s "messageID" "mX" ]);
      run env "opencode.session.read"
        (obj [ s "sessionID" "ses_read"; s "messageID" "m1" ]);
      run env "opencode.session.read"
        (obj
           [
             s "sessionID" "ses_read";
             s "messageID" "m1";
             b "full" true;
             s "direction" "after";
           ]);
      run env "opencode.session.read" (obj [ s "sessionID" "ses_nope" ]);
      run env "opencode.session.read" (obj []);
      run env "opencode.session.read"
        (obj [ s "sessionID" "ses_read"; i "limit" 0 ]);
      run env "opencode.session.read"
        (obj [ s "sessionID" "ses_read"; i "limit" 100 ]);
      run env "opencode.session.read"
        (obj
           [
             s "sessionID" "ses_read";
             s "messageID" "m7";
             s "direction" "sideways";
           ]))

let () =
  case "session-read-empty" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let _s = mk_session store "ses_empty" () in
      let env = mk_env store deep server_state in
      run env "opencode.session.read" (obj [ s "sessionID" "ses_empty" ]);
      run env "opencode.session.read"
        (obj [ s "sessionID" "ses_empty"; s "direction" "after" ]))

let () =
  case "session-interrupt" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = mk_session store "ses_caller" ~parentID:"ses_parent" () in
      let _parent = mk_session store "ses_parent" () in
      let _target = mk_session store "ses_target" () in
      let _c1 = mk_session store "ses_c1" ~parentID:"ses_target" () in
      let _c2 = mk_session store "ses_c2" ~parentID:"ses_target" () in
      let _g1 = mk_session store "ses_g1" ~parentID:"ses_c1" () in
      let env = mk_env store deep server_state in
      run env "opencode.session.interrupt"
        (obj [ s "sessionID" "ses_target" ]);
      run env "opencode.session.interrupt"
        (obj [ s "sessionID" "ses_caller" ]);
      run env "opencode.session.interrupt"
        (obj [ s "sessionID" "ses_parent" ]);
      run env "opencode.session.interrupt" (obj [ s "sessionID" "ses_nope" ]);
      run env "opencode.session.interrupt" (obj []))

(* ---------- artifact: server-call direct ---------- *)

let scripted status body : Server_gap.scripted_response option =
  Some { Server_gap.status; body; set_collection = None }

let scripted_json status json = scripted status (Json.to_string json)

let data_json value = Json.Object [ ("data", value) ]

let () =
  case "server-call" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      server_state.flags <-
        Json.Object
          [ ("other", Json.Bool true); ("artifacts", Json.Bool false) ];
      server_state.artifact_queue <-
        [
          None;
          scripted_json 200 (data_json (Json.Object [ ("x", Json.Number "1") ]));
          scripted_json 200 (Json.Object [ ("y", Json.Number "2") ]);
          scripted 204 "";
          scripted 200 "not json";
          scripted_json 400
            (Json.Object
               [
                 ("_tag", Json.String "InvalidRequestError");
                 ("message", Json.String "bad input");
               ]);
          scripted_json 400 (Json.Object [ ("_tag", Json.String "X") ]);
          scripted 500 "plain failure";
          scripted_json 201 (data_json Json.Null);
          scripted_json 302 (data_json (Json.String "redirect"));
          scripted_json 200 (Json.Object [ ("data", Json.Null); ("z", Json.Number "3") ]);
        ];
      let call () =
        match
          W.server_call env ~operation:"test.op"
            ~params:[ ("a", "1") ]
            ~body:(Json.Object [ ("b", Json.Bool true) ])
            Server_gap.artifact_handler
        with
        | Ok json -> line ("call ok " ^ Json.to_string json)
        | Error message -> line ("call err " ^ esc message)
      in
      for _ = 1 to 11 do
        call ()
      done;
      line
        (Printf.sprintf "state flags=%s machines_enabled=%b dir=%s project=%s"
           (Json.to_string server_state.flags) server_state.machines_enabled
           server_state.directory server_state.project_id))

let () =
  case "server-call-defaults" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      server_state.automation_queue <-
        [ scripted_json 200 (data_json (Json.String "v")) ];
      (match
         W.server_call env ~operation:"op" Server_gap.automation_handler
       with
       | Ok json -> line ("call ok " ^ Json.to_string json)
       | Error message -> line ("call err " ^ esc message));
      server_state.flags <- Json.String "not object";
      server_state.automation_queue <-
        [ scripted_json 200 (data_json Json.Null) ];
      (match
         W.server_call env ~operation:"op2" Server_gap.automation_handler
       with
       | Ok json -> line ("call ok " ^ Json.to_string json)
       | Error message -> line ("call err " ^ esc message)))

(* ---------- artifact: local path ---------- *)

let artifact_info id title =
  Json.Object
    [
      ("id", Json.String id);
      ("provider", Json.String "local");
      ("title", Json.String title);
      ("entry", Json.String "index.html");
      ("url", Json.String ("/api/experimental/artifacts/" ^ id ^ "/view/"));
      ("visibility", Json.String "local");
    ]

let () =
  case "artifact-local-create" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers [ local_provider () ] ();
      server_state.artifact_queue <-
        [
          scripted_json 200 (data_json (artifact_info "art_1" "My Page"));
          scripted_json 400
            (Json.Object
               [
                 ("_tag", Json.String "InvalidRequestError");
                 ("message", Json.String "files required");
               ]);
          None;
        ];
      let env = mk_env store deep server_state in
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "<h1>hi</h1>"; s "app.js" "x=1" ]);
             s "title" "My Page";
             s "entry" "index.html";
           ]);
      run env "opencode.artifact_create"
        (obj [ ("files", obj [ s "index.html" "x" ]) ]);
      run env "opencode.artifact_create"
        (obj [ ("files", obj [ s "index.html" "x" ]) ]);
      run env "opencode.artifact_create" (obj [ s "title" "No files" ]);
      run env "opencode.artifact_create"
        (obj [ ("files", obj [ i "index.html" 5 ]) ]);
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "x" ]);
             s "directory" "../art/plain";
           ]);
      run env "opencode.artifact_create"
        (obj [ ("files", arr []); s "title" "T" ]))

let () =
  case "artifact-local-read-update-delete" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers [ local_provider () ] ();
      let content =
        Json.Object
          [
            ("info", artifact_info "art_9" "Read Me");
            ( "files",
              Json.Object
                [
                  ("index.html", Json.String "<p>x</p>");
                  ("app.js", Json.String "y");
                ] );
            ( "omitted",
              Json.Object
                [ ("big.bin", Json.Number "70000"); ("raw", Json.String "s") ]
            );
            ("source", Json.String "live");
          ]
      in
      server_state.artifact_queue <-
        [
          scripted_json 200 (data_json content);
          scripted_json 200 (data_json (Json.Object []));
          scripted_json 404
            (Json.Object
               [
                 ("_tag", Json.String "NotFoundError");
                 ("message", Json.String "Artifact not found: art_x");
               ]);
          scripted_json 200 (data_json (artifact_info "art_9" "Updated"));
          scripted_json 200 (data_json (Json.Object [ ("deleted", Json.Bool true) ]));
          scripted 500 "delete failed";
        ];
      let env = mk_env store deep server_state in
      run env "opencode.artifact_read" (obj [ s "id" "art_9" ]);
      run env "opencode.artifact_read" (obj [ s "id" "art_9" ]);
      run env "opencode.artifact_read" (obj [ s "id" "art_x" ]);
      run env "opencode.artifact_update"
        (obj
           [
             s "id" "art_9";
             ("files", obj [ s "index.html" "<p>y</p>" ]);
             s "title" "Updated";
           ]);
      run env "opencode.artifact_delete" (obj [ s "id" "art_9" ]);
      run env "opencode.artifact_delete" (obj [ s "id" "art_9" ]);
      run env "opencode.artifact_read" (obj []))

(* ---------- artifact: folders ---------- *)

let () =
  case "artifact-folder-plain" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers [ local_provider () ] ();
      server_state.artifact_queue <-
        [
          scripted_json 200 (data_json (artifact_info "art_f1" "Folder"));
          scripted_json 200 (data_json (artifact_info "art_f2" "Nested"));
          scripted_json 200 (data_json (artifact_info "art_f3" "Empty"));
          scripted_json 400
            (Json.Object
               [
                 ("_tag", Json.String "InvalidRequestError");
                 ( "message",
                   Json.String "Artifact must include at least one file" );
               ]);
        ];
      let env = mk_env store deep server_state in
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/plain"; s "title" "Folder" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/nested"; s "title" "Nested" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/empty"; s "title" "Empty" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/only-dotfiles"; s "title" "Dots" ]))

let () =
  case "artifact-folder-manifest" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers [ local_provider () ] ();
      server_state.artifact_queue <-
        [
          scripted_json 200 (data_json (artifact_info "art_m1" "Manifest"));
          scripted_json 200 (data_json (artifact_info "art_m2" "Abs"));
          scripted_json 200 (data_json (artifact_info "art_m3" "Dot"));
          scripted_json 200 (data_json (artifact_info "art_m4" "Backslash"));
          scripted_json 400
            (Json.Object
               [
                 ("_tag", Json.String "InvalidRequestError");
                 ( "message",
                   Json.String
                     "Invalid artifact.json: Expected string key at line 1                       column 2" );
               ]);
          scripted_json 400
            (Json.Object
               [
                 ("_tag", Json.String "InvalidRequestError");
                 ( "message",
                   Json.String "Invalid artifact.json: expected an object" );
               ]);
        ];
      let env = mk_env store deep server_state in
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/with-manifest"; s "title" "Manifest" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/manifest-declared-abs"; s "title" "Abs" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/manifest-declared-dot"; s "title" "Dot" ]);
      run env "opencode.artifact_create"
        (obj
           [
             s "directory" "../art/manifest-declared-backslash";
             s "title" "Backslash";
           ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/manifest-bad"; s "title" "Bad" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/manifest-nonobj"; s "title" "NonObj" ]))

let () =
  case "artifact-folder-errors" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers [ local_provider () ] ();
      let env = mk_env store deep server_state in
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/missing"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../dest/file.txt"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/manifest-symlink"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/manifest-dir"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/symlink-file"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/symlink-dir"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/manifest-declared-bad"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/manifest-declared-empty-seg"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/manifest-nul"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/big1"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/big-total"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/manifest-missing-declared"; s "title" "X" ]);
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/fifo"; s "title" "X" ]))

let () =
  case "artifact-folder-permissions" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers [ local_provider () ] ();
      server_state.artifact_queue <-
        [
          scripted_json 200 (data_json (artifact_info "art_p1" "Perm"));
          scripted_json 200 (data_json (artifact_info "art_p2" "Perm2"));
          scripted_json 200 (data_json (artifact_info "art_p3" "Perm3"));
          scripted_json 200 (data_json (artifact_info "art_p4" "Perm4"));
          scripted_json 200 (data_json (artifact_info "art_p5" "Perm5"));
        ];
      let env = mk_env store deep server_state in
      (* symlinked folder landing outside: external_directory assert *)
      run env "opencode.artifact_create"
        (obj [ s "directory" "artlink-out"; s "title" "Perm" ]);
      (* deny the external_directory leaf *)
      Permission.leaf_authorizer :=
        Some
          (fun request ->
            if request.Permission.action = "external_directory" then
              Error "external denied"
            else Ok ());
      run env "opencode.artifact_create"
        (obj [ s "directory" "artlink-out"; s "title" "Perm" ]);
      (* deny read of the real root outside *)
      Permission.leaf_authorizer :=
        Some
          (fun request ->
            if
              request.Permission.action = "read"
              && List.exists
                   (fun r -> String.length r > 0 && r.[0] = '/')
                   request.resources
            then Error "read denied"
            else Ok ());
      run env "opencode.artifact_create"
        (obj [ s "directory" "artlink-out"; s "title" "Perm" ]);
      (* deny read of manifest *)
      Permission.leaf_authorizer :=
        Some
          (fun request ->
            if
              request.Permission.action = "read"
              && List.exists
                   (fun r ->
                     String.length r >= 13
                     && String.sub r (String.length r - 13) 13 = "artifact.json")
                   request.resources
            then Error "manifest denied"
            else Ok ());
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/with-manifest"; s "title" "Perm" ]);
      (* deny read of collected files *)
      Permission.leaf_authorizer :=
        Some
          (fun request ->
            if
              request.Permission.action = "read"
              && List.length request.resources > 1
            then Error "files denied"
            else Ok ());
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/plain"; s "title" "Perm" ]);
      (* symlinked folder inside the working directory *)
      Permission.leaf_authorizer := None;
      run env "opencode.artifact_create"
        (obj [ s "directory" "artlink-in"; s "title" "Perm2" ]);
      (* folder outside the working directory by absolute path *)
      run env "opencode.artifact_create"
        (obj [ s "directory" (tree ^ "/outside"); s "title" "Perm" ]);
      (* plain folder inside the working directory *)
      run env "opencode.artifact_create"
        (obj [ s "directory" "artplain"; s "title" "Perm" ]);
      (* symlinked folder outside proj, addressed from outside *)
      run env "opencode.artifact_create"
        (obj [ s "directory" "../art/linkdir-out"; s "title" "Perm" ]))

(* ---------- artifact: provider path ---------- *)

let cloud_provider ?(destinations = []) ?(creates = []) ?(updates = [])
    ?(reads = []) ?(deletes = []) () =
  script_provider "cloud"
    ~capabilities:[ "static"; "spa"; "server-code"; "sqlite"; "kv"; "blob"; "cron" ]
    ~audiences:[ "public"; "private"; "local" ]
    ~default_audience:"public" ~destinations ~creates ~updates ~reads
    ~deletes ()

let allow_publish () =
  Permission.publish_authorizer :=
    Some
      (fun target ->
        Log.add
          (Printf.sprintf "publish-auth provider=%s dest=%s vis=%s title=%s"
             target.Permission.provider target.destination target.visibility
             (esc target.title));
        Ok ())

let () =
  case "artifact-provider-create" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          local_provider ();
          cloud_provider
            ~destinations:[ Ok "https://cloud.example/art" ]
            ~creates:
              [
                Ok
                  {
                    Artifact_provider.url =
                      Some "https://cloud.example/art/1";
                    receipt = Some (Json.Object [ ("r", Json.Number "1") ]);
                  };
              ]
            ();
        ]
        ();
      allow_publish ();
      let env = mk_env store deep server_state in
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "<h1>cloud</h1>" ]);
             s "title" "  Cloud Page  ";
             s "provider" "cloud";
           ]);
      run env "opencode.artifact_read" (obj [ s "id" "art_asc000001" ]))

let () =
  case "artifact-provider-create-default-url" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          cloud_provider
            ~creates:
              [ Ok { Artifact_provider.url = None; receipt = None } ]
            ();
        ]
        ();
      allow_publish ();
      let env = mk_env store deep server_state in
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.md" "# hi" ]);
             s "title" "Default Provider";
             s "visibility" "private";
           ]))

let () =
  case "artifact-provider-create-refusals" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          script_provider "weak"
            ~capabilities:[ "static" ] ~audiences:[ "local" ]
            ~default_audience:"local" ();
          cloud_provider
            ~destinations:[ Error "no destination"; Ok "bad*dest" ]
            ();
        ]
        ();
      let env = mk_env store deep server_state in
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "x" ]);
             s "title" "   ";
             s "provider" "cloud";
           ]);
      run env "opencode.artifact_create"
        (obj
           [
             ( "files",
               obj
                 [
                   s "artifact.json" "{\"assets\":\"dist\",\"spa\":true}";
                   s "dist/index.html" "x";
                 ] );
             s "title" "SPA";
             s "provider" "weak";
             s "visibility" "public";
           ]);
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "x" ]);
             s "title" "NoDest";
             s "provider" "cloud";
           ]);
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "x" ]);
             s "title" "BadDest";
             s "provider" "cloud";
           ]);
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "x" ]);
             s "title" "NoAuth";
             s "provider" "cloud";
           ]))

let () =
  case "artifact-provider-create-auth-and-failure" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          cloud_provider
            ~creates:[ Error "upload exploded" ] ();
        ]
        ();
      Permission.publish_authorizer :=
        Some (fun _target -> Error "user declined");
      let env = mk_env store deep server_state in
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "x" ]);
             s "title" "Declined";
             s "provider" "cloud";
           ]);
      allow_publish ();
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "x" ]);
             s "title" "Fails";
             s "provider" "cloud";
           ]);
      Permission.publish_authorizer :=
        Some (fun _target -> raise (Failure "blocked settlement"));
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "x" ]);
             s "title" "Raises";
             s "provider" "cloud";
           ]))

let () =
  case "artifact-provider-bundles" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers [ cloud_provider () ] ();
      allow_publish ();
      let env = mk_env store deep server_state in
      let create files =
        run env "opencode.artifact_create"
          (obj [ ("files", files); s "title" "B"; s "provider" "cloud" ])
      in
      create (obj []);
      create (obj [ s "../evil.html" "x" ]);
      create (obj [ s "a//b.html" "x" ]);
      create (obj [ s "./index.html" "x"; s "index.html" "y" ]);
      create (obj [ s "page.html" "x"; s "other.html" "y" ]);
      create (obj [ s "only.html" "x" ]);
      create
        (obj
           [ s "artifact.json" "{\"assets\":\"dist\"}"; s "dist/a.txt" "x" ]);
      create
        (obj
           [
             s "artifact.json" "{\"assets\":\"dist\",\"spa\":true}";
             s "dist/a.txt" "x";
           ]);
      create
        (obj
           [
             s "artifact.json"
               "{\"server\":\"server.js\",\"bindings\":[{\"name\":\"DB\",\"kind\":\"sqlite\",\"migrations\":[\"migrations\"]}]}";
             s "server.js" "code";
             s "migrations/001.sql" "sql";
           ]);
      create
        (obj
           [
             s "artifact.json" "{\"bindings\":[]}";
             s "index.html" "x";
           ]);
      create
        (obj
           [
             s "artifact.json" "{\"assets\":\"dist\",\"server\":\"dist\"}";
             s "dist/index.html" "x";
           ]);
      create
        (obj
           [
             s "artifact.json" "{\"assets\":\"dist\"}";
             s "other/index.html" "x";
           ]);
      create
        (obj
           [
             s "artifact.json" "{\"server\":\"server.js\"}";
             s "index.html" "x";
           ]);
      create
        (obj
           [
             s "artifact.json"
               "{\"server\":\"server.js\",\"bindings\":[{\"name\":\"DB\",\"kind\":\"sqlite\",\"migrations\":[\"migrations\"]}]}";
             s "server.js" "code";
           ]);
      create (obj [ s "artifact.json" "not json"; s "index.html" "x" ]);
      create (obj [ s "artifact.json" "[1,2]"; s "index.html" "x" ]);
      create
        (obj
           [ s "artifact.json" "{\"assets\":5}"; s "index.html" "x" ]);
      create
        (obj
           [ s "artifact.json" "{\"spa\":\"yes\"}"; s "index.html" "x" ]);
      create
        (obj
           [
             s "artifact.json"
               "{\"server\":\"s.js\",\"bindings\":[{\"kind\":\"sqlite\"}]}";
             s "s.js" "x";
           ]);
      create
        (obj
           [
             s "artifact.json"
               "{\"server\":\"s.js\",\"bindings\":[{\"name\":\"DB\",\"kind\":\"nope\"}]}";
             s "s.js" "x";
           ]);
      create
        (obj
           [
             s "artifact.json"
               "{\"server\":\"s.js\",\"bindings\":[{\"name\":\"DB\",\"kind\":\"kv\",\"migrations\":[5]}]}";
             s "s.js" "x";
           ]);
      create
        (obj
           [
             s "artifact.json"
               "{\"server\":\"s.js\",\"crons\":[{\"path\":5}]}";
             s "s.js" "x";
           ]);
      create
        (obj
           [
             s "artifact.json"
               "{\"server\":\"s.js\",\"crons\":[{\"schedule\":\"0 * * * *\",\"path\":5}]}";
             s "s.js" "x";
           ]);
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "x" ]);
             s "title" "Entry";
             s "provider" "cloud";
             s "entry" "missing.html";
           ]);
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "x" ]);
             s "title" "Entry";
             s "provider" "cloud";
             s "entry" "../index.html";
           ]))

let seed_record id (record : W.artifact_record) =
  W.artifact_record_save id record;
  sessions_seen := !sessions_seen

let base_record : W.artifact_record =
  {
    provider = "cloud";
    title = "Seeded";
    url = "https://cloud.example/art/seed";
    entry = "index.html";
    visibility = "public";
    destination = "dest-cloud";
    session_id = Some "ses_caller";
    time_created = 1699000000000L;
    time_updated = 1699500000000L;
    files =
      [
        ("index.html", "<h1>seed</h1>");
        ("app.js", "seed-js");
        ("big.bin", String.make 70000 'z');
        ("raw.bin", "\xff\xfe binary");
      ];
    manifest =
      Json.Object
        [
          ("spa", Json.Bool false);
          ("bindings", Json.Array []);
          ("crons", Json.Array []);
        ];
    receipt = Some (Json.Object [ ("r", Json.Number "7") ]);
  }

let () =
  case "artifact-provider-read-live" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          cloud_provider
            ~reads:
              [
                Ok
                  [
                    ("index.html", "<h1>live</h1>");
                    ("new.txt", "fresh");
                  ];
              ]
            ();
        ]
        ();
      seed_record "art_seed" base_record;
      let env = mk_env store deep server_state in
      run env "opencode.artifact_read" (obj [ s "id" "art_seed" ]))

let () =
  case "artifact-provider-read-assets" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          cloud_provider
            ~reads:[ Ok [ ("index.html", "<h1>live</h1>") ] ] ();
        ]
        ();
      seed_record "art_seed"
        {
          base_record with
          files =
            [
              ("artifact.json", "{\"assets\":\"dist\"}");
              ("dist/index.html", "<h1>old</h1>");
              ("dist/app.js", "old-js");
              ("server.js", "code");
            ];
          manifest =
            Json.Object
              [
                ("assets", Json.String "dist");
                ("spa", Json.Bool false);
                ("bindings", Json.Array []);
                ("crons", Json.Array []);
              ];
        };
      let env = mk_env store deep server_state in
      run env "opencode.artifact_read" (obj [ s "id" "art_seed" ]))

let () =
  case "artifact-provider-read-snapshot-fallback" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          cloud_provider
            ~destinations:[ Ok "other-dest" ]
            ~reads:[ Error "live gone" ] ();
        ]
        ();
      seed_record "art_seed" base_record;
      let env = mk_env store deep server_state in
      run env "opencode.artifact_read" (obj [ s "id" "art_seed" ]))

let () =
  case "artifact-provider-read-errors" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          cloud_provider
            ~destinations:[ Error "dest exploded"; Ok "dest-cloud" ]
            ~reads:[ Error "read exploded" ] ();
        ]
        ();
      seed_record "art_seed" { base_record with files = [] };
      let env = mk_env store deep server_state in
      run env "opencode.artifact_read" (obj [ s "id" "art_seed" ]);
      run env "opencode.artifact_read" (obj [ s "id" "art_seed" ]);
      run env "opencode.artifact_read" (obj [ s "id" "art_unknown" ]))

let () =
  case "artifact-provider-read-no-record" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          cloud_provider
            ~reads:[ Ok [ ("index.html", "live only") ] ] ();
        ]
        ();
      let env = mk_env store deep server_state in
      run env "opencode.artifact_read" (obj [ s "id" "art_fresh" ]))

let () =
  case "artifact-provider-read-pinned-elsewhere" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [ cloud_provider ~destinations:[ Ok "moved-dest" ] () ]
        ();
      seed_record "art_seed" { base_record with files = [] };
      let env = mk_env store deep server_state in
      run env "opencode.artifact_read" (obj [ s "id" "art_seed" ]))

let () =
  case "artifact-provider-update" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          cloud_provider
            ~updates:
              [
                Ok
                  {
                    Artifact_provider.url = None;
                    receipt = Some (Json.String "r2");
                  };
              ]
            ();
        ]
        ();
      allow_publish ();
      seed_record "art_seed" base_record;
      let env = mk_env store deep server_state in
      run env "opencode.artifact_update"
        (obj
           [
             s "id" "art_seed";
             ("files", obj [ s "index.html" "<h1>v2</h1>" ]);
           ]);
      run env "opencode.artifact_read" (obj [ s "id" "art_seed" ]))

let () =
  case "artifact-provider-update-carried" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers [ cloud_provider () ] ();
      allow_publish ();
      seed_record "art_seed"
        {
          base_record with
          files =
            [
              ("artifact.json", "{\"assets\":\"dist\"}");
              ("dist/index.html", "<h1>old</h1>");
              ("dist/big.bin", String.make 70000 'z');
              ("dist/raw.bin", "\xff\xfe");
            ];
          manifest =
            Json.Object
              [
                ("assets", Json.String "dist");
                ("spa", Json.Bool false);
                ("bindings", Json.Array []);
                ("crons", Json.Array []);
              ];
        };
      let env = mk_env store deep server_state in
      run env "opencode.artifact_update"
        (obj
           [
             s "id" "art_seed";
             ( "files",
               obj
                 [
                   s "artifact.json" "{\"assets\":\"dist\"}";
                   s "dist/index.html" "<h1>v2</h1>";
                 ] );
             s "title" "Carried";
           ]))

let () =
  case "artifact-provider-update-complete" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers [ cloud_provider () ] ();
      allow_publish ();
      seed_record "art_seed" base_record;
      let env = mk_env store deep server_state in
      run env "opencode.artifact_update"
        (obj
           [
             s "id" "art_seed";
             s "directory" "../art/plain";
             s "title" "From Folder";
           ]))

let () =
  case "artifact-provider-update-refusals" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          cloud_provider
            ~destinations:
              [ Ok "moved-dest"; Ok "dest-cloud"; Ok "dest-cloud" ]
            ~reads:[ Error "not there"; Ok [ ("index.html", "x") ] ]
            ~updates:[ Error "update exploded" ]
            ();
        ]
        ();
      allow_publish ();
      seed_record "art_seed" base_record;
      seed_record "art_unpinned" { base_record with destination = "" };
      let env = mk_env store deep server_state in
      run env "opencode.artifact_update"
        (obj
           [
             s "id" "art_seed";
             ("files", obj [ s "index.html" "v2" ]);
           ]);
      run env "opencode.artifact_update"
        (obj
           [
             s "id" "art_unpinned";
             ("files", obj [ s "index.html" "v2" ]);
           ]);
      run env "opencode.artifact_update"
        (obj
           [
             s "id" "art_unpinned";
             ("files", obj [ s "index.html" "v2" ]);
           ]);
      run env "opencode.artifact_update"
        (obj
           [
             s "id" "art_seed";
             ("files", obj [ s "index.html" "v2" ]);
             s "title" "  ";
           ]);
      run env "opencode.artifact_update"
        (obj [ s "id" "art_seed"; ("files", obj []) ]))

let () =
  case "artifact-provider-delete" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers
        [
          cloud_provider
            ~destinations:[ Ok "dest-cloud"; Ok "moved-dest"; Error "dest fail" ]
            ~deletes:[ Ok (); Error "delete exploded" ]
            ();
        ]
        ();
      seed_record "art_seed" base_record;
      let env = mk_env store deep server_state in
      run env "opencode.artifact_delete" (obj [ s "id" "art_seed" ]);
      seed_record "art_seed" base_record;
      run env "opencode.artifact_delete" (obj [ s "id" "art_seed" ]);
      run env "opencode.artifact_delete" (obj [ s "id" "art_seed" ]);
      run env "opencode.artifact_delete" (obj [ s "id" "art_unknown" ]))

let () =
  case "artifact-records-kv" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      set_providers [ cloud_provider () ] ();
      allow_publish ();
      let db = Sqlite_store.make () in
      dbs_seen := db :: !dbs_seen;
      W.artifact_record_db := Some db;
      let env = mk_env store deep server_state in
      run env "opencode.artifact_create"
        (obj
           [
             ("files", obj [ s "index.html" "persisted" ]);
             s "title" "Persisted";
             s "provider" "cloud";
           ]);
      (* simulate restart: memory tables cleared, kv remains *)
      Hashtbl.clear W.artifact_records;
      Hashtbl.clear W.artifact_recorded_provider;
      line "after-restart";
      (match W.artifact_record_load "art_asc000001" with
       | Some record -> line (show_record "art_asc000001" record)
       | None -> line "load none");
      (match W.artifact_provider_for_id "art_asc000001" with
       | Some provider -> line ("provider-for-id " ^ provider.id)
       | None -> line "provider-for-id -");
      W.artifact_record_remove "art_asc000001";
      line "after-remove";
      (match W.artifact_record_load "art_asc000001" with
       | Some _ -> line "load some"
       | None -> line "load none"))

let () =
  case "artifact-record-of-json" (fun () ->
      let show label json =
        line
          (Printf.sprintf "%s -> %s" label
             (match W.artifact_record_of_json json with
              | None -> "-"
              | Some record -> show_record "art_x" record))
      in
      show "empty" (Json.Object []);
      show "no-provider" (Json.Object [ ("title", Json.String "T") ]);
      show "minimal"
        (Json.Object [ ("provider", Json.String "cloud") ]);
      show "full"
        (Json.Object
           [
             ("provider", Json.String "cloud");
             ("title", Json.String "T");
             ("url", Json.String "u");
             ("entry", Json.String "e.html");
             ("visibility", Json.String "private");
             ("destination", Json.String "d");
             ("sessionID", Json.String "ses_1");
             ("timeCreated", Json.Number "123");
             ("timeUpdated", Json.Number "notnum");
             ( "files",
               Json.Object
                 [ ("a.txt", Json.String "A"); ("b.txt", Json.Number "3") ]
             );
             ("manifest", Json.Object [ ("spa", Json.Bool true) ]);
             ("receipt", Json.String "rcpt");
           ]);
      show "files-nonobj"
        (Json.Object
           [ ("provider", Json.String "p"); ("files", Json.Array []) ]);
      show "nonobj" (Json.String "x");
      let record =
        {
          base_record with
          session_id = None;
          receipt = None;
          files = [ ("a", "1") ];
        }
      in
      line ("record-json " ^ Json.to_string (W.artifact_record_json record));
      line
        ("info-json "
        ^ Json.to_string (W.artifact_info_json ~id:"art_1" base_record));
      line
        ("info-json-nosession "
        ^ Json.to_string (W.artifact_info_json ~id:"art_2" record)))

let () =
  case "artifact-destination-support-direct" (fun () ->
      let provider =
        script_provider "cloud"
          ~capabilities:[ "static" ] ~audiences:[ "local" ]
          ~default_audience:"local"
          ~destinations:[ Ok "has?mark"; Error "dest err" ]
          ()
      in
      set_providers
        [
          provider;
          script_provider "full"
            ~capabilities:[ "static"; "spa"; "cron" ]
            ~audiences:[ "public" ] ~default_audience:"public" ();
          script_provider "partial"
            ~capabilities:[ "static"; "spa" ] ~audiences:[ "local" ]
            ~default_audience:"local" ();
        ]
        ();
      let target : Artifact_provider.target =
        { id = "art_1"; title = "T"; receipt = None }
      in
      (match W.destination_of provider target with
       | Ok dest -> line ("dest ok " ^ esc dest)
       | Error message -> line ("dest err " ^ esc message));
      (match W.destination_of provider target with
       | Ok dest -> line ("dest ok " ^ esc dest)
       | Error message -> line ("dest err " ^ esc message));
      let show_support needs visibility chosen =
        match W.require_support provider needs visibility chosen with
        | Ok () -> line "support ok"
        | Error message -> line ("support err " ^ esc message)
      in
      show_support [ "static" ] "local" None;
      show_support [ "static"; "spa" ] "local" None;
      show_support [ "static" ] "public" (Some "public");
      show_support [ "spa"; "cron" ] "public" (Some "public");
      show_support [ "spa"; "cron" ] "public" None;
      show_support [ "nope" ] "local" None;
      (match
         W.authorize_publish provider ~destination:"d" ~visibility:"local"
           ~title:"T"
       with
       | Ok () -> line "auth ok"
       | Error message -> line ("auth err " ^ esc message));
      allow_publish ();
      (match
         W.authorize_publish provider ~destination:"d" ~visibility:"local"
           ~title:"T"
       with
       | Ok () -> line "auth ok"
       | Error message -> line ("auth err " ^ esc message)))

let () =
  case "artifact-body-direct" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      line
        ("body "
        ^ Json.to_string
            (W.artifact_body env
               (obj
                  [
                    s "title" "T";
                    s "entry" "e.html";
                    s "provider" "cloud";
                    s "visibility" "public";
                  ])
               [ ("a.txt", "A") ]));
      line
        ("body-complete "
        ^ Json.to_string
            (W.artifact_body ~complete:true env (obj []) []));
      line
        ("bundle-err "
        ^ esc
            (W.bundle_error_message
               (Server_gap.artifact_invalid ~field:"files" "bad bundle")));
      line
        ("bundle-err-raw "
        ^ esc
            (W.bundle_error_message
               { Http_server.status = 500; headers = []; body = "raw body" }));
      line
        ("bundle-err-nomsg "
        ^ esc
            (W.bundle_error_message
               (Http_server.json_response ~status:400
                  (Json.Object [ ("x", Json.Number "1") ])))))

let () =
  case "artifact-unknown-path" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run_outcome (fun () ->
          W.artifact env "opencode.artifact_bogus" (obj []));
      run env "opencode.artifact_bogus" (obj []))

(* ---------- automation ---------- *)

let automation_item id project_id =
  Json.Object
    [
      ("id", Json.String id);
      ("name", Json.String ("Auto " ^ id));
      ( "trigger",
        Json.Object
          [ ("type", Json.String "cron"); ("schedule", Json.String "0 * * * *") ]
      );
      ("tz", Json.String "UTC");
      ( "action",
        Json.Object
          [
            ("type", Json.String "prompt");
            ("text", Json.String "run it");
            ("to", Json.Object [ ("session", Json.String "ses_caller") ]);
          ] );
      ("status", Json.String "active");
      ("nextDueAt", Json.Number "1700003600000");
      ("runCount", Json.Number "2");
      ("projectID", Json.String project_id);
      ("directory", Json.String (tree ^ "/proj"));
      ("sessionID", Json.String "ses_caller");
    ]

let () =
  case "automation-list" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      Server_gap.seed server_state "automation"
        [
          automation_item "a1" "proj-1";
          automation_item "a2" "proj-2";
          Json.Object [ ("id", Json.String "a3"); ("name", Json.String "NoProj") ];
        ];
      let env = mk_env store deep server_state in
      run env "automation.list" (obj []))

let () =
  case "automation-create" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      server_state.automation_queue <-
        [
          scripted_json 200 (data_json (automation_item "a9" "proj-1"));
          scripted_json 400
            (Json.Object
               [
                 ("_tag", Json.String "InvalidRequestError");
                 ("message", Json.String "bad trigger");
               ]);
        ];
      let env = mk_env store deep server_state in
      run env "automation.create"
        (obj
           [
             s "name" "Nightly";
             ("trigger", obj [ s "type" "cron"; s "schedule" "0 0 * * *" ]);
             ("action", obj [ s "type" "prompt"; s "text" "go" ]);
           ]);
      run env "automation.create" (obj [ s "name" "Bad" ]);
      run env "automation.create" (arr [ Message.Int 1 ]))

let () =
  case "automation-update-pause-resume-delete" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      Server_gap.seed server_state "automation"
        [ automation_item "a1" "proj-1"; automation_item "a2" "proj-2" ];
      server_state.automation_queue <-
        [
          scripted_json 200 (data_json (automation_item "a1" "proj-1"));
          scripted_json 200
            (data_json
               (Json.Object
                  [
                    ("id", Json.String "a1");
                    ("status", Json.String "paused");
                  ]));
          scripted 500 "resume failed";
          scripted_json 200 (data_json (Json.Object [ ("removed", Json.Bool true) ]));
          scripted 500 "delete failed";
        ];
      let env = mk_env store deep server_state in
      run env "automation.update"
        (obj [ s "id" "a1"; s "name" "Renamed" ]);
      run env "automation.pause" (obj [ s "id" "a1" ]);
      run env "automation.resume" (obj [ s "id" "a1" ]);
      run env "automation.delete" (obj [ s "id" "a1" ]);
      run env "automation.delete" (obj [ s "id" "a1" ]);
      run env "automation.update" (obj [ s "id" "a2" ]);
      run env "automation.pause" (obj [ s "id" "missing" ]);
      run env "automation.bogus" (obj []))

let () =
  case "automation-disabled" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run env "automation.list" (obj []);
      server_state.flags <-
        Json.Object [ ("automations", Json.Bool false) ];
      run env "automation.list" (obj []);
      server_state.automation_directory_config <-
        Some (fun directory -> if directory = tree ^ "/proj" then Some true else None);
      run env "automation.list" (obj []);
      server_state.automation_directory_config <-
        Some (fun _ -> Some false);
      run env "automation.list" (obj []);
      server_state.automation_directory_config <- Some (fun _ -> None);
      run env "automation.list" (obj []))

let () =
  case "automation-no-caller" (fun () ->
      let store, deep, server_state = fresh () in
      let env = mk_env store deep server_state in
      run env "automation.list" (obj []);
      run env "automation.create" (obj [ s "name" "X" ]))

let () =
  case "automation-project-from-caller" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller =
        mk_session store "ses_caller" ~projectID:"proj-9"
          ~directory:(tree ^ "/dest/gitproj") ()
      in
      Server_gap.seed server_state "automation"
        [ automation_item "a1" "proj-1"; automation_item "a9" "proj-9" ];
      server_state.automation_queue <-
        [ scripted_json 200 (data_json (automation_item "a10" "proj-9")) ];
      let env = mk_env store deep server_state in
      run env "automation.list" (obj []);
      run env "automation.create" (obj [ s "name" "P9" ]);
      line
        (Printf.sprintf "state project=%s directory=%s" server_state.project_id
           server_state.directory))

(* ---------- machine ---------- *)

let mk_machine registry name ?(home = "/home/remote") ?(alive = true)
    ?key ?refused ?describe ?(files = []) ?(read_errors = [])
    ?(write_errors = []) () =
  let connection : Machine_link.connection =
    {
      machine = name;
      hello =
        {
          Machine_link.protocol = 1;
          os = "linux";
          arch = "x64";
          home;
          shell = Some "/bin/bash";
          instance = "inst-" ^ name;
          version = Some "1.2.3";
          capabilities = [];
          raw = Json.Object [];
        };
      alive;
      describe;
      files = Hashtbl.create 4;
      read_errors;
      write_errors;
    }
  in
  List.iter (fun (path, content) -> Hashtbl.replace connection.files path content) files;
  Machine_link.add_entry registry
    { Machine_link.name; key; connection = Some connection; refused };
  connection

let machine_env store deep (server_state : Server_gap.state) registry =
  machines_seen := Some registry;
  server_state.registry <- Some registry;
  mk_env store deep server_state

let () =
  case "machine-list" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let registry = Machine_link.make_registry () in
      let _ = mk_machine registry "zeta" () in
      let _ =
        mk_machine registry "alpha"
          ~describe:(Json.Object [ ("type", Json.String "iroh") ])
          ()
      in
      Machine_link.add_entry registry
        {
          Machine_link.name = "offline-key";
          key = Some "k";
          connection = None;
          refused = None;
        };
      Machine_link.add_entry registry
        {
          Machine_link.name = "unpaired";
          key = None;
          connection = None;
          refused = None;
        };
      Machine_link.add_entry registry
        {
          Machine_link.name = "refused";
          key = Some "k";
          connection = None;
          refused =
            Some (Machine_link.Protocol_mismatch { worker = 2; server = 1 });
        };
      Machine_link.add_entry registry
        {
          Machine_link.name = "refused2";
          key = None;
          connection = None;
          refused = Some Machine_link.Protocol_error;
        };
      let _ = mk_machine registry "dead" ~alive:false () in
      let env = machine_env store deep server_state registry in
      run env "machine.list" (obj []))

let () =
  case "machine-list-empty" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run env "machine.list" (obj []);
      run env "machine.list" (obj []))

let () =
  case "machine-copy-local" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run env "machine.copy"
        (obj
           [
             s "from" "../machine-src/copy1.txt";
             s "to" "../machine-dst/copy1.txt";
           ]);
      run env "machine.copy"
        (obj
           [
             s "from" "../machine-src/copy1.txt";
             s "to" "../machine-dst/nested/copy1.txt";
           ]);
      run env "machine.copy"
        (obj [ s "from" "../machine-src/missing.txt"; s "to" "../machine-dst/x.txt" ]);
      run env "machine.copy"
        (obj [ s "from" "../machine-src/dir"; s "to" "../machine-dst/x.txt" ]);
      run env "machine.copy"
        (obj [ s "from" "../machine-src/copy1.txt"; s "to" "../machine-dst" ]);
      run env "machine.copy"
        (obj
           [
             s "from" "local:../machine-src/copy1.txt";
             s "to" "local:../machine-dst/copy2.txt";
           ]);
      dump_fs
        [
          "machine-dst/copy1.txt";
          "machine-dst/copy2.txt";
          "machine-dst/nested/copy1.txt";
          "machine-src/copy1.txt";
        ])

let () =
  case "machine-move-local" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run env "machine.move"
        (obj
           [
             s "from" "../machine-src/move1.txt";
             s "to" "../machine-dst/move1.txt";
           ]);
      run env "machine.move"
        (obj
           [
             s "from" "../machine-src/move1.txt";
             s "to" "../machine-dst/move2.txt";
           ]);
      dump_fs [ "machine-src/move1.txt"; "machine-dst/move1.txt" ])

let () =
  case "machine-copy-remote" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let registry = Machine_link.make_registry () in
      let _ =
        mk_machine registry "box1" ~home:"/home/box"
          ~files:
            [
              ("/home/box/notes.txt", "remote notes");
              ("/data/big.txt", "big content");
            ]
          ~read_errors:[ "/data/secret.txt" ]
          ~write_errors:[ "/data/readonly.txt" ]
          ()
      in
      let _ =
        mk_machine registry "box2" ~home:"/home/box2"
          ~files:[ ("/home/box2/a.txt", "A") ] ()
      in
      let env = machine_env store deep server_state registry in
      run env "machine.copy"
        (obj [ s "from" "box1:~/notes.txt"; s "to" "../machine-dst/notes.txt" ]);
      run env "machine.copy"
        (obj [ s "from" "box1:/data/big.txt"; s "to" "box2:~/big.txt" ]);
      run env "machine.copy"
        (obj [ s "from" "box1:~/notes.txt"; s "to" "box1:/data/readonly.txt" ]);
      run env "machine.copy"
        (obj [ s "from" "box1:/data/secret.txt"; s "to" "../machine-dst/s.txt" ]);
      run env "machine.copy"
        (obj [ s "from" "ghost:/x.txt"; s "to" "../machine-dst/g.txt" ]);
      run env "machine.move"
        (obj [ s "from" "box2:~/a.txt"; s "to" "../machine-dst/a.txt" ]);
      run env "machine.copy"
        (obj [ s "from" "box1:~"; s "to" "../machine-dst/home.txt" ]);
      dump_fs [ "machine-dst/notes.txt"; "machine-dst/a.txt" ])

let () =
  case "machine-move-remote" (fun () ->
      let store, deep, server_state = fresh () in
      let registry = Machine_link.make_registry () in
      let _ =
        mk_machine registry "box1" ~home:"/home/box"
          ~files:
            [
              ("/home/box/notes.txt", "remote notes\n");
              ("/home/box/keep.txt", "keep\n");
            ]
          ()
      in
      let env = machine_env store deep server_state registry in
      run env "machine.move"
        (obj
           [ s "from" "box1:~/notes.txt"; s "to" "../machine-dst/moved.txt" ]);
      run env "machine.move"
        (obj
           [ s "from" "../machine-src/copy1.txt"; s "to" "box1:~/up.txt" ]);
      run env "machine.copy"
        (obj [ s "from" "box1:~/keep.txt"; s "to" "../machine-dst" ]);
      run env "machine.copy"
        (obj
           [ s "from" "box1:~/keep.txt"; s "to" "../machine-dst/nodir/x.txt" ]);
      dump_fs [ "machine-dst/moved.txt"; "machine-src/copy1.txt" ]);

  case "machine-transfer-checks" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run env "machine.copy" (obj [ s "from" ""; s "to" "x" ]);
      run env "machine.copy" (obj [ s "from" "x"; s "to" "" ]);
      run env "machine.copy" (obj []);
      run env "machine.copy" (obj [ s "from" "a"; s "to" "a" ]);
      run env "machine.move"
        (obj [ s "from" "box:/x"; s "to" "box:/x" ]))

let () =
  case "machine-forward" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let registry = Machine_link.make_registry () in
      let _ = mk_machine registry "box1" () in
      let _ = mk_machine registry "box2" () in
      registry.forward_queue <- [ Ok "fwd-1"; Error "peer failed" ];
      let env = machine_env store deep server_state registry in
      run env "machine.forward"
        (obj
           [
             ("from", obj [ s "machine" "box1"; i "port" 8080 ]);
             ("to", obj [ s "machine" "box2"; i "port" 3000 ]);
           ]);
      run env "machine.forward"
        (obj
           [
             ("from", obj [ s "machine" "box1"; i "port" 8080 ]);
             ("to", obj [ s "machine" "box2"; i "port" 3000 ]);
           ]);
      run env "machine.forward"
        (obj
           [
             ("from", obj [ s "machine" "ghost"; i "port" 8080 ]);
             ("to", obj [ s "machine" "box2"; i "port" 3000 ]);
           ]);
      run env "machine.forward"
        (obj [ ("from", obj [ s "machine" "box1" ]) ]);
      run env "machine.forward" (obj []);
      run env "machine.unforward" (obj [ s "id" "fwd-1" ]);
      run env "machine.unforward" (obj [ s "id" "fwd-1" ]);
      run env "machine.unforward" (obj []);
      run env "machine.bogus" (obj []))

let () =
  case "machine-direct" (fun () ->
      let show_split path =
        let machine, rest = W.split_machine_path path in
        line
          (Printf.sprintf "split %s -> %s %s" (esc path)
             (match machine with None -> "-" | Some m -> m)
             (esc rest))
      in
      List.iter show_split
        [
          "box:/x/y"; "local:/x"; "local:rel"; "/abs/path"; "rel/path";
          "box:"; "a:b:c"; "UP:/x"; "box-1:/x"; "box_1:/x";
        ];
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let registry = Machine_link.make_registry () in
      let connection = mk_machine registry "box1" ~home:"/home/box" () in
      let env = machine_env store deep server_state registry in
      List.iter
        (fun path ->
          line
            (Printf.sprintf "expand %s -> %s" (esc path)
               (esc (W.expand_remote_home connection path))))
        [ "~"; "~/x"; "~root"; "/abs"; "rel"; "~/"; "~//x" ];
      List.iter
        (fun (machine, absolute) ->
          line
            (Printf.sprintf "resource %s %s -> %s"
               (match machine with None -> "-" | Some m -> m)
               (esc absolute)
               (esc (W.machine_resource env machine absolute))))
        [
          (None, tree ^ "/proj");
          (None, tree ^ "/proj/sub/x.txt");
          (None, tree ^ "/outside/x.txt");
          (Some "box1", "/home/box/x.txt");
        ])

(* ---------- MCP ---------- *)

let mcp_resource server name uri ?description ?mime_type () : Mcp.resource =
  {
    Mcp.server;
    name;
    uri;
    title = None;
    description;
    mime_type;
    raw = Json.Object [];
  }

let mcp_template server name uri_template ?description ?mime_type () :
    Mcp.resource_template =
  {
    Mcp.server;
    name;
    uri_template;
    title = None;
    description;
    mime_type;
    raw = Json.Object [];
  }

let mcp_fixture () =
  let alpha = Mcp_wiring.make_server "alpha" in
  alpha.connection <- Some Mcp_wiring.Connected;
  alpha.catalog_result <-
    Ok
      ( [
          mcp_resource "alpha" "Doc" "file:///doc.md"
            ~description:"A doc" ~mime_type:"text/markdown" ();
          mcp_resource "alpha" "Hidden" "skill://sk/file.md" ();
          mcp_resource "alpha" "App" "ui://app/main" ();
          mcp_resource "alpha" "Plain" "data://plain" ();
        ],
        [
          mcp_template "alpha" "Tpl" "file:///{path}" ();
          mcp_template "alpha" "HiddenTpl" "skill://sk/{p}" ();
        ] );
  let beta = Mcp_wiring.make_server "beta" in
  beta.connection <- Some Mcp_wiring.Connected;
  beta.catalog_result <- Error "catalog exploded";
  let gamma = Mcp_wiring.make_server "gamma" in
  ({ Mcp_wiring.servers = [ alpha; beta; gamma ] }, alpha, beta, gamma)

let () =
  case "mcp-list-resources" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let registry, _alpha, _beta, _gamma = mcp_fixture () in
      let env = mk_env ~mcp_registry:registry store deep server_state in
      run env "opencode.list_mcp_resources" (obj []);
      run env "opencode.list_mcp_resources" (obj [ s "server" "alpha" ]);
      run env "opencode.list_mcp_resources" (obj [ s "server" "beta" ]);
      run env "opencode.list_mcp_resources" (obj [ s "server" "gamma" ]);
      run env "opencode.list_mcp_resources" (obj [ s "server" "nope" ]);
      Permission.leaf_authorizer :=
        Some (fun _ -> Error "mcp denied");
      run env "opencode.list_mcp_resources" (obj []))

let () =
  case "mcp-read-resource" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let registry, alpha, _beta, _gamma = mcp_fixture () in
      alpha.read_queue <-
        [
          Ok
            (Some
               {
                 Mcp.server = "alpha";
                 uri = "file:///doc.md";
                 contents =
                   [
                     Mcp.Resource_text
                       {
                         uri = "file:///doc.md";
                         text = "# Doc\nbody";
                         mime_type = Some "text/markdown";
                         meta =
                           Some
                             (Json.Object [ ("csp", Json.String "self") ]);
                       };
                   ];
               });
          Ok
            (Some
               {
                 Mcp.server = "alpha";
                 uri = "img://pic";
                 contents =
                   [
                     Mcp.Resource_blob
                       {
                         uri = "img://pic";
                         blob = "aGVsbG8=";
                         mime_type = Some "image/png; charset=binary";
                         meta = None;
                       };
                     Mcp.Resource_blob
                       {
                         uri = "img://pic2";
                         blob = "AAAA";
                         mime_type = Some "application/octet-stream";
                         meta = None;
                       };
                     Mcp.Resource_text
                       {
                         uri = "img://cap";
                         text = "caption";
                         mime_type = None;
                         meta = None;
                       };
                   ];
               });
          Ok
            (Some
               {
                 Mcp.server = "alpha";
                 uri = "doc://pdf";
                 contents =
                   [
                     Mcp.Resource_blob
                       {
                         uri = "doc://pdf";
                         blob = "JVBERi0=";
                         mime_type = Some "application/pdf";
                         meta = None;
                       };
                   ];
               });
          Error "read exploded";
          Ok None;
        ];
      let env = mk_env ~mcp_registry:registry store deep server_state in
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "file:///doc.md" ]);
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "img://pic" ]);
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "doc://pdf" ]);
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "file:///x" ]);
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "file:///x" ]);
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "gamma"; s "uri" "file:///x" ]);
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "nope"; s "uri" "file:///x" ]);
      run env "opencode.read_mcp_resource" (obj []))

let () =
  case "mcp-read-skill-guard" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let registry, alpha, _beta, _gamma = mcp_fixture () in
      alpha.read_queue <-
        [
          Ok
            (Some
               {
                 Mcp.server = "alpha";
                 uri = "skill://real/file.md";
                 contents =
                   [
                     Mcp.Resource_text
                       {
                         uri = "skill://real/file.md";
                         text = "real skill file";
                         mime_type = None;
                         meta = None;
                       };
                   ];
               });
        ];
      W.skill_virtual := (fun id -> id = "virtual-skill");
      let env = mk_env ~mcp_registry:registry store deep server_state in
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "skill://virtual-skill/SKILL.md" ]);
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "skill://real/file.md" ]);
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "skill:///no-id" ]);
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "skill://onlyid" ]);
      Permission.leaf_authorizer := Some (fun _ -> Error "read denied");
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "skill://virtual-skill/SKILL.md" ]);
      run env "opencode.read_mcp_resource"
        (obj [ s "server" "alpha"; s "uri" "file:///doc.md" ]))

let () =
  case "mcp-events" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let registry, _alpha, _beta, _gamma = mcp_fixture () in
      let env = mk_env ~mcp_registry:registry store deep server_state in
      run env "opencode.list_mcp_events" (obj [ s "server" "alpha" ]);
      run env "opencode.list_mcp_events" (obj [ s "server" "gamma" ]);
      run env "opencode.list_mcp_events" (obj [ s "server" "nope" ]);
      run env "opencode.list_mcp_events" (obj []);
      Permission.leaf_authorizer := Some (fun _ -> Error "events denied");
      run env "opencode.list_mcp_events" (obj [ s "server" "alpha" ]);
      run env "opencode.bogus_mcp" (obj []))

(* ---------- dispatch / gates ---------- *)

let () =
  case "dispatch-gates" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let gates : Tool_namespace.gates =
        {
          machines = false;
          automations = false;
          artifacts = false;
          session_search = false;
        }
      in
      let env = mk_env ~gates store deep server_state in
      run env "machine.list" (obj []);
      run env "automation.list" (obj []);
      run env "opencode.artifact_create" (obj []);
      run env "opencode.session.search" (obj []);
      run env "opencode.session.read" (obj [ s "sessionID" "ses_caller" ]);
      run env "opencode.session.rename" (obj [ s "title" "Still works" ]);
      run env "opencode.models" (obj []);
      run env "opencode.list_mcp_resources" (obj []))

let () =
  case "dispatch-local-environment" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      W.local_environment := (false, true);
      run env "opencode.session.move"
        (obj [ s "directory" (tree ^ "/dest/existing") ]);
      run env "opencode.session.create" (obj []);
      run env "opencode.session.prompt"
        (obj [ s "sessionID" "ses_caller"; s "text" "x" ]);
      run env "opencode.worktree_list" (obj []);
      run env "machine.list" (obj []);
      W.local_environment := (true, false);
      run env "machine.list" (obj []);
      run env "automation.list" (obj []);
      run env "opencode.session.move"
        (obj [ s "directory" (tree ^ "/dest/existing") ]);
      W.local_environment := (false, false);
      run env "opencode.artifact_create" (obj []);
      run env "opencode.session.rename" (obj [ s "title" "T" ]))

let () =
  case "dispatch-unknown" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run env "opencode.bogus" (obj []);
      run env "machine.bogus" (obj []);
      run env "automation.bogus" (obj []);
      run env "" (obj []);
      run env "opencode.session.bogus" (obj []);
      run env "Machine.list" (obj []))

let () =
  case "handler-input-shapes" (fun () ->
      let store, deep, server_state = fresh () in
      let _caller = caller_session store in
      let env = mk_env store deep server_state in
      run env "opencode.session.rename" (arr []);
      run env "opencode.session.rename" (Message.String "x");
      run env "opencode.session.move" Message.Null;
      run env "opencode.models" (Message.Int 3);
      run env "opencode.session.search" (arr [ Message.String "x" ]);
      run env "machine.copy" (arr []);
      run env "opencode.artifact_create" Message.Null)
