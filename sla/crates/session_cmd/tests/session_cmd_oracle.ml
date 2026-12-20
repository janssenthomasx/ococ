(* Differential oracle for the session_cmd SLA draft.
   Links the real lib/json.ml, lib/message.ml,
   lib/message_json.ml, lib/session.ml and lib/session_cmd.ml.
   lib/session_store.ml pulls Session_execution / Permission /
   Background_jobs / Session_environment / Fuzzy, so the store
   is the minimal in-memory stub between the STUB markers below
   (extracted by the run script as session_store.ml): it
   implements exactly the list/get/remove/put/find_message_owner
   semantics session_cmd observes, transcribed from
   lib/session_store.ml (Desc order by updated then id, take
   limit, preorder recursive remove, cached-history owner
   lookup). last_remove_ids is stub instrumentation recording
   the remove preorder the real backend delete would walk.
   Canonical lines: label|esc(payload). format_updated offsets
   are exercised through the real Unix.localtime by setting TZ
   (POSIX sign-inverted UTC offsets and America/New_York DST);
   the harness injects the matching offset in minutes. The
   import time.updated (real now) is normalized to NOW. *)

(* ==== SESSION_STORE_STUB_BEGIN ==== *)
type error = Not_found of string

type order = Asc | Desc

type parent_filter = All | Root | Parent of string

type t = {
  table : (string, Session.t) Hashtbl.t;
  mutable last_remove_ids : string list;
}

let create_store () = { table = Hashtbl.create 16; last_remove_ids = [] }

let get store session_id = Hashtbl.find_opt store.table session_id

let put store session =
  Hashtbl.replace store.table (Session.id session) session;
  session

let take limit items =
  let rec go n = function
    | [] -> []
    | _ when n <= 0 -> []
    | item :: rest -> item :: go (n - 1) rest
  in
  go limit items

let compare_sessions order a b =
  let by_updated =
    Int64.compare a.Session.time_updated b.Session.time_updated
  in
  let by =
    if by_updated <> 0 then by_updated
    else String.compare a.Session.id b.Session.id
  in
  match order with Asc -> by | Desc -> -by

let matches ~parent ~search ~directory ~project_id ~subpath ~archived session
    =
  (match parent with
   | All -> true
   | Root -> session.Session.parentID = None
   | Parent parent_id -> session.Session.parentID = Some parent_id)
  && (match directory with
      | None -> true
      | Some d -> session.Session.location.directory = d)
  && (match project_id with
      | None -> true
      | Some p -> session.Session.projectID = p)
  && (match subpath with
      | None -> true
      | Some sp -> session.Session.subpath = Some sp)
  && (match archived with
      | None -> true
      | Some true -> session.Session.time_archived <> None
      | Some false -> session.Session.time_archived = None)
  && match search with None | Some "" -> true | Some _ -> false

let list store ?(order = Desc) ?(parent = All) ?search ?directory
    ?project_id ?subpath ?archived ?(limit = 50) () =
  if limit <= 0 then []
  else
    Hashtbl.fold (fun _ session acc -> session :: acc) store.table []
    |> List.filter
         (matches ~parent ~search ~directory ~project_id ~subpath ~archived)
    |> List.sort (compare_sessions order)
    |> take limit

let children store session_id =
  list store ~parent:(Parent session_id) ~limit:max_int ()

let find_message_owner store message_id =
  Hashtbl.fold (fun _ session acc -> session :: acc) store.table []
  |> List.find_map (fun session ->
         Session.history session
         |> List.find_opt (fun message -> Message.id message = message_id)
         |> Option.map (fun message -> (Session.id session, message)))

let remove store session_id =
  match get store session_id with
  | None -> Error (Not_found session_id)
  | Some _ ->
      let seen = Hashtbl.create 16 in
      let rec collect id =
        if Hashtbl.mem seen id then []
        else begin
          Hashtbl.add seen id ();
          id
          :: List.concat_map
               (fun child -> collect (Session.id child))
               (children store id)
        end
      in
      let ids = collect session_id in
      store.last_remove_ids <- ids;
      List.iter (Hashtbl.remove store.table) ids;
      Ok ()
(* ==== SESSION_STORE_STUB_END ==== *)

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

let line label payload = Printf.printf "%s|%s\n%!" label (esc payload)

let attempt f = try "ok:" ^ f () with Failure msg -> "err:" ^ msg

let normalize_updated text =
  let needle = "\"updated\":" in
  let n = String.length text and m = String.length needle in
  let rec find i =
    if i + m > n then None
    else if String.sub text i m = needle then Some (i + m)
    else find (i + 1)
  in
  match find 0 with
  | None -> text
  | Some start ->
      let stop = ref start in
      while
        !stop < n
        && ((text.[!stop] >= '0' && text.[!stop] <= '9')
           || text.[!stop] = '-')
      do
        incr stop
      done;
      String.sub text 0 start ^ "NOW"
      ^ String.sub text !stop (n - !stop)

let base id created =
  { Message.id; metadata = None; time_created = created }

let model variant =
  { Message.id = "claude"; providerID = "anthropic"; variant }

let rich_messages () =
  let user =
    Message.User
      {
        base =
          {
            Message.id = "msg_u1";
            metadata = Some [ ("k", Message.String "v") ];
            time_created = 1700000001000L;
          };
        text = "hello secret";
        files =
          Some
            [
              Message.Object
                [
                  ("name", Message.String "f.txt");
                  ("description", Message.String "desc");
                  ("data", Message.String "DATA");
                  ( "source",
                    Message.Object
                      [
                        ("type", Message.String "file");
                        ("path", Message.String "/x");
                      ] );
                  ( "mention",
                    Message.Object
                      [
                        ("text", Message.String "@f.txt");
                        ("start", Message.Int 0);
                      ] );
                ];
              Message.Object [ ("name", Message.String "g.txt") ];
            ];
        agents =
          Some
            [
              Message.Object
                [
                  ("name", Message.String "agent1");
                  ( "mention",
                    Message.Object
                      [ ("text", Message.String "@agent1") ] );
                ];
            ];
        skills =
          Some
            [
              Message.Object
                [
                  ("name", Message.String "skill1");
                  ("text", Message.String "skill body");
                  ( "mention",
                    Message.Object
                      [ ("text", Message.String "@skill1") ] );
                ];
            ];
      }
  in
  let assistant =
    Message.Assistant
      {
        base = base "msg_a1" 1700000002000L;
        agent = "build";
        model = model (Some "high");
        credentialID = Some "cred1";
        content =
          [
            Message.Text
              {
                text = "answer text";
                native = Some [ ("n", Message.Int 1) ];
              };
            Message.Reasoning
              {
                text = "thinking text";
                native = Some [ ("r", Message.Int 2) ];
                time_created = Some 1700000002100L;
                time_completed = Some 1700000002200L;
              };
            Message.Compaction_part
              {
                provider = "anthropic";
                id = Some "cp1";
                encrypted = Some "enc";
                text = None;
              };
            Message.Tool
              {
                id = "call_1";
                name = "echo";
                executed = Some true;
                native = Some [ ("t", Message.Int 3) ];
                state =
                  Message.Completed
                    {
                      input =
                        [
                          ("q", Message.String "hi");
                          ("n", Message.Int 2);
                        ];
                      content =
                        [
                          Message.ToolText { text = "tool out" };
                          Message.ToolFile
                            {
                              uri = "file:///tmp/x";
                              mime = "text/plain";
                              name = Some "x.txt";
                            };
                        ];
                      metadata = Some [ ("m", Message.Int 1) ];
                    };
                time_created = 1700000002300L;
                time_ran = Some 1700000002400L;
                time_completed = Some 1700000002500L;
              };
          ];
        snapshot =
          Some
            {
              Message.start = Some "s1";
              end_ = Some "e1";
              files = Some [ "a.txt" ];
            };
        finish = Some "stop";
        rawFinish = Some "end_turn";
        native = Some [ ("nat", Message.Bool true) ];
        cost = Some 0.25;
        tokens =
          Some
            {
              Message.input = 100.7;
              output = 50.2;
              reasoning = 10.;
              cache_read = 5.;
              cache_write = 2.;
            };
        error = None;
        retry = None;
        time_first_token = Some 1700000002050L;
        time_streamed = Some 1700000002600L;
        time_completed = Some 1700000002700L;
      }
  in
  let unsettled =
    Message.Assistant
      {
        base = base "msg_a2" 1700000003000L;
        agent = "build";
        model = model None;
        credentialID = None;
        content = [ Message.Text { text = "streaming"; native = None } ];
        snapshot = None;
        finish = None;
        rawFinish = None;
        native = None;
        cost = None;
        tokens =
          Some
            {
              Message.input = 999.;
              output = 888.;
              reasoning = 777.;
              cache_read = 666.;
              cache_write = 555.;
            };
        error = None;
        retry = None;
        time_first_token = None;
        time_streamed = None;
        time_completed = None;
      }
  in
  let shell_done =
    Message.Shell
      {
        base = base "msg_s1" 1700000004000L;
        shellID = "sh1";
        command = "ls -la";
        status = "exited";
        exit = Some 0.;
        output =
          Some
            {
              Message.output = "file list";
              cursor = 9;
              size = 9;
              truncated = false;
            };
        time_completed = Some 1700000004100L;
      }
  in
  let shell_running =
    Message.Shell
      {
        base = base "msg_s2" 1700000005000L;
        shellID = "sh2";
        command = "sleep 9";
        status = "running";
        exit = None;
        output = None;
        time_completed = None;
      }
  in
  let compaction =
    Message.Compaction
      {
        base = base "msg_c1" 1700000006000L;
        reason = "auto";
        status =
          Message.Compaction_completed
            {
              model = Some (model None);
              credentialID = Some "cred2";
              native_messages =
                Some
                  [
                    Message.Object
                      [ ("role", Message.String "user") ];
                  ];
              native_extra = [ ("extra", Message.Int 1) ];
              summary = "summary text";
              cost = Some 0.5;
              tokens =
                Some
                  {
                    Message.input = 10.;
                    output = 5.;
                    reasoning = 1.;
                    cache_read = 0.;
                    cache_write = 0.;
                  };
            };
      }
  in
  let synthetic =
    Message.Synthetic
      {
        base = base "msg_y1" 1700000007000L;
        text = "synthetic note";
        description = Some "desc y";
      }
  in
  let system =
    Message.System
      {
        base = base "msg_sys1" 1700000008000L;
        text = "system prompt";
        description = None;
      }
  in
  [
    user;
    assistant;
    unsettled;
    shell_done;
    shell_running;
    compaction;
    synthetic;
    system;
  ]

let rich_session () =
  let session =
    Session.create ~parentID:"ses_parent"
      ~fork:
        {
          Session.sessionID = "ses_src";
          boundary_type = "through";
          boundary_messageID = "msg_1";
        }
      ~projectID:"proj_1" ~agent:"build" ~model:(model None) ~cost:1.5
      ~tokens:
        {
          Session.input = 10;
          output = 20;
          reasoning = 3;
          cache_read = 4;
          cache_write = 5;
        }
      ~outcome:"succeeded" ~title:"Rich\nTitle"
      ~location:{ Session.directory = "/tmp/proj"; workspaceID = Some "ws_1" }
      ~subpath:"sub/dir"
      ~metadata:
        [
          ("keep", Json.Number "1");
          ( "$opencode_experimental_cwd",
            Json.Object
              [
                ("absolute", Json.String "/secret");
                ( "environment",
                  Json.Object [ ("id", Json.String "env1") ] );
              ] );
          ("also", Json.String "x");
        ]
      ~permissions:(Json.Object [ ("edit", Json.String "allow") ])
      ~revert:
        {
          Session.messageID = "msg_9";
          partID = Some "part_1";
          snapshot = Some "snap1";
          files =
            Some
              [
                Json.Object
                  [
                    ("file", Json.String "a.txt");
                    ("patch", Json.String "diff");
                    ("other", Json.Number "1");
                  ];
                Json.String "plain";
              ];
        }
      ~time_created:1700000000000L ~time_updated:1700000100000L
      ~time_busy:1700000050000L ~time_idle:1700000060000L
      ~time_viewed:1700000070000L ~time_archived:1700000080000L "ses_rich"
  in
  session.Session.messages_rev <- List.rev (rich_messages ());
  session

let () =
  (* ---- conversions ---- *)
  let conv_out_cases =
    [
      Message.Null;
      Message.Bool true;
      Message.Int (-42);
      Message.Float 2.0;
      Message.Float (-0.0);
      Message.Float 1.5;
      Message.Float 1e20;
      Message.Float 0.000012345;
      Message.Float 123456789.0;
      Message.String "hi\n";
      Message.Array [ Message.Int 1; Message.Float 2.5 ];
      Message.Object [ ("b", Message.Int 1); ("a", Message.Null) ];
    ]
  in
  List.iteri
    (fun i value ->
      line
        (Printf.sprintf "conv_out_%d" i)
        (Json.to_string (Session_cmd.json_of_message_json value)))
    conv_out_cases;
  List.iter
    (fun raw ->
      line
        ("conv_in:" ^ raw)
        (attempt (fun () ->
             match Session_cmd.message_json_of_json (Json.Number raw) with
             | Message.Int i -> "int:" ^ string_of_int i
             | Message.Float f ->
                 "float:"
                 ^ Json.to_string
                     (Session_cmd.json_of_message_json (Message.Float f))
             | _ -> "other")))
    [
      "42";
      "-7";
      "1.5";
      "1e3";
      "0x10";
      "1_000";
      "+5";
      "9999999999999999999";
      "abc";
      "inf";
      "-0.0";
    ];
  (* ---- format_updated via real localtime/TZ ---- *)
  List.iter
    (fun (ms, tz) ->
      Unix.putenv "TZ" tz;
      line
        (Printf.sprintf "format_updated:%Ld:%s" ms tz)
        (Session_cmd.format_updated ms))
    [
      (0L, "UTC0");
      (1700000000000L, "UTC0");
      (1700000000000L, "UTC-8");
      (1700000000000L, "UTC+5");
      (1689000000000L, "America/New_York");
      (1700000000000L, "America/New_York");
      (-86400000L, "UTC0");
      (951782400000L, "UTC0");
    ];
  Unix.putenv "TZ" "UTC0";
  line "clean_title" (Session_cmd.clean_title "a\rb\nc\td");
  line "model_json_variant"
    (Json.to_string (Session_cmd.model_json (model (Some "high"))));
  line "model_json_plain"
    (Json.to_string (Session_cmd.model_json (model None)));
  line "export_no_id_error" Session_cmd.export_no_id_error;
  line "import_output_imported"
    (Session_cmd.import_output (Session_cmd.Imported "ses_x"));
  line "import_output_exists"
    (Session_cmd.import_output Session_cmd.Already_exists);
  (* ---- rich session: info / export / transcript / settled ---- *)
  let rich = rich_session () in
  let entry =
    {
      Session_cmd.session = rich;
      project_id = "proj_1";
      directory = "/tmp/proj";
    }
  in
  line "info_rich" (Json.to_string (Session_cmd.info_json entry));
  let plain =
    Session.create ~projectID:"proj_2" ~model:(model (Some "low"))
      ~tokens:
        {
          Session.input = 1;
          output = 2;
          reasoning = 3;
          cache_read = 4;
          cache_write = 5;
        }
      ~location:{ Session.directory = "/plain"; workspaceID = None }
      ~subpath:""
      ~metadata:
        [
          ( "$opencode_experimental_cwd",
            Json.Object
              [
                ("absolute", Json.String "/secret");
                ( "environment",
                  Json.Object [ ("id", Json.String "env1") ] );
              ] );
        ]
      ~time_created:1700000000000L ~time_updated:1700000100000L "ses_plain"
  in
  line "info_plain"
    (Json.to_string
       (Session_cmd.info_json
          {
            Session_cmd.session = plain;
            project_id = "proj_2";
            directory = "/plain";
          }));
  List.iter
    (fun message ->
      line
        ("settled:" ^ Message.id message)
        (string_of_bool (Session_cmd.is_settled message)))
    (rich_messages ());
  line "export_rich" (Session_cmd.export entry ());
  line "export_rich_sanitized" (Session_cmd.export entry ~sanitize:true ());
  let store = Session_store.create_store () in
  ignore (Session_store.put store rich);
  (match
     Session_cmd.export_by_id store ~project_id:"proj_1"
       ~directory:"/tmp/proj" "ses_nope"
   with
   | Ok text -> line "export_by_id_missing" ("ok:" ^ text)
   | Error msg -> line "export_by_id_missing" ("err:" ^ msg));
  line "transcript_rich"
    (Session_cmd.format_session_transcript rich (Session.history rich));
  line "transcript_plain"
    (Session_cmd.format_session_transcript ~thinking:false ~tools:false rich
       (Session.history rich));
  let untitled_root =
    Session.create
      ~location:{ Session.directory = "/x"; workspaceID = None }
      ~time_created:1700000000123L ~time_updated:1700000000456L "ses_root"
  in
  line "transcript_fallback_root"
    (Session_cmd.format_session_transcript untitled_root []);
  let untitled_child =
    Session.create ~parentID:"ses_root"
      ~location:{ Session.directory = "/x"; workspaceID = None }
      ~time_created:1700000000123L ~time_updated:1700000000456L "ses_kid"
  in
  line "transcript_fallback_child"
    (Session_cmd.format_session_transcript untitled_child []);
  (* ---- list / delete ---- *)
  let store2 = Session_store.create_store () in
  let add id ?parentID ?title updated =
    let session =
      Session.create ?parentID ?title ~projectID:"proj_1"
        ~location:{ Session.directory = "/tmp/proj"; workspaceID = None }
        ~time_created:1700000000000L ~time_updated:updated id
    in
    ignore (Session_store.put store2 session)
  in
  add "ses_b" ~title:"B\nline" 1700000003000L;
  add "ses_a" 1700000003000L;
  add "ses_c" ~title:"C" 1700000005000L;
  add "ses_child" ~parentID:"ses_c" ~title:"Child" 1700000009000L;
  add "ses_grand" ~parentID:"ses_child" ~title:"Grand" 1700000008000L;
  add "ses_child2" ~parentID:"ses_c" ~title:"Child2" 1700000007000L;
  line "list_table"
    (Session_cmd.list store2 ~project_id:"proj_1" ~directory:"/tmp/proj" ());
  line "list_json"
    (Session_cmd.list store2 ~project_id:"proj_1" ~directory:"/tmp/proj"
       ~format:Session_cmd.Json ());
  line "list_max2"
    (Session_cmd.list store2 ~project_id:"proj_1" ~directory:"/tmp/proj"
       ~max_count:2 ());
  line "list_max0"
    (Session_cmd.list store2 ~project_id:"proj_1" ~directory:"/tmp/proj"
       ~max_count:0 ());
  let empty = Session_store.create_store () in
  line "list_empty_table"
    (Session_cmd.list empty ~project_id:"p" ~directory:"/d" ());
  line "list_empty_json"
    (Session_cmd.list empty ~project_id:"p" ~directory:"/d"
       ~format:Session_cmd.Json ());
  (match Session_cmd.delete store2 "ses_c" with
   | Ok text -> line "delete_c" ("ok:" ^ text)
   | Error msg -> line "delete_c" ("err:" ^ msg));
  line "delete_remove_ids" (String.concat "," store2.last_remove_ids);
  line "list_after_delete"
    (Session_cmd.list store2 ~project_id:"proj_1" ~directory:"/tmp/proj" ());
  (match Session_cmd.delete store2 "ses_c" with
   | Ok text -> line "delete_missing" ("ok:" ^ text)
   | Error msg -> line "delete_missing" ("err:" ^ msg));
  (* ---- import ---- *)
  let store3 = Session_store.create_store () in
  let parent =
    Session.create ~projectID:"proj_9"
      ~location:{ Session.directory = "/imp"; workspaceID = None }
      ~time_created:1700000000000L ~time_updated:1700000000000L "ses_parent"
  in
  ignore (Session_store.put store3 parent);
  let import_text =
    {|{"info":{"id":"ses_imp","parentID":"ses_parent","projectID":"proj_9","agent":"build","model":{"id":"claude","providerID":"anthropic","variant":"high"},"cost":2.5,"tokens":{"input":10.9,"output":20,"reasoning":3,"cache":{"read":4,"write":5}},"outcome":"succeeded","title":"Imported title","subpath":"imp/sub","metadata":{"k":"v"},"permissions":{"edit":"deny"},"time":{"created":1700000000000,"updated":1700000100000,"busy":1700000200000,"idle":1700000150000,"viewed":1700000120000,"archived":1700000300000},"location":{"directory":"/imp/dir","workspaceID":"ws_imp"}},"messages":[{"id":"msg_iu1","time":{"created":1700000001000},"text":"imported hello","type":"user"},{"id":"msg_ia1","time":{"created":1700000002000,"completed":1700000003000},"type":"assistant","agent":"build","model":{"id":"claude","providerID":"anthropic"},"content":[{"type":"text","text":"imported answer"}]},{"id":"msg_ia2","time":{"created":1700000004000},"type":"assistant","agent":"build","model":{"id":"claude","providerID":"anthropic"},"content":[{"type":"text","text":"unsettled"}]}]}|}
  in
  let import_line label result =
    match result with
    | Ok (Session_cmd.Imported id) -> line label ("imported:" ^ id)
    | Ok Session_cmd.Already_exists -> line label "already_exists"
    | Error msg -> line label ("err:" ^ msg)
  in
  import_line "import_rich" (Session_cmd.import_into store3 import_text);
  (match Session_store.get store3 "ses_imp" with
   | None -> line "import_info" "missing"
   | Some session ->
       line "import_info"
         (normalize_updated
            (Json.to_string
               (Session_cmd.info_json
                  {
                    Session_cmd.session;
                    project_id = "proj_9";
                    directory = "/imp/dir";
                  })));
       line "import_message_ids"
         (String.concat ","
            (List.map Message.id (Session.history session))));
  import_line "import_again" (Session_cmd.import_into store3 import_text);
  let dup_text =
    {|{"info":{"id":"ses_dup","projectID":"proj_9","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"time":{"created":1700000000000,"updated":1700000000000},"location":{"directory":"/imp/dir"}},"messages":[{"id":"msg_dup","time":{"created":1700000001000},"text":"one","type":"user"},{"id":"msg_dup","time":{"created":1700000002000},"text":"two","type":"user"}]}|}
  in
  import_line "import_dup" (Session_cmd.import_into store3 dup_text);
  let owned_text =
    {|{"info":{"id":"ses_other","projectID":"proj_9","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"time":{"created":1700000000000,"updated":1700000000000},"location":{"directory":"/imp/dir"}},"messages":[{"id":"msg_iu1","time":{"created":1700000001000},"text":"stolen","type":"user"}]}|}
  in
  import_line "import_owned" (Session_cmd.import_into store3 owned_text);
  let orphan_text =
    {|{"info":{"id":"ses_orphan","parentID":"ses_missing","projectID":"proj_9","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"time":{"created":1700000000000,"updated":1700000000000},"location":{"directory":"/imp/dir"}},"messages":[]}|}
  in
  import_line "import_orphan" (Session_cmd.import_into store3 orphan_text);
  import_line "import_bad_json" (Session_cmd.import_into store3 "{bad");
  import_line "import_non_object" (Session_cmd.import_into store3 "[1]");
  import_line "import_no_messages"
    (Session_cmd.import_into store3 {|{"info":{"id":"ses_x"}}|});
  import_line "import_bad_id"
    (Session_cmd.import_into store3
       {|{"info":{"id":"xyz","projectID":"p","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"time":{"created":1,"updated":2},"location":{"directory":"/d"}},"messages":[]}|});
  import_line "import_invalid_info"
    (Session_cmd.import_into store3
       {|{"info":{"id":"ses_x","projectID":"p","tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"time":{"created":1,"updated":2},"location":{"directory":"/d"}},"messages":[]}|});
  import_line "import_decode_bad"
    (Session_cmd.import_into store3
       {|{"info":{"id":"ses_x","projectID":"p","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"time":{"created":1,"updated":2},"location":{"directory":"/d"}},"messages":[{"type":"user"}]}|});
  let override_text =
    {|{"info":{"id":"ses_imp2","projectID":"proj_9","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"outcome":"failed","time":{"created":1700000000000,"updated":1700000100000,"busy":1700000200000},"location":{"directory":"/imp/dir","workspaceID":"ws_imp"}},"messages":[]}|}
  in
  import_line "import_override"
    (Session_cmd.import_into ~directory:"/override"
       ~project_id:"proj_override" store3 override_text);
  (match Session_store.get store3 "ses_imp2" with
   | None -> line "import_override_info" "missing"
   | Some session ->
       line "import_override_info"
         (normalize_updated
            (Json.to_string
               (Session_cmd.info_json
                  {
                    Session_cmd.session;
                    project_id = "proj_override";
                    directory = "/override";
                  }))))
