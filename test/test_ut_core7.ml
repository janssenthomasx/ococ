open Ocaml_opencode_lib

(* Ported unit tests, next core batch: config/shell.test.ts,
   config/websearch.test.ts, config/tool-output.test.ts,
   config/snapshot.test.ts, tool/file-diff.test.ts,
   event-logger.test.ts, bus-unpersisted.test.ts,
   location.test.ts. Effect-harness wiring (layers, fibers,
   polling reload) is expressed with registered callbacks and
   synchronous refresh; the decisions those tests assert are
   ported case for case. *)

let temp_dir () =
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "ocaml-ut-core7-%d-%d" (Unix.getpid ())
         (Random.int 1_000_000))
  in
  Tool_output.ensure_dir dir;
  dir

let write path text =
  Tool_output.ensure_dir (Filename.dirname path);
  Tool_output.write_file path text

let run command =
  match Unix.system command with Unix.WEXITED 0 -> () | _ -> assert false

(* A config source + updated-event bus, like Config.Test entries
   plus bus.publish(Event.Updated). *)
let config_source initial =
  let entries = ref initial in
  let subscribers = ref [] in
  ( entries,
    (fun () -> !entries),
    (fun refresh -> subscribers := refresh :: !subscribers),
    fun next ->
      entries := next;
      List.iter (fun refresh -> refresh ()) !subscribers )

let document config = Config_observers.Document config

(* ---------- config/shell.test.ts ---------- *)

let () =
  let configured = Sys.executable_name in
  let entries, get, subscribe, set =
    config_source [ document { Config.empty with shell = Some configured } ]
  in
  ignore entries;
  let shell = Shell_select.create () in
  let loaded =
    Config_observers.observe ~entries:get ~subscribe
      ~reload:(fun () -> Shell_select.reload shell)
      ()
  in
  Config_observers.apply_shell shell loaded;
  assert (Shell_select.resolve_service shell Shell_select.Config = configured);
  (* Reloads changed config: clearing entries drops the shell. *)
  set [];
  assert (Shell_select.resolve_service shell Shell_select.Config <> configured);
  (* ShellSelect pure decisions. *)
  assert (Shell_select.name "/bin/zsh" = "zsh");
  assert (Shell_select.name "C:\\tools\\pwsh.exe" = "pwsh");
  assert (Shell_select.login "/bin/bash");
  assert (not (Shell_select.login "/usr/bin/pwsh"));
  assert (Shell_select.ps "pwsh");
  assert (Shell_select.compatible "/bin/bash");
  assert (not (Shell_select.compatible "/usr/bin/fish"));
  assert (not (Shell_select.compatible "nu"));
  assert (Shell_select.args "/bin/zsh" "ls" = [ "+o"; "nomatch"; "-c"; "ls" ]);
  assert (Shell_select.args "/bin/bash" "ls" = [ "-c"; "ls" ]);
  assert (
    Shell_select.args "cmd.exe" "dir" = [ "/c"; "dir" ]);
  assert (
    Shell_select.args "pwsh" "ls"
    = [ "-NoLogo"; "-NoProfile"; "-NonInteractive"; "-Command"; "ls" ]);
  (* compat priority rejects fish, config priority keeps it when
     it is an executable file. *)
  let dir = temp_dir () in
  let fish = Filename.concat dir "fish" in
  write fish "#!/bin/sh\n";
  Unix.chmod fish 0o755;
  assert (Shell_select.resolve Shell_select.Config (Some fish) = fish);
  assert (Shell_select.resolve Shell_select.Compat (Some fish) <> fish)

(* ---------- config/websearch.test.ts ---------- *)

let () =
  let configured selection =
    document
      {
        Config.empty with
        extra = [ ("websearch", selection) ];
      }
  in
  let _entries, get, subscribe, set =
    config_source [ configured (Json.Bool false) ]
  in
  let websearch = Config_observers.websearch_create () in
  Config_observers.websearch_add websearch "test" "Test";
  let loaded =
    Config_observers.observe ~entries:get ~subscribe
      ~reload:(fun () -> Config_observers.websearch_reload websearch)
      ()
  in
  Config_observers.apply_websearch websearch loaded;
  (match Config_observers.websearch_default websearch with
  | Error tag -> assert (tag = "WebSearch.Disabled")
  | Ok _ -> assert false);
  set
    [
      configured
        (Json.Object [ ("provider", Json.String "random") ]);
    ];
  (match Config_observers.websearch_default websearch with
  | Ok (Some (id, _)) -> assert (id = "test")
  | _ -> assert false);
  assert (Config_observers.websearch_available websearch)

(* ---------- config/tool-output.test.ts ---------- *)

let () =
  let tmp = temp_dir () in
  let configured max_lines max_bytes =
    document
      {
        Config.empty with
        extra =
          [
            ( "tool_output",
              Json.Object
                (List.filter_map
                   (fun (name, value) ->
                     Option.map (fun v -> (name, Json.Number (string_of_int v))) value)
                   [ ("max_lines", max_lines); ("max_bytes", max_bytes) ]) );
          ];
      }
  in
  let _entries, get, subscribe, set =
    config_source [ configured (Some 1) None ]
  in
  let output = Tool_output.create ~data:tmp () in
  let loaded =
    Config_observers.observe ~entries:get ~subscribe
      ~reload:(fun () -> Tool_output.reload output)
      ()
  in
  Config_observers.apply_tool_output output loaded;
  let truncated result =
    List.assoc_opt "truncated" result.Tool_output.metadata
  in
  let result =
    Tool_output.truncate output
      { Tool_output.content = [ Tool_output.Text "one\ntwo" ]; metadata = [] }
  in
  assert (truncated result = Some (Json.Bool true));
  (* Full output retained, marker names the file. *)
  (match List.assoc_opt "outputPath" result.metadata with
  | Some (Json.String path) ->
      assert (Sys.file_exists path);
      let channel = open_in_bin path in
      let text = really_input_string channel (in_channel_length channel) in
      close_in channel;
      assert (text = "one\ntwo")
  | _ -> assert false);
  set [ configured (Some 2) (Some 1_000) ];
  let result =
    Tool_output.truncate output
      { Tool_output.content = [ Tool_output.Text "one\ntwo" ]; metadata = [] }
  in
  assert (truncated result = Some (Json.Bool false));
  (* Already-truncated metadata passes through untouched. *)
  let preset =
    {
      Tool_output.content = [ Tool_output.Text "one\ntwo" ];
      metadata = [ ("truncated", Json.Bool false) ];
    }
  in
  assert (Tool_output.truncate output preset = preset);
  (* countLines / afterLines / byteBoundary decisions. *)
  assert (Tool_output.count_lines "" = 0);
  assert (Tool_output.count_lines "a" = 1);
  assert (Tool_output.count_lines "a\n" = 1);
  assert (Tool_output.count_lines "a\nb\n" = 2);
  assert (Tool_output.count_lines "a\n\n" = 2);
  assert (Tool_output.after_lines "a\nb\nc" 2 = 4);
  assert (Tool_output.after_lines "a\nb" 5 = 3);
  assert (Tool_output.byte_boundary "hello" 3 = 3);
  assert (Tool_output.byte_boundary "a\r\nb" 2 = 1);
  assert (Tool_output.byte_boundary "héllo" 2 = 1);
  assert (Tool_output.byte_boundary "héllo" 3 = 3);
  (* Byte-limit cut marks the last line cut. *)
  let small = Tool_output.create ~data:tmp () in
  Tool_output.transform small
    (Tool_output.configure ~max_lines:100 ~max_bytes:5);
  let result =
    Tool_output.truncate small
      {
        Tool_output.content = [ Tool_output.Text "abcdefghij" ];
        metadata = [];
      }
  in
  (match result.content with
  | [ Tool_output.Text shown; Tool_output.Text marker ] ->
      assert (shown = "abcde");
      assert (
        marker
        = Printf.sprintf
            "[showing lines 1-1 of 1 (last line cut); full output saved to %s]"
            (match List.assoc_opt "outputPath" result.metadata with
            | Some (Json.String path) -> path
            | _ -> assert false))
  | _ -> assert false);
  (* fileName shape + cleanup retention. *)
  let name = Tool_output.file_name ~timestamp:1_700_000_000_000 () in
  assert (String.length name = 31);
  assert (Tool_output.is_tool_output name);
  let old = Filename.concat (Filename.concat tmp "tool-output") name in
  write old "x";
  Unix.utimes old 1. 1.;
  assert (Tool_output.cleanup output >= 0);
  assert (not (Sys.file_exists old))

(* ---------- config/snapshot.test.ts ---------- *)

let () =
  let tmp = temp_dir () in
  let project = Filename.concat tmp "project" in
  write (Filename.concat project "tracked.txt") "one\n";
  run (Printf.sprintf "git init -q %s" (Filename.quote project));
  run
    (Printf.sprintf "git -C %s -c core.fsmonitor=false add ."
       (Filename.quote project));
  let configured snapshots =
    document { Config.empty with snapshots = Some snapshots }
  in
  let _entries, get, subscribe, set = config_source [ configured false ] in
  let snapshot =
    Snapshot.create ~directory:project ~project_directory:project ~data:tmp
      ~project_id:"project" ~vcs_git:true ()
  in
  let loaded =
    Config_observers.observe ~entries:get ~subscribe
      ~reload:(fun () -> Snapshot.reload snapshot)
      ()
  in
  Config_observers.apply_snapshot snapshot loaded;
  assert (Snapshot.capture snapshot = None);
  set [ configured true ];
  assert (Snapshot.capture snapshot <> None)

(* ---------- tool/file-diff.test.ts ---------- *)

let () =
  let texts =
    [
      "";
      "\n";
      "\n\n";
      "a";
      "a\n";
      "a\nb";
      "a\nb\n";
      "a\r\nb\r\n";
      "a\r\nb";
      "\r";
      "a\r";
      " \n+\n-x\n\\ No newline at end of file\n";
      "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\nten\n";
      "one\nTWO\nthree\nfour\nfive\nsix\nseven\neight\nNINE\nten";
    ]
  in
  let generated =
    List.init 40 (fun seed ->
        let state = ref (seed + 1) in
        let next () =
          state := (!state * 1103515245 + 12345) mod 2147483648;
          !state
        in
        let count = next () mod 30 in
        let lines =
          List.init count (fun index ->
              if next () mod 4 = 0 then
                Printf.sprintf "changed %d" (next () mod 5)
              else Printf.sprintf "line %d" index)
        in
        String.concat "\n" lines ^ if next () mod 2 = 0 then "\n" else "")
  in
  let all = texts @ generated in
  (* Reference counts: every added/removed line of the line diff
     (the diff package's diffLines), independent of hunk shaping. *)
  let reference_counts before after =
    let ops =
      Tool_edit.diff_ops (Tool_edit.diff_lines before)
        (Tool_edit.diff_lines after)
    in
    List.fold_left
      (fun (additions, deletions) op ->
        match op with
        | Tool_edit.Add _ -> (additions + 1, deletions)
        | Tool_edit.Remove _ -> (additions, deletions + 1)
        | Tool_edit.Keep _ -> (additions, deletions))
      (0, 0) ops
  in
  List.iter
    (fun before ->
      List.iter
        (fun after ->
          let diff = Tool_edit.file_diff "src/a.ts" before after in
          let additions, deletions = reference_counts before after in
          assert (diff.additions = additions);
          assert (diff.deletions = deletions);
          assert (diff.file = "src/a.ts");
          assert (diff.status = Tool_edit.Modified);
          (* Patch header is the diff package's createTwoFilesPatch
             header. *)
          let header =
            "Index: src/a.ts\n" ^ String.make 67 '=' ^ "\n--- src/a.ts\n"
            ^ "+++ src/a.ts\n"
          in
          assert (
            String.length diff.patch >= String.length header
            && String.sub diff.patch 0 (String.length header) = header);
          if before = after then assert (diff.patch = header))
        all)
    all

(* ---------- event-logger.test.ts ---------- *)

let () =
  let bus = Event_logger.create () in
  let output = ref [] in
  let _unsubscribe =
    Event_logger.attach ~bus ~log:(fun entry -> output := entry :: !output)
  in
  let publish type_ data =
    Event_logger.publish bus { Event_logger.type_; data }
  in
  publish "agent.updated" (Json.Object []);
  publish "provider.updated" (Json.Object []);
  publish "model.updated" (Json.Object []);
  publish "command.updated" (Json.Object []);
  publish "config.updated" (Json.Object []);
  publish "mcp.status.changed"
    (Json.Object [ ("server", Json.String "example") ]);
  publish "test.updated" (Json.Object []);
  let types =
    List.rev !output
    |> List.map (function
         | Json.Array
             [
               Json.String "event";
               Json.Object [ ("event", Json.Object fields) ];
             ] -> (
             match List.assoc_opt "type" fields with
             | Some (Json.String type_) -> type_
             | _ -> assert false)
         | _ -> assert false)
  in
  assert (
    types
    = [
        "agent.updated";
        "provider.updated";
        "model.updated";
        "command.updated";
        "config.updated";
      ])

(* ---------- bus-unpersisted.test.ts ---------- *)

let () =
  let encodes = ref 0 in
  let counted =
    Bus.durable ~type_:"test.counted" ~version:1 ~aggregate:"id"
      ~encode:(fun data ->
        incr encodes;
        data)
      ()
  in
  let bus = Bus.create () in
  let first =
    Bus.publish bus counted
      (Json.Object
         [ ("id", Json.String "counted"); ("text", Json.String "one") ])
  in
  ignore
    (Bus.publish_all bus
       [
         ( counted,
           Json.Object
             [ ("id", Json.String "counted"); ("text", Json.String "two") ] );
         ( counted,
           Json.Object
             [
               ("id", Json.String "counted"); ("text", Json.String "three");
             ] );
       ]);
  (match first.durable with
  | Some envelope -> assert (envelope.seq = 0)
  | None -> assert false);
  assert (!encodes = 0);
  (* With persistence the encoder runs and payloads are stored. *)
  let persisted = Bus.create ~persist:true () in
  ignore
    (Bus.publish persisted counted
       (Json.Object
          [ ("id", Json.String "counted"); ("text", Json.String "one") ]));
  assert (!encodes = 1);
  assert (List.length (Bus.stored persisted) = 1)

(* ---------- location.test.ts ---------- *)

let () =
  let workspace_id = "wrk_test" in
  let resolve _directory ~persist:_ ~local:_ =
    {
      Location.project =
        {
          Location.id = "project";
          directory = "/repo";
          canonical = "/main/repo";
        };
      vcs = Some { Location.type_ = "git"; store = "/repo/.git" };
    }
  in
  let location =
    Location.bind ~host_available:true ~resolve
      ({ Location.directory = "/repo/packages/app"; workspace_id = Some workspace_id } : Location.ref_)
  in
  assert (location.directory = "/repo/packages/app");
  assert (location.workspace_id = Some workspace_id);
  assert (location.project.id = "project");
  assert (location.project.directory = "/repo");
  assert (location.project.canonical = "/main/repo");
  assert (
    location.vcs = Some { Location.type_ = "git"; store = "/repo/.git" });
  (* Remote workspace: no host git probing. *)
  let directory = Filename.dirname Sys.executable_name in
  let remote =
    Location.bind ~host_available:true ~resolve:Location.resolve_remote
      ({ Location.directory; workspace_id = Some workspace_id } : Location.ref_)
  in
  assert (remote.directory = directory);
  assert (remote.workspace_id = Some workspace_id);
  assert (remote.project.directory = directory);
  assert (remote.project.canonical = directory);
  assert (remote.vcs = None)

(* ---------- entry-observer decisions ---------- *)

let () =
  (* select: reload only when the selected slice changes. *)
  let entries, get, subscribe, set = config_source [] in
  ignore entries;
  let reloads = ref 0 in
  let shell_of entries =
    Config_observers.latest (fun c -> c.Config.shell) entries
  in
  let _loaded =
    Config_observers.observe ~entries:get ~subscribe
      ~reload:(fun () -> incr reloads)
      ~select:shell_of ()
  in
  set [ document { Config.empty with shell = Some "/bin/bash" } ];
  assert (!reloads = 1);
  set
    [
      document
        {
          Config.empty with
          shell = Some "/bin/bash";
          username = Some "someone";
        };
    ];
  assert (!reloads = 1);
  (* isDirectorySource *)
  let entries = [ Config_observers.Directory "/cfg" ] in
  assert (
    Config_observers.is_directory_source entries "/cfg/skills/a/SKILL.md"
      [ "skills" ]);
  assert (Config_observers.is_directory_source entries "/cfg/skills" [ "skills" ]);
  assert (
    not
      (Config_observers.is_directory_source entries "/cfg/skills2/a"
         [ "skills" ]));
  (* layers: integration defaults only when no higher layer sets
     the key. *)
  let media value =
    {
      Config.empty with
      extra = [ ("media", Json.Object [ ("image", value) ]) ];
    }
  in
  let integration =
    Config_observers.Integration_document
      (media (Json.Object [ ("max_width", Json.Number "100") ]))
  in
  let ordinary =
    document (media (Json.Object [ ("max_height", Json.Number "50") ]))
  in
  let limits =
    {
      Config_observers.auto_resize = None;
      max_width = None;
      max_height = None;
      max_base64_bytes = None;
    }
  in
  Config_observers.apply_image limits
    { Config_observers.entries = [ integration; ordinary ] };
  assert (limits.max_width = None);
  assert (limits.max_height = Some 50);
  let limits2 =
    {
      Config_observers.auto_resize = None;
      max_width = None;
      max_height = None;
      max_base64_bytes = None;
    }
  in
  Config_observers.apply_image limits2
    { Config_observers.entries = [ ordinary; integration ] };
  assert (limits2.max_width = Some 100);
  assert (limits2.max_height = Some 50)

let () = print_endline "test_ut_core7 ok"
