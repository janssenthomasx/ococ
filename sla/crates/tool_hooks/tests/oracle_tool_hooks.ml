(* Differential oracle for tool_hooks: runs the real
   lib/tool_hooks.ml (oracle_src copy) with verbatim
   dependency extracts (json, instructions skill surface,
   tool_task failure, tool_web Websearch types, credential
   value, connect console server) over the case list
   mirrored in tool_hooks_harness.sla, printing one escaped
   line per observation. Injected callbacks are scripted
   mocks with the same queues/logs/defaults as the SLA
   scripted hosts. *)

module Th = Tool_hooks
module Skill = Th.Skill
module Wait = Th.Wait
module Cancel = Th.Cancel
module Env = Th.Env_secret
module Ws = Th.Websearch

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

let line label value = Printf.printf "%s=%s\n" label (esc value)
let line_raw label value = Printf.printf "%s=%s\n" label value
let bool_s b = if b then "1" else "0"
let opt_s = function None -> "-" | Some s -> esc s
let opt_i = function None -> "-" | Some i -> string_of_int i
let opt_f = function
  | None -> "-"
  | Some f -> Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let join fields = String.concat "|" fields
let strs xs = String.concat "," (List.map esc xs)

let show_perm (req : Th.permission_request) =
  join
    [
      esc req.action;
      strs req.resources;
      (match req.save with None -> "-" | Some save -> strs save);
    ]

let show_log log = line_raw "log" (String.concat ";" (List.map esc !log))

let show_results results =
  List.iter
    (fun (r : Ws.search_result) ->
      line_raw "result"
        (join [ esc r.url; opt_s r.title; opt_s r.content; opt_f r.published ]))
    results

let show_exec_error (e : Ws.execute_error) =
  line_raw "exec_error"
    (join [ opt_i e.status; opt_s e.retry_after; opt_s e.mcp_message; esc e.message ])

let show_exec label = function
  | Ok results ->
      line_raw label (Printf.sprintf "ok %d" (List.length results));
      show_results results
  | Error e ->
      line_raw label "error";
      show_exec_error e

let show_ws_error = function
  | Tool_web.Websearch.Provider_required -> "required"
  | Tool_web.Websearch.Provider_not_found id -> "not_found:" ^ esc id
  | Tool_web.Websearch.Disabled -> "disabled"
  | Tool_web.Websearch.Request r ->
      join [ "request"; esc r.provider_id; opt_i r.status; opt_s r.mcp_message ]

(* ---------- constants ---------- *)

let () =
  line "skill.name" Skill.name;
  line "skill.id" Skill.id;
  line_raw "skill.codemode" (bool_s Skill.codemode);
  line "skill.description" Skill.description;
  line "skill.input_description" Skill.input_description;
  line "wait.name" Wait.name;
  line "wait.id" Wait.id;
  line_raw "wait.codemode" (bool_s Wait.codemode);
  line_raw "wait.max_wait_ms" (string_of_int Wait.max_wait_ms);
  line_raw "wait.inline_max_chars" (string_of_int Wait.inline_max_chars);
  line_raw "wait.inline_max_lines" (string_of_int Wait.inline_max_lines);
  line "wait.description" Wait.description;
  line "cancel.name" Cancel.name;
  line "cancel.id" Cancel.id;
  line_raw "cancel.codemode" (bool_s Cancel.codemode);
  line "cancel.description" Cancel.description;
  line "cancel.input_description" Cancel.input_description;
  line "env.name" Env.name;
  line "env.id" Env.id;
  line_raw "env.codemode" (bool_s Env.codemode);
  line "env.description" Env.description;
  line "env.name_description" Env.name_description;
  line "env.reason_description" Env.reason_description;
  line "env.scope_description" Env.scope_description;
  line_raw "env.min_secret_length" (string_of_int Env.min_secret_length);
  line_raw "env.reserved" (strs Env.reserved_names);
  line_raw "skill.ignored" (strs Skill.ignored_directories);
  line_raw "wait.inline_kinds" (strs Wait.inline_kinds);
  line_raw "ws.provider_key" (esc Ws.provider_key);
  line_raw "ws.quota_cooldown_ms" (string_of_int Ws.quota_cooldown_ms);
  line_raw "ws.max_response_bytes" (string_of_int Ws.max_response_bytes);
  List.iter
    (fun (p : Ws.provider) ->
      line_raw "ws.provider" (join [ esc p.id; esc p.name; esc p.env ]))
    Ws.providers;
  List.iter
    (fun (p : Ws.provider) -> line_raw "ws.sorted" (esc p.id))
    Ws.providers_sorted;
  line_raw "ws.hosted"
    (join [ esc Ws.hosted_provider.id; esc Ws.hosted_provider.name; esc Ws.hosted_provider.env ]);
  let custom =
    Ws.sort_providers
      [
        { Ws.id = "b"; name = "beta"; env = "B" };
        { Ws.id = "a2"; name = "alpha"; env = "A2" };
        { Ws.id = "a1"; name = "alpha"; env = "A1" };
        { Ws.id = "c"; name = "Alpha"; env = "C" };
      ]
  in
  line_raw "ws.sort_custom"
    (String.concat "," (List.map (fun (p : Ws.provider) -> p.id) custom))

(* ---------- skill ---------- *)

let mk_skill ?(description = None) ?(autoinvoke = None) ?(files = [])
    ?(origin_server = None) ~id ~name ~path ~content () : Instructions.skill =
  { id; name; description; autoinvoke; path; content; files; origin_server }

let () =
  line "skill.unable" (Skill.unable_to_load "xyz");
  line "skill.model1"
    (Skill.to_model_output ~name:"demo" ~content:"  body\n\n"
       ~directory:"/skills/demo" [ "a.txt"; "sub/b.md" ]);
  line "skill.model2"
    (Skill.to_model_output ~name:"n\"q" ~content:"" ~directory:"skill://n" []);
  (* prepare_files: virtual uri skill *)
  let uri_skill =
    mk_skill ~id:"virt" ~name:"Virt" ~path:"skill://virt" ~content:"c"
      ~files:
        (("SKILL.md", "x") :: ("z.txt", "1") :: ("a.txt", "2")
        :: List.init 12 (fun i -> (Printf.sprintf "f%02d.txt" i, "v")))
      ()
  in
  line_raw "skill.prepare_uri" (strs (Skill.prepare_files uri_skill));
  (* prepare_files: files list on disk path *)
  let files_skill =
    mk_skill ~id:"fs" ~name:"Fs" ~path:"/base/dir/SKILL.md" ~content:"c"
      ~files:[ ("b.txt", "1"); ("SKILL.md", "x"); ("a/c.txt", "2") ]
      ()
  in
  line_raw "skill.prepare_files" (strs (Skill.prepare_files files_skill));
  let rel_skill =
    mk_skill ~id:"rel" ~name:"Rel" ~path:"SKILL.md" ~content:"c"
      ~files:[ ("only.txt", "1") ] ()
  in
  line_raw "skill.prepare_rel" (strs (Skill.prepare_files rel_skill));
  (* prepare_files: not SKILL.md, no files *)
  let other =
    mk_skill ~id:"o" ~name:"O" ~path:"/x/readme.md" ~content:"c" ()
  in
  line_raw "skill.prepare_other" (strs (Skill.prepare_files other));
  let trailing =
    mk_skill ~id:"t" ~name:"T" ~path:"/x/SKILL.md/" ~content:"c" ()
  in
  line_raw "skill.prepare_trailing" (strs (Skill.prepare_files trailing));
  (* prepare_files: disk walk over a real tree (relative) *)
  let root = Filename.temp_file "th-oracle" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let saved_cwd = Sys.getcwd () in
  Sys.chdir root;
  let mkdir p = Unix.mkdir p 0o755 in
  let write p =
    let oc = open_out p in
    output_string oc "x";
    close_out oc
  in
  mkdir "sk";
  write "sk/SKILL.md";
  write "sk/top.txt";
  write "sk/.hidden";
  mkdir "sk/sub";
  write "sk/sub/deep.md";
  write "sk/sub/SKILL.md";
  mkdir "sk/node_modules";
  write "sk/node_modules/pkg.js";
  mkdir "sk/.git";
  write "sk/.git/config";
  mkdir "sk/sub/venv";
  write "sk/sub/venv/lib.py";
  Unix.symlink "top.txt" "sk/link.txt";
  Unix.mkfifo "sk/pipe" 0o644;
  for i = 0 to 11 do
    write (Printf.sprintf "sk/m%02d.txt" i)
  done;
  let disk =
    mk_skill ~id:"disk" ~name:"Disk" ~path:"sk/SKILL.md" ~content:"c" ()
  in
  line_raw "skill.prepare_disk" (strs (Skill.prepare_files disk));
  let missing =
    mk_skill ~id:"miss" ~name:"Miss" ~path:"nope/SKILL.md" ~content:"c" ()
  in
  line_raw "skill.prepare_missing" (strs (Skill.prepare_files missing));
  Sys.chdir saved_cwd;
  (* permission_request *)
  Instructions.register_origin_version "orig1" "2.0";
  Instructions.register_origin_version "orig3" "9";
  let show_skill_perm label skill =
    line_raw label (show_perm (Skill.permission_request skill))
  in
  show_skill_perm "skill.perm_origin"
    (mk_skill ~id:"orig1" ~name:"O" ~path:"skill://orig1" ~content:""
       ~origin_server:(Some "srv") ());
  show_skill_perm "skill.perm_origin_no_version"
    (mk_skill ~id:"orig2" ~name:"O" ~path:"skill://orig2" ~content:""
       ~origin_server:(Some "srv") ());
  show_skill_perm "skill.perm_version_no_origin"
    (mk_skill ~id:"orig3" ~name:"O" ~path:"/o/SKILL.md" ~content:"" ());
  show_skill_perm "skill.perm_plain"
    (mk_skill ~id:"plain" ~name:"P" ~path:"/p/SKILL.md" ~content:"" ())

let skill_case label ~resolve ~auth id =
  let log = ref [] in
  let auth_queue = ref auth in
  let authorize req =
    log := ("authorize:" ^ show_perm req) :: !log;
    match !auth_queue with
    | [] -> false
    | head :: rest ->
        auth_queue := rest;
        head
  in
  let resolve_fn rid =
    log := ("resolve:" ^ rid) :: !log;
    resolve
  in
  (match Skill.execute_typed ~authorize ~resolve:resolve_fn { Skill.id } with
  | Ok result ->
      line_raw label
        (join
           [
             "ok";
             esc result.output.directory;
             esc result.content;
             esc (Json.to_string result.metadata);
           ])
  | Error failure ->
      line_raw label (join [ "error"; esc failure.message; esc failure.type_ ]));
  show_log (ref (List.rev !log))

let () =
  skill_case "skill.exec_resolve_error" ~resolve:(Error "boom") ~auth:[ true ]
    "s1";
  skill_case "skill.exec_none" ~resolve:(Ok None) ~auth:[ true ] "s2";
  let plain =
    mk_skill ~id:"demo" ~name:"Demo" ~path:"/skills/demo/SKILL.md"
      ~content:"  Do things.\n" ~files:[ ("ref.md", "r") ] ()
  in
  skill_case "skill.exec_denied" ~resolve:(Ok (Some plain)) ~auth:[ false ]
    "demo";
  skill_case "skill.exec_ok" ~resolve:(Ok (Some plain)) ~auth:[ true ] "demo";
  skill_case "skill.exec_unscripted_auth" ~resolve:(Ok (Some plain)) ~auth:[]
    "demo";
  let virtual_skill =
    mk_skill ~id:"virt2" ~name:"Virt" ~path:"skill://virt2"
      ~content:"virtual body" ~files:[ ("SKILL.md", "x"); ("data.txt", "d") ]
      ~origin_server:(Some "mcp-srv") ()
  in
  Instructions.register_origin_version "virt2" "3.1";
  skill_case "skill.exec_virtual" ~resolve:(Ok (Some virtual_skill)) ~auth:[ true ]
    "virt2";
  (* execute (message-only errors) *)
  (match
     Skill.execute ~authorize:(fun _ -> true)
       ~resolve:(fun _ -> Ok None) { Skill.id = "gone" }
   with
  | Ok _ -> line_raw "skill.execute_msg" "ok"
  | Error message -> line "skill.execute_msg" message)

(* ---------- wait pure ---------- *)

let () =
  for full = 0 to 1 do
    for cw = 0 to 1 do
      for sj = 0 to 1 do
        line_raw
          (Printf.sprintf "wait.offered%d%d%d" full cw sj)
          (bool_s
             (Wait.offered ~full_codemode:(full = 1)
                ~codemode_wait:(cw = 1) ~subagent_join:(sj = 1)))
      done
    done
  done;
  List.iter
    (fun ms ->
      line (Printf.sprintf "wait.elapsed%d" ms) (Wait.format_elapsed ms))
    [ 0; 1; 499; 500; 1499; 1500; 59499; 59500; 59999; 60000; 61000; 89999;
      90000; 269999; 270000; -1; -499; -500; -60000; 3600000; 3661000 ];
  List.iter
    (fun text -> line "wait.collapse" (Wait.collapse_whitespace text))
    [ ""; "  a  b\tc\nd\r\ne  "; "one"; " \t\n "; "a b" ];
  List.iter
    (fun text -> line "wait.slice60" (Wait.slice60 text))
    [ String.make 59 'x'; String.make 60 'y'; String.make 61 'z'; "short" ];
  let job ?(command = "") ?(agent = "") ?(description = "") ?(path = "")
      ?completed_ms kind =
    Wait.job ~command ~agent ~description ~path ?completed_ms ~id:"j1"
      ~session_id:"sess" ~kind ~status:"running" ~started_ms:1000 ()
  in
  line "wait.label_codemode" (Wait.job_label (job "codemode"));
  line "wait.label_shell"
    (Wait.job_label (job ~command:"  make   test\nnow  " "shell"));
  line "wait.label_shell_long"
    (Wait.job_label (job ~command:(String.make 80 'c') "shell"));
  line "wait.label_subagent"
    (Wait.job_label (job ~agent:"explore" ~description:"find  the thing" "subagent"));
  line "wait.label_image" (Wait.job_label (job ~path:"/tmp/a.png" "image"));
  line "wait.label_video" (Wait.job_label (job ~path:"/tmp/a.mp4" "video"));
  line "wait.label_unknown" (Wait.job_label (job ~path:"/tmp/a.bin" "other"))

let inbox_item ?(metadata = []) id kind delivery text : Wait.inbox_item =
  { id; kind; delivery; text; metadata }

let () =
  let show_interrupt label items =
    line_raw label
      (match Wait.interrupt items with
      | None -> "none"
      | Some Wait.User_message -> "user"
      | Some Wait.Automation -> "automation")
  in
  show_interrupt "wait.int_empty" [];
  show_interrupt "wait.int_queue"
    [ inbox_item "1" "user" "queue" "hi" ];
  show_interrupt "wait.int_user"
    [ inbox_item "1" "synthetic" "steer" "x";
      inbox_item "2" "user" "steer" "hi" ];
  show_interrupt "wait.int_automation"
    [ inbox_item "1" "synthetic" "steer" "x"
        ~metadata:[ ("source", Json.String "automation") ] ];
  show_interrupt "wait.int_synthetic_other"
    [ inbox_item "1" "synthetic" "steer" "x"
        ~metadata:[ ("source", Json.String "shell") ] ];
  show_interrupt "wait.int_synthetic_no_meta"
    [ inbox_item "1" "synthetic" "steer" "x" ];
  show_interrupt "wait.int_first_wins"
    [ inbox_item "1" "synthetic" "steer" "x"
        ~metadata:[ ("source", Json.String "automation") ];
      inbox_item "2" "user" "steer" "hi" ];
  List.iter
    (fun text -> line "wait.extract" (Wait.extract_background_body text))
    [
      "plain text";
      "  <background-result id=\"j1\">\nhello\n</background-result>  ";
      "<background-result>hello</background-result>";
      "<background-result>\n\nhello\n\n</background-result>";
      "<background-result></background-result>";
      "<background-result>\n</background-result>";
      "<background-result>unclosed";
      "x</background-result>";
      "<background-result";
      "<background-resultx>body</background-result>";
    ]

(* cap_inline_output + render with scripted save *)
let save_case label ~save_result text output_length =
  let log = ref [] in
  let save body =
    log := Printf.sprintf "save:%d" (String.length body) :: !log;
    save_result
  in
  line label (Wait.cap_inline_output ~save text output_length);
  show_log (ref (List.rev !log))

let repeat_lines n text =
  String.concat "\n" (List.init n (fun _ -> text))

let () =
  save_case "wait.cap_small" ~save_result:(Some "/tmp/x") "hello" None;
  save_case "wait.cap_exact_lines" ~save_result:None
    (repeat_lines 150 "l") None;
  save_case "wait.cap_many_lines" ~save_result:(Some "/saved/out.txt")
    (repeat_lines 200 "line") None;
  save_case "wait.cap_many_lines_nosave" ~save_result:None
    (repeat_lines 200 "line") None;
  save_case "wait.cap_long_chars" ~save_result:(Some "/saved/big")
    (String.make 9000 'a') None;
  save_case "wait.cap_existing_path" ~save_result:(Some "/should/not/use")
    (repeat_lines 200 "line" ^ "\n[full output saved to /var/out-1.txt]")
    None;
  save_case "wait.cap_existing_path_paren" ~save_result:None
    (String.make 8500 'b' ^ " (full output saved to /var/o.txt) tail") None;
  (* shell notice tail kept whole *)
  let body = repeat_lines 200 "out" in
  let notice = "\n\n[shell exited with code 0]" in
  save_case "wait.cap_tail" ~save_result:(Some "/saved/t")
    (body ^ notice) (Some (String.length body));
  (* tail present but output_length does not point at \n\n *)
  save_case "wait.cap_tail_mispoint" ~save_result:(Some "/saved/t2")
    (body ^ notice) (Some 10);
  (* tail too long to keep *)
  let big_notice = "\n\n" ^ String.make 9000 'n' in
  save_case "wait.cap_tail_big" ~save_result:None (body ^ big_notice)
    (Some (String.length body));
  (* tail with many lines: extra >= inline_max_lines *)
  let many_notice = "\n\n" ^ repeat_lines 200 "n" in
  save_case "wait.cap_tail_lines" ~save_result:(Some "/saved/t3")
    (body ^ many_notice) (Some (String.length body))

let finished ?duration_ms ?body ?output_length id status : Wait.finished =
  { id; status; duration_ms; body; output_length }

let running_job id kind started_ms : Wait.job =
  Wait.job ~id ~session_id:"sess" ~kind ~status:"running" ~started_ms
    ~command:"make test" ~agent:"explore" ~description:"look" ~path:"/p.png" ()

let render_case label ~woke_by ~timeout_ms ~finished ~unclaimed ~running
    ~now_ms =
  let log = ref [] in
  let save body =
    log := Printf.sprintf "save:%d" (String.length body) :: !log;
    Some "/saved/render"
  in
  line label
    (Wait.render ~save ~woke_by ~timeout_ms ~finished ~unclaimed ~running
       ~now_ms);
  show_log (ref (List.rev !log))

let () =
  render_case "wait.render_nothing" ~woke_by:Wait.Job_wake ~timeout_ms:1000
    ~finished:[] ~unclaimed:[] ~running:[] ~now_ms:5000;
  render_case "wait.render_user" ~woke_by:(Wait.Steer Wait.User_message)
    ~timeout_ms:1000 ~finished:[] ~unclaimed:[] ~running:[] ~now_ms:5000;
  render_case "wait.render_automation"
    ~woke_by:(Wait.Steer Wait.Automation) ~timeout_ms:1000 ~finished:[]
    ~unclaimed:[] ~running:[ running_job "r1" "shell" 1000 ] ~now_ms:61000;
  render_case "wait.render_timeout" ~woke_by:Wait.Timeout ~timeout_ms:270000
    ~finished:[] ~unclaimed:[] ~running:[] ~now_ms:5000;
  render_case "wait.render_timeout_finished" ~woke_by:Wait.Timeout
    ~timeout_ms:270000
    ~finished:[ finished ~duration_ms:65000 ~body:"done output" "j1" "completed" ]
    ~unclaimed:[] ~running:[] ~now_ms:5000;
  render_case "wait.render_bodies" ~woke_by:Wait.Job_wake ~timeout_ms:1000
    ~finished:
      [
        finished "a" "completed";
        finished ~body:"   \n " "b" "error";
        finished ~duration_ms:500 ~body:"real" "c" "cancelled";
      ]
    ~unclaimed:[ finished ~duration_ms:120000 "u1" "completed" ]
    ~running:
      [ running_job "r1" "codemode" 0; running_job "r2" "subagent" 30000 ]
    ~now_ms:90000;
  line_raw "wait.running_list_none"
    (opt_s (Wait.format_running_list [] 1000));
  line "wait.running_list"
    (Option.value
       (Wait.format_running_list [ running_job "x" "image" 0 ] 45000)
       ~default:"-")

(* ---------- wait execute ---------- *)

type wait_script = {
  jobs_queue : Wait.job list list;
  inbox_queue : Wait.inbox_item list list;
  cancel_queue : bool list;
  collect_checks : int;
  collect_result : Wait.wake_reason * Wait.finished list;
  get_queue : Wait.job option list;
  now_queue : int list;
  save_queue : string option list;
}

let wait_case label script =
  let log = ref [] in
  let jobs_queue = ref script.jobs_queue in
  let inbox_queue = ref script.inbox_queue in
  let cancel_queue = ref script.cancel_queue in
  let get_queue = ref script.get_queue in
  let now_queue = ref script.now_queue in
  let save_queue = ref script.save_queue in
  let pop queue default =
    match !queue with
    | [] -> default
    | head :: rest ->
        queue := rest;
        head
  in
  let jobs () =
    log := "jobs" :: !log;
    pop jobs_queue []
  in
  let inbox () =
    log := "inbox" :: !log;
    pop inbox_queue []
  in
  let now_ms () =
    log := "now" :: !log;
    match !now_queue with
    | [] -> (match script.now_queue with [] -> 0 | _ -> List.hd (List.rev script.now_queue))
    | head :: rest ->
        now_queue := rest;
        head
  in
  let cancel_inbox id =
    log := ("cancel_inbox:" ^ id) :: !log;
    pop cancel_queue false
  in
  let collect claimable running_ids cap_ms check =
    log :=
      Printf.sprintf "collect:%s|%s|%d"
        (String.concat "," claimable)
        (String.concat "," running_ids) cap_ms
      :: !log;
    for _ = 1 to script.collect_checks do
      let reason = check () in
      log :=
        Printf.sprintf "check:%d"
          (match reason with
          | Wait.Job_wake -> 0
          | Wait.Steer Wait.User_message -> 1
          | Wait.Steer Wait.Automation -> 2
          | Wait.Timeout -> 3)
        :: !log
    done;
    script.collect_result
  in
  let get id =
    log := ("get:" ^ id) :: !log;
    pop get_queue None
  in
  let save body =
    log := Printf.sprintf "save:%d" (String.length body) :: !log;
    pop save_queue None
  in
  line label
    (Wait.execute ~session_id:"sess" ~cap_ms:270000 ~now_ms ~jobs ~inbox
       ~cancel_inbox ~collect ~get ~save);
  show_log (ref (List.rev !log))

let base_script =
  {
    jobs_queue = [];
    inbox_queue = [];
    cancel_queue = [];
    collect_checks = 0;
    collect_result = (Wait.Timeout, []);
    get_queue = [];
    now_queue = [ 100000 ];
    save_queue = [];
  }

let () =
  wait_case "wait.exec_steer_user"
    { base_script with
      inbox_queue = [ [ inbox_item "1" "user" "steer" "hi" ] ];
      jobs_queue = [ [ running_job "r1" "shell" 0 ] ];
    };
  wait_case "wait.exec_steer_automation"
    { base_script with
      inbox_queue =
        [ [ inbox_item "1" "synthetic" "steer" "x"
              ~metadata:[ ("source", Json.String "automation") ] ] ];
    };
  wait_case "wait.exec_claim_job"
    { base_script with
      inbox_queue =
        [ [ inbox_item "m1" "synthetic" "queue"
              "<background-result id=\"j1\">\nall done\n</background-result>"
              ~metadata:
                [ ("jobID", Json.String "j1");
                  ("state", Json.String "completed");
                  ("source", Json.String "shell");
                  ("outputLength", Json.Number "42") ] ] ];
      cancel_queue = [ true ];
      jobs_queue = [ [ running_job "r9" "shell" 0 ] ];
    };
  wait_case "wait.exec_claim_child"
    { base_script with
      inbox_queue =
        [ [ inbox_item "m1" "synthetic" "queue" "child result"
              ~metadata:[ ("childID", Json.String "c1") ] ] ];
      cancel_queue = [ true ];
    };
  wait_case "wait.exec_claim_lost_race"
    { base_script with
      inbox_queue =
        [ [ inbox_item "m1" "synthetic" "queue" "body"
              ~metadata:[ ("jobID", Json.String "j1") ] ] ];
      cancel_queue = [ false ];
      jobs_queue =
        [ [ running_job "j1" "shell" 0; running_job "j2" "shell" 0 ];
          [ running_job "j2" "shell" 0 ] ];
      collect_result =
        (Wait.Job_wake, [ finished ~body:"j2 done" "j2" "completed" ]);
    };
  wait_case "wait.exec_no_running"
    { base_script with
      jobs_queue =
        [ [ { (running_job "d1" "shell" 0) with status = "completed" } ] ];
    };
  wait_case "wait.exec_collect_unclaimed"
    { base_script with
      jobs_queue =
        [ [ running_job "s1" "shell" 0;
            running_job "sub1" "subagent" 10000;
            running_job "sub2" "subagent" 20000;
            running_job "sub3" "subagent" 30000 ];
          [ running_job "s1" "shell" 0 ] ];
      collect_result =
        (Wait.Job_wake, [ finished ~duration_ms:30000 ~body:"shell out" "s1" "completed" ]);
      get_queue =
        [ Some { (running_job "sub1" "subagent" 10000) with
                 status = "completed"; completed_ms = Some 80000 };
          Some (running_job "sub2" "subagent" 20000);
          None ];
    };
  wait_case "wait.exec_collect_timeout"
    { base_script with
      jobs_queue =
        [ [ running_job "s1" "shell" 40000 ];
          [ running_job "s1" "shell" 40000 ] ];
      collect_result = (Wait.Timeout, []);
    };
  wait_case "wait.exec_collect_steer_check"
    { base_script with
      inbox_queue =
        [ []; [ inbox_item "1" "user" "steer" "interrupt" ] ];
      jobs_queue = [ [ running_job "s1" "shell" 0 ]; [] ];
      collect_checks = 1;
      collect_result = (Wait.Steer Wait.User_message, []);
    };
  wait_case "wait.exec_duration_clamp"
    { base_script with
      jobs_queue =
        [ [ running_job "sub1" "subagent" 50000 ]; [] ];
      collect_result = (Wait.Job_wake, []);
      get_queue =
        [ Some { (running_job "sub1" "subagent" 50000) with
                 status = "error"; completed_ms = Some 40000 } ];
    }

(* ---------- cancel ---------- *)

let () =
  line "cancel.line_cancelled" (Cancel.line Cancel.Cancelled "j1");
  line "cancel.line_finished" (Cancel.line Cancel.Finished "j2");
  line "cancel.line_missing" (Cancel.line Cancel.Missing "j3");
  let cancel_case label outcomes ids =
    let log = ref [] in
    let queue = ref outcomes in
    let outcome id =
      log := ("outcome:" ^ id) :: !log;
      match !queue with
      | [] -> Cancel.Missing
      | head :: rest ->
          queue := rest;
          head
    in
    line label (Cancel.execute ~outcome ids);
    show_log (ref (List.rev !log))
  in
  cancel_case "cancel.exec_empty" [] [];
  cancel_case "cancel.exec_dedup"
    [ Cancel.Cancelled; Cancel.Finished; Cancel.Missing ]
    [ "a"; "b"; "a"; "c"; "b" ];
  cancel_case "cancel.exec_unscripted" [] [ "x" ]

(* ---------- env-secret ---------- *)

let () =
  List.iter
    (fun name ->
      line_raw ("env.valid:" ^ esc name) (bool_s (Env.valid_name name)))
    [ ""; "A"; "_"; "_A1"; "ELEVENLABS_API_KEY"; "a"; "1A"; "A-B"; "A B";
      "A.B"; String.make 128 'A'; String.make 129 'A'; "Z9_" ];
  line "env.scope_project" (Env.scope_to_string Env.Project);
  line "env.scope_global" (Env.scope_to_string Env.Global);
  List.iter
    (fun text ->
      line_raw ("env.scope_of:" ^ esc text)
        (match Env.scope_of_string text with
        | Some Env.Project -> "0"
        | Some Env.Global -> "1"
        | None -> "-1"))
    [ "project"; "global"; "Project"; ""; "local" ];
  line_raw "env.perm"
    (show_perm
       (Env.permission_request
          { Env.name = "MY_KEY"; reason = None; scope = None }));
  let summaries =
    [ { Env.name = "K"; scope = Env.Global };
      { Env.name = "K"; scope = Env.Project };
      { Env.name = "J"; scope = Env.Global } ]
  in
  let show_find label items target =
    line_raw label
      (match Env.find_effective items target with
      | None -> "-"
      | Some s -> esc s.name ^ ":" ^ Env.scope_to_string s.scope)
  in
  show_find "env.find_project_first" summaries "K";
  show_find "env.find_global" summaries "J";
  show_find "env.find_missing" summaries "Z";
  line "env.fallback_reason" (Env.fallback_message "MY_KEY" (Some "need it"));
  line "env.fallback_plain" (Env.fallback_message "MY_KEY" None);
  let show_settled label summary status =
    let result = Env.settled summary status in
    line_raw label
      (join
         [ esc result.output.name; esc result.output.status;
           Env.scope_to_string result.output.scope; esc result.content;
           esc (Json.to_string result.metadata) ])
  in
  show_settled "env.settled_already"
    { Env.name = "K"; scope = Env.Project } "already_set";
  show_settled "env.settled_set" { Env.name = "K"; scope = Env.Global } "set";
  show_settled "env.settled_other"
    { Env.name = "K"; scope = Env.Project } "weird"

let env_case label ~auth ~lists ~asks input =
  let log = ref [] in
  let auth_queue = ref auth in
  let list_queue = ref lists in
  let ask_queue = ref asks in
  let authorize req =
    log := ("authorize:" ^ show_perm req) :: !log;
    match !auth_queue with
    | [] -> false
    | head :: rest ->
        auth_queue := rest;
        head
  in
  let list () =
    log := "list" :: !log;
    match !list_queue with
    | [] -> []
    | head :: rest ->
        list_queue := rest;
        head
  in
  let ask (request : Env.form_request) =
    log :=
      Printf.sprintf "ask:%s|%s|%s|%s|%s" request.title request.message
        request.name
        (match request.reason with None -> "-" | Some r -> r)
        (Env.scope_to_string request.default_scope)
      :: !log;
    match !ask_queue with
    | [] -> Env.Cancelled None
    | head :: rest ->
        ask_queue := rest;
        head
  in
  Env.last_error_metadata := Some (Json.String "stale");
  (match Env.execute_with_metadata ~authorize ~list ~ask input with
  | Ok result ->
      line_raw label
        (join
           [ "ok"; esc result.output.name; esc result.output.status;
             Env.scope_to_string result.output.scope; esc result.content;
             esc (Json.to_string result.metadata) ])
  | Error (message, metadata) ->
      line_raw label
        (join
           [ "error"; esc message;
             (match metadata with
             | None -> "-"
             | Some value -> esc (Json.to_string value)) ]));
  line_raw "env.last_error"
    (match !Env.last_error_metadata with
    | None -> "-"
    | Some value -> esc (Json.to_string value));
  show_log (ref (List.rev !log))

let env_input ?reason ?scope name : Env.input = { name; reason; scope }

let () =
  env_case "env.exec_invalid" ~auth:[ true ] ~lists:[] ~asks:[]
    (env_input "lower");
  env_case "env.exec_denied" ~auth:[ false ] ~lists:[] ~asks:[]
    (env_input "MY_KEY");
  env_case "env.exec_already_project" ~auth:[ true ]
    ~lists:[ [ { Env.name = "MY_KEY"; scope = Env.Global };
               { Env.name = "MY_KEY"; scope = Env.Project } ] ]
    ~asks:[] (env_input "MY_KEY");
  env_case "env.exec_already_global" ~auth:[ true ]
    ~lists:[ [ { Env.name = "MY_KEY"; scope = Env.Global } ] ] ~asks:[]
    (env_input ~scope:Env.Project "MY_KEY");
  env_case "env.exec_cancelled_msg" ~auth:[ true ] ~lists:[ [] ]
    ~asks:[ Env.Cancelled (Some "not now") ]
    (env_input ~reason:"for the API" ~scope:Env.Global "MY_KEY");
  env_case "env.exec_cancelled_plain" ~auth:[ true ] ~lists:[ [] ]
    ~asks:[ Env.Cancelled None ] (env_input "MY_KEY");
  env_case "env.exec_skipped" ~auth:[ true ] ~lists:[ [] ]
    ~asks:[ Env.Answered { status = "skipped"; scope = Some Env.Global } ]
    (env_input "MY_KEY");
  env_case "env.exec_saved" ~auth:[ true ]
    ~lists:[ []; [ { Env.name = "MY_KEY"; scope = Env.Global } ] ]
    ~asks:[ Env.Answered { status = "saved"; scope = Some Env.Global } ]
    (env_input "MY_KEY");
  env_case "env.exec_not_saved" ~auth:[ true ] ~lists:[ []; [] ]
    ~asks:[ Env.Answered { status = "saved"; scope = None } ]
    (env_input "MY_KEY");
  env_case "env.exec_unscripted_ask" ~auth:[ true ] ~lists:[ [] ] ~asks:[]
    (env_input "MY_KEY");
  (* form_tool ref *)
  Env.form_tool := Some ("msg-1", "call-2");
  line_raw "env.form_tool"
    (match !Env.form_tool with
    | None -> "-"
    | Some (m, i) -> esc m ^ "|" ^ esc i);
  Env.form_tool := None;
  line_raw "env.form_tool_none"
    (match !Env.form_tool with None -> "-" | Some _ -> "some")

(* ---------- redactor ---------- *)

let () =
  List.iter
    (fun text ->
      line ("env.b64:" ^ esc text) (Env.base64 text);
      line ("env.b64url:" ^ esc text) (Env.base64 ~url:true text))
    [ ""; "a"; "ab"; "abc"; "abcd"; "hello world"; "\xfb\xff\xfe";
      "secret-value-123" ];
  List.iter
    (fun text -> line ("env.json_escaped:" ^ esc text) (Env.json_escaped text))
    [ "plain"; "with \"quote\""; "back\\slash"; "new\nline"; "tab\there";
      "ctrl\x01\x1f"; "utf8 \xc3\xa9" ];
  List.iter
    (fun text -> line ("env.uri:" ^ esc text) (Env.uri_encoded text))
    [ "plain-_.~!'()*"; "a b"; "a+b=c&d"; "100%"; "caf\xc3\xa9"; "a/b?c#d" ];
  List.iter
    (fun raw ->
      line_raw ("env.variants:" ^ esc raw) (strs (Env.variants raw)))
    [ "short"; "secret1"; "  padded secret  "; "with space and \"quote\"";
      "a+b=c/d?e"; "line1\nline2secret"; "exactly6" ];
  let redactor_case label secrets retired texts values =
    let redactor = Env.create_redactor secrets retired in
    line_raw label
      (join [ bool_s redactor.active;
              string_of_int redactor.max_needle_length ]);
    List.iter
      (fun text -> line "env.redact_text" (redactor.text text))
      texts;
    List.iter
      (fun value ->
        line "env.redact_value" (Json.to_string (redactor.value value)))
      values
  in
  redactor_case "env.redactor_empty" [] [] [ "anything here" ]
    [ Json.String "keep" ];
  redactor_case "env.redactor_short" [ ("K", "abc") ] [] [ "abc abc" ] [];
  redactor_case "env.redactor_basic"
    [ ("API_KEY", "sk-live-123456") ] []
    [ "key is sk-live-123456 ok";
      "encoded c2stbGl2ZS0xMjM0NTY= end";
      "nothing to hide";
      "sk-live-12345";
      "x" ]
    [ Json.Object
        [ ("auth", Json.String "Bearer sk-live-123456");
          ("nested", Json.Array [ Json.String "sk-live-123456"; Json.Number "3";
                                  Json.Bool true; Json.Null ]) ];
      Json.String "sk-live-123456" ];
  redactor_case "env.redactor_retired"
    [ ("NEW", "new-secret-99") ] [ ("OLD", "old-secret-11") ]
    [ "old-secret-11 and new-secret-99" ] [];
  redactor_case "env.redactor_dup"
    [ ("FIRST", "shared-secret"); ("SECOND", "shared-secret") ] []
    [ "shared-secret" ] [];
  redactor_case "env.redactor_overlap"
    [ ("LONG", "abcdefghij"); ("SHORT", "cdefgh") ] []
    [ "xabcdefghijy"; "xcdefghy" ] [];
  redactor_case "env.redactor_key"
    [ ("K", "key-secret-1") ] []
    []
    [ Json.Object [ ("key-secret-1", Json.String "v") ] ]

(* ---------- websearch pure ---------- *)

let show_selection = function
  | None -> "-"
  | Some Ws.Random -> "random"
  | Some (Ws.Provider id) -> "provider:" ^ esc id
  | Some Ws.Disabled -> "disabled"

let () =
  List.iter
    (fun selection ->
      line "ws.sel_to_json" (Json.to_string (Ws.selection_to_json selection)))
    [ Ws.Random; Ws.Provider "exa"; Ws.Disabled ];
  List.iter
    (fun text ->
      let value =
        match Json.parse text with Ok v -> v | Error _ -> Json.Null
      in
      line_raw ("ws.sel_of_json:" ^ esc text)
        (show_selection (Ws.selection_of_json value));
      line_raw ("ws.sel_of_config:" ^ esc text)
        (show_selection (Ws.selection_of_config value)))
    [ "\"random\""; "\"exa\""; "false"; "true"; "null"; "3";
      "{\"provider\":\"random\"}"; "{\"provider\":\"tavily\"}";
      "{\"provider\":3}"; "{}"; "[]" ];
  List.iter
    (fun id -> line_raw ("ws.known:" ^ esc id) (bool_s (Ws.known id)))
    [ "exa"; "opencode"; ""; "EXA" ];
  line_raw "ws.known_in"
    (bool_s (Ws.known_in [ Ws.hosted_provider ] "opencode"));
  List.iter
    (fun text ->
      line_raw ("ws.date:" ^ esc text) (opt_f (Ws.parse_date_ms text)))
    [ "2026-01-15"; "2026-01-15T10:30:00Z"; "2026-01-15T10:30Z";
      "2026-01-15 10:30:00"; "2026-01-15T10:30:00.5Z";
      "2026-01-15T10:30:00.25Z"; "2026-01-15T10:30:00.1234Z";
      "2026-01-15T10:30:00+02:00"; "2026-01-15T10:30:00-05:30";
      "2026-01-15T10:30:00+0200"; "2026-01-15T10:30:00.123+01:00";
      "1970-01-01T00:00:00Z"; "1969-12-31"; "2026-13-01"; "2026-02-30";
      "2026-1-15"; "15-01-2026"; ""; "garbage"; " 2026-01-15 ";
      "2026-01-15T25:00:00Z"; "2026-01-15T10:30:00.";
      "2026-01-15T10:30:00+"; "0001-01-01"; "9999-12-31T23:59:59Z" ];
  List.iter
    (fun (value, now) ->
      line_raw
        (Printf.sprintf "ws.cooldown:%s:%d" (opt_s value) now)
        (string_of_int (Ws.cooldown_millis value now)))
    [ (None, 0); (Some "", 0); (Some "  ", 0); (Some "5", 0);
      (Some "0", 0); (Some "-1", 0); (Some "1.5", 0); (Some "inf", 0);
      (Some "nan", 0); (Some " 30 ", 0); (Some "0x1p4", 0);
      (Some "2026-01-15T10:30:00Z", 0);
      (Some "1970-01-01T00:01:00Z", 30000);
      (Some "1970-01-01T00:00:30Z", 60000); (Some "garbage", 0);
      (Some "1e3", 0) ];
  let failover_case label error now =
    line_raw label (opt_i (Ws.failover_until error now))
  in
  failover_case "ws.failover_mcp"
    (Ws.execute_error ~mcp_message:"tool error" "m") 1000;
  failover_case "ws.failover_mcp_status"
    (Ws.execute_error ~status:500 ~mcp_message:"tool error" "m") 1000;
  failover_case "ws.failover_429"
    (Ws.execute_error ~status:429 ~retry_after:"10" "m") 1000;
  failover_case "ws.failover_429_none" (Ws.execute_error ~status:429 "m") 1000;
  failover_case "ws.failover_402" (Ws.execute_error ~status:402 "m") 1000;
  failover_case "ws.failover_432" (Ws.execute_error ~status:432 "m") 1000;
  failover_case "ws.failover_500" (Ws.execute_error ~status:500 "m") 1000;
  failover_case "ws.failover_none" (Ws.execute_error "m") 1000;
  List.iter
    (fun (headers, name) ->
      line_raw "ws.header" (opt_s (Ws.header_value headers name)))
    [ ([ ("Retry-After", "10"); ("x-a", "1") ], "retry-after");
      ([ ("retry-after", "5") ], "retry-after");
      ([ ("X", "1") ], "retry-after"); ([], "retry-after") ];
  List.iter
    (fun value -> line_raw "ws.non_empty" (opt_s (Ws.non_empty value)))
    [ None; Some ""; Some "x" ];
  let result = Ws.make_result ~url:"https://a" () in
  line_raw "ws.make_result"
    (join [ esc result.url; opt_s result.title; opt_s result.content;
            opt_f result.published ])

let () =
  List.iter
    (fun body ->
      line_raw "ws.extract"
        (match Ws.extract_result body with
        | None -> "none"
        | Some (Error message) -> "error:" ^ esc message
        | Some (Ok value) -> "ok:" ^ esc (Json.to_string value)))
    [ "{\"id\":1,\"result\":{\"a\":1}}";
      "{\"id\":1,\"method\":\"x\",\"result\":{}}";
      "{\"result\":{}}";
      "{\"id\":1,\"error\":{\"message\":\"boom\"}}";
      "{\"id\":1,\"error\":{\"code\":3}}";
      "{\"id\":1,\"error\":\"text\"}";
      "{\"id\":null,\"result\":[1,2]}";
      "not json"; ""; "[]"; "  {\"id\":1,\"result\":true}  ";
      "event: message\ndata: {\"id\":1,\"result\":{\"sse\":1}}\n\n";
      "data: {\"method\":\"note\"}\ndata: {\"id\":2,\"result\":2}\n";
      "data:garbage\ndata: {\"id\":1,\"error\":{\"message\":\"sse err\"}}" ];
  List.iter
    (fun text ->
      let value =
        match Json.parse text with Ok v -> v | Error _ -> Json.Null
      in
      line_raw "ws.text_content" (opt_s (Ws.text_content value));
      line_raw "ws.strict_text"
        (match Ws.strict_text_content value with
        | None -> "invalid"
        | Some inner -> "ok:" ^ opt_s inner))
    [ "{\"content\":[{\"type\":\"text\",\"text\":\"hello\"}]}";
      "{\"content\":[{\"type\":\"text\",\"text\":\"\"},{\"type\":\"text\",\"text\":\"second\"}]}";
      "{\"content\":[]}";
      "{\"content\":[{\"type\":\"image\",\"text\":\"x\"}]}";
      "{\"content\":[{\"type\":\"text\"}]}";
      "{\"content\":[{\"type\":\"text\",\"text\":3}]}";
      "{\"content\":\"nope\"}"; "{}"; "{\"content\":[\"str\"]}" ];
  let fields =
    [ ("a", Json.String "va"); ("b", Json.Null); ("c", Json.Number "3") ]
  in
  List.iter
    (fun name ->
      line_raw ("ws.strict_string:" ^ name)
        (opt_s (Ws.strict_string fields name));
      line_raw ("ws.strict_optional:" ^ name)
        (match Ws.strict_optional_string fields name with
        | None -> "invalid"
        | Some inner -> "ok:" ^ opt_s inner);
      line_raw ("ws.json_string_field:" ^ name)
        (opt_s (Ws.json_string_field fields name)))
    [ "a"; "b"; "c"; "missing" ];
  List.iter
    (fun (block, name) ->
      line_raw "ws.field_line" (opt_s (Ws.field_line block name)))
    [ ("URL: https://a\nTitle: Hi", "URL");
      ("Title:Hi", "Title"); ("URLx: nope", "URL"); ("", "URL") ];
  let exa_text =
    "Title: First\nURL: https://a.example\nPublished: 2026-01-15T10:30:00Z\nHighlights:\nfirst body\nmore\n\n---\n\nTitle: N/A\nURL: https://b.example\nPublished: N/A\nText: second body\n\n---\n\nTitle: No URL\nHighlights: orphan\n\n---\n\nURL: \nTitle: Empty URL\n\n---\n\nURL: https://c.example\nHighlights: inline start\nrest"
  in
  line_raw "ws.exa_count"
    (string_of_int (List.length (Ws.parse_exa_results exa_text)));
  show_results (Ws.parse_exa_results exa_text);
  show_results (Ws.parse_exa_results "");
  show_results
    (Ws.parse_exa_results "URL: https://only.example\nText:\n  \n")

(* ---------- transport / mcp / providers ---------- *)

type transport_script = {
  queue : (int * (string * string) list * string, string) result list;
}

let mk_transport script log : Ws.transport =
  let queue = ref script.queue in
  fun ~url ~accept ~headers ~body ->
    log :=
      Printf.sprintf "transport:%s|%s|%s|%s" url accept
        (String.concat ";"
           (List.map (fun (k, v) -> k ^ "=" ^ v) headers))
        (Json.to_string body)
      :: !log;
    match !queue with
    | [] -> Error "unscripted transport"
    | head :: rest ->
        queue := rest;
        head

let mcp_body result =
  Json.to_string
    (Json.Object
       [ ("jsonrpc", Json.String "2.0"); ("id", Json.Number "1");
         ("result", result) ])

let text_result text =
  Json.Object
    [ ("content",
       Json.Array
         [ Json.Object
             [ ("type", Json.String "text"); ("text", Json.String text) ] ]) ]

let mcp_case label queue =
  let log = ref [] in
  let transport = mk_transport { queue } log in
  (match
     Ws.mcp_call transport ~url:"https://mcp.example" ~tool:"search"
       ~arguments:(Json.Object [ ("query", Json.String "q") ])
       ~headers:[ ("X-Test", "1") ]
   with
  | Ok None -> line_raw label "ok-none"
  | Ok (Some value) -> line label ("ok:" ^ Json.to_string value)
  | Error e ->
      line_raw label "error";
      show_exec_error e);
  show_log (ref (List.rev !log))

let () =
  mcp_case "ws.mcp_transport_error" [ Error "conn refused" ];
  mcp_case "ws.mcp_http_error"
    [ Ok (503, [ ("Retry-After", "7") ], "down") ];
  mcp_case "ws.mcp_http_error_no_retry" [ Ok (404, [], "nope") ];
  mcp_case "ws.mcp_too_big"
    [ Ok (200, [], String.make (Ws.max_response_bytes + 1) 'x') ];
  mcp_case "ws.mcp_none" [ Ok (200, [], "{\"id\":1}") ];
  mcp_case "ws.mcp_rpc_error"
    [ Ok (200, [], "{\"id\":1,\"error\":{\"message\":\"rpc boom\"}}") ];
  mcp_case "ws.mcp_is_error"
    [ Ok
        ( 200, [],
          mcp_body
            (Json.Object
               [ ("isError", Json.Bool true);
                 ("content",
                  Json.Array
                    [ Json.Object [ ("text", Json.String "first") ];
                      Json.Object [ ("text", Json.String "") ];
                      Json.Object [ ("text", Json.String "second") ] ]) ]) )
    ];
  mcp_case "ws.mcp_is_error_empty"
    [ Ok
        ( 200, [],
          mcp_body
            (Json.Object
               [ ("isError", Json.Bool true);
                 ("content", Json.Array []) ]) )
    ];
  mcp_case "ws.mcp_ok" [ Ok (200, [], mcp_body (text_result "hello")) ];
  mcp_case "ws.mcp_unscripted" []

let provider_case label ~credential provider_id queue =
  let log = ref [] in
  let transport = mk_transport { queue } log in
  let provider =
    match
      List.find_opt (fun (p : Ws.provider) -> p.id = provider_id) Ws.providers
    with
    | Some p -> p
    | None -> { Ws.id = provider_id; name = provider_id; env = "" }
  in
  show_exec label
    (Ws.execute_provider transport ~user_agent:"ua-test" ~credential provider
       ~query:"find things");
  show_log (ref (List.rev !log))

let () =
  provider_case "ws.exa_key" ~credential:(Some "key/with+special") "exa"
    [ Ok
        ( 200, [],
          mcp_body
            (text_result
               "Title: T\nURL: https://a.example\nHighlights: body") ) ];
  provider_case "ws.exa_no_key" ~credential:None "exa"
    [ Ok (200, [], mcp_body (text_result "")) ];
  provider_case "ws.exa_invalid" ~credential:None "exa"
    [ Ok
        ( 200, [],
          mcp_body
            (Json.Object
               [ ("content",
                  Json.Array
                    [ Json.Object [ ("type", Json.String "image") ] ]) ]) )
    ];
  provider_case "ws.exa_none" ~credential:None "exa"
    [ Ok (200, [], "{\"id\":1}") ];
  provider_case "ws.tavily_key" ~credential:(Some "tv-key") "tavily"
    [ Ok
        ( 200, [],
          "{\"results\":[{\"url\":\"https://a\",\"title\":\"A\",\"content\":\"body\"},{\"url\":\"https://b\",\"title\":\"\",\"content\":\"\"}]}"
        ) ];
  provider_case "ws.tavily_keyless" ~credential:None "tavily"
    [ Ok (200, [], "{\"results\":[]}") ];
  provider_case "ws.tavily_http" ~credential:None "tavily"
    [ Ok (429, [ ("retry-after", "3") ], "slow") ];
  provider_case "ws.tavily_invalid_item" ~credential:None "tavily"
    [ Ok (200, [], "{\"results\":[{\"url\":\"https://a\",\"title\":\"A\"}]}") ];
  provider_case "ws.tavily_invalid_json" ~credential:None "tavily"
    [ Ok (200, [], "not json") ];
  provider_case "ws.tavily_transport" ~credential:None "tavily"
    [ Error "dns fail" ];
  let parallel_result items =
    Json.Object
      [ ("content",
         Json.Array
           [ Json.Object
               [ ("type", Json.String "text");
                 ("text", Json.String "summary") ] ]);
        ("structuredContent", Json.Object [ ("results", Json.Array items) ]) ]
  in
  provider_case "ws.parallel_ok" ~credential:(Some "p-key") "parallel"
    [ Ok
        ( 200, [],
          mcp_body
            (parallel_result
               [ Json.Object
                   [ ("url", Json.String "https://a");
                     ("title", Json.String "A");
                     ("publish_date", Json.String "2026-01-15");
                     ("excerpts",
                      Json.Array [ Json.String "one"; Json.String "two" ]) ];
                 Json.Object
                   [ ("url", Json.String "https://b");
                     ("title", Json.Null);
                     ("publish_date", Json.Null);
                     ("excerpts", Json.Array []) ] ]) )
    ];
  provider_case "ws.parallel_invalid_excerpt" ~credential:None "parallel"
    [ Ok
        ( 200, [],
          mcp_body
            (parallel_result
               [ Json.Object
                   [ ("url", Json.String "https://a");
                     ("excerpts", Json.Array [ Json.Number "1" ]) ] ]) )
    ];
  provider_case "ws.parallel_no_structured" ~credential:None "parallel"
    [ Ok (200, [], mcp_body (text_result "only text")) ];
  let firecrawl_text =
    "{\"data\":{\"web\":[{\"url\":\"https://a\",\"title\":\"A\",\"description\":\"desc\"},{\"url\":\"https://b\",\"title\":null,\"description\":null}]}}"
  in
  provider_case "ws.firecrawl_ok" ~credential:(Some "fc-key") "firecrawl"
    [ Ok (200, [], mcp_body (text_result firecrawl_text)) ];
  provider_case "ws.firecrawl_bad_item" ~credential:None "firecrawl"
    [ Ok
        ( 200, [],
          mcp_body
            (text_result
               "{\"data\":{\"web\":[{\"url\":\"https://a\"},{\"title\":\"no url\"}]}}")
        ) ];
  provider_case "ws.firecrawl_no_text" ~credential:None "firecrawl"
    [ Ok (200, [], mcp_body (text_result "")) ];
  provider_case "ws.unknown_provider" ~credential:None "nope" []

let tinyfish_results =
  "{\"results\":[{\"url\":\"https://a\",\"title\":\"A\",\"snippet\":\"snip\"},{\"url\":\"https://b\",\"title\":\"B\",\"snippet\":\"\"}]}"

let () =
  provider_case "ws.tinyfish_keyless" ~credential:None "tinyfish"
    [ Ok (200, [], mcp_body (text_result tinyfish_results)) ];
  provider_case "ws.tinyfish_bad_item" ~credential:None "tinyfish"
    [ Ok
        ( 200, [],
          mcp_body
            (text_result "{\"results\":[{\"url\":\"https://a\",\"title\":\"A\"}]}")
        ) ];
  provider_case "ws.tinyfish_keyed" ~credential:(Some "tf-key") "tinyfish"
    [ Ok (200, [ ("Mcp-Session-Id", "sess-9") ], "{}");
      Ok (202, [], "");
      Ok (200, [], mcp_body (text_result tinyfish_results)) ];
  provider_case "ws.tinyfish_init_http" ~credential:(Some "tf-key") "tinyfish"
    [ Ok (401, [ ("retry-after", "9") ], "no") ];
  provider_case "ws.tinyfish_no_session" ~credential:(Some "tf-key")
    "tinyfish" [ Ok (200, [], "{}") ];
  provider_case "ws.tinyfish_notify_http" ~credential:(Some "tf-key")
    "tinyfish"
    [ Ok (200, [ ("mcp-session-id", "s1") ], "{}"); Ok (500, [], "bad") ];
  provider_case "ws.tinyfish_init_transport" ~credential:(Some "tf-key")
    "tinyfish" [ Error "tls fail" ]

(* ---------- hosted ---------- *)

let hosted_case label ~credential queue =
  let log = ref [] in
  let transport = mk_transport { queue } log in
  show_exec label
    (Ws.execute_hosted transport ~credential ~query:"hosted q");
  show_log (ref (List.rev !log))

let hosted_ok_body =
  "{\"providerID\":\"opencode\",\"results\":[{\"url\":\"https://a\",\"title\":\"A\",\"content\":\"body\",\"time\":{\"published\":1768473000000}},{\"url\":\"https://b\",\"title\":null,\"content\":null,\"time\":{}}]}"

let () =
  hosted_case "ws.hosted_none" ~credential:None [];
  hosted_case "ws.hosted_external"
    ~credential:
      (Some (Credential.External { method_id = "ext"; metadata = None }))
    [];
  hosted_case "ws.hosted_key" ~credential:(Some (Credential.Key { key = "k1"; metadata = None }))
    [ Ok (200, [], hosted_ok_body) ];
  hosted_case "ws.hosted_oauth_org"
    ~credential:
      (Some
         (Credential.OAuth
            { method_id = "m"; refresh = "r"; access = "tok"; expires = 0;
              metadata =
                Some
                  [ ("orgID", Json.String "org-1");
                    ("server", Json.String "https://console.example.com/base/") ] }))
    [ Ok (200, [], hosted_ok_body) ];
  hosted_case "ws.hosted_legacy_server"
    ~credential:
      (Some
         (Credential.Key
            { key = "k";
              metadata =
                Some [ ("server", Json.String "https://console.opencode.ai/team") ] }))
    [ Ok (200, [], hosted_ok_body) ];
  hosted_case "ws.hosted_bad_server"
    ~credential:
      (Some
         (Credential.Key
            { key = "k";
              metadata = Some [ ("server", Json.String "ftp://x") ] }))
    [];
  hosted_case "ws.hosted_bad_server2"
    ~credential:
      (Some
         (Credential.Key
            { key = "k";
              metadata = Some [ ("server", Json.String "not a url") ] }))
    [];
  hosted_case "ws.hosted_http"
    ~credential:(Some (Credential.Key { key = "k"; metadata = None }))
    [ Ok (502, [ ("retry-after", "4") ], "bad gw") ];
  hosted_case "ws.hosted_mismatch"
    ~credential:(Some (Credential.Key { key = "k"; metadata = None }))
    [ Ok (200, [], "{\"providerID\":\"exa\",\"results\":[]}") ];
  hosted_case "ws.hosted_invalid"
    ~credential:(Some (Credential.Key { key = "k"; metadata = None }))
    [ Ok (200, [], "{\"results\":[]}") ];
  hosted_case "ws.hosted_no_time"
    ~credential:(Some (Credential.Key { key = "k"; metadata = None }))
    [ Ok
        ( 200, [],
          "{\"providerID\":\"opencode\",\"results\":[{\"url\":\"https://a\"}]}" )
    ];
  hosted_case "ws.hosted_time_text"
    ~credential:(Some (Credential.Key { key = "k"; metadata = None }))
    [ Ok
        ( 200, [],
          "{\"providerID\":\"opencode\",\"results\":[{\"url\":\"https://a\",\"time\":{\"published\":\"soon\"}}]}"
        ) ];
  hosted_case "ws.hosted_transport"
    ~credential:(Some (Credential.Key { key = "k"; metadata = None }))
    [ Error "reset" ]

let credential_case label ~credential provider_id queue =
  let log = ref [] in
  let transport = mk_transport { queue } log in
  let provider =
    if provider_id = "opencode" then Ws.hosted_provider
    else
      List.find (fun (p : Ws.provider) -> p.id = provider_id) Ws.providers
  in
  show_exec label
    (Ws.execute_provider_credential transport ~user_agent:"ua" ~credential
       provider ~query:"q");
  show_log (ref (List.rev !log))

let () =
  credential_case "ws.cred_hosted_key"
    ~credential:(Some (Credential.Key { key = "k"; metadata = None }))
    "opencode" [ Ok (200, [], hosted_ok_body) ];
  credential_case "ws.cred_exa_oauth"
    ~credential:
      (Some
         (Credential.OAuth
            { method_id = "m"; refresh = "r"; access = "tok"; expires = 0;
              metadata = None }))
    "exa" [ Ok (200, [], mcp_body (text_result "")) ];
  credential_case "ws.cred_exa_key"
    ~credential:(Some (Credential.Key { key = "exakey"; metadata = None }))
    "exa" [ Ok (200, [], mcp_body (text_result "")) ];
  credential_case "ws.cred_exa_external"
    ~credential:
      (Some (Credential.External { method_id = "e"; metadata = None }))
    "exa" [ Ok (200, [], mcp_body (text_result "")) ];
  credential_case "ws.cred_exa_none" ~credential:None "exa"
    [ Ok (200, [], mcp_body (text_result "")) ]

(* ---------- service ---------- *)

type service_script = {
  configured : Ws.selection option;
  providers : Ws.provider list;
  kv_initial : Json.t option;
  execute_queue : (Ws.search_result list, Ws.execute_error) result list;
  now_queue : int list;
  random_queue : float list;
}

let mk_service script log =
  let kv = ref script.kv_initial in
  let execute_queue = ref script.execute_queue in
  let now_queue = ref script.now_queue in
  let random_queue = ref script.random_queue in
  Ws.make_service ~configured:script.configured
    ~kv_get:(fun () ->
      log := "kv_get" :: !log;
      !kv)
    ~kv_set:(fun value ->
      log := ("kv_set:" ^ Json.to_string value) :: !log;
      kv := Some value)
    ~kv_remove:(fun () ->
      log := "kv_remove" :: !log;
      kv := None)
    ~execute:(fun (provider : Ws.provider) ~query ->
      log := Printf.sprintf "execute:%s|%s" provider.id query :: !log;
      match !execute_queue with
      | [] -> Error (Ws.execute_error "unscripted execute")
      | head :: rest ->
          execute_queue := rest;
          head)
    ~providers:script.providers
    ~now_ms:(fun () ->
      log := "now" :: !log;
      match !now_queue with
      | [] ->
          (match script.now_queue with
          | [] -> 0
          | _ -> List.hd (List.rev script.now_queue))
      | head :: rest ->
          now_queue := rest;
          head)
    ~random:(fun () ->
      log := "random" :: !log;
      match !random_queue with
      | [] ->
          (match script.random_queue with
          | [] -> 0.0
          | _ -> List.hd (List.rev script.random_queue))
      | head :: rest ->
          random_queue := rest;
          head)
    ()

let base_service =
  {
    configured = None;
    providers = Ws.providers;
    kv_initial = None;
    execute_queue = [];
    now_queue = [ 100000 ];
    random_queue = [ 0.0 ];
  }

let one_result url =
  [ { Tool_web.Websearch.url; title = Some "T"; content = None; published = None } ]

let () =
  let selection_case label script =
    let log = ref [] in
    let service = mk_service script log in
    line_raw label (show_selection (Ws.selection service));
    line_raw "ws.available" (bool_s (Ws.available service));
    show_log (ref (List.rev !log))
  in
  selection_case "ws.sel_configured_disabled"
    { base_service with configured = Some Ws.Disabled;
                        kv_initial = Some (Json.String "exa") };
  selection_case "ws.sel_configured_random"
    { base_service with configured = Some Ws.Random };
  selection_case "ws.sel_configured_known"
    { base_service with configured = Some (Ws.Provider "tavily") };
  selection_case "ws.sel_configured_unknown_kv"
    { base_service with configured = Some (Ws.Provider "nope");
                        kv_initial = Some (Json.String "exa") };
  selection_case "ws.sel_kv_random"
    { base_service with kv_initial = Some (Json.String "random") };
  selection_case "ws.sel_kv_disabled"
    { base_service with kv_initial = Some (Json.Bool false) };
  selection_case "ws.sel_kv_invalid"
    { base_service with kv_initial = Some (Json.Bool true) };
  selection_case "ws.sel_kv_none" base_service;
  let log = ref [] in
  let service = mk_service base_service log in
  Ws.select service (Ws.Provider "exa");
  line_raw "ws.select_then" (show_selection (Ws.selection service));
  Ws.select service Ws.Disabled;
  line_raw "ws.select_disabled" (show_selection (Ws.selection service));
  show_log (ref (List.rev !log))

let () =
  let default_case label script setup =
    let log = ref [] in
    let service = mk_service script log in
    setup service;
    line_raw label
      (match Ws.default_provider service with
      | Error e -> "error:" ^ show_ws_error e
      | Ok None -> "none"
      | Ok (Some p) -> "some:" ^ esc p.id);
    show_log (ref (List.rev !log))
  in
  default_case "ws.default_disabled"
    { base_service with configured = Some Ws.Disabled } (fun _ -> ());
  default_case "ws.default_none" base_service (fun _ -> ());
  default_case "ws.default_provider"
    { base_service with configured = Some (Ws.Provider "parallel") }
    (fun _ -> ());
  default_case "ws.default_random_first"
    { base_service with configured = Some Ws.Random } (fun _ -> ());
  default_case "ws.default_random_preferred"
    { base_service with configured = Some Ws.Random }
    (fun service ->
      Hashtbl.replace service.preferred None (ref (Some "tavily")));
  default_case "ws.default_random_preferred_gone"
    { base_service with configured = Some Ws.Random }
    (fun service ->
      Hashtbl.replace service.preferred None (ref (Some "gone")));
  default_case "ws.default_random_empty"
    { base_service with configured = Some Ws.Random; providers = [] }
    (fun _ -> ())

let () =
  let random_case label script affinity attempted setup =
    let log = ref [] in
    let service = mk_service script log in
    setup service;
    let cell = ref affinity in
    (match
       (try Ok (Ws.random_provider service cell attempted)
        with _ -> Error ())
     with
    | Error () -> line_raw label "raised"
    | Ok None -> line_raw label "none"
    | Ok (Some p) -> line_raw label ("some:" ^ esc p.id));
    line_raw "ws.affinity"
      (match !cell with None -> "-" | Some id -> esc id);
    show_log (ref (List.rev !log))
  in
  random_case "ws.random_affinity_hit"
    { base_service with configured = Some Ws.Random }
    (Some "tavily") [] (fun _ -> ());
  random_case "ws.random_affinity_cooled"
    { base_service with configured = Some Ws.Random; random_queue = [ 0.0 ] }
    (Some "exa") []
    (fun service ->
      Hashtbl.replace service.cooldowns "exa"
        (200000, Tool_web.Websearch.Request { provider_id = "exa"; status = Some 429;
                              mcp_message = None }));
  random_case "ws.random_attempted"
    { base_service with random_queue = [ 0.99 ] }
    None [ "exa"; "firecrawl"; "parallel"; "tavily" ] (fun _ -> ());
  random_case "ws.random_clamp"
    { base_service with random_queue = [ 1.5 ] } None [] (fun _ -> ());
  random_case "ws.random_negative"
    { base_service with random_queue = [ -0.5 ] } None [] (fun _ -> ());
  random_case "ws.random_all_cooled"
    { base_service with now_queue = [ 1000 ] }
    None []
    (fun service ->
      List.iter
        (fun (p : Ws.provider) ->
          Hashtbl.replace service.cooldowns p.id
            (2000, Tool_web.Websearch.Request { provider_id = p.id; status = None;
                                mcp_message = None }))
        Ws.providers);
  random_case "ws.random_purge"
    { base_service with now_queue = [ 5000 ]; random_queue = [ 0.0 ] }
    None []
    (fun service ->
      Hashtbl.replace service.cooldowns "exa"
        (4000, Tool_web.Websearch.Request { provider_id = "exa"; status = None;
                            mcp_message = None });
      Hashtbl.replace service.cooldowns "ghost"
        (9000, Tool_web.Websearch.Request { provider_id = "ghost"; status = None;
                            mcp_message = None }))

let query_case label script ?provider_id ?session_id ?(on_provider = false)
    setup =
  let log = ref [] in
  let service = mk_service script log in
  setup service;
  let on_provider_fn =
    if on_provider then
      Some (fun id -> log := ("on_provider:" ^ id) :: !log)
    else None
  in
  (match
     (try
        Ok
          (Ws.query service ?provider_id ?session_id
             ?on_provider:on_provider_fn ~query:"search q" ())
      with _ -> Error ())
   with
  | Error () -> line_raw label "raised"
  | Ok (Ok response) ->
      line_raw label ("ok:" ^ esc response.provider_id);
      show_results response.results
  | Ok (Error e) -> line_raw label ("error:" ^ show_ws_error e));
  show_log (ref (List.rev !log))

let () =
  query_case "ws.query_provider_id"
    { base_service with execute_queue = [ Ok (one_result "https://a") ] }
    ~provider_id:"tavily" (fun _ -> ());
  query_case "ws.query_provider_not_found" base_service
    ~provider_id:"nope" (fun _ -> ());
  query_case "ws.query_disabled"
    { base_service with configured = Some Ws.Disabled } (fun _ -> ());
  query_case "ws.query_required" base_service (fun _ -> ());
  query_case "ws.query_configured_provider"
    { base_service with configured = Some (Ws.Provider "exa");
                        execute_queue = [ Ok (one_result "https://a") ] }
    (fun _ -> ());
  query_case "ws.query_provider_error_no_failover"
    { base_service with configured = Some (Ws.Provider "exa");
                        execute_queue =
                          [ Error (Ws.execute_error ~status:429
                                     ~retry_after:"5" "slow") ] }
    (fun _ -> ());
  query_case "ws.query_random_success"
    { base_service with configured = Some Ws.Random;
                        random_queue = [ 0.0 ];
                        execute_queue = [ Ok (one_result "https://a") ] }
    ~on_provider:true (fun _ -> ());
  query_case "ws.query_random_failover_429"
    { base_service with configured = Some Ws.Random;
                        random_queue = [ 0.0; 0.0 ];
                        now_queue = [ 100000; 100000; 100000; 100000 ];
                        execute_queue =
                          [ Error (Ws.execute_error ~status:429
                                     ~retry_after:"10" "slow");
                            Ok (one_result "https://b") ] }
    ~on_provider:true (fun _ -> ());
  query_case "ws.query_random_failover_quota"
    { base_service with configured = Some Ws.Random;
                        random_queue = [ 0.0; 0.0 ];
                        execute_queue =
                          [ Error (Ws.execute_error ~status:402 "quota");
                            Ok (one_result "https://b") ] }
    (fun _ -> ());
  query_case "ws.query_random_mcp_cooldown"
    { base_service with configured = Some Ws.Random;
                        random_queue = [ 0.0; 0.0 ];
                        execute_queue =
                          [ Error (Ws.execute_error ~mcp_message:"tool err"
                                     "tool err");
                            Ok (one_result "https://b") ] }
    (fun _ -> ());
  query_case "ws.query_random_hard_error"
    { base_service with configured = Some Ws.Random;
                        random_queue = [ 0.0 ];
                        execute_queue =
                          [ Error (Ws.execute_error ~status:500 "boom") ] }
    (fun _ -> ());
  query_case "ws.query_random_precooled"
    { base_service with configured = Some Ws.Random;
                        random_queue = [ 0.0 ];
                        now_queue = [ 100000 ];
                        execute_queue = [ Ok (one_result "https://b") ] }
    (fun service ->
      Hashtbl.replace service.preferred None (ref (Some "exa"));
      Hashtbl.replace service.cooldowns "exa"
        (200000, Tool_web.Websearch.Request { provider_id = "exa"; status = Some 429;
                              mcp_message = None }));
  query_case "ws.query_random_all_cooled"
    { base_service with configured = Some Ws.Random;
                        random_queue = [ 0.0 ];
                        now_queue = [ 100000 ] }
    (fun service ->
      List.iter
        (fun (p : Ws.provider) ->
          Hashtbl.replace service.cooldowns p.id
            (200000, Tool_web.Websearch.Request { provider_id = p.id; status = Some 402;
                                  mcp_message = None }))
        Ws.providers);
  query_case "ws.query_session_affinity"
    { base_service with configured = Some Ws.Random;
                        random_queue = [ 0.0 ];
                        execute_queue = [ Ok (one_result "https://a") ] }
    ~session_id:"sess-1"
    (fun service ->
      Hashtbl.replace service.preferred (Some "sess-1")
        (ref (Some "parallel")));
  query_case "ws.query_random_negative"
    { base_service with configured = Some Ws.Random;
                        random_queue = [ -1.0 ] }
    (fun _ -> ())
