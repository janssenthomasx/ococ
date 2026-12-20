(* Oracle driver for lib/tui_plugin_js.ml differential.
   Compiles the real lib/json.ml, lib/plugin_ocaml.ml and
   lib/tui_plugin_js.ml; drives resolve_entry / host_read_line /
   load / request / dispatch / render_slots / deactivate /
   answer_pending_dialog against scripted fake plugins
   (tests/fake_plugin.sh) and real temp dirs. Print format is
   mirrored byte-for-byte by the SLA harness. *)

module T = Tui_plugin_js

let work_root = Sys.argv.(1)
let fake_plugin = Sys.argv.(2)

let norm s =
  let n = String.length work_root in
  let rec go i acc =
    if i >= String.length s then acc
    else if i + n <= String.length s && String.sub s i n = work_root then
      go (i + n) (acc ^ "W")
    else go (i + 1) (acc ^ String.make 1 s.[i])
  in
  go 0 ""

let dump_str s =
  let needs =
    String.exists (fun c -> Char.code c < 0x20 || Char.code c >= 0x7f || c = '"' || c = '\\') s
  in
  if not needs then s
  else
    let buf = Buffer.create 32 in
    Buffer.add_char buf '"';
    String.iter
      (fun c ->
        match c with
        | '"' -> Buffer.add_string buf "\\\""
        | '\\' -> Buffer.add_string buf "\\\\"
        | '\n' -> Buffer.add_string buf "\\n"
        | '\r' -> Buffer.add_string buf "\\r"
        | '\t' -> Buffer.add_string buf "\\t"
        | c when Char.code c < 0x20 || Char.code c >= 0x7f ->
            Buffer.add_string buf (Printf.sprintf "\\%03d" (Char.code c))
        | c -> Buffer.add_char buf c)
      s;
    Buffer.add_char buf '"';
    Buffer.contents buf

let os = function None -> "~" | Some s -> dump_str s
let oi = function None -> "~" | Some n -> string_of_int n
let b x = if x then "1" else "0"

let dump_command (c : T.command) =
  Printf.printf
    "cmd key=%s id=%s title=%s desc=%s group=%s slash=%s aliases=[%s] sargs=%s bind=%s binddis=%s pal=%s sugg=%s en=%s lmode=%s lprio=%d len=%s ltgt=%s ltgtact=%s\n"
    (dump_str c.key) (os c.id) (os c.title) (os c.description) (os c.group)
    (os c.slash_name)
    (String.concat "," (List.map dump_str c.slash_aliases))
    (b c.slash_arguments) (os c.bind) (b c.bind_disabled) (b c.palette)
    (b c.suggested) (b c.enabled) (dump_str c.layer_mode) c.layer_priority
    (b c.layer_enabled) (os c.layer_target) (b c.layer_target_active)

let dump_binding (x : T.layer_binding) =
  Printf.printf "bind id=%s mode=%s prio=%d en=%s tact=%s\n"
    (dump_str x.binding_id) (dump_str x.binding_mode) x.binding_priority
    (b x.binding_enabled) (b x.binding_target_active)

let dump_toast (t : T.toast) =
  Printf.printf "toast title=%s msg=%s variant=%s\n" (os t.title)
    (dump_str t.message) (os t.variant)

let dump_dialog (d : T.dialog_request) =
  let opts =
    String.concat ";"
      (List.map
         (fun (o : T.dialog_option) ->
           Printf.sprintf "%s|%s|%s|%s|%s" (dump_str o.option_title)
             (os o.option_description) (os o.option_footer)
             (os o.option_category) (b o.option_disabled))
         d.options)
  in
  let acts =
    String.concat ";"
      (List.map
         (fun (a : T.dialog_action) ->
           Printf.sprintf "%s|%s|%s|%s" (os a.action_bind)
             (dump_str a.action_title) (os a.action_side)
             (dump_str a.action_selection))
         d.actions)
  in
  Printf.printf
    "dialog kind=%s title=%s msg=%s desc=%s ph=%s val=%s cl=%s xl=%s opts=[%s] cur=%s acts=[%s] size=%s cent=%s search=%s action=%s\n"
    (dump_str d.kind) (dump_str d.title) (os d.message) (os d.description)
    (os d.placeholder) (os d.value) (os d.confirm_label) (os d.cancel_label)
    opts (oi d.current_index) acts (dump_str d.size) (b d.centered)
    (b (d.search_fn <> None)) (b (d.action_fn <> None))

let dump_event = function
  | T.Panel_focus -> "focus"
  | T.Panel_close -> "close"
  | T.Panel_toggle p -> "toggle:" ^ dump_str p

let dump_loaded (l : T.loaded) =
  Printf.printf "loaded id=%s entry=%s alive=%s\n" (norm (dump_str l.plugin_id))
    (norm l.entry) (b l.alive);
  List.iter dump_command l.commands;
  List.iter dump_binding l.bindings;
  List.iter (fun m -> Printf.printf "mode %s\n" (dump_str m)) l.modes;
  List.iter dump_toast l.toasts;
  List.iter (fun s -> Printf.printf "slot %s\n" (dump_str s)) l.slots;
  List.iter
    (fun (p, path, text) ->
      Printf.printf "slottext %s|%s|%s\n" (dump_str p) (dump_str path)
        (dump_str text))
    l.slot_texts;
  List.iter (fun p -> Printf.printf "page %s\n" (dump_str p)) l.pages;
  List.iter
    (fun (seq, d) ->
      Printf.printf "pending seq=%d\n" seq;
      dump_dialog d)
    l.pending_dialogs;
  Printf.printf "dsize=%s dcent=%s panel=%s events=[%s]\n"
    (dump_str l.dialog_size) (b l.dialog_centered)
    (match l.panel_state with
     | None -> "~"
     | Some (n, p) -> dump_str n ^ "," ^ dump_str p)
    (String.concat "," (List.map dump_event l.panel_events))

let scenario name = Printf.printf "== %s\n%!" name

let mkdir_p path =
  let parts = String.split_on_char '/' path in
  let rec go acc = function
    | [] -> ()
    | p :: rest ->
        let next =
          if acc = "" then p
          else if acc = "/" then "/" ^ p
          else acc ^ "/" ^ p
        in
        (if next <> "" && next <> "/" && not (Sys.file_exists next) then
           Unix.mkdir next 0o755);
        go next rest
  in
  go (if String.length path > 0 && path.[0] = '/' then "/" else "") parts

let write_file path content =
  let oc = open_out path in
  output_string oc content;
  close_out oc

let chmod path perm = Unix.chmod path perm

let copy_file src dst =
  let ic = open_in_bin src in
  let oc = open_out_bin dst in
  (try
     while true do
       output_char oc (input_char ic)
     done
   with End_of_file -> ());
  close_in ic;
  close_out oc

(* make a plugin dir: dir/tui = fake plugin, script+log beside it *)
let make_plugin name script =
  let dir = Filename.concat work_root name in
  mkdir_p dir;
  let tui = Filename.concat dir "tui" in
  copy_file fake_plugin tui;
  chmod tui 0o755;
  let script_path = Filename.concat dir "script.txt" in
  write_file script_path script;
  let log_path = Filename.concat dir "log.txt" in
  write_file log_path "";
  Unix.putenv "TPJ_SCRIPT" script_path;
  Unix.putenv "TPJ_LOG" log_path;
  (dir, log_path)

let print_log log_path =
  let ic = open_in log_path in
  (try
     while true do
       Printf.printf "log %s\n" (norm (input_line ic))
     done
   with End_of_file -> ());
  close_in ic

let result_str = function
  | Ok _ -> "ok"
  | Error m -> "err:" ^ norm m

let load_case name ?version entry =
  scenario name;
  match
    (try
       match version with
       | Some v -> `R (T.load ~version:v entry)
       | None -> `R (T.load entry)
     with Sys_error m -> `Raised m)
  with
  | `Raised m -> Printf.printf "raised %s\n" (norm m)
  | `R (Error m) -> Printf.printf "err %s\n" (norm m)
  | `R (Ok l) ->
      dump_loaded l;
      T.deactivate l;
      Printf.printf "after-deactivate alive=%s\n" (b l.alive)

(* ---------- S1: resolve_entry ---------- *)

let resolve_case name entry =
  scenario name;
  match (try `R (T.resolve_entry entry) with Sys_error m -> `Raised m) with
  | `Raised m -> Printf.printf "raised %s\n" (norm m)
  | `R None -> print_endline "none"
  | `R (Some p) -> Printf.printf "some %s\n" (norm p)

let dir_of name =
  let d = Filename.concat work_root name in
  mkdir_p d;
  d

let s1 () =
  let d = dir_of "r_tui" in
  write_file (Filename.concat d "tui") "#!/bin/sh\n";
  chmod (Filename.concat d "tui") 0o755;
  resolve_case "resolve_tui" d;
  let d = dir_of "r_tui_nonexec" in
  write_file (Filename.concat d "tui") "#!/bin/sh\n";
  chmod (Filename.concat d "tui") 0o644;
  resolve_case "resolve_tui_nonexec" d;
  let d = dir_of "r_tui_dir" in
  mkdir_p (Filename.concat d "tui");
  resolve_case "resolve_tui_isdir" d;
  let d = dir_of "r_pkg_str" in
  write_file (Filename.concat d "package.json")
    "{\"exports\":{\"./tui\":\"./entry.js\"}}";
  resolve_case "resolve_pkg_str" d;
  let d = dir_of "r_pkg_cond" in
  write_file (Filename.concat d "package.json")
    "{\"exports\":{\"./tui\":{\"node\":\"n.js\",\"default\":\"d.js\",\"import\":\"i.js\"}}}";
  resolve_case "resolve_pkg_cond" d;
  let d = dir_of "r_pkg_cond2" in
  write_file (Filename.concat d "package.json")
    "{\"exports\":{\"./tui\":{\"bun\":\"b.js\",\"node\":\"n.js\"}}}";
  resolve_case "resolve_pkg_cond2" d;
  let d = dir_of "r_pkg_cond3" in
  write_file (Filename.concat d "package.json")
    "{\"exports\":{\"./tui\":{\"default\":5,\"node\":\"n.js\"}}}";
  resolve_case "resolve_pkg_cond3" d;
  let d = dir_of "r_pkg_num" in
  write_file (Filename.concat d "package.json")
    "{\"exports\":{\"./tui\":42},\"main\":\"m.js\"}";
  resolve_case "resolve_pkg_num" d;
  let d = dir_of "r_pkg_main" in
  write_file (Filename.concat d "package.json") "{\"main\":\"lib/main.js\"}";
  resolve_case "resolve_pkg_main" d;
  let d = dir_of "r_pkg_bad" in
  write_file (Filename.concat d "package.json") "{oops";
  write_file (Filename.concat d "index.js") "";
  resolve_case "resolve_pkg_bad" d;
  let d = dir_of "r_pkg_arr" in
  write_file (Filename.concat d "package.json") "[1,2]";
  write_file (Filename.concat d "tui.ts") "";
  resolve_case "resolve_pkg_arr" d;
  let d = dir_of "r_index_order" in
  write_file (Filename.concat d "index.mjs") "";
  write_file (Filename.concat d "tui.js") "";
  write_file (Filename.concat d "index.js") "";
  resolve_case "resolve_index_order" d;
  let d = dir_of "r_tuijs" in
  write_file (Filename.concat d "tui.js") "";
  resolve_case "resolve_tuijs" d;
  let d = dir_of "r_empty" in
  resolve_case "resolve_empty" d;
  let d = dir_of "r_pkg_dot" in
  write_file (Filename.concat d "package.json")
    "{\"exports\":{\".\":\"x.js\"}}";
  write_file (Filename.concat d "index.ts") "";
  resolve_case "resolve_pkg_dot" d;
  let d = dir_of "r_pkg_empty_str" in
  write_file (Filename.concat d "package.json")
    "{\"exports\":{\"./tui\":\"\"}}";
  resolve_case "resolve_pkg_empty_str" d;
  let d = dir_of "r_pkg_main_empty" in
  write_file (Filename.concat d "package.json") "{\"main\":\"\"}";
  resolve_case "resolve_pkg_main_empty" d;
  let d = dir_of "r_pkg_exports_str" in
  write_file (Filename.concat d "package.json") "{\"exports\":\"x.js\"}";
  write_file (Filename.concat d "tui.js") "";
  resolve_case "resolve_pkg_exports_str" d;
  let f = Filename.concat work_root "plain_file.txt" in
  write_file f "hi";
  resolve_case "resolve_file" f;
  resolve_case "resolve_missing" (Filename.concat work_root "nope_xyz");
  let link = Filename.concat work_root "dangling_link" in
  Unix.symlink "no_such_target_xyz" link;
  resolve_case "resolve_dangling" link;
  let link2 = Filename.concat work_root "dir_link" in
  Unix.symlink (Filename.concat work_root "r_tui") link2;
  resolve_case "resolve_dir_link" link2;
  let link3 = Filename.concat work_root "file_link" in
  Unix.symlink f link3;
  resolve_case "resolve_file_link" link3

(* ---------- S2: host_read_line ---------- *)

let s2 () =
  let run_case name ~pending ~inbuf ~writes ~timeout =
    scenario name;
    let r, w = Unix.pipe () in
    let ic = Unix.in_channel_of_descr r in
    let inbuf_r = ref inbuf in
    let pending_r = ref pending in
    let writer =
      Thread.create
        (fun () ->
          List.iter
            (fun (delay, chunk) ->
              if delay > 0. then Thread.delay delay;
              if chunk = "<close>" then Unix.close w
              else ignore (Unix.write w (Bytes.of_string chunk) 0 (String.length chunk)))
            writes)
        ()
    in
    let step tag =
      let res = T.host_read_line ~timeout_s:timeout ic inbuf_r pending_r in
      Printf.printf "%s -> %s inbuf=%s pending=[%s]\n" tag
        (match res with None -> "~" | Some s -> dump_str s)
        (dump_str !inbuf_r)
        (String.concat "," (List.map dump_str !pending_r))
    in
    step "call1";
    step "call2";
    step "call3";
    Thread.join writer;
    (try Unix.close w with Unix.Unix_error _ -> ());
    (try Unix.close r with Unix.Unix_error _ -> ())
  in
  run_case "hrl_pending" ~pending:[ "p1"; "p2" ] ~inbuf:"x\n" ~writes:[]
    ~timeout:0.2;
  run_case "hrl_inbuf" ~pending:[] ~inbuf:"abc\ndef" ~writes:[ (0.05, "\n") ]
    ~timeout:0.5;
  run_case "hrl_split" ~pending:[] ~inbuf:""
    ~writes:[ (0., "ab"); (0.05, "c\nzz"); (0.3, "\n") ] ~timeout:0.15;
  run_case "hrl_eof" ~pending:[] ~inbuf:"" ~writes:[ (0., "<close>") ]
    ~timeout:0.5;
  run_case "hrl_timeout0" ~pending:[] ~inbuf:"ab" ~writes:[] ~timeout:0.0;
  run_case "hrl_timeout0_line" ~pending:[] ~inbuf:"ab\n" ~writes:[]
    ~timeout:0.0;
  run_case "hrl_crlf" ~pending:[] ~inbuf:"" ~writes:[ (0., "a\r\nb\n") ]
    ~timeout:0.5;
  run_case "hrl_empty_line" ~pending:[] ~inbuf:"" ~writes:[ (0., "\n\n") ]
    ~timeout:0.5;
  run_case "hrl_partial_eof" ~pending:[] ~inbuf:""
    ~writes:[ (0., "partial"); (0.05, "<close>") ] ~timeout:0.5

(* ---------- S3: load ---------- *)

let s3 () =
  load_case "load_missing" (Filename.concat work_root "nope_xyz");
  let d = dir_of "l_empty" in
  load_case "load_empty" d;
  let d = dir_of "l_js" in
  write_file (Filename.concat d "index.js") "";
  load_case "load_js" d;
  let f = Filename.concat work_root "plug.ml" in
  write_file f "let () = ()\n";
  load_case "load_ml" f;
  let f = Filename.concat work_root "plug.txt" in
  write_file f "hi";
  chmod f 0o644;
  load_case "load_other" f;
  let f = Filename.concat work_root "plug.TS" in
  write_file f "hi";
  load_case "load_ts_upper" f;
  let f = Filename.concat work_root "plug.ML" in
  write_file f "hi";
  chmod f 0o644;
  load_case "load_ml_upper_nonexec" f;
  let dir, log = make_plugin "l_exit" "exit 3\n" in
  load_case "load_exit" dir;
  print_log log;
  let dir, log = make_plugin "l_garbage" "out hello\nexit 0\n" in
  load_case "load_garbage" dir;
  print_log log;
  let dir, log = make_plugin "l_array" "out [1,2]\nexit 0\n" in
  load_case "load_array" dir;
  print_log log;
  let dir, log =
    make_plugin "l_errmsg" "out {\"type\":\"error\",\"message\":\"boom\"}\nexit 0\n"
  in
  load_case "load_errmsg" dir;
  print_log log;
  let dir, log = make_plugin "l_weird" "out {\"type\":\"weird\"}\nexit 0\n" in
  load_case "load_weird" dir;
  print_log log;
  let dir, log =
    make_plugin "l_errnum" "out {\"type\":\"error\",\"message\":5}\nexit 0\n"
  in
  load_case "load_errnum" dir;
  print_log log;
  let dir, log = make_plugin "l_ready_min" "out {\"type\":\"ready\"}\n" in
  load_case "load_ready_min" dir;
  print_log log;
  let dir, log =
    make_plugin "l_ready_id_empty" "out {\"type\":\"ready\",\"id\":\"\"}\n"
  in
  load_case "load_ready_id_empty" dir;
  print_log log;
  let dir, log =
    make_plugin "l_ready_types"
      "out {\"type\":\"ready\",\"id\":\"p1\",\"commands\":{\"x\":1},\"bindings\":\"no\",\"modes\":\"x\",\"toasts\":7,\"slots\":null,\"slotTexts\":{},\"pages\":[1,\"a\",null,\"b\"]}\n"
  in
  load_case "load_ready_types" dir;
  print_log log;
  let ready_full =
    "out {\"type\":\"ready\",\"id\":\"full\",\"commands\":["
    ^ "{\"key\":\"k1\",\"id\":\"i1\",\"title\":\"T1\",\"description\":\"D1\",\"group\":\"g\",\"slash\":\"s1\",\"aliases\":[\"a1\",2,\"a2\"],\"arguments\":true,\"bind\":\"ctrl+k\",\"bindDisabled\":true,\"palette\":true,\"suggested\":true,\"enabled\":false,\"mode\":\"insert\",\"priority\":\"0x10\",\"layerEnabled\":false,\"target\":\"editor\",\"targetActive\":false},"
    ^ "{\"id\":\"only-id\"},"
    ^ "{\"key\":5,\"id\":\"fb\",\"priority\":\"3.5\",\"aliases\":\"no\",\"arguments\":\"yes\"},"
    ^ "\"notobject\","
    ^ "{\"key\":\"k2\",\"priority\":\"4611686018427387904\",\"enabled\":\"x\",\"mode\":7},"
    ^ "{\"key\":\"k3\",\"priority\":\"-4611686018427387904\"},"
    ^ "{\"key\":\"k4\",\"priority\":42}"
    ^ "],\"bindings\":["
    ^ "{\"id\":\"b1\",\"mode\":\"visual\",\"priority\":\"1_0\",\"enabled\":false,\"targetActive\":false},"
    ^ "{\"mode\":\"x\"},"
    ^ "{\"id\":9},"
    ^ "{\"id\":\"b2\",\"priority\":\" 5\"}"
    ^ "],\"modes\":[\"base\",3,\"insert\"],\"toasts\":["
    ^ "{\"title\":\"T\",\"message\":\"M\",\"variant\":\"v\"},"
    ^ "{\"message\":\"only\"},"
    ^ "{\"title\":\"no-msg\"},"
    ^ "{\"message\":5},"
    ^ "{\"title\":9,\"message\":\"m2\"}"
    ^ "],\"slots\":[\"a:b\",5,\"c:d\"],\"slotTexts\":["
    ^ "{\"placement\":\"p1\",\"path\":\"x\",\"text\":\"hello\"},"
    ^ "{\"placement\":\"p2\",\"path\":\"y\",\"text\":\"\"},"
    ^ "{\"placement\":\"p3\",\"text\":\"t\"},"
    ^ "{\"placement\":\"p4\",\"path\":\"z\",\"text\":\"tab\\there\"}"
    ^ "],\"pages\":[\"home\",\"settings\"],\"id\":\"dup-last\",}\n"
  in
  let dir, log = make_plugin "l_ready_full" ready_full in
  load_case "load_ready_full" dir;
  print_log log;
  let setup_script =
    "out {\"type\":\"dialog\",\"seq\":7,\"kind\":\"show\",\"title\":\"S7\"}\n"
    ^ "out {\"type\":\"dialog\",\"seq\":8,\"kind\":\"confirm\",\"title\":\"C8\"}\n"
    ^ "in r8\n"
    ^ "out {\"type\":\"dialog_set\",\"size\":\"large\",\"centered\":true}\n"
    ^ "out {\"type\":\"dialog\",\"seq\":9,\"kind\":\"show\",\"title\":\"S9\"}\n"
    ^ "out {\"type\":\"panel_open\",\"name\":\"ignored\"}\n"
    ^ "out {\"type\":\"dialog_clear\"}\n"
    ^ "in r9\n"
    ^ "out {\"type\":\"dialog_clear\"}\n"
    ^ "in r7\n"
    ^ "out {\"type\":\"dialog_clear\"}\n"
    ^ "out {\"type\":\"ready\",\"id\":\"setup\"}\n"
  in
  let dir, log = make_plugin "l_setup" setup_script in
  load_case "load_setup" dir;
  print_log log;
  let pending_script =
    "out {\"type\":\"dialog\",\"seq\":3,\"kind\":\"show\",\"title\":\"P3\",\"message\":\"m\",\"options\":[{\"title\":\"o1\",\"description\":\"d1\",\"footer\":\"f1\",\"category\":\"c1\",\"disabled\":true},{\"title\":\"o2\"},\"junk\"],\"currentIndex\":\"4\",\"actions\":[{\"bind\":\"a\",\"title\":\"Act\",\"side\":\"left\",\"selection\":\"none\"},{\"title\":\"B2\"}]}\n"
    ^ "out {\"type\":\"dialog\",\"seq\":4,\"kind\":\"show\"}\n"
    ^ "out {\"type\":\"ready\"}\n"
    ^ "in ans3\n"
    ^ "in cleanup\n"
    ^ "out {\"type\":\"result\"}\n"
  in
  let dir, log = make_plugin "l_pending" pending_script in
  scenario "load_pending";
  (match T.load dir with
   | Error m -> Printf.printf "err %s\n" (norm m)
   | Ok l ->
       dump_loaded l;
       T.answer_pending_dialog l 3 (Json.String "yes");
       Printf.printf "after-answer pending=%d\n" (List.length l.pending_dialogs);
       T.answer_pending_dialog l 99 Json.Null;
       T.deactivate l;
       T.answer_pending_dialog l 4 Json.Null;
       Printf.printf "after-deactivate-answer pending=%d alive=%s\n"
         (List.length l.pending_dialogs) (b l.alive));
  print_log log;
  let seq_script =
    "out {\"type\":\"dialog\",\"seq\":\"5\",\"kind\":\"alert\"}\n"
    ^ "in s1\n"
    ^ "out {\"type\":\"dialog\",\"seq\":3.9,\"kind\":\"alert\"}\n"
    ^ "in s2\n"
    ^ "out {\"type\":\"dialog\",\"seq\":-2,\"kind\":\"alert\"}\n"
    ^ "in s3\n"
    ^ "out {\"type\":\"dialog\",\"kind\":\"alert\"}\n"
    ^ "in s4\n"
    ^ "out {\"type\":\"dialog\",\"seq\":\"007\",\"kind\":\"alert\"}\n"
    ^ "in s5\n"
    ^ "out {\"type\":\"ready\"}\n"
  in
  let dir, log = make_plugin "l_seqs" seq_script in
  load_case "load_seqs" dir;
  print_log log;
  let prio_cmds =
    String.concat ","
      (List.map
         (fun raw ->
           Printf.sprintf "{\"key\":\"p_%s\",\"priority\":%s}" raw raw)
         [
           "0"; "-0"; "7"; "-42"; "3.5"; "1e3"; "1E+3"; "0.5"; "10e-2";
           "4611686018427387903"; "4611686018427387904";
           "-4611686018427387904"; "-4611686018427387905";
         ])
  in
  let dir, log =
    make_plugin "l_prios"
      ("out {\"type\":\"ready\",\"commands\":[" ^ prio_cmds ^ "]}\n")
  in
  load_case "load_prios" dir;
  print_log log;
  let dir, log =
    make_plugin "l_seqnum"
      ("out {\"type\":\"dialog\",\"seq\":1e3,\"kind\":\"alert\"}\n"
       ^ "in s1\n"
       ^ "out {\"type\":\"dialog\",\"seq\":-0,\"kind\":\"show\",\"currentIndex\":2.5}\n"
       ^ "out {\"type\":\"dialog\",\"seq\":4611686018427387904,\"kind\":\"show\",\"currentIndex\":4611686018427387904}\n"
       ^ "out {\"type\":\"ready\"}\n")
  in
  load_case "load_seqnum" dir;
  print_log log;
  let dir, log =
    make_plugin "l_brokenpipe"
      "closein\nout {\"type\":\"dialog\",\"seq\":1,\"kind\":\"confirm\"}\nsleep 0.5\nexit 0\n"
  in
  load_case "load_brokenpipe" dir;
  print_log log;
  let dir, log =
    make_plugin "l_version" "argvlog\nout {\"type\":\"ready\"}\n"
  in
  load_case "load_version_custom" ~version:"9.9" dir;
  print_log log;
  let dir, log =
    make_plugin "l_version_def" "argvlog\nout {\"type\":\"ready\"}\n"
  in
  load_case "load_version_default" dir;
  print_log log;
  (* exec .ML file entry classifies Ocaml_executable *)
  let f = Filename.concat work_root "plug_exec.ML" in
  copy_file fake_plugin f;
  chmod f 0o755;
  let dir2 = dir_of "l_ml_exec_env" in
  let script_path = Filename.concat dir2 "script.txt" in
  write_file script_path "out {\"type\":\"ready\",\"id\":\"mlexec\"}\n";
  let log_path = Filename.concat dir2 "log.txt" in
  write_file log_path "";
  Unix.putenv "TPJ_SCRIPT" script_path;
  Unix.putenv "TPJ_LOG" log_path;
  load_case "load_ml_exec" f;
  print_log log_path

(* ---------- S4: request / dispatch / render_slots ---------- *)

type step = Poll | Search of string | Action of int * int option

let make_handler answer steps (d : T.dialog_request) =
  Printf.printf "H %s\n%!" (dump_str d.title);
  dump_dialog d;
  List.iter
    (fun st ->
      match st with
      | Poll ->
          Thread.delay 0.3;
          let r =
            match d.clear_poll () with
            | `None -> "none"
            | `Clear -> "clear"
            | `Set (size, centered) ->
                Printf.sprintf "set:%s:%s" (dump_str size) (b centered)
          in
          Printf.printf "poll %s\n%!" r
      | Search q -> (
          match d.search_fn with
          | None -> Printf.printf "search %s none-fn\n%!" (dump_str q)
          | Some f -> (
              match f q with
              | None -> Printf.printf "search %s ~\n%!" (dump_str q)
              | Some idx ->
                  Printf.printf "search %s [%s]\n%!" (dump_str q)
                    (String.concat "," (List.map string_of_int idx))))
      | Action (i, sel) -> (
          match d.action_fn with
          | None ->
              Printf.printf "action %d %s none-fn\n%!" i (oi sel)
          | Some f ->
              f i sel;
              Printf.printf "action %d %s done\n%!" i (oi sel)))
    steps;
  answer

let with_loaded name script f =
  let dir, log = make_plugin name script in
  scenario name;
  (match T.load dir with
   | Error m -> Printf.printf "load err %s\n" (norm m)
   | Ok l -> f l);
  print_log log

let dispatch_case name script ~id ~input ~handler =
  with_loaded name script (fun l ->
      let res =
        match handler with
        | Some (answer, steps) ->
            T.dispatch ~on_dialog:(make_handler answer steps) l ~id ?input ()
        | None -> T.dispatch l ~id ?input ()
      in
      (match res with
       | Ok toasts ->
           Printf.printf "dispatch ok toasts=%d\n" (List.length toasts);
           List.iter dump_toast toasts
       | Error m -> Printf.printf "dispatch err %s\n" (norm m));
      dump_loaded l;
      T.deactivate l)

let s4 () =
  dispatch_case "d_ok"
    ("out {\"type\":\"ready\",\"id\":\"d1\"}\n"
     ^ "in disp\n"
     ^ "out {\"type\":\"result\",\"toasts\":[{\"message\":\"hi\",\"title\":\"T\"}]}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"cmd1" ~input:(Some "in") ~handler:None;
  dispatch_case "d_noinput"
    ("out {\"type\":\"ready\"}\n" ^ "in disp\n"
     ^ "out {\"type\":\"result\"}\n" ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"cmd2" ~input:None ~handler:None;
  dispatch_case "d_error_updates"
    ("out {\"type\":\"ready\",\"slotTexts\":[{\"placement\":\"p\",\"path\":\"x\",\"text\":\"old\"}]}\n"
     ^ "in disp\n"
     ^ "out {\"type\":\"result\",\"error\":\"nope\",\"slotTexts\":[{\"placement\":\"p\",\"path\":\"x\",\"text\":\"new\"}],\"commands\":[{\"key\":\"nk\"}],\"modes\":[\"m1\"]}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"cmd3" ~input:None ~handler:None;
  (* second dispatch after protocol error proves alive *)
  with_loaded "d_protocol_alive"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n" ^ "out [1]\n" ^ "in d2\n"
     ^ "out {\"type\":\"result\"}\n" ^ "in cleanup\nout {\"type\":\"result\"}\n")
    (fun l ->
      (match T.dispatch l ~id:"a" () with
       | Ok _ -> print_endline "first ok"
       | Error m -> Printf.printf "first err %s alive=%s\n" (norm m) (b l.alive));
      (match T.dispatch l ~id:"b" () with
       | Ok _ -> print_endline "second ok"
       | Error m -> Printf.printf "second err %s\n" (norm m));
      T.deactivate l);
  with_loaded "d_exit_midread"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n" ^ "exit 0\n")
    (fun l ->
      (match T.dispatch l ~id:"a" () with
       | Ok _ -> print_endline "first ok"
       | Error m -> Printf.printf "first err %s alive=%s\n" (norm m) (b l.alive));
      (match T.dispatch l ~id:"b" () with
       | Ok _ -> print_endline "second ok"
       | Error m -> Printf.printf "second err %s\n" (norm m));
      T.deactivate l;
      Printf.printf "deactivate done alive=%s\n" (b l.alive));
  with_loaded "d_exit_before_write"
    ("out {\"type\":\"ready\"}\n" ^ "exit 0\n")
    (fun l ->
      Thread.delay 0.3;
      (match T.dispatch l ~id:"a" () with
       | Ok _ -> print_endline "first ok"
       | Error m -> Printf.printf "first err %s alive=%s\n" (norm m) (b l.alive));
      (match T.dispatch l ~id:"b" () with
       | Ok _ -> print_endline "second ok"
       | Error m -> Printf.printf "second err %s alive=%s\n" (norm m) (b l.alive)));
  with_loaded "d_panels"
    ("out {\"type\":\"ready\",\"slotTexts\":[{\"placement\":\"p\",\"path\":\"x\",\"text\":\"v1\"}]}\n"
     ^ "in d1\n"
     ^ "out {\"type\":\"panel_open\",\"name\":\"p1\",\"presentation\":\"side\"}\n"
     ^ "out {\"type\":\"panel_focus\"}\n"
     ^ "out {\"type\":\"panel_toggle\",\"presentation\":\"full\"}\n"
     ^ "out {\"type\":\"panel_close\"}\n"
     ^ "out {\"type\":\"panel_toggle\",\"presentation\":\"x\"}\n"
     ^ "out {\"type\":\"panel_open\"}\n"
     ^ "out {\"type\":\"result\"}\n"
     ^ "in render1\n"
     ^ "out {\"type\":\"result\",\"slotTexts\":[{\"placement\":\"p\",\"path\":\"x\",\"text\":\"v2\"}]}\n"
     ^ "in render2\n"
     ^ "out {\"type\":\"result\"}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    (fun l ->
      (match T.dispatch l ~id:"a" () with
       | Ok _ -> print_endline "dispatch ok"
       | Error m -> Printf.printf "dispatch err %s\n" (norm m));
      dump_loaded l;
      let texts, events =
        T.render_slots l
          {
            T.session_id = "s1";
            name = "p1";
            width = 120;
            presentation = "side";
            focused = true;
          }
      in
      Printf.printf "render1 texts=%d events=[%s]\n" (List.length texts)
        (String.concat "," (List.map dump_event events));
      List.iter
        (fun (p, path, text) ->
          Printf.printf "slottext %s|%s|%s\n" (dump_str p) (dump_str path)
            (dump_str text))
        texts;
      let texts2, events2 = T.render_slots l T.default_slot_input in
      Printf.printf "render2 texts=%d events=[%s]\n" (List.length texts2)
        (String.concat "," (List.map dump_event events2));
      T.deactivate l);
  with_loaded "d_render_error"
    ("out {\"type\":\"ready\",\"slotTexts\":[{\"placement\":\"p\",\"path\":\"x\",\"text\":\"keep\"}]}\n"
     ^ "in render1\n"
     ^ "out {\"type\":\"panel_focus\"}\n"
     ^ "exit 0\n")
    (fun l ->
      let texts, events = T.render_slots l T.default_slot_input in
      Printf.printf "render texts=%d events=[%s] alive=%s\n"
        (List.length texts)
        (String.concat "," (List.map dump_event events))
        (b l.alive);
      dump_loaded l);
  dispatch_case "d_dialog_basic"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":5,\"kind\":\"confirm\",\"title\":\"Sure?\",\"confirmLabel\":\"Yes\"}\n"
     ^ "in ans\n" ^ "out {\"type\":\"result\"}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"c" ~input:None ~handler:(Some (Json.Bool true, []));
  dispatch_case "d_dialog_nohandler"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":5,\"kind\":\"alert\",\"title\":\"Hi\"}\n"
     ^ "in ans\n" ^ "out {\"type\":\"result\"}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"c" ~input:None ~handler:None;
  dispatch_case "d_dialog_search"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":6,\"kind\":\"select\",\"title\":\"Pick\",\"hasSearch\":true,\"options\":[{\"title\":\"a\"},{\"title\":\"b\"},{\"title\":\"c\"}]}\n"
     ^ "in search1\n"
     ^ "out {\"type\":\"dialog_search_result\",\"indices\":[2,\"x\",0,-1]}\n"
     ^ "in search2\n"
     ^ "out {\"type\":\"dialog_search_result\"}\n"
     ^ "in ans\n" ^ "out {\"type\":\"result\"}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"c" ~input:None
    ~handler:(Some (Json.String "done", [ Search "ab"; Search "zz" ]));
  dispatch_case "d_dialog_search_eof"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":6,\"kind\":\"select\",\"title\":\"Pick\",\"hasSearch\":true}\n"
     ^ "in search1\n" ^ "exit 0\n")
    ~id:"c" ~input:None
    ~handler:(Some (Json.String "done", [ Search "ab" ]));
  dispatch_case "d_dialog_actions"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":7,\"kind\":\"select\",\"title\":\"Pick\",\"actions\":[{\"title\":\"A\"},{\"title\":\"B\",\"selection\":\"none\"}]}\n"
     ^ "in act1\n" ^ "out {\"type\":\"dialog_action_result\"}\n" ^ "in act2\n"
     ^ "out {\"type\":\"dialog_action_result\"}\n" ^ "in ans\n"
     ^ "out {\"type\":\"result\"}\n" ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"c" ~input:None
    ~handler:(Some (Json.Null, [ Action (0, Some 2); Action (1, None) ]));
  dispatch_case "d_dialog_poll_clear"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":8,\"kind\":\"confirm\",\"title\":\"PC\"}\n"
     ^ "sleep 0.05\n" ^ "out {\"type\":\"dialog_clear\"}\n" ^ "in ans\n"
     ^ "out {\"type\":\"result\"}\n" ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"c" ~input:None
    ~handler:(Some (Json.Null, [ Poll; Poll ]));
  dispatch_case "d_dialog_poll_set"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":8,\"kind\":\"confirm\",\"title\":\"PS\"}\n"
     ^ "sleep 0.05\n"
     ^ "out {\"type\":\"dialog_set\",\"size\":\"small\",\"centered\":true}\n"
     ^ "in ans1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":9,\"kind\":\"alert\",\"title\":\"Second\"}\n"
     ^ "in ans2\n" ^ "out {\"type\":\"result\"}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"c" ~input:None ~handler:(Some (Json.Null, [ Poll ]));
  dispatch_case "d_dialog_poll_queue"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "outpair {\"type\":\"dialog\",\"seq\":10,\"kind\":\"confirm\",\"title\":\"PQ\"}\t{\"type\":\"panel_open\",\"name\":\"q\"}\n"
     ^ "in ans\n" ^ "out {\"type\":\"result\"}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"c" ~input:None ~handler:(Some (Json.Null, [ Poll ]));
  dispatch_case "d_dialog_poll_eof"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":11,\"kind\":\"confirm\",\"title\":\"PE\"}\n"
     ^ "exit 0\n")
    ~id:"c" ~input:None ~handler:(Some (Json.Null, [ Poll ]));
  dispatch_case "d_dialog_nested"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":12,\"kind\":\"select\",\"title\":\"Outer\",\"hasSearch\":true}\n"
     ^ "in search1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":13,\"kind\":\"alert\",\"title\":\"Nested\"}\n"
     ^ "in nestedans\n"
     ^ "out {\"type\":\"dialog_search_result\",\"indices\":[1]}\n"
     ^ "in ans\n" ^ "out {\"type\":\"result\"}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"c" ~input:None
    ~handler:(Some (Json.String "ans", [ Search "n"; Poll ]));
  dispatch_case "d_dialog_clear_outside"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog_clear\"}\n"
     ^ "out {\"type\":\"dialog_set\",\"size\":\"large\"}\n"
     ^ "out {\"type\":\"result\"}\n" ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"c" ~input:None ~handler:None;
  dispatch_case "d_input_special"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n" ^ "out {\"type\":\"result\"}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    ~id:"c\"x" ~input:(Some "a\"b\nc\td\\e\x01\xc3\xa9") ~handler:None;
  with_loaded "d_request_direct"
    ("out {\"type\":\"ready\"}\n" ^ "in req\n"
     ^ "out {\"type\":\"result\",\"extra\":1,\"z\":\"last\"}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    (fun l ->
      (match
         T.request l
           (Json.Object
              [ ("type", Json.String "custom"); ("n", Json.Number "3.50") ])
       with
       | Ok fields ->
           Printf.printf "request ok %s\n" (Json.to_string (Json.Object fields))
       | Error m -> Printf.printf "request err %s\n" (norm m));
      T.deactivate l;
      (match T.dispatch l ~id:"x" () with
       | Ok _ -> print_endline "after-deactivate ok"
       | Error m -> Printf.printf "after-deactivate err %s\n" (norm m));
      T.deactivate l;
      print_endline "second deactivate done");
  with_loaded "d_search_wrongtype"
    ("out {\"type\":\"ready\"}\n" ^ "in d1\n"
     ^ "out {\"type\":\"dialog\",\"seq\":6,\"kind\":\"select\",\"title\":\"Pick\",\"hasSearch\":true}\n"
     ^ "in search1\n"
     ^ "out {\"type\":\"dialog_search_result\",\"indices\":\"nope\"}\n"
     ^ "in ans\n" ^ "out {\"type\":\"result\"}\n"
     ^ "in cleanup\nout {\"type\":\"result\"}\n")
    (fun l ->
      (match
         T.dispatch ~on_dialog:(make_handler Json.Null [ Search "q" ]) l
           ~id:"c" ()
       with
       | Ok _ -> print_endline "dispatch ok"
       | Error m -> Printf.printf "dispatch err %s\n" (norm m));
      T.deactivate l)

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  mkdir_p work_root;
  s1 ();
  s2 ();
  s3 ();
  s4 ();
  print_endline "== done"
