(* Differential oracle for the plugin_wiring crate: runs the
   real lib/plugin_wiring.ml over scripted stubs and prints
   the same canonical lines as plugin_wiring_harness.sla. *)

(* ---------- canonical printers (mirror the SLA harness) ---------- *)

let esc s =
  let hexd = "0123456789abcdef" in
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b = 92 then Buffer.add_string buf "\\\\"
      else if b >= 32 && b < 127 then Buffer.add_char buf c
      else
        Buffer.add_string buf
          (Printf.sprintf "\\x%c%c" hexd.[b / 16] hexd.[b mod 16]))
    s;
  Buffer.contents buf

let pline s =
  print_string (esc s);
  print_string "\n"

let p2 a b = pline (a ^ b)
let p3 a b c = pline (a ^ b ^ c)
let bstr b = if b then "1" else "0"
let istr = string_of_int
let jstr = Json.to_string
let opt_str = function Some s -> s | None -> "-"

let jp text =
  match Json.parse text with Ok value -> value | Error _ -> Json.Null

let msg_of text = Plugin_wiring.message_of_json (jp text)

let print_log mark = List.iter (fun line -> p2 "LOG " line) (Pwlog.since mark)

let hex64_of_float f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let rec msg_str (v : Message.json) =
  match v with
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int x -> "i:" ^ istr x
  | Message.Float f -> "f:" ^ hex64_of_float f ^ ":" ^ Printf.sprintf "%g" f
  | Message.String s -> jstr (Json.String s)
  | Message.Array items ->
      "[" ^ String.concat "," (List.map msg_str items) ^ "]"
  | Message.Object fields -> msg_obj_str fields

and msg_obj_str fields =
  "{"
  ^ String.concat ","
      (List.map (fun (k, v) -> jstr (Json.String k) ^ ":" ^ msg_str v) fields)
  ^ "}"

let part_str = function
  | Message.ToolText { text } -> "text:" ^ text
  | Message.ToolFile { uri; mime; name } ->
      "file:" ^ uri ^ ":" ^ mime
      ^ (match name with Some name -> ":" ^ name | None -> "")

let content_str content =
  "[" ^ String.concat "," (List.map part_str content) ^ "]"

let err_str (e : Message.error) =
  e.type_ ^ ":" ^ e.message
  ^ (match e.status with Some s -> ":st=" ^ istr s | None -> "")
  ^ (match e.retryAfterMs with Some r -> ":rt=" ^ istr r | None -> "")

let source_str = function
  | Plugin.Builtin -> "0:"
  | Plugin.Sdk -> "3:"
  | Plugin.Local target -> "2:" ^ target
  | Plugin.Package { target; version; outdated; updating } ->
      "1:" ^ target
      ^ (match version with Some v -> "@" ^ v | None -> "")
      ^ (if outdated then "o" else "")
      ^ (if updating then "u" else "")

let feat_str (f : Plugin.features) =
  (if f.server then "s" else "-")
  ^ (if f.tui then "t" else "-")
  ^ (if f.rpc then "r" else "-")
  ^ (if f.gui then "g" else "-")

let info_str (info : Plugin.info) =
  let failed, error, ref_ =
    match info.state with
    | Plugin.Active -> (false, "", None)
    | Plugin.Failed { error; ref_ } -> (true, error, ref_)
  in
  "info id=" ^ opt_str info.id ^ " src=" ^ source_str info.source ^ " feat="
  ^ feat_str info.features ^ " failed=" ^ bstr failed ^ " err=" ^ error
  ^ " ref=" ^ opt_str ref_

let print_wiring wiring mark =
  print_log mark;
  List.iter (fun info -> pline (info_str info)) (Plugin_wiring.infos wiring);
  List.iter (fun d -> p2 "diag " d) wiring.Plugin_wiring.diagnostics;
  p2 "retained=" (bstr !(wiring.Plugin_wiring.retained))

let print_events wiring =
  pline
    ("events ["
    ^ String.concat "," (Plugin_transform.registry_events wiring.Plugin_wiring.registry)
    ^ "]")

let item_str (item : Plugin_wiring.plan_item) =
  "item target=" ^ item.target ^ " kind="
  ^ (match item.kind with Plugin_wiring.Discovered -> "0" | Plugin_wiring.Configured -> "1")
  ^ " opts=" ^ jstr (Json.Object item.options)
  ^ " name=" ^ opt_str item.name

let print_plan (plan : Plugin_wiring.plan) =
  List.iter (fun item -> pline (item_str item)) plan.items;
  List.iter (fun d -> p2 "diag " d) plan.diagnostics

let freeform_str = function
  | Ai_freeform.Text field ->
      "0:" ^ (match field with Some f -> ":" ^ f | None -> "")
  | Ai_freeform.Lark { grammar; field } ->
      "1:" ^ grammar ^ (match field with Some f -> ":" ^ f | None -> "")
  | Ai_freeform.Regex { pattern; field } ->
      "2:" ^ pattern ^ (match field with Some f -> ":" ^ f | None -> "")

let def_str (def : Tool_loop.definition) =
  "def name=" ^ def.name ^ " id=" ^ def.id ^ " desc=" ^ def.description
  ^ " cdesc=" ^ opt_str def.codemode_description
  ^ " perm=" ^ def.permission_action
  ^ " codemode="
  ^ (match def.codemode with
     | Tool_loop.Direct -> "0"
     | Tool_loop.Codemode -> "1"
     | Tool_loop.Full_codemode -> "2")
  ^ " ns=" ^ opt_str def.namespace
  ^ " leaf=" ^ def.leaf_name
  ^ " idem=" ^ bstr def.idempotent
  ^ " pinned=" ^ bstr def.pinned
  ^ " async="
  ^ (match def.async_ with Some b -> bstr b | None -> "-")
  ^ " native="
  ^ (match def.native with Some v -> msg_str v | None -> "-")
  ^ " freeform="
  ^ (match def.freeform with Some f -> freeform_str f | None -> "-")

let settled_str (settled : Tool_loop.settled) =
  let outcome_kind, content, meta, output, err =
    match settled.outcome with
    | Tool_loop.Completed { content; metadata; output } ->
        ( "0",
          content_str content,
          (match metadata with Some fields -> msg_obj_str fields | None -> "-"),
          (match output with Some v -> msg_str v | None -> "-"),
          ":" )
    | Tool_loop.Failed error -> ("1", "[]", "-", "-", err_str error)
    | Tool_loop.Declined -> ("2", "[]", "-", "-", ":")
  in
  let state_kind, sinput, scontent, serr, smeta, exec =
    match settled.content with
    | Message.Tool tool ->
        let sk, si, sc, se, sm =
          match tool.state with
          | Message.Completed { input; content; metadata } ->
              ( "0",
                msg_obj_str input,
                content_str content,
                ":",
                match metadata with
                | Some fields -> msg_obj_str fields
                | None -> "-" )
          | Message.Error { input; error; content; metadata } ->
              ( "1",
                msg_obj_str input,
                (match content with
                 | Some parts -> content_str parts
                 | None -> "-"),
                err_str error,
                match metadata with
                | Some fields -> msg_obj_str fields
                | None -> "-" )
          | _ -> ("9", "{}", "-", ":", "-")
        in
        ( sk,
          si,
          sc,
          se,
          sm,
          match tool.executed with Some b -> bstr b | None -> "-" )
    | _ -> ("9", "{}", "-", ":", "-", "-")
  in
  "settled call=" ^ settled.call.id ^ "/" ^ settled.call.name
  ^ " pe=" ^ bstr settled.call.provider_executed
  ^ " input=" ^ msg_str settled.call.input
  ^ " outcome=" ^ outcome_kind
  ^ " content=" ^ content
  ^ " meta=" ^ meta
  ^ " output=" ^ output
  ^ " err=" ^ err
  ^ " state=" ^ state_kind
  ^ " sinput=" ^ sinput
  ^ " scontent=" ^ scontent
  ^ " serr=" ^ serr
  ^ " smeta=" ^ smeta
  ^ " exec=" ^ exec
  ^ " errmeta="
  ^ (match settled.error_metadata with
     | Some fields -> msg_obj_str fields
     | None -> "-")

let gen_str (g : Plugin_wiring.generation) =
  "gen id=" ^ g.id ^ " rev=" ^ g.revision ^ " src="
  ^ (match g.source with Some s -> source_str s | None -> "-")
  ^ " feat="
  ^ (match g.features with Some f -> feat_str f | None -> "-")

let print_resolve (res : Plugin_wiring.resolve_result) =
  List.iter (fun g -> p2 "plugin " (gen_str g)) res.plugins;
  List.iter
    (fun (target, g) -> p3 "pkg " target ("=" ^ gen_str g))
    res.packages;
  List.iter (fun info -> p2 "failure " (info_str info)) res.failures;
  pline ("pending [" ^ String.concat "," res.pending ^ "]")

(* ---------- filesystem fixture (mirror setup_fs) ---------- *)

let mkdir_p path =
  let parts = String.split_on_char '/' path in
  let rec go prefix = function
    | [] -> ()
    | part :: rest ->
        let dir = if prefix = "" then part else prefix ^ "/" ^ part in
        (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
        go dir rest
  in
  go "" parts

let write_file path content =
  let channel = open_out_bin path in
  output_string channel content;
  close_out channel

let fs_dir = mkdir_p

let fs_file path content =
  mkdir_p (Filename.dirname path);
  write_file path content

let fs_exec path content =
  fs_file path content;
  Unix.chmod path 0o755

let fs_link path target =
  mkdir_p (Filename.dirname path);
  Unix.symlink target path

let row_add directory server tui rpc gui =
  let opt s = if s = "" then None else Some s in
  Plugin.entrypoint_rows :=
    !(Plugin.entrypoint_rows)
    @ [
        ( directory,
          {
            Plugin.server = opt server;
            tui = opt tui;
            rpc = opt rpc;
            gui = opt gui;
            gui_error = None;
          } );
      ]

let setup_fs () =
  fs_dir "fs/cfg1/plugin/alpha";
  fs_exec "fs/cfg1/plugin/alpha/server" "alpha-server-v1";
  fs_exec "fs/cfg1/plugin/alpha/tui" "alpha-tui";
  fs_dir "fs/cfg1/plugin/beta";
  fs_file "fs/cfg1/plugin/beta/index.js" "beta-js";
  fs_dir "fs/cfg1/plugin/gamma";
  fs_file "fs/cfg1/plugin/gamma/server.ml" "gamma-ml";
  fs_file "fs/cfg1/plugin/gamma/index.js" "gamma-js";
  fs_dir "fs/cfg1/plugin/delta";
  fs_dir "fs/cfg1/plugin/epsilon";
  fs_exec "fs/cfg1/plugin/epsilon/plugin" "epsilon-plugin";
  fs_dir "fs/cfg1/plugin/zeta";
  fs_exec "fs/cfg1/plugin/zeta/index" "zeta-index";
  fs_file "fs/cfg1/plugin/legacy.ts" "legacy-ts";
  fs_file "fs/cfg1/plugin/tool.ml" "tool-ml";
  fs_exec "fs/cfg1/plugin/runner" "runner-bin";
  fs_file "fs/cfg1/plugin/notes.txt" "notes";
  fs_dir "fs/cfg1/plugins/extra";
  fs_exec "fs/cfg1/plugins/extra/server" "extra-server";
  fs_dir "fs/cfg2/plugin/mine";
  fs_exec "fs/cfg2/plugin/mine/server" "mine-v1";
  fs_link "fs/cfg2/plugin/linkdir" "../../cfg1/plugin/alpha";
  fs_link "fs/cfg2/plugin/linkts" "../../cfg1/plugin/legacy.ts";
  fs_link "fs/cfg2/plugin/linkmissing" "../../nope";
  fs_link "fs/cfg2/plugin/linktxt" "../../cfg1/plugin/notes.txt";
  Unix.mkfifo "fs/cfg2/plugin/fifo1" 0o644;
  fs_dir "fs/confdir/mine";
  fs_exec "fs/confdir/mine/server" "confmine";
  fs_dir "fs/shared";
  fs_exec "fs/shared/server" "shared-v1";
  fs_dir "fs/pkgdir";
  fs_file "fs/pkgdir/main.js" "pkg-main";
  fs_file "fs/single.ml" "single-ml";
  fs_file "fs/single.js" "single-js";
  fs_file "fs/plain.txt" "plain";
  row_add "fs/cfg1/plugin/alpha" "fs/cfg1/plugin/alpha/server"
    "fs/cfg1/plugin/alpha/tui" "alpha.rpc" "";
  row_add "fs/cfg1/plugin/beta" "fs/cfg1/plugin/beta/index.js" "" "" "";
  row_add "fs/cfg1/plugin/gamma" "fs/cfg1/plugin/gamma/index.js" "" "" "";
  row_add "fs/cfg1/plugin/delta" "" "" "" "";
  row_add "fs/cfg1/plugin/epsilon" "" "" "" "";
  row_add "fs/pkgdir" "fs/pkgdir/main.js" "" "pkg.rpc" "pkg.gui";
  row_add "fs/cfg2/plugin/linkdir" "fs/cfg2/plugin/linkdir/server" "" "" ""

(* ---------- driver state ---------- *)

let wiring_ref : Plugin_wiring.t option ref = ref None

let wiring () =
  match !wiring_ref with Some w -> w | None -> failwith "no wiring"

let listener_calls = ref 0
let registered_ids : string list ref = ref []
let pending_ids : string list ref = ref []

let note_reverse method_name params =
  if
    method_name = "artifact.reload" || method_name = "vcs.reload"
    || method_name = "worktree.reload"
  then
    match Json.find "pluginID" params with
    | Some (Json.String id) ->
        if
          (not (List.mem id !registered_ids))
          && not (List.mem id !pending_ids)
        then pending_ids := !pending_ids @ [ id ]
    | _ -> ()

let note_registrations (w : Plugin_wiring.t) =
  List.iter
    (fun (plugin : Plugin_wiring.loaded_plugin) ->
      match plugin.loaded with
      | Some loaded ->
          if not (List.mem loaded.Plugin_js.id !registered_ids) then
            registered_ids := !registered_ids @ [ loaded.Plugin_js.id ];
          pending_ids :=
            List.filter (fun id -> id <> loaded.Plugin_js.id) !pending_ids
      | None -> ())
    w.plugins

let options_of json =
  match json with Json.Object fields -> fields | _ -> []

let item_of target kind options : Plugin_wiring.plan_item =
  {
    Plugin_wiring.target;
    options;
    kind =
      (if kind = 0 then Plugin_wiring.Discovered else Plugin_wiring.Configured);
    name = None;
  }

let plan_of items : Plugin_wiring.plan = { items; diagnostics = [] }

let do_load ?timeout_ms ?location ?registry_seed ?state items =
  let w =
    Plugin_wiring.load ?timeout_ms ?location ?registry_seed ?state
      (plan_of items)
  in
  wiring_ref := Some w;
  note_registrations w;
  w

let do_reload ?timeout_ms ?location items =
  let w =
    Plugin_wiring.reload ?timeout_ms ?location (wiring ()) (plan_of items)
  in
  wiring_ref := Some w;
  note_registrations w;
  w

let ctx_of cwd session_id last_step ends_turn : Tool_loop.context =
  {
    Tool_loop.cwd;
    session_id;
    declined = ref false;
    last_step;
    ends_turn_tool = (if ends_turn = "" then None else Some ends_turn);
  }

let call_of id name input provider_executed =
  Tool_loop.call ~provider_executed ~id ~name input

let text_content text = [ Message.ToolText { text } ]

let revision_of (item : Plugin_wiring.plan_item) =
  match Plugin_wiring.entrypoint_of item with
  | Ok path ->
      let bytes =
        match open_in_bin path with
        | exception Sys_error _ -> ""
        | channel ->
            Fun.protect
              ~finally:(fun () -> close_in_noerr channel)
              (fun () -> In_channel.input_all channel)
      in
      Digest.to_hex (Digest.string (bytes ^ Json.to_string (Json.Object item.options)))
  | Error _ -> ""

let with_host_down index =
  let w = wiring () in
  let plugins =
    List.mapi
      (fun i (plugin : Plugin_wiring.loaded_plugin) ->
        if i = index then { plugin with Plugin_wiring.host = None } else plugin)
      w.plugins
  in
  wiring_ref := Some { w with Plugin_wiring.plugins }

(* ---------- scenarios ---------- *)

let s01 () =
  p2 "S01 normalize " (Plugin_wiring.normalize_path "a/./b/../c");
  p2 "S01 normalize " (Plugin_wiring.normalize_path "/a//b///c/");
  p2 "S01 normalize " (Plugin_wiring.normalize_path "../x/../../y");
  p2 "S01 normalize " (Plugin_wiring.normalize_path "");
  p2 "S01 normalize " (Plugin_wiring.normalize_path "a/b/../../..");
  p2 "S01 normalize " (Plugin_wiring.normalize_path "./");
  p2 "S01 normalize " (Plugin_wiring.normalize_path "fs/cfg1/plugin/alpha/");
  let local target =
    p3 "S01 local " target ("=" ^ bstr (Plugin_wiring.is_local_path target))
  in
  local "fs/cfg1/plugin/alpha";
  local "pkg-one";
  local "./rel";
  local "/abs";
  local "fs/nope";
  local "..";
  let sel selector target =
    p3 "S01 sel " (selector ^ "|" ^ target)
      ("=" ^ bstr (Plugin_wiring.selector_matches selector target))
  in
  sel "*" "anything";
  sel "foo.*" "foo.bar";
  sel "foo.*" "foobar";
  sel "foo.*" "foo.";
  sel "exact" "exact";
  sel "exact" "exact2";
  sel ".*" "x";
  p3 "S01 mayfail " "tool/execute.before"
    ("=" ^ bstr (Plugin.hook_may_fail "tool" "execute.before"));
  p3 "S01 mayfail " "tool/execute.after"
    ("=" ^ bstr (Plugin.hook_may_fail "tool" "execute.after"));
  p3 "S01 hookpoint " "session/title"
    ("=" ^ bstr (Plugin.is_hook_point "session" "title"));
  p3 "S01 hookpoint " "session/nope"
    ("=" ^ bstr (Plugin.is_hook_point "session" "nope"))

let s02 () =
  let entry kind target options : Plugin.entry =
    if kind = 1 then Plugin.Entry { package = target; options = options_of options }
    else Plugin.Spec target
  in
  let entries =
    [
      entry 1 "./mine" (jp "{\"x\":1}");
      entry 0 "../shared" (jp "{}");
      entry 1 "pkg-one" (jp "{\"v\":\"2\"}");
      entry 0 "-fs/cfg1/plugin/beta" (jp "{}");
      entry 0 "-" (jp "{}");
      entry 0 "-fs/cfg1/plugin/zeta" (jp "{}");
      entry 0 "fs/cfg1/plugin/notes.txt" (jp "{}");
      entry 1 "fs/cfg1/plugin/alpha" (jp "{\"mode\":\"fast\"}");
      entry 0 "foo.*" (jp "{}");
      entry 0 "opencode.bar" (jp "{}");
      entry 0 "file://fs/cfg1/plugin/epsilon" (jp "{}");
      entry 0 "-*" (jp "{}");
      entry 1 "fs/cfg1/plugin/zeta" (jp "{\"z\":true}");
    ]
  in
  let plan =
    Plugin_wiring.plan ~config_directories:[ "fs/cfg1"; "fs/cfg2" ]
      ~config_directory:"fs/confdir" entries
  in
  pline "S02 plan1";
  print_plan plan;
  let plan2 =
    Plugin_wiring.plan ~config_directories:[ "fs/cfg1" ]
      ~config_directory:"fs/confdir" []
  in
  pline "S02 plan2";
  print_plan plan2;
  let entries3 =
    [
      entry 0 "fs/cfg2/plugin/mine" (jp "{}");
      entry 0 "-fs/cfg2/plugin/mine" (jp "{}");
      entry 1 "fs/cfg2/plugin/mine" (jp "{\"again\":1}");
    ]
  in
  let plan3 =
    Plugin_wiring.plan ~config_directories:[ "fs/cfg1" ]
      ~config_directory:"fs/confdir" entries3
  in
  pline "S02 plan3";
  print_plan plan3

let s03_one target kind =
  let item = item_of target kind [] in
  let ep_str =
    match Plugin_wiring.entrypoint_of item with
    | Ok path -> "ok " ^ path
    | Error err -> "err " ^ err
  in
  pline
    ("S03 " ^ target ^ " ep=" ^ ep_str ^ " feat="
    ^ feat_str (Plugin_wiring.features_of item)
    ^ " src=" ^ source_str (Plugin_wiring.source_of item)
    ^ " rev=" ^ revision_of item)

let s03 () =
  s03_one "fs/cfg1/plugin/alpha" 0;
  s03_one "fs/cfg1/plugin/beta" 0;
  s03_one "fs/cfg1/plugin/gamma" 0;
  s03_one "fs/cfg1/plugin/delta" 0;
  s03_one "fs/cfg1/plugin/epsilon" 1;
  s03_one "fs/cfg1/plugin/zeta" 1;
  s03_one "fs/cfg1/plugin/legacy.ts" 0;
  s03_one "fs/cfg1/plugin/tool.ml" 0;
  s03_one "fs/cfg1/plugin/runner" 0;
  s03_one "fs/cfg1/plugin/notes.txt" 0;
  s03_one "pkg-one" 1;
  s03_one "fs/nope" 1;
  s03_one "fs/pkgdir" 1;
  s03_one "fs/cfg2/plugin/linkdir" 0;
  s03_one "fs/single.ml" 1;
  s03_one "fs/single.js" 1;
  s03_one "fs/plain.txt" 1;
  let pkg_item = item_of "pkg-one" 1 [] in
  let inst =
    Plugin_wiring.installed pkg_item ~directory:"fs/pkgdir" ~name:(Some "pkg-one")
  in
  p2 "S03 installed " (item_str inst);
  (match Plugin_wiring.entrypoint_of inst with
   | Ok path -> p2 "S03 installed ep=ok " path
   | Error err -> p2 "S03 installed ep=err " err);
  p2 "S03 installed feat=" (feat_str (Plugin_wiring.features_of inst))

let alpha_result =
  jp
    "{\"id\":\"alpha\",\"hooks\":[{\"domain\":\"tool\",\"name\":\"execute.before\"},{\"domain\":\"tool\",\"name\":\"execute.after\"},{\"domain\":\"session\",\"name\":\"title\"},{\"domain\":\"bogus\",\"name\":\"nope\"}],\"tools\":[{\"name\":\"greet\",\"description\":\"Greet someone\",\"input\":{\"type\":\"object\",\"properties\":{\"who\":{\"type\":\"string\"}}},\"async\":true},{\"name\":\"echo\",\"description\":\"Echo native\",\"native\":{\"kind\":\"native\",\"x\":1}},{\"name\":\"search\",\"description\":\"plugin search\"},{\"name\":\"writer\",\"description\":\"Freeform writer\",\"freeform\":{\"type\":\"lark\",\"grammar\":\"start: WORD\",\"field\":\"text\"}},{\"name\":\"badtool\",\"input\":null,\"native\":\"x\",\"freeform\":{\"type\":\"bogus\"}},{\"description\":\"nameless\"}],\"rpcs\":[\"alpha.rpc\",42,\"alpha.other\"],\"commands\":[{\"name\":\"alpha-cmd\",\"description\":\"Alpha command\"},{\"name\":\"bare-cmd\"},{\"description\":\"no name\"}],\"transforms\":{\"agent\":{\"agents\":[{\"id\":\"build\",\"mode\":\"primary\"},{\"id\":\"custom\",\"mode\":\"subagent\"}],\"default\":\"custom\"},\"provider\":{\"providers\":[{\"provider\":{\"id\":\"p1\"},\"models\":[{\"id\":\"pm1\"}]}]}},\"artifactProviders\":[{\"id\":\"alpha-art\",\"name\":\"Alpha Art\",\"capabilities\":[\"publish\"],\"audiences\":[\"public\"],\"defaultAudience\":\"public\",\"prompt\":\"Publish alpha\",\"hasRead\":true},{\"id\":\"alpha-art2\",\"name\":\"Second\"}],\"artifactDefault\":\"alpha-art\",\"vcsProviders\":[{\"id\":\"alpha-vcs\",\"name\":\"Alpha VCS\"}],\"vcsDefault\":\"alpha-vcs\",\"worktreeProviders\":[{\"id\":\"alpha-wt\"}]}"

let s04 () =
  Plugin_js.spawn_ok "fs/cfg1/plugin/alpha/server" 101;
  Plugin_js.load_ok "fs/cfg1/plugin/alpha/server" alpha_result;
  Plugin_js.spawn_err "fs/cfg1/plugin/epsilon/plugin" "epsilon spawn boom";
  Plugin_js.spawn_ok "fs/cfg1/plugin/runner" 108;
  Plugin_js.load_err "fs/cfg1/plugin/runner" "runner load boom";
  Plugin_js.spawn_ok "fs/cfg1/plugin/zeta/index" 103;
  Plugin_js.load_ok "fs/cfg1/plugin/zeta/index" (jp "{\"id\":\"zeta\"}");
  let seed =
    jp
      "{\"agent\":{\"agents\":[{\"id\":\"build\",\"mode\":\"primary\"},{\"id\":\"plan\",\"mode\":\"primary\"}],\"default\":\"plan\"},\"command\":[{\"name\":\"seedcmd\"}],\"provider\":[{\"provider\":{\"id\":\"seedprov\"},\"models\":[{\"id\":\"m1\"}]}]}"
  in
  let items =
    [
      item_of "fs/cfg1/plugin/alpha" 0 (options_of (jp "{\"mode\":\"fast\"}"));
      item_of "fs/cfg1/plugin/beta" 0 [];
      item_of "fs/cfg1/plugin/gamma" 0 [];
      item_of "fs/cfg1/plugin/delta" 0 [];
      item_of "fs/cfg1/plugin/epsilon" 1 [];
      item_of "fs/cfg1/plugin/runner" 0 [];
      item_of "pkg-one" 1 [];
      item_of "fs/cfg1/plugin/zeta" 1 [];
    ]
  in
  let mark = Pwlog.mark () in
  let w =
    do_load ~timeout_ms:5000 ~location:(jp "{\"directory\":\"fs/cfg1\"}")
      ~registry_seed:seed items
  in
  pline "S04 load";
  print_wiring w mark;
  print_events w;
  p2 "S04 seedjson "
    (jstr (Plugin_transform.registry_seed_json w.Plugin_wiring.registry));
  p2 "S04 active=" (istr (List.length (Plugin_wiring.active w)));
  Plugin_js.spawn_ok "fs/cfg1/plugin/zeta/index" 203;
  Plugin_js.load_ok "fs/cfg1/plugin/zeta/index" (jp "{\"id\":\"zeta2\"}");
  let mark2 = Pwlog.mark () in
  let w2 =
    do_load ~location:(jp "{\"directory\":\"fs/cfg2\"}")
      ~state:(jp "{\"given\":true}")
      [ item_of "fs/cfg1/plugin/zeta" 1 [] ]
  in
  pline "S04 load2";
  print_wiring w2 mark2;
  print_events w2

let s05 () =
  Plugin_js.spawn_ok "fs/cfg1/plugin/epsilon/plugin" 102;
  Plugin_js.load_ok "fs/cfg1/plugin/epsilon/plugin"
    (jp
       "{\"id\":\"epsilon\",\"hooks\":[{\"domain\":\"tool\",\"name\":\"execute.before\",\"providerID\":\"prov1\"},{\"domain\":\"tool\",\"name\":\"execute.after\"},{\"domain\":\"session\",\"name\":\"title\"}]}");
  let mark = Pwlog.mark () in
  let w = do_load [ item_of "fs/cfg1/plugin/epsilon" 1 [] ] in
  print_wiring w mark;
  p2 "S05 has_hook_point before="
    (bstr (Plugin_wiring.has_hook_point w ~domain:"tool" ~name:"execute.before"));
  p2 "S05 has_hook_point title="
    (bstr (Plugin_wiring.has_hook_point w ~domain:"session" ~name:"title"));
  p2 "S05 has_hook_point fork="
    (bstr (Plugin_wiring.has_hook_point w ~domain:"session" ~name:"fork"));
  Plugin_js.hook_ok "epsilon" "tool" "execute.before" 2 Json.Null "input"
    (jp "{\"mutated\":1}");
  let m1 = Pwlog.mark () in
  let r1 =
    Plugin_wiring.trigger w ~provider_id:"prov1" ~domain:"tool"
      ~name:"execute.before" (jp "{\"input\":{\"a\":1}}")
  in
  print_log m1;
  (match r1 with
   | Ok v -> p2 "S05 trig1 ok " (jstr v)
   | Error e -> p2 "S05 trig1 err " e);
  let m2 = Pwlog.mark () in
  let r2 =
    Plugin_wiring.trigger w ~provider_id:"other" ~domain:"tool"
      ~name:"execute.before" (jp "{\"input\":{\"a\":2}}")
  in
  print_log m2;
  (match r2 with
   | Ok v -> p2 "S05 trig2 ok " (jstr v)
   | Error e -> p2 "S05 trig2 err " e);
  Plugin_js.hook_err "epsilon" "tool" "execute.after" "after boom";
  let m3 = Pwlog.mark () in
  let r3 =
    Plugin_wiring.trigger ~timeout_ms:250 w ~domain:"tool"
      ~name:"execute.after" (jp "{\"output\":\"x\"}")
  in
  print_log m3;
  (match r3 with
   | Ok v -> p2 "S05 trig3 ok " (jstr v)
   | Error e -> p2 "S05 trig3 err " e);
  Plugin_js.hook_err "epsilon" "tool" "execute.before" "before boom";
  let m4 = Pwlog.mark () in
  let r4 =
    Plugin_wiring.trigger w ~provider_id:"prov1" ~domain:"tool"
      ~name:"execute.before" (jp "{\"input\":{}}")
  in
  print_log m4;
  (match r4 with
   | Ok v -> p2 "S05 trig4 ok " (jstr v)
   | Error e -> p2 "S05 trig4 err " e);
  Plugin_js.hook_ok "epsilon" "session" "title" 0 (jp "{\"title\":\"New\"}") ""
    Json.Null;
  let m5 = Pwlog.mark () in
  let r5 =
    Plugin_wiring.trigger w ~domain:"session" ~name:"title"
      (jp "{\"title\":\"Old\"}")
  in
  print_log m5;
  (match r5 with
   | Ok v -> p2 "S05 trig5 ok " (jstr v)
   | Error e -> p2 "S05 trig5 err " e);
  with_host_down 0;
  let w = wiring () in
  let m6 = Pwlog.mark () in
  let r6 =
    Plugin_wiring.trigger w ~domain:"session" ~name:"title"
      (jp "{\"title\":\"Old\"}")
  in
  print_log m6;
  (match r6 with
   | Ok v -> p2 "S05 trig6 ok " (jstr v)
   | Error e -> p2 "S05 trig6 err " e);
  p2 "S05 has_hook_point title after host-1="
    (bstr (Plugin_wiring.has_hook_point w ~domain:"session" ~name:"title"))

let s06 () =
  Plugin_js.spawn_ok "fs/cfg1/plugin/alpha/server" 301;
  Plugin_js.load_ok "fs/cfg1/plugin/alpha/server" alpha_result;
  let mark = Pwlog.mark () in
  let w = do_load [ item_of "fs/cfg1/plugin/alpha" 0 [] ] in
  print_wiring w mark;
  List.iter
    (fun (tool : Plugin_wiring.plugin_tool) ->
      pline
        ("S06 tool plugin=" ^ tool.plugin_id ^ " name=" ^ tool.info.name
        ^ " pid="
        ^ (match tool.host with Some h -> istr h.Plugin_js.pid | None -> "-")))
    (Plugin_wiring.plugin_tools w);
  List.iter (fun def -> pline (def_str def)) (Plugin_wiring.definitions w);
  p2 "S06 find greet="
    (bstr (Plugin_wiring.find_plugin_tool w "greet" <> None));
  p2 "S06 find search="
    (bstr (Plugin_wiring.find_plugin_tool w "search" <> None));
  p2 "S06 find missing="
    (bstr (Plugin_wiring.find_plugin_tool w "missing" <> None))

let extra_result =
  jp
    "{\"id\":\"extra\",\"hooks\":[{\"domain\":\"tool\",\"name\":\"execute.before\"},{\"domain\":\"tool\",\"name\":\"execute.after\"}],\"tools\":[{\"name\":\"greet\",\"description\":\"Greet\"},{\"name\":\"echo\",\"description\":\"Echo\"}]}"

let load_extra pid =
  Plugin_js.spawn_ok "fs/cfg1/plugins/extra/server" pid;
  Plugin_js.load_ok "fs/cfg1/plugins/extra/server" extra_result;
  let mark = Pwlog.mark () in
  let w = do_load [ item_of "fs/cfg1/plugins/extra" 0 [] ] in
  print_wiring w mark

let hook_id plugin domain name =
  Plugin_js.hook_ok plugin domain name 1 Json.Null "" Json.Null

let exec_one ctx call label =
  let mark = Pwlog.mark () in
  let settled =
    Plugin_wiring.execute_call ~timeout_ms:750 (wiring ()) ctx call
  in
  print_log mark;
  p2 label (settled_str settled)

let s07 () =
  load_extra 104;
  let ctx = ctx_of "fs/cfg1" "sess1" false "" in
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  Plugin_js.tool_ok "extra" "greet" (jp "{\"output\":{\"msg\":\"hi\"}}");
  exec_one ctx (call_of "c1" "greet" (msg_of "{\"who\":\"amy\"}") false) "S07.1 ";
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  Plugin_js.tool_ok "extra" "greet" (jp "\"plain text\"");
  exec_one ctx (call_of "c2" "greet" (msg_of "{}") false) "S07.2 ";
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  Plugin_js.tool_ok "extra" "greet"
    (jp
       "{\"content\":[{\"type\":\"text\",\"text\":\"t1\"},{\"type\":\"file\",\"uri\":\"file:///x\",\"mime\":\"text/plain\",\"name\":\"x\"},{\"type\":\"bogus\"},{\"type\":\"file\",\"uri\":\"file:///y\"}]}");
  exec_one ctx (call_of "c3" "greet" (msg_of "{}") false) "S07.3 ";
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  Plugin_js.tool_err "extra" "greet" "tool boom";
  exec_one ctx (call_of "c4" "greet" (msg_of "{}") false) "S07.4 ";
  Plugin_js.hook_err "extra" "tool" "execute.before" "before boom";
  exec_one ctx (call_of "c5" "greet" (msg_of "{}") false) "S07.5 ";
  Plugin_js.hook_ok "extra" "tool" "execute.before" 2 Json.Null "input"
    (jp "{\"who\":\"bob\"}");
  hook_id "extra" "tool" "execute.after";
  Plugin_js.tool_ok "extra" "greet" (jp "{\"content\":\"done\"}");
  exec_one ctx (call_of "c6" "greet" (msg_of "{\"who\":\"amy\"}") false) "S07.6 ";
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  exec_one ctx (call_of "c7" "greet" (msg_of "{}") true) "S07.7 ";
  let ctx_last = ctx_of "fs/cfg1" "sess1" true "" in
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  exec_one ctx_last (call_of "c8" "greet" (msg_of "{}") false) "S07.8 ";
  let ctx_ends = ctx_of "fs/cfg1" "sess1" true "greet" in
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  Plugin_js.tool_ok "extra" "greet" (jp "{\"output\":42}");
  exec_one ctx_ends (call_of "c9" "greet" (msg_of "{}") false) "S07.9 ";
  Tool_loop.builtin_add "search"
    (Tool_loop.Completed
       {
         content = text_content "found it";
         metadata = Some [ ("hits", Message.Int 3) ];
         output = None;
       });
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  exec_one ctx (call_of "c10" "search" (msg_of "{\"q\":\"x\"}") false) "S07.10 ";
  Tool_loop.builtin_add "question" Tool_loop.Declined;
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  exec_one ctx (call_of "c11" "question" (msg_of "{\"q\":\"why\"}") false) "S07.11 ";
  Tool_loop.builtin_add "read"
    (Tool_loop.Failed
       {
         Message.type_ = "io.error";
         message = "no such file";
         status = None;
         retryAfterMs = None;
       });
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  exec_one ctx (call_of "c12" "read" (msg_of "{\"path\":\"x\"}") false) "S07.12 ";
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  exec_one ctx (call_of "c13" "nope" (msg_of "{}") false) "S07.13 ";
  with_host_down 0;
  exec_one ctx (call_of "c14" "greet" (msg_of "{}") false) "S07.14 "

let s08 () =
  load_extra 204;
  let ctx = ctx_of "fs/cfg1" "sess2" false "" in
  let completed text =
    Tool_loop.Completed { content = text_content text; metadata = None; output = None }
  in
  Tool_loop.builtin_add "search" (completed "s1");
  Tool_loop.builtin_add "question" Tool_loop.Declined;
  Tool_loop.builtin_add "read" (completed "r1");
  for _ = 1 to 4 do
    hook_id "extra" "tool" "execute.before";
    hook_id "extra" "tool" "execute.after"
  done;
  Plugin_js.tool_ok "extra" "greet" (jp "{\"output\":\"g1\"}");
  let calls =
    [
      call_of "d1" "search" (msg_of "{}") false;
      call_of "d2" "question" (msg_of "{}") false;
      call_of "d3" "greet" (msg_of "{}") false;
      call_of "d4" "read" (msg_of "{}") false;
    ]
  in
  let mark = Pwlog.mark () in
  let results = Plugin_wiring.execute_calls (wiring ()) ctx calls in
  print_log mark;
  List.iter (fun settled -> pline (settled_str settled)) results;
  Tool_loop.builtin_add "search" (completed "s2");
  hook_id "extra" "tool" "execute.before";
  hook_id "extra" "tool" "execute.after";
  let mark2 = Pwlog.mark () in
  let results2 =
    Plugin_wiring.execute_calls (wiring ()) ctx
      [ call_of "e1" "search" (msg_of "{}") false ]
  in
  print_log mark2;
  List.iter (fun settled -> pline (settled_str settled)) results2

let s09 () =
  load_extra 304;
  let hooks = Plugin_wiring.codemode_hooks (wiring ()) ~session_id:"sess3" in
  pline
    ("S09 hooks before=" ^ bstr (hooks.tool_before <> None)
    ^ " after=" ^ bstr (hooks.tool_after <> None)
    ^ " ext_before=" ^ bstr (hooks.extension_before <> None)
    ^ " ext_after=" ^ bstr (hooks.extension_after <> None));
  let inv : Codemode_exec.tool_invocation =
    { name = "greet"; input = msg_of "{\"who\":\"amy\"}"; key = "k1" }
  in
  let tool_before = Option.get hooks.tool_before in
  let tool_after = Option.get hooks.tool_after in
  hook_id "extra" "tool" "execute.before";
  let m1 = Pwlog.mark () in
  let r1 = tool_before inv in
  print_log m1;
  (match r1 with
   | Ok () -> pline "S09 before1 ok"
   | Error e -> p2 "S09 before1 err " e);
  Plugin_js.hook_err "extra" "tool" "execute.before" "cm boom";
  let m2 = Pwlog.mark () in
  let r2 = tool_before inv in
  print_log m2;
  (match r2 with
   | Ok () -> pline "S09 before2 ok"
   | Error e -> p2 "S09 before2 err " e);
  hook_id "extra" "tool" "execute.after";
  let m3 = Pwlog.mark () in
  tool_after inv (Codemode_exec.Success_result (msg_of "{\"v\":7}"));
  print_log m3;
  hook_id "extra" "tool" "execute.after";
  let m4 = Pwlog.mark () in
  tool_after inv
    (Codemode_exec.Failure_result
       (Codemode_exec.diagnostic ~line:3 ~column:9 "error" "bad input"));
  print_log m4;
  hook_id "extra" "tool" "execute.after";
  let m5 = Pwlog.mark () in
  tool_after inv Codemode_exec.Interrupted_result;
  print_log m5

let png_bytes =
  String.of_seq
    (List.to_seq
       (List.map Char.chr [ 137; 80; 78; 71; 13; 10; 26; 10; 1; 2 ]))

let bin_bytes = String.of_seq (List.to_seq (List.map Char.chr [ 0; 1; 2 ]))

let s10 () =
  Plugin_js.spawn_ok "fs/confdir/mine/server" 106;
  Plugin_js.load_ok "fs/confdir/mine/server"
    (jp
       "{\"id\":\"confmine\",\"artifactProviders\":[{\"id\":\"art1\",\"name\":\"Art One\",\"capabilities\":[\"publish\",\"read\"],\"audiences\":[\"public\",\"team\"],\"defaultAudience\":\"team\",\"prompt\":\"Publish it\",\"hasRead\":true},{\"id\":\"art2\",\"name\":\"Art Two\"}],\"artifactDefault\":\"art2\"}");
  let mark = Pwlog.mark () in
  let w = do_load [ item_of "fs/confdir/mine" 1 [] ] in
  print_wiring w mark;
  let providers = Plugin_wiring.artifact_providers w in
  let loaded =
    match (List.hd w.plugins).loaded with Some l -> l | None -> assert false
  in
  List.iteri
    (fun i (provider : Artifact_provider.provider) ->
      let info = List.nth loaded.Plugin_js.artifact_providers i in
      pline
        ("S10 provider plugin=confmine id=" ^ provider.id ^ " name="
        ^ provider.name ^ " read=" ^ bstr info.has_read ^ " caps="
        ^ String.concat "," provider.capabilities
        ^ " aud=" ^ String.concat "," provider.audiences
        ^ " defaud=" ^ provider.default_audience
        ^ " prompt=" ^ provider.prompt))
    providers;
  p2 "S10 default=" (opt_str (Plugin_wiring.artifact_default w));
  let art1 = List.nth providers 0 in
  let art2 = List.nth providers 1 in
  let target : Artifact_provider.target =
    { id = "t1"; title = "Title One"; receipt = Some (jp "{\"r\":9}") }
  in
  Plugin_js.artifact_ok "confmine" "art1" "destination"
    (jp "{\"destination\":\"dest-1\"}");
  let m1 = Pwlog.mark () in
  let d1 = art1.destination target in
  print_log m1;
  (match d1 with
   | Ok v -> p2 "S10 dest1 ok " v
   | Error e -> p2 "S10 dest1 err " e);
  Plugin_js.artifact_ok "confmine" "art1" "destination" (jp "{}");
  let m2 = Pwlog.mark () in
  let d2 = art1.destination target in
  print_log m2;
  (match d2 with
   | Ok v -> p2 "S10 dest2 ok " v
   | Error e -> p2 "S10 dest2 err " e);
  Plugin_js.artifact_err "confmine" "art1" "destination" "dest boom";
  let m3 = Pwlog.mark () in
  let d3 = art1.destination target in
  print_log m3;
  (match d3 with
   | Ok v -> p2 "S10 dest3 ok " v
   | Error e -> p2 "S10 dest3 err " e);
  let input : Artifact_provider.publish_input =
    {
      id = "t1";
      title = "Title One";
      entry = "index.html";
      visibility = "public";
      destination = "dest-1";
      manifest = jp "{\"m\":1}";
      assets = [ ("a.txt", "hi"); ("img.png", png_bytes); ("data.bin", bin_bytes) ];
      server_files = [ ("srv.txt", "server-bytes") ];
      receipt = Some (jp "{\"r\":9}");
      session_id = Some "sess1";
    }
  in
  Plugin_js.artifact_ok "confmine" "art1" "create"
    (jp "{\"url\":\"https://x/1\",\"receipt\":{\"r\":10}}");
  let m4 = Pwlog.mark () in
  let c1 = art1.create input in
  print_log m4;
  (match c1 with
   | Ok p ->
       p3 "S10 create ok url=" (opt_str p.url)
         (" receipt="
         ^ (match p.receipt with Some r -> jstr r | None -> "-"))
   | Error e -> p2 "S10 create err " e);
  Plugin_js.artifact_ok "confmine" "art1" "update" (jp "{}");
  let m5 = Pwlog.mark () in
  let u1 = art1.update "t1" input in
  print_log m5;
  (match u1 with
   | Ok p ->
       p3 "S10 update ok url=" (opt_str p.url)
         (" receipt="
         ^ (match p.receipt with Some r -> jstr r | None -> "-"))
   | Error e -> p2 "S10 update err " e);
  Plugin_js.artifact_err "confmine" "art1" "create" "create boom";
  let m6 = Pwlog.mark () in
  let c2 = art1.create input in
  print_log m6;
  (match c2 with
   | Ok _ -> pline "S10 create2 ok"
   | Error e -> p2 "S10 create2 err " e);
  Plugin_js.artifact_ok "confmine" "art1" "read"
    (jp "{\"files\":{\"a.txt\":\"aGk=\",\"b.bin\":\"!!!\",\"c\":42,\"d.txt\":\"\"}}");
  let m7 = Pwlog.mark () in
  let r1 = art1.read "t1" (Some (jp "{\"r\":10}")) in
  print_log m7;
  (match r1 with
   | Ok files ->
       List.iter (fun (path, bytes) -> p3 "S10 file " path ("=" ^ bytes)) files
   | Error e -> p2 "S10 read err " e);
  let m8 = Pwlog.mark () in
  let r2 = art2.read "t1" None in
  print_log m8;
  (match r2 with
   | Ok _ -> pline "S10 read2 ok"
   | Error e -> p2 "S10 read2 err " e);
  Plugin_js.artifact_ok "confmine" "art1" "read" (jp "{\"nofiles\":true}");
  let m9 = Pwlog.mark () in
  let r3 = art1.read "t1" None in
  print_log m9;
  (match r3 with
   | Ok files -> p2 "S10 read3 ok files=" (istr (List.length files))
   | Error e -> p2 "S10 read3 err " e);
  Plugin_js.artifact_ok "confmine" "art1" "delete" (jp "{}");
  let m10 = Pwlog.mark () in
  let del1 = art1.delete "t1" (Some (jp "{\"r\":10}")) in
  print_log m10;
  (match del1 with
   | Ok () -> pline "S10 delete ok"
   | Error e -> p2 "S10 delete err " e);
  Plugin_js.artifact_err "confmine" "art1" "delete" "delete boom";
  let m11 = Pwlog.mark () in
  let del2 = art1.delete "t1" None in
  print_log m11;
  (match del2 with
   | Ok () -> pline "S10 delete2 ok"
   | Error e -> p2 "S10 delete2 err " e)

let print_providers label =
  let w = wiring () in
  let providers = Plugin_wiring.artifact_providers w in
  pline
    (label ^ " providers=["
    ^ String.concat ","
        (List.map (fun (p : Artifact_provider.provider) -> p.id) providers)
    ^ "] default=" ^ opt_str (Plugin_wiring.artifact_default w)
    ^ " listener=" ^ istr !listener_calls
    ^ " pending=" ^ istr (List.length !pending_ids))

let on_reverse method_name params =
  note_reverse method_name params;
  Plugin_wiring.on_reverse method_name params

let s11 () =
  Plugin_wiring.on_artifact_reload (fun () -> incr listener_calls);
  Plugin_js.spawn_ok "fs/shared/server" 107;
  Plugin_js.load_ok "fs/shared/server"
    (jp
       "{\"id\":\"shared\",\"artifactProviders\":[{\"id\":\"sart\"}],\"vcsProviders\":[{\"id\":\"vcs1\"}]}");
  Plugin_js.load_reverse "artifact.reload"
    (jp
       "{\"pluginID\":\"shared\",\"artifactProviders\":[{\"id\":\"sart2\"}],\"artifactDefault\":\"sart2\"}");
  Plugin_js.load_reverse "vcs.reload"
    (jp "{\"pluginID\":\"shared\",\"vcsProviders\":[{\"id\":\"vcs2\"}]}");
  Plugin_js.load_reverse "bogus.method" (jp "{\"pluginID\":\"shared\"}");
  let mark = Pwlog.mark () in
  let w = do_load [ item_of "fs/shared" 1 [] ] in
  print_wiring w mark;
  print_providers "S11 after-load";
  let m1 = Pwlog.mark () in
  let r1 =
    on_reverse "artifact.reload"
      (jp "{\"pluginID\":\"shared\",\"artifactProviders\":[{\"id\":\"sart3\"}]}")
  in
  print_log m1;
  (match r1 with
   | Ok v -> p2 "S11 rev1 ok " (jstr v)
   | Error e -> p2 "S11 rev1 err " e);
  print_providers "S11 after-rev1";
  let m2 = Pwlog.mark () in
  let r2 =
    on_reverse "vcs.reload"
      (jp
         "{\"pluginID\":\"shared\",\"vcsProviders\":[{\"id\":\"vcs3\"}],\"vcsDefault\":\"vcs3\"}")
  in
  print_log m2;
  (match r2 with
   | Ok v -> p2 "S11 rev2 ok " (jstr v)
   | Error e -> p2 "S11 rev2 err " e);
  let loaded =
    match (List.hd w.plugins).loaded with Some l -> l | None -> assert false
  in
  p3 "S11 vcs default=" (opt_str loaded.Plugin_js.vcs_default)
    (" vcs=["
    ^ String.concat ","
        (List.map
           (fun (p : Plugin_js.callback_provider_info) -> p.provider_id)
           loaded.Plugin_js.vcs_providers)
    ^ "]");
  let m3 = Pwlog.mark () in
  let r3 = on_reverse "vcs.reload" (jp "{\"pluginID\":\"shared\"}") in
  print_log m3;
  (match r3 with
   | Ok v -> p2 "S11 rev3 ok " (jstr v)
   | Error e -> p2 "S11 rev3 err " e);
  p2 "S11 vcs still="
    (List.hd loaded.Plugin_js.vcs_providers).provider_id;
  let m4 = Pwlog.mark () in
  let r4 =
    on_reverse "worktree.reload"
      (jp
         "{\"pluginID\":\"shared\",\"worktreeProviders\":[{\"id\":\"wt1\"}],\"worktreeDefault\":\"wt1\"}")
  in
  print_log m4;
  (match r4 with
   | Ok v -> p2 "S11 rev4 ok " (jstr v)
   | Error e -> p2 "S11 rev4 err " e);
  p2 "S11 wt default=" (opt_str loaded.Plugin_js.worktree_default);
  let m5 = Pwlog.mark () in
  let r5 = on_reverse "unknown.method" (jp "{\"pluginID\":\"shared\"}") in
  print_log m5;
  (match r5 with
   | Ok v -> p2 "S11 rev5 ok " (jstr v)
   | Error e -> p2 "S11 rev5 err " e);
  let m6 = Pwlog.mark () in
  let r6 =
    on_reverse "artifact.reload"
      (jp "{\"pluginID\":\"ghost\",\"artifactProviders\":[{\"id\":\"gart\"}]}")
  in
  print_log m6;
  (match r6 with
   | Ok v -> p2 "S11 rev6 ok " (jstr v)
   | Error e -> p2 "S11 rev6 err " e);
  print_providers "S11 final"

let s12 () =
  Plugin_js.spawn_ok "fs/cfg1/plugin/alpha/server" 401;
  Plugin_js.load_ok "fs/cfg1/plugin/alpha/server" (jp "{\"id\":\"alpha\"}");
  Plugin_js.spawn_ok "fs/cfg1/plugin/zeta/index" 402;
  Plugin_js.load_ok "fs/cfg1/plugin/zeta/index" (jp "{\"id\":\"zeta\"}");
  let items =
    [ item_of "fs/cfg1/plugin/alpha" 0 []; item_of "fs/cfg1/plugin/zeta" 1 [] ]
  in
  let mark = Pwlog.mark () in
  let w = do_load items in
  print_wiring w mark;
  Plugin_wiring.retain w;
  p2 "S12 retained=" (bstr !(w.Plugin_wiring.retained));
  let m1 = Pwlog.mark () in
  Plugin_wiring.shutdown w;
  print_log m1;
  pline "S12 shutdown-retained done";
  let m2 = Pwlog.mark () in
  Plugin_wiring.dispose w;
  print_log m2;
  p2 "S12 retained after dispose=" (bstr !(w.Plugin_wiring.retained));
  Plugin_js.spawn_ok "fs/cfg1/plugin/alpha/server" 501;
  Plugin_js.load_ok "fs/cfg1/plugin/alpha/server" (jp "{\"id\":\"alpha\"}");
  Plugin_js.spawn_ok "fs/cfg1/plugin/zeta/index" 501;
  Plugin_js.load_ok "fs/cfg1/plugin/zeta/index" (jp "{\"id\":\"zeta\"}");
  let mark3 = Pwlog.mark () in
  let w2 = do_load items in
  print_wiring w2 mark3;
  let m4 = Pwlog.mark () in
  Plugin_wiring.shutdown w2;
  print_log m4;
  pline "S12 shutdown-dedup done"

let gen_blank id revision : Plugin_wiring.generation =
  { id; revision; source = None; features = None }

type resolve_step = { r_target : string; mutable r_used : bool; r_outcome : Plugin_wiring.load_outcome }

let resolve_steps : resolve_step list ref = ref []

let resolve_add target outcome =
  resolve_steps := !resolve_steps @ [ { r_target = target; r_used = false; r_outcome = outcome } ]

let resolve_load target =
  match List.find_opt (fun s -> s.r_target = target && not s.r_used) !resolve_steps with
  | Some step ->
      step.r_used <- true;
      step.r_outcome
  | None ->
      Plugin_wiring.Load_failed ("unscripted resolve load: " ^ target)

let add_op target = Plugin.Add { target; options = [] }
let remove_op target = Plugin.Remove target

let s13 () =
  resolve_add "pkgx" (Plugin_wiring.Loaded (gen_blank "px" "r2"));
  resolve_add "pkgy" (Plugin_wiring.Load_failed "py failed");
  resolve_add "pkgz" Plugin_wiring.Blocked;
  resolve_add "pkgw" Plugin_wiring.Pending;
  resolve_add "pkgx" (Plugin_wiring.Loaded (gen_blank "px" "r3"));
  let pre = [ gen_blank "a1" "r1"; gen_blank "b1" "r1"; gen_blank "opencode.core" "r1" ] in
  let post = [ gen_blank "c1" "r1"; gen_blank "a1" "r2" ] in
  let running =
    [
      ("pkgx", gen_blank "px" "r1");
      ("pkgy", gen_blank "py" "r1");
    ]
  in
  let ops =
    [
      remove_op "a1";
      remove_op "b1";
      add_op "pkgx";
      add_op "pkgy";
      add_op "pkgz";
      add_op "pkgw";
      add_op "a1";
      add_op "opencode.*";
      remove_op "*";
      add_op "c1";
      add_op "pkgx";
    ]
  in
  let res =
    Plugin_wiring.resolve ~pre ~post ~guarded:[ "b1" ] ~running ~load:resolve_load ops
  in
  pline "S13 resolve1";
  print_resolve res;
  let res2 =
    Plugin_wiring.resolve ~pre:[ gen_blank "a1" "r1" ]
      ~post:[ gen_blank "a1" "r2" ] ~guarded:[ "b1" ] ~running
      ~load:resolve_load []
  in
  pline "S13 resolve2";
  print_resolve res2;
  resolve_add "pkgq" (Plugin_wiring.Loaded (gen_blank "q1" "r1"));
  resolve_add "pkgq" (Plugin_wiring.Load_failed "q failed");
  resolve_add "pkgr" (Plugin_wiring.Load_failed "r failed");
  let res3 =
    Plugin_wiring.resolve ~pre:[ gen_blank "a1" "r1" ]
      ~post:[ gen_blank "a1" "r2" ] ~guarded:[ "b1" ] ~running
      ~load:resolve_load
      [ add_op "pkgq"; add_op "pkgq"; add_op "pkgr" ]
  in
  pline "S13 resolve3";
  print_resolve res3

type gen_step = { mutable g_used : bool; g_result : (string, string) result }

let gen_def_add id revision close_raises steps : string Plugin_wiring.generation_def =
  let queue = ref steps in
  {
    Plugin_wiring.def_id = id;
    def_revision = revision;
    def_load =
      (fun () ->
        match List.find_opt (fun s -> not s.g_used) !queue with
        | Some step ->
            step.g_used <- true;
            (match step.g_result with
             | Ok value ->
                 Pwlog.add ("genload " ^ id ^ " -> ok " ^ value);
                 Ok value
             | Error e ->
                 Pwlog.add ("genload " ^ id ^ " -> err " ^ e);
                 Error e)
        | None ->
            Pwlog.add ("genload " ^ id ^ " -> err unscripted gen load: " ^ id);
            Error ("unscripted gen load: " ^ id));
    def_close =
      (fun value ->
        Pwlog.add ("genclose " ^ id ^ " " ^ value ^ (if close_raises then " raised" else ""));
        if close_raises then failwith "close boom");
  }

let ok_step value = { g_used = false; g_result = Ok value }
let err_step e = { g_used = false; g_result = Error e }

let print_slots registry =
  List.iter
    (fun (slot : string Plugin_wiring.slot) ->
      pline
        ("slot def=" ^ slot.slot_def.def_id ^ "@" ^ slot.slot_def.def_revision
        ^ " value=" ^ opt_str slot.slot_value
        ^ " err=" ^ opt_str slot.slot_error
        ^ " failed_rev=" ^ bstr slot.slot_failed_revision))
    (Plugin_wiring.registry_slots registry)

let s14 () =
  let registry = Plugin_wiring.create_registry () in
  let d1 = gen_def_add "g1" "r1" false [ ok_step "v1"; ok_step "v2" ] in
  let d2 = gen_def_add "g2" "r1" false [ err_step "g2 boom" ] in
  let d2b = gen_def_add "g2" "r2" false [ ok_step "g2v2" ] in
  let d3 = gen_def_add "g1" "r2" false [ ok_step "v3" ] in
  let d4 = gen_def_add "g4" "r1" true [ ok_step "g4v" ] in
  let d5 = gen_def_add "g5" "r1" false [ ok_step "g5v"; ok_step "g5v-restored" ] in
  let d5b = gen_def_add "g5" "r2" false [ err_step "g5 r2 boom"; ok_step "g5v2" ] in
  let run label defs =
    let mark = Pwlog.mark () in
    let result = Plugin_wiring.activate registry defs in
    print_log mark;
    (match result with
     | Ok () -> pline (label ^ " ok")
     | Error e -> p2 (label ^ " err ") e);
    print_slots registry
  in
  run "S14.1" [ d1; d2 ];
  run "S14.2" [ d1; d2 ];
  run "S14.3" [ d1; d2b ];
  run "S14.4" [ d4; d1 ];
  run "S14.5" [ d4; d1 ];
  run "S14.6" [ d5 ];
  run "S14.7" [ d5b ];
  run "S14.8" [ d5b ];
  run "S14.9" [ d1; d3 ]

let s15 () =
  Plugin_js.spawn_ok "fs/cfg1/plugin/alpha/server" 601;
  Plugin_js.load_ok "fs/cfg1/plugin/alpha/server"
    (jp
       "{\"id\":\"alpha\",\"transforms\":{\"agent\":{\"agents\":[{\"id\":\"build\",\"mode\":\"primary\"}]}}}");
  Plugin_js.spawn_ok "fs/cfg1/plugin/zeta/index" 602;
  Plugin_js.load_ok "fs/cfg1/plugin/zeta/index"
    (jp "{\"id\":\"zeta\",\"transforms\":{\"command\":[{\"name\":\"zcmd\"}]}}");
  let mark = Pwlog.mark () in
  let w =
    do_load
      [ item_of "fs/cfg1/plugin/alpha" 0 []; item_of "fs/cfg1/plugin/zeta" 1 [] ]
  in
  pline "S15 loadA";
  print_wiring w mark;
  print_events w;
  Plugin_js.dispose_ok "zeta";
  Plugin_js.spawn_ok "fs/cfg1/plugin/epsilon/plugin" 603;
  Plugin_js.load_ok "fs/cfg1/plugin/epsilon/plugin" (jp "{\"id\":\"epsilon\"}");
  let m2 = Pwlog.mark () in
  let w2 =
    do_reload
      [ item_of "fs/cfg1/plugin/alpha" 0 []; item_of "fs/cfg1/plugin/epsilon" 1 [] ]
  in
  pline "S15 reloadB";
  print_wiring w2 m2;
  print_events w2;
  let m3 = Pwlog.mark () in
  let w3 =
    do_reload
      [ item_of "fs/cfg1/plugin/alpha" 0 []; item_of "fs/cfg1/plugin/epsilon" 1 [] ]
  in
  pline "S15 reloadB2";
  print_wiring w3 m3;
  Plugin_js.dispose_ok "alpha";
  Plugin_js.spawn_ok "fs/cfg1/plugin/zeta/index" 604;
  Plugin_js.load_err "fs/cfg1/plugin/zeta/index" "zeta fresh boom";
  let m4 = Pwlog.mark () in
  let w4 =
    do_reload
      [ item_of "fs/cfg1/plugin/zeta" 1 []; item_of "fs/cfg1/plugin/epsilon" 1 [] ]
  in
  pline "S15 reloadD";
  print_wiring w4 m4;
  print_events w4;
  Plugin_js.dispose_ok "epsilon";
  Plugin_js.spawn_ok "fs/cfg1/plugin/epsilon/plugin" 605;
  Plugin_js.load_err "fs/cfg1/plugin/epsilon/plugin" "epsilon fresh boom";
  let m5 = Pwlog.mark () in
  let w5 =
    do_reload
      [ item_of "fs/cfg1/plugin/epsilon" 1 (options_of (jp "{\"changed\":true}")) ]
  in
  pline "S15 reloadE";
  print_wiring w5 m5;
  print_events w5

let s16 () =
  Plugin_js.spawn_ok "fs/cfg1/plugin/alpha/server" 701;
  Plugin_js.load_ok "fs/cfg1/plugin/alpha/server"
    (jp "{\"id\":\"alpha\",\"rpcs\":[\"shared.rpc\",\"alpha.rpc\"]}");
  Plugin_js.spawn_ok "fs/cfg1/plugin/epsilon/plugin" 702;
  Plugin_js.load_ok "fs/cfg1/plugin/epsilon/plugin"
    (jp "{\"id\":\"epsilon\",\"rpcs\":[\"shared.rpc\",\"eps.rpc\"]}");
  Plugin_js.spawn_ok "fs/cfg1/plugin/zeta/index" 703;
  Plugin_js.load_ok "fs/cfg1/plugin/zeta/index"
    (jp "{\"id\":\"zeta\",\"rpcs\":[\"zeta.rpc\"]}");
  let mark = Pwlog.mark () in
  let w =
    do_load
      [
        item_of "fs/cfg1/plugin/alpha" 0 [];
        item_of "fs/cfg1/plugin/epsilon" 1 [];
        item_of "fs/cfg1/plugin/zeta" 1 [];
      ]
  in
  print_wiring w mark;
  let rpc w rpc_id =
    match Plugin_wiring.host_for_rpc w ~rpc_id with
    | Some host -> istr host.Plugin_js.pid
    | None -> "-"
  in
  p2 "S16 shared pid=" (rpc w "shared.rpc");
  p2 "S16 zeta pid=" (rpc w "zeta.rpc");
  p2 "S16 nope pid=" (rpc w "nope.rpc");
  with_host_down 0;
  p2 "S16 shared-after-alpha-down pid=" (rpc (wiring ()) "shared.rpc");
  with_host_down 2;
  p2 "S16 zeta-after-down pid=" (rpc (wiring ()) "zeta.rpc")

let s17 () =
  let case text =
    let m = Plugin_wiring.message_of_json (Json.Number text) in
    let back = Plugin_wiring.json_of_message m in
    pline ("S17 " ^ text ^ " -> " ^ msg_str m ^ " -> " ^ jstr back)
  in
  List.iter case
    [
      "5"; "-3"; "5.0"; "1e3"; "0x10"; "0o17"; "0b101"; "1_000";
      "9007199254740993"; "4611686018427387904"; "-4611686018427387904";
      "0.1"; "2.4703282292062327e-324"; "1e999"; "nan"; "inf";
      "0x1.00000000000008p0"; "1_0.5_0"; ""; "abc"; "12e"; "+7"; "007";
    ];
  let gcase text =
    match float_of_string_opt text with
    | Some f ->
        pline
          ("S17g " ^ text ^ " -> " ^ hex64_of_float f ^ ":"
          ^ Printf.sprintf "%g" f)
    | None -> pline ("S17g " ^ text ^ " -> none")
  in
  List.iter gcase
    [
      "999999.5"; "0.000099999999"; "-0"; "1e21"; "123456789";
      "0.0000123456789"; "5e-324"; "1.7976931348623157e308"; "inf"; "-inf";
      "nan"; "-nan"; "2.5"; "100000"; "1000000"; "0.0001"; "0.00001";
      "3.14159265358979"; "1.5e-7";
    ];
  let nested =
    jp "{\"a\":[1,2.5,\"x\\n\\\"y\",true,null],\"b\":{\"c\":-0.0}}"
  in
  let m = Plugin_wiring.message_of_json nested in
  p2 "S17 nested " (msg_str m);
  p2 "S17 nested back " (jstr (Plugin_wiring.json_of_message m));
  p2 "S17 md5 abc=" (Digest.to_hex (Digest.string "abc"));
  p2 "S17 md5 empty=" (Digest.to_hex (Digest.string ""));
  p2 "S17 b64 hi=" (Catalog_fetch.base64_encode "hi");
  p2 "S17 b64 long="
    (Catalog_fetch.base64_encode "hello world, this is a longer string!")

let s18 () =
  let case label text =
    let content, output = Plugin_wiring.normalize_result (jp text) in
    pline
      (label ^ " content=" ^ content_str content ^ " output="
      ^ (match output with Some v -> msg_str v | None -> "-"))
  in
  case "S18.1" "\"text\"";
  case "S18.2" "42";
  case "S18.3" "true";
  case "S18.4" "null";
  case "S18.5" "[1,2]";
  case "S18.6" "{\"output\":{\"a\":1}}";
  case "S18.7" "{\"output\":null}";
  case "S18.8" "{\"content\":\"str\"}";
  case "S18.9"
    "{\"content\":[{\"type\":\"text\",\"text\":\"t\"},{\"type\":\"file\",\"uri\":\"u\",\"mime\":\"m\"},{\"type\":\"file\",\"uri\":\"u\"},{\"type\":\"text\"},{\"type\":\"other\",\"text\":\"x\"},42]}";
  case "S18.10" "{\"content\":42}";
  case "S18.11" "{\"other\":1}";
  case "S18.12" "{\"output\":\"o\",\"content\":\"c\"}";
  case "S18.13" "{\"content\":[]}";
  case "S18.14"
    "{\"output\":[1,\"x\"],\"content\":[{\"type\":\"file\",\"uri\":\"u\",\"mime\":\"m\",\"name\":\"n\"}]}"

let s19 () =
  let pkg_item = item_of "pkg-one" 1 [] in
  let inst =
    Plugin_wiring.installed pkg_item ~directory:"fs/pkgdir" ~name:(Some "pkg-one")
  in
  let mark = Pwlog.mark () in
  let w = do_load [ inst ] in
  pline "S19 load-pkg";
  print_wiring w mark;
  let alpha_item = item_of "alpha-pkg" 1 [] in
  let inst2 =
    Plugin_wiring.installed alpha_item ~directory:"fs/cfg1/plugin/alpha"
      ~name:(Some "alpha-pkg")
  in
  Plugin_js.spawn_ok "fs/cfg1/plugin/alpha/server" 801;
  Plugin_js.load_ok "fs/cfg1/plugin/alpha/server" (jp "{\"id\":\"alpha\"}");
  let mark2 = Pwlog.mark () in
  let w2 = do_load [ inst2 ] in
  pline "S19 load-alpha-pkg";
  print_wiring w2 mark2

let () =
  setup_fs ();
  Plugin_js.reverse_observer := note_reverse;
  s01 ();
  s02 ();
  s03 ();
  s04 ();
  s05 ();
  s06 ();
  s07 ();
  s08 ();
  s09 ();
  s10 ();
  s11 ();
  s12 ();
  s13 ();
  s14 ();
  s15 ();
  s16 ();
  s17 ();
  s18 ();
  s19 ();
  flush stdout
