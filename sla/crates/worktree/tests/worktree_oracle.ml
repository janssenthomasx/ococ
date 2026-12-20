(* Differential oracle for the worktree crate. Runs the
   real lib/worktree.ml (with real lib/json.ml and the
   mirror Sqlite_store stub) against real temp directories,
   a fake `git` first on PATH, real bash start commands
   and scripted strategy/settings closures. Prints the
   same canonical lines as worktree_harness.sla. *)

open Worktree

let root = "/tmp/wt_oracle_root"
let rp rel = root ^ "/" ^ rel

let replace_all s from repl =
  let n = String.length s and m = String.length from in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    if !i + m <= n && String.sub s !i m = from then (
      Buffer.add_string buf repl;
      i := !i + m)
    else (
      Buffer.add_char buf s.[!i];
      incr i)
  done;
  Buffer.contents buf

let norm s = replace_all s root "@R@"
let line s = print_endline (norm s)
let bool_str b = if b then "true" else "false"
let opt_str = function Some v -> "some:" ^ v | None -> "none"

let force_str e =
  match error_force_required e with
  | Some b -> bool_str b
  | None -> "none"

let err_show e =
  "tag=" ^ error_tag e ^ " msg=" ^ error_message e ^ " force=" ^ force_str e

let print_err label e =
  line
    ("E " ^ label ^ " " ^ err_show e ^ " json=" ^ Json.to_string (error_to_json e))

let print_res_info label = function
  | Ok (info : info) -> line ("R " ^ label ^ " ok dir=" ^ info.directory)
  | Error e -> line ("R " ^ label ^ " err " ^ err_show e)

let print_res_unit label = function
  | Ok () -> line ("R " ^ label ^ " ok")
  | Error e -> line ("R " ^ label ^ " err " ^ err_show e)

let print_res_str label = function
  | Ok v -> line ("R " ^ label ^ " ok " ^ v)
  | Error e -> line ("R " ^ label ^ " err " ^ err_show e)

let exn_show = function
  | Failure msg -> "Failure:" ^ msg
  | Unix.Unix_error (Unix.ENOTDIR, fn, arg) ->
      "Unix_error:ENOTDIR:" ^ fn ^ ":" ^ arg
  | Unix.Unix_error (e, fn, arg) ->
      "Unix_error:" ^ Unix.error_message e ^ ":" ^ fn ^ ":" ^ arg
  | e -> "Other:" ^ Printexc.to_string e

let run_exn label f =
  match f () with
  | () -> line ("X " ^ label ^ " none")
  | exception e -> line ("X " ^ label ^ " " ^ exn_show e)

(* ---- fake git scenario / log ---- *)

let scenario_path = root ^ "/git_scenario.tsv"
let git_log_path = root ^ "/git_log.txt"

let escape s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\n' -> Buffer.add_string buf "\\n"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\\' -> Buffer.add_string buf "\\\\"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let add_rule ~cwd ~args ~code ~stdout ~stderr ~mkdir ~rmdir =
  let key = cwd ^ "|" ^ String.concat " " args in
  let oc = open_out_gen [ Open_append; Open_creat ] 0o644 scenario_path in
  output_string oc
    (String.concat "\t"
       [ key; string_of_int code; escape stdout; escape stderr; escape mkdir; escape rmdir ]
    ^ "\n");
  close_out oc

let rule_discover dir top common =
  add_rule ~cwd:dir
    ~args:[ "rev-parse"; "--show-toplevel"; "--git-common-dir" ]
    ~code:0 ~stdout:(top ^ "\n" ^ common ^ "\n") ~stderr:"" ~mkdir:""
    ~rmdir:""

let read_file_lines path =
  try
    let ic = open_in path in
    let rec go acc =
      match input_line ic with
      | l -> go (l :: acc)
      | exception End_of_file ->
          close_in ic;
          List.rev acc
    in
    go []
  with _ -> []

let drain_git_log label =
  let entries = read_file_lines git_log_path in
  (try Sys.remove git_log_path with _ -> ());
  line ("LOG " ^ label ^ " count=" ^ string_of_int (List.length entries));
  List.iter (fun e -> line ("LOG " ^ label ^ " " ^ e)) entries

let drain_ref_log label entries_ref =
  let entries = List.rev !entries_ref in
  entries_ref := [];
  line ("LOG " ^ label ^ " count=" ^ string_of_int (List.length entries));
  List.iter (fun e -> line ("LOG " ^ label ^ " " ^ e)) entries

(* ---- scripted strategies / settings ---- *)

let strat_log = ref []
let settings_log = ref []
let updated_log = ref []

type create_outcome =
  | Create_ok of string * bool (* directory, mkdir first *)
  | Create_err of error

type strat_script = {
  id : string;
  create_q : create_outcome list ref;
  remove_q : (unit, error) result list ref;
  list_q : (list_entry list, error) result list ref;
}

let make_strategy (script : strat_script) : strategy =
  {
    id = script.id;
    create =
      (fun ~source_directory ~directory ~branch ->
        strat_log :=
          ("create " ^ script.id ^ " src=" ^ source_directory ^ " dir="
           ^ directory ^ " branch=" ^ opt_str branch)
          :: !strat_log;
        match !(script.create_q) with
        | [] -> Error (Operation { message = "unscripted strategy call"; force_required = None })
        | outcome :: rest ->
            script.create_q := rest;
            (match outcome with
             | Create_ok (dir, mkdir) ->
                 if mkdir then mkdir_p dir;
                 Ok { directory = dir }
             | Create_err e -> Error e));
    remove =
      (fun ~directory ~force ->
        strat_log :=
          ("remove " ^ script.id ^ " dir=" ^ directory ^ " force="
           ^ bool_str force)
          :: !strat_log;
        match !(script.remove_q) with
        | [] -> Error (Operation { message = "unscripted strategy call"; force_required = None })
        | outcome :: rest ->
            script.remove_q := rest;
            outcome);
    list =
      (fun directory ->
        strat_log := ("list " ^ script.id ^ " dir=" ^ directory) :: !strat_log;
        match !(script.list_q) with
        | [] -> Error (Operation { message = "unscripted strategy call"; force_required = None })
        | outcome :: rest ->
            script.list_q := rest;
            outcome);
  }

let settings_scripts : (string * (settings, error) result) list ref = ref []

let load_settings worktree =
  settings_log := worktree :: !settings_log;
  match List.assoc_opt worktree !settings_scripts with
  | Some res -> res
  | None ->
      Error (Operation { message = "unscripted load_settings"; force_required = None })

let script_settings ~key ~directory ~strategies ~selected =
  settings_scripts :=
    ( key,
      Ok { directory; strategies; selected } )
    :: !settings_scripts

let script_settings_err ~key e =
  settings_scripts := (key, Error e) :: !settings_scripts

let make_service store ~local =
  {
    store;
    local;
    load_settings;
    on_updated = (fun pid -> updated_log := pid :: !updated_log);
  }

(* ---- world reset ---- *)

let reset_world () =
  remove_recursive root;
  mkdir_p root;
  Unix.chdir root;
  strat_log := [];
  settings_log := [];
  updated_log := [];
  settings_scripts := []

let mk_dir path = mkdir_p path

let mk_file path =
  mkdir_p (Filename.dirname path);
  let oc = open_out path in
  close_out oc

let mk_link link target =
  mkdir_p (Filename.dirname link);
  Unix.symlink target link

let entries_show entries =
  "["
  ^ String.concat ","
      (List.map
         (fun (e : directory_entry) -> e.directory ^ ":" ^ opt_str e.strategy)
         entries)
  ^ "]"

let print_store store label pid =
  match store_list store ~project_id:pid with
  | entries -> line ("S " ^ label ^ " " ^ entries_show entries)
  | exception e -> line ("X " ^ label ^ " " ^ exn_show e)

let seed_row store pid dir strategy =
  ignore (store_create_row store ~project_id:pid ~directory:dir ?strategy ~replace:true ())

(* ---- section A: errors ---- *)

let sec_a () =
  print_err "a0" (Project_not_found "p1");
  print_err "a1"
    (Source_directory_not_found { project_id = "p1"; directory = Some "/x/y" });
  print_err "a2"
    (Source_directory_not_found { project_id = "p1"; directory = None });
  print_err "a3" (Destination_exists "/d");
  print_err "a4" (Directory_unavailable "/d");
  print_err "a5" (Invalid_directory "/d");
  print_err "a6" (Strategy_unavailable "gitx");
  print_err "a7" (Operation { message = "boom"; force_required = Some true });
  print_err "a8" (Operation { message = "boom2"; force_required = Some false });
  print_err "a9" (Operation { message = "boom3"; force_required = None });
  print_err "a10"
    (Git_worktree
       { operation = `Create; directory = Some "/d"; message = "git fail"; force_required = false });
  print_err "a11"
    (Git_worktree
       { operation = `Remove; directory = Some "/d"; message = "dirty!"; force_required = true });
  print_err "a12"
    (Git_worktree
       { operation = `List; directory = None; message = "list fail"; force_required = false })

(* ---- section B: json ---- *)

let parse_json s =
  match Json.parse s with Ok v -> v | Error _ -> Json.Null

let print_create_input label = function
  | Ok (input : create_input) ->
      line
        ("CI " ^ label ^ " ok pid=" ^ input.project_id ^ " from="
         ^ opt_str input.from ^ " branch=" ^ opt_str input.branch ^ " dir="
         ^ opt_str input.directory ^ " name=" ^ opt_str input.name)
  | Error e -> line ("CI " ^ label ^ " err " ^ e)

let print_remove_input label = function
  | Ok (input : remove_input) ->
      line
        ("RI " ^ label ^ " ok pid=" ^ input.project_id ^ " dir="
         ^ input.directory ^ " force=" ^ bool_str input.force)
  | Error e -> line ("RI " ^ label ^ " err " ^ e)

let sec_b () =
  print_create_input "b1"
    (create_input_of_json
       (parse_json
          "{\"projectID\":\"p1\",\"from\":\"/src\",\"branch\":\"  feat  \",\"directory\":\"/dir\",\"name\":\"nm\"}"));
  print_create_input "b2"
    (create_input_of_json (parse_json "{\"projectID\":\"p1\",\"branch\":\"   \"}"));
  print_create_input "b3"
    (create_input_of_json
       (parse_json "{\"projectID\":\"p1\",\"branch\":5,\"from\":true,\"name\":null}"));
  print_create_input "b4" (create_input_of_json (parse_json "{\"from\":\"/x\"}"));
  print_create_input "b5"
    (create_input_of_json (parse_json "{\"projectID\":7}"));
  print_create_input "b6" (create_input_of_json (parse_json "[1,2]"));
  print_create_input "b7"
    (create_input_of_json
       (Json.Object
          [ ("projectID", Json.String "p1"); ("projectID", Json.String "p2") ]));
  print_remove_input "b8"
    (remove_input_of_json
       (parse_json "{\"projectID\":\"p1\",\"directory\":\"/d\",\"force\":true}"));
  print_remove_input "b9"
    (remove_input_of_json
       (parse_json "{\"projectID\":\"p1\",\"directory\":\"/d\"}"));
  print_remove_input "b10"
    (remove_input_of_json
       (parse_json "{\"projectID\":\"p1\",\"directory\":\"/d\",\"force\":\"yes\"}"));
  print_remove_input "b11"
    (remove_input_of_json (parse_json "{\"projectID\":\"p1\"}"));
  print_remove_input "b12"
    (remove_input_of_json (parse_json "{\"directory\":\"/d\"}"));
  line ("J b13a " ^ Json.to_string (info_to_json { directory = "/d" }));
  line
    ("J b13b "
    ^ Json.to_string
        (directory_entry_to_json { directory = "/d"; strategy = Some "git" }));
  line
    ("J b13c "
    ^ Json.to_string (directory_entry_to_json { directory = "/d"; strategy = None }));
  line
    ("J b13d "
    ^ Json.to_string
        (list_to_json
           [
             { directory = "/a"; strategy = Some "git" };
             { directory = "/b"; strategy = None };
           ]));
  line ("J b13e " ^ Json.to_string (list_to_json []));
  line ("J b14a " ^ Json.to_string (event_updated_json ~project_id:"p1"));
  line
    ("J b14b "
    ^ Json.to_string
        (event_resolved_json ~project_id:"p1" ~directory:"/d" ~previous:"old" ()));
  line
    ("J b14c "
    ^ Json.to_string
        (event_resolved_json ~project_id:"p1" ~directory:"/d" ~previous:"old"
           ~adopted:[ "a"; "b" ] ()));
  line
    ("J b14d "
    ^ Json.to_string
        (event_resolved_json ~project_id:"p1" ~directory:"/d" ~previous:"old"
           ~adopted:[] ()));
  line ("J b14e " ^ Json.to_string (event_ready_json ~name:"nm" ()));
  line
    ("J b14f " ^ Json.to_string (event_ready_json ~name:"nm" ~branch:"feat" ()));
  line ("J b14g " ^ Json.to_string (event_failed_json ~message:"oops"));
  let cd label json =
    line ("CD " ^ label ^ " " ^ opt_str (config_directory ~primary_checkout:"/prim" json))
  in
  cd "b15a" (parse_json "{\"directory\":\" /abs \"}");
  cd "b15b" (parse_json "{\"directory\":\"rel/sub\"}");
  cd "b15c" (parse_json "{\"directory\":\"  \"}");
  cd "b15d" (parse_json "{\"directory\":5}");
  cd "b15e" (parse_json "{}");
  cd "b15f" (parse_json "{\"directory\":\"C:/win\"}");
  cd "b15g" (parse_json "{\"directory\":\"C:\\\\win\"}");
  cd "b15h" (parse_json "{\"directory\":\"C:win\"}");
  line ("SID b16a " ^ opt_str (strategy_id_of_string " git "));
  line ("SID b16b " ^ opt_str (strategy_id_of_string "   "));
  line ("SID b16c " ^ opt_str (strategy_id_of_string ""));
  line ("SID b16d " ^ opt_str (strategy_id_of_string "a b"));
  line ("T b17a [" ^ trim " \t\r\n x y \n" ^ "]");
  let abs_cases = [ ""; "/"; "a"; "C:/"; "C:\\"; "C:"; "ab:/x"; "/a" ] in
  List.iteri
    (fun i c -> line ("ABS b17 " ^ string_of_int i ^ " " ^ bool_str (is_absolute c)))
    abs_cases

(* ---- section C: slug ---- *)

let sec_c () =
  line ("SLUG adj " ^ String.concat "," (Array.to_list slug_adjectives));
  line ("SLUG noun " ^ String.concat "," (Array.to_list slug_nouns));
  let cases =
    [
      "Hello World!";
      "  --Foo__Bar--  ";
      "";
      "!!!";
      "a/b/c";
      "123 abc";
      "a--b";
      "-a-";
      "MiXeD123";
    ]
  in
  List.iteri
    (fun i c -> line ("SLUGIFY c2 " ^ string_of_int i ^ " [" ^ slugify c ^ "]"))
    cases;
  for j = 0 to 2 do
    line ("SLUGCREATE c3 " ^ string_of_int j ^ " " ^ slug_create ())
  done;
  line ("NAME c4a " ^ worktree_name_of_input "My Feature");
  line ("NAME c4b " ^ worktree_name_of_input "");
  line ("NAME c4c " ^ worktree_name_of_input "!!!");
  line ("NAME c4d " ^ worktree_name_of_input "  spaced name ")

(* ---- section D: filesystem ---- *)

let print_fs label path =
  line
    ("FS " ^ label ^ " is_dir=" ^ bool_str (is_dir path) ^ " exists="
     ^ bool_str (exists path))

let sec_d () =
  reset_world ();
  mk_dir (rp "a/b");
  mk_dir (rp "a/c");
  mk_file (rp "a/f.txt");
  mk_file (rp "top.txt");
  mk_link (rp "linkdir") (rp "a");
  mk_link (rp "broken") (rp "nope");
  mk_link (rp "linkfile") (rp "top.txt");
  print_fs "d1a" (rp "a");
  print_fs "d1b" (rp "a/f.txt");
  print_fs "d1c" (rp "linkdir");
  print_fs "d1d" (rp "broken");
  print_fs "d1e" (rp "linkfile");
  print_fs "d1f" (rp "missing");
  print_fs "d1g" ".";
  print_fs "d1h" root;
  print_fs "d1i" "/";
  print_res_str "d2a" (canonical (rp "a"));
  print_res_str "d2b" (canonical (rp "linkdir"));
  print_res_str "d2c" (canonical (rp "a/f.txt"));
  print_res_str "d2d" (canonical (rp "missing"));
  print_res_str "d2e" (canonical (rp "broken"));
  print_res_str "d2f" (canonical (rp "linkfile"));
  print_res_str "d2g" (canonical (rp "linkdir/b"));
  print_res_str "d2h" (canonical "a/c");
  print_res_str "d2i" (canonical "a/../a/b");
  run_exn "d3a" (fun () -> mkdir_p (rp "x/y/z"));
  print_fs "d3b" (rp "x/y/z");
  run_exn "d3c" (fun () -> mkdir_p (rp "x"));
  run_exn "d3d" (fun () -> mkdir_p "/");
  run_exn "d3e" (fun () -> mkdir_p "");
  run_exn "d3f" (fun () -> mkdir_p "rel/sub");
  print_fs "d3g" (rp "rel/sub");
  print_res_str "d3h" (canonical "rel/sub");
  remove_recursive (rp "a");
  print_fs "d4a" (rp "a");
  print_fs "d4b" (rp "a/b");
  print_fs "d4c" (rp "a/f.txt");
  print_fs "d4d" (rp "linkdir");
  remove_recursive (rp "linkdir");
  print_fs "d4e" (rp "linkdir");
  remove_recursive (rp "missing");
  print_fs "d4f" (rp "missing");
  remove_recursive (rp "top.txt");
  print_fs "d4g" (rp "top.txt");
  print_fs "d4h" (rp "linkfile");
  mk_file (rp "blocker");
  run_exn "d5a" (fun () -> mkdir_p (rp "blocker/sub"));
  run_exn "d5b" (fun () -> mkdir_p (rp "blocker"));
  run_exn "d5c" (fun () -> mkdir_p (rp "blocker/sub/deep"))

(* ---- sections E/F: store ---- *)

let print_create_row store label pid dir strategy replace =
  match store_create_row store ~project_id:pid ~directory:dir ?strategy ~replace () with
  | r -> line ("CR " ^ label ^ " " ^ bool_str r)
  | exception e -> line ("X " ^ label ^ " " ^ exn_show e)

let print_find store label pid dir =
  match store_find store ~project_id:pid ~directory:dir with
  | Some e -> line ("FIND " ^ label ^ " some " ^ e.directory ^ ":" ^ opt_str e.strategy)
  | None -> line ("FIND " ^ label ^ " none")
  | exception e -> line ("X " ^ label ^ " " ^ exn_show e)

let print_remove_row store label pid dir =
  match store_remove_row store ~project_id:pid ~directory:dir with
  | r -> line ("RR " ^ label ^ " " ^ bool_str r)
  | exception e -> line ("X " ^ label ^ " " ^ exn_show e)

let run_txn store kind label dir_a dir_b =
  let body =
    match kind with
    | 0 -> fun () -> ignore (store_create_row store ~project_id:"p1" ~directory:dir_a ~strategy:"s1" ~replace:true ())
    | 1 ->
        fun () ->
          ignore (store_create_row store ~project_id:"p1" ~directory:dir_a ~strategy:"s1" ~replace:true ());
          failwith "scripted boom"
    | 2 -> fun () -> failwith "scripted boom"
    | _ ->
        fun () ->
          ignore (store_create_row store ~project_id:"p1" ~directory:dir_a ~strategy:"s1" ~replace:true ());
          store_transaction store (fun () ->
              ignore (store_create_row store ~project_id:"p1" ~directory:dir_b ~strategy:"s1" ~replace:true ());
              failwith "scripted boom")
  in
  run_exn label (fun () -> store_transaction store body)

let sec_e () =
  reset_world ();
  let store = store_create () in
  print_create_row store "e1a" "p1" (rp "d1") None false;
  print_create_row store "e1b" "p1" (rp "d2") (Some "s1") false;
  print_create_row store "e1c" "p1" (rp "d3") None false;
  print_create_row store "e1d" "p2" (rp "d1") (Some "s2") false;
  print_store store "e1e" "p1";
  print_store store "e1f" "p2";
  print_find store "e1g" "p1" (rp "d2");
  print_find store "e1h" "p1" (rp "nope");
  print_find store "e1i" "p2" (rp "d2");
  print_create_row store "e2a" "p1" (rp "d1") (Some "sX") false;
  print_store store "e2b" "p1";
  print_create_row store "e2c" "p1" (rp "d1") (Some "sY") false;
  print_create_row store "e2d" "p1" (rp "d1") None false;
  print_create_row store "e2e" "p1" (rp "d1") None true;
  print_store store "e2f" "p1";
  print_create_row store "e2g" "p1" (rp "d1") (Some "sZ") true;
  print_store store "e2h" "p1";
  print_remove_row store "e3a" "p1" (rp "d2");
  print_remove_row store "e3b" "p1" (rp "d2");
  print_store store "e3c" "p1";
  run_txn store 1 "e4a" (rp "tx1") (rp "tx1b");
  print_find store "e4b" "p1" (rp "tx1");
  run_txn store 0 "e4c" (rp "tx2") (rp "tx2b");
  print_find store "e4d" "p1" (rp "tx2");
  run_txn store 2 "e4e" (rp "tx3") (rp "tx3b");
  run_txn store 3 "e4f" (rp "txA") (rp "txB");
  print_find store "e4g" "p1" (rp "txA");
  print_find store "e4h" "p1" (rp "txB")

let sec_f () =
  reset_world ();
  let db = Sqlite_store.create () in
  let store = store_create_sqlite db in
  print_create_row store "f1a" "p1" (rp "d1") None false;
  print_create_row store "f1b" "p1" (rp "d2") (Some "s1") false;
  print_create_row store "f1c" "p1" (rp "d3") None false;
  print_store store "f1d" "p1";
  print_create_row store "f2a" "p1" (rp "d1") (Some "sX") false;
  print_create_row store "f2b" "p1" (rp "d1") (Some "sY") false;
  print_create_row store "f2c" "p1" (rp "d1") None true;
  print_store store "f2d" "p1";
  print_create_row store "f3a" "p1" "rel/dir" (Some "s1") false;
  print_find store "f3b" "p1" "rel";
  print_remove_row store "f3c" "p1" "rel";
  print_store store "f3d" "p1";
  print_create_row store "f4a" "p1" "C:/win" None false;
  print_create_row store "f4b" "p1" "C:\\win" None false;
  print_store store "f4c" "p1";
  Sqlite_store.inject_fail db ~op:"list" ~msg:"db gone" ~skip:0;
  print_store store "f5a" "p1";
  Sqlite_store.inject_fail db ~op:"create" ~msg:"insert failed" ~skip:0;
  print_create_row store "f5b" "p1" (rp "d9") None false;
  print_find store "f5c" "p1" (rp "d9");
  Sqlite_store.inject_fail db ~op:"find" ~msg:"find failed" ~skip:0;
  print_find store "f5d" "p1" (rp "d1");
  Sqlite_store.inject_fail db ~op:"remove" ~msg:"delete failed" ~skip:0;
  print_remove_row store "f5e" "p1" (rp "d1");
  print_find store "f5f" "p1" (rp "d1");
  run_txn store 0 "f6a" (rp "tx1") (rp "tx1b");
  print_find store "f6b" "p1" (rp "tx1");
  run_txn store 1 "f6c" (rp "tx2") (rp "tx2b");
  print_find store "f6d" "p1" (rp "tx2");
  run_txn store 3 "f6e" (rp "txA") (rp "txB");
  print_find store "f6f" "p1" (rp "txA");
  print_find store "f6g" "p1" (rp "txB");
  Sqlite_store.inject_fail db ~op:"transaction" ~msg:"begin failed" ~skip:0;
  run_txn store 0 "f6h" (rp "tx9") (rp "tx9b");
  print_find store "f6i" "p1" (rp "tx9");
  reset_world ();
  let db2 = Sqlite_store.create () in
  let store2 = store_create_sqlite db2 in
  print_create_row store2 "f7a" "p1" (rp "d1") None false;
  print_create_row store2 "f7b" "p1" (rp "d2") None false;
  print_create_row store2 "f7c" "p1" (rp "d1") (Some "s1") false;
  print_store store2 "f7d" "p1"

(* ---- section G: git strategy ---- *)

let print_git_err label operation directory stdout stderr =
  print_err label (git_worktree_error ~operation ~directory ~stdout ~stderr)

let print_list_entries label = function
  | Ok entries ->
      line
        ("LE " ^ label ^ " ok ["
        ^ String.concat ","
            (List.map
               (fun (e : list_entry) ->
                 e.directory ^ ":" ^ (match e.kind with `Root -> "Root" | `Worktree -> "Worktree"))
               entries)
        ^ "]")
  | Error e -> line ("LE " ^ label ^ " err " ^ err_show e)

let git_add_rule ~top ~dir ~refname ~code ~stderr ~mkdir_it =
  add_rule ~cwd:top
    ~args:[ "worktree"; "add"; "--detach"; "--"; dir; refname ]
    ~code ~stdout:"" ~stderr ~mkdir:(if mkdir_it then dir else "") ~rmdir:""

let sec_g () =
  reset_world ();
  print_git_err "g1a" `Remove (Some "/d") "" "fatal: x contains modified or untracked files, use --force";
  print_git_err "g1b" `Remove (Some "/d") "out dirty" "";
  print_git_err "g1c" `Remove (Some "/d") "" "";
  print_git_err "g1d" `Create (Some "/d") "" "is dirty";
  print_git_err "g1e" `List None "" "IS DIRTY";
  print_git_err "g1f" `Remove (Some "/d") "  padded out  " "  ";
  mk_dir (rp "repo/.git");
  rule_discover (rp "repo") (rp "repo") ".git";
  git_add_rule ~top:(rp "repo") ~dir:(rp "wts/w1") ~refname:"HEAD" ~code:0 ~stderr:"" ~mkdir_it:true;
  rule_discover (rp "wts/w1") (rp "wts/w1") (rp "repo/.git");
  print_res_info "g2" (git_strategy.create ~source_directory:(rp "repo") ~directory:(rp "wts/w1") ~branch:None);
  drain_git_log "g2";
  git_add_rule ~top:(rp "repo") ~dir:(rp "wts/w2") ~refname:"feat" ~code:0 ~stderr:"" ~mkdir_it:true;
  rule_discover (rp "wts/w2") (rp "wts/w2") (rp "repo/.git");
  print_res_info "g3" (git_strategy.create ~source_directory:(rp "repo") ~directory:(rp "wts/w2") ~branch:(Some "feat"));
  drain_git_log "g3";
  git_add_rule ~top:(rp "repo") ~dir:(rp "wts/w3") ~refname:"HEAD" ~code:128 ~stderr:"fatal: already exists\n" ~mkdir_it:false;
  print_res_info "g4" (git_strategy.create ~source_directory:(rp "repo") ~directory:(rp "wts/w3") ~branch:None);
  drain_git_log "g4";
  print_res_info "g5" (git_strategy.create ~source_directory:(rp "plain") ~directory:(rp "wts/w4") ~branch:None);
  drain_git_log "g5";
  git_add_rule ~top:(rp "repo") ~dir:(rp "wts/w5") ~refname:"HEAD" ~code:0 ~stderr:"" ~mkdir_it:false;
  print_res_info "g6" (git_strategy.create ~source_directory:(rp "repo") ~directory:(rp "wts/w5") ~branch:None);
  drain_git_log "g6";
  git_add_rule ~top:(rp "repo") ~dir:(rp "wts/w6") ~refname:"HEAD" ~code:0 ~stderr:"" ~mkdir_it:false;
  rule_discover (rp "wts/w6") (rp "wts/w6") (rp "repo/.git");
  print_res_info "g7" (git_strategy.create ~source_directory:(rp "repo") ~directory:(rp "wts/w6") ~branch:None);
  drain_git_log "g7";
  add_rule ~cwd:(rp "oneline") ~args:[ "rev-parse"; "--show-toplevel"; "--git-common-dir" ] ~code:0 ~stdout:(rp "oneline" ^ "\n") ~stderr:"" ~mkdir:"" ~rmdir:"";
  print_res_info "g8" (git_strategy.create ~source_directory:(rp "oneline") ~directory:(rp "wts/w7") ~branch:None);
  drain_git_log "g8";
  add_rule ~cwd:(rp "spaced") ~args:[ "rev-parse"; "--show-toplevel"; "--git-common-dir" ] ~code:0 ~stdout:("  " ^ rp "repo" ^ "  \n.git\nextra\n") ~stderr:"" ~mkdir:"" ~rmdir:"";
  git_add_rule ~top:(rp "repo") ~dir:(rp "wts/w8") ~refname:"HEAD" ~code:0 ~stderr:"" ~mkdir_it:true;
  rule_discover (rp "wts/w8") (rp "wts/w8") (rp "repo/.git");
  print_res_info "g9" (git_strategy.create ~source_directory:(rp "spaced") ~directory:(rp "wts/w8") ~branch:None);
  drain_git_log "g9";
  mk_dir (rp "wt1");
  rule_discover (rp "wt1") (rp "wt1") (rp "repo/.git");
  add_rule ~cwd:(rp "repo/.git") ~args:[ "worktree"; "remove"; rp "wt1" ] ~code:0 ~stdout:"" ~stderr:"" ~mkdir:"" ~rmdir:(rp "wt1");
  print_res_unit "g10a" (git_strategy.remove ~directory:(rp "wt1") ~force:false);
  drain_git_log "g10a";
  print_fs "g10b" (rp "wt1");
  mk_dir (rp "wt1");
  add_rule ~cwd:(rp "repo/.git") ~args:[ "worktree"; "remove"; "--force"; rp "wt1" ] ~code:0 ~stdout:"" ~stderr:"" ~mkdir:"" ~rmdir:(rp "wt1");
  print_res_unit "g10c" (git_strategy.remove ~directory:(rp "wt1") ~force:true);
  drain_git_log "g10c";
  mk_dir (rp "wt2");
  rule_discover (rp "wt2") (rp "wt2") (rp "repo/.git");
  add_rule ~cwd:(rp "repo/.git") ~args:[ "worktree"; "remove"; rp "wt2" ] ~code:128 ~stdout:"" ~stderr:"fatal: contains modified or untracked files" ~mkdir:"" ~rmdir:"";
  print_res_unit "g11a" (git_strategy.remove ~directory:(rp "wt2") ~force:false);
  drain_git_log "g11a";
  mk_dir (rp "wt3");
  rule_discover (rp "wt3") (rp "wt3") (rp "repo/.git");
  add_rule ~cwd:(rp "repo/.git") ~args:[ "worktree"; "remove"; rp "wt3" ] ~code:1 ~stdout:"worktree is dirty" ~stderr:"" ~mkdir:"" ~rmdir:"";
  print_res_unit "g11b" (git_strategy.remove ~directory:(rp "wt3") ~force:false);
  drain_git_log "g11b";
  mk_dir (rp "wt4");
  rule_discover (rp "wt4") (rp "wt4") (rp "repo/.git");
  add_rule ~cwd:(rp "repo/.git") ~args:[ "worktree"; "remove"; rp "wt4" ] ~code:1 ~stdout:"" ~stderr:"fatal: other" ~mkdir:"" ~rmdir:"";
  print_res_unit "g11c" (git_strategy.remove ~directory:(rp "wt4") ~force:false);
  drain_git_log "g11c";
  print_res_unit "g12" (git_strategy.remove ~directory:(rp "plain") ~force:false);
  drain_git_log "g12";
  mk_dir (rp "wt1");
  mk_dir (rp "repo/relwt");
  let porcelain =
    "worktree " ^ rp "repo" ^ "\nHEAD abc\nbranch refs/heads/main\n\nworktree "
    ^ rp "wt1" ^ "\nHEAD def\ndetached\n\nworktree " ^ rp "wtgone"
    ^ "\n\nworktree relwt\n"
  in
  add_rule ~cwd:(rp "repo") ~args:[ "worktree"; "list"; "--porcelain" ] ~code:0 ~stdout:porcelain ~stderr:"" ~mkdir:"" ~rmdir:"";
  print_list_entries "g13" (git_strategy.list (rp "repo"));
  drain_git_log "g13";
  mk_dir (rp "repo2/.git");
  rule_discover (rp "repo2") (rp "repo2") ".git";
  let porcelain3 =
    "worktree " ^ rp "repo2" ^ "\nworktree \nworktree  \nworktree " ^ rp "wt1" ^ "\n"
  in
  add_rule ~cwd:(rp "repo2") ~args:[ "worktree"; "list"; "--porcelain" ] ~code:0 ~stdout:porcelain3 ~stderr:"" ~mkdir:"" ~rmdir:"";
  print_list_entries "g14" (git_strategy.list (rp "repo2"));
  drain_git_log "g14";
  mk_dir (rp "repo3/.git");
  rule_discover (rp "repo3") (rp "repo3") ".git";
  add_rule ~cwd:(rp "repo3") ~args:[ "worktree"; "list"; "--porcelain" ] ~code:1 ~stdout:"" ~stderr:"fatal: not a git repo" ~mkdir:"" ~rmdir:"";
  print_list_entries "g15" (git_strategy.list (rp "repo3"));
  drain_git_log "g15";
  print_list_entries "g16" (git_strategy.list (rp "plain"));
  drain_git_log "g16"

(* ---- section H: service create ---- *)

let env_cmd_core =
  "printf '%s|%s|%s' \"$PWD\" \"$OPENCODE_WORKTREE_BASE\" \"$OPENCODE_WORKTREE_PATH\" > "
  ^ rp "start_env.txt"

let drain_start_log label cmd =
  let path = rp "start_env.txt" in
  if Sys.file_exists path then (
    let ic = open_in path in
    let content =
      let len = in_channel_length ic in
      let buf = Bytes.create len in
      really_input ic buf 0 len;
      Bytes.to_string buf
    in
    close_in ic;
    Sys.remove path;
    match String.split_on_char '|' content with
    | [ pwd; base; pth ] ->
        line ("LOG " ^ label ^ " count=1");
        line
          ("LOG " ^ label ^ " cmd=" ^ trim cmd ^ " cwd=" ^ pwd ^ " base=" ^ base
           ^ " path=" ^ pth)
    | _ -> line ("LOG " ^ label ^ " count=bad"))
  else line ("LOG " ^ label ^ " count=0")

let create_input ?from ?branch ?directory ?name () : create_input =
  { project_id = "p1"; from; branch; directory; name }

let sec_h () =
  reset_world ();
  mk_dir (rp "proj");
  mk_dir (rp "other");
  let store = store_create () in
  seed_row store "p1" (rp "proj") None;
  script_settings ~key:(rp "proj") ~directory:(rp "wts")
    ~strategies:[ ("git", git_strategy) ] ~selected:"git";
  let proj : project = { id = "p1"; worktree = rp "proj"; start_command = None } in
  let svc_not_local = make_service store ~local:false in
  let svc = make_service store ~local:true in
  print_res_info "h1" (create svc_not_local proj (create_input ~name:"n1" ()));
  drain_ref_log "h1" settings_log;
  settings_scripts := [];
  script_settings_err ~key:(rp "proj")
    (Operation { message = "settings boom"; force_required = None });
  print_res_info "h2" (create svc proj (create_input ~name:"n1" ()));
  drain_ref_log "h2" settings_log;
  settings_scripts := [];
  script_settings ~key:(rp "proj") ~directory:(rp "wts")
    ~strategies:[ ("git", git_strategy) ] ~selected:"ghost";
  print_res_info "h3" (create svc proj (create_input ~name:"n1" ()));
  settings_scripts := [];
  script_settings ~key:(rp "proj") ~directory:(rp "wts")
    ~strategies:[ ("git", git_strategy) ] ~selected:"git";
  print_res_info "h4a" (create svc proj (create_input ~from:(rp "other") ~name:"n1" ()));
  print_res_info "h4b" (create svc proj (create_input ~from:(rp "missing") ~name:"n1" ()));
  rule_discover (rp "proj") (rp "proj") ".git";
  git_add_rule ~top:(rp "proj") ~dir:(rp "wts/feat1") ~refname:"HEAD" ~code:0 ~stderr:"" ~mkdir_it:true;
  rule_discover (rp "wts/feat1") (rp "wts/feat1") (rp "proj/.git");
  print_res_info "h5" (create svc proj (create_input ~name:"feat1" ()));
  print_store store "h5b" "p1";
  drain_ref_log "h5c" updated_log;
  drain_git_log "h5d";
  git_add_rule ~top:(rp "proj") ~dir:(rp "wts/feat1-2") ~refname:"HEAD" ~code:0 ~stderr:"" ~mkdir_it:true;
  rule_discover (rp "wts/feat1-2") (rp "wts/feat1-2") (rp "proj/.git");
  print_res_info "h6" (create svc proj (create_input ~name:"feat1" ()));
  drain_git_log "h6b";
  List.iter
    (fun n -> mk_file (rp ("wts/" ^ n)))
    [ "full"; "full-2"; "full-3"; "full-4"; "full-5"; "full-6"; "full-7"; "full-8"; "full-9"; "full-10" ];
  print_res_info "h7" (create svc proj (create_input ~name:"full" ()));
  drain_git_log "h7b";
  let state = Random.get_state () in
  let expected_slug = slug_create () in
  Random.set_state state;
  let slug_dir = rp "wts" ^ "/" ^ expected_slug in
  git_add_rule ~top:(rp "proj") ~dir:slug_dir ~refname:"HEAD" ~code:0 ~stderr:"" ~mkdir_it:true;
  rule_discover slug_dir slug_dir (rp "proj/.git");
  print_res_info "h8" (create svc proj (create_input ()));
  drain_git_log "h8b";
  settings_scripts := [];
  let fake_script =
    { id = "fake"; create_q = ref []; remove_q = ref []; list_q = ref [] }
  in
  let fake = make_strategy fake_script in
  script_settings ~key:(rp "proj") ~directory:(rp "wts")
    ~strategies:[ ("fake", fake) ] ~selected:"fake";
  fake_script.create_q := [ Create_ok (rp "wts/made", true) ];
  print_res_info "h9" (create svc proj (create_input ~branch:"feat/x" ~name:"made" ()));
  drain_ref_log "h9b" strat_log;
  print_store store "h9c" "p1";
  fake_script.create_q := [ Create_err (Destination_exists (rp "wts/made")) ];
  print_res_info "h10" (create svc proj (create_input ~name:"made2" ()));
  fake_script.create_q :=
    [
      Create_err
        (Git_worktree
           {
             operation = `Remove;
             directory = Some (rp "wts/made");
             message = "git said no";
             force_required = true;
           });
    ];
  print_res_info "h11" (create svc proj (create_input ~name:"made3" ()));
  fake_script.create_q := [ Create_err (Directory_unavailable (rp "wts/made")) ];
  print_res_info "h12" (create svc proj (create_input ~name:"made4" ()));
  fake_script.create_q := [ Create_ok (rp "wts/ghost", false) ];
  print_res_info "h13" (create svc proj (create_input ~name:"ghost" ()));
  mk_dir (rp "realmade");
  mk_link (rp "linkmade") (rp "realmade");
  fake_script.create_q := [ Create_ok (rp "linkmade", false) ];
  print_res_info "h14" (create svc proj (create_input ~name:"linkmade" ()));
  print_store store "h14b" "p1";
  drain_ref_log "h14c" strat_log;
  drain_ref_log "h14d" updated_log;
  let proj_blank : project = { proj with start_command = Some "   " } in
  fake_script.create_q := [ Create_ok (rp "wts/st1", true) ];
  print_res_info "h15a" (create svc proj_blank (create_input ~name:"st1" ()));
  drain_start_log "h15a2" "   ";
  let env_cmd = "  " ^ env_cmd_core ^ "  " in
  let proj_env : project = { proj with start_command = Some env_cmd } in
  fake_script.create_q := [ Create_ok (rp "wts/st2", true) ];
  print_res_info "h15b" (create svc proj_env (create_input ~name:"st2" ()));
  drain_start_log "h15b2" env_cmd;
  let exit_cmd = env_cmd_core ^ "; exit 3" in
  let proj_exit : project = { proj with start_command = Some exit_cmd } in
  fake_script.create_q := [ Create_ok (rp "wts/st3", true) ];
  fake_script.remove_q := [ Ok () ];
  print_res_info "h15c" (create svc proj_exit (create_input ~name:"st3" ()));
  drain_ref_log "h15c2" strat_log;
  print_store store "h15c3" "p1";
  drain_ref_log "h15c4" updated_log;
  drain_start_log "h15c5" exit_cmd;
  let kill_cmd = env_cmd_core ^ "; kill -9 $$" in
  let proj_kill : project = { proj with start_command = Some kill_cmd } in
  fake_script.create_q := [ Create_ok (rp "wts/st4", true) ];
  fake_script.remove_q := [ Ok () ];
  print_res_info "h15d" (create svc proj_kill (create_input ~name:"st4" ()));
  drain_ref_log "h15d2" strat_log;
  print_store store "h15d3" "p1";
  drain_ref_log "h15d4" updated_log;
  drain_start_log "h15d5" kill_cmd;
  fake_script.create_q := [ Create_ok (rp "custom/parent/n1", true) ];
  print_res_info "h16"
    (create svc proj (create_input ~directory:(rp "custom/parent") ~name:"n1" ()));
  print_fs "h16b" (rp "custom/parent");
  mk_file (rp "blocker");
  run_exn "h17" (fun () ->
      ignore
        (create svc proj (create_input ~directory:(rp "blocker/sub") ~name:"n1" ())));
  fake_script.create_q := [ Create_ok (rp "wts/br1", true) ];
  print_res_info "h18a" (create svc proj (create_input ~branch:"feat/x" ~name:"br1" ()));
  fake_script.create_q := [ Create_ok (rp "wts/br2", true) ];
  print_res_info "h18b" (create svc proj (create_input ~name:"br2" ()));
  drain_ref_log "h18c" strat_log;
  line ("SL h19 " ^ entries_show (list svc proj))

(* ---- section I: service remove ---- *)

let remove_input dir force : remove_input =
  { project_id = "p1"; directory = dir; force }

let sec_i () =
  reset_world ();
  mk_dir (rp "proj");
  mk_dir (rp "wtA/sub");
  mk_file (rp "wtA/sub/f.txt");
  mk_dir (rp "wtB");
  mk_dir (rp "wtC");
  mk_dir (rp "other");
  let store = store_create () in
  seed_row store "p1" (rp "proj") None;
  seed_row store "p1" (rp "wtA") (Some "fake");
  seed_row store "p1" (rp "wtB") None;
  seed_row store "p1" (rp "wtC") (Some "ghost");
  let fake_script =
    { id = "fake"; create_q = ref []; remove_q = ref []; list_q = ref [] }
  in
  let fake = make_strategy fake_script in
  script_settings ~key:(rp "proj") ~directory:(rp "wts")
    ~strategies:[ ("fake", fake); ("git", git_strategy) ] ~selected:"fake";
  let proj : project = { id = "p1"; worktree = rp "proj"; start_command = None } in
  let svc_not_local = make_service store ~local:false in
  let svc = make_service store ~local:true in
  print_res_unit "i1" (remove svc_not_local proj (remove_input (rp "wtA") false));
  print_res_unit "i2" (remove svc proj (remove_input (rp "missing") false));
  print_res_unit "i3" (remove svc proj (remove_input (rp "wtB") false));
  print_res_unit "i4" (remove svc proj (remove_input (rp "other") false));
  fake_script.remove_q := [ Ok () ];
  print_res_unit "i5" (remove svc proj (remove_input (rp "wtA") false));
  print_store store "i5b" "p1";
  drain_ref_log "i5c" strat_log;
  drain_ref_log "i5d" updated_log;
  print_res_unit "i6" (remove svc proj (remove_input (rp "wtC") false));
  seed_row store "p1" (rp "wtA") (Some "fake");
  settings_scripts := [];
  script_settings_err ~key:(rp "proj")
    (Operation { message = "settings boom"; force_required = None });
  print_res_unit "i7" (remove svc proj (remove_input (rp "wtA") false));
  settings_scripts := [];
  script_settings ~key:(rp "proj") ~directory:(rp "wts")
    ~strategies:[ ("fake", fake); ("git", git_strategy) ] ~selected:"fake";
  fake_script.remove_q := [ Error (Directory_unavailable (rp "wtA")) ];
  print_res_unit "i8" (remove svc proj (remove_input (rp "wtA") false));
  print_store store "i8b" "p1";
  print_fs "i8c" (rp "wtA");
  fake_script.remove_q := [ Error (Directory_unavailable (rp "wtA")) ];
  print_res_unit "i9" (remove svc proj (remove_input (rp "wtA") true));
  print_fs "i9b" (rp "wtA");
  print_fs "i9c" (rp "wtA/sub/f.txt");
  print_store store "i9d" "p1";
  drain_ref_log "i9e" updated_log;
  mk_dir (rp "wtD");
  seed_row store "p1" (rp "wtD") (Some "fake");
  let proj_missing : project =
    { id = "p1"; worktree = rp "noproj"; start_command = None }
  in
  print_res_unit "i10a" (remove svc proj_missing (remove_input (rp "wtD") false));
  drain_ref_log "i10b" settings_log;
  print_res_unit "i10c" (remove svc proj_missing (remove_input (rp "wtD") true));
  print_fs "i10d" (rp "wtD");
  mk_dir (rp "wtA");
  seed_row store "p1" (rp "wtA") (Some "fake");
  fake_script.remove_q := [ Error (Destination_exists (rp "wtA")) ];
  print_res_unit "i11" (remove svc proj (remove_input (rp "wtA") false));
  fake_script.remove_q :=
    [
      Error
        (Git_worktree
           {
             operation = `Remove;
             directory = Some (rp "wtA");
             message = "git remove failed";
             force_required = true;
           });
    ];
  print_res_unit "i12" (remove svc proj (remove_input (rp "wtA") true));
  mk_link (rp "linkA") (rp "wtA");
  fake_script.remove_q := [ Ok () ];
  print_res_unit "i13" (remove svc proj (remove_input (rp "linkA") false));
  drain_ref_log "i13b" strat_log;
  print_store store "i13c" "p1"

(* ---- section J: refresh ---- *)

let le dir kind : list_entry = { directory = dir; kind }

let sec_j () =
  reset_world ();
  mk_dir (rp "proj");
  mk_dir (rp "wtA");
  mk_dir (rp "wtB");
  mk_dir (rp "extra");
  let store = store_create () in
  seed_row store "p1" (rp "proj") None;
  seed_row store "p1" (rp "wtA") (Some "s1");
  seed_row store "p1" (rp "wtC") (Some "s1");
  seed_row store "p1" (rp "gone") None;
  let s1_script =
    { id = "s1"; create_q = ref []; remove_q = ref []; list_q = ref [] }
  in
  let s2_script =
    { id = "s2"; create_q = ref []; remove_q = ref []; list_q = ref [] }
  in
  script_settings ~key:(rp "proj") ~directory:(rp "wts")
    ~strategies:[ ("s1", make_strategy s1_script); ("s2", make_strategy s2_script) ]
    ~selected:"s1";
  let proj : project = { id = "p1"; worktree = rp "proj"; start_command = None } in
  let svc = make_service store ~local:true in
  s2_script.list_q :=
    [ Ok [ le (rp "proj") `Root; le (rp "wtA") `Worktree; le (rp "wtB") `Worktree ] ];
  s1_script.list_q :=
    [
      Ok
        [
          le (rp "wtA") `Worktree;
          le (rp "extra") `Worktree;
          le (rp "missingdir") `Worktree;
        ];
    ];
  print_res_unit "j1" (refresh svc proj);
  drain_ref_log "j1b" strat_log;
  print_store store "j1c" "p1";
  drain_ref_log "j1d" updated_log;
  s2_script.list_q :=
    [ Ok [ le (rp "proj") `Root; le (rp "wtA") `Worktree; le (rp "wtB") `Worktree ] ];
  s1_script.list_q := [ Ok [ le (rp "wtA") `Worktree; le (rp "extra") `Worktree ] ];
  print_res_unit "j2" (refresh svc proj);
  drain_ref_log "j2b" updated_log;
  print_store store "j2c" "p1";
  reset_world ();
  mk_dir (rp "keep");
  let store3 = store_create () in
  seed_row store3 "p1" (rp "keep") None;
  seed_row store3 "p1" (rp "gone2") (Some "s1");
  let svc3 = make_service store3 ~local:true in
  let proj_missing : project =
    { id = "p1"; worktree = rp "noproj"; start_command = None }
  in
  print_res_unit "j3" (refresh svc3 proj_missing);
  drain_ref_log "j3b" settings_log;
  print_store store3 "j3c" "p1";
  drain_ref_log "j3d" updated_log;
  reset_world ();
  mk_dir (rp "proj");
  mk_dir (rp "keep");
  let store4 = store_create () in
  seed_row store4 "p1" (rp "keep") None;
  seed_row store4 "p1" (rp "gone3") (Some "s1");
  script_settings_err ~key:(rp "proj")
    (Operation { message = "settings boom"; force_required = None });
  let svc4 = make_service store4 ~local:true in
  print_res_unit "j4" (refresh svc4 { id = "p1"; worktree = rp "proj"; start_command = None });
  print_store store4 "j4b" "p1";
  drain_ref_log "j4c" updated_log;
  reset_world ();
  mk_dir (rp "proj");
  mk_dir (rp "wtB");
  let store5 = store_create () in
  seed_row store5 "p1" (rp "proj") None;
  let s1b_script =
    { id = "s1"; create_q = ref []; remove_q = ref []; list_q = ref [] }
  in
  let s2b_script =
    { id = "s2"; create_q = ref []; remove_q = ref []; list_q = ref [] }
  in
  script_settings ~key:(rp "proj") ~directory:(rp "wts")
    ~strategies:
      [ ("s1", make_strategy s1b_script); ("s2", make_strategy s2b_script) ]
    ~selected:"s1";
  s2b_script.list_q :=
    [ Error (Operation { message = "list boom"; force_required = None }) ];
  s1b_script.list_q := [ Ok [ le (rp "wtB") `Worktree ] ];
  let svc5 = make_service store5 ~local:true in
  print_res_unit "j5" (refresh svc5 { id = "p1"; worktree = rp "proj"; start_command = None });
  drain_ref_log "j5b" strat_log;
  print_store store5 "j5c" "p1";
  reset_world ();
  mk_dir (rp "proj");
  mk_dir (rp "second");
  mk_dir (rp "wtB");
  let store6 = store_create () in
  seed_row store6 "p1" (rp "proj") None;
  seed_row store6 "p1" (rp "second") None;
  let s1c_script =
    { id = "s1"; create_q = ref []; remove_q = ref []; list_q = ref [] }
  in
  script_settings ~key:(rp "proj") ~directory:(rp "wts")
    ~strategies:[ ("s1", make_strategy s1c_script) ] ~selected:"s1";
  s1c_script.list_q := [ Ok [ le (rp "proj") `Root ]; Ok [ le (rp "wtB") `Worktree ] ];
  let svc6 = make_service store6 ~local:true in
  print_res_unit "j6" (refresh svc6 { id = "p1"; worktree = rp "proj"; start_command = None });
  drain_ref_log "j6b" strat_log;
  print_store store6 "j6c" "p1";
  reset_world ();
  mk_dir (rp "proj");
  mk_dir (rp "wtB");
  mk_dir (rp "wtD");
  let db7 = Sqlite_store.create () in
  let store7 = store_create_sqlite db7 in
  seed_row store7 "p1" (rp "proj") None;
  let s1d_script =
    { id = "s1"; create_q = ref []; remove_q = ref []; list_q = ref [] }
  in
  script_settings ~key:(rp "proj") ~directory:(rp "wts")
    ~strategies:[ ("s1", make_strategy s1d_script) ] ~selected:"s1";
  s1d_script.list_q := [ Ok [ le (rp "wtB") `Worktree; le (rp "wtD") `Worktree ] ];
  Sqlite_store.inject_fail db7 ~op:"create" ~msg:"mid boom" ~skip:1;
  let svc7 = make_service store7 ~local:true in
  run_exn "j7" (fun () ->
      ignore (refresh svc7 { id = "p1"; worktree = rp "proj"; start_command = None }));
  print_store store7 "j7b" "p1";
  drain_ref_log "j7c" updated_log;
  let svc_not_local = make_service store7 ~local:false in
  print_res_unit "j8"
    (refresh svc_not_local { id = "p1"; worktree = rp "proj"; start_command = None })

(* ---- sections K-O ---- *)

let print_adopt label = function
  | Some (pid, sub) -> line ("ADOPT " ^ label ^ " some pid=" ^ pid ^ " sub=" ^ opt_str sub)
  | None -> line ("ADOPT " ^ label ^ " none")

let sec_k () =
  let ad ~sp ~sd ~sw ~ep ~ed ~prev ?adopted label =
    print_adopt label
      (adopt ~session_project_id:sp ~session_directory:sd
         ~session_workspace_id:sw ~event_project_id:ep ~event_directory:ed
         ~event_previous:prev ?event_adopted:adopted ())
  in
  ad ~sp:"old" ~sd:(rp "proj/sub") ~sw:(Some "ws1") ~ep:"new" ~ed:(rp "proj") ~prev:"old" "k1";
  ad ~sp:"old" ~sd:(rp "proj/sub") ~sw:None ~ep:"new" ~ed:(rp "proj") ~prev:"old" "k2";
  ad ~sp:"global" ~sd:(rp "proj/sub") ~sw:None ~ep:"new" ~ed:(rp "proj") ~prev:"old" "k3";
  ad ~sp:"other" ~sd:(rp "proj/sub") ~sw:None ~ep:"new" ~ed:(rp "proj") ~prev:"old" ~adopted:[ "other" ] "k4a";
  ad ~sp:"other" ~sd:(rp "proj/sub") ~sw:None ~ep:"new" ~ed:(rp "proj") ~prev:"old" ~adopted:[ "x" ] "k4b";
  ad ~sp:"other" ~sd:(rp "proj/sub") ~sw:None ~ep:"new" ~ed:(rp "proj") ~prev:"old" "k4c";
  ad ~sp:"new" ~sd:(rp "proj/sub") ~sw:None ~ep:"new" ~ed:(rp "proj") ~prev:"new" "k5";
  ad ~sp:"old" ~sd:(rp "elsewhere") ~sw:None ~ep:"new" ~ed:(rp "proj") ~prev:"old" "k6";
  ad ~sp:"old" ~sd:(rp "proj") ~sw:None ~ep:"new" ~ed:(rp "proj") ~prev:"old" "k7";
  ad ~sp:"old" ~sd:"/c:/proj/Sub/Deep" ~sw:None ~ep:"new" ~ed:"/C:/Proj" ~prev:"old" "k8";
  ad ~sp:"old" ~sd:"/a/b/../c" ~sw:None ~ep:"new" ~ed:"/a" ~prev:"old" "k9a";
  ad ~sp:"old" ~sd:"/a//b/" ~sw:None ~ep:"new" ~ed:"/a/b" ~prev:"old" "k9b";
  ad ~sp:"old" ~sd:"/.." ~sw:None ~ep:"new" ~ed:"/" ~prev:"old" "k9c";
  ad ~sp:"old" ~sd:"/x" ~sw:None ~ep:"new" ~ed:"/" ~prev:"old" "k9d";
  ad ~sp:"old" ~sd:"/a/b/c" ~sw:None ~ep:"new" ~ed:"/a/b/" ~prev:"old" "k10";
  ad ~sp:"old" ~sd:"C:\\proj\\sub" ~sw:None ~ep:"new" ~ed:"/C:/proj" ~prev:"old" "k11"

let print_dest label = function
  | Ok (d : move_destination) ->
      line
        ("DEST " ^ label ^ " ok dir=" ^ d.directory ^ " ws="
         ^ opt_str d.workspace_id ^ " pid=" ^ d.project_id ^ " sub="
         ^ d.move_subpath)
  | Error (Destination_not_found dir) ->
      line ("DEST " ^ label ^ " err not_found " ^ dir)
  | Error (Destination_not_directory dir) ->
      line ("DEST " ^ label ^ " err not_directory " ^ dir)
  | Error (Destination_unavailable dir) ->
      line ("DEST " ^ label ^ " err unavailable " ^ dir)

let binding session_id parent_id project_id directory workspace_id subpath :
    session_binding =
  { session_id; parent_id; project_id; directory; workspace_id; subpath }

let sec_l () =
  reset_world ();
  line ("MV l1a " ^ resolve_move_directory ~session_directory:(rp "sess") ~home:(rp "home") "~");
  line ("MV l1b " ^ resolve_move_directory ~session_directory:(rp "sess") ~home:(rp "home") "~/x");
  line ("MV l1c " ^ resolve_move_directory ~session_directory:(rp "sess") ~home:(rp "home") "~\\x");
  line ("MV l1d " ^ resolve_move_directory ~session_directory:(rp "sess") ~home:(rp "home") "/abs");
  line ("MV l1e " ^ resolve_move_directory ~session_directory:(rp "sess") ~home:(rp "home") "rel");
  line ("MV l1f " ^ resolve_move_directory ~session_directory:(rp "sess") ~home:(rp "home") "  ~/y  ");
  line ("MV l1g " ^ resolve_move_directory ~session_directory:(rp "sess") ~home:(rp "home") "~x");
  line ("RS l2a [" ^ relative_subpath ~project_directory:"/a/b" ~directory:"/a/b" ^ "]");
  line ("RS l2b [" ^ relative_subpath ~project_directory:"/a/b" ~directory:"/a/b/c/d" ^ "]");
  line ("RS l2c [" ^ relative_subpath ~project_directory:"/a/b" ~directory:"/x" ^ "]");
  line ("RS l2d [" ^ relative_subpath ~project_directory:"/" ~directory:"/x/y" ^ "]");
  line ("RS l2e [" ^ relative_subpath ~project_directory:"/a/" ~directory:"/a/b" ^ "]");
  mk_dir (rp "dest");
  mk_dir (rp "dest2");
  mk_file (rp "afile");
  let resolve_project dir =
    if dir = rp "dest" then ("p9", root) else ("proj-default", dir)
  in
  print_dest "l3a"
    (resolve_destination ~session_directory:root ~home:root
       ~input_directory:(rp "dest") ~workspace_id:"ws1" ~resolve_project ());
  print_dest "l3b"
    (resolve_destination ~session_directory:root ~home:root
       ~input_directory:(rp "missing") ~resolve_project ());
  print_dest "l3c"
    (resolve_destination ~session_directory:root ~home:root
       ~input_directory:(rp "afile") ~resolve_project ());
  print_dest "l3d"
    (resolve_destination ~session_directory:root ~home:root
       ~input_directory:"~/dest2" ~resolve_project ());
  print_dest "l3e"
    (resolve_destination ~session_directory:root ~home:root
       ~input_directory:"dest" ~resolve_project ());
  let print_plan label = function
    | Apply_directly -> line ("PLAN " ^ label ^ " direct=true delivery=")
    | Admit_to_inbox d -> line ("PLAN " ^ label ^ " direct=false delivery=" ^ d)
  in
  print_plan "l4a" (move_plan ~active:true ~source_unavailable:false ());
  print_plan "l4b" (move_plan ~active:true ~source_unavailable:false ~delivery:"queue" ());
  print_plan "l4c" (move_plan ~active:false ~source_unavailable:false ());
  print_plan "l4d" (move_plan ~active:true ~source_unavailable:true ());
  let parent = binding "s1" None "p1" (rp "a") None None in
  let children =
    [
      binding "c1" (Some "s1") "p1" (rp "a") None None;
      binding "c2" (Some "s1") "p1" (rp "b") None None;
      binding "c3" (Some "s2") "p1" (rp "a") None None;
      binding "c4" (Some "s1") "p1" (rp "a") (Some "w") None;
      binding "c5" None "p1" (rp "a") None None;
    ]
  in
  let moved = move_children ~parent ~children in
  line
    ("CHILDREN l5 ["
    ^ String.concat "," (List.map (fun (c : session_binding) -> c.session_id) moved)
    ^ "]")

let print_options label (opts : dialog_option list) =
  line ("OPTS " ^ label ^ " count=" ^ string_of_int (List.length opts));
  List.iter
    (fun (o : dialog_option) ->
      let dir, sub =
        match o.value with
        | Directory { directory; subdirectory } -> (directory, subdirectory)
        | New _ -> ("", false)
      in
      line
        ("OPT " ^ label ^ " title=" ^ o.title ^ " view=" ^ opt_str o.title_view
         ^ " del=" ^ bool_str o.deleting ^ " rem=" ^ bool_str o.removing
         ^ " dir=" ^ dir ^ " sub=" ^ bool_str sub ^ " cat=" ^ o.category))
    opts

let print_step label = function
  | Arm_confirmation dir -> line ("STEP " ^ label ^ " arm " ^ dir)
  | Remove_now { directory; force } ->
      line ("STEP " ^ label ^ " remove " ^ directory ^ " force=" ^ bool_str force)
  | Ignore -> line ("STEP " ^ label ^ " ignore")

let sec_m () =
  let texts =
    [
      dialog_title;
      dialog_empty_loading;
      dialog_empty_none;
      dialog_no_match;
      dialog_error_title;
      dialog_error_hint;
      dialog_force_confirm_title;
      dialog_force_confirm_message;
      dialog_delete_failed_title;
      name_dialog_title;
      name_dialog_placeholder;
      name_dialog_generate_command;
      name_dialog_generate_command_title;
      move_progress_creating_worktree;
      move_progress_creating_session;
      move_progress_submitting;
      move_error_session_location;
      move_error_project;
      move_error_no_directory;
      move_error_create_title;
      fst dialog_force_confirm_action;
      snd dialog_force_confirm_action;
    ]
  in
  List.iteri (fun i t -> line ("TEXT m1 " ^ string_of_int i ^ " " ^ t)) texts;
  let show_actions label in_session =
    line
      ("ACTIONS " ^ label ^ " "
      ^ String.concat ";"
          (List.map
             (fun (a, b, c) -> a ^ "|" ^ b ^ "|" ^ c)
             (dialog_actions ~in_session)))
  in
  show_actions "m2a" true;
  show_actions "m2b" false;
  List.iter
    (fun h ->
      line
        ("HEIGHT m3 " ^ string_of_int h ^ " "
         ^ string_of_int (dialog_height ~terminal_height:h)))
    [ 0; 10; 20; 24; 25; 30; 100; -5 ];
  line ("CONTAINS m4a " ^ bool_str (contains ~root:"/a/b" ~directory:"/a/b"));
  line ("CONTAINS m4b " ^ bool_str (contains ~root:"/a/b" ~directory:"/a/b/c"));
  line ("CONTAINS m4c " ^ bool_str (contains ~root:"/a/b" ~directory:"/a/bc"));
  line ("CONTAINS m4d " ^ bool_str (contains ~root:"/a/b/" ~directory:"/a/b"));
  line ("CONTAINS m4e " ^ bool_str (contains ~root:"/a" ~directory:"/a"));
  line ("CONTAINS m4f " ^ bool_str (contains ~root:"/" ~directory:"/x"));
  line ("CONTAINS m4g " ^ bool_str (contains ~root:"/a/b" ~directory:"/a"));
  line ("ABBR m5a " ^ abbreviate_home ~home:(rp "home") (rp "home"));
  line ("ABBR m5b " ^ abbreviate_home ~home:(rp "home") (rp "home/x"));
  line ("ABBR m5c " ^ abbreviate_home ~home:(rp "home") (rp "homex"));
  line ("ABBR m5d " ^ abbreviate_home ~home:"/" "/x");
  let de directory strategy : directory_entry = { directory; strategy } in
  let roots =
    [
      de (rp "proj") None;
      de (rp "wtA") (Some "git");
      de (rp "wtB") None;
      de (rp "proj/subroot") (Some "git");
    ]
  in
  let sessions =
    [
      binding "s1" None "p1" (rp "proj/sub") None (Some "sub");
      binding "s2" None "p1" (rp "wtA/deep") None (Some "deep");
      binding "s3" None "p1" (rp "proj") None (Some ".");
      binding "s4" None "p2" (rp "wtB/x") None (Some "x");
      binding "s5" None "p1" (rp "wtA") None (Some "y");
      binding "s6" None "p1" (rp "elsewhere") None (Some "z");
      binding "s7" None "p1" (rp "proj/subroot/inner") None (Some "inner");
      binding "s8" None "p1" (rp "wtB") None (Some "/");
      binding "s9" None "p1" (rp "wtB/sub2") None None;
    ]
  in
  print_options "m6"
    (dialog_options ~roots ~current_directory:(Some (rp "proj/sub")) ~sessions
       ~project_id:"p1" ~home:root ~to_delete:(Some (rp "wtA"))
       ~removing:(Some (rp "wtB")) ~delete_shortcut:"ctrl+d");
  let roots2 = [ de (rp "a") (Some "git"); de (rp "bb") None; de (rp "c") None ] in
  let sessions2 = [ binding "s1" None "p1" (rp "bb/sub") None (Some "sub") ] in
  print_options "m7"
    (dialog_options ~roots:roots2 ~current_directory:None ~sessions:sessions2
       ~project_id:"p1" ~home:root ~to_delete:None ~removing:None
       ~delete_shortcut:"ctrl+d");
  let roots3 = [ de (rp "a") None ] in
  let sessions3 =
    [
      binding "s1" None "p1" (rp "nowhere") None (Some "x");
      binding "s2" None "p1" (rp "a/sub") None (Some "sub");
    ]
  in
  print_options "m8"
    (dialog_options ~roots:roots3 ~current_directory:(Some (rp "nowhere"))
       ~sessions:sessions3 ~project_id:"p1" ~home:root ~to_delete:None
       ~removing:None ~delete_shortcut:"ctrl+d");
  print_options "m9"
    (dialog_options ~roots:[] ~current_directory:None ~sessions:[]
       ~project_id:"p1" ~home:root ~to_delete:None ~removing:None
       ~delete_shortcut:"ctrl+d");
  let sel directory subdirectory = Directory { directory; subdirectory } in
  line ("DELDIS m10a " ^ bool_str (dialog_delete_disabled ~roots (sel (rp "wtA") false)));
  line ("DELDIS m10b " ^ bool_str (dialog_delete_disabled ~roots (sel (rp "proj") false)));
  line ("DELDIS m10c " ^ bool_str (dialog_delete_disabled ~roots (sel (rp "wtA") true)));
  line ("DELDIS m10d " ^ bool_str (dialog_delete_disabled ~roots (New "x")));
  line ("DELDIS m10e " ^ bool_str (dialog_delete_disabled ~roots (sel (rp "unknown") false)));
  print_step "m11a"
    (dialog_remove_step ~roots ~to_delete:None ~removing:None (sel (rp "wtA") false));
  print_step "m11b"
    (dialog_remove_step ~roots ~to_delete:(Some (rp "wtA")) ~removing:None
       (sel (rp "wtA") false));
  print_step "m11c"
    (dialog_remove_step ~roots ~to_delete:(Some (rp "wtA"))
       ~removing:(Some (rp "wtB")) (sel (rp "wtA") false));
  print_step "m11d"
    (dialog_remove_step ~roots ~to_delete:None ~removing:None (sel (rp "proj") false));
  print_step "m11e"
    (dialog_remove_step ~roots ~to_delete:None ~removing:None (New "x"));
  print_step "m11f"
    (dialog_remove_step ~roots ~to_delete:None ~removing:None (sel (rp "wtA") true));
  let roots4 = [ de (rp "a") (Some "git"); de (rp "b") None; de (rp "c") None ] in
  line ("FALLBACK m12a " ^ opt_str (dialog_fallback_current ~roots:roots4));
  let roots5 = [ de (rp "a") (Some "git") ] in
  line ("FALLBACK m12b " ^ opt_str (dialog_fallback_current ~roots:roots5));
  line ("FALLBACK m12c " ^ opt_str (dialog_fallback_current ~roots:[]));
  line ("GENTITLE m13a " ^ name_dialog_generate_title ~new_designs:true);
  line ("GENTITLE m13b " ^ name_dialog_generate_title ~new_designs:false);
  List.iter
    (fun d ->
      line ("DOTS m13 " ^ string_of_int d ^ " " ^ string_of_int (creating_dots_next d)))
    [ 1; 2; 3; 0; 4; -1; -4 ]

let sec_n () =
  line ("DEFDIR n1a " ^ default_directory ~data_dir:(rp "data") ~project_id:"abc");
  line ("DEFDIR n1b " ^ default_directory ~data_dir:(rp "data") ~project_id:"abcdef");
  line ("DEFDIR n1c " ^ default_directory ~data_dir:(rp "data") ~project_id:"abcdefgh");
  line ("DEFDIR n1d " ^ default_directory ~data_dir:(rp "data" ^ "/") ~project_id:"abcdefgh");
  let dummy id : strategy =
    {
      id;
      create = (fun ~source_directory:_ ~directory:_ ~branch:_ -> Error (Directory_unavailable ""));
      remove = (fun ~directory:_ ~force:_ -> Ok ());
      list = (fun _ -> Ok []);
    }
  in
  let s0 : settings =
    { directory = rp "d"; strategies = [ ("a", dummy "a"); ("b", dummy "b") ]; selected = "a" }
  in
  let show_settings label (s : settings) =
    line
      ("SETTINGS " ^ label ^ " ids=["
      ^ String.concat "," (List.map fst s.strategies)
      ^ "] sel=" ^ s.selected ^ " dir=" ^ s.directory)
  in
  let s1 = settings_add s0 (dummy "c") in
  show_settings "n2a" s1;
  let s2 = settings_add s1 (dummy "a") in
  line
    ("SETTINGS n2b ids=[" ^ String.concat "," (List.map fst s2.strategies)
     ^ "] sel=" ^ s2.selected);
  let s3 = settings_configure s2 ~directory:(rp "e") in
  line ("SETTINGS n2c dir=" ^ s3.directory);
  line
    ("SETTINGS n2d "
    ^ opt_str (Option.map (fun (s : strategy) -> s.id) (settings_get s3 "b")));
  line
    ("SETTINGS n2e "
    ^ opt_str (Option.map (fun (s : strategy) -> s.id) (settings_get s3 "z")));
  let s4 = default_settings ~data_dir:(rp "data") ~project_id:"p123456789" in
  show_settings "n3" s4;
  print_err "n4a"
    (operation_error ~strategy:"fake" ~operation:"create"
       (Git_worktree
          { operation = `Create; directory = Some "/d"; message = "git no"; force_required = false }));
  print_err "n4b"
    (operation_error ~strategy:"fake" ~operation:"create" (Directory_unavailable "/d"));
  print_err "n4c"
    (operation_error ~strategy:"fake" ~operation:"remove"
       (Operation { message = "plain"; force_required = Some true }));
  print_err "n4d"
    (operation_error ~strategy:"fake" ~operation:"create" (Project_not_found "p9"));
  print_err "n4e"
    (operation_error ~strategy:"fake" ~operation:"remove" (Invalid_directory "/d"))

let sec_o () =
  line ("CSUB o1 " ^ bool_str (contains_sub "hello" ""));
  line ("CSUB o2 " ^ bool_str (contains_sub "hello" "ell"));
  line ("CSUB o3 " ^ bool_str (contains_sub "hello" "z"));
  line ("CSUB o4 " ^ bool_str (contains_sub "" "a"));
  line ("CSUB o5 " ^ bool_str (contains_sub "aaa" "aa"));
  line ("CSUB o6 " ^ bool_str (contains_sub "ab" "abc"))

let () =
  Random.init 12345;
  let bin_dir = Sys.argv.(1) in
  let path = try Sys.getenv "PATH" with Not_found -> "" in
  Unix.putenv "PATH" (bin_dir ^ ":" ^ path);
  Unix.putenv "FAKE_GIT_SCENARIO" scenario_path;
  Unix.putenv "FAKE_GIT_LOG" git_log_path;
  mkdir_p root;
  sec_a ();
  sec_b ();
  sec_c ();
  sec_d ();
  sec_e ();
  sec_f ();
  sec_g ();
  sec_h ();
  sec_i ();
  sec_j ();
  sec_k ();
  sec_l ();
  sec_m ();
  sec_n ();
  sec_o ()
