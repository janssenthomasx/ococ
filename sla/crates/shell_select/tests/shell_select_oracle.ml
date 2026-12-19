(* Differential oracle for shell_select: drives the verbatim
   face of lib/shell_select.ml (platform/env/etc-shells
   injected) plus the real lib/which_util.ml over a temp
   filesystem mirroring the SLA harness facts. *)

module S = Shell_select_face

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

let line label value = Printf.printf "%s=%s\n" label (esc value)
let bool_s b = if b then "true" else "false"
let opt_s = function Some s -> s | None -> "<none>"
let vec_s v = String.concat "," v

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then begin
      Array.iter
        (fun name -> rm_rf (Filename.concat path name))
        (Sys.readdir path);
      Unix.rmdir path
    end
    else Sys.remove path

let mkdir_p dir =
  let rec go path =
    if path <> "/" && path <> "." && path <> "" && not (Sys.file_exists path)
    then begin
      go (Filename.dirname path);
      Unix.mkdir path 0o755
    end
  in
  go dir

let write_exec path =
  let oc = open_out_bin path in
  output_string oc "#!/bin/sh\n";
  close_out oc;
  Unix.chmod path 0o755

let write_file path text =
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc

let root = "/tmp/ococ-ss-oracle"
let bin1 = Filename.concat root "bin1"
let bin2 = Filename.concat root "bin2"
let gitbin = Filename.concat root "gitroot/bin"

let setup_fs () =
  rm_rf root;
  mkdir_p bin1;
  mkdir_p bin2;
  mkdir_p gitbin;
  List.iter write_exec
    [
      Filename.concat bin1 "bash";
      Filename.concat bin1 "zsh";
      Filename.concat bin1 "fish";
      Filename.concat bin1 "custom";
      Filename.concat bin2 "pwsh";
      Filename.concat gitbin "git";
    ];
  write_file (Filename.concat gitbin "bash.exe") "MZ";
  write_file (Filename.concat bin1 "plain") "plain";
  Unix.putenv "PATH" (bin1 ^ ":" ^ bin2);
  S.shell_env_ref := Some (Filename.concat bin1 "zsh");
  S.comspec_ref := None;
  S.etc_shells_ref :=
    "/bin/bash\n# comment\n/tmp/ococ-ss-oracle/bin1/zsh\n\n\
     /tmp/ococ-ss-oracle/bin1/fish\n/tmp/ococ-ss-oracle/bin1/zsh\n\
     /missing/sh\n"

let set_platform = function
  | 0 -> S.platform := S.Unix
  | 1 -> S.platform := S.Darwin
  | _ -> S.platform := S.Win32

let name_case label platform file =
  set_platform platform;
  line label (S.name file)

let meta_case label platform file =
  set_platform platform;
  line label
    (match S.meta file with
     | Some m ->
         Printf.sprintf "%s,%s,%s" (bool_s m.deny) (bool_s m.login)
           (bool_s m.ps)
     | None -> "<none>")

let item_s (item : S.item) =
  Printf.sprintf "%s|%s|%s" item.path item.name (bool_s item.acceptable)

let () =
  setup_fs ();

  name_case "name_unix_bash" 0 "/bin/bash";
  name_case "name_unix_upper" 0 "/BIN/BASH";
  name_case "name_win_exe" 2 "C:\\tools\\Bash.EXE";
  name_case "name_unix_exe" 0 "/opt/pwsh.exe";
  name_case "name_backslash" 0 "a\\b\\zsh";
  name_case "name_trailing" 0 "/bin/zsh/";
  name_case "name_bare" 0 "fish";
  name_case "name_dot" 0 ".";
  name_case "name_empty" 0 "";
  name_case "name_root" 0 "/";
  name_case "name_drive" 0 "D:/shells/nu.exe";

  meta_case "meta_bash" 0 "bash";
  meta_case "meta_fish" 0 "/x/fish";
  meta_case "meta_nu" 0 "nu";
  meta_case "meta_pwsh" 0 "pwsh";
  meta_case "meta_unknown" 0 "elvish";
  set_platform 0;
  line "compat_fish" (bool_s (S.compatible "fish"));
  line "compat_unknown" (bool_s (S.compatible "elvish"));
  line "login_zsh" (bool_s (S.login "zsh"));
  line "login_nu" (bool_s (S.login "nu"));
  line "ps_pwsh" (bool_s (S.ps "pwsh"));
  line "ps_bash" (bool_s (S.ps "bash"));

  line "args_bash" (vec_s (S.args "bash" "echo hi"));
  line "args_zsh" (vec_s (S.args "/bin/zsh" "echo hi"));
  line "args_pwsh" (vec_s (S.args "pwsh" "echo hi"));
  set_platform 2;
  line "args_cmd" (vec_s (S.args "cmd.exe" "echo hi"));
  set_platform 0;
  line "args_fish" (vec_s (S.args "fish" "echo hi"));

  line "which_bash" (opt_s (Which_util.which "bash"));
  line "which_pwsh" (opt_s (Which_util.which "pwsh"));
  line "which_missing" (opt_s (Which_util.which "nope"));
  line "which_slash"
    (opt_s (Which_util.which "/tmp/ococ-ss-oracle/bin1/custom"));
  line "which_plain" (opt_s (Which_util.which "plain"));
  line "which_bin" (opt_s (Which_util.which ~bin:gitbin "git"));

  line "rooted_abs" (bool_s (S.rooted "/bin/bash"));
  line "rooted_rel" (bool_s (S.rooted "bash"));
  line "rooted_drive" (bool_s (S.rooted "C:/tools/bash.exe"));
  line "rooted_drive_bs" (bool_s (S.rooted "C:\\tools\\bash.exe"));

  set_platform 0;
  line "gitbash_unix" (opt_s (S.gitbash ()));
  set_platform 2;
  line "gitbash_win" (opt_s (S.gitbash ~bin:gitbin ()));
  line "gitbash_opt" (opt_s (S.gitbash ~options_gitbash:"/opt/gitbash.exe" ()));
  line "gitbash_nogit" (opt_s (S.gitbash ()));

  set_platform 0;
  line "full_unix" (S.full "bash");
  set_platform 2;
  line "full_win_bash" (S.full ~bin:gitbin "bash");
  line "full_win_slashbash" (S.full ~bin:gitbin "/bash");
  line "full_win_pwsh" (S.full "pwsh");
  line "full_win_path" (S.full "C:\\x\\zsh.exe");

  set_platform 0;
  line "exec_unix_bash" (opt_s (S.executable "bash"));
  line "exec_rooted_sh" (opt_s (S.executable "/bin/sh"));
  line "exec_missing" (opt_s (S.executable "nope"));
  line "exec_plain_file"
    (opt_s (S.executable "/tmp/ococ-ss-oracle/bin1/plain"));

  set_platform 2;
  line "win_list" (vec_s (S.win ~bin:gitbin ()));
  S.comspec_ref := Some "D:\\cmd.exe";
  line "win_list_comspec" (vec_s (S.win ()));
  S.comspec_ref := None;

  set_platform 0;
  line "shells_parse" (vec_s (S.unix_shells ()));
  S.etc_shells_ref := "";
  line "shells_empty" (vec_s (S.unix_shells ()));
  S.etc_shells_ref := "# only\n\n  \n";
  line "shells_comments" (vec_s (S.unix_shells ()));
  S.etc_shells_ref :=
    "/bin/bash\n# comment\n/tmp/ococ-ss-oracle/bin1/zsh\n\n\
     /tmp/ococ-ss-oracle/bin1/fish\n/tmp/ococ-ss-oracle/bin1/zsh\n\
     /missing/sh\n";

  line "fallback_unix" (S.fallback ());
  set_platform 1;
  line "fallback_darwin" (S.fallback ());
  set_platform 0;
  Unix.putenv "PATH" bin2;
  line "fallback_nobash" (S.fallback ());
  Unix.putenv "PATH" (bin1 ^ ":" ^ bin2);

  line "select_bash" (S.select (Some "bash"));
  line "select_fish_compat" (S.select ~compatible_only:true (Some "fish"));
  line "select_fish_any" (S.select (Some "fish"));
  line "select_missing" (S.select (Some "nope"));
  line "select_none" (S.select None);
  set_platform 2;
  line "select_win_none" (S.select ~bin:gitbin None);
  set_platform 1;
  line "select_darwin_none" (S.select None);
  set_platform 0;
  line "env_select" (S.environment ());
  S.shell_env_ref := Some (Filename.concat bin1 "fish");
  line "env_select_compat" (S.environment ~compatible_only:true ());

  S.shell_env_ref := Some (Filename.concat bin1 "zsh");
  S.resolve_reset ();
  line "resolve_env" (S.resolve S.Config None);
  S.shell_env_ref := Some (Filename.concat bin1 "fish");
  line "resolve_cached" (S.resolve S.Config None);
  line "resolve_bin_change" (S.resolve ~bin:gitbin S.Config None);
  line "resolve_compat" (S.resolve S.Compat None);
  line "resolve_config" (S.resolve S.Config (Some "custom"));
  S.shell_env_ref := Some (Filename.concat bin1 "zsh");
  line "resolve_gitbash_opt"
    (S.resolve ~options_gitbash:"/opt/gitbash.exe" S.Config None);

  let info_case label file = line label (item_s (S.info file)) in
  info_case "info_bash" "bash";
  info_case "info_missing" "nope";
  info_case "info_fish" "/tmp/ococ-ss-oracle/bin1/fish";
  line "list_unix" (String.concat ";" (List.map item_s (S.list ())));
  set_platform 2;
  line "list_win"
    (String.concat ";" (List.map item_s (S.list ~bin:gitbin ())));
  set_platform 0;

  let updates = ref 0 in
  let svc = S.create ~on_updated:(fun () -> incr updates) () in
  let svc_case label =
    line label
      (Printf.sprintf "%s|%s" (opt_s svc.shell)
         (bool_s (!updates > 0)))
  in
  S.transform svc (fun set -> set "zsh");
  svc_case "svc_t1";
  updates := 0;
  S.transform svc (fun _set -> ());
  svc_case "svc_t2";
  updates := 0;
  S.transform svc (fun set -> set "bash");
  svc_case "svc_t3";
  updates := 0;
  S.reload svc;
  svc_case "svc_reload";
  S.resolve_reset ();
  line "svc_resolve" (S.resolve_service svc S.Config)
