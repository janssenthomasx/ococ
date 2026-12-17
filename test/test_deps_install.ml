(* Dependency install prompt: missing list with purposes, English
   y/n prompt, package-manager command, re-check. IO injected;
   a fake PATH provides apt-get/sudo/brew. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  go 0

let make_tool dir name =
  let path = Filename.concat dir name in
  let oc = open_out path in
  output_string oc "#!/bin/sh\nexit 0\n";
  close_out oc;
  Unix.chmod path 0o755

let fresh_dir () =
  let file = Filename.temp_file "deps-install" "" in
  Sys.remove file;
  Unix.mkdir file 0o755;
  file

let run_gate ~bin ~state ~interactive ~answer ~euid ?(install = fun _ -> 0) () =
  let output = Buffer.create 1024 in
  let ran = ref [] in
  let result =
    Deps.gate ~path:(Some bin) ~state_dir:state ~interactive
      ~read_line:(fun () -> answer)
      ~write:(Buffer.add_string output)
      ~run_command:(fun argv ->
        ran := argv :: !ran;
        install argv)
      ~euid ()
  in
  (result, Buffer.contents output, List.rev !ran)

let () =
  (* package name mapping *)
  assert (Deps.package_name Deps.Apt "sqlite3" = "sqlite3");
  assert (Deps.package_name Deps.Brew "sqlite3" = "sqlite");
  assert (Deps.package_name Deps.Pacman "rg" = "ripgrep");
  assert (Deps.package_name Deps.Dnf "bun" = "nodejs");
  assert (Deps.package_name Deps.Brew "bun" = "node");

  (* 1. first run, interactive, answer n: missing list with
     purposes, prompt, no install, required missing exits *)
  let bin = fresh_dir () and state = fresh_dir () in
  make_tool bin "apt-get";
  make_tool bin "sudo";
  let result, output, ran =
    run_gate ~bin ~state ~interactive:true ~answer:(Some "n") ~euid:1000 ()
  in
  assert (result.Deps.exit_code = Some 1);
  assert (ran = []);
  assert (contains output "Some system dependencies are missing:");
  assert (contains output "sqlite3 (required) - session and credential database");
  assert (contains output "curl (required) - provider requests and model catalog");
  assert (contains output "ffmpeg (optional) - image resizing");
  assert (contains output "bun (or node) (optional)");
  assert (contains output "Install them now? (y/n) ");
  (* marker written: not first run anymore *)
  assert (Sys.file_exists (Deps.marker_path state));

  (* 2. answer y: sudo apt-get install -y with mapped packages,
     runner "installs" the tools, re-check passes *)
  let bin = fresh_dir () and state = fresh_dir () in
  make_tool bin "apt-get";
  make_tool bin "sudo";
  let install _argv =
    List.iter (make_tool bin)
      [ "sqlite3"; "curl"; "zstd"; "gzip"; "ffmpeg"; "git"; "openssl";
        "rg"; "node" ];
    0
  in
  let result, output, ran =
    run_gate ~bin ~state ~interactive:true ~answer:(Some "y") ~euid:1000
      ~install ()
  in
  assert (result.Deps.exit_code = None);
  assert (result.Deps.message = "");
  assert (
    ran
    = [ [ "sudo"; "apt-get"; "install"; "-y"; "sqlite3"; "curl"; "zstd";
          "gzip"; "ffmpeg"; "git"; "openssl"; "ripgrep"; "nodejs" ] ]);
  assert (contains output "Running: sudo apt-get install -y sqlite3 curl");

  (* 3. non-interactive: no prompt, no block, existing behaviour *)
  let bin = fresh_dir () and state = fresh_dir () in
  make_tool bin "apt-get";
  make_tool bin "sudo";
  let result, output, ran =
    run_gate ~bin ~state ~interactive:false ~answer:(Some "y") ~euid:1000 ()
  in
  assert (result.Deps.exit_code = Some 1);
  assert (ran = []);
  assert (not (contains output "Install them now?"));

  (* 4. optional only missing, not first run: warning, no prompt *)
  let bin = fresh_dir () and state = fresh_dir () in
  make_tool bin "apt-get";
  make_tool bin "sudo";
  make_tool bin "sqlite3";
  make_tool bin "curl";
  make_tool bin "node";
  ignore (Deps.first_run ~path:(Some bin) ~state_dir:state ());
  let result, output, ran =
    run_gate ~bin ~state ~interactive:true ~answer:(Some "y") ~euid:1000 ()
  in
  assert (result.Deps.exit_code = None);
  assert (contains result.Deps.message "optional tools not found");
  assert (ran = []);
  assert (not (contains output "Install them now?"));

  (* 5. required missing on a later run prompts again; EOF = no *)
  let bin = fresh_dir () and state = fresh_dir () in
  make_tool bin "apt-get";
  make_tool bin "sudo";
  ignore (Deps.first_run ~path:(Some bin) ~state_dir:state ());
  let result, output, ran =
    run_gate ~bin ~state ~interactive:true ~answer:None ~euid:1000 ()
  in
  assert (result.Deps.exit_code = Some 1);
  assert (ran = []);
  assert (contains output "Install them now? (y/n) ");

  (* 6. root: no sudo; brew: never sudo *)
  let bin = fresh_dir () and state = fresh_dir () in
  make_tool bin "apt-get";
  let _result, _output, ran =
    run_gate ~bin ~state ~interactive:true ~answer:(Some "yes") ~euid:0 ()
  in
  (match ran with
   | [ "apt-get" :: "install" :: "-y" :: _ ] -> ()
   | _ -> assert false);
  let bin = fresh_dir () and state = fresh_dir () in
  make_tool bin "brew";
  let _result, _output, ran =
    run_gate ~bin ~state ~interactive:true ~answer:(Some "y") ~euid:1000 ()
  in
  (match ran with
   | [ "brew" :: "install" :: pkgs ] ->
       assert (List.mem "sqlite" pkgs);
       assert (List.mem "ripgrep" pkgs);
       assert (List.mem "node" pkgs)
   | _ -> assert false);

  (* 7. install failure: message shown, required still gates *)
  let bin = fresh_dir () and state = fresh_dir () in
  make_tool bin "apt-get";
  make_tool bin "sudo";
  let result, output, _ran =
    run_gate ~bin ~state ~interactive:true ~answer:(Some "y") ~euid:1000
      ~install:(fun _ -> 100) ()
  in
  assert (result.Deps.exit_code = Some 1);
  assert (contains output "dependency install failed (exit 100)");
  assert (contains result.Deps.message "sudo apt install");

  print_endline "test_deps_install ok"
