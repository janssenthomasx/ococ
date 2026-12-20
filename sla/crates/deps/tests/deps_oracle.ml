(* Oracle for the deps differential. The runner builds the
   fixture tree under FIXDIR (tool dirs with executable and
   non-executable files, a directory named like a tool,
   ripgrep download layouts, state dirs). PATH and
   OPENCODE_RIPGREP_PATH in the environment point into the
   fixture for the real-env cases. *)

let fix = Sys.getenv "FIXDIR"

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line name value = Printf.printf "%s=%s\n" name value
let opt = function Some s -> s | None -> "-"
let bstr b = if b then "true" else "false"

let bin1 = fix ^ "/bin1"
let bin2 = fix ^ "/bin2"
let gbin = fix ^ "/gbin"
let gbin2 = fix ^ "/gbin2"
let empty = fix ^ "/empty"

let () =
  line "ft1" (opt (Deps.find_tool ~path:(Some bin1) "sqlite3"));
  line "ft2" (opt (Deps.find_tool ~path:(Some bin1) "rg"));
  line "ft3" (opt (Deps.find_tool ~path:(Some bin1) "git"));
  line "ft4" (opt (Deps.find_tool ~path:(Some bin1) "curl"));
  line "ft5" (opt (Deps.find_tool ~path:(Some bin1) "nope"));
  line "ft6" (opt (Deps.find_tool ~path:(Some bin1) "ffmpeg"));
  line "ft7" (opt (Deps.find_tool ~path:(Some bin1) ~bin:(Some gbin) "zstd"));
  line "ft8" (opt (Deps.find_tool ~path:(Some bin1) ~bin:(Some gbin) "rg"));
  line "ft9" (opt (Deps.find_tool ~path:(Some empty) ~bin:(Some gbin2) "rg"));
  line "ft10" (opt (Deps.find_tool ~path:(Some empty) ~bin:(Some gbin) "rg"));
  line "ft11"
    (opt
       (Deps.find_tool ~path:(Some bin1)
          ~getenv:(Some (fun n ->
            if n = "OPENCODE_FFMPEG_PATH" then Some (bin2 ^ "/rg") else None))
          "ffmpeg"));
  line "ft12"
    (opt
       (Deps.find_tool ~path:(Some bin1)
          ~getenv:(Some (fun n ->
            if n = "OPENCODE_FFMPEG_PATH" then Some (bin1 ^ "/rg") else None))
          "ffmpeg"));
  line "ft13"
    (opt
       (Deps.find_tool ~path:(Some bin1)
          ~getenv:(Some (fun n ->
            if n = "OPENCODE_FFMPEG_PATH" then Some "" else None))
          "ffmpeg"));
  line "ft14"
    (opt
       (Deps.find_tool ~path:(Some bin1)
          ~getenv:(Some (fun n ->
            if n = "OPENCODE_RIPGREP_PATH" then Some (bin2 ^ "/rg") else None))
          "rg"));
  line "ft15"
    (opt
       (Deps.find_tool ~path:(Some bin1)
          ~getenv:(Some (fun n ->
            if n = "OPENCODE_RIPGREP_PATH" then Some (bin1 ^ "/rg") else None))
          "rg"));
  line "ft16" (opt (Deps.find_tool "sqlite3"));
  line "ft17" (opt (Deps.find_tool "rg"));
  line "ft18" (opt (Deps.find_tool ~path:(Some bin1) "rg"));
  line "ft19" (opt (Deps.find_in_path ~path:(Some bin2) "brew"));
  line "ft20" (opt (Deps.find_tool ~path:(Some bin1) (bin1 ^ "/curl")));
  line "ft21" (opt (Deps.find_tool ~path:(Some bin1) (bin1 ^ "/rg")));
  line "pr1" (bstr (Deps.present ~path:(Some bin1) "sqlite3"));
  line "pr2" (bstr (Deps.present ~path:(Some bin1) "rg"));
  line "miss1"
    (String.concat ","
       (List.map (fun d -> d.Deps.name)
          (Deps.missing ~path:(Some bin1) (Deps.required_deps @ Deps.optional_deps))));
  line "miss2"
    (String.concat ","
       (List.map (fun d -> d.Deps.name)
          (Deps.missing ~path:(Some bin1) ~bin:(Some gbin)
             (Deps.required_deps @ Deps.optional_deps))));
  let mgr = function
    | Some Deps.Apt -> "apt"
    | Some Deps.Brew -> "brew"
    | Some Deps.Pacman -> "pacman"
    | Some Deps.Dnf -> "dnf"
    | None -> "-"
  in
  line "mgr1" (mgr (Deps.detect_manager ~path:(Some bin1) ()));
  line "mgr2" (mgr (Deps.detect_manager ~path:(Some bin2) ()));
  line "mgr3" (mgr (Deps.detect_manager ~path:(Some empty) ()));
  line "mgr4" (mgr (Deps.detect_manager ~path:(Some (bin1 ^ ":" ^ bin2)) ()));
  line "pkg1" (Deps.package_name Deps.Apt "rg");
  line "pkg2" (Deps.package_name Deps.Brew "sqlite3");
  line "pkg3" (Deps.package_name Deps.Apt "sqlite3");
  line "pkg4" (Deps.package_name Deps.Dnf "curl");
  line "hint1" (Deps.install_hint ~path:(Some bin1) [ "sqlite3"; "rg" ]);
  line "hint2" (Deps.install_hint ~path:(Some bin2) [ "sqlite3"; "rg" ]);
  line "hint3" (Deps.install_hint ~path:(Some empty) [ "sqlite3"; "rg" ]);
  let argv_str = function
    | Some a -> String.concat " " a
    | None -> "-"
  in
  line "argv1"
    (argv_str (Deps.install_argv ~path:(Some bin1) ~euid:1000 Deps.Apt [ "sqlite3" ]));
  line "argv2"
    (argv_str (Deps.install_argv ~path:(Some bin1) ~euid:0 Deps.Apt [ "sqlite3" ]));
  line "argv3"
    (argv_str (Deps.install_argv ~path:(Some bin2) ~euid:1000 Deps.Brew [ "sqlite3" ]));
  line "argv4"
    (argv_str (Deps.install_argv ~path:(Some empty) ~euid:1000 Deps.Apt [ "sqlite3" ]));
  line "argv5"
    (argv_str (Deps.install_argv ~path:(Some bin1) ~euid:1000 Deps.Pacman [ "rg" ]));
  line "argv6"
    (argv_str (Deps.install_argv ~path:(Some bin1) ~euid:1000 Deps.Dnf [ "curl"; "git" ]));
  let show_check name (code, message) =
    line name
      ((match code with Some c -> string_of_int c | None -> "-")
       ^ "|" ^ esc message)
  in
  show_check "chk1" (Deps.check ~path:(Some bin1) ());
  show_check "chk2" (Deps.check ~path:(Some empty) ());
  show_check "chk3" (Deps.check ~path:(Some bin1) ~bin:(Some gbin) ());
  show_check "chk4" (Deps.check ~path:(Some (fix ^ "/bin5")) ());
  line "frm1" (esc (Deps.first_run_message ~path:(Some bin1) ()));
  line "frm2" (esc (Deps.first_run_message ~path:(Some bin1) ~hint:false ()));
  line "frm3" (esc (Deps.first_run_message ~path:(Some (fix ^ "/bin5")) ()));
  line "mlm1"
    (esc
       (Deps.missing_list_message
          [
            { Deps.name = "sqlite3"; purpose = "db"; required = true };
            { Deps.name = "rg"; purpose = "grep"; required = false };
          ]));
  line "yes1" (bstr (Deps.yes_answer None));
  line "yes2" (bstr (Deps.yes_answer (Some "y")));
  line "yes3" (bstr (Deps.yes_answer (Some " YES ")));
  line "yes4" (bstr (Deps.yes_answer (Some "n")));
  line "yes5" (bstr (Deps.yes_answer (Some "")));
  line "yes6" (bstr (Deps.yes_answer (Some "yes please")));
  line "yes7" (bstr (Deps.yes_answer (Some "\tYes\n")));
  line "ri1" (string_of_int (Deps.run_install []));
  line "ri2" (string_of_int (Deps.run_install [ "/nonexistent-prog-xyz" ]))

let () =
  let state1 = fix ^ "/state1" in
  (match Deps.first_run ~path:(Some bin1) ~state_dir:state1 () with
   | Some m -> line "fr1" ("some:" ^ esc m)
   | None -> line "fr1" "none");
  line "fr1.marker"
    (if Sys.file_exists (state1 ^ "/deps-checked") then "yes" else "no");
  (match Deps.first_run ~path:(Some bin1) ~state_dir:state1 () with
   | Some _ -> line "fr2" "some"
   | None -> line "fr2" "none");
  (match Deps.first_run ~path:(Some bin1) ~state_dir:(fix ^ "/state2") () with
   | Some _ -> line "fr3" "some"
   | None -> line "fr3" "none")

let write_exec path =
  let oc = open_out_bin path in
  output_string oc "x";
  close_out oc;
  Unix.chmod path 0o755

let gate_case name ~state_dir ~path ~interactive ~answers ~creates ~code ~euid =
  let writes = ref [] in
  let answers = ref answers in
  let ran = ref [] in
  let read_line () =
    match !answers with
    | a :: rest ->
        answers := rest;
        a
    | [] -> None
  in
  let write s = writes := s :: !writes in
  let run_command argv =
    ran := String.concat " " argv :: !ran;
    List.iter write_exec creates;
    code
  in
  let result =
    Deps.gate ~path:(Some path) ~state_dir ~interactive ~read_line ~write ~run_command
      ~euid ()
  in
  List.iteri
    (fun i w -> line (Printf.sprintf "%s.w%d" name i) (esc w))
    (List.rev !writes);
  line (name ^ ".ran") (String.concat ";" (List.rev !ran));
  line (name ^ ".result")
    ((match result.exit_code with Some c -> string_of_int c | None -> "-")
     ^ "|" ^ esc result.message)

let () =
  let bin3 = fix ^ "/bin3" in
  gate_case "g1" ~state_dir:(fix ^ "/state3") ~path:bin3 ~interactive:true
    ~answers:[ Some "y" ]
    ~creates:
      [
        bin3 ^ "/sqlite3"; bin3 ^ "/curl"; bin3 ^ "/zstd"; bin3 ^ "/gzip";
        bin3 ^ "/ffmpeg"; bin3 ^ "/git"; bin3 ^ "/openssl"; bin3 ^ "/rg";
      ]
    ~code:0 ~euid:1000;
  gate_case "g2" ~state_dir:(fix ^ "/state4") ~path:(fix ^ "/bin4")
    ~interactive:true ~answers:[] ~creates:[] ~code:0 ~euid:1000;
  gate_case "g3" ~state_dir:(fix ^ "/state2") ~path:empty ~interactive:true
    ~answers:[] ~creates:[] ~code:0 ~euid:1000;
  gate_case "g4" ~state_dir:(fix ^ "/state5") ~path:(fix ^ "/bin5")
    ~interactive:true ~answers:[] ~creates:[] ~code:0 ~euid:1000;
  gate_case "g5" ~state_dir:(fix ^ "/state6") ~path:(fix ^ "/bin6")
    ~interactive:true ~answers:[ Some "n" ] ~creates:[] ~code:0 ~euid:0;
  gate_case "g6" ~state_dir:(fix ^ "/state2") ~path:(fix ^ "/bin6")
    ~interactive:true ~answers:[] ~creates:[] ~code:0 ~euid:0;
  gate_case "g7" ~state_dir:(fix ^ "/state7") ~path:(fix ^ "/bin6")
    ~interactive:false ~answers:[] ~creates:[] ~code:0 ~euid:0;
  let bin8 = fix ^ "/bin8" in
  gate_case "g8" ~state_dir:(fix ^ "/state8") ~path:bin8 ~interactive:true
    ~answers:[ Some "yes" ] ~creates:[] ~code:3 ~euid:1000
