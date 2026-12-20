(* Differential oracle for the formatter crate: runs the
   real lib/formatter.ml (with real Json, Global_paths and
   Which_util, plus mirror stubs for Config and Tool_edit)
   against a real file tree under ./root and real /bin/sh
   fake formatters. Mirrors formatter_harness.sla line for
   line; printed paths are normalized by stripping the
   root prefix so they match the SLA side's /fix paths. *)

let root = Sys.getcwd () ^ "/root"
let fix = root ^ "/fix"
let proj = fix ^ "/proj"
let bin_dir = fix ^ "/bin"
let cache_dir = fix ^ "/cache"
let pb = fix ^ "/pb"
let pb2 = fix ^ "/pb2"

let replace_all text from to_ =
  let length = String.length text and needle = String.length from in
  let buffer = Buffer.create length in
  let rec go index =
    if index + needle > length then
      Buffer.add_substring buffer text index (length - index)
    else if String.sub text index needle = from then begin
      Buffer.add_string buffer to_;
      go (index + needle)
    end
    else begin
      Buffer.add_char buffer text.[index];
      go (index + 1)
    end
  in
  go 0;
  Buffer.contents buffer

let norm text = replace_all text root ""

let print_line text = print_endline (norm text)

(* ---- injected getenv / npm_which / log ---- *)

let getenv_table = ref []
let getenv_fn name = List.assoc_opt name !getenv_table

let set_getenv pairs = getenv_table := pairs

let npm_table = ref []
let npm_fn package = List.assoc_opt package !npm_table

let set_npm pairs = npm_table := pairs

let logs = ref []
let log_fn message = logs := !logs @ [ message ]

(* ---- filesystem helpers ---- *)

let rec mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" then ()
  else if Sys.file_exists dir then ()
  else begin
    mkdir_p (Filename.dirname dir);
    Unix.mkdir dir 0o755
  end

let write_file path text =
  mkdir_p (Filename.dirname path);
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let remove_file path =
  try Sys.remove path with Sys_error _ -> ()

let script path body =
  write_file path ("#!/bin/sh\n" ^ body);
  Unix.chmod path 0o755

let read_file path =
  let channel = open_in_bin path in
  let buffer = Buffer.create 256 in
  (try
     while true do
       Buffer.add_channel buffer channel 256
     done
   with End_of_file -> ());
  close_in channel;
  Buffer.contents buffer

let make_svc configured =
  Formatter.create ~directory:proj ~worktree:fix ~bin:bin_dir
    ~cache_dir ~getenv:getenv_fn ~npm_which:npm_fn ~log:log_fn
    ?configured ()

let make_svc_default_npm configured =
  Formatter.create ~directory:proj ~worktree:fix ~bin:bin_dir
    ~cache_dir ~getenv:getenv_fn ~log:log_fn ?configured ()

(* ---- print helpers ---- *)

let opt_str = function Some value -> value | None -> "-"

let cmd_str = function
  | Some cmd -> String.concat " " cmd
  | None -> "-"

let env_str env =
  String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) env)

let print_registry svc label =
  let formatters = Formatter.formatters svc in
  print_line
    (Printf.sprintf "REG %s n=%d" label (List.length formatters));
  List.iter
    (fun (f : Formatter.info) ->
      print_line
        (Printf.sprintf "F %s id=%d ext=[%s] env=[%s] cmd=%s" f.name
           f.id
           (String.concat "," f.extensions)
           (env_str f.environment)
           (cmd_str (Formatter.command svc f))))
    formatters

let print_names svc label =
  let names =
    List.map
      (fun (f : Formatter.info) -> Printf.sprintf "%s#%d" f.name f.id)
      (Formatter.formatters svc)
  in
  print_line
    (Printf.sprintf "NAMES %s [%s]" label (String.concat "," names))

let print_logs label =
  List.iter
    (fun message -> print_line (Printf.sprintf "LOG %s %s" label message))
    !logs;
  logs := []

let print_cmd svc label name =
  let found =
    List.find_opt
      (fun (f : Formatter.info) -> f.name = name)
      (Formatter.formatters svc)
  in
  let text =
    match found with
    | Some f -> cmd_str (Formatter.command svc f)
    | None -> "absent"
  in
  print_line (Printf.sprintf "CMD %s %s = %s" label name text)

let print_file svc label local filepath =
  let result = Formatter.file svc ~local filepath in
  print_line
    (Printf.sprintf "FILE %s %s = %s" label filepath
       (if result then "true" else "false"));
  print_logs label

let entry_plain name : Config.formatter_entry =
  {
    disabled = None;
    command = None;
    environment = None;
    extensions = None;
  }

(* ---- S0 ---- *)

let s0_pure () =
  print_line "== S0";
  List.iter
    (fun path ->
      print_line
        (Printf.sprintf "ext %s -> [%s]" path (Formatter.extension path)))
    [
      "/a/b.ml"; "a"; ".hidden"; "a."; "/x/.ml"; "a.tar.gz"; "..";
      "/a.b/c"; "/a/b.c/d.e"; "";
    ];
  List.iter
    (fun (text, from, to_) ->
      print_line
        (Printf.sprintf "rep %s -> %s" text
           (Formatter.replace_first text ~from ~to_)))
    [
      ("$FILE$FILE", "$FILE", "/f");
      ("nope", "$FILE", "/f");
      ("abc", "", "/f");
      ("aXbXc", "X", "YY");
    ];
  List.iter
    (fun path ->
      print_line
        (Printf.sprintf "dir %s -> %s" path (Formatter.dirname path)))
    [ "/a/b/c"; "/a"; "/"; "a"; "/a/b/"; "."; "/a//b" ];
  List.iter
    (fun (text, needle) ->
      print_line
        (Printf.sprintf "contains %s / %s -> %s" text needle
           (if Formatter.contains text needle then "true" else "false")))
    [ ("hello", "ell"); ("hello", ""); ("hello", "z"); ("", "x") ];
  List.iter
    (fun text ->
      print_line
        (Printf.sprintf "int %s -> %s" text
           (match int_of_string_opt text with
            | Some value -> string_of_int value
            | None -> "-")))
    [
      "10"; "007"; "0x3"; "0X1f"; "abc"; "+3"; "-2"; "1_0"; "0b101";
      "0o17"; "9999999999999999999999"; ""; "3.5"; "_3";
    ];
  write_file (fix ^ "/t.txt") "";
  write_file (fix ^ "/a/t.txt") "";
  write_file (fix ^ "/a/b/c/t.txt") "";
  let up start stop =
    String.concat "," (Formatter.find_up ~start ~stop "t.txt")
  in
  print_line (Printf.sprintf "up1 [%s]" (up (fix ^ "/a/b/c") fix));
  print_line (Printf.sprintf "up2 [%s]" (up (fix ^ "/a/b") "/other"));
  print_line
    (Printf.sprintf "up3 [%s]" (up (fix ^ "/a/b/c") (fix ^ "/a/b/c")));
  remove_file (fix ^ "/t.txt");
  remove_file (fix ^ "/a/t.txt");
  remove_file (fix ^ "/a/b/c/t.txt")

let s0_env () =
  set_getenv [ ("PATH", pb2); ("MYVAR", "getv") ];
  let env =
    Formatter.environment_array ~getenv:getenv_fn
      [ ("MYVAR", "over"); ("NEW", "1") ]
  in
  Array.iter (fun entry -> print_line ("env " ^ entry)) env;
  let env2 = Formatter.environment_array ~getenv:getenv_fn [] in
  Array.iter (fun entry -> print_line ("env2 " ^ entry)) env2;
  set_getenv [ ("PATH", pb) ]

let s0_which_case label command =
  print_line
    (Printf.sprintf "which %s %s = %s" label command
       (opt_str (Formatter.which ~getenv:getenv_fn ~bin:bin_dir command)))

let s0_which () =
  script (pb ^ "/gofmt") "exit 0\n";
  script (bin_dir ^ "/zig") "exit 0\n";
  write_file (pb ^ "/mix") "not a script\n";
  Unix.chmod (pb ^ "/mix") 0o644;
  script (pb2 ^ "/mix") "exit 0\n";
  mkdir_p (pb ^ "/dircmd");
  script (Sys.getcwd () ^ "/dotfmt") "exit 0\n";
  set_getenv [ ("PATH", pb ^ ":" ^ pb2) ];
  s0_which_case "a" "gofmt";
  s0_which_case "a" "zig";
  s0_which_case "a" "mix";
  s0_which_case "a" "dircmd";
  s0_which_case "a" (pb ^ "/gofmt");
  s0_which_case "a" "/fix/nope";
  s0_which_case "a" "absent";
  set_getenv [ ("PATH", ":" ^ pb) ];
  s0_which_case "b" "dotfmt";
  s0_which_case "b" "gofmt";
  set_getenv [ ("PATH", pb ^ "/") ];
  s0_which_case "c" "gofmt";
  set_getenv [ ("Path", pb2) ];
  s0_which_case "d" "gofmt";
  s0_which_case "d" "zig";
  set_getenv [ ("PATH", pb) ];
  remove_file (pb ^ "/gofmt");
  remove_file (bin_dir ^ "/zig");
  remove_file (pb ^ "/mix");
  remove_file (pb2 ^ "/mix");
  (try Unix.rmdir (pb ^ "/dircmd") with Unix.Unix_error _ -> ());
  remove_file (Sys.getcwd () ^ "/dotfmt")

(* ---- rich tree ---- *)

let rich_tree () =
  write_file (proj ^ "/package.json")
    "{\"dependencies\":{\"oxfmt\":\"1\"},\"devDependencies\":{\"prettier\":\"2\"}}";
  write_file (fix ^ "/package.json")
    "{\"devDependencies\":{\"prettier\":\"9\"}}";
  write_file (proj ^ "/biome.jsonc") "{}";
  write_file (fix ^ "/.clang-format") "";
  write_file (proj ^ "/pyproject.toml") "[tool.ruff]\n";
  write_file (proj ^ "/.ocamlformat") "";
  write_file (proj ^ "/composer.json")
    "{\"require-dev\":{\"laravel/pint\":\"^1\"}}";
  set_npm
    [
      ("prettier", fix ^ "/npm/prettier");
      ("oxfmt", fix ^ "/npm/oxfmt");
      ("@biomejs/biome", fix ^ "/npm/biome");
    ];
  script (pb ^ "/gofmt") "if [ -f failflag ]; then exit 1; fi\nexit 0\n";
  script (pb ^ "/mix") "exit 0\n";
  script (pb ^ "/zig") "exit 0\n";
  script (pb ^ "/clang-format") "exit 0\n";
  script (pb ^ "/ktlint") "exit 0\n";
  script (pb ^ "/ruff")
    "c=0\nif [ -f ruff_code ]; then c=$(/bin/cat ruff_code); fi\n\
     if [ \"$c\" = sig ]; then kill -SEGV $$; fi\nexit \"$c\"\n";
  script (pb ^ "/air")
    "/bin/cat air_help.txt 2>/dev/null\n\
     c=0\nif [ -f air_help_code ]; then c=$(/bin/cat air_help_code); fi\n\
     if [ \"$c\" = sig ]; then kill -SEGV $$; fi\nexit \"$c\"\n";
  write_file (proj ^ "/air_help.txt") "R language formatter\nmore\n";
  script (pb ^ "/uv")
    "if [ \"$1\" = format ] && [ \"$2\" = --help ]; then\n\
     c=0\nif [ -f uv_help_code ]; then c=$(/bin/cat uv_help_code); fi\n\
     exit \"$c\"\nfi\n\
     c=0\nif [ -f uv_code ]; then c=$(/bin/cat uv_code); fi\nexit \"$c\"\n";
  script (pb ^ "/rubocop") "exit 2\n";
  script (pb ^ "/standardrb") "exit 0\n";
  script (pb ^ "/htmlbeautifier") "exit 0\n";
  script (pb ^ "/dart") "exit 0\n";
  script (pb ^ "/ocamlformat") "exit 0\n";
  script (pb ^ "/terraform") "exit 0\n";
  script (pb ^ "/latexindent") "exit 0\n";
  script (pb ^ "/gleam") "exit 0\n";
  script (pb ^ "/shfmt") "exit 0\n";
  script (pb ^ "/nixfmt") "exit 0\n";
  script (pb ^ "/rustfmt") "exit 0\n";
  script (pb ^ "/ormolu") "exit 0\n";
  script (pb ^ "/cljfmt") "exit 0\n";
  script (pb ^ "/dfmt") "exit 0\n";
  script (pb ^ "/myfmt") "exit 0\n";
  script (pb ^ "/prettierx") "exit 0\n";
  script (pb ^ "/zeta") "exit 0\n";
  script (pb ^ "/gofmt2") "exit 0\n";
  script (pb ^ "/late") "exit 0\n";
  script (fix ^ "/npm/oxfmt") "exit 1\n";
  script (fix ^ "/npm/prettier")
    "printf '%s\\n%s\\n%s\\n%s' \"$BUN_BE_BUN\" \"$MYVAR\" \
     \"${FOO:--}\" \"${NOPE:--}\" > envseen.txt\nexit 0\n";
  script (proj ^ "/vendor/bin/pint") "exit 0\n"

(* ---- S1 ---- *)

let s1_registry () =
  print_line "== S1";
  print_registry (make_svc None) "none";
  print_registry
    (make_svc (Some (Config.Formatter_bool false)))
    "false";
  print_registry
    (make_svc (Some (Config.Formatter_bool true)))
    "true-bare";
  rich_tree ();
  let entries =
    [
      ("gofmt", { (entry_plain "gofmt") with disabled = Some true });
      ( "prettier",
        {
          (entry_plain "prettier") with
          command = Some [ pb ^ "/prettierx"; "--write"; "$FILE" ];
        } );
      ( "myfmt",
        {
          (entry_plain "myfmt") with
          command = Some [ "myfmt"; "$FILE" ];
          extensions = Some [ ".txt"; ".md" ];
          environment = Some [ ("A", "1") ];
        } );
      ( "ruff",
        {
          (entry_plain "ruff") with
          extensions = Some [ ".py"; ".pyw" ];
        } );
      ( "biome",
        {
          (entry_plain "biome") with
          environment = Some [ ("FOO", "bar"); ("BUN_BE_BUN", "0") ];
        } );
      ("ghost", entry_plain "ghost");
      ("zig", { (entry_plain "zig") with disabled = Some false });
    ]
  in
  print_registry
    (make_svc (Some (Config.Formatter_entries entries)))
    "entries"

(* ---- S2 ---- *)

let s2_sweep () =
  print_line "== S2";
  print_registry
    (make_svc (Some (Config.Formatter_bool true)))
    "rich";
  write_file (proj ^ "/package.json") "{bad";
  let svc1 = make_svc (Some (Config.Formatter_bool true)) in
  print_cmd svc1 "v1" "prettier";
  print_cmd svc1 "v1" "oxfmt";
  write_file (proj ^ "/package.json") "{\"name\":\"x\"}";
  let svc2 = make_svc (Some (Config.Formatter_bool true)) in
  print_cmd svc2 "v2" "prettier";
  print_cmd svc2 "v2" "oxfmt";
  write_file (proj ^ "/package.json")
    "{\"dependencies\":{\"oxfmt\":\"1\"},\"devDependencies\":{\"prettier\":\"2\"}}";
  set_npm
    [
      ("oxfmt", fix ^ "/npm/oxfmt");
      ("@biomejs/biome", fix ^ "/npm/biome");
    ];
  let svc3 = make_svc (Some (Config.Formatter_bool true)) in
  print_cmd svc3 "v3" "prettier";
  set_npm
    [
      ("prettier", fix ^ "/npm/prettier");
      ("oxfmt", fix ^ "/npm/oxfmt");
      ("@biomejs/biome", fix ^ "/npm/biome");
    ];
  remove_file (proj ^ "/biome.jsonc");
  let svc4 = make_svc (Some (Config.Formatter_bool true)) in
  print_cmd svc4 "v4a" "biome";
  write_file (fix ^ "/biome.json") "{}";
  let svc4b = make_svc (Some (Config.Formatter_bool true)) in
  print_cmd svc4b "v4b" "biome";
  remove_file (fix ^ "/biome.json");
  write_file (proj ^ "/biome.jsonc") "{}";
  remove_file (fix ^ "/.clang-format");
  let svc9 = make_svc (Some (Config.Formatter_bool true)) in
  print_cmd svc9 "v9a" "clang-format";
  write_file (fix ^ "/.clang-format") "";
  remove_file (pb ^ "/clang-format");
  let svc9b = make_svc (Some (Config.Formatter_bool true)) in
  print_cmd svc9b "v9b" "clang-format";
  script (pb ^ "/clang-format") "exit 0\n"

let s2_ruff () =
  write_file (proj ^ "/pyproject.toml") "[build]\n";
  write_file (proj ^ "/requirements.txt") "ruff==1\n";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "ruff-a" "ruff";
  remove_file (proj ^ "/requirements.txt");
  write_file (proj ^ "/pyproject.toml") "[tool.ruff]\n";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "ruff-b" "ruff";
  remove_file (proj ^ "/pyproject.toml");
  write_file (proj ^ "/ruff.toml") "";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "ruff-c" "ruff";
  remove_file (proj ^ "/ruff.toml");
  write_file (proj ^ "/Pipfile") "source\n";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "ruff-d" "ruff";
  remove_file (proj ^ "/Pipfile");
  write_file (proj ^ "/pyproject.toml") "[build]\n";
  write_file (fix ^ "/requirements.txt") "ruff\n";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "ruff-e" "ruff";
  remove_file (fix ^ "/requirements.txt");
  write_file (proj ^ "/pyproject.toml") "[tool.ruff]\n";
  remove_file (pb ^ "/ruff");
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "ruff-f" "ruff";
  script (pb ^ "/ruff")
    "c=0\nif [ -f ruff_code ]; then c=$(/bin/cat ruff_code); fi\n\
     if [ \"$c\" = sig ]; then kill -SEGV $$; fi\nexit \"$c\"\n"

let s2_air_uv_pint () =
  write_file (proj ^ "/air_help.txt") "R language tool\n";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "air-a" "air";
  write_file (proj ^ "/air_help.txt") "head\nR language formatter\n";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "air-b" "air";
  write_file (proj ^ "/air_help.txt") "R language formatter\n";
  write_file (proj ^ "/air_help_code") "1";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "air-c" "air";
  write_file (proj ^ "/air_help_code") "sig";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "air-d" "air";
  remove_file (proj ^ "/air_help_code");
  write_file (proj ^ "/air_help.txt") "R language formatter\nmore\n";
  write_file (proj ^ "/uv_help_code") "1";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "uv-a" "uv";
  remove_file (proj ^ "/uv_help_code");
  write_file (fix ^ "/composer.json")
    "{\"require\":{\"laravel/pint\":\"1\"}}";
  write_file (proj ^ "/composer.json") "{bad";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "pint-a" "pint";
  write_file (proj ^ "/composer.json") "{}";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "pint-b" "pint";
  write_file (proj ^ "/composer.json")
    "{\"require\":{\"laravel/pint\":\"1\"}}";
  print_cmd
    (make_svc (Some (Config.Formatter_bool true)))
    "pint-c" "pint";
  remove_file (fix ^ "/composer.json");
  write_file (proj ^ "/composer.json")
    "{\"require-dev\":{\"laravel/pint\":\"^1\"}}"

let s2_cache () =
  remove_file (pb ^ "/mix");
  let svc = make_svc (Some (Config.Formatter_bool true)) in
  print_cmd svc "cache-a" "mix";
  script (pb ^ "/mix") "exit 0\n";
  print_cmd svc "cache-b" "mix";
  print_cmd svc "cache-c" "gofmt";
  remove_file (pb ^ "/gofmt");
  print_cmd svc "cache-d" "gofmt";
  script (pb ^ "/gofmt") "if [ -f failflag ]; then exit 1; fi\nexit 0\n"

(* ---- S3 ---- *)

let s3_file () =
  print_line "== S3";
  let svc = make_svc (Some (Config.Formatter_bool true)) in
  print_file svc "go" true (proj ^ "/a.go");
  write_file (proj ^ "/ruff_code") "1";
  print_file svc "py" true (proj ^ "/a.py");
  write_file (proj ^ "/ruff_code") "sig";
  write_file (proj ^ "/uv_code") "3";
  print_file svc "py-sig" true (proj ^ "/a.py");
  write_file (proj ^ "/ruff_code") "1";
  remove_file (proj ^ "/uv_code");
  print_file svc "rb" true (proj ^ "/a.rb");
  print_file svc "remote" false (proj ^ "/a.go");
  print_file svc "xyz" true (proj ^ "/a.xyz");
  print_file svc "dotfile" true (proj ^ "/.ml");
  print_file svc "upper" true (proj ^ "/a.ML");
  print_file svc "ml" true (proj ^ "/a.ml");
  print_file svc "php" true (proj ^ "/a.php");
  write_file (proj ^ "/failflag") "";
  print_file svc "go-again" true (proj ^ "/a.go");
  remove_file (proj ^ "/failflag");
  remove_file (proj ^ "/ruff_code")

let s3_custom () =
  let entries =
    [
      ( "myfmt",
        {
          (entry_plain "myfmt") with
          command = Some [ "myfmt"; "--file=$FILE"; "$FILE$FILE" ];
          extensions = Some [ ".txt"; ".md" ];
        } );
      ( "nopefmt",
        {
          (entry_plain "nopefmt") with
          command = Some [ "/fix/nope/fmt"; "$FILE" ];
          extensions = Some [ ".zz"; ".zz2" ];
        } );
    ]
  in
  let svc = make_svc (Some (Config.Formatter_entries entries)) in
  print_file svc "txt" true (proj ^ "/a.txt");
  print_file svc "zz" true (proj ^ "/a.zz")

let flatten_newlines text =
  let rec go text guard =
    if guard >= 10 || not (Formatter.contains text "\n") then text
    else go (Formatter.replace_first text ~from:"\n" ~to_:"," ) (guard + 1)
  in
  go text 0

let s3_env_capture () =
  let svc = make_svc (Some (Config.Formatter_bool true)) in
  set_getenv [ ("PATH", pb); ("MYVAR", "getv") ];
  print_file svc "js" true (proj ^ "/a.js");
  print_line
    (Printf.sprintf "envseen js [%s]"
       (flatten_newlines (read_file (proj ^ "/envseen.txt"))));
  let entries =
    [
      ( "prettier",
        {
          (entry_plain "prettier") with
          environment = Some [ ("FOO", "bar"); ("BUN_BE_BUN", "0") ];
        } );
    ]
  in
  let svc2 = make_svc (Some (Config.Formatter_entries entries)) in
  print_file svc2 "js2" true (proj ^ "/a.js");
  print_line
    (Printf.sprintf "envseen js2 [%s]"
       (flatten_newlines (read_file (proj ^ "/envseen.txt"))));
  set_getenv [ ("PATH", pb) ]

(* ---- S4 ---- *)

let s4_transforms () =
  print_line "== S4";
  let svc = make_svc (Some (Config.Formatter_bool true)) in
  Formatter.transform svc (fun editor ->
      editor.set
        (Formatter.make_info ~name:"zeta"
           ~extensions:[ ".zeta"; ".z" ]
           ~enabled:(fun () -> Some [ "zeta"; "$FILE" ])
           ());
      editor.remove "zig";
      editor.set
        (Formatter.make_info ~name:"gofmt"
           ~extensions:[ ".go"; ".gofmt" ]
           ~enabled:(fun () -> Some [ "gofmt2"; "$FILE" ])
           ()));
  print_names svc "t1";
  print_cmd svc "t1" "zeta";
  print_cmd svc "t1" "gofmt";
  print_cmd svc "t1" "zig";
  print_file svc "zeta" true (proj ^ "/a.zeta");
  print_file svc "go2" true (proj ^ "/a.go");
  print_cmd svc "t2" "mix";
  remove_file (pb ^ "/mix");
  print_cmd svc "t3" "mix";
  Formatter.set_configured svc (Some (Config.Formatter_bool true));
  print_names svc "t4";
  print_cmd svc "t4" "mix";
  script (pb ^ "/mix") "exit 0\n";
  let entries =
    [ ("gofmt", { (entry_plain "gofmt") with disabled = Some true }) ]
  in
  Formatter.set_configured svc (Some (Config.Formatter_entries entries));
  print_names svc "t5";
  print_cmd svc "t5" "gofmt";
  Formatter.set_configured svc None;
  print_names svc "t6";
  Formatter.transform svc (fun editor ->
      editor.remove "zeta";
      editor.set
        (Formatter.make_info ~name:"late"
           ~extensions:[ ".late"; ".l" ]
           ~enabled:(fun () -> Some [ "late"; "$FILE" ])
           ()));
  print_names svc "t7";
  Formatter.set_configured svc (Some (Config.Formatter_bool true));
  print_names svc "t8"

(* ---- S5 ---- *)

let npm_case label package =
  print_line
    (Printf.sprintf "npm %s %s = %s" label package
       (opt_str
          (Formatter.npm_which_default ~cache_dir ~getenv:getenv_fn
             ~bin:bin_dir package)))

let npm_root package =
  cache_dir ^ "/npm/" ^ Formatter.npm_cache_key package

let npm_gen_dir package generation = npm_root package ^ "/" ^ generation

let npm_bin_dir package generation =
  npm_gen_dir package generation ^ "/node_modules/.bin"

let npm_manifest package generation =
  npm_gen_dir package generation ^ "/node_modules/" ^ package
  ^ "/package.json"

let touch path =
  mkdir_p (Filename.dirname path);
  write_file path ""

let s5_npm () =
  print_line "== S5";
  script (pb ^ "/npm")
    "pkg=\"\"\nprefix=\"\"\nprev=\"\"\n\
     for a in \"$@\"; do\n\
     if [ \"$prev\" = --prefix ]; then prefix=\"$a\"; fi\n\
     prev=\"$a\"\npkg=\"$a\"\ndone\n\
     if [ \"$pkg\" = failpkg ]; then exit 1; fi\n\
     /bin/mkdir -p \"$prefix/node_modules/.bin\"\n\
     : > \"$prefix/node_modules/.bin/$pkg\"\nexit 0\n";
  mkdir_p (npm_gen_dir "prettier" "1");
  mkdir_p (npm_gen_dir "prettier" "abc");
  touch (npm_bin_dir "prettier" "2" ^ "/prettier");
  touch (npm_bin_dir "prettier" "2" ^ "/x");
  touch (npm_bin_dir "prettier" "10" ^ "/prettier");
  let _svc = make_svc_default_npm (Some (Config.Formatter_bool true)) in
  npm_case "n1" "prettier";
  write_file (npm_manifest "prettier" "10") "{\"bin\":{\"other\":\"x\"}}";
  npm_case "n13" "prettier";
  touch (npm_bin_dir "oxfmt" "2" ^ "/aaa");
  touch (npm_bin_dir "oxfmt" "2" ^ "/bbb");
  write_file (npm_manifest "oxfmt" "2")
    "{\"bin\":{\"other\":\"x\",\"oxfmt\":\"y\"}}";
  npm_case "n2" "oxfmt";
  write_file (npm_manifest "oxfmt" "2")
    "{\"bin\":{\"zzz\":\"x\",\"aaa\":\"y\"}}";
  npm_case "n3" "oxfmt";
  write_file (npm_manifest "oxfmt" "2") "{\"bin\":\"bin/cli.js\"}";
  npm_case "n4" "oxfmt";
  (* hd dirs are pre-created by the runner so its readdir
     probe matches; create only when absent. *)
  if not (Sys.file_exists (npm_bin_dir "hdpkg" "1")) then begin
    touch (npm_bin_dir "hdpkg" "1" ^ "/bbb");
    touch (npm_bin_dir "hdpkg" "1" ^ "/aaa")
  end;
  npm_case "n5" "hdpkg";
  if not (Sys.file_exists (npm_bin_dir "hdpkg2" "1")) then begin
    touch (npm_bin_dir "hdpkg2" "1" ^ "/bbb");
    touch (npm_bin_dir "hdpkg2" "1" ^ "/aaa")
  end;
  write_file (npm_manifest "hdpkg2" "1") "{bad";
  npm_case "n6" "hdpkg2";
  touch (npm_bin_dir "@biomejs/biome" "1" ^ "/biome");
  touch (npm_bin_dir "@biomejs/biome" "1" ^ "/other");
  write_file (npm_manifest "@biomejs/biome" "1")
    "{\"bin\":{\"biome\":\"x\"}}";
  npm_case "n7a" "@biomejs/biome";
  write_file (npm_manifest "@biomejs/biome" "1") "{\"bin\":\"cli.js\"}";
  npm_case "n7b" "@biomejs/biome";
  npm_case "n8" "newpkg";
  print_line
    (Printf.sprintf "manifest newpkg [%s]"
       (Formatter.replace_first
          (read_file (npm_gen_dir "newpkg" "1" ^ "/package.json"))
          ~from:"\n" ~to_:""));
  npm_case "n9" "failpkg";
  touch (npm_bin_dir "hexpkg" "0x3" ^ "/hexbin");
  touch (npm_bin_dir "hexpkg" "2" ^ "/hexpkg");
  npm_case "n11" "hexpkg";
  touch (npm_bin_dir "zpkg" "007" ^ "/zpkg");
  touch (npm_bin_dir "zpkg" "5" ^ "/zpkg");
  npm_case "n12" "zpkg";
  remove_file (pb ^ "/npm");
  npm_case "n10" "neverpkg";
  script (pb ^ "/npm") "exit 0\n";
  let svc2 = make_svc_default_npm (Some (Config.Formatter_bool true)) in
  print_cmd svc2 "svc" "prettier";
  print_cmd svc2 "svc" "biome"

(* ---- S6 ---- *)

let s6_defaults () =
  print_line "== S6";
  let svc =
    Formatter.create ~directory:proj ~worktree:fix ~getenv:getenv_fn
      ~npm_which:npm_fn ~log:log_fn
      ~configured:(Config.Formatter_bool true) ()
  in
  print_line
    (Printf.sprintf "defaults cache=%s bin=%s" svc.cache_dir svc.bin);
  let paths =
    Global_paths.of_env (fun name ->
        List.assoc_opt name
          [
            ("HOME", root ^ "/fixhome");
            ("XDG_CACHE_HOME", fix ^ "/xdg");
          ])
  in
  let svc2 =
    Formatter.create ~directory:proj ~worktree:fix ~bin:paths.bin
      ~cache_dir:paths.cache ~getenv:getenv_fn ~npm_which:npm_fn
      ~log:log_fn ~configured:(Config.Formatter_bool true) ()
  in
  print_line
    (Printf.sprintf "xdg cache=%s bin=%s" svc2.cache_dir svc2.bin);
  let svc3 =
    Formatter.of_config ~directory:proj ~worktree:fix
      { Config.formatter = Some (Config.Formatter_bool true) }
  in
  let formatters = Formatter.formatters svc3 in
  print_line
    (Printf.sprintf "of_config n=%d first=%s last=%s"
       (List.length formatters)
       (List.hd formatters).name
       (List.nth formatters (List.length formatters - 1)).name);
  let svc4 =
    Formatter.of_config ~directory:proj ~worktree:fix
      { Config.formatter = None }
  in
  print_line
    (Printf.sprintf "of_config none n=%d"
       (List.length (Formatter.formatters svc4)))

let () =
  set_getenv [ ("PATH", pb) ];
  mkdir_p proj;
  s0_pure ();
  s0_env ();
  s0_which ();
  s1_registry ();
  s2_sweep ();
  s2_ruff ();
  s2_air_uv_pint ();
  s2_cache ();
  s3_file ();
  s3_custom ();
  s3_env_capture ();
  s4_transforms ();
  s5_npm ();
  s6_defaults ();
  print_line "DONE"
