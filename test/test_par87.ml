(* par87: CLI command/flag walk vs original v2.5.1.
   - deps first-run list only on real startup after parse
   - --=foo is a positional, service leaf completions help
   - --server shape validation + root connect/combined errors
   - machine update --standalone precedence
   - debug agents explore/plan/general parity with the binary *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let () =
  let dir = Filename.temp_file "lion-par87-test" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  Unix.putenv "HOME" dir;
  Unix.putenv "OPENCODE_DB" (Filename.concat dir "opencode.db");
  Unix.putenv "OPENCODE_CONFIG_DIR" (Filename.concat dir "config");
  Unix.putenv "XDG_CACHE_HOME" (Filename.concat dir "cache");
  Unix.putenv "XDG_DATA_HOME" (Filename.concat dir "data");
  Unix.putenv "XDG_STATE_HOME" (Filename.concat dir "state");
  Unix.putenv "OPENCODE_DISABLE_MODELS_FETCH" "1";
  let marker =
    Filename.concat dir "state/opencode/deps-checked"
  in
  let marker_alt =
    Filename.concat dir ".local/state/opencode/deps-checked"
  in
  let marker_exists () = Sys.file_exists marker || Sys.file_exists marker_alt in
  (* parse errors never consume the first-run deps list *)
  check "root missing value" (Cli.run [| "opencode"; "--session" |] = 1);
  check "run unknown flag"
    (Cli.run [| "opencode"; "run"; "--no-such-flag-xyz" |] = 1);
  check "serve bad port"
    (Cli.run [| "opencode"; "serve"; "--port"; "abc" |] = 1);
  check "mini missing value"
    (Cli.run [| "opencode"; "mini"; "--model" |] = 1);
  check "deps marker untouched by parse errors" (not (marker_exists ()));
  (* --=foo positional: root unknown directory, models arity *)
  check "root --=foo" (Cli.run [| "opencode"; "--=foo" |] = 1);
  check "models --=foo" (Cli.run [| "opencode"; "models"; "--=foo" |] = 1);
  check "deps marker still untouched" (not (marker_exists ()));
  (* --server shape validation is parse-level everywhere *)
  check "root --server bad shape"
    (Cli.run [| "opencode"; "--server"; "not a url" |] = 1);
  check "models --server bad shape"
    (Cli.run [| "opencode"; "models"; "--server"; "ftp://x" |] = 1);
  check "run --server bad port"
    (Cli.run [| "opencode"; "run"; "--server"; "example.com:abc"; "hi" |]
     = 1);
  (* root --server unreachable / combined *)
  check "root --server unreachable"
    (Cli.run [| "opencode"; "--server"; "http://127.0.0.1:9" |] = 1);
  check "root --server+standalone"
    (Cli.run
       [| "opencode"; "--server"; "http://127.0.0.1:9"; "--standalone" |]
     = 1);
  check "deps marker untouched by server failure" (not (marker_exists ()));
  (* service leaf completions errors use the leaf help *)
  check "service status --completions"
    (Cli.run [| "opencode"; "service"; "status"; "--completions" |] = 1);
  (* machine update: standalone refused before name validation *)
  check "machine update --standalone"
    (Cli.run [| "opencode"; "machine"; "update"; "--standalone" |] = 1);
  check "machine update x --all --standalone"
    (Cli.run
       [| "opencode"; "machine"; "update"; "x"; "--all"; "--standalone" |]
     = 1);
  (* debug agents parity with the v2.5.1 binary *)
  let agents = Agent.builtins ~home:dir () in
  let get id = List.find (fun (a : Agent.info) -> a.id = id) agents in
  let explore = get "explore" in
  check "explore prompt thoroughness line"
    (contains (Option.value explore.system ~default:"")
       "- Adapt your search approach based on the thoroughness level \
        specified by the caller");
  let general = get "general" in
  check "general subagent deny"
    (List.exists
       (fun (rule : Permission.rule) ->
         rule.action = "subagent" && rule.resource = "*"
         && rule.effect = Permission.Deny)
       general.permissions);
  let plan = get "plan" in
  (match plan.instructions with
   | Some (Agent.Selected_unselected { selected; _ }) ->
       check "plan selected wording"
         (contains selected
            "Discuss the plan with the user directly in the conversation.")
   | _ -> check "plan instructions present" false);
  print_endline "test_par87 ok"
