open Ocaml_opencode_lib

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let () =
  assert (Completions.shells = [ "bash"; "zsh"; "fish"; "powershell"; "sh"; "pwsh" ]);
  let bash = Option.get (Completions.script "bash") in
  assert (String.length bash = 33080);
  assert (contains bash "###-begin-opencode-completions-###");
  assert (contains bash "Static completion script for Bash");
  assert (Completions.script "sh" = Some bash);
  let zsh = Option.get (Completions.script "zsh") in
  assert (String.length zsh = 22725);
  assert (contains zsh "#compdef opencode");
  let fish = Option.get (Completions.script "fish") in
  assert (String.length fish = 54981);
  assert (contains fish "Static completion script for Fish");
  let ps = Option.get (Completions.script "powershell") in
  assert (String.length ps = 33654);
  assert (contains ps "Static completion script for PowerShell");
  assert (Completions.script "pwsh" = Some ps);
  assert (Completions.script "tcsh" = None);
  assert (Completions.normalize "BASH" = None);
  assert (
    Completions.invalid_message "tcsh"
    = "Invalid value for flag --completions: \"tcsh\". Expected: \"bash\" | \"zsh\" | \"fish\" | \"powershell\" | \"sh\" | \"pwsh\"");
  assert (
    Completions.missing_message
    = "Missing value for flag --completions. Expected: bash | zsh | fish | powershell | sh | pwsh");
  print_endline "test_completions ok"
