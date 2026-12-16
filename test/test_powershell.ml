open Ocaml_opencode_lib

(* Ported cases (original read as plain text only):
   - packages/core/test/shell-scan/powershell-syntax.test.ts
   - packages/core/test/shell-parse.test.ts PowerShell cases
   - packages/core/test/shell-parse-syntax.test.ts invocation/scriptblock
   - packages/core/test/shell-parse-parity.test.ts opaque reasons *)

let checks = ref 0

let check name condition =
  incr checks;
  if not condition then failwith ("FAILED: " ^ name)

let resources source =
  match Shell_analysis.scan_powershell source with
  | Shell_analysis.Scanned commands ->
      List.map (fun (c : Shell_analysis.command) -> c.resource) commands
  | Shell_analysis.Opaque reason ->
      failwith (source ^ " opaque: " ^ reason)

let opaque source =
  match Shell_analysis.scan_powershell source with
  | Shell_analysis.Opaque _ -> true
  | Shell_analysis.Scanned _ -> false

let parsed ?home ?(shell = "pwsh") ?(cwd = "/workspace") command =
  match Shell_analysis.parse ?home ~shell ~cwd command with
  | Shell_analysis.Parsed parsed -> parsed
  | Shell_analysis.Opaque_parse reason ->
      failwith (command ^ " opaque: " ^ reason)

let () =
  (* powershell-syntax: extracts command resources *)
  let cases =
    [
      ("$result = git status", [ "git status" ]);
      ("$result += (git status)", [ "git status" ]);
      ("[string]$result = git status", [ "git status" ]);
      ("$x = 1; $x++; git status", [ "git status" ]);
      ("$true; 1 + 2; 'literal'; git status", [ "git status" ]);
      ("${result}# ignored\ngit status", [ "git status" ]);
      ( "Write-Output { ${result}# ignored\ngit status }",
        [ "Write-Output { ${result}# ignored\ngit status }"; "git status" ] );
      ( "Switch-Branch main; Function-Name arg",
        [ "Switch-Branch main"; "Function-Name arg" ] );
      ("(git status)", [ "git status" ]);
      ("@(git status; git diff)", [ "git status"; "git diff" ]);
      ("$x = @{ status = git status; count = 1 }", [ "git status" ]);
      ( "if (Test-Path file) { git status } else { git diff }",
        [ "Test-Path file"; "git status"; "git diff" ] );
      ( "if ($true) { git status } elseif ($false) { git diff }",
        [ "git status"; "git diff" ] );
      ( "foreach ($file in (Get-ChildItem .)) { Get-Content $file }",
        [ "Get-ChildItem ."; "Get-Content $file" ] );
      ( "foreach ($file in Get-ChildItem .) { Get-Content $file }",
        [ "Get-ChildItem ."; "Get-Content $file" ] );
      ("for ($i = 0; $i -lt 2; $i++) { git status }", [ "git status" ]);
      ( "while (Test-Path file) { git status; break }",
        [ "Test-Path file"; "git status" ] );
      ("do { git status } until ($true)", [ "git status" ]);
      ( "function Get-Status { param($file); git status }; Get-Status",
        [ "git status"; "Get-Status" ] );
      ( "function Get-Status($file = (Get-Item .)) { git status }",
        [ "Get-Item ."; "git status" ] );
      ( "try { git status } catch { Write-Output $_ } finally { git diff }",
        [ "git status"; "Write-Output $_"; "git diff" ] );
      ("& { git status }", [ "& { git status }"; "git status" ]);
      ("return git status", [ "git status" ]);
      ("<# <# ignored } #> #> ignored\ngit status", [ "git status" ]);
      ("git <# ignored #> status", [ "git <# ignored #> status" ]);
      ( "Write-Output \"$(git status)\"",
        [ "Write-Output \"$(git status)\""; "git status" ] );
      ( "Write-Output \"$(Write-Output \"$(git status)\")\"",
        [
          "Write-Output \"$(Write-Output \"$(git status)\")\"";
          "Write-Output \"$(git status)\"";
          "git status";
        ] );
      ( "Write-Output @'\n$(not-a-command)\n'@; git status",
        [ "Write-Output @'\n$(not-a-command)\n'@"; "git status" ] );
      ( "Write-Output @\"\n$(git status)\n\"@",
        [ "Write-Output @\"\n$(git status)\n\"@"; "git status" ] );
      ( "cmd.exe --% $(literal) > literal.txt; still-literal\ngit status",
        [ "cmd.exe --% $(literal) > literal.txt; still-literal"; "git status" ]
      );
      ( "cmd.exe --% \"literal|still-literal\" | Write-Output done",
        [ "cmd.exe --% \"literal|still-literal\""; "Write-Output done" ] );
      ("Write-Output '--%' ; git status", [ "Write-Output '--%'"; "git status" ]);
      ( "Write-Output prefix--% literal; git status",
        [ "Write-Output prefix--% literal"; "git status" ] );
      ( "git status |\n\n# comment\nOut-String",
        [ "git status"; "Out-String" ] );
      ("ssh user@'host'", [ "ssh user@'host'" ]);
      ( "git clone git@'github.com':org/repo",
        [ "git clone git@'github.com':org/repo" ] );
      ("switch ($x) { default { git status } }", [ "git status" ]);
      ("switch ('a#b') { a#b { git status } }", [ "git status" ]);
      ( "[Parameter(Mandatory=$true)] param([string]$x = (git status)) git diff",
        [ "git status"; "git diff" ] );
      ("class C { [int]$x = (git status); [void] M() { git diff } }",
       [ "git status"; "git diff" ]);
      ("enum Color { Red; Green = 2 }; git status", [ "git status" ]);
      ("[IO.File]::Delete('C:\\victim')", [ "[IO.File]::Delete('C:\\victim')" ]);
      ( "[scriptblock]::Create(\"Remove-Item victim\").Invoke()",
        [
          "[scriptblock]::Create(\"Remove-Item victim\")";
          "[scriptblock]::Create(\"Remove-Item victim\").Invoke()";
        ] );
      ( "([scriptblock]::Create(\"Remove-Item victim\")).Invoke()",
        [
          "[scriptblock]::Create(\"Remove-Item victim\")";
          "([scriptblock]::Create(\"Remove-Item victim\")).Invoke()";
        ] );
      ( "$ExecutionContext.InvokeCommand.InvokeScript(\"Remove-Item victim\")",
        [ "$ExecutionContext.InvokeCommand.InvokeScript(\"Remove-Item victim\")" ]
      );
      ("Write-Output $proc.Kill()", [ "Write-Output $proc.Kill()"; "$proc.Kill()" ]);
      ( "$proc.'Kill'(); $proc.('Ki' + 'll')(); $proc?.Dispose()",
        [ "$proc.'Kill'()"; "$proc.('Ki' + 'll')()"; "$proc?.Dispose()" ] );
      ( "\"payload\" >> ~/.bashrc; (git status) > out.txt",
        [ "\"payload\" >> ~/.bashrc"; "(git status) > out.txt"; "git status" ] );
      ("Get-ChildItem; Write-Output done | Out-String",
       [ "Get-ChildItem"; "Write-Output done"; "Out-String" ]);
      ("git status; npm run test; docker compose up",
       [ "git status"; "npm run test"; "docker compose up" ]);
    ]
  in
  List.iter
    (fun (source, expected) ->
      check ("resources: " ^ source) (resources source = expected))
    cases;

  (* continuations *)
  List.iter
    (fun newline ->
      match Shell_analysis.scan_powershell ("git `" ^ newline ^ "\tstatus") with
      | Shell_analysis.Scanned [ c ] ->
          check "continuation words" (c.words = [ "git"; "status" ]);
          check "continuation raw" (c.raw_words = [ "git"; "status" ])
      | _ -> check "continuation scanned" false)
    [ "\n"; "\r"; "\r\n" ];

  (* backtick escapes *)
  (match
     Shell_analysis.scan_powershell
       "& \"Wr`ite-Output\" \"tab`tnewline`n`u{1f642}\" left`;right"
   with
   | Shell_analysis.Scanned [ c ] ->
       check "escape words"
         (c.words
         = [ "Write-Output"; "tab\tnewline\n\240\159\153\130"; "left;right" ]);
       check "escape raw"
         (c.raw_words
         = [
             "\"Wr`ite-Output\"";
             "\"tab`tnewline`n`u{1f642}\"";
             "left`;right";
           ])
   | _ -> check "escape scanned" false);

  (* word offsets *)
  (match
     Shell_analysis.scan_powershell
       "  & git\tstatus\t--short; Write-Output \"$(git\tlog)\""
   with
   | Shell_analysis.Scanned (first :: _ :: third :: _) ->
       check "wordEnds" (first.word_ends = [ 5; 12; 20 ]);
       check "nested resource" (third.resource = "git\tlog")
   | _ -> check "wordEnds scanned" false);

  (* statement head *)
  let statement_head source =
    match Shell_analysis.scan_powershell source with
    | Shell_analysis.Scanned commands -> (
        match
          List.find_opt
            (fun (c : Shell_analysis.command) ->
              match List.rev c.raw_words with
              | last :: _ -> String.length last > 0 && last.[0] = '{'
              | [] -> false)
            commands
        with
        | Some c -> Some c.statement_head
        | None -> None)
    | Shell_analysis.Opaque _ -> None
  in
  check "head foreach-object"
    (statement_head "ForEach-Object { git status }" = Some true);
  check "head after semi"
    (statement_head "git status; ForEach-Object { git diff }" = Some true);
  check "head after pipe"
    (statement_head "git status | ForEach-Object { git diff }" = Some false);
  check "head after &&"
    (statement_head "git status && ForEach-Object { git diff }" = Some false);
  check "head invocation"
    (statement_head "& ForEach-Object { git status }" = Some false);
  check "head percent" (statement_head "% { git status }" = Some true);

  (* opaque *)
  List.iter
    (fun source -> check ("opaque: " ^ source) (opaque source))
    [
      "if ($true) { git status";
      "Write-Output \"$(git status\"";
      "Write-Output @(git status";
      "Write-Output @'\nunclosed";
      "<# unclosed";
      "git status |\n# no operand";
      "Write-Output `u{110000}";
      "Write-Output `u{xyz}";
      "Write-Output \"unterminated";
      "git 12>bar";
      "Write-Output `";
    ];
  check "recursion bound"
    (opaque
       (String.concat "" (List.init 40 (fun _ -> "$("))
       ^ "git status"
       ^ String.concat "" (List.init 40 (fun _ -> ")"))));

  (* opaque reasons (parity) *)
  let reason source =
    match Shell_analysis.scan_powershell source with
    | Shell_analysis.Opaque r -> Some r
    | Shell_analysis.Scanned _ -> None
  in
  check "reason quote" (reason "Write-Output \"unterminated" = Some "unterminated-quote");
  check "reason redirect" (reason "git 12>bar" = Some "invalid-redirect");
  check "reason escape" (reason "Write-Output `" = Some "unterminated-escape");

  (* shell select *)
  check "ps pwsh" (Shell_analysis.is_powershell_shell "pwsh");
  check "ps path" (Shell_analysis.is_powershell_shell "/usr/local/bin/pwsh");
  check "ps windows"
    (Shell_analysis.is_powershell_shell
       "C:\\Program Files\\PowerShell\\7\\pwsh.exe");
  check "ps powershell.exe"
    (Shell_analysis.is_powershell_shell "powershell.exe");
  check "not ps bash" (not (Shell_analysis.is_powershell_shell "/bin/bash"));

  (* parse: declarations are not bash declarations *)
  let p = parsed "export X; unset X" in
  check "export resources"
    (List.map (fun (c : Shell_analysis.parsed_command) -> (c.resource, c.save)) p.commands
    = [ ("export X", "export *"); ("unset X", "unset *") ]);
  check "export directories" (p.directories = []);

  let p =
    parsed ~shell:"C:\\Program Files\\PowerShell\\7\\pwsh.exe"
      ~cwd:"C:\\workspace" "Get-ChildItem; Write-Output 'done'"
  in
  check "split case-insensitive"
    (List.map (fun (c : Shell_analysis.parsed_command) -> (c.resource, c.save)) p.commands
    = [
        ("Get-ChildItem", "Get-ChildItem *");
        ("Write-Output 'done'", "Write-Output *");
      ]);

  (* method calls *)
  let p =
    parsed ~cwd:"C:\\workspace"
      "[IO.File]::Delete(\"C:\\victim\"); $proc.Kill(); \"x\" >> ~/.bashrc"
  in
  check "method saves"
    (List.map (fun (c : Shell_analysis.parsed_command) -> (c.resource, c.save)) p.commands
    = [
        ("[IO.File]::Delete(\"C:\\victim\")", "[IO.File]::Delete(*");
        ("$proc.Kill()", "$proc.Kill(*");
        ("\"x\" >> ~/.bashrc", "\"x\" *");
      ]);

  (* directory parameters *)
  let p =
    parsed ~cwd:"C:\\workspace"
      "Set-Location -LiteralPath '..\\outside'; Get-ChildItem"
  in
  check "literalpath directory" (p.directories = [ "..\\outside" ]);

  let p =
    parsed ~home:"/home/test" ~shell:"/usr/local/bin/pwsh"
      "Set-Location \"$PWD/src\"; Set-Location $PSHOME"
  in
  check "pwd pshome directories"
    (p.directories = [ "/workspace/src"; "/usr/local/bin" ]);
  check "directory complete no commands" (p.commands = []);

  let p = parsed ~home:"/home/test" "Set-Location ~/src; cd ..\\outside" in
  check "tilde directory"
    (p.directories = [ "/home/test/src"; "..\\outside" ]);

  let p = parsed "Set-Location -Path C:\\tmp; Push-Location -StackName foo bar" in
  check "path directory" (p.directories = [ "C:\\tmp" ]);

  (* invocation approval *)
  let p = parsed "& $Command value" in
  check "invocation save"
    (List.map (fun (c : Shell_analysis.parsed_command) -> (c.resource, c.save)) p.commands
    = [ ("& $Command value", "& $Command *") ]);

  (* scriptblock callers: save matches resource (wildcard) *)
  List.iter
    (fun command ->
      let p = parsed command in
      List.iter
        (fun (c : Shell_analysis.parsed_command) ->
          check ("save matches: " ^ c.resource)
            (Permission.wildcard_match c.resource c.save))
        p.commands)
    [
      "ForEach-Object { Write-Output value }";
      "Write-Output before; ForEach-Object { Write-Output value }";
      "ForEach-Object { Write-Output value } | Write-Output done";
      "Write-Output before | ForEach-Object { Write-Output $_ }";
      "& ForEach-Object { Write-Output value }";
      "& 'ForEach-Object' { Write-Output value }";
      "% { Write-Output value }";
      "Where-Object { Write-Output value }";
    ];

  (* foreach statement-head block skipped in parse *)
  let p = parsed "foreach { git status }" in
  check "foreach block resources"
    (List.map (fun (c : Shell_analysis.parsed_command) -> c.resource) p.commands
    = [ "git status" ]);

  (* permissions requests *)
  (match
     Shell_analysis.requests ~shell:"pwsh" ~cwd:"/workspace"
       ~has_shell_deny:false "Set-Location /outside; git status"
   with
   | Shell_analysis.Requests [ ext; shell ] ->
       check "ext action" (ext.action = "external_directory");
       check "ext resources" (ext.resources = [ "/outside/*" ]);
       check "shell resources" (shell.resources = [ "git status" ]);
       check "shell save" (shell.save = Some [ "git status *" ])
   | _ -> check "requests shape" false);
  (match
     Shell_analysis.requests ~shell:"pwsh" ~cwd:"/workspace"
       ~has_shell_deny:true "Write-Output \"unterminated"
   with
   | Shell_analysis.Unverifiable message ->
       check "unverifiable message"
         (String.length message > 0
         && Shell_analysis.ps_contains_sub message "unterminated-quote")
   | _ -> check "unverifiable" false);
  (match
     Shell_analysis.requests ~shell:"pwsh" ~cwd:"/workspace"
       ~has_shell_deny:false "Write-Output \"unterminated"
   with
   | Shell_analysis.Requests [ ext; shell ] ->
       check "opaque ext" (ext.resources = [ "*" ] && ext.save = None);
       check "opaque shell"
         (shell.resources = [ "Write-Output \"unterminated" ]
         && shell.save = None && shell.reason = Some "unterminated-quote")
   | _ -> check "opaque requests shape" false);


  (* safety: backticks in single quotes cannot hide executions *)
  check "single-quote backtick"
    (resources "Write-Output '`'; Remove-Item victim; Write-Output '`'"
    = [ "Write-Output '`'"; "Remove-Item victim"; "Write-Output '`'" ]);
  check "expression comment"
    (resources "1#'\nRemove-Item victim\n#'" = [ "Remove-Item victim" ]);
  check "embedded redirect text"
    (resources "Write-Output x2>&1#'\nRemove-Item victim\n#'"
    = [ "Write-Output x2>"; "Remove-Item victim" ]);
  check "merge redirect"
    (resources "git status 2>&1; git diff" = [ "git status 2>&1"; "git diff" ]);
  check "label loop"
    (resources ":outer while ($true) { git status; break outer }"
    = [ "git status" ]);

  Printf.printf "test_powershell ok (%d checks)\n" !checks
