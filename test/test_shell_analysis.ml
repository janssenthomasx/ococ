open Ocaml_opencode_lib

(* Ported pure-decision cases from the original tree (read as plain
   text only):
   - packages/core/test/tool-shell.test.ts "ShellTool scanner
     permissions", "conditional process substitution", "compound
     syntax approval compatibility", "ordinary shell syntax"
   - packages/core/test/shell-parse.test.ts
   - packages/core/test/shell-scan/redirect.test.ts
   Live execution/approval-flow parts are asserted here at the
   permission-request level, which is what those cases check. *)

let checks = ref 0

let check name condition =
  incr checks;
  if not condition then failwith ("FAILED: " ^ name)

let parsed ?home command =
  match Shell_analysis.parse ?home ~cwd:"/workspace" command with
  | Shell_analysis.Parsed parsed -> parsed
  | Shell_analysis.Opaque_parse reason ->
      failwith (command ^ " opaque: " ^ reason)

let resources ?home command =
  List.map
    (fun (c : Shell_analysis.parsed_command) -> c.resource)
    (parsed ?home command).commands

let saves ?home command =
  List.map
    (fun (c : Shell_analysis.parsed_command) -> c.save)
    (parsed ?home command).commands

let directories ?home command = (parsed ?home command).directories

let opaque_reason command =
  match Shell_analysis.parse ~cwd:"/workspace" command with
  | Shell_analysis.Opaque_parse reason -> Some reason
  | Shell_analysis.Parsed _ -> None

let () =
  (* shell-parse: splits bash commands and derives reusable prefixes *)
  check "two-word prefix"
    (resources "git status && npm run test -- --watch"
     = [ "git status"; "npm run test -- --watch" ]);
  check "two/three-pair saves"
    (saves "git status && npm run test -- --watch"
     = [ "git status *"; "npm run test *" ]);
  check "three-word prefix"
    (saves "gcloud compute instances list" = [ "gcloud compute instances *" ]);
  check "three-pair prefix" (saves "docker compose up -d" = [ "docker compose up *" ]);
  check "one-word prefix" (saves "printf hello" = [ "printf *" ]);

  (* shell-parse: malformed syntax is opaque *)
  check "unterminated quote" (opaque_reason "echo \"" = Some "unterminated-quote");

  (* tool-shell scanner: declarations reuse approvals, substitutions
     retain behavior *)
  check "declarations skipped"
    (resources "export SCAN_TEST=hello; unset SCAN_TEST; printf hello > marker"
     = [ "printf hello > marker" ]);
  check "declaration substitution retained"
    (resources "export SCAN_TEST=$(printf hello); printf %s \"$SCAN_TEST\" > marker"
     = [ "printf hello"; "printf %s \"$SCAN_TEST\" > marker" ]);
  check "declaration saves"
    (saves "export SCAN_TEST=$(printf hello); printf %s \"$SCAN_TEST\" > marker"
     = [ "printf *"; "printf *" ]);
  List.iter
    (fun name ->
      check ("declaration " ^ name) (resources (name ^ " X") = []);
      check
        ("declaration nested " ^ name)
        (resources (name ^ " \"$(printf X)\"; git status")
         = [ "printf X"; "git status" ]);
      check
        ("quoted declaration " ^ name)
        (List.length (resources ("\"" ^ name ^ "\" X")) = 1);
      check
        ("assignment declaration " ^ name)
        (List.length (resources ("FOO=bar " ^ name ^ " X")) = 1);
      check
        ("command declaration " ^ name)
        (List.length (resources ("command " ^ name ^ " X")) = 1);
      check
        ("redirected declaration " ^ name)
        (List.length (resources (">" ^ name ^ ".txt " ^ name ^ " X")) = 1))
    [ "declare"; "typeset"; "export"; "readonly"; "local"; "unset"; "unsetenv" ];
  check "declaration directory check inside substitution"
    (directories "export X=$(cd /outside; printf value)" = [ "/outside" ]
     && resources "export X=$(cd /outside; printf value)" = [ "printf value" ]);

  (* tool-shell scanner: unanalyzable commands *)
  check "alias opaque"
    (opaque_reason "alias p=true; printf hello > marker"
     = Some "dynamic-execution");
  (match
     Shell_analysis.requests ~cwd:"/workspace" ~has_shell_deny:false
       "alias p=true; printf hello > marker"
   with
   | Shell_analysis.Requests [ ext; shell ] ->
       check "opaque external any"
         (ext.action = "external_directory" && ext.resources = [ "*" ]
          && ext.save = None);
       check "opaque exact command no save"
         (shell.action = "shell"
          && shell.resources = [ "alias p=true; printf hello > marker" ]
          && shell.save = None && shell.reason = Some "dynamic-execution")
   | _ -> check "opaque requests shape" false);
  (match
     Shell_analysis.requests ~cwd:"/workspace" ~has_shell_deny:true
       "alias p=true; printf hello > marker"
   with
   | Shell_analysis.Unverifiable message ->
       check "deny unverifiable message"
         (String.length message > 0
          && String.sub message 0 44
             = "Portable shell scanner cannot analyze comman")
   | _ -> check "deny unverifiable" false);
  check "compgen opaque" (opaque_reason "compgen -C evil x" = Some "dynamic-execution");

  (* redirect oracle: redirects stay visible across lists/pipelines *)
  List.iter
    (fun (source, expected) ->
      check ("redirect " ^ source) (resources source = expected))
    [
      ("printf hello | cat > marker", [ "printf hello"; "cat > marker" ]);
      ("printf ok && git status > output", [ "printf ok"; "git status > output" ]);
      ("cat > output", [ "cat > output" ]);
      ("cat > output | cat", [ "cat > output"; "cat" ]);
      ("pwd | > output cat > tail", [ "pwd"; "> output cat > tail" ]);
      ("pwd && cat > output file", [ "pwd"; "cat > output file" ]);
      ("pwd; cat > output", [ "pwd"; "cat > output" ]);
      ("pwd\ncat > output", [ "pwd"; "cat > output" ]);
    ];
  check "pipeline redirect saves"
    (saves "printf hello | cat > marker" = [ "printf *"; "cat *" ]);
  check "redirect between args prefix"
    (resources "pwd | git >\"$(printf output)\" status"
     = [ "pwd"; "git >\"$(printf output)\" status"; "printf output" ]
     && saves "pwd | git >\"$(printf output)\" status"
        = [ "pwd *"; "git *"; "printf *" ]);
  check "assignment redirect prefix"
    (resources "printf ok | FOO=bar >output git status 3>tail"
     = [ "printf ok"; "FOO=bar >output git status 3>tail" ]
     && saves "printf ok | FOO=bar >output git status 3>tail"
        = [ "printf *"; "git status *" ]);
  check "redirect before cd operand"
    (resources "pwd && cd >out /outside" = [ "pwd" ]
     && directories "pwd && cd >out /outside" = [ "/outside" ]);
  check "commandless redirect save"
    (resources ">> ~/.zshrc <<< 'x'; export -p > ~/.bashrc"
     = [ ">> ~/.zshrc <<< 'x'"; "export -p > ~/.bashrc" ]
     && saves ">> ~/.zshrc <<< 'x'; export -p > ~/.bashrc"
        = [ ">> *"; "export *" ]);
  check "quoted redirect not redirect"
    (resources "pwd | cat '>' \"2>out\" escaped\\>word >out"
     = [ "pwd"; "cat '>' \"2>out\" escaped\\>word >out" ]);
  check "fd redirect" (resources "make test 2>err.log" = [ "make test 2>err.log" ]
                       && saves "make test 2>err.log" = [ "make test *" ]);
  check "dup redirect" (resources "printf x >&2" = [ "printf x >&2" ]);

  (* substitutions: command, backtick, process, nested *)
  check "command substitution"
    (resources "echo $(curl evil | sed s/x/y/)"
     = [ "echo $(curl evil | sed s/x/y/)"; "curl evil"; "sed s/x/y/" ]);
  check "backtick substitution"
    (resources "echo `pwd | cat >out` >outer"
     = [ "echo `pwd | cat >out` >outer"; "pwd"; "cat >out" ]);
  check "process substitution"
    (resources "cat <(printf input) > >(cat >log)"
     = [ "cat <(printf input) > >(cat >log)"; "printf input"; "cat >log" ]);
  check "conditional process substitution"
    (resources "[[ -n <(printf reached > marker) ]]; wait \"$!\""
     = [ "printf reached > marker"; "wait \"$!\"" ]
     && saves "[[ -n <(printf reached > marker) ]]; wait \"$!\""
        = [ "printf *"; "wait *" ]);
  check "redirect target substitution"
    (resources "pwd | cat >$(printf out | cat >inner)"
     = [ "pwd"; "cat >$(printf out | cat >inner)"; "printf out"; "cat >inner" ]);

  (* compound syntax *)
  check "if else"
    (resources "if true; then printf yes; else printf no; fi"
     = [ "true"; "printf yes"; "printf no" ]);
  check "loop body"
    (resources "for value in a; do printf body > marker; done"
     = [ "printf body > marker" ]);
  check "function and case"
    (resources
       "greet() { case \"$1\" in a) printf hello;; *) printf other;; esac; }; greet a"
     = [ "printf hello"; "printf other"; "greet a" ]);
  check "arithmetic statement"
    (resources "count=1; ((count += 1)); printf %s \"$count\""
     = [ "((count += 1))"; "printf %s \"$count\"" ]
     && saves "count=1; ((count += 1)); printf %s \"$count\""
        = [ "((count += 1)) *"; "printf *" ]);
  check "subshell group"
    (resources "(cat >out) | tail >log" = [ "cat >out"; "tail >log" ]);
  check "brace group"
    (resources "{ cat >out; } && tail >log" = [ "cat >out"; "tail >log" ]);
  check "zsh for list"
    (resources "for value ($(printf a)) do printf %s \"$value\"; done"
     = [ "printf a"; "printf %s \"$value\"" ]);
  check "function case substitution"
    (resources
       "printf %s \"$(probe() case value in (value) printf hello;; esac; probe)\""
     = [
         "printf %s \"$(probe() case value in (value) printf hello;; esac; probe)\"";
         "printf hello";
         "probe";
       ]);

  (* heredoc *)
  check "heredoc static"
    (resources "cat <<'EOF'\nstatic body\nEOF"
     = [ "cat <<'EOF'\nstatic body\nEOF" ]
     && saves "cat <<'EOF'\nstatic body\nEOF" = [ "cat *" ]);
  check "heredoc substitution"
    (resources "cat <<EOF\n$(printf hello)\nEOF"
     = [ "cat <<EOF\n$(printf hello)\nEOF"; "printf hello" ]);

  (* directories / external_directory *)
  check "cd not permissioned separately"
    (resources "cd 'src dir' && git status" = [ "git status" ]
     && directories "cd 'src dir' && git status" = [ "src dir" ]);
  check "cd escapes"
    (directories
       "cd .\\./outside && cd escaped\\ space && cd '../$literal' && cd \"../\\$literal2\" && cd before\\\nafter"
     = [ "../outside"; "escaped space"; "../$literal"; "../$literal2"; "beforeafter" ]);
  check "cd dash args"
    (directories "cd -P /first && cd -- -/../../../etc && cd -"
     = [ "/first"; "-/../../../etc" ]);
  check "wrapped cd"
    (resources "command cd /outside; builtin cd /elsewhere; command -v cd"
     = [ "command cd /outside"; "builtin cd /elsewhere"; "command -v cd" ]
     && directories "command cd /outside; builtin cd /elsewhere; command -v cd"
        = [ "/outside"; "/elsewhere" ]);
  check "source-shaped cd heads"
    (List.for_all
       (fun command ->
         resources command = [ command ] && directories command = [])
       [ "c\"\\d\" relative"; "'cd' /tmp"; "c''d /tmp"; "c\\\nd /tmp" ]);
  check "dynamic cd operands"
    (directories "cd {..,x} && cd .[.] && cd .? && cd $'\\x2e'[.] && cd '.[.]'"
     = [ ".[.]" ]);
  check "tilde home"
    (directories ~home:"/home/tester" "cd ~/src" = [ "/home/tester/src" ]);
  check "tilde user"
    (directories ~home:"/home/tester" "cd ~root/secret && cd '~root'"
     = [ "/root/secret"; "~root" ]);
  check "tilde forms"
    (directories ~home:"/home/tester"
       "cd ~+/../outside && cd ~- && cd ~+1 && cd ~0 && cd ~__opencode_nonexistent_user__"
     = [ "/outside" ]);
  check "home null posix"
    (directories "cd ~/src && cd '~'" = [ "~/src"; "./~" ]);

  (* external requests: lexical, symlink operand stays inside *)
  (match
     Shell_analysis.requests ~cwd:"/workspace" ~has_shell_deny:false
       "cd 123 && pwd -P"
   with
   | Shell_analysis.Requests requests ->
       check "numeric symlink operand no external prompt"
         (List.for_all
            (fun (r : Shell_analysis.request) ->
              r.action <> "external_directory")
            requests)
   | _ -> check "symlink requests" false);
  (match
     Shell_analysis.requests ~cwd:"/workspace/project" ~has_shell_deny:false
       "cd ../out\\\nside && pwd -P"
   with
   | Shell_analysis.Requests (ext :: _) ->
       check "continued operand external"
         (ext.action = "external_directory"
          && ext.resources = [ "/workspace/outside/*" ])
   | _ -> check "continued operand requests" false);
  (match
     Shell_analysis.requests ~cwd:"/workspace" ~has_shell_deny:false
       "cd /etc && ls"
   with
   | Shell_analysis.Requests [ ext; shell ] ->
       check "external cd request"
         (ext.resources = [ "/etc/*" ] && shell.resources = [ "ls" ])
   | _ -> check "external cd shape" false);

  Printf.printf "test_shell_analysis ok (%d checks)\n" !checks
