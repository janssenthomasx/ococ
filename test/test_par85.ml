(* par85 umbrella: each tool audited against original v2.5.1.
   Detailed coverage lives in test_par85a (read/write/edit/patch),
   test_par85b (shell/glob/grep/cd), test_par85c
   (webfetch/websearch/question/todowrite/skill/subagent) and
   test_par85d (namespace/media/request_secret/classify).
   This file pins the fixed built-in tool inventory: original has
   99 fixed tools (13 base + 9 direct + opencode 18 + machine 5 +
   automation 6 + console_watch 4 + browser 44); ococ has no extra
   built-in tool and is missing only browser.*/console_watch.*. *)
open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par85: " ^ name)

let () =
  let names =
    List.map
      (fun (d : Tool_loop.definition) -> d.Tool_loop.name)
      Tool_loop.registry
  in
  let has name = List.mem name names in
  List.iter
    (fun name -> check ("has " ^ name) (has name))
    [
      "read"; "write"; "edit"; "patch"; "shell"; "glob"; "grep";
      "webfetch"; "websearch"; "question"; "todowrite"; "skill";
      "subagent"; "wait"; "cancel"; "request_secret";
      "generate_image"; "generate_video"; "cd"; "classify";
    ];
  check "no bash tool" (not (has "bash"));
  check "no task tool" (not (has "task"));
  check "no multiedit" (not (has "multiedit"));
  check "no apply_patch" (not (has "apply_patch"));
  check "no plan tool" (not (has "plan"));
  check "no lsp tool" (not (has "lsp"));
  print_endline "par85 ok"
