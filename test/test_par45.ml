(* par45: user-visible wording sweep. Original strings:
   app.tsx variants toast title "No variants available" +
   message; routes/session undo toast "Nothing to undo"
   (error, 3000ms); prompt /cd empty toast
   "Directory is required" (error). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_par45: " ^ name)

let contains needle lines =
  List.exists
    (fun line ->
      let n = String.length needle and m = String.length line in
      let rec go i =
        i + n <= m && (String.sub line i n = needle || go (i + 1))
      in
      go 0)
    lines

let mk () =
  let session = Session.create_new () in
  let tui = Tui.create ~color_enabled:false session in
  Tui_app.create ~width:100 ~height:30 tui

let lines state =
  Tui_app.render_lines ~color:false ~width:100 ~height:30 state

let () =
  let state, _ = Tui_app.dispatch_command (mk ())  "variant.list" in
  check "variants title" (contains "No variants available" (lines state));
  check "variants message"
    (contains "The current model does not support any variants."
       (lines state));
  let state, _ = Tui_app.dispatch_command (mk ())  "session.undo" in
  check "nothing to undo" (contains "Nothing to undo" (lines state));
  let state, action = Tui_app.submit_prompt (mk ())  "/cd" in
  check "cd empty continues" (action = Tui_app.Continue);
  check "directory required" (contains "Directory is required" (lines state));
  print_endline "test_par45 ok"
