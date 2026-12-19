(* Differential oracle for the app crate: prints the canonical
   lines from the OCaml original (lib/app.ml). *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let case_line tag (app : App.info) =
  Printf.printf "%s info=(%s,%s,%s) ua=%s\n" tag (esc app.name)
    (esc app.version) (esc app.channel)
    (esc (App.useragent app))

let () =
  case_line "A0" (App.make ());
  case_line "A1" (App.make ~name:"sdk" ~version:"1.2.3" ~channel:"beta" ());
  case_line "A2" (App.make ~name:"" ());
  case_line "A3" (App.make ~version:"" ());
  case_line "A4" (App.make ~channel:"" ());
  case_line "A5" (App.make ~name:"a/b" ~version:"v\n1" ~channel:"c\td" ());
  case_line "A6" (App.make ~name:"\xc3\xa9" ~version:"0.0.0" ~channel:"stable" ());
  case_line "A7" (App.make ~name:"opencode" ~version:"unknown" ~channel:"unknown" ())
