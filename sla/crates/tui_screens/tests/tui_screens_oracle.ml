let esc s = String.concat "" (List.init (String.length s) (fun i -> match s.[i] with '\\' -> "\\\\" | '\n' -> "\\n" | '\r' -> "\\r" | c when Char.code c < 32 || Char.code c >= 127 -> Printf.sprintf "\\x%02x" (Char.code c) | c -> String.make 1 c))
let () =
  Printf.printf "open %d %s\n" Tui_screens.open_recent_limit (esc Tui_screens.open_title);
  Printf.printf "basename %s\n" (Tui_screens.basename "/a/b/c.txt");
  Printf.printf "wrap %s\n" (String.concat "|" (Tui_screens.wrap_words 10 "hello world from screens"));
  Printf.printf "scroll %s\n" (let _, shown = Tui_screens.scroll_window ~max_height:2 ~offset:1 ["a";"b";"c";"d"] in String.concat "," shown);
  Printf.printf "reset %s\n" (esc (Tui_screens.format_reset_time 3661000.));
  Printf.printf "go %s\n" Tui_screens.go_url;
  ()
