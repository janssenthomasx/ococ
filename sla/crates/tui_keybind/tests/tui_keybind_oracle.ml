(* Differential oracle for tui_keybind: real lib/json.ml +
   lib/tui_keybind.ml. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b = 34 then Buffer.add_string buf "\\\""
      else if b = 92 then Buffer.add_string buf "\\\\"
      else if b >= 32 && b <= 126 then Buffer.add_char buf c
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let fmt_keys ks = "[" ^ String.concat "," (List.map esc ks) ^ "]"

let () =
  Printf.printf "count=%d\n" (List.length Tui_keybind.definitions);
  List.iter
    (fun (d : Tui_keybind.definition) ->
      Printf.printf "D %s|%s|%s\n" (esc d.name) (esc d.default)
        (esc d.description))
    Tui_keybind.definitions;
  let show_find name =
    match Tui_keybind.find name with
    | Some d ->
        Printf.printf "F %s => %s|%s\n" (esc name) (esc d.default)
          (esc d.description)
    | None -> Printf.printf "F %s => none\n" (esc name)
  in
  List.iter show_find [ "leader"; "app.exit"; "which-key.end"; "bogus.name"; "" ];
  let show_split tag key =
    Printf.printf "%s %s => %s\n" tag (esc key)
      (fmt_keys (Tui_keybind.split_keys key))
  in
  let show_splitd tag key =
    Printf.printf "%s %s => %s\n" tag (esc key)
      (fmt_keys (Tui_keybind.split_default key))
  in
  List.iter (show_split "SK")
    [
      "ctrl+p,ctrl+o";
      "none";
      "";
      " a , ,b ,none, c ";
      "none,ctrl+a";
      "\tctrl+x\n";
      "ctrl+a,,ctrl+b";
      " none ";
    ];
  List.iter (show_splitd "SD") [ "none"; "a,b"; "a,,b"; ""; " a , b " ];
  let show_value input =
    match Tui_keybind.keys_of_value (Json.parse_exn input) with
    | Some ks -> Printf.printf "V %s => %s\n" (esc input) (fmt_keys ks)
    | None -> Printf.printf "V %s => none\n" (esc input)
  in
  List.iter show_value
    [
      "false";
      "true";
      "\"none\"";
      "\"ctrl+a\"";
      "42";
      "null";
      "[\"ctrl+a\", {\"name\":\"x\",\"ctrl\":true}, {\"key\":\"ctrl+b\"}, {\"key\":{\"name\":\"y\",\"shift\":true,\"meta\":true}}, {\"key\":42}, {\"name\":\"z\",\"super\":true,\"hyper\":true,\"shift\":false}, 7, {\"key\":\"none\"}]";
      "{\"name\":\"q\",\"ctrl\":true,\"shift\":true}";
      "{\"key\":\"ctrl+c,ctrl+d\"}";
      "{\"foo\":1}";
      "{\"name\":\"w\",\"meta\":true,\"super\":true,\"hyper\":true,\"ctrl\":true,\"shift\":true}";
      "{\"key\":{\"name\":\"e\",\"ctrl\":false}}";
      "[]";
    ];
  let show_bindings tag bindings =
    List.iter
      (fun (name, ks) -> Printf.printf "%s %s=%s\n" tag (esc name) (fmt_keys ks))
      bindings
  in
  let b0 = Tui_keybind.resolve (Json.parse_exn "{}") in
  show_bindings "R0" b0;
  let b1 =
    Tui_keybind.resolve
      (Json.parse_exn
         "{\"keybinds\":{\"app.exit\":\"ctrl+q\",\"leader\":false,\"diff.help\":[\"shift+/\",\"?\"],\"session.new\":{\"name\":\"n\",\"ctrl\":true},\"bogus\":\"ctrl+z\",\"session.list\":42,\"prompt.editor\":\"none\"}}")
  in
  show_bindings "R1" b1;
  let b2 =
    Tui_keybind.resolve
      (Json.parse_exn "{\"keybinds\":{\"leader\":\"ctrl+a,ctrl+b\"}}")
  in
  Printf.printf "leader2=%s\n" (esc (Tui_keybind.leader_key b2));
  Printf.printf "leader0=%s\n" (esc (Tui_keybind.leader_key b0));
  Printf.printf "leader1=%s\n" (esc (Tui_keybind.leader_key b1));
  Printf.printf "leaderof=%s\n"
    (esc
       (Tui_keybind.leader_of
          (Json.parse_exn "{\"keybinds\":{\"leader\":\"ctrl+a,ctrl+b\"}}")));
  let show_expand leader key =
    Printf.printf "X %s %s => %s\n" (esc leader) (esc key)
      (esc (Tui_keybind.expand_leader ~leader key))
  in
  show_expand "ctrl+x" "<leader>q";
  show_expand "" "<leader>q";
  show_expand "ctrl+x" "a<leader>b<leader>";
  show_expand "ctrl+x" "<leader";
  show_expand "ctrl+x" "<leader><leader>";
  show_expand "ctrl+x" "ctrl+p";
  let show_norm key =
    Printf.printf "N %s => %s\n" (esc key)
      (esc (Tui_keybind.normalize_key key))
  in
  List.iter show_norm
    [
      "G";
      "g";
      "shift+?";
      "shift+/";
      "?";
      "ENTER";
      "enter";
      "ctrl+enter";
      "Ctrl+ENTER";
      "esc";
      "ctrl+esc";
      "pgup";
      "shift+pgdown";
      "PGUP";
      "xenter";
      "ctrl+xenter";
      "enterx";
      "A";
      "shift+A";
      "ctrl+pgup";
      "alt+esc";
      "";
      "ctrl+shift+tab";
    ];
  let show_match name key =
    Printf.printf "M %s %s => %d\n" (esc name) (esc key)
      (if Tui_keybind.matches b0 name key then 1 else 0)
  in
  show_match "app.exit" "ctrl+c";
  show_match "app.exit" "ctrl+d";
  show_match "app.exit" "q";
  show_match "app.exit" "ctrl+x";
  show_match "diff.help" "?";
  show_match "diff.help" "shift+/";
  show_match "diff.help" "shift+?";
  show_match "diff.last" "G";
  show_match "diff.last" "shift+g";
  show_match "diff.last" "end";
  show_match "session.interrupt" "esc";
  show_match "session.interrupt" "escape";
  show_match "bogus" "ctrl+c";
  show_match "prompt.autocomplete.select" "enter";
  show_match "prompt.autocomplete.select" "return";
  show_match "diff.page.down" "pgdown";
  show_match "diff.page.down" "pagedown";
  let show_leader bindings key =
    Printf.printf "L %s => %s\n" (esc key)
      (fmt_keys (Tui_keybind.leader_commands bindings key));
    (match Tui_keybind.leader_command bindings key with
    | Some c -> Printf.printf "LC => %s\n" (esc c)
    | None -> Printf.printf "LC => none\n");
    Printf.printf "IL %s => %d\n" (esc key)
      (if Tui_keybind.is_leader_key bindings key then 1 else 0)
  in
  List.iter (show_leader b0) [ "q"; "1"; "b"; "z"; "left"; "ctrl+x"; "e"; "Q" ];
  let b1f =
    Tui_keybind.resolve (Json.parse_exn "{\"keybinds\":{\"leader\":false}}")
  in
  show_leader b1f "q";
  Printf.printf "ILempty => %d\n"
    (if Tui_keybind.is_leader_key b1f "" then 1 else 0)
