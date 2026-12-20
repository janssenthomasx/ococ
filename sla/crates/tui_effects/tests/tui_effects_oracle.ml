(* Oracle for tui_effects: runs the real lib/tui_effects.ml against
   the real lib/json.ml and a stub Tui_dialogs carrying the real
   settings registry surface. Host effects run for real in a temp
   dir (config load/save, mkdir_p) or through the injectable
   clipboard hooks; open_url runs against this machine's opener
   files and prints its probe. *)

let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if code >= 32 && code < 127 && c <> '\\' then Buffer.add_char b c
      else Buffer.add_string b (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents b

let hex s =
  let b = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents b

let json s = match Json.parse s with Ok j -> j | Error e -> failwith e.Json.message

let render_value = function
  | Tui_dialogs.SBool b -> "bool:" ^ string_of_bool b
  | Tui_dialogs.SString s -> "str:" ^ esc s
  | Tui_dialogs.SNumber f -> Printf.sprintf "num:%Lx" (Int64.bits_of_float f)

let render_opt_value = function
  | None -> "none"
  | Some v -> "some(" ^ render_value v ^ ")"

let render_opt_str = function None -> "none" | Some s -> "some(" ^ esc s ^ ")"

let tmp = "/tmp/te-oracle-work"

let norm s =
  let rec go i =
    if i + String.length tmp <= String.length s
       && String.sub s i (String.length tmp) = tmp then
      "TMP" ^ go (i + String.length tmp)
    else if i < String.length s then String.make 1 s.[i] ^ go (i + 1)
    else ""
  in
  go 0

let write_file path text =
  let ch = open_out_bin path in
  output_string ch text;
  close_out ch

let read_back path =
  match Tui_effects.read_file path with
  | Some text -> esc text
  | None -> "<missing>"

let () =
  ignore (Sys.command ("rm -rf " ^ tmp));
  Unix.mkdir tmp 0o755;
  (* json_of_setting_value *)
  let jv v =
    Printf.printf "jv %s -> %s\n" (render_value v)
      (Json.to_string (Tui_effects.json_of_setting_value v))
  in
  jv (Tui_dialogs.SBool true);
  jv (Tui_dialogs.SBool false);
  jv (Tui_dialogs.SString "opencode");
  jv (Tui_dialogs.SNumber 3.0);
  jv (Tui_dialogs.SNumber 0.4);
  jv (Tui_dialogs.SNumber 2000.0);
  jv (Tui_dialogs.SNumber 3.14159265);
  jv (Tui_dialogs.SNumber 100000.5);
  jv (Tui_dialogs.SNumber 0.00001234);
  jv (Tui_dialogs.SNumber 1234567.0);
  jv (Tui_dialogs.SNumber (-2.5));
  jv (Tui_dialogs.SNumber 0.0001);
  jv (Tui_dialogs.SNumber 999999.5);
  jv (Tui_dialogs.SNumber 1e20);
  jv (Tui_dialogs.SNumber 1e30);
  jv (Tui_dialogs.SNumber (-1e20));
  jv (Tui_dialogs.SNumber nan);
  jv (Tui_dialogs.SNumber infinity);
  jv (Tui_dialogs.SNumber 0.0);
  jv (Tui_dialogs.SNumber (-0.0));
  (* setting_value_of_json *)
  let sv s =
    Printf.printf "sv %s -> %s\n" (esc s)
      (render_opt_value (Tui_effects.setting_value_of_json (json s)))
  in
  sv "true";
  sv "\"hi\"";
  sv "0.4";
  sv "\"0.4\"";
  sv "1e3";
  sv "[]";
  sv "null";
  sv "{}";
  let svn raw =
    Printf.printf "svn %s -> %s\n" (esc raw)
      (render_opt_value
         (Tui_effects.setting_value_of_json (Json.Number raw)))
  in
  svn "1_0.5";
  svn "0x1p4";
  svn "inf";
  svn "Infinity";
  svn "nan";
  svn "+.5";
  svn "5.";
  svn " 1.5";
  svn "1.5 ";
  svn "0x10";
  svn "1e+3";
  svn "-0";
  svn "abc";
  svn "";
  svn "1e";
  svn "0x";
  svn "0x1.8p1";
  svn "1_000";
  svn "_1";
  svn "1__0";
  svn "1_.5";
  svn "1._5";
  svn "0b101";
  svn "1e999";
  svn "1e-999";
  svn "00.5";
  svn "-.5";
  svn "+1";
  svn "0X1P4";
  svn "INF";
  svn "NaN";
  svn "infinityx";
  svn "1e-3";
  svn "0.30000000000000004";
  (* get_path / set_path *)
  let cfg = json "{\"a\":{\"b\":1,\"c\":[1,2]},\"d\":\"x\"}" in
  let gp path =
    Printf.printf "gp [%s] -> %s\n" (String.concat "," path)
      (match Tui_effects.get_path cfg path with
       | Some j -> Json.to_string j
       | None -> "none")
  in
  gp [];
  gp [ "a" ];
  gp [ "a"; "b" ];
  gp [ "a"; "c" ];
  gp [ "a"; "z" ];
  gp [ "d"; "e" ];
  gp [ "z" ];
  let sp j path v =
    Printf.printf "sp %s [%s] %s -> %s\n" (Json.to_string j)
      (String.concat "," path) (Json.to_string v)
      (Json.to_string (Tui_effects.set_path j path v))
  in
  sp cfg [ "a"; "b" ] (json "9");
  sp cfg [ "a"; "new" ] (json "true");
  sp cfg [ "new"; "deep" ] (json "\"v\"");
  sp cfg [ "d"; "e" ] (json "1");
  sp cfg [ "e" ] (json "[]");
  sp (json "5") [ "a" ] (json "1");
  sp (json "5") [ "a"; "b" ] (json "1");
  sp cfg [] (json "\"root\"");
  sp cfg [ "a"; "c"; "x" ] (json "0");
  (* merge_records *)
  let mg a b =
    Printf.printf "mg %s + %s -> %s\n" (Json.to_string (json a))
      (Json.to_string (json b))
      (Json.to_string (Tui_effects.merge_records (json a) (json b)))
  in
  mg "{\"a\":1,\"b\":{\"x\":1,\"y\":2}}" "{\"b\":{\"y\":3,\"z\":4},\"c\":5}";
  mg "{\"a\":{\"x\":1}}" "{\"a\":5}";
  mg "{\"a\":5}" "{\"a\":{\"x\":1}}";
  mg "5" "{\"a\":1}";
  mg "{\"a\":1}" "5";
  mg "{}" "{}";
  mg "{\"a\":[1]}" "{\"a\":[2,3]}";
  (* load_config *)
  let lc label path env_content =
    Unix.putenv "OPENCODE_CLI_CONFIG_CONTENT" env_content;
    Printf.printf "lc %s -> %s\n" label
      (Json.to_string (Tui_effects.load_config path))
  in
  lc "missing" (tmp ^ "/none/cli.json") "";
  write_file (tmp ^ "/cli.json") "{\"theme\":{\"name\":\"x\"},\"n\":1}";
  lc "file" (tmp ^ "/cli.json") "";
  lc "env-merge" (tmp ^ "/cli.json") "{\"n\":2,\"extra\":true}";
  lc "env-invalid" (tmp ^ "/cli.json") "{oops";
  lc "env-nonobj" (tmp ^ "/cli.json") "[1,2]";
  lc "env-empty" (tmp ^ "/cli.json") "";
  write_file (tmp ^ "/tui.json") "{\"legacy\":true}";
  Unix.mkdir (tmp ^ "/leg") 0o755;
  write_file (tmp ^ "/leg/tui.json") "{\"legacy\":1}";
  lc "legacy" (tmp ^ "/leg/cli.json") "";
  lc "legacy-noncli" (tmp ^ "/leg/other.json") "";
  write_file (tmp ^ "/bad.json") "{broken";
  lc "badjson" (tmp ^ "/bad.json") "";
  write_file (tmp ^ "/arr.json") "[3,4]";
  lc "arrayfile" (tmp ^ "/arr.json") "";
  Unix.putenv "OPENCODE_CLI_CONFIG_CONTENT" "";
  (* stored_of_config *)
  let setting path =
    {
      Tui_dialogs.title = "T";
      category = "C";
      path;
      description = "D";
      default = Tui_dialogs.SBool false;
    }
  in
  let st j path =
    Printf.printf "st %s [%s] -> %s\n" (Json.to_string (json j))
      (String.concat "," path)
      (render_opt_value
         (Tui_effects.stored_of_config (json j) (setting path)))
  in
  st "{\"theme\":{\"name\":\"x\"}}" [ "theme"; "name" ];
  st "{\"theme\":{}}" [ "theme"; "name" ];
  st "{\"n\":0.4}" [ "n" ];
  st "{\"n\":[1]}" [ "n" ];
  st "{\"n\":\"s\"}" [ "n" ];
  (* find_setting *)
  let fs id =
    Printf.printf "fs %s -> %s\n" id
      (match Tui_effects.find_setting id with
       | Some s -> s.Tui_dialogs.title ^ "/" ^ s.Tui_dialogs.category
       | None -> "none")
  in
  fs "theme.name";
  fs "session.tps";
  fs "scroll.speed";
  fs "nope";
  fs "theme";
  fs "debug.devtools";
  fs "mouse";
  (* mkdir_p *)
  let mp dir =
    let chain =
      let rec build d =
        if d = tmp || d = "." || d = "" || d = "/" then []
        else build (Filename.dirname d) @ [ d ]
      in
      build dir
    in
    let before = List.map Sys.file_exists chain in
    Tui_effects.mkdir_p dir;
    let created =
      List.filter_map
        (fun (d, was) -> if (not was) && Sys.file_exists d then Some d else None)
        (List.combine chain before)
    in
    Printf.printf "mp %s -> [%s]\n" (norm dir)
      (String.concat "," (List.map norm created))
  in
  mp (tmp ^ "/a/b/c");
  mp (tmp ^ "/a/b");
  mp (tmp ^ "/a");
  mp "";
  mp ".";
  mp (tmp ^ "/x/y/");
  (* save_setting *)
  let ss label path config path_keys value =
    let result =
      Tui_effects.save_setting ~path config (setting path_keys) value
    in
    Printf.printf "ss %s cfg=%s file=%s tmp=%b\n" label
      (Json.to_string result) (read_back path)
      (Sys.file_exists (path ^ ".tmp"))
  in
  ss "new" (tmp ^ "/cfg/cli.json") (json "{}") [ "theme"; "name" ]
    (Tui_dialogs.SString "dracula");
  ss "update" (tmp ^ "/cfg/cli.json")
    (json "{\"theme\":{\"name\":\"x\",\"mode\":\"dark\"},\"n\":1}")
    [ "theme"; "name" ] (Tui_dialogs.SString "y");
  ss "number" (tmp ^ "/cfg/cli.json") (json "{}") [ "scroll"; "speed" ]
    (Tui_dialogs.SNumber 3.0);
  ss "bool" (tmp ^ "/deep/nest/cli.json") (json "{\"a\":1}") [ "mouse" ]
    (Tui_dialogs.SBool true);
  (* mcp_toggle / settle / error_detail *)
  let server name status error integration_id =
    { Tui_dialogs.name; status; error; integration_id }
  in
  let servers =
    [
      server "a" "connected" None None;
      server "b" "failed" (Some "boom") None;
      server "c" "needs_auth" None (Some "int-1");
      server "d" "needs_auth" (Some "nope") None;
      server "e" "pending" None None;
      server "f" "disabled" None None;
    ]
  in
  let tg loading name =
    Printf.printf "tg [%s] %s -> %s\n" (String.concat "," loading) name
      (match Tui_effects.mcp_toggle ~loading servers name with
       | Tui_effects.Mcp_connect n -> "connect:" ^ n
       | Tui_effects.Mcp_disconnect n -> "disconnect:" ^ n
       | Tui_effects.Mcp_sign_in i -> "sign_in:" ^ i
       | Tui_effects.Mcp_busy -> "busy"
       | Tui_effects.Mcp_unknown -> "unknown")
  in
  tg [] "a";
  tg [] "b";
  tg [] "c";
  tg [] "d";
  tg [] "e";
  tg [] "f";
  tg [] "zzz";
  tg [ "a" ] "a";
  tg [ "x"; "c" ] "c";
  Printf.printf "settle [%s] %s -> [%s]\n" "a,b,a" "a"
    (String.concat "," (Tui_effects.mcp_settle [ "a"; "b"; "a" ] "a"));
  Printf.printf "settle [%s] %s -> [%s]\n" "a,b" "z"
    (String.concat "," (Tui_effects.mcp_settle [ "a"; "b" ] "z"));
  let ed s =
    let title, message, body = Tui_effects.mcp_error_detail s in
    Printf.printf "ed %s -> %s | %s | %s\n" s.Tui_dialogs.name (esc title)
      (esc message) (esc body)
  in
  ed (server "a" "connected" None None);
  ed (server "b" "failed" (Some "boom") None);
  ed (server "c" "needs_auth" (Some "nope") (Some "int-1"));
  (* base64 / osc52 *)
  let b64 s = Printf.printf "b64 %s -> %s\n" (esc s) (Tui_effects.base64 s) in
  b64 "";
  b64 "f";
  b64 "fo";
  b64 "foo";
  b64 "foob";
  b64 "fooba";
  b64 "foobar";
  b64 "\000\001\002\253\254\255";
  let env_of pairs name = List.assoc_opt name pairs in
  let osc label pairs =
    Printf.printf "osc %s -> %s\n" label
      (hex (Tui_effects.osc52_sequences ~env:(env_of pairs) "hi"))
  in
  osc "plain" [];
  osc "tmux" [ ("TMUX", "/tmp/t,1,2") ];
  osc "sty" [ ("STY", "123.pts") ];
  osc "both" [ ("TMUX", "x"); ("STY", "y") ];
  Printf.printf "osc52 -> %s\n" (hex (Tui_effects.osc52 "hi"));
  Printf.printf "oscw sty -> %s\n"
    (hex (Tui_effects.osc52_wrapped ~env:(env_of [ ("STY", "y") ]) "hi"));
  (* utf16le_bom *)
  let u16 s =
    Printf.printf "u16 %s -> %s\n" (esc s) (hex (Tui_effects.utf16le_bom s))
  in
  u16 "";
  u16 "ab";
  u16 "\195\169";
  u16 "\228\184\173";
  u16 "\240\159\152\128";
  u16 "\128";
  u16 "\195";
  u16 "\255x";
  u16 "a\228\184\173b";
  u16 "\224\128";
  u16 "\240\159\152";
  (* copy_to_clipboard *)
  let cc label pairs existing script text =
    let emitted = ref "" in
    let runs = ref [] in
    let exists command =
      let name = List.hd (String.split_on_char ' ' command) in
      List.mem name existing
    in
    let run command payload =
      runs := !runs @ [ (command, payload) ];
      match List.assoc_opt command script with
      | Some `Ok -> true
      | Some `Fail -> false
      | Some `Raise -> failwith "run raised"
      | None -> true
    in
    let result =
      Tui_effects.copy_to_clipboard
        ~emit:(fun t -> emitted := t)
        ~env:(env_of pairs) ~exists ~run text
    in
    Printf.printf "cc %s emit=%s runs=[%s] result=%b\n" label (hex !emitted)
      (String.concat ";"
         (List.map (fun (c, p) -> c ^ "=" ^ hex p) !runs))
      result
  in
  cc "xclip" [ ("DISPLAY", ":0") ] [ "xclip" ] [] "hello";
  cc "wl-first" [ ("WAYLAND_DISPLAY", "wayland-1"); ("DISPLAY", ":0") ]
    [ "wl-copy"; "xclip" ] [] "hi";
  cc "wl-nodisplay" [ ("DISPLAY", ":0") ] [ "wl-copy"; "xclip" ] [] "hi";
  cc "xclip-fails" [ ("DISPLAY", ":0") ] [ "xclip"; "xsel" ]
    [ ("xclip -selection clipboard", `Fail) ] "hi";
  cc "xclip-raises" [ ("DISPLAY", ":0") ] [ "xclip"; "xsel" ]
    [ ("xclip -selection clipboard", `Raise) ] "hi";
  cc "remote" [ ("SSH_CONNECTION", "1.2.3.4"); ("DISPLAY", ":0") ]
    [ "xclip" ] [] "hi";
  cc "tmux" [ ("TMUX", "x"); ("DISPLAY", ":0") ] [ "tmux"; "xclip" ] [] "hi";
  cc "tmux-noexist" [ ("TMUX", "x"); ("DISPLAY", ":0") ] [ "xclip" ] [] "hi";
  cc "wsl" [ ("WSL_DISTRO_NAME", "Ubuntu"); ("DISPLAY", ":0") ]
    [ "xclip"; "clip.exe" ] [] "a\228\184\173";
  cc "pbcopy" [] [ "pbcopy" ] [] "hi";
  cc "none" [] [] [] "hi";
  cc "nul" [ ("DISPLAY", ":0") ] [ "xclip" ] [] "a\000b\000";
  cc "clip-no-wsl" [] [ "clip.exe" ] [] "hi";
  cc "mosh" [ ("MOSH_CONNECTION", "x") ] [ "pbcopy" ] [] "hi";
  cc "tmux-remote" [ ("TMUX", "x"); ("SSH_TTY", "/dev/pts/0") ] [ "tmux" ]
    [] "hi";
  (* open_url *)
  Printf.printf "ou probe open=%b xdg=%b\n"
    (Sys.file_exists "/usr/bin/open")
    (Sys.file_exists "/usr/bin/xdg-open");
  Printf.printf "ou result=%b\n"
    (Tui_effects.open_url "https://example.com/?a=b c");
  (* rename_submit *)
  let rs s =
    Printf.printf "rs %s -> %s\n" (esc s)
      (match Tui_effects.rename_submit s with
       | Tui_effects.Rename_noop -> "noop"
       | Tui_effects.Rename_submit t -> "submit:" ^ esc t)
  in
  rs "  hello  ";
  rs "   ";
  rs "";
  rs "\t\n\r";
  rs "a b";
  rs "\012x\012";
  (* usage_lines *)
  let ul label state =
    Printf.printf "ul %s -> [%s]\n" label
      (String.concat " | " (List.map esc (Tui_effects.usage_lines state)))
  in
  ul "loading" Tui_effects.Usage_loading;
  ul "signed-out" Tui_effects.Usage_signed_out;
  ul "empty"
    (Tui_effects.Usage_limits
       { workspace = None; resets = None; go = []; rows = [] });
  ul "full"
    (Tui_effects.Usage_limits
       {
         workspace = Some "acme";
         resets = Some "Resets Mon";
         go = [ ("5h", "resets in 2h", "40% used"); ("7d", "resets Fri", "10%") ];
         rows = [ ("gpt-x", Some "$3 left"); ("claude-y", None) ];
       });
  ul "rows-only"
    (Tui_effects.Usage_limits
       {
         workspace = None;
         resets = Some "R";
         go = [];
         rows = [ ("m1", Some "f1") ];
       });
  ul "go-only"
    (Tui_effects.Usage_limits
       {
         workspace = Some "w";
         resets = None;
         go = [ ("t", "d", "f") ];
         rows = [];
       });
  (* usage_lines_of_session *)
  let us label tokens cost model =
    Printf.printf "us %s -> [%s]\n" label
      (String.concat " | "
         (List.map esc
            (Tui_effects.usage_lines_of_session ~tokens ~cost
               ~model_name:model)))
  in
  us "basic" (Some 1234) 1.005 (Some "gpt-x");
  us "na" None 2.675 None;
  us "half-even-1" (Some 0) 0.125 None;
  us "half-even-2" (Some 7) 0.375 (Some "m");
  us "big" (Some 999999) 1234.567 None;
  us "neg" (Some 1) (-0.001) None;
  us "zero" None 0.0 None;
  us "negzero" None (-0.0) None
