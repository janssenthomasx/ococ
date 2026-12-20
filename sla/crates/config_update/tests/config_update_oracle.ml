(* Oracle for the config_update differential. Exercises edit,
   apply_agent_model_patch, apply_patch on literal texts and
   Config_update.update over a fixture tree under FIXDIR
   (OPENCODE_CONFIG_DIR points at $FIXDIR/xdg/opencode for
   the default-directory case). Results print escaped on one
   line: name=OK:<text> or name=ERR:<message>. *)

let fix = Sys.getenv "FIXDIR"

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let show name = function
  | Ok text -> Printf.printf "%s=OK:%s\n" name (esc text)
  | Error message -> Printf.printf "%s=ERR:%s\n" name (esc message)

let parse s = Json.parse_exn s

let () =
  show "edit1"
    (Config_update.edit "{}" [ "shell" ] (Some (Json.String "bash")));
  show "edit2"
    (Config_update.edit "[]" [ "a"; "b" ] (Some (Json.Number "1")));
  show "edit3" (Config_update.edit "[]" [ "a" ] None);
  show "edit4" (Config_update.edit "{bad" [ "a" ] (Some (Json.Number "1")));
  show "edit5" (Config_update.edit "{\"a\":1}" [ "b" ] None);
  show "edit6" (Config_update.edit "null" [ "a" ] (Some (Json.Number "1")));
  show "edit7"
    (Config_update.edit "{\"a\":5}" [ "a"; "b" ] (Some (Json.Bool true)));
  show "edit8" (Config_update.edit "" [ "shell" ] (Some (Json.String "x")));
  show "edit9"
    (Config_update.edit "\xef\xbb\xbf{\"a\":1}" [ "b" ] (Some (Json.Number "2")));
  show "edit10"
    (Config_update.edit "{\"a\":1} x" [ "b" ] (Some (Json.Number "2")));
  show "edit11"
    (Config_update.edit "{\"shell\":\"x\",\"shell\":\"y\"}" [ "shell" ]
       (Some (Json.String "z")));
  show "edit12"
    (Config_update.edit "{\n  // keep me\n  \"a\": 1,\n}" [ "b" ]
       (Some (Json.String "s")));
  show "edit13" (Config_update.edit "{\"a\":1}" [ "a" ] None);
  show "edit14"
    (Config_update.edit "{\"a\":{\"b\":2}}" [ "a"; "b" ] None);
  show "edit15"
    (Config_update.edit "true" [ "a"; "b"; "c" ] (Some Json.Null));
  show "edit16"
    (Config_update.edit "{\"a\":1" [ "b" ] (Some (Json.Number "2")));
  show "edit17"
    (Config_update.edit "{\"a\":01}" [ "b" ] (Some (Json.Number "2")));
  show "edit18"
    (Config_update.edit "{\"a\":\"x\\q\"}" [ "b" ] (Some (Json.Number "2")));
  show "edit19"
    (Config_update.edit "[1,2" [ "b" ] (Some (Json.Number "2")));
  show "edit20"
    (Config_update.edit "{\"a\" 1}" [ "b" ] (Some (Json.Number "2")));
  (* apply_agent_model_patch *)
  show "amp1"
    (Config_update.apply_agent_model_patch
       "{\"agent\":{\"build\":{\"model\":\"old\",\"variant\":\"v1\"}},\"mode\":{\"build\":{}}}"
       "build" (Some "new#var2"));
  show "amp2"
    (Config_update.apply_agent_model_patch
       "{\"agent\":{\"build\":{\"model\":\"m\",\"variant\":\"v\",\"x\":1}}}"
       "build" None);
  show "amp3"
    (Config_update.apply_agent_model_patch
       "{\"agent\":{\"build\":{\"model\":\"m\"}}}" "build" None);
  show "amp4"
    (Config_update.apply_agent_model_patch
       "{\"small_model\":\"sm\",\"agent\":{\"title\":{\"model\":\"m\"}}}"
       "title" None);
  show "amp5"
    (Config_update.apply_agent_model_patch
       "{\"agents\":{\"build\":{\"model\":\"a\"}}}" "build" (Some "b#v"));
  show "amp6"
    (Config_update.apply_agent_model_patch
       "{\"small_model\":\"sm\",\"agents\":{\"title\":{\"model\":\"m\"}}}"
       "title" None);
  show "amp7"
    (Config_update.apply_agent_model_patch
       "{\"agents\":{\"build\":{\"model\":\"m\"}}}" "build" None);
  show "amp8"
    (Config_update.apply_agent_model_patch "{\"small_model\":\"sm\"}" "title"
       None);
  show "amp9"
    (Config_update.apply_agent_model_patch
       "{\"agent\":{\"build\":{\"model\":\"m\",\"variant\":\"v\"}}}" "build"
       (Some "n#"));
  show "amp10"
    (Config_update.apply_agent_model_patch
       "{\"agent\":{\"build\":{\"model\":\"m\",\"variant\":\"v\"}}}" "build"
       (Some "n"));
  show "amp11"
    (Config_update.apply_agent_model_patch "[]" "build" (Some "m"));
  show "amp12"
    (Config_update.apply_agent_model_patch "[]" "build" None);
  show "amp13"
    (Config_update.apply_agent_model_patch
       "{\"mode\":{\"build\":{\"model\":\"mm\"}},\"agent\":{\"build\":{\"model\":\"am\",\"variant\":\"av\"}}}"
       "build" None);
  show "amp14"
    (Config_update.apply_agent_model_patch
       "{\"agents\":{\"build\":{\"model\":\"n\"}},\"agent\":{\"build\":{\"model\":\"l\"}}}"
       "build" None);
  show "amp15"
    (Config_update.apply_agent_model_patch "{\"agents\":{}}" "build"
       (Some "m#v"));
  (* apply_patch *)
  show "ap1"
    (Config_update.apply_patch
       "{\n  // c\n  \"shell\": \"old\",\n  \"keep\": true,\n}"
       (parse "{\"shell\":\"new\",\"agents\":{\"build\":{\"model\":\"m1\"}},\"experimental\":{\"mcp_apps\":true,\"env_secrets\":false}}"));
  show "ap2"
    (Config_update.apply_patch "{\"shell\":\"x\",\"experimental\":{\"env_secrets\":true}}"
       (parse "{\"shell\":null,\"experimental\":{\"env_secrets\":null}}"));
  show "ap3"
    (Config_update.apply_patch "{}"
       (parse "{\"agents\":{\"build\":{\"model\":42}}}"));
  show "ap4"
    (Config_update.apply_patch "{oops" (parse "{\"shell\":\"x\"}"));
  show "ap5"
    (Config_update.apply_patch "{}" (parse "{\"unknown\":1,\"agents\":\"no\"}"));
  show "ap6"
    (Config_update.apply_patch "{\"agents\":{\"a\":{\"model\":\"1\"},\"b\":{\"model\":\"2\"}}}"
       (parse "{\"agents\":{\"a\":{\"model\":null},\"b\":{\"model\":\"3\"}}}"));
  show "ap7"
    (Config_update.apply_patch "{}"
       (parse "{\"experimental\":{\"mcp_apps\":{\"x\":[1,2]}}}"))

let mkdir_p path =
  let rec go p =
    if p = "/" || p = "." then ()
    else if Sys.file_exists p then ()
    else (
      go (Filename.dirname p);
      Unix.mkdir p 0o755)
  in
  go path

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_back name path =
  if Sys.file_exists path && not (Sys.is_directory path) then (
    let ic = open_in_bin path in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    Printf.printf "%s.file=%s\n" name (esc text))
  else Printf.printf "%s.file=ABSENT\n" name

let () =
  mkdir_p (fix ^ "/cfg1");
  show "u1"
    (Config_update.update ~directory:(fix ^ "/cfg1")
       (parse "{\"shell\":\"zsh\"}"));
  read_back "u1" (fix ^ "/cfg1/opencode.jsonc");
  show "u7"
    (Config_update.update ~directory:(fix ^ "/cfg1")
       (parse "{\"agents\":{\"build\":{\"model\":\"m\"}}}"));
  read_back "u7" (fix ^ "/cfg1/opencode.jsonc");
  mkdir_p (fix ^ "/cfg2");
  write_file (fix ^ "/cfg2/opencode.json") "{\"shell\":\"a\"}";
  write_file (fix ^ "/cfg2/opencode.jsonc") "{\"shell\":\"b\"}";
  show "u2"
    (Config_update.update ~directory:(fix ^ "/cfg2")
       (parse "{\"shell\":\"c\"}"));
  read_back "u2" (fix ^ "/cfg2/opencode.jsonc");
  read_back "u2j" (fix ^ "/cfg2/opencode.json");
  mkdir_p (fix ^ "/cfg3");
  write_file (fix ^ "/cfg3/opencode.json") "{\"shell\":\"a\"}";
  show "u3"
    (Config_update.update ~directory:(fix ^ "/cfg3")
       (parse "{\"shell\":\"c\"}"));
  read_back "u3" (fix ^ "/cfg3/opencode.json");
  mkdir_p (fix ^ "/cfg4/opencode.jsonc");
  show "u4"
    (Config_update.update ~directory:(fix ^ "/cfg4")
       (parse "{\"shell\":\"c\"}"));
  write_file (fix ^ "/cfg5file") "x";
  show "u5"
    (Config_update.update ~directory:(fix ^ "/cfg5file")
       (parse "{\"shell\":\"c\"}"));
  show "u6" (Config_update.update (parse "{\"shell\":\"d\"}"));
  read_back "u6" (fix ^ "/xdg/opencode/opencode.jsonc");
  mkdir_p (fix ^ "/cfg8");
  write_file (fix ^ "/cfg8/opencode.jsonc") "{bad";
  show "u8"
    (Config_update.update ~directory:(fix ^ "/cfg8")
       (parse "{\"shell\":\"c\"}"));
  read_back "u8" (fix ^ "/cfg8/opencode.jsonc")
