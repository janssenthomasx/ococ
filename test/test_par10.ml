open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let len = String.length needle in
  let rec loop index =
    index + len <= String.length haystack
    && (String.sub haystack index len = needle || loop (index + 1))
  in
  loop 0

let () =
  (* OPENCODE_CONFIG pointing at a directory: readFileStringSafe
     propagates EISDIR, load fails instead of silently ignoring. *)
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      ("par10-" ^ string_of_int (Unix.getpid ()))
  in
  (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
  let raised =
    try
      ignore (Config_load.load_file ~home:dir dir);
      false
    with Sys_error _ -> true
  in
  check "config dir raises" raised;
  let entry, _, _ =
    Config_load.load_file ~home:dir (Filename.concat dir "missing.json")
  in
  check "config missing ok" (entry = None);
  (* Logging.trim: past max, keep tail from next line boundary,
     in place, lock removed. *)
  let log = Filename.concat dir "opencode.log" in
  let oc = open_out_bin log in
  for i = 1 to 100 do
    Printf.fprintf oc "line-%03d-abcdefghij\n" i
  done;
  close_out oc;
  Logging.trim ~max:1000 ~keep:500 log;
  let ic = open_in_bin log in
  let text = really_input_string ic (in_channel_length ic) in
  close_in ic;
  check "trim shrinks" (String.length text <= 520);
  check "trim keeps tail" (contains text "line-100");
  check "trim drops head" (not (contains text "line-001"));
  check "trim line boundary" (String.sub text 0 5 = "line-");
  check "trim lock gone" (not (Sys.file_exists (log ^ ".trim")));
  Logging.trim ~max:100000 ~keep:500 log;
  let ic = open_in_bin log in
  let text2 = really_input_string ic (in_channel_length ic) in
  close_in ic;
  check "trim under max noop" (text2 = text);
  (* ACP available_commands order: commands, compact, skills. *)
  let catalog () =
    {
      Acp.models =
        [
          {
            Acp.provider_id = "opencode";
            provider_name = "OpenCode";
            model_id = "big-pickle";
            model_name = "Big Pickle";
            variants = [];
          };
        ];
      modes =
        [
          {
            Acp.mode_id = "build";
            mode_name = "Build";
            mode_description = None;
          };
        ];
      default_model = Some ("opencode", "big-pickle");
      default_mode = Some "build";
      commands = [ ("init", "guided"); ("custom", "from config") ];
      skills = [ ("myskill", "does things") ];
    }
  in
  let turn ~session_id:_ ~prompt:_ ~emit:_ =
    Ok (Acp.prompt_response ~terminal:Acp.Succeeded ())
  in
  let server = Acp.create_server ~turn ~catalog () in
  let out =
    Acp.handle_line server
      {|{"jsonrpc":"2.0","id":1,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|}
    |> List.map Json.to_string |> String.concat "\n"
  in
  check "acp commands present" (contains out "\"custom\"");
  check "acp compact present" (contains out "\"compact\"");
  check "acp skill present" (contains out "\"myskill\"");
  let pos name =
    let rec go i =
      if i + String.length name > String.length out then -1
      else if String.sub out i (String.length name) = name then i
      else go (i + 1)
    in
    go 0
  in
  check "acp order"
    (pos "\"custom\"" < pos "\"compact\""
    && pos "\"compact\"" < pos "\"myskill\"");
  print_endline "test_par10 ok"
