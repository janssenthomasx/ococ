(* Differential oracle for message_json: runs the real
   lib/message.ml + lib/message_json.ml (copies in
   oracle_src) and prints one line per case; the SLA harness
   mirrors it. *)
module M = Message
module MJ = Message_json

let show_result label = function
  | Ok s -> Printf.printf "%s=ok:%s\n" label s
  | Error e -> Printf.printf "%s=err:%s\n" label e

let raw_case i input =
  let label = Printf.sprintf "raw%d" i in
  match MJ.json_of_string input with
  | Ok v -> Printf.printf "%s=ok:%s\n" label (MJ.json_to_string v)
  | Error e -> Printf.printf "%s=err:%s\n" label e

let msg_case i input =
  let label = Printf.sprintf "msg%d" i in
  match MJ.of_string input with
  | Ok m ->
      let s = MJ.to_string m in
      Printf.printf "%s=ok:%s\n" label s;
      (match MJ.of_string s with
       | Ok m2 -> Printf.printf "%s.rt=ok:%s\n" label (MJ.to_string m2)
       | Error e -> Printf.printf "%s.rt=err:%s\n" label e)
  | Error e -> Printf.printf "%s=err:%s\n" label e

let sub_case section i input =
  let label = Printf.sprintf "sub.%s%d" section i in
  match MJ.json_of_string input with
  | Error e -> Printf.printf "%s=parse-err:%s\n" label e
  | Ok v ->
      let result =
        match section with
        | "model" ->
            Result.map (fun r -> MJ.json_to_string (MJ.model_ref_to_json r))
              (MJ.model_ref_of_json v)
        | "error" ->
            Result.map (fun r -> MJ.json_to_string (MJ.error_to_json r))
              (MJ.error_of_json v)
        | "snapshot" ->
            Result.map (fun r -> MJ.json_to_string (MJ.snapshot_to_json r))
              (MJ.snapshot_of_json v)
        | "retry" ->
            Result.map (fun r -> MJ.json_to_string (MJ.retry_to_json r))
              (MJ.retry_of_json v)
        | "tokens" ->
            Result.map (fun r -> MJ.json_to_string (MJ.tokens_to_json r))
              (MJ.tokens_of_json v)
        | "tool_content" ->
            Result.map (fun r -> MJ.json_to_string (MJ.tool_content_to_json r))
              (MJ.tool_content_of_json v)
        | "tool_contents" ->
            Result.map (fun r -> MJ.json_to_string (MJ.tool_contents_to_json r))
              (MJ.tool_contents_of_json v)
        | "tool_state" ->
            Result.map (fun r -> MJ.json_to_string (MJ.tool_state_to_json r))
              (MJ.tool_state_of_json v)
        | "assistant_content" ->
            Result.map
              (fun r -> MJ.json_to_string (MJ.assistant_content_to_json r))
              (MJ.assistant_content_of_json v)
        | "location" ->
            Result.map (fun r -> MJ.json_to_string (MJ.location_ref_to_json r))
              (MJ.location_ref_of_json v)
        | "shell_output" ->
            Result.map (fun r -> MJ.json_to_string (MJ.shell_output_to_json r))
              (MJ.shell_output_of_json v)
        | _ -> Error "bad section"
      in
      show_result label result

let base ?metadata id time_created : M.base = { M.id; metadata; time_created }

let model ?variant id providerID : M.model_ref = { M.id; providerID; variant }

let err ?status ?retryAfterMs type_ message : M.error =
  { M.type_; message; status; retryAfterMs }

let tokens input output reasoning cache_read cache_write : M.tokens =
  { M.input; output; reasoning; cache_read; cache_write }

let print_msg label m = Printf.printf "%s=%s\n" label (MJ.to_string m)

let constructed () =
  print_msg "c.user-min"
    (M.User { base = base "msg_1" 1000L; text = "hi"; files = None;
              agents = None; skills = None });
  print_msg "c.user-full"
    (M.User
       { base =
           base ~metadata:[ ("k", M.Int 1); ("k", M.Int 2);
                            ("z", M.Array [ M.Bool true; M.Null ]) ]
             "msg_2" (-5L);
         text = "t\n\xc3\xa9";
         files = Some [ M.Object [ ("a", M.Float 0.1) ] ];
         agents = Some [];
         skills = Some [ M.String "s"; M.Int (-4611686018427387904) ] });
  print_msg "c.assistant-min"
    (M.Assistant
       { base = base "msg_3" 0L; agent = "a"; model = model "m" "p";
         credentialID = None; content = []; snapshot = None; finish = None;
         rawFinish = None; native = None; cost = None; tokens = None;
         error = None; retry = None; time_first_token = None;
         time_streamed = None; time_completed = None });
  let content : M.assistant_content list =
    [ M.Text { text = "hi"; native = Some [ ("x", M.Int 1) ] };
      M.Text { text = ""; native = None };
      M.Reasoning { text = "r"; native = None;
                    time_created = Some 1L; time_completed = None };
      M.Reasoning { text = "r2"; native = Some [];
                    time_created = None; time_completed = Some 2L };
      M.Compaction_part { provider = "openai"; id = Some "i1";
                          encrypted = Some "enc"; text = Some "ignored" };
      M.Compaction_part { provider = "anthropic"; id = None;
                          encrypted = None; text = Some "sum" };
      M.Compaction_part { provider = "p"; id = None; encrypted = None;
                          text = None };
      M.Tool { id = "t1"; name = "bash"; executed = Some true;
               native = Some [ ("a", M.Int 1) ];
               state = M.Streaming { input = "partial" };
               time_created = 101L; time_ran = None; time_completed = None };
      M.Tool { id = "t2"; name = "read"; executed = None; native = None;
               state = M.Running { input = [ ("path", M.String "/x") ];
                                   metadata = [ ("m", M.Int 1) ];
                                   data = Some (M.Array [ M.Int 1 ]) };
               time_created = 102L; time_ran = Some 103L;
               time_completed = None };
      M.Tool { id = "t3"; name = "edit"; executed = Some false; native = None;
               state =
                 M.Completed
                   { input = [];
                     content =
                       [ M.ToolText { text = "done" };
                         M.ToolFile { uri = "file:///x"; mime = "text/plain";
                                      name = Some "x.txt" };
                         M.ToolFile { uri = "u"; mime = "m"; name = None } ];
                     metadata = Some [ ("d", M.Int 1) ] };
               time_created = 104L; time_ran = Some 105L;
               time_completed = Some 106L };
      M.Tool { id = "t4"; name = "bad"; executed = None; native = None;
               state =
                 M.Error { input = [ ("q", M.Int 1) ];
                           error = err "tool" "boom";
                           content = Some [ M.ToolText { text = "partial" } ];
                           metadata = Some [] };
               time_created = 107L; time_ran = None;
               time_completed = Some 108L };
      M.Tool { id = "t5"; name = "bad2"; executed = None; native = None;
               state =
                 M.Error { input = []; error = err ~status:500 "x" "y";
                           content = None; metadata = None };
               time_created = 109L; time_ran = None; time_completed = None } ]
  in
  print_msg "c.assistant-full"
    (M.Assistant
       { base = base "msg_4" 100L; agent = "build";
         model = model ~variant:"high" "m" "p"; credentialID = Some "cred";
         content;
         snapshot = Some { M.start = Some "s"; end_ = Some "e";
                           files = Some [ "f1"; "f2" ] };
         finish = Some "stop"; rawFinish = Some "end_turn";
         native = Some [ ("n", M.Int 1) ]; cost = Some 0.1;
         tokens = Some (tokens 10.0 20.5 0.0 1.0 2.0);
         error = Some (err ~status:429 ~retryAfterMs:100 "t" "m");
         retry = Some { M.attempt = 2; at = 123456789L;
                        error = err "x" "y" };
         time_first_token = Some 110L; time_streamed = Some 120L;
         time_completed = Some 130L });
  print_msg "c.assistant-extreme"
    (M.Assistant
       { base = base "msg_5" Int64.min_int; agent = "a";
         model = model "m" "p"; credentialID = None; content = [];
         snapshot = Some { M.start = None; end_ = None; files = Some [] };
         finish = None; rawFinish = None; native = Some [];
         cost = Some infinity;
         tokens = Some (tokens nan neg_infinity (-0.0) 5e-324 1e308);
         error = None;
         retry = Some { M.attempt = 1; at = Int64.max_int;
                        error = err "x" "y" };
         time_first_token = Some Int64.max_int; time_streamed = None;
         time_completed = Some Int64.min_int });
  print_msg "c.system"
    (M.System { base = base "msg_6" 1L; text = "sys";
                description = Some "d" });
  print_msg "c.system-min"
    (M.System { base = base "msg_6" 1L; text = "sys"; description = None });
  print_msg "c.synthetic"
    (M.Synthetic { base = base "msg_7" 1L; text = "syn";
                   description = Some "d" });
  print_msg "c.agent-selected"
    (M.AgentSelected { base = base "msg_8" 1L; agent = "build";
                       previous = Some "plan" });
  print_msg "c.model-selected"
    (M.ModelSelected { base = base "msg_9" 1L;
                       model = model ~variant:"v" "m2" "p2";
                       previous = Some (model "m1" "p1") });
  print_msg "c.idle"
    (M.Idle { base = base "msg_10" 1L; outcome = "failed";
              error = Some (err "unknown" "x") });
  print_msg "c.compaction-running"
    (M.Compaction { base = base "msg_11" 1L; reason = "auto";
                    status = M.Compaction_running { summary = "partial" } });
  print_msg "c.compaction-completed"
    (M.Compaction
       { base = base "msg_12" 1L; reason = "manual";
         status =
           M.Compaction_completed
             { model = Some (model "m" "p"); credentialID = Some "c";
               native_messages = Some [ M.Object [ ("role", M.String "user") ] ];
               native_extra = [ ("extra", M.Int 1); ("other", M.String "z") ];
               summary = "done"; cost = Some 1.5;
               tokens = Some (tokens 1.0 2.0 3.0 4.0 5.0) } });
  print_msg "c.compaction-completed-extra-only"
    (M.Compaction
       { base = base "msg_12" 1L; reason = "auto";
         status =
           M.Compaction_completed
             { model = None; credentialID = None; native_messages = None;
               native_extra = [ ("extra", M.Int 1) ]; summary = "done";
               cost = None; tokens = None } });
  print_msg "c.compaction-completed-min"
    (M.Compaction
       { base = base "msg_12" 1L; reason = "auto";
         status =
           M.Compaction_completed
             { model = None; credentialID = None; native_messages = None;
               native_extra = []; summary = "done"; cost = None;
               tokens = None } });
  print_msg "c.compaction-failed"
    (M.Compaction
       { base = base "msg_13" 1L; reason = "auto";
         status =
           M.Compaction_failed
             { error = err "compaction" "no"; cost = Some 0.5;
               tokens = Some (tokens 1.0 2.0 3.0 4.0 5.0) } });
  print_msg "c.location"
    (M.LocationSwitched
       { base = base "msg_14" 1L;
         location = { M.directory = "/home/u"; workspaceID = Some "w1" };
         projectID = Some "pr"; subpath = Some "src";
         previous =
           Some ({ M.directory = "/old"; workspaceID = None },
                 Some "po", Some "lib") });
  print_msg "c.skill"
    (M.Skill { base = base "msg_15" 1L; skill = "sk"; name = "Skill";
               text = "body" });
  print_msg "c.shell"
    (M.Shell { base = base "msg_16" 100L; shellID = "sh1";
               command = "ls -la"; status = "exited"; exit = Some 0.0;
               output = Some { M.output = "a\nb"; cursor = 3; size = 3;
                               truncated = false };
               time_completed = Some 200L });
  print_msg "c.shell-min"
    (M.Shell { base = base "msg_16" 100L; shellID = "sh1"; command = "sleep";
               status = "running"; exit = None; output = None;
               time_completed = None });
  print_msg "c.user-maxtime"
    (M.User { base = base "msg_17" Int64.max_int; text = "x"; files = None;
              agents = None; skills = None })

let constructed_json () =
  let floats =
    [ 0.0; -0.0; 1.0; -1.5; 0.1; 1.0 /. 3.0; 2.0 /. 3.0;
      123456789.123456789; 1e14; 999999999999999.0; 1e15; 1e16; 1e-5;
      0.0001; 0.000123; 5e-324; -5e-324; 2.2250738585072014e-308;
      1.7976931348623157e308; infinity; neg_infinity; nan; -.nan; 2.5;
      100.0; 123456789012345678.0; 0.30000000000000004; 6.02e23; 1e100;
      3.141592653589793; 1e7; 123.456e-7; 4503599627370496.0;
      9007199254740992.0; 0.5; 0.25; 123.0; -123.0 ]
  in
  List.iteri
    (fun i f ->
      Printf.printf "jf%d=%s\n" i (MJ.json_to_string (M.Float f)))
    floats;
  let ints = [ 0; 1; -1; max_int; min_int; 4611686018427387903;
               -4611686018427387904; 1000000 ] in
  List.iteri
    (fun i n -> Printf.printf "ji%d=%s\n" i (MJ.json_to_string (M.Int n)))
    ints;
  Printf.printf "jesc=%s\n"
    (MJ.json_to_string
       (M.String (String.init 256 Char.chr)));
  Printf.printf "jnest=%s\n"
    (MJ.json_to_string
       (M.Object [ ("a", M.Array [ M.Object [ ("b", M.Array []) ];
                                    M.String "x" ]);
                   ("", M.Null); ("a", M.Bool false) ]))

let generated () =
  let deep = String.make 1000 '[' ^ "1" ^ String.make 1000 ']' in
  raw_case 9000 deep;
  let deep_obj =
    String.concat "" (List.init 250 (fun _ -> "{\"a\":"))
    ^ "1" ^ String.make 250 '}'
  in
  raw_case 9001 deep_obj;
  let wide =
    "[" ^ String.concat "," (List.init 1000 string_of_int) ^ "]"
  in
  raw_case 9002 wide;
  let long_str = "\"" ^ String.make 5000 'x' ^ "\"" in
  raw_case 9003 long_str;
  let many_fields =
    "{" ^ String.concat ","
      (List.init 200 (fun i -> Printf.sprintf "\"k%d\":%d" i i)) ^ "}"
  in
  raw_case 9004 many_fields;
  let ctrl = "\"a" ^ String.make 1 (Char.chr 1) ^ "b\"" in
  raw_case 9005 ctrl;
  let deep_err = String.make 1000 '[' in
  raw_case 9006 deep_err

let () =
  raw_case 0 "null";
  raw_case 1 "true";
  raw_case 2 "false";
  raw_case 3 "0";
  raw_case 4 "-0";
  raw_case 5 "+0";
  raw_case 6 "1";
  raw_case 7 "-1";
  raw_case 8 "+12";
  raw_case 9 "007";
  raw_case 10 "-007";
  raw_case 11 "4611686018427387903";
  raw_case 12 "4611686018427387904";
  raw_case 13 "-4611686018427387904";
  raw_case 14 "-4611686018427387905";
  raw_case 15 "9223372036854775807";
  raw_case 16 "99999999999999999999999999";
  raw_case 17 "1.0";
  raw_case 18 "-0.0";
  raw_case 19 "0.5";
  raw_case 20 ".5";
  raw_case 21 "-.5";
  raw_case 22 "+.5";
  raw_case 23 "1.";
  raw_case 24 "1.e5";
  raw_case 25 "1e2";
  raw_case 26 "1E2";
  raw_case 27 "1e+2";
  raw_case 28 "1e-2";
  raw_case 29 "1.5e300";
  raw_case 30 "1e400";
  raw_case 31 "-1e400";
  raw_case 32 "1e-400";
  raw_case 33 "5e-324";
  raw_case 34 "2.5e-324";
  raw_case 35 "2.4e-324";
  raw_case 36 "4.9406564584124654e-324";
  raw_case 37 "0.1";
  raw_case 38 "0.30000000000000004";
  raw_case 39 "3.141592653589793";
  raw_case 40 "3.14159265358979323846264338327950288";
  raw_case 41 "9007199254740993";
  raw_case 42 "123456789.123456789";
  raw_case 43 "1e15";
  raw_case 44 "999999999999999.0";
  raw_case 45 "1000000000000000.0";
  raw_case 46 "1e-5";
  raw_case 47 "0.0001";
  raw_case 48 "0.00001";
  raw_case 49 "6.02e23";
  raw_case 50 "1.7976931348623157e308";
  raw_case 51 "1.7976931348623159e308";
  raw_case 52 "2.2250738585072014e-308";
  raw_case 53 "1e-320";
  raw_case 54 "123e-10";
  raw_case 55 "0e999";
  raw_case 56 "0.0e-999";
  raw_case 57 "-0e10";
  raw_case 58 "123456789012345678901234567890.5";
  raw_case 59 "1e100000";
  raw_case 60 "1e-100000";
  raw_case 61 "0.000001234567890123456789";
  raw_case 62 "\"\"";
  raw_case 63 "\"hello\"";
  raw_case 64 "\"a\\nb\\tc\\rd\\be\\ff\\/g\\\\h\\\"i\"";
  raw_case 65 "\"\\u0041\\u00e9\\u4e2d\\uffff\\u0000\\u001f\\u007f\\u0080\\u07ff\\u0800\"";
  raw_case 66 "\"\\ud83d\\ude00\"";
  raw_case 67 "\"\\ud800\"";
  raw_case 68 "\"\\udfff\"";
  raw_case 69 "\"\\uD83D\\uDE00\"";
  raw_case 70 "\"café 中文\"";
  raw_case 71 "\"\\u1_41\"";
  raw_case 72 "\"\\u141_\"";
  raw_case 73 "\"\\u_141\"";
  raw_case 74 "\"\\u+141\"";
  raw_case 75 "\"\\u00g1\"";
  raw_case 76 "\"\\u041\"";
  raw_case 77 "\"\\u\"";
  raw_case 78 "\"\\x\"";
  raw_case 79 "\"abc";
  raw_case 80 "\"abc\\";
  raw_case 81 "\"a\nb\"";
  raw_case 82 "[]";
  raw_case 83 "[1,2,3]";
  raw_case 84 "[1,\"a\",true,null,[],{}]";
  raw_case 85 "[[[[1]]]]";
  raw_case 86 "[ ]";
  raw_case 87 "[1,]";
  raw_case 88 "[,1]";
  raw_case 89 "[1 2]";
  raw_case 90 "[1}";
  raw_case 91 "[";
  raw_case 92 "[1";
  raw_case 93 "[1,";
  raw_case 94 "{\"a\":1}";
  raw_case 95 "{\"a\":1,\"b\":[2,3],\"a\":4}";
  raw_case 96 "{}";
  raw_case 97 "{ }";
  raw_case 98 "{\"a\"}";
  raw_case 99 "{\"a\":}";
  raw_case 100 "{\"a\":1,}";
  raw_case 101 "{,\"a\":1}";
  raw_case 102 "{a:1}";
  raw_case 103 "{\"a\":1]";
  raw_case 104 "{\"a\":1 \"b\":2}";
  raw_case 105 "{";
  raw_case 106 "{\"a\"";
  raw_case 107 "{\"a\":";
  raw_case 108 "{\"a\":1";
  raw_case 109 "{\"\":0}";
  raw_case 110 "{\"\\u0061\":1}";
  raw_case 111 "  [ 1 , 2 ]  ";
  raw_case 112 "\t\r\n42 \n";
  raw_case 113 "";
  raw_case 114 "   ";
  raw_case 115 "tru";
  raw_case 116 "truex";
  raw_case 117 "fals";
  raw_case 118 "nul";
  raw_case 119 "nulll";
  raw_case 120 "True";
  raw_case 121 "FALSE";
  raw_case 122 "x";
  raw_case 123 "}";
  raw_case 124 " ]";
  raw_case 125 ",";
  raw_case 126 ":";
  raw_case 127 "-";
  raw_case 128 "+";
  raw_case 129 ".";
  raw_case 130 "-.";
  raw_case 131 "1e";
  raw_case 132 "1e+";
  raw_case 133 "1e-";
  raw_case 134 "--1";
  raw_case 135 "+-1";
  raw_case 136 "-+1";
  raw_case 137 "1..2";
  raw_case 138 "1.2.3";
  raw_case 139 "e5";
  raw_case 140 ".e5";
  raw_case 141 "1a";
  raw_case 142 "0x10";
  raw_case 143 "1_000";
  raw_case 144 "01x";
  raw_case 145 "[01]";
  raw_case 146 "{\"a\":01}";
  raw_case 147 "nan";
  raw_case 148 "inf";
  raw_case 149 "-inf";
  raw_case 150 "Infinity";
  raw_case 151 "1e5e5";
  raw_case 152 "1+-2";
  raw_case 153 "\"\"";
  raw_case 154 "[1e2,2.5,-0,0.0]";
  raw_case 155 "{\"nested\":{\"deep\":[true,{\"x\":null}]}}";
  msg_case 0 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 1 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"user\",\"text\":\"\",\"files\":[],\"agents\":[1,\"a\"],\"skills\":null}";
  msg_case 2 "{\"id\":\"msg_x\",\"metadata\":{\"k\":1,\"k\":2,\"z\":[true]},\"time\":{\"created\":-5},\"text\":\"t\",\"files\":[{\"a\":1}],\"type\":\"user\"}";
  msg_case 3 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[]}";
  msg_case 4 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\",\"variant\":\"v\"},\"credentialID\":\"c\",\"content\":[{\"type\":\"text\",\"text\":\"hi\",\"native\":{\"x\":1}},{\"type\":\"reasoning\",\"text\":\"r\",\"time\":{\"created\":1,\"completed\":2}},{\"type\":\"reasoning\",\"text\":\"r2\"},{\"type\":\"compaction\",\"provider\":\"openai\",\"id\":\"i1\",\"encrypted\":\"enc\"},{\"type\":\"compaction\",\"provider\":\"anthropic\",\"text\":\"sum\"},{\"type\":\"compaction\",\"provider\":\"p\"}],\"snapshot\":{\"start\":\"s\",\"end\":\"e\",\"files\":[\"f1\",\"f2\"]},\"finish\":\"stop\",\"rawFinish\":\"end_turn\",\"native\":{\"n\":1},\"cost\":0.25,\"tokens\":{\"input\":10,\"output\":20.5,\"reasoning\":0,\"cache\":{\"read\":1,\"write\":2}},\"error\":{\"type\":\"t\",\"message\":\"m\",\"status\":429,\"retryAfterMs\":100},\"retry\":{\"attempt\":2,\"at\":123456789,\"error\":{\"type\":\"x\",\"message\":\"y\"}}}";
  msg_case 5 "{\"id\":\"msg_2\",\"time\":{\"created\":100,\"firstToken\":110,\"streamed\":120,\"completed\":130},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t1\",\"name\":\"bash\",\"executed\":true,\"native\":{\"a\":1},\"state\":{\"status\":\"streaming\",\"input\":\"partial\"},\"time\":{\"created\":101}},{\"type\":\"tool\",\"id\":\"t2\",\"name\":\"read\",\"state\":{\"status\":\"running\",\"input\":{\"path\":\"/x\"},\"metadata\":{\"m\":1},\"data\":[1,2]},\"time\":{\"created\":102,\"ran\":103}},{\"type\":\"tool\",\"id\":\"t3\",\"name\":\"edit\",\"executed\":false,\"state\":{\"status\":\"completed\",\"input\":{},\"content\":[{\"type\":\"text\",\"text\":\"done\"},{\"type\":\"file\",\"uri\":\"file:///x\",\"mime\":\"text/plain\",\"name\":\"x.txt\"},{\"type\":\"file\",\"uri\":\"u\",\"mime\":\"m\"}],\"metadata\":{\"d\":1}},\"time\":{\"created\":104,\"ran\":105,\"completed\":106}},{\"type\":\"tool\",\"id\":\"t4\",\"name\":\"bad\",\"state\":{\"status\":\"error\",\"input\":{\"q\":1},\"error\":{\"type\":\"tool\",\"message\":\"boom\"},\"content\":[{\"type\":\"text\",\"text\":\"partial\"}],\"metadata\":{}},\"time\":{\"created\":107,\"completed\":108}}]}";
  msg_case 6 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"system\",\"text\":\"sys\",\"description\":\"d\"}";
  msg_case 7 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"system\",\"text\":\"sys\"}";
  msg_case 8 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"text\":\"syn\",\"description\":\"d\",\"type\":\"synthetic\"}";
  msg_case 9 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"text\":\"syn\",\"type\":\"synthetic\"}";
  msg_case 10 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"agent-switched\",\"agent\":\"build\",\"previous\":\"plan\"}";
  msg_case 11 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"agent-switched\",\"agent\":\"build\"}";
  msg_case 12 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"model-switched\",\"model\":{\"id\":\"m2\",\"providerID\":\"p2\",\"variant\":\"high\"},\"previous\":{\"id\":\"m1\",\"providerID\":\"p1\"}}";
  msg_case 13 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"model-switched\",\"model\":{\"id\":\"m2\",\"providerID\":\"p2\"}}";
  msg_case 14 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"idle\",\"outcome\":\"succeeded\"}";
  msg_case 15 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"idle\",\"outcome\":\"failed\",\"error\":{\"type\":\"unknown\",\"message\":\"x\"}}";
  msg_case 16 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"idle\",\"outcome\":\"interrupted\",\"error\":{\"type\":\"aborted\",\"message\":\"y\",\"status\":0}}";
  msg_case 17 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"running\",\"reason\":\"auto\",\"summary\":\"partial\"}";
  msg_case 18 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"manual\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"credentialID\":\"c\",\"native\":{\"messages\":[{\"role\":\"user\"}],\"extra\":1,\"other\":\"z\"},\"summary\":\"done\",\"cost\":1.5,\"tokens\":{\"input\":1,\"output\":2,\"reasoning\":3,\"cache\":{\"read\":4,\"write\":5}}}";
  msg_case 19 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\",\"native\":{\"extra\":1},\"summary\":\"done\"}";
  msg_case 20 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\",\"native\":{\"messages\":[]},\"summary\":\"done\"}";
  msg_case 21 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\",\"summary\":\"done\"}";
  msg_case 22 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\",\"native\":{},\"summary\":\"done\"}";
  msg_case 23 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"failed\",\"reason\":\"auto\",\"tokens\":{\"input\":1,\"output\":2,\"reasoning\":3,\"cache\":{\"read\":4,\"write\":5}},\"cost\":0.5,\"error\":{\"type\":\"compaction\",\"message\":\"no\"}}";
  msg_case 24 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"failed\",\"reason\":\"manual\",\"error\":{\"type\":\"x\",\"message\":\"y\"}}";
  msg_case 25 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{\"directory\":\"/home/u\",\"workspaceID\":\"w1\"},\"projectID\":\"pr\",\"subpath\":\"src\",\"previous\":{\"location\":{\"directory\":\"/old\"},\"projectID\":\"po\",\"subpath\":\"lib\"}}";
  msg_case 26 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{\"directory\":\"/x\"}}";
  msg_case 27 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{\"directory\":\"/x\"},\"previous\":{\"location\":{\"directory\":\"/y\",\"workspaceID\":\"w\"}}}";
  msg_case 28 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"skill\",\"skill\":\"sk\",\"name\":\"Skill\",\"text\":\"body\"}";
  msg_case 29 "{\"id\":\"msg_3\",\"time\":{\"created\":100,\"completed\":200},\"type\":\"shell\",\"shellID\":\"sh1\",\"command\":\"ls -la\",\"status\":\"exited\",\"exit\":0,\"output\":{\"output\":\"a\\nb\",\"cursor\":3,\"size\":3,\"truncated\":false}}";
  msg_case 30 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"sh1\",\"command\":\"sleep 1\",\"status\":\"running\"}";
  msg_case 31 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"sh1\",\"command\":\"x\",\"status\":\"timeout\",\"exit\":-1.5}";
  msg_case 32 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"sh1\",\"command\":\"x\",\"status\":\"killed\",\"exit\":137.0,\"output\":{\"output\":\"\",\"cursor\":0,\"size\":0,\"truncated\":true}}";
  msg_case 33 "{\"id\":\"msg_\",\"time\":{\"created\":4611686018427387903},\"type\":\"user\",\"text\":\"max\"}";
  msg_case 34 "{\"id\":\"msg_\",\"time\":{\"created\":-4611686018427387904},\"type\":\"user\",\"text\":\"min\"}";
  msg_case 35 "{\"id\":\"msg_\",\"time\":{\"created\":1e15},\"type\":\"user\",\"text\":\"float time\"}";
  msg_case 36 "{\"id\":\"msg_\",\"time\":{\"created\":9007199254740993.0},\"type\":\"user\",\"text\":\"big float\"}";
  msg_case 37 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"cost\":1e400,\"tokens\":{\"input\":1e400,\"output\":-0.0,\"reasoning\":0.1,\"cache\":{\"read\":5e-324,\"write\":1e-5}}}";
  msg_case 38 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"idle\",\"outcome\":\"failed\",\"error\":{\"type\":\"t\",\"message\":\"m\",\"status\":429.0,\"retryAfterMs\":-5.0}}";
  msg_case 39 "[]";
  msg_case 40 "\"user\"";
  msg_case 41 "42";
  msg_case 42 "null";
  msg_case 43 "{}";
  msg_case 44 "{\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 45 "{\"id\":\"msg_1\",\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 46 "{\"id\":\"msg_1\",\"time\":{},\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 47 "{\"id\":\"msg_1\",\"time\":{\"created\":\"x\"},\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 48 "{\"id\":\"msg_1\",\"time\":{\"created\":1.5},\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 49 "{\"id\":\"msg_1\",\"time\":5,\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 50 "{\"id\":\"bad_1\",\"time\":{\"created\":1},\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 51 "{\"id\":\"msg\",\"time\":{\"created\":1},\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 52 "{\"id\":\"\",\"time\":{\"created\":1},\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 53 "{\"id\":5,\"time\":{\"created\":1},\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 54 "{\"id\":\"msg_1\",\"metadata\":[],\"time\":{\"created\":1},\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 55 "{\"id\":\"msg_1\",\"metadata\":null,\"time\":{\"created\":1},\"type\":\"user\",\"text\":\"hi\"}";
  msg_case 56 "{\"id\":\"msg_1\",\"time\":{\"created\":1},\"type\":5,\"text\":\"hi\"}";
  msg_case 57 "{\"id\":\"msg_1\",\"time\":{\"created\":1},\"type\":\"nope\"}";
  msg_case 58 "{\"id\":\"msg_1\",\"time\":{\"created\":1},\"type\":\"\"}";
  msg_case 59 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"user\"}";
  msg_case 60 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"user\",\"text\":5}";
  msg_case 61 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"user\",\"text\":\"t\",\"files\":{}}";
  msg_case 62 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"user\",\"text\":\"t\",\"agents\":\"x\"}";
  msg_case 63 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"user\",\"text\":\"t\",\"skills\":5}";
  msg_case 64 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[]}";
  msg_case 65 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":1,\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[]}";
  msg_case 66 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"content\":[]}";
  msg_case 67 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{},\"content\":[]}";
  msg_case 68 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\"},\"content\":[]}";
  msg_case 69 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"providerID\":\"p\"},\"content\":[]}";
  msg_case 70 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\",\"variant\":5},\"content\":[]}";
  msg_case 71 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":\"m\",\"content\":[]}";
  msg_case 72 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"}}";
  msg_case 73 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":{}}";
  msg_case 74 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[5]}";
  msg_case 75 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"nope\"}]}";
  msg_case 76 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"text\":\"x\"}]}";
  msg_case 77 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"text\"}]}";
  msg_case 78 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"text\",\"text\":1}]}";
  msg_case 79 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"text\",\"text\":\"x\",\"native\":[]}]}";
  msg_case 80 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"reasoning\",\"text\":\"r\",\"time\":{\"created\":\"x\"}}]}";
  msg_case 81 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"reasoning\",\"text\":\"r\",\"time\":5}]}";
  msg_case 82 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"compaction\"}]}";
  msg_case 83 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"compaction\",\"provider\":5}]}";
  msg_case 84 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"compaction\",\"provider\":\"p\",\"id\":5,\"encrypted\":true,\"text\":null}]}";
  msg_case 85 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"name\":\"n\",\"state\":{\"status\":\"streaming\",\"input\":\"x\"},\"time\":{\"created\":1}}]}";
  msg_case 86 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"state\":{\"status\":\"streaming\",\"input\":\"x\"},\"time\":{\"created\":1}}]}";
  msg_case 87 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"executed\":\"yes\",\"state\":{\"status\":\"streaming\",\"input\":\"x\"},\"time\":{\"created\":1}}]}";
  msg_case 88 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"native\":[],\"state\":{\"status\":\"streaming\",\"input\":\"x\"},\"time\":{\"created\":1}}]}";
  msg_case 89 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"time\":{\"created\":1}}]}";
  msg_case 90 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"nope\"},\"time\":{\"created\":1}}]}";
  msg_case 91 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{},\"time\":{\"created\":1}}]}";
  msg_case 92 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"streaming\"},\"time\":{\"created\":1}}]}";
  msg_case 93 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"streaming\",\"input\":5},\"time\":{\"created\":1}}]}";
  msg_case 94 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"running\",\"metadata\":{}},\"time\":{\"created\":1}}]}";
  msg_case 95 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"running\",\"input\":{}},\"time\":{\"created\":1}}]}";
  msg_case 96 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"running\",\"input\":[],\"metadata\":{}},\"time\":{\"created\":1}}]}";
  msg_case 97 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"completed\",\"input\":{}},\"time\":{\"created\":1}}]}";
  msg_case 98 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"completed\",\"input\":{},\"content\":{}},\"time\":{\"created\":1}}]}";
  msg_case 99 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"completed\",\"input\":{},\"content\":[{\"type\":\"nope\"}]},\"time\":{\"created\":1}}]}";
  msg_case 100 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"completed\",\"input\":{},\"content\":[{\"type\":\"text\"}]},\"time\":{\"created\":1}}]}";
  msg_case 101 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"completed\",\"input\":{},\"content\":[{\"type\":\"file\",\"mime\":\"m\"}]},\"time\":{\"created\":1}}]}";
  msg_case 102 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"completed\",\"input\":{},\"content\":[{\"type\":\"file\",\"uri\":\"u\"}]},\"time\":{\"created\":1}}]}";
  msg_case 103 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"completed\",\"input\":{},\"content\":[],\"metadata\":[]},\"time\":{\"created\":1}}]}";
  msg_case 104 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"error\",\"input\":{}},\"time\":{\"created\":1}}]}";
  msg_case 105 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"error\",\"input\":{},\"error\":{}},\"time\":{\"created\":1}}]}";
  msg_case 106 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"error\",\"input\":{},\"error\":{\"type\":\"t\"}},\"time\":{\"created\":1}}]}";
  msg_case 107 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"error\",\"input\":{},\"error\":{\"type\":\"t\",\"message\":\"m\",\"status\":\"x\"}},\"time\":{\"created\":1}}]}";
  msg_case 108 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"error\",\"input\":{},\"error\":{\"type\":\"t\",\"message\":\"m\"},\"content\":{}},\"time\":{\"created\":1}}]}";
  msg_case 109 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"streaming\",\"input\":\"x\"}}]}";
  msg_case 110 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"streaming\",\"input\":\"x\"},\"time\":{}}]}";
  msg_case 111 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"streaming\",\"input\":\"x\"},\"time\":{\"created\":1,\"ran\":\"x\"}}]}";
  msg_case 112 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"nope1\"},{\"type\":\"nope2\"}]}";
  msg_case 113 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[{\"type\":\"text\"},{\"type\":\"nope2\"}]}";
  msg_case 114 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"credentialID\":5}";
  msg_case 115 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"snapshot\":[]}";
  msg_case 116 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"snapshot\":{\"start\":5}}";
  msg_case 117 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"snapshot\":{\"files\":{}}}";
  msg_case 118 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"snapshot\":{\"files\":[\"a\",5,true]}}";
  msg_case 119 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"finish\":5}";
  msg_case 120 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"rawFinish\":5}";
  msg_case 121 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"native\":[]}";
  msg_case 122 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"cost\":\"x\"}";
  msg_case 123 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"tokens\":{}}";
  msg_case 124 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"tokens\":{\"input\":1,\"output\":2,\"reasoning\":3}}";
  msg_case 125 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"tokens\":{\"input\":1,\"output\":2,\"reasoning\":3,\"cache\":{}}}";
  msg_case 126 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"tokens\":{\"input\":\"x\",\"output\":2,\"reasoning\":3,\"cache\":{\"read\":1,\"write\":2}}}";
  msg_case 127 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"error\":{\"type\":\"t\"}}";
  msg_case 128 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"retry\":{}}";
  msg_case 129 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"retry\":{\"attempt\":0,\"at\":1,\"error\":{\"type\":\"t\",\"message\":\"m\"}}}";
  msg_case 130 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"retry\":{\"attempt\":-1,\"at\":1,\"error\":{\"type\":\"t\",\"message\":\"m\"}}}";
  msg_case 131 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"retry\":{\"attempt\":1.5,\"at\":1,\"error\":{\"type\":\"t\",\"message\":\"m\"}}}";
  msg_case 132 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"retry\":{\"attempt\":1,\"error\":{\"type\":\"t\",\"message\":\"m\"}}}";
  msg_case 133 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[],\"retry\":{\"attempt\":1,\"at\":1}}";
  msg_case 134 "{\"id\":\"msg_1\",\"time\":{\"created\":1,\"firstToken\":\"x\"},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[]}";
  msg_case 135 "{\"id\":\"msg_1\",\"time\":{\"created\":1,\"completed\":1.5},\"type\":\"assistant\",\"agent\":\"a\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[]}";
  msg_case 136 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"system\"}";
  msg_case 137 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"system\",\"text\":\"t\",\"description\":5}";
  msg_case 138 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"synthetic\",\"description\":\"d\"}";
  msg_case 139 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"agent-switched\"}";
  msg_case 140 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"agent-switched\",\"agent\":\"a\",\"previous\":5}";
  msg_case 141 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"model-switched\"}";
  msg_case 142 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"model-switched\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"previous\":{}}";
  msg_case 143 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"idle\"}";
  msg_case 144 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"idle\",\"outcome\":\"done\"}";
  msg_case 145 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"idle\",\"outcome\":\"failed\",\"error\":[]}";
  msg_case 146 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"reason\":\"auto\",\"summary\":\"s\"}";
  msg_case 147 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"running\",\"summary\":\"s\"}";
  msg_case 148 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"running\",\"reason\":\"x\",\"summary\":\"s\"}";
  msg_case 149 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"bogus\",\"reason\":\"auto\"}";
  msg_case 150 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"running\",\"reason\":\"auto\"}";
  msg_case 151 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\",\"model\":{},\"summary\":\"s\"}";
  msg_case 152 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\",\"credentialID\":5,\"summary\":\"s\"}";
  msg_case 153 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\",\"native\":[],\"summary\":\"s\"}";
  msg_case 154 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\",\"native\":{\"messages\":{}},\"summary\":\"s\"}";
  msg_case 155 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\"}";
  msg_case 156 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\",\"summary\":\"s\",\"cost\":\"x\"}";
  msg_case 157 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"completed\",\"reason\":\"auto\",\"summary\":\"s\",\"tokens\":{}}";
  msg_case 158 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"failed\",\"reason\":\"auto\"}";
  msg_case 159 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"failed\",\"reason\":\"auto\",\"error\":{\"type\":\"t\",\"message\":\"m\"},\"cost\":\"x\"}";
  msg_case 160 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"failed\",\"reason\":\"auto\",\"error\":{\"type\":\"t\",\"message\":\"m\"},\"tokens\":{}}";
  msg_case 161 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"compaction\",\"status\":\"running\",\"reason\":\"auto\",\"summary\":\"s\",\"tokens\":{}}";
  msg_case 162 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\"}";
  msg_case 163 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{}}";
  msg_case 164 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{\"directory\":5}}";
  msg_case 165 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{\"directory\":\"/x\",\"workspaceID\":5}}";
  msg_case 166 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{\"directory\":\"/x\"},\"projectID\":5}";
  msg_case 167 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{\"directory\":\"/x\"},\"previous\":[]}";
  msg_case 168 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{\"directory\":\"/x\"},\"previous\":{}}";
  msg_case 169 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{\"directory\":\"/x\"},\"previous\":{\"location\":{}}}";
  msg_case 170 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"location-switched\",\"location\":{\"directory\":\"/x\"},\"previous\":{\"location\":{\"directory\":\"/y\"},\"projectID\":5}}";
  msg_case 171 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"skill\",\"name\":\"n\",\"text\":\"t\"}";
  msg_case 172 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"skill\",\"skill\":\"s\",\"text\":\"t\"}";
  msg_case 173 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"skill\",\"skill\":\"s\",\"name\":\"n\"}";
  msg_case 174 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"command\":\"c\",\"status\":\"running\"}";
  msg_case 175 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"s\",\"status\":\"running\"}";
  msg_case 176 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"s\",\"command\":\"c\"}";
  msg_case 177 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"s\",\"command\":\"c\",\"status\":\"done\"}";
  msg_case 178 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"s\",\"command\":\"c\",\"status\":\"running\",\"exit\":\"x\"}";
  msg_case 179 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"s\",\"command\":\"c\",\"status\":\"running\",\"output\":{}}";
  msg_case 180 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"s\",\"command\":\"c\",\"status\":\"running\",\"output\":{\"output\":\"o\",\"cursor\":0,\"size\":0}}";
  msg_case 181 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"s\",\"command\":\"c\",\"status\":\"running\",\"output\":{\"output\":\"o\",\"cursor\":0.5,\"size\":0,\"truncated\":false}}";
  msg_case 182 "{\"id\":\"msg_1\",\"time\":{\"created\":1000},\"type\":\"shell\",\"shellID\":\"s\",\"command\":\"c\",\"status\":\"running\",\"output\":{\"output\":\"o\",\"cursor\":0,\"size\":0,\"truncated\":\"no\"}}";
  msg_case 183 "{\"id\":\"msg_1\",\"time\":{\"created\":1,\"completed\":\"x\"},\"type\":\"shell\",\"shellID\":\"s\",\"command\":\"c\",\"status\":\"exited\"}";
  msg_case 184 "{\"id\":\"msg_first\",\"id\":\"msg_second\",\"time\":{\"created\":1},\"type\":\"user\",\"text\":\"a\",\"text\":\"b\"}";
  msg_case 185 "{\"id\":\"msg_1\",\"time\":{\"created\":1,\"created\":2},\"type\":\"user\",\"text\":\"t\"}";
  msg_case 186 "{\"id\":\"msg_1\",\"metadata\":{\"a\":1,\"a\":2},\"time\":{\"created\":1},\"type\":\"user\",\"text\":\"t\"}";
  sub_case "model" 0 "{\"id\":\"m\",\"providerID\":\"p\"}";
  sub_case "model" 1 "{\"id\":\"m\",\"providerID\":\"p\",\"variant\":\"v\"}";
  sub_case "model" 2 "{}";
  sub_case "model" 3 "[]";
  sub_case "model" 4 "{\"id\":1,\"providerID\":\"p\"}";
  sub_case "error" 0 "{\"type\":\"t\",\"message\":\"m\"}";
  sub_case "error" 1 "{\"type\":\"t\",\"message\":\"m\",\"status\":500,\"retryAfterMs\":0}";
  sub_case "error" 2 "{\"type\":\"t\"}";
  sub_case "error" 3 "5";
  sub_case "snapshot" 0 "{}";
  sub_case "snapshot" 1 "{\"start\":\"a\"}";
  sub_case "snapshot" 2 "{\"end\":\"b\",\"files\":[]}";
  sub_case "snapshot" 3 "{\"files\":[\"x\",\"y\"]}";
  sub_case "snapshot" 4 "{\"files\":[1,\"y\"]}";
  sub_case "snapshot" 5 "{\"files\":\"x\"}";
  sub_case "snapshot" 6 "[]";
  sub_case "retry" 0 "{\"attempt\":1,\"at\":0,\"error\":{\"type\":\"t\",\"message\":\"m\"}}";
  sub_case "retry" 1 "{\"attempt\":3,\"at\":1e15,\"error\":{\"type\":\"t\",\"message\":\"m\",\"status\":1}}";
  sub_case "retry" 2 "{\"attempt\":0,\"at\":0,\"error\":{\"type\":\"t\",\"message\":\"m\"}}";
  sub_case "retry" 3 "{}";
  sub_case "tokens" 0 "{\"input\":1,\"output\":2,\"reasoning\":3,\"cache\":{\"read\":4,\"write\":5}}";
  sub_case "tokens" 1 "{\"input\":0.1,\"output\":-0.0,\"reasoning\":1e20,\"cache\":{\"read\":0,\"write\":0}}";
  sub_case "tokens" 2 "{}";
  sub_case "tokens" 3 "{\"input\":1,\"output\":2,\"reasoning\":3,\"cache\":{\"read\":4}}";
  sub_case "tool_content" 0 "{\"type\":\"text\",\"text\":\"x\"}";
  sub_case "tool_content" 1 "{\"type\":\"file\",\"uri\":\"u\",\"mime\":\"m\"}";
  sub_case "tool_content" 2 "{\"type\":\"file\",\"uri\":\"u\",\"mime\":\"m\",\"name\":\"n\"}";
  sub_case "tool_content" 3 "{\"type\":\"x\"}";
  sub_case "tool_content" 4 "{}";
  sub_case "tool_contents" 0 "[]";
  sub_case "tool_contents" 1 "[{\"type\":\"text\",\"text\":\"a\"},{\"type\":\"file\",\"uri\":\"u\",\"mime\":\"m\"}]";
  sub_case "tool_contents" 2 "[{\"type\":\"x\"},{\"type\":\"y\"}]";
  sub_case "tool_contents" 3 "{}";
  sub_case "tool_contents" 4 "[5]";
  sub_case "tool_state" 0 "{\"status\":\"streaming\",\"input\":\"x\"}";
  sub_case "tool_state" 1 "{\"status\":\"running\",\"input\":{},\"metadata\":{}}";
  sub_case "tool_state" 2 "{\"status\":\"running\",\"input\":{\"a\":1},\"metadata\":{\"b\":2},\"data\":null}";
  sub_case "tool_state" 3 "{\"status\":\"completed\",\"input\":{},\"content\":[]}";
  sub_case "tool_state" 4 "{\"status\":\"error\",\"input\":{},\"error\":{\"type\":\"t\",\"message\":\"m\"}}";
  sub_case "tool_state" 5 "{\"status\":\"x\"}";
  sub_case "tool_state" 6 "{}";
  sub_case "assistant_content" 0 "{\"type\":\"text\",\"text\":\"x\"}";
  sub_case "assistant_content" 1 "{\"type\":\"reasoning\",\"text\":\"r\",\"time\":{\"completed\":5}}";
  sub_case "assistant_content" 2 "{\"type\":\"compaction\",\"provider\":\"p\"}";
  sub_case "assistant_content" 3 "{\"type\":\"compaction\",\"provider\":\"p\",\"encrypted\":\"e\",\"text\":\"t\"}";
  sub_case "assistant_content" 4 "{\"type\":\"tool\",\"id\":\"t\",\"name\":\"n\",\"state\":{\"status\":\"streaming\",\"input\":\"x\"},\"time\":{\"created\":1}}";
  sub_case "assistant_content" 5 "{\"type\":\"x\"}";
  sub_case "assistant_content" 6 "[]";
  sub_case "location" 0 "{\"directory\":\"/x\"}";
  sub_case "location" 1 "{\"directory\":\"/x\",\"workspaceID\":\"w\"}";
  sub_case "location" 2 "{}";
  sub_case "location" 3 "\"/x\"";
  sub_case "shell_output" 0 "{\"output\":\"o\",\"cursor\":1,\"size\":2,\"truncated\":true}";
  sub_case "shell_output" 1 "{}";
  sub_case "shell_output" 2 "{\"output\":\"o\",\"cursor\":1,\"size\":2,\"truncated\":1}";
  constructed ();
  constructed_json ();
  generated ();
  Printf.printf "pool0=0\npool1=1\npool2=1\n"
