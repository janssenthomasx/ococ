(* tool_grep oracle: real lib/tool_grep.ml + lib/tool_glob.ml
   with stubbed host modules (File_access/Tool_read/Global_paths/
   Which_util/Deps) and a fake rg script emitting --json rows,
   so run_rg's fork/pipe/select path runs for real. *)

let esc s =
  let b = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' && c <> '|' then Buffer.add_char b c
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let line tag label value = Printf.printf "%s|%s|%s\n" tag label value
let bstr b = if b then "true" else "false"

let fix = "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-w-evidence/tool_grep/fix"
let proj = fix ^ "/proj"

let json_esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | c when Char.code c < 32 ->
          Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let sub_json (text, start, end_) =
  Printf.sprintf "{\"match\":{\"text\":\"%s\"},\"start\":%d,\"end\":%d}"
    (json_esc text) start end_

let match_line ?(path_text = "src/a.ts") ?(lines_text = "hello world\n")
    ?(line_number = "3") ?(offset = "42") ?(subs = [ ("world", 6, 11) ]) () =
  Printf.sprintf
    "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"%s\"},\"lines\":{\"text\":\"%s\"},\"line_number\":%s,\"absolute_offset\":%s,\"submatches\":[%s]}}"
    (json_esc path_text) (json_esc lines_text) line_number offset
    (String.concat "," (List.map sub_json subs))

let match_s (m : Tool_grep.match_) =
  Printf.sprintf "%s:%s:%d:%d:[%s]:[%s]" (esc m.entry_path) m.entry_type m.line
    m.offset (esc m.text)
    (String.concat ";"
       (List.map
          (fun (s : Tool_grep.submatch) ->
            Printf.sprintf "%s,%d,%d" (esc s.text) s.start s.end_)
          m.submatches))

let parse_case label ~cwd ~search_cwd text =
  let r =
    match Tool_grep.parse_match ~cwd ~search_cwd text with
    | Some m -> match_s m
    | None -> "none"
  in
  line "parse" label (r ^ "|is=" ^ bstr (Tool_grep.is_match_line text))

let rep c n = String.make n c
let emoji = "\240\159\152\128" (* U+1F600 *)
let eacute = "\195\169" (* U+00E9 *)

let parse_cases () =
  parse_case "p00" ~cwd:proj ~search_cwd:proj (match_line ());
  parse_case "p01" ~cwd:proj ~search_cwd:proj "{\"type\":\"begin\",\"data\":{\"path\":{\"text\":\"x\"}}}";
  parse_case "p02" ~cwd:proj ~search_cwd:proj "{\"type\":\"end\",\"data\":{}}";
  parse_case "p03" ~cwd:proj ~search_cwd:proj "not json";
  parse_case "p04" ~cwd:proj ~search_cwd:proj "";
  parse_case "p05" ~cwd:proj ~search_cwd:proj (match_line () ^ " trailing");
  parse_case "p06" ~cwd:proj ~search_cwd:proj (match_line ~path_text:"./src/../src/b.ts" ());
  parse_case "p07" ~cwd:proj ~search_cwd:(proj ^ "/src") (match_line ~path_text:"sub/c.ts" ());
  parse_case "p08" ~cwd:(proj ^ "/src") ~search_cwd:proj (match_line ~path_text:"src/a.ts" ());
  parse_case "p09" ~cwd:proj ~search_cwd:proj (match_line ~path_text:"/abs/path.ts" ());
  parse_case "p10" ~cwd:proj ~search_cwd:proj "{\"type\":\"x\",\"type\":\"match\",\"data\":{}}";
  parse_case "p11" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\"}";
  parse_case "p12" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":null}";
  parse_case "p13" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{}}";
  parse_case "p14" ~cwd:proj ~search_cwd:proj (match_line ~line_number:"2.9" ~offset:"-2.9" ());
  parse_case "p15" ~cwd:proj ~search_cwd:proj (match_line ~line_number:"1e2" ~offset:"1e30" ());
  parse_case "p16" ~cwd:proj ~search_cwd:proj (match_line ~line_number:"4611686018427387904" ~offset:"1e19" ());
  parse_case "p17" ~cwd:proj ~search_cwd:proj (match_line ~line_number:"1e" ());
  parse_case "p18" ~cwd:proj ~search_cwd:proj (match_line ~line_number:"+7" ~offset:".5" ());
  parse_case "p19" ~cwd:proj ~search_cwd:proj (match_line ~line_number:"5." ~offset:"1e999" ());
  parse_case "p20" ~cwd:proj ~search_cwd:proj (match_line ~line_number:"1.2.3" ());
  parse_case "p21" ~cwd:proj ~search_cwd:proj (match_line ~line_number:"\"9\"" ~offset:"true" ());
  parse_case "p22" ~cwd:proj ~search_cwd:proj (match_line ~subs:[] ());
  parse_case "p23" ~cwd:proj ~search_cwd:proj (match_line ~subs:(List.init 105 (fun i -> ("m" ^ string_of_int i, i, i + 1))) ());
  parse_case "p24" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"bytes\":\"c3JjL2EudHM=\"},\"lines\":{\"bytes\":\"aGVsbG8=\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[{\"match\":{\"bytes\":\"aGk=\"},\"start\":0,\"end\":2}]}}";
  parse_case "p25" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"bytes\":\"//8=\"},\"lines\":{\"bytes\":\"YQ==\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p26" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":5,\"bytes\":\"Yg==\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p27" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"a\\ud83d\\ude00b\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p28" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"a\\ud83db\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p29" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"a\\ud83d\\u0041b\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p30" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"a\\ud83d\\n\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p31" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"a\\ud83d\\uZZZZ\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p32" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"a\\u1_23b\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p33" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"a\\u_123b\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p34" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"a\\u123_b\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p35" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"a\\x\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p36" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"a\\/b\\b\\f\\r\\t\"},\"lines\":{\"text\":\"x\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}";
  parse_case "p37" ~cwd:proj ~search_cwd:proj "  { \"type\" : \"match\" , \"data\" : { \"path\" : { \"text\" : \"w.ts\" } , \"lines\" : { \"text\" : \"y\" } , \"line_number\" : 8 , \"absolute_offset\" : 9 , \"submatches\" : [ ] } }  ";
  parse_case "p38" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"w.ts\"},\"lines\":{\"text\":\"y\"},\"line_number\":8,\"absolute_offset\":9,\"submatches\":{}}}";
  parse_case "p39" ~cwd:proj ~search_cwd:proj "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"w.ts\"},\"lines\":{\"text\":\"y\"},\"line_number\":8,\"absolute_offset\":9,\"submatches\":[{\"start\":\"x\"},{\"match\":{\"text\":\"z\"}}]}}";
  (* preview cases *)
  parse_case "v00" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 2500) ~subs:[ ("a", 0, 1) ] ());
  parse_case "v01" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 2500) ~subs:[ ("a", 1250, 1251) ] ());
  parse_case "v02" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 2500) ~subs:[ ("a", 2499, 2500) ] ());
  parse_case "v03" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 2000) ~subs:[ ("a", 100, 101) ] ());
  parse_case "v04" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 2001) ~subs:[ ("a", 100, 101) ] ());
  parse_case "v05" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 1999 ^ emoji ^ rep 'b' 100) ~subs:[ ("x", 1999, 2003) ] ());
  parse_case "v06" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 1999 ^ emoji ^ rep 'b' 100) ~subs:[ ("x", 2001, 2003) ] ());
  parse_case "v07" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 1999 ^ emoji ^ rep 'b' 100) ~subs:[ ("x", 2000, 2001) ] ());
  parse_case "v08" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(String.concat "" (List.init 2100 (fun _ -> eacute))) ~subs:[ ("x", 4198, 4200) ] ());
  parse_case "v09" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(String.concat "" (List.init 1500 (fun _ -> eacute))) ~subs:[ ("x", 10, 12) ] ());
  parse_case "v10" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 2500) ~subs:[] ());
  parse_case "v11" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 3000) ~subs:[ ("a", 5000, 5001) ] ());
  parse_case "v12" ~cwd:proj ~search_cwd:proj (match_line ~lines_text:(rep 'a' 3000) ~subs:[ ("a", -5, 0) ] ());
  ()

let mk_match path line_no text subs : Tool_grep.match_ =
  { entry_path = path; entry_type = "file"; line = line_no; offset = 0; text; submatches = subs }

let mk_sub text start end_ : Tool_grep.submatch = { text; start; end_ }

let render_case label ?max_bytes matches truncated =
  line "render" label (esc (Tool_grep.to_model_content ?max_bytes matches truncated))

let render_cases () =
  render_case "r00" [] false;
  render_case "r01" [] true;
  render_case "r02" [ mk_match "a.ts" 3 "hello" [ mk_sub "h" 0 1 ] ] false;
  render_case "r03" [ mk_match "a.ts" 3 "hello" []; mk_match "a.ts" 9 "world" []; mk_match "b.ts" 1 "x" [] ] false;
  render_case "r04" [ mk_match "a.ts" 3 "hello" [] ] true;
  render_case "r05" [ mk_match "a.ts" 3 (rep 'a' 2100) [ mk_sub "a" 0 1; mk_sub "a" 5 6 ] ] false;
  render_case "r06" [ mk_match "a.ts" 3 (rep 'a' 2100) (List.init 100 (fun i -> mk_sub "a" i (i + 1))) ] false;
  render_case "r07" [ mk_match "a.ts" 3 (rep 'a' 2100) [ mk_sub "a" 0 1 ] ] false;
  render_case "r08" [ mk_match "a.ts" 3 "short" [ mk_sub "a" 0 1; mk_sub "a" 2 3 ] ] false;
  render_case "r09" ~max_bytes:120 [ mk_match "a.ts" 3 "hello" []; mk_match "a.ts" 4 "world" []; mk_match "b.ts" 1 "x" [] ] false;
  render_case "r10" ~max_bytes:60 [ mk_match "a.ts" 3 "hello" [] ] false;
  render_case "r11" ~max_bytes:100000 (List.init 5 (fun i -> mk_match ("f" ^ string_of_int i ^ ".ts") i "text" [])) false;
  render_case "r12" ~max_bytes:200 (List.init 5 (fun i -> mk_match ("f" ^ string_of_int i ^ ".ts") i "text" [])) false;
  render_case "r13" [ mk_match "" 1 "t" [] ] false;
  render_case "r14" [ mk_match "a.ts" 3 (rep 'a' 2003) [ mk_sub "a" 0 1; mk_sub "a" 2 3 ] ] false;
  ()

let json_of_message (j : Message.json) : Json.t =
  let rec go = function
    | Message.Null -> Json.Null
    | Message.Bool b -> Json.Bool b
    | Message.Int i -> Json.Number (string_of_int i)
    | Message.Float f -> Json.Number (string_of_float f)
    | Message.String s -> Json.String s
    | Message.Array items -> Json.Array (List.map go items)
    | Message.Object fields -> Json.Object (List.map (fun (k, v) -> (k, go v)) fields)
  in
  go j

let req_s (r : Tool_glob.permission_request) =
  Printf.sprintf "%s:%s:%s:%s" r.action
    (String.concat "," (List.map esc r.resources))
    (match r.save with None -> "-" | Some ss -> String.concat "," (List.map esc ss))
    (Json.to_string (json_of_message (Message.Object r.metadata)))

let reqs_s rs = String.concat ";;" (List.map req_s rs)

let input_s pattern path include_ literal case_sensitive limit : Tool_grep.input =
  { pattern; path; include_; literal; case_sensitive; limit }

let perm_cases () =
  Unix.putenv "TG_EXT" "";
  line "perm" "p00" (reqs_s (Tool_grep.permission_requests ~cwd:proj (input_s "foo" None None None None None)));
  Unix.putenv "TG_EXT" "";
  line "perm" "p01" (reqs_s (Tool_grep.permission_requests ~cwd:proj (input_s "foo" (Some "src") (Some "*.ts") (Some true) (Some false) (Some 5))));
  Unix.putenv "TG_EXT" "/ext";
  line "perm" "p02" (reqs_s (Tool_grep.permission_requests ~cwd:proj (input_s "a b" (Some "~/x") None (Some false) (Some true) (Some 0))));
  Unix.putenv "TG_EXT" "/ext2|/save2";
  line "perm" "p03" (reqs_s (Tool_grep.permission_requests ~cwd:proj (input_s "" None (Some "") None None None)));
  Unix.putenv "TG_EXT" "|";
  line "perm" "p04" (reqs_s (Tool_grep.permission_requests ~cwd:proj (input_s "x" (Some "/abs") None None None (Some 100))));
  ()

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_args () =
  match Sys.getenv_opt "TG_ARGS_FILE" with
  | Some f when Sys.file_exists f ->
      let ic = open_in_bin f in
      let s = really_input_string ic (in_channel_length ic) in
      close_in ic;
      (match String.split_on_char '\n' s |> List.filter (fun x -> x <> "") with
       | [] -> "-"
       | parts -> String.concat " " (List.map esc parts))
  | _ -> "-"

let exec_case label ~cwd ~loc ~deny ~input =
  let count = ref 0 in
  let trace = ref [] in
  let authorize (r : Tool_glob.permission_request) =
    trace := r.action :: !trace;
    let i = !count in
    incr count;
    i <> deny
  in
  let requests = Tool_grep.permission_requests ~cwd input in
  let result = Tool_grep.execute ?location:loc ~cwd ~authorize input in
  let trace_s = String.concat ";" (List.rev !trace) in
  let requests = if !count = 0 then [] else requests in
  let body =
    match result with
    | Error e ->
        Printf.sprintf "ok=false|err=%s|matches=|trunc=false|count=0|content=|args=%s|reqs=%s|trace=%s"
          (esc e) (read_args ()) (reqs_s requests) trace_s
    | Ok r ->
        Printf.sprintf "ok=true|err=|matches=%s|trunc=%s|count=%d|content=%s|args=%s|reqs=%s|trace=%s"
          (String.concat ";" (List.map match_s r.matches))
          (bstr r.truncated) r.count (esc r.content) (read_args ()) (reqs_s requests) trace_s
  in
  line "exec" label body

let ev = "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-w-evidence/tool_grep"

let exec_setup ~lines ~stderr ~code ~which ~ext ?(sleep = "") () =
  write_file (ev ^ "/rg_lines") lines;
  write_file (ev ^ "/rg_stderr") stderr;
  (try Sys.remove (ev ^ "/rg_args") with _ -> ());
  Unix.putenv "TG_RG_LINES" (ev ^ "/rg_lines");
  Unix.putenv "TG_RG_STDERR" (ev ^ "/rg_stderr");
  Unix.putenv "TG_RG_CODE" (string_of_int code);
  Unix.putenv "TG_RG_SLEEP" sleep;
  Unix.putenv "TG_WHICH" which;
  Unix.putenv "TG_EXT" ext

let exec_cases () =
  let fake = ev ^ "/fake-rg" in
  Unix.putenv "TG_ARGS_FILE" (ev ^ "/rg_args");
  Unix.putenv "OPENCODE_RIPGREP_PATH" "";
  Unix.putenv "TG_DOWNLOADED" "";
  let two_matches =
    "{\"type\":\"begin\",\"data\":{\"path\":{\"text\":\"src/a.ts\"}}}\n"
    ^ match_line () ^ "\n"
    ^ match_line ~path_text:"src/b.ts" ~lines_text:"second hit\n" ~line_number:"7" ~offset:"100" ~subs:[ ("hit", 7, 10) ] ()
    ^ "\n{\"type\":\"end\",\"data\":{}}\n"
  in
  exec_setup ~lines:two_matches ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e00" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "world" None None None None None);
  exec_setup ~lines:"" ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e01" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "" None None None None None);
  exec_setup ~lines:"" ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e02" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "x" None None None None (Some 0));
  exec_setup ~lines:"" ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e03" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "x" None None None None (Some (-3)));
  exec_setup ~lines:"" ~stderr:"" ~code:0 ~which:"" ~ext:"" ();
  exec_case "e04" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "x" None None None None None);
  exec_setup ~lines:"" ~stderr:"" ~code:0 ~which:"" ~ext:"" ();
  exec_case "e05" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "" None None None None None);
  exec_setup ~lines:"" ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e06" ~cwd:proj ~loc:None ~deny:0 ~input:(input_s "x" None None None None None);
  exec_setup ~lines:"" ~stderr:"" ~code:0 ~which:fake ~ext:"/ext" ();
  exec_case "e07" ~cwd:proj ~loc:None ~deny:0 ~input:(input_s "x" None None None None None);
  exec_setup ~lines:"" ~stderr:"" ~code:0 ~which:fake ~ext:"/ext" ();
  exec_case "e08" ~cwd:proj ~loc:None ~deny:1 ~input:(input_s "x" None None None None None);
  exec_setup ~lines:"" ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e09" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "x" (Some "nope") None None None None);
  exec_setup ~lines:(match_line ~path_text:"file.txt" ~lines_text:"in file\n" ~subs:[ ("file", 3, 7) ] () ^ "\n") ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e10" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "file" (Some "../file.txt") None None None None);
  exec_setup ~lines:(match_line ~path_text:"x" ~lines_text:"fifo hit\n" ~subs:[ ("hit", 5, 8) ] () ^ "\n") ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e11" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "hit" (Some "../fifo") None None None None);
  exec_setup ~lines:two_matches ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e12" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "w.rld" (Some "src") (Some "*.ts") (Some true) (Some false) (Some 5));
  exec_setup ~lines:two_matches ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e13" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "w" None (Some "") (Some false) (Some true) None);
  exec_setup ~lines:"" ~stderr:"" ~code:1 ~which:fake ~ext:"" ();
  exec_case "e14" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "zzz" None None None None None);
  exec_setup ~lines:"" ~stderr:"rg: invalid glob 'x': unclosed character class; maybe\n" ~code:2 ~which:fake ~ext:"" ();
  exec_case "e15" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "x" None (Some "[") None None None);
  exec_setup ~lines:"" ~stderr:"regex parse error:\n    (\n    ^\nerror: unclosed group\n" ~code:2 ~which:fake ~ext:"" ();
  exec_case "e16" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "(" None None None None None);
  exec_setup ~lines:"" ~stderr:"error parsing regex: bad\n" ~code:2 ~which:fake ~ext:"" ();
  exec_case "e17" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "(" None None None None None);
  exec_setup ~lines:two_matches ~stderr:"some warning\n" ~code:2 ~which:fake ~ext:"" ();
  exec_case "e18" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "world" None None None None None);
  exec_setup ~lines:"" ~stderr:"boom" ~code:3 ~which:fake ~ext:"" ();
  exec_case "e19" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "x" None None None None None);
  let three =
    match_line () ^ "\n"
    ^ match_line ~path_text:"src/b.ts" ~lines_text:"b\n" ~line_number:"1" ~subs:[ ("b", 0, 1) ] () ^ "\n"
    ^ match_line ~path_text:"src/c.ts" ~lines_text:"c\n" ~line_number:"2" ~subs:[ ("c", 0, 1) ] () ^ "\n"
  in
  exec_setup ~lines:three ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e20" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "x" None None None None (Some 2));
  exec_setup ~lines:three ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e21" ~cwd:proj ~loc:(Some (proj ^ "/src")) ~deny:(-1) ~input:(input_s "x" None None None None None);
  exec_setup ~lines:three ~stderr:"warn" ~code:2 ~which:fake ~ext:"" ();
  exec_case "e22" ~cwd:proj ~loc:(Some (proj ^ "/src")) ~deny:(-1) ~input:(input_s "x" None None None None None);
  exec_setup ~lines:(match_line ~lines_text:(rep 'a' 2500) ~subs:[ ("a", 0, 1); ("a", 5, 6) ] () ^ "\n") ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e23" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "a" None None None None None);
  exec_setup ~lines:"{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"src/a.ts\"},\"lines\":{\"text\":\"bad \xff byte\n\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}\n" ~stderr:"" ~code:0 ~which:fake ~ext:"" ();
  exec_case "e24" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "bad" None None None None None);
  exec_setup ~lines:"" ~stderr:"" ~code:0 ~which:fake ~ext:"" ~sleep:"31" ();
  exec_case "e25" ~cwd:proj ~loc:None ~deny:(-1) ~input:(input_s "x" None None None None None);
  exec_setup ~lines:two_matches ~stderr:"" ~code:0 ~which:fake ~ext:"/ext|/sv" ();
  exec_case "e26" ~cwd:proj ~loc:None ~deny:5 ~input:(input_s "world" (Some "~/x") None None None None);
  ()

let () =
  Unix.putenv "HOME" fix;
  parse_cases ();
  render_cases ();
  perm_cases ();
  exec_cases ()
