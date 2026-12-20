(* tool_glob oracle: real lib/tool_glob.ml with stubbed host modules
   (File_access/Tool_read/Global_paths/Which_util/Deps) and a fake rg
   script, so run_rg's fork/pipe/select path runs for real. *)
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
let opt_s = function None -> "-" | Some s -> esc s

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

let input_s pattern path hidden limit : Tool_glob.input =
  { pattern; path; hidden; limit }

let pure_cases () =
  line "norm" "n00" (esc (Tool_glob.normalize ""));
  line "norm" "n01" (esc (Tool_glob.normalize "."));
  line "norm" "n02" (esc (Tool_glob.normalize "/"));
  line "norm" "n03" (esc (Tool_glob.normalize "//"));
  line "norm" "n04" (esc (Tool_glob.normalize "a/b"));
  line "norm" "n05" (esc (Tool_glob.normalize "a//b"));
  line "norm" "n06" (esc (Tool_glob.normalize "a/./b"));
  line "norm" "n07" (esc (Tool_glob.normalize "a/../b"));
  line "norm" "n08" (esc (Tool_glob.normalize "../a"));
  line "norm" "n09" (esc (Tool_glob.normalize "../../a"));
  line "norm" "n10" (esc (Tool_glob.normalize "/../a"));
  line "norm" "n11" (esc (Tool_glob.normalize "/a/../../b"));
  line "norm" "n12" (esc (Tool_glob.normalize "a/b/"));
  line "norm" "n13" (esc (Tool_glob.normalize "./a"));
  line "norm" "n14" (esc (Tool_glob.normalize "a/."));
  line "norm" "n15" (esc (Tool_glob.normalize ".."));
  line "norm" "n16" (esc (Tool_glob.normalize "/."));
  line "norm" "n17" (esc (Tool_glob.normalize "a/../../.."));
  line "norm" "n18" (esc (Tool_glob.normalize "x/y/z/../../../w"));
  line "norm" "n19" (esc (Tool_glob.normalize "/a/b/c"));
  line "norm" "n20" (esc (Tool_glob.normalize "a//..//b"));
  line "norm" "n21" (esc (Tool_glob.normalize "..."));
  line "norm" "n22" (esc (Tool_glob.normalize "....//a"));
  line "norm" "n23" (esc (Tool_glob.normalize "a/.."));
  line "norm" "n24" (esc (Tool_glob.normalize "/.."));
  line "norm" "n25" (esc (Tool_glob.normalize "a/b/../.."));
  line "norm" "n26" (esc (Tool_glob.normalize "a/b/../../c"));
  line "norm" "n27" (esc (Tool_glob.normalize "a/b/c/../../.."));
  line "norm" "n28" (esc (Tool_glob.normalize "/a/b/../../../c"));
  line "resolve" "r00" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~"));
  line "resolve" "r01" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~/x"));
  line "resolve" "r02" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "rel"));
  line "resolve" "r03" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "/abs"));
  line "resolve" "r04" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "../up"));
  line "resolve" "r05" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "./here"));
  line "resolve" "r06" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~/../x"));
  line "resolve" "r15" (esc (Tool_glob.resolve ~cwd:"/" "a"));
  line "resolve" "r16" (esc (Tool_glob.resolve ~cwd:"/a/b" "../../c"));
  line "resolve" "r17" (esc (Tool_glob.resolve ~cwd:"relcwd" "x"));
  line "resolve" "r18" (esc (Tool_glob.resolve ~cwd:"/a/b/" "c"));
  line "contains" "c00" (bstr (Tool_glob.contains ~root:"/a/b" "/a/b"));
  line "contains" "c01" (bstr (Tool_glob.contains ~root:"/a/b" "/a/b/c"));
  line "contains" "c02" (bstr (Tool_glob.contains ~root:"/a/b" "/a/bc"));
  line "contains" "c03" (bstr (Tool_glob.contains ~root:"/a/b" "/a"));
  line "contains" "c04" (bstr (Tool_glob.contains ~root:"/" "/a"));
  line "contains" "c05" (bstr (Tool_glob.contains ~root:"/" "/"));
  line "contains" "c06" (bstr (Tool_glob.contains ~root:"" "x"));
  line "contains" "c07" (bstr (Tool_glob.contains ~root:"" ""));
  line "contains" "c08" (bstr (Tool_glob.contains ~root:"/a/" "/a/b"));
  line "contains" "c09" (bstr (Tool_glob.contains ~root:"a" "a/b"));
  line "contains" "c10" (bstr (Tool_glob.contains ~root:"a" "ab"));
  line "contains" "c11" (bstr (Tool_glob.contains ~root:"/a/b" "/a/b/"));
  line "contains" "c12" (bstr (Tool_glob.contains ~root:"/a/b" "/a/b//c"));
  line "dirbase" "d00" (esc (Tool_glob.dirname "a/b/c") ^ "/" ^ esc (Tool_glob.basename "a/b/c"));
  line "dirbase" "d01" (esc (Tool_glob.dirname "a") ^ "/" ^ esc (Tool_glob.basename "a"));
  line "dirbase" "d02" (esc (Tool_glob.dirname "/a") ^ "/" ^ esc (Tool_glob.basename "/a"));
  line "dirbase" "d03" (esc (Tool_glob.dirname "/") ^ "/" ^ esc (Tool_glob.basename "/"));
  line "dirbase" "d04" (esc (Tool_glob.dirname "") ^ "/" ^ esc (Tool_glob.basename ""));
  line "dirbase" "d05" (esc (Tool_glob.dirname "a/") ^ "/" ^ esc (Tool_glob.basename "a/"));
  line "dirbase" "d06" (esc (Tool_glob.dirname "/a/b/") ^ "/" ^ esc (Tool_glob.basename "/a/b/"));
  line "dirbase" "d07" (esc (Tool_glob.dirname "a//b") ^ "/" ^ esc (Tool_glob.basename "a//b"));
  line "dirbase" "d08" (esc (Tool_glob.dirname ".") ^ "/" ^ esc (Tool_glob.basename "."));
  line "dirbase" "d09" (esc (Tool_glob.dirname "..") ^ "/" ^ esc (Tool_glob.basename ".."));
  line "dirbase" "d10" (esc (Tool_glob.dirname "a/b/.") ^ "/" ^ esc (Tool_glob.basename "a/b/."));
  line "dirbase" "d11" (esc (Tool_glob.dirname "//x") ^ "/" ^ esc (Tool_glob.basename "//x"));
  line "dirbase" "d12" (esc (Tool_glob.dirname "a/b//") ^ "/" ^ esc (Tool_glob.basename "a/b//"));
  line "relto" "t00" (esc (Tool_glob.relative_to ~from:"/a/b" "/a/b"));
  line "relto" "t01" (esc (Tool_glob.relative_to ~from:"/a/b" "/a/b/c/d"));
  line "relto" "t02" (esc (Tool_glob.relative_to ~from:"/a/b/c" "/a"));
  line "relto" "t03" (esc (Tool_glob.relative_to ~from:"/a/b" "/x/y"));
  line "relto" "t04" (esc (Tool_glob.relative_to ~from:"/" "/a"));
  line "relto" "t05" (esc (Tool_glob.relative_to ~from:"/a" "/"));
  line "relto" "t06" (esc (Tool_glob.relative_to ~from:"/a/b/" "/a/b/c"));
  line "relto" "t07" (esc (Tool_glob.relative_to ~from:"/a//b" "/a/b"));
  line "relto" "t08" (esc (Tool_glob.relative_to ~from:"a/b" "a/c"));
  line "relto" "t09" (esc (Tool_glob.relative_to ~from:"/a/b" "/a/bc/d"));
  line "relto" "t10" (esc (Tool_glob.relative_to ~from:"/x" "/x"));
  line "relto" "t11" (esc (Tool_glob.relative_to ~from:"/a/b/c/d" "/a/b"));
  line "relto" "t12" (esc (Tool_glob.relative_to ~from:"/" "/"));
  line "relto" "t13" (esc (Tool_glob.relative_to ~from:"a" "b"));
  line "relto" "t14" (esc (Tool_glob.relative_to ~from:"/a/b" "/a/b/c/../d"));
  line "trim" "m00" (esc (Tool_glob.trim ""));
  line "trim" "m01" (esc (Tool_glob.trim " x "));
  line "trim" "m02" (esc (Tool_glob.trim "\n\tx\r\n"));
  line "trim" "m03" (esc (Tool_glob.trim "   "));
  line "trim" "m04" (esc (Tool_glob.trim "a b"));
  line "trim" "m05" (esc (Tool_glob.trim "\r\n"));
  line "trim" "m06" (esc (Tool_glob.trim "x"));
  line "trim" "m07" (esc (Tool_glob.trim "\tx"));
  line "trim" "m08" (esc (Tool_glob.trim "x\n\n"));
  line "trim" "m09" (esc (Tool_glob.trim " \r x \t "));
  line "globmsg" "g00" (opt_s (Tool_glob.invalid_glob_message "rg: error parsing glob 'x': y\n"));
  line "globmsg" "g01" (opt_s (Tool_glob.invalid_glob_message "error parsing glob foo"));
  line "globmsg" "g02" (opt_s (Tool_glob.invalid_glob_message "rg: error parsing glob "));
  line "globmsg" "g03" (opt_s (Tool_glob.invalid_glob_message "error parsing glob"));
  line "globmsg" "g04" (opt_s (Tool_glob.invalid_glob_message " rg: error parsing glob x"));
  line "globmsg" "g05" (opt_s (Tool_glob.invalid_glob_message "rg: error parsing glob"));
  line "globmsg" "g06" (opt_s (Tool_glob.invalid_glob_message "error parsing glob \n x \n"));
  line "globmsg" "g07" (opt_s (Tool_glob.invalid_glob_message ""));
  line "globmsg" "g08" (opt_s (Tool_glob.invalid_glob_message "rg: error parsing globx"));
  line "globmsg" "g09" (opt_s (Tool_glob.invalid_glob_message "error parsing glob  a  b  "));
  line "globmsg" "g10" (opt_s (Tool_glob.invalid_glob_message "rg: error parsing glob\nzz"));
  line "entry" "e00" (esc (Tool_glob.normalize_entry_path "./a"));
  line "entry" "e01" (esc (Tool_glob.normalize_entry_path "/a"));
  line "entry" "e02" (esc (Tool_glob.normalize_entry_path "//a"));
  line "entry" "e03" (esc (Tool_glob.normalize_entry_path "././a"));
  line "entry" "e04" (esc (Tool_glob.normalize_entry_path "/./a"));
  line "entry" "e05" (esc (Tool_glob.normalize_entry_path "."));
  line "entry" "e06" (esc (Tool_glob.normalize_entry_path "./"));
  line "entry" "e07" (esc (Tool_glob.normalize_entry_path "/"));
  line "entry" "e08" (esc (Tool_glob.normalize_entry_path "a"));
  line "entry" "e09" (esc (Tool_glob.normalize_entry_path "./a/b"));
  line "entry" "e10" (esc (Tool_glob.normalize_entry_path ".."));
  line "entry" "e11" (esc (Tool_glob.normalize_entry_path "./../x"));
  line "entry" "e12" (esc (Tool_glob.normalize_entry_path "a/./b"));
  line "entry" "e13" (esc (Tool_glob.normalize_entry_path "/././x"));
  line "entry" "e14" (esc (Tool_glob.normalize_entry_path ".a"));
  line "entry" "e15" (esc (Tool_glob.normalize_entry_path "./.a"));
  line "entry" "e16" (esc (Tool_glob.normalize_entry_path ".../a"));
  line "lossy" "l00" (esc (Tool_bash.utf8_lossy "a\xffb"));
  line "lossy" "l01" (esc (Tool_bash.utf8_lossy "\xc3("));
  line "lossy" "l02" (esc (Tool_bash.utf8_lossy "\xe2\x82"));
  line "lossy" "l03" (esc (Tool_bash.utf8_lossy "\xe2\x82\xac"));
  line "lossy" "l04" (esc (Tool_bash.utf8_lossy "\xed\xa0\x80"));
  line "lossy" "l05" (esc (Tool_bash.utf8_lossy "\xf0\x9f\x98\x80"));
  line "lossy" "l06" (esc (Tool_bash.utf8_lossy "\xf4\x8f\xbf\xbf"));
  line "lossy" "l07" (esc (Tool_bash.utf8_lossy "\xf4\x90\x80\x80"));
  line "lossy" "l08" (esc (Tool_bash.utf8_lossy "\xc0\x80"));
  line "lossy" "l09" (esc (Tool_bash.utf8_lossy "\xe0\x80\x80"));
  line "lossy" "l10" (esc (Tool_bash.utf8_lossy "\xe0\xa0\x80"));
  line "lossy" "l11" (esc (Tool_bash.utf8_lossy "\xf0\x80\x80\x80"));
  line "lossy" "l12" (esc (Tool_bash.utf8_lossy "\xf0\x90\x80\x80"));
  line "lossy" "l13" (esc (Tool_bash.utf8_lossy "a\xe2\x82b"));
  line "lossy" "l14" (esc (Tool_bash.utf8_lossy "\x80"));
  line "lossy" "l15" (esc (Tool_bash.utf8_lossy "\xbf\xbf"));
  line "lossy" "l16" (esc (Tool_bash.utf8_lossy "\xfe"));
  line "lossy" "l17" (esc (Tool_bash.utf8_lossy "\xff\xfea"));
  line "lossy" "l18" (esc (Tool_bash.utf8_lossy "\xe2\x82\xac\xff\xe2\x82"));
  line "lossy" "l19" (esc (Tool_bash.utf8_lossy ""));
  line "lossy" "l20" (esc (Tool_bash.utf8_lossy "\xf0\x9f\x98"));
  line "lossy" "l21" (esc (Tool_bash.utf8_lossy "\xed\x9f\xbf"));
  line "lossy" "l22" (esc (Tool_bash.utf8_lossy "\xf5\x80\x80\x80"));
  line "lossy" "l23" (esc (Tool_bash.utf8_lossy "\xc2\x80"));
  line "lossy" "l24" (esc (Tool_bash.utf8_lossy "\xc2"));
  line "lossy" "l25" (esc (Tool_bash.utf8_lossy "\xdf\xbf"));
  line "lossy" "l26" (esc (Tool_bash.utf8_lossy "\xe0\x9f\xbf"));
  line "lossy" "l27" (esc (Tool_bash.utf8_lossy "\xf0\x8f\xbf\xbf"));
  line "lossy" "l28" (esc (Tool_bash.utf8_lossy "\xf4\x8f\xbf"));
  line "lossy" "l29" (esc (Tool_bash.utf8_lossy "abc"));
  line "consts" "k00" (Tool_glob.name ^ "/" ^ Tool_glob.id ^ "/" ^ string_of_int Tool_glob.default_search_limit ^ "/" ^ string_of_int Tool_glob.default_search_timeout_ms);
  line "consts" "k01" (esc Tool_glob.description);
  line "consts" "k02" (esc Tool_glob.timeout_message);
  ()

let home_cases () =
  Unix.putenv "HOME" "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix";
  line "resolve" "r07" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~"));
  line "resolve" "r08" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~/x"));
  line "resolve" "r09" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~/"));
  line "resolve" "r10" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~x"));
  line "resolve" "r11" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~~"));
  line "resolve" "r12" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~/a/../b"));
  line "resolve" "r19" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~/proj/src"));
  Unix.putenv "HOME" "";
  line "resolve" "r13" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~"));
  line "resolve" "r14" (esc (Tool_glob.resolve ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" "~/x"));
  ()

let findrg_cases () =
  let fake = "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fake-rg" in
  let noexec = "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/file.txt" in
  Unix.putenv "TG_WHICH" "/w/rg";
  Unix.putenv "OPENCODE_RIPGREP_PATH" "";
  Unix.putenv "TG_DOWNLOADED" "";
  line "findrg" "f00" (opt_s (Tool_glob.find_rg ()));
  Unix.putenv "TG_WHICH" "";
  Unix.putenv "OPENCODE_RIPGREP_PATH" fake;
  Unix.putenv "TG_DOWNLOADED" "/d/rg";
  line "findrg" "f01" (opt_s (Tool_glob.find_rg ()));
  Unix.putenv "TG_WHICH" "";
  Unix.putenv "OPENCODE_RIPGREP_PATH" fake;
  Unix.putenv "TG_DOWNLOADED" "/d/rg";
  line "findrg" "f02" (opt_s (Tool_glob.find_rg ()));
  Unix.putenv "TG_WHICH" "";
  Unix.putenv "OPENCODE_RIPGREP_PATH" noexec;
  Unix.putenv "TG_DOWNLOADED" "/d/rg";
  line "findrg" "f03" (opt_s (Tool_glob.find_rg ()));
  Unix.putenv "TG_WHICH" "";
  Unix.putenv "OPENCODE_RIPGREP_PATH" "";
  Unix.putenv "TG_DOWNLOADED" "";
  line "findrg" "f04" (opt_s (Tool_glob.find_rg ()));
  Unix.putenv "TG_WHICH" "";
  Unix.putenv "OPENCODE_RIPGREP_PATH" fake;
  Unix.putenv "TG_DOWNLOADED" "";
  line "findrg" "f05" (opt_s (Tool_glob.find_rg ()));
  Unix.putenv "TG_WHICH" "EMPTY";
  Unix.putenv "OPENCODE_RIPGREP_PATH" "";
  Unix.putenv "TG_DOWNLOADED" "/d/rg";
  line "findrg" "f06" (opt_s (Tool_glob.find_rg ()));
  Unix.putenv "TG_WHICH" "";
  Unix.putenv "OPENCODE_RIPGREP_PATH" "";
  Unix.putenv "TG_DOWNLOADED" "EMPTY";
  line "findrg" "f07" (opt_s (Tool_glob.find_rg ()));
  Unix.putenv "TG_WHICH" "/w/rg";
  Unix.putenv "OPENCODE_RIPGREP_PATH" fake;
  Unix.putenv "TG_DOWNLOADED" "/d/rg";
  line "findrg" "f08" (opt_s (Tool_glob.find_rg ()));
  Unix.putenv "TG_WHICH" "";
  Unix.putenv "OPENCODE_RIPGREP_PATH" "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/nope-rg";
  Unix.putenv "TG_DOWNLOADED" "/d/rg";
  line "findrg" "f09" (opt_s (Tool_glob.find_rg ()));
  ()

let perm_cases () =
  Unix.putenv "TG_EXT" "";
  line "perm" "p00" (reqs_s (Tool_glob.permission_requests ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" (input_s "**/*.ts" None None None)));
  Unix.putenv "TG_EXT" "";
  line "perm" "p01" (reqs_s (Tool_glob.permission_requests ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" (input_s "src/**" (Some "src") (Some true) (Some (5)))));
  Unix.putenv "TG_EXT" "/ext";
  line "perm" "p02" (reqs_s (Tool_glob.permission_requests ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" (input_s "*.md" (Some "~/x") (Some false) (Some (0)))));
  Unix.putenv "TG_EXT" "/ext2|/save2";
  line "perm" "p03" (reqs_s (Tool_glob.permission_requests ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" (input_s "x" (Some "/abs") None None)));
  Unix.putenv "TG_EXT" "|";
  line "perm" "p04" (reqs_s (Tool_glob.permission_requests ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" (input_s "" None None None)));
  Unix.putenv "TG_EXT" "";
  line "perm" "p05" (reqs_s (Tool_glob.permission_requests ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" (input_s "a b" (Some "rel/dir") (Some true) (Some (100)))));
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

let exec_out = Array.make 64 ""

let exec_case idx label ~cwd ~loc ~deny ~input =
  let count = ref 0 in
  let trace = ref [] in
  let authorize (r : Tool_glob.permission_request) =
    trace := r.action :: !trace;
    let i = !count in
    incr count;
    i <> deny
  in
  let requests = Tool_glob.permission_requests ~cwd input in
  let result = Tool_glob.execute ?location:loc ~cwd ~authorize input in
  let trace_s = String.concat ";" (List.rev !trace) in
  let requests = if !count = 0 then [] else requests in
  let body =
    match result with
    | Error e ->
        Printf.sprintf "ok=false|err=%s|entries=|trunc=false|count=0|args=%s|reqs=%s|trace=%s"
          (esc e) (read_args ()) (reqs_s requests) trace_s
    | Ok r ->
        Printf.sprintf "ok=true|err=|entries=%s|trunc=%s|count=%d|args=%s|reqs=%s|trace=%s"
          (String.concat ";" (List.map (fun (e : Tool_glob.entry) -> esc e.path ^ ":" ^ e.entry_type) r.entries))
          (bstr r.truncated) r.count (read_args ()) (reqs_s requests) trace_s
  in
  exec_out.(idx) <- Printf.sprintf "exec|%s|%s" label body

let exec_cases () =
  let fake = "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fake-rg" in
  let lines_f = "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/rg_lines" in
  let stderr_f = "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/rg_stderr" in
  let args_f = "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/rg_args" in
  Unix.putenv "TG_ARGS_FILE" args_f;
  Unix.putenv "OPENCODE_RIPGREP_PATH" "";
  Unix.putenv "TG_DOWNLOADED" "";
  write_file lines_f "src/a.ts\x0asrc/b.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 0 "e00" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 1 "e01" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None (Some (0)));
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 2 "e02" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None (Some (-3)));
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" "";
  Unix.putenv "TG_EXT" "";
  exec_case 3 "e03" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" "";
  Unix.putenv "TG_EXT" "";
  exec_case 4 "e04" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None (Some (0)));
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 5 "e05" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(0) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "/ext";
  exec_case 6 "e06" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(0) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "/ext";
  exec_case 7 "e07" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "/ext|/sv";
  exec_case 8 "e08" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(5) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 9 "e09" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" (Some "nope") None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 10 "e10" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" (Some "../file.txt") None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 11 "e11" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" (Some "../fifo") None None);
  write_file lines_f "src/a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 12 "e12" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" (Some "../linkdir") None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 13 "e13" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" (Some "../dangling") None None);
  write_file lines_f "a.ts\x0ab.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "1";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 14 "e14" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "";
  write_file stderr_f "rg: error parsing glob '[': unclosed character class\x0a";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "2";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 15 "e15" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "";
  write_file stderr_f "error parsing glob 'x': bad\x0a";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "2";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 16 "e16" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "a.ts\x0a";
  write_file stderr_f "rg: something else\x0a";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "2";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 17 "e17" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "3";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 18 "e18" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "";
  write_file stderr_f "error parsing glob ";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "2";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 19 "e19" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "1.ts\x0a2.ts\x0a3.ts\x0a4.ts\x0a5.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 20 "e20" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None (Some (2)));
  write_file lines_f "1.ts\x0a2.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 21 "e21" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None (Some (2)));
  write_file lines_f "1.ts\x0a2.ts\x0a3.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 22 "e22" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None (Some (2)));
  write_file lines_f "./src/a.ts\x0a/abs/b.ts\x0asrc//c.ts\x0a../up.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 23 "e23" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "src/a.ts\x0atop.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 24 "e24" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:(Some "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj/src") ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "src/a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 25 "e25" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:(Some "/") ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "a\xffb.ts\x0a\xc3(x.ts\x0aok.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 26 "e26" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "a.ts\x0a\x0a\x0ab.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 27 "e27" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 28 "e28" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None (Some true) (Some (5)));
  write_file lines_f "a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 29 "e29" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None (Some false) None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 31 "e31" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" (Some "~") None None);
  write_file lines_f "a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "31";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 32 "e32" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 33 "e33" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "a b/x.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 34 "e34" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "a b/*.ts" None None None);
  write_file lines_f "a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "/ext|/sv";
  exec_case 35 "e35" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "only.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 36 "e36" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None (Some (1)));
  write_file lines_f "src/a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 37 "e37" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj/" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "src/a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 38 "e38" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" (Some ".") None None);
  write_file lines_f "a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 39 "e39" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" (Some "src/../src") None None);
  write_file lines_f "a.ts\x0asub/b.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 40 "e40" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:(Some "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj") ~deny:(-1) ~input:(input_s "**/*.ts" (Some "src") None None);
  write_file lines_f "";
  write_file stderr_f "error parsing glob 'x'\x0arg: other\x0a";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "2";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 41 "e41" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None None);
  write_file lines_f "x.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  exec_case 42 "e42" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" None None (Some (100)));
  write_file lines_f "src/a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  Unix.putenv "HOME" "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix";
  exec_case 30 "e30" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" (Some "~/proj") None None);
  write_file lines_f "";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  Unix.putenv "HOME" "";
  exec_case 43 "e43" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:None ~deny:(-1) ~input:(input_s "**/*.ts" (Some "~/proj") None None);
  write_file lines_f "a.ts\x0a";
  write_file stderr_f "";
  (try Sys.remove args_f with _ -> ());
  Unix.putenv "TG_RG_LINES" lines_f;
  Unix.putenv "TG_RG_STDERR" stderr_f;
  Unix.putenv "TG_RG_CODE" "0";
  Unix.putenv "TG_RG_SLEEP" "";
  Unix.putenv "TG_WHICH" fake;
  Unix.putenv "TG_EXT" "";
  Unix.putenv "HOME" "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix";
  exec_case 44 "e44" ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" ~loc:(Some "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix") ~deny:(-1) ~input:(input_s "**/*.ts" (Some "~/proj/src") None None);
  for i = 0 to 44 do print_endline exec_out.(i) done;
  ()

let model_cases () =
  line "model" "m00" (esc (Tool_glob.to_model_content ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" [] false));
  line "model" "m01" (esc (Tool_glob.to_model_content ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" [{ Tool_glob.path = "src/a.ts"; entry_type = "file" }] false));
  line "model" "m02" (esc (Tool_glob.to_model_content ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" [{ Tool_glob.path = "a.ts"; entry_type = "file" }; { Tool_glob.path = "b.ts"; entry_type = "file" }] true));
  line "model" "m03" (esc (Tool_glob.to_model_content ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" [{ Tool_glob.path = "../x.ts"; entry_type = "file" }] false));
  line "model" "m04" (esc (Tool_glob.to_model_content ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" [{ Tool_glob.path = "/abs/y.ts"; entry_type = "file" }] false));
  Unix.putenv "HOME" "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix";
  line "model" "m05" (esc (Tool_glob.to_model_content ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" [{ Tool_glob.path = "~/z.ts"; entry_type = "file" }] false));
  line "model" "m06" (esc (Tool_glob.to_model_content ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj" [] true));
  line "model" "m07" (esc (Tool_glob.to_model_content ~cwd:"/home/hatch/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob/fix/proj/src" [{ Tool_glob.path = "../a.ts"; entry_type = "file" }; { Tool_glob.path = "b.ts"; entry_type = "file" }; { Tool_glob.path = "./c.ts"; entry_type = "file" }] true));

  ()

let () =
  pure_cases ();
  findrg_cases ();
  perm_cases ();
  exec_cases ();
  home_cases ();
  model_cases ()

