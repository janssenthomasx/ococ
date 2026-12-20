(* Oracle for the sqrequest differential. Runs the real
   lib/sqrequest.ml (with lib/json.ml, lib/debug_log.ml,
   lib/global_paths.ml) on a fixture tree under $SQWORK
   (normalized to /w by the runner; the toolchain bin dir
   to /tc/bin). The SLA harness injects the same fixture
   as SqState facts. Debug log lines are read back from
   the real Debug_log file (clock prefix stripped, lines
   after the last startup transport_env line). *)

external unsetenv : string -> unit = "sq_unsetenv"

let work = Sys.getenv "SQWORK"
let fix = work ^ "/fix"
let cwddir = work ^ "/cwd"

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let line s = Printf.printf "%s\n%!" s

let join_esc items = String.concat "," (List.map esc items)

let opt_esc = function Some s -> esc s | None -> "-"

let bool_s b = if b then "true" else "false"

let mkdir_p path =
  let rec go p =
    if p = "/" || p = "." || p = "" then ()
    else if Sys.file_exists p then ()
    else (
      go (Filename.dirname p);
      Unix.mkdir p 0o755)
  in
  go path

let write_file path perm =
  let oc = open_out path in
  output_string oc "x";
  close_out oc;
  Unix.chmod path perm

let remove_if_exists path =
  try Sys.remove path with Sys_error _ -> ()

let rec rm_rf path =
  match Unix.lstat path with
  | exception Unix.Unix_error _ -> ()
  | st ->
      if st.Unix.st_kind = Unix.S_DIR then begin
        Array.iter (fun n -> rm_rf (path ^ "/" ^ n)) (Sys.readdir path);
        Unix.rmdir path
      end
      else Sys.remove path

let reset_refs () =
  Sqrequest.last_searched := [];
  Sqrequest.last_path_dirs := [];
  Sqrequest.last_nonexecutable := [];
  Sqrequest.find_cache := None;
  Sqrequest.last_engine := None

let debug_off () =
  Debug_log.reset_for_test ();
  unsetenv "OPENCODE_DEBUG_LOG";
  Debug_log.init ()

let debug_on () =
  Debug_log.reset_for_test ();
  Unix.putenv "OPENCODE_DEBUG_LOG" "1";
  Debug_log.init ()

let reset () =
  List.iter
    (fun n -> remove_if_exists (work ^ "/" ^ n))
    [
      "sqrequest";
      "sqrequest-linux-x64";
      "sqrequest-linux-arm64";
      "sqrequest-aaa";
      "sqrequest-bbb";
      "sqrequest-zzz";
      "sqrequest.exe";
      "sqrequest-";
    ];
  rm_rf (work ^ "/sqrequest");
  rm_rf fix;
  mkdir_p fix;
  rm_rf cwddir;
  mkdir_p cwddir;
  Unix.chdir cwddir;
  reset_refs ();
  unsetenv "OPENCODE_TRANSPORT";
  unsetenv "OPENCODE_SQREQUEST";
  unsetenv "PATH";
  debug_off ()

let print_state () =
  line
    (Printf.sprintf "searched|%d|%s"
       (List.length !Sqrequest.last_searched)
       (join_esc !Sqrequest.last_searched));
  line
    (Printf.sprintf "pathdirs|%d|%s"
       (List.length !Sqrequest.last_path_dirs)
       (join_esc !Sqrequest.last_path_dirs));
  line
    (Printf.sprintf "nonexec|%d|%s"
       (List.length !Sqrequest.last_nonexecutable)
       (join_esc !Sqrequest.last_nonexecutable));
  match !Sqrequest.find_cache with
  | None -> line "cache|0|-|-"
  | Some (k, p) ->
      line
        (Printf.sprintf "cache|1|%s|%s" (esc k)
           (match p with Some s -> esc s | None -> "-"))

let print_find () =
  let r = Sqrequest.find () in
  line ("find|" ^ opt_esc r)

let engine_repr = function
  | Sqrequest.Sqrequest p -> "sqrequest:" ^ esc p
  | Sqrequest.Curl -> "curl"

let print_resolve curl_path =
  let e = Sqrequest.resolve ~curl_path in
  line (Printf.sprintf "resolve|%s|%s" (esc curl_path) (engine_repr e))

let print_lasteng () =
  line
    ("lasteng|"
    ^ match !Sqrequest.last_engine with
      | None -> "none"
      | Some e -> engine_repr e)

let print_msg () = line ("msg|" ^ esc (Sqrequest.missing_message ()))

let print_sdirs () =
  let dirs = Sqrequest.search_dirs () in
  line (Printf.sprintf "sdirs|%d|%s" (List.length dirs) (join_esc dirs))

let print_perm tag path =
  let p =
    try Printf.sprintf "%o" (Unix.stat path).Unix.st_perm
    with Unix.Unix_error _ -> "-"
  in
  line (Printf.sprintf "perm|%s|%s" tag p)

let read_log_lines () =
  match Debug_log.path () with
  | None -> []
  | Some file -> (
      match open_in file with
      | exception Sys_error _ -> []
      | ic ->
          let rec go acc =
            match input_line ic with
            | exception End_of_file -> List.rev acc
            | l -> go (l :: acc)
          in
          let lines = go [] in
          close_in ic;
          let rec after_last_startup = function
            | [] -> []
            | l :: rest ->
                let body =
                  if String.length l > 13 then
                    String.sub l 13 (String.length l - 13)
                  else l
                in
                if
                  String.length body >= 14
                  && String.sub body 0 14 = "transport_env="
                then after_last_startup rest
                else body :: after_last_startup rest
          in
          (* keep only lines after the LAST startup line *)
          let rec last_segment acc = function
            | [] -> List.rev acc
            | l :: rest ->
                let body =
                  if String.length l > 13 then
                    String.sub l 13 (String.length l - 13)
                  else l
                in
                if
                  String.length body >= 14
                  && String.sub body 0 14 = "transport_env="
                then last_segment [] rest
                else last_segment (body :: acc) rest
          in
          ignore after_last_startup;
          last_segment [] lines)

let print_log () =
  let lines = read_log_lines () in
  line (Printf.sprintf "log|%d" (List.length lines));
  List.iter (fun l -> line ("logline|" ^ esc l)) lines

(* ---- pure cases ---- *)

let mode_name = function
  | Sqrequest.Auto -> "auto"
  | Sqrequest.Sqrequest_only -> "sqrequest"
  | Sqrequest.Curl_only -> "curl"

let mode_case v =
  line
    (Printf.sprintf "mode|%s|%s"
       (match v with Some s -> esc s | None -> "-")
       (mode_name (Sqrequest.mode_of_string v)))

let modes () =
  mode_case None;
  mode_case (Some "");
  mode_case (Some "sqrequest");
  mode_case (Some "SQREQUEST");
  mode_case (Some " curl ");
  mode_case (Some "\tcurl\n");
  mode_case (Some "bun");
  mode_case (Some "auto");
  mode_case (Some "sqrequestx");
  mode_case (Some "curlx");
  mode_case (Some "\x0ccurl\x0c");
  mode_case (Some "SqReQuEsT");
  mode_case (Some "\x0bcurl\x0b");
  mode_case (Some "sqrequest ");
  mode_case (Some " curl");
  mode_case (Some "CURL");
  mode_case (Some "curl\r\n")

let pdirs_case v =
  let dirs = Sqrequest.path_dirs_of v in
  line
    (Printf.sprintf "pdirs|%s|%d|%s"
       (match v with Some s -> esc s | None -> "-")
       (List.length dirs) (join_esc dirs))

let pdirs () =
  pdirs_case None;
  pdirs_case (Some "");
  pdirs_case (Some ":");
  pdirs_case (Some "a::b:");
  pdirs_case (Some "::");
  pdirs_case (Some "/a:/b");
  pdirs_case (Some "a");
  pdirs_case (Some ":/a:");
  pdirs_case (Some "a:b:c");
  line ("candnames|" ^ join_esc Sqrequest.candidate_names)

let norm_case v =
  line (Printf.sprintf "norm|%s|%s" (esc v) (esc (Sqrequest.normalize_absolute v)))

let norms () =
  List.iter norm_case
    [
      "";
      "/";
      "/a/b";
      "/a//b///c";
      "/a/./b";
      "/a/../b";
      "/../..";
      "/a/../../b";
      "a/b";
      "/a/b/";
      "/.";
      "/..";
      "/a/.../b";
      "//";
      "/a/b/c/../../..";
      "/a/b/c/../..";
      "a/./b/../c";
      "/x/../../..";
      "/a//..//b";
      "/a/b/c/d/e";
    ]

let stripd_case v =
  line
    (Printf.sprintf "stripd|%s|%s" (esc v)
       (esc (Sqrequest.strip_deleted_suffix v)))

let stripds () =
  List.iter stripd_case
    [
      "/a/b (deleted)";
      "/a/b";
      " (deleted)";
      "x (deleted)";
      "/a (deleted) (deleted)";
      "/a/b (deleted)x";
      "";
      "/ (deleted)";
      "a (deleted)";
    ]

let prefix_case p v =
  line
    (Printf.sprintf "prefix|%s|%s|%s" (esc p) (esc v)
       (bool_s (Sqrequest.has_prefix p v)))

let prefixes () =
  prefix_case "sqrequest-" "sqrequest-linux-x64";
  prefix_case "sqrequest-" "sqrequest";
  prefix_case "" "abc";
  prefix_case "abc" "ab";
  prefix_case "abc" "abc";
  prefix_case "abc" "abcd";
  prefix_case "a" ""

let concat_case d n =
  line
    (Printf.sprintf "concat|%s|%s|%s" (esc d) (esc n)
       (esc (Filename.concat d n)))

let dirname_case v =
  line (Printf.sprintf "dirname|%s|%s" (esc v) (esc (Filename.dirname v)))

let path_helpers () =
  concat_case "" "b";
  concat_case "." "b";
  concat_case "a/" "b";
  concat_case "/" "b";
  concat_case "a" "/b";
  concat_case "a" "";
  concat_case "a//" "b";
  concat_case "" "";
  concat_case "/w" "sqrequest";
  concat_case "." "sqrequest";
  List.iter dirname_case
    [
      "a"; "/a"; "a/b"; "a/b/"; "/"; ""; "a//b"; "//a"; "a/"; "///";
      "a//"; "/w/oracle"; "occ"; "./occ"; "../occ"; "a/b/c";
    ];
  List.iter
    (fun v ->
      line
        (Printf.sprintf "isrel|%s|%s" (esc v)
           (bool_s (Filename.is_relative v))))
    [ ""; "/"; "a"; "/a"; "./a"; "../a" ]

let exedir_setup () =
  mkdir_p (fix ^ "/p1");
  mkdir_p (fix ^ "/p2");
  write_file (fix ^ "/p1/occ") 0o644;
  write_file (fix ^ "/p2/occ") 0o644;
  write_file (cwddir ^ "/occ") 0o644;
  mkdir_p (cwddir ^ "/relbin");
  write_file (cwddir ^ "/relbin/occ") 0o644

let exedir_case tag path name =
  let r = Sqrequest.exe_dir_of ~cwd:cwddir ~path name in
  line (Printf.sprintf "exedir|%s|%s" tag (opt_esc r))

let exedirs () =
  exedir_case "e1" (Some (fix ^ "/p1")) "";
  exedir_case "e2" (Some (fix ^ "/p1")) "/a/b/occ";
  exedir_case "e3" (Some (fix ^ "/p1")) "/";
  exedir_case "e4" (Some (fix ^ "/p2:" ^ fix ^ "/p1")) "occ";
  exedir_case "e5" (Some (fix ^ "/nope:" ^ fix ^ "/p1")) "occ";
  exedir_case "e6" None "occ";
  exedir_case "e7" (Some "") "occ";
  exedir_case "e8" (Some "relbin") "occ";
  exedir_case "e9" (Some (fix ^ "/p1")) "sub/occ";
  exedir_case "e10" (Some (fix ^ "/p1")) "../occ";
  exedir_case "e11" (Some (fix ^ "/p1")) "a//b/occ";
  exedir_case "e12" (Some (fix ^ "/p1")) "/occ";
  exedir_case "e13" (Some (fix ^ "/p1")) "occ/";
  exedir_case "e14" (Some (fix ^ "/p1")) "./occ";
  exedir_case "e15" (Some (fix ^ "/p1/")) "occ";
  exedir_case "e16" (Some (fix ^ "/nope")) "occ";
  exedir_case "e17" (Some (":" ^ fix ^ "/p1")) "occ";
  exedir_case "e18" (Some (fix ^ "/p1")) "/a/../b/occ"

let exedirs_case tag proc_exe exe argv0 path =
  let dirs =
    Sqrequest.exe_dirs_of ~proc_exe ~executable_name:exe ~argv0 ~cwd:cwddir
      ~path
  in
  line
    (Printf.sprintf "exedirs|%s|%d|%s" tag (List.length dirs) (join_esc dirs))

let exedirs_all () =
  exedirs_case "x1" (Some "/w/real/occ (deleted)") "/w/link/occ" "/w/link/occ" None;
  exedirs_case "x2" None "occ" "occ" (Some (fix ^ "/p1"));
  exedirs_case "x3" (Some "/w/real/occ") "" "" None;
  exedirs_case "x4" (Some "occ") "occ" "nope" (Some (fix ^ "/p2:" ^ fix ^ "/p1"));
  exedirs_case "x5"
    (Some "/w/real/occ (deleted) (deleted)") "/w/real/occ" "/w/real/occ" None;
  exedirs_case "x6" None "" "" None

let cands_case tag dirs =
  let cands = Sqrequest.candidates_of dirs in
  line
    (Printf.sprintf "cands|%s|%d|%s" tag (List.length cands) (join_esc cands))

let cands () =
  cands_case "c1" [];
  cands_case "c2" [ "/a" ];
  cands_case "c3" [ "/a"; "/b/" ];
  cands_case "c4" [ "." ]

let missmsg_case tag searched path_dirs nonexec =
  line
    (Printf.sprintf "missmsg|%s|%s" tag
       (esc
          (Sqrequest.missing_message_of ~searched ~path_dirs
             ~nonexecutable:nonexec)))

let missmsgs () =
  missmsg_case "m1" [] [] [];
  missmsg_case "m2" [ "/a/sqrequest"; "/b/sqrequest" ] [] [];
  missmsg_case "m3" [] [ "/p1"; "." ] [];
  missmsg_case "m4" [] [] [ "/x/sqrequest" ];
  missmsg_case "m5" [ "/a/sqrequest" ] [ "/p1"; "/p2" ] [ "/n1"; "/n2" ];
  line ("engname|sq|" ^ Sqrequest.engine_name (Sqrequest.Sqrequest "/x/y"));
  line ("engname|curl|" ^ Sqrequest.engine_name Sqrequest.Curl)

(* ---- codec cases ---- *)

let jesc_case v =
  line
    (Printf.sprintf "jesc|%s|%s" (esc v) (esc (Sqrequest.json_escape v)))

let jescs () =
  jesc_case "";
  jesc_case "abc";
  jesc_case "a\"b";
  jesc_case "a\\b";
  jesc_case "a\nb\rc\td";
  jesc_case "\x00\x01\x1f\x7f";
  jesc_case "caf\xc3";
  jesc_case "a/b";
  jesc_case "\x08\x0b\x0c"

let hjson_case tag headers =
  line
    (Printf.sprintf "hjson|%s|%s" tag (esc (Sqrequest.headers_json headers)))

let hjsons () =
  hjson_case "h1" [];
  hjson_case "h2" [ ("a", "") ];
  hjson_case "h3" [ ("a", "b"); ("c", ""); ("d", "e") ];
  hjson_case "h4" [ ("x\"y", "v\\1") ];
  hjson_case "h5" [ ("", "v") ]

let rframe_case tag id url method_ headers body =
  line
    (Printf.sprintf "rframe|%s|%s" tag
       (esc (Sqrequest.request_frame ~id ~url ~method_ ~headers ~body)))

let rframes () =
  rframe_case "r1" 1 "https://example.com/x?q=1" "GET"
    [ ("accept", "text/html"); ("x-empty", "") ] "";
  rframe_case "r2" 0 "https://a.b/\"q\"" "POST" [] "hello\nworld";
  rframe_case "r3" (-3) "" "" [ ("a", "b"); ("a", "c") ] "\x00\xffA";
  rframe_case "r4" 4611686018427387903 "https://e/\xc3\xa9/" "PUT"
    [ ("x\ty", "v\n1") ] "x";
  rframe_case "r5" 42 "u" "DELETE" [ ("only-empty", "") ] "";
  List.iter
    (fun id ->
      line
        (Printf.sprintf "cframe|%d|%s" id (esc (Sqrequest.cancel_frame ~id))))
    [ 0; 7; -1 ]

let frame_repr = function
  | None -> "none"
  | Some (Sqrequest.Head { id; status; headers }) ->
      Printf.sprintf "head|%d|%d|%d|%s" id status (List.length headers)
        (String.concat ","
           (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) headers))
  | Some (Sqrequest.Chunk { id; len }) -> Printf.sprintf "chunk|%d|%d" id len
  | Some (Sqrequest.End { id }) -> Printf.sprintf "end|%d" id
  | Some (Sqrequest.Error_frame { id; message; code }) ->
      Printf.sprintf "error|%d|%s|%s" id (esc message)
        (match code with Some c -> esc c | None -> "-")

let frame_case tag input =
  line
    (Printf.sprintf "frame|%s|%s" tag
       (frame_repr (Sqrequest.parse_response_frame input)))

let frames () =
  frame_case "f1"
    "{\"id\":3,\"type\":\"head\",\"status\":200,\"headers\":[[\"content-type\",\"text/plain\"],[\"x-a\",\"1\"],[\"x-a\",\"2\"]]}";
  frame_case "f2"
    "{\"id\":4,\"type\":\"head\",\"status\":404,\"headers\":{\"a\":\"b\",\"c\":\"d\",\"n\":5}}";
  frame_case "f3" "{\"id\":5,\"type\":\"head\",\"status\":301}";
  frame_case "f4" "{\"id\":6,\"type\":\"head\",\"status\":200,\"headers\":\"nope\"}";
  frame_case "f5"
    "{\"id\":7,\"type\":\"head\",\"status\":200,\"headers\":[[\"k\"],[\"k\",\"v\",\"x\"],[1,2],\"str\",[\"ok\",\"v\"],[[\"nested\"],\"v\"]]}";
  frame_case "f6" "{\"id\":3,\"type\":\"chunk\",\"len\":128}";
  frame_case "f7" "{\"id\":3,\"type\":\"chunk\"}";
  frame_case "f8" "{\"id\":9,\"type\":\"end\"}";
  frame_case "f9" "{\"id\":2,\"type\":\"error\",\"message\":\"boom\",\"code\":\"E_CONN\"}";
  frame_case "f10" "{\"id\":2,\"type\":\"error\",\"message\":\"boom\"}";
  frame_case "f11" "{\"id\":2,\"type\":\"error\",\"message\":\"m\",\"code\":42}";
  frame_case "f12" "{\"id\":2,\"type\":\"error\"}";
  frame_case "f13" "{\"id\":1,\"type\":\"ping\"}";
  frame_case "f14" "{\"id\":1}";
  frame_case "f15" "{\"id\":1,\"type\":5}";
  frame_case "f16" "{\"type\":\"end\"}";
  frame_case "f17" "{\"id\":1.5,\"type\":\"end\"}";
  frame_case "f18" "{\"id\":1e3,\"type\":\"end\"}";
  frame_case "f19" "{\"id\":-7,\"type\":\"chunk\",\"len\":-2}";
  frame_case "f20" "{\"id\":99999999999999999999999,\"type\":\"end\"}";
  frame_case "f21" "{\"id\":4611686018427387903,\"type\":\"end\"}";
  frame_case "f22" "{\"id\":4611686018427387904,\"type\":\"end\"}";
  frame_case "f23" "{\"id\":-4611686018427387904,\"type\":\"end\"}";
  frame_case "f24" "{\"id\":1,\"type\":\"head\",\"status\":\"200\"}";
  frame_case "f25" "[1,2]";
  frame_case "f26" "\"head\"";
  frame_case "f27" "{bad";
  frame_case "f28" "{\"id\":1,\"type\":\"end\"} extra";
  frame_case "f29" "{\"id\":1,\"type\":\"end\"} // hi";
  frame_case "f30" "{\"id\":1,\"type\":\"end\",}";
  frame_case "f31" "{\"id\":1,\"id\":2,\"type\":\"end\"}";
  frame_case "f32" "{\"id\":1,\"type\":\"end\",\"type\":\"chunk\",\"len\":5}";
  frame_case "f33" "";
  frame_case "f34" "  {\"id\":8,\"type\":\"end\"}  ";
  frame_case "f35" "{\"id\":1,\"type\":\"head\",\"status\":200.0,\"headers\":[]}";
  frame_case "f36" "{\"id\":1,\"type\":\"chunk\",\"len\":\"12\"}";
  frame_case "f37"
    "{\"id\":1,\"type\":\"error\",\"message\":\"a\\nb\\t\\\"q\\\" \\\\ \\u00e9\"}";
  frame_case "f38"
    "{\"id\":1,\"type\":\"head\",\"status\":200,\"headers\":{\"a\":\"1\",\"a\":\"2\"}}";
  frame_case "f39" "{\"id\":-0,\"type\":\"end\"}";
  frame_case "f40" "{\"id\":1,\"type\":\"HEAD\"}";
  frame_case "f41"
    "{\"id\":1,\"type\":\"head\",\"status\":200,\"headers\":[[\"a\",\"\"],[\"\",\"v\"]]}";
  frame_case "f42" "{\"id\":1,\"type\":\"error\",\"message\":\"\",\"code\":\"\"}"

let intopt_case v =
  line
    (Printf.sprintf "intopt|%s|%s" (esc v)
       (match int_of_string_opt v with
        | Some i -> string_of_int i
        | None -> "none"))

let intopts () =
  List.iter intopt_case
    [
      "0"; "+5"; "-5"; " 5"; "5 "; "0x1f"; "0X1F"; "0o17"; "0b101";
      "1_000"; "1_"; "_1"; "0x_1f"; "0x1_f"; "4611686018427387903";
      "4611686018427387904"; "-4611686018427387904"; "-4611686018427387905";
      "0x3fffffffffffffff"; "0x4000000000000000"; "0x7fffffffffffffff";
      "-0x7fffffffffffffff"; "0x8000000000000000"; "0xffffffffffffffff";
      "00"; "0x"; "+0x10"; "-0b1"; "1e3"; "5.0"; ""; "+"; "0o8"; "0b2";
      "1__2"; "-0"; "9223372036854775807"; "-0x4000000000000001";
      "0o777777777777777777777"; "00000000000000000000000001";
    ]

(* ---- FS unit cases ---- *)

let unit_setup () =
  mkdir_p (fix ^ "/unit");
  write_file (fix ^ "/unit/u_exec") 0o755;
  write_file (fix ^ "/unit/u_noexec") 0o644;
  mkdir_p (fix ^ "/unit/u_dir");
  Unix.chmod (fix ^ "/unit/u_dir") 0o755;
  Unix.symlink "u_exec" (fix ^ "/unit/u_link_exec");
  Unix.symlink "u_noexec" (fix ^ "/unit/u_link_noexec");
  Unix.symlink "/nonexistent-xyz" (fix ^ "/unit/u_dangling");
  Unix.mkfifo (fix ^ "/unit/u_fifo") 0o644;
  Unix.chmod (fix ^ "/unit/u_fifo") 0o644;
  write_file (fix ^ "/unit/u_tme1") 0o640;
  write_file (fix ^ "/unit/u_tme2") 0o600;
  Unix.symlink "u_tme2" (fix ^ "/unit/u_link_tme");
  write_file (fix ^ "/unit/u_tme3") 0o700;
  write_file (fix ^ "/unit/u_tme4") 0o444

let fs_case tag path =
  line
    (Printf.sprintf "fs|%s|%s|%s|%s" tag
       (bool_s (Sqrequest.is_regular_file path))
       (bool_s (Sqrequest.executable path))
       (bool_s (Sys.file_exists path)))

let fs_units () =
  fs_case "exec" (fix ^ "/unit/u_exec");
  fs_case "noexec" (fix ^ "/unit/u_noexec");
  fs_case "dir" (fix ^ "/unit/u_dir");
  fs_case "link_exec" (fix ^ "/unit/u_link_exec");
  fs_case "link_noexec" (fix ^ "/unit/u_link_noexec");
  fs_case "dangling" (fix ^ "/unit/u_dangling");
  fs_case "fifo" (fix ^ "/unit/u_fifo");
  fs_case "missing" (fix ^ "/unit/nope");
  fs_case "proc" "/proc/self/cmdline"

let tme_case tag path =
  let r = Sqrequest.try_make_executable path in
  let p =
    try Printf.sprintf "%o" (Unix.stat path).Unix.st_perm
    with Unix.Unix_error _ -> "-"
  in
  line (Printf.sprintf "tme|%s|%s|%s" tag (bool_s r) p)

let tme_units () =
  tme_case "t1" (fix ^ "/unit/u_exec");
  tme_case "t2" (fix ^ "/unit/u_tme1");
  tme_case "t3" (fix ^ "/unit/nope");
  tme_case "t4" (fix ^ "/unit/u_dir");
  tme_case "t5" "/proc/self/cmdline";
  tme_case "t6" (fix ^ "/unit/u_link_tme");
  tme_case "t7" (fix ^ "/unit/u_tme3");
  tme_case "t8" (fix ^ "/unit/u_tme4");
  tme_case "t9" (fix ^ "/unit/u_fifo");
  tme_case "t10" (fix ^ "/unit/u_dangling")

let dir_setup () =
  let d name = mkdir_p (fix ^ "/unit/" ^ name) in
  let f name perm = write_file (fix ^ "/unit/" ^ name) perm in
  d "d_empty";
  d "d_hit";
  f "d_hit/sqrequest" 0o755;
  d "d_order";
  f "d_order/sqrequest-linux-x64" 0o644;
  f "d_order/sqrequest-zzz" 0o755;
  d "d_sweep";
  f "d_sweep/sqrequest-aaa" 0o644;
  f "d_sweep/sqrequest-bbb" 0o755;
  f "d_sweep/sqrequest-ccc" 0o755;
  d "d_exe";
  f "d_exe/sqrequest.exe" 0o755;
  d "d_namedir";
  mkdir_p (fix ^ "/unit/d_namedir/sqrequest");
  f "d_namedir/sqrequest-linux-arm64" 0o755;
  d "d_dash";
  f "d_dash/sqrequest-" 0o755;
  d "d_nexonly";
  f "d_nexonly/sqrequest" 0o644;
  d "d_nexsweep";
  f "d_nexsweep/sqrequest-zzz" 0o644;
  f "d_nexsweep/sqrequest-aaa" 0o600;
  f "d_file" 0o755;
  d "d_armfirst";
  f "d_armfirst/sqrequest-linux-arm64" 0o755;
  f "d_armfirst/sqrequest-linux-x64" 0o755;
  d "p1";
  f "p1/sqrequest-aaa" 0o755;
  d "p2";
  f "p2/sqrequest" 0o755;
  write_file (cwddir ^ "/sqrequest") 0o755

let finddir_case tag dir =
  line
    (Printf.sprintf "finddir|%s|%s" tag (opt_esc (Sqrequest.find_in_dir dir)));
  line
    (Printf.sprintf "findnex|%s|%s" tag
       (opt_esc (Sqrequest.find_nonexec_in_dir dir)))

let findpath_case tag path =
  (match path with
   | Some p -> Unix.putenv "PATH" p
   | None -> unsetenv "PATH");
  line
    (Printf.sprintf "findpath|%s|%s" tag
       (opt_esc (Sqrequest.find_in_path ())))

let dir_units () =
  finddir_case "empty" (fix ^ "/unit/d_empty");
  finddir_case "hit" (fix ^ "/unit/d_hit");
  finddir_case "order" (fix ^ "/unit/d_order");
  finddir_case "sweep" (fix ^ "/unit/d_sweep");
  finddir_case "exe" (fix ^ "/unit/d_exe");
  finddir_case "namedir" (fix ^ "/unit/d_namedir");
  finddir_case "dash" (fix ^ "/unit/d_dash");
  finddir_case "nexonly" (fix ^ "/unit/d_nexonly");
  finddir_case "nexsweep" (fix ^ "/unit/d_nexsweep");
  finddir_case "missing" (fix ^ "/unit/d_missing");
  finddir_case "file" (fix ^ "/unit/d_file");
  finddir_case "armfirst" (fix ^ "/unit/d_armfirst");
  finddir_case "trailslash" (fix ^ "/unit/d_hit/");
  findpath_case "fp1" (Some (fix ^ "/unit/p2:" ^ fix ^ "/unit/p1"));
  findpath_case "fp2" (Some (fix ^ "/unit/p1:" ^ fix ^ "/unit/p2"));
  findpath_case "fp3" None;
  findpath_case "fp4" (Some "");
  findpath_case "fp5" (Some (fix ^ "/unit/p2/"));
  findpath_case "fp6" (Some (fix ^ "/unit/d_missing:" ^ fix ^ "/unit/p2"));
  mkdir_p (cwddir ^ "/relbin");
  write_file (cwddir ^ "/relbin/sqrequest") 0o755;
  findpath_case "fp7" (Some "relbin");
  findpath_case "fp8" (Some (fix ^ "/unit/d_file:" ^ fix ^ "/unit/p2"))

(* ---- stateful scenarios ---- *)

let scen_c1 () =
  reset ();
  Unix.putenv "PATH" (fix ^ "/p1:" ^ fix ^ "/p2");
  print_sdirs ();
  print_msg ();
  print_find ();
  print_state ();
  print_msg ();
  print_resolve "curl";
  print_lasteng ();
  Unix.putenv "OPENCODE_TRANSPORT" "curl";
  print_resolve "curl";
  print_state ();
  Unix.putenv "OPENCODE_TRANSPORT" "sqrequest";
  print_resolve "curl";
  print_state ();
  Unix.putenv "OPENCODE_TRANSPORT" "bun";
  print_resolve "curl";
  Unix.putenv "OPENCODE_TRANSPORT" "sqrequest";
  print_resolve "/usr/bin/curl";
  print_log ()

let scen_c2 () =
  reset ();
  write_file (work ^ "/sqrequest") 0o755;
  Unix.putenv "PATH" (fix ^ "/p1");
  print_find ();
  print_state ();
  print_resolve "curl";
  print_lasteng ()

let scen_c3 () =
  reset ();
  write_file (work ^ "/sqrequest-linux-x64") 0o644;
  Unix.putenv "PATH" (fix ^ "/p1");
  debug_on ();
  print_find ();
  print_perm "c3" (work ^ "/sqrequest-linux-x64");
  print_state ();
  print_msg ();
  print_log ()

let scen_c4 () =
  reset ();
  mkdir_p (fix ^ "/p1");
  write_file (fix ^ "/p1/sqrequest-aaa") 0o755;
  mkdir_p (fix ^ "/p2");
  write_file (fix ^ "/p2/sqrequest") 0o755;
  Unix.putenv "PATH" (fix ^ "/p1:" ^ fix ^ "/p2");
  print_find ();
  print_state ();
  print_resolve "curl";
  print_lasteng ()

let scen_c5 () =
  reset ();
  write_file (cwddir ^ "/sqrequest") 0o755;
  mkdir_p (fix ^ "/p1");
  Unix.putenv "PATH" (":" ^ fix ^ "/p1");
  print_find ();
  print_state ()

let scen_c6 () =
  reset ();
  write_file (work ^ "/sqrequest") 0o755;
  mkdir_p (fix ^ "/env");
  write_file (fix ^ "/env/sq") 0o755;
  Unix.putenv "OPENCODE_SQREQUEST" (fix ^ "/env/sq");
  Unix.putenv "PATH" (fix ^ "/p1");
  debug_on ();
  print_find ();
  print_state ();
  print_log ()

let scen_c7 () =
  reset ();
  mkdir_p (fix ^ "/env");
  write_file (fix ^ "/env/sq") 0o600;
  Unix.putenv "OPENCODE_SQREQUEST" (fix ^ "/env/sq");
  Unix.putenv "PATH" (fix ^ "/p1");
  print_find ();
  print_perm "c7" (fix ^ "/env/sq");
  print_state ()

let scen_c8 () =
  reset ();
  write_file (work ^ "/sqrequest") 0o755;
  Unix.putenv "OPENCODE_SQREQUEST" (fix ^ "/nope/sq");
  Unix.putenv "PATH" (fix ^ "/p1");
  print_find ();
  print_state ()

let scen_c9 () =
  reset ();
  mkdir_p (fix ^ "/envdir");
  Unix.putenv "OPENCODE_SQREQUEST" (fix ^ "/envdir");
  Unix.putenv "PATH" (fix ^ "/p1");
  print_find ();
  print_state ();
  print_msg ()

let scen_c10 () =
  reset ();
  Unix.putenv "OPENCODE_SQREQUEST" "/proc/self/cmdline";
  Unix.putenv "PATH" (fix ^ "/p1");
  debug_on ();
  print_find ();
  print_state ();
  print_msg ();
  print_log ()

let scen_c11 () =
  reset ();
  mkdir_p (fix ^ "/p1");
  write_file (fix ^ "/p1/sqrequest") 0o644;
  Unix.putenv "PATH" (fix ^ "/p1");
  print_find ();
  print_perm "c11" (fix ^ "/p1/sqrequest");
  print_state ()

let scen_c12 () =
  reset ();
  write_file (work ^ "/sqrequest-linux-x64") 0o644;
  mkdir_p (fix ^ "/p1");
  write_file (fix ^ "/p1/sqrequest") 0o755;
  Unix.putenv "PATH" (fix ^ "/p1");
  print_find ();
  print_perm "c12" (work ^ "/sqrequest-linux-x64");
  print_state ()

let scen_c13 () =
  reset ();
  write_file (work ^ "/sqrequest") 0o755;
  Unix.putenv "PATH" (fix ^ "/p1");
  print_find ();
  print_state ();
  Unix.chmod (work ^ "/sqrequest") 0o644;
  print_find ();
  print_perm "c13" (work ^ "/sqrequest");
  print_state ();
  Sys.remove (work ^ "/sqrequest");
  print_find ();
  print_state ();
  write_file (work ^ "/sqrequest") 0o755;
  print_find ();
  print_state ();
  Unix.putenv "PATH" (fix ^ "/p2");
  print_find ();
  print_state ()

let scen_c14 () =
  reset ();
  mkdir_p (fix ^ "/env");
  write_file (fix ^ "/env/sq") 0o755;
  write_file (fix ^ "/env/sq2") 0o755;
  Unix.putenv "OPENCODE_SQREQUEST" (fix ^ "/env/sq");
  Unix.putenv "PATH" (fix ^ "/p1");
  print_find ();
  print_state ();
  Unix.putenv "OPENCODE_SQREQUEST" (fix ^ "/env/sq2");
  print_find ();
  print_state ();
  unsetenv "OPENCODE_SQREQUEST";
  print_find ();
  print_state ()

let scen_c15 () =
  reset ();
  write_file (work ^ "/sqrequest") 0o755;
  Unix.putenv "PATH" (fix ^ "/p1");
  debug_on ();
  Unix.putenv "OPENCODE_TRANSPORT" "sqrequest";
  print_resolve "curl";
  print_state ();
  Unix.putenv "OPENCODE_TRANSPORT" "curl";
  print_resolve "curl";
  print_state ();
  unsetenv "OPENCODE_TRANSPORT";
  print_resolve "/opt/curl";
  print_resolve "";
  print_lasteng ();
  print_log ()

let scen_c16 () =
  reset ();
  Unix.putenv "PATH" (fix ^ "/p1");
  print_msg ();
  print_find ();
  print_msg ()

let scen_c17 () =
  reset ();
  mkdir_p (fix ^ "/p1/sqrequest-zzz");
  Unix.putenv "PATH" (fix ^ "/p1");
  debug_on ();
  print_find ();
  print_state ();
  print_log ()

let scen_c17b () =
  reset ();
  mkdir_p (fix ^ "/p1/sqrequest-zzz");
  Unix.putenv "OPENCODE_SQREQUEST" "/proc/self/cmdline";
  Unix.putenv "PATH" (fix ^ "/p1");
  debug_on ();
  print_find ();
  print_state ();
  print_msg ();
  print_log ()

let scen_c18 () =
  reset ();
  mkdir_p (work ^ "/sqrequest");
  write_file (work ^ "/sqrequest-linux-arm64") 0o755;
  Unix.putenv "PATH" (fix ^ "/p1");
  print_find ();
  print_state ()

let scen_c19 () =
  reset ();
  Unix.putenv "PATH" (fix ^ "/p1");
  debug_on ();
  print_resolve "curl";
  Unix.putenv "OPENCODE_TRANSPORT" "curl";
  print_resolve "curl";
  print_resolve "/usr/bin/curl";
  print_log ()

let scen_c20 () =
  reset ();
  mkdir_p (fix ^ "/env");
  write_file (fix ^ "/env/sq") 0o755;
  Unix.putenv "OPENCODE_SQREQUEST" (fix ^ "/env/sq");
  Unix.putenv "PATH" (fix ^ "/p1");
  debug_on ();
  print_find ();
  Unix.chmod (fix ^ "/env/sq") 0o644;
  print_find ();
  print_perm "c20" (fix ^ "/env/sq");
  print_state ();
  print_log ()

let () =
  mkdir_p fix;
  mkdir_p cwddir;
  Unix.chdir cwddir;
  modes ();
  pdirs ();
  norms ();
  stripds ();
  prefixes ();
  path_helpers ();
  exedir_setup ();
  exedirs ();
  exedirs_all ();
  cands ();
  missmsgs ();
  jescs ();
  hjsons ();
  rframes ();
  frames ();
  intopts ();
  unit_setup ();
  fs_units ();
  tme_units ();
  dir_setup ();
  dir_units ();
  scen_c1 ();
  scen_c2 ();
  scen_c3 ();
  scen_c4 ();
  scen_c5 ();
  scen_c6 ();
  scen_c7 ();
  scen_c8 ();
  scen_c9 ();
  scen_c10 ();
  scen_c11 ();
  scen_c12 ();
  scen_c13 ();
  scen_c14 ();
  scen_c15 ();
  scen_c16 ();
  scen_c17 ();
  scen_c17b ();
  scen_c18 ();
  scen_c19 ();
  scen_c20 ()
