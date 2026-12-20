(* Differential oracle for skill_discovery: runs the real
   lib/skill_discovery.ml (+ lib/json.ml, lib/global_paths.ml
   verbatim; Instructions and Http_engine verbatim-surface
   stubs) over scripted fetch/HTTP scenarios and a real
   fixture tree under FIXDIR.

   Oracle caliber: the runner creates the fixture tree under
   $WORK/fix, exports FIXDIR=$WORK/fix and HOME=$WORK/fix/home
   (XDG_* and OPENCODE_* unset, so Global_paths.current reads
   the fixture home), and runs the oracle with cwd=$WORK/fix
   (the cwd Config_discovery.normalize resolves against). The
   SLA harness injects the identical tree as SdEntry rows with
   /fix paths; the runner normalizes $WORK/fix -> /fix in the
   oracle output. Fetch and Http_engine.request are scripted
   per URL with response sequences; every attempt is recorded.
   SLEEP lines are derived from the attempt log by fetch_ok's
   grouping rule (a group closes on a 2xx response or after 3
   attempts; sleeps sit between attempts with delays 0.2 then
   0.4), with durations computed in OCaml float arithmetic
   from the same injected Random.float constants the harness
   uses; Unix.sleepf itself has no observation channel, and
   the staging token (pid + Random.int) is unobservable in
   final state (staging is always removed), so neither is
   printed. Tree dumps print sorted relative paths with
   lstat kinds and escaped contents. *)

let fixdir = Sys.getenv "FIXDIR"
let cache = fixdir ^ "/cache"
let cache_b = fixdir ^ "/cacheB"

let line label value = Printf.printf "%s=%s\n%!" label value
let b2s b = if b then "true" else "false"

let esc s =
  let buffer = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buffer c
      else if b = 92 then Buffer.add_string buffer "\\\\"
      else Buffer.add_string buffer (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buffer

let optesc = function None -> "-" | Some s -> esc s
let lab prefix n = Printf.sprintf "%s%02d" prefix n

(* --- scripted fetch + attempt log --- *)

type attempt = { text : string; status : int option }

let attempts : attempt list ref = ref []
let fetch_script : (string * (int * string) option list ref) list ref = ref []

let headers_str headers =
  match headers with
  | [] -> "-"
  | _ ->
      String.concat ","
        (List.map (fun (n, v) -> n ^ "=" ^ v) headers)

let scripted_fetch ~url ~headers =
  let resp =
    match List.assoc_opt url !fetch_script with
    | Some queue -> (
        match !queue with
        | [] -> None
        | r :: rest ->
            queue := rest;
            r)
    | None -> None
  in
  attempts :=
    !attempts
    @ [ { text = "FETCH " ^ url ^ " h=" ^ headers_str headers;
          status = Option.map fst resp } ];
  resp

let set_fetch entries =
  fetch_script :=
    List.map (fun (url, responses) -> (url, ref responses)) entries

let set_http entries = Http_engine.set_script entries

let http_attempts () =
  let calls = !Http_engine.calls in
  Http_engine.calls := [];
  List.map
    (fun (call, outcome) ->
      let status =
        match outcome with
        | Error _ -> None
        | Ok collected ->
            if Http_engine.exit_code collected.Http_engine.status <> 0
            then None
            else
              Option.map
                (fun (s, _, _) -> s)
                (Http_engine.split_head collected.Http_engine.raw)
      in
      let text =
        "HTTP " ^ call.Http_engine.method_ ^ " " ^ call.Http_engine.url
        ^ " h=" ^ headers_str call.Http_engine.headers ^ " body="
        ^ (match call.Http_engine.body with None -> "-" | Some b -> b)
        ^ " redir=" ^ string_of_int call.Http_engine.redirects ^ " argv="
        ^ String.concat "," call.Http_engine.argv
      in
      { text; status })
    calls

(* Injected Random.float constants, shared with the harness. *)
let rand_floats =
  [ 0.0; 0.25; 0.5; 0.75; 0.125; 0.375; 0.625; 0.875; 0.0625; 0.3125;
    0.5625; 0.8125; 0.1875; 0.4375; 0.6875; 0.9375; 0.03125; 0.15625;
    0.28125; 0.40625; 0.53125; 0.65625; 0.78125; 0.90625; 0.09375;
    0.21875; 0.34375; 0.46875; 0.59375; 0.71875; 0.84375; 0.96875 ]

let rand_cursor = ref 0

let next_rand_float () =
  let v =
    if !rand_cursor < List.length rand_floats then
      List.nth rand_floats !rand_cursor
    else 0.0
  in
  incr rand_cursor;
  v

let sleep_line delay =
  let duration = delay *. (0.5 +. next_rand_float ()) in
  Printf.sprintf "SLEEP %016Lx" (Int64.bits_of_float duration)

(* Direct http_fetch probes are single attempts, not fetch_ok
   groups: print them without sleep derivation. *)
let flush_raw () =
  let all = !attempts @ http_attempts () in
  attempts := [];
  List.iter (fun attempt -> Printf.printf "EV %s\n%!" attempt.text) all

let flush_events () =
  let all = !attempts @ http_attempts () in
  attempts := [];
  let rec go group_size delay = function
    | [] -> ()
    | attempt :: rest ->
        Printf.printf "EV %s\n%!" attempt.text;
        let ok =
          match attempt.status with
          | Some s -> s >= 200 && s < 300
          | None -> false
        in
        if ok || group_size + 1 >= 3 then go 0 0.2 rest
        else begin
          Printf.printf "EV %s\n%!" (sleep_line delay);
          go (group_size + 1) (delay *. 2.0) rest
        end
  in
  go 0 0.2 all

(* --- fixture tree dump --- *)

let read_file path =
  let channel = open_in_bin path in
  let text = really_input_string channel (in_channel_length channel) in
  close_in channel;
  text

let dump_tree () =
  let rows = ref [] in
  let rec walk rel path =
    let info = Unix.lstat path in
    (match info.Unix.st_kind with
    | Unix.S_DIR ->
        rows := (rel, "T D " ^ rel) :: !rows;
        let names = Sys.readdir path |> Array.to_list |> List.sort compare in
        List.iter
          (fun name ->
            let child_rel = if rel = "." then name else rel ^ "/" ^ name in
            walk child_rel (path ^ "/" ^ name))
          names
    | Unix.S_LNK ->
        rows :=
          (rel, "T L " ^ rel ^ " -> " ^ esc (Unix.readlink path)) :: !rows
    | _ -> rows := (rel, "T F " ^ rel ^ " " ^ esc (read_file path)) :: !rows)
  in
  walk "." fixdir;
  let sorted = List.sort (fun (a, _) (b, _) -> compare a b) !rows in
  List.iter (fun (_, text) -> Printf.printf "%s\n%!" text) sorted

let roots_str roots =
  match roots with [] -> "-" | _ -> String.concat "," (List.map esc roots)

let pull label ?cache url =
  let roots =
    Skill_discovery.pull ~fetch:scripted_fetch ?cache url
  in
  line label (roots_str roots);
  flush_events ();
  dump_tree ()

let () =
  Random.init 12345;
  (* --- A. origin --- *)
  let origins =
    [ ""; "noscheme"; "http://"; "http:///"; "HTTP://EXAMPLE.COM:8080/x";
      "http://user:pass@host/"; "http://host?query"; "http://host#frag";
      "a:b"; "://x"; "http:host"; "http://[::1]:8080/"; "http://a@b@c/";
      "ftp://h"; "http://h:80@evil/"; "https://EXAMPLE.org:8443/skills/";
      "http://h"; "http://h/"; "x://"; "http://h:80/p?q#f" ]
  in
  List.iteri
    (fun i url -> line (lab "o" (i + 1)) (optesc (Skill_discovery.origin url)))
    origins;
  (* --- B. encode_uri_component --- *)
  let encodes =
    [ ""; "abcXYZ019"; "-_.~!*'()"; "a b"; "a/b"; "100%"; "a+b"; "a?b#c";
      "[]"; "\195\169"; "\000\127"; "\"<>"; "=&:;,$@\\^`{|}"; "my skill";
      "%2e%2e"; "a+b c/d" ]
  in
  List.iteri
    (fun i v -> line (lab "e" (i + 1)) (esc (Skill_discovery.encode_uri_component v)))
    encodes;
  (* --- C. sha1_hex (Digest MD5) --- *)
  let digests =
    [ ""; "abc"; "http://skills.example.com/"; "https://EXAMPLE.org:8443/skills/";
      String.make 55 'a'; String.make 56 'a'; String.make 64 'a';
      String.make 119 'b'; String.make 120 'b'; String.make 200 'c';
      "\000\001\002\255"; "The quick brown fox jumps over the lazy dog" ]
  in
  List.iteri
    (fun i v -> line (lab "m" (i + 1)) (Skill_discovery.sha1_hex v))
    digests;
  (* --- D. decode_index --- *)
  let decode_str body =
    match Skill_discovery.decode_index body with
    | None -> "none"
    | Some skills ->
        String.concat ";"
          (List.map
             (fun (s : Skill_discovery.index_skill) ->
               esc s.name ^ "|"
               ^ (match s.version with None -> "-" | Some v -> esc v)
               ^ "|" ^ String.concat "," (List.map esc s.files))
             skills)
  in
  let bodies =
    [ "{\"skills\":[]}"; "{}"; "[]"; "\"x\""; "not json";
      "{\"skills\":[{\"name\":\"a\",\"files\":[\"SKILL.md\"]}]}";
      "{\"skills\":[{\"name\":\"a\",\"version\":\"v1\",\"files\":[\"SKILL.md\",\"x.md\"]}]}";
      "{\"skills\":[{\"name\":\"a\",\"version\":3,\"files\":[]}]}";
      "{\"skills\":[{\"name\":\"a\",\"version\":null,\"files\":[]}]}";
      "{\"skills\":[{\"name\":\"a\"}]}";
      "{\"skills\":[{\"files\":[]}]}";
      "{\"skills\":[{\"name\":1,\"files\":[]}]}";
      "{\"skills\":[{\"name\":\"a\",\"files\":\"x\"}]}";
      "{\"skills\":[{\"name\":\"a\",\"files\":[1]}]}";
      "{\"skills\":[{\"name\":\"a\",\"files\":[\"f\",null]}]}";
      "{\"skills\":[{\"name\":\"a\",\"files\":[],\"extra\":true}]}";
      "{\"skills\":[{\"name\":\"a\",\"name\":\"b\",\"files\":[]}]}";
      "{\"skills\":[{\"name\":\"a\",\"files\":[]}],\"skills\":[]}";
      "{\"skills\":[{\"name\":\"a\",\"files\":[]},{\"name\":\"b\",\"version\":\"2\",\"files\":[\"b.md\"]}]}";
      "{\"skills\":[{\"name\":\"a\",\"files\":[]},{\"name\":\"b\"}]}";
      "{// comment\n\"skills\":[{\"name\":\"a\",\"files\":[\"SKILL.md\",],],}";
      "{\"skills\":[{\"name\":\"a\\u0000b\",\"files\":[\"SKILL.md\"]}]}";
      "{\"skills\":{}}"; "{\"skills\":[null]}"; "{\"skills\":[\"x\"]}";
      "{\"skills\":[{\"name\":\"\",\"files\":[]}]}";
      "{\"skills\":[{\"name\":\"a\",\"version\":\"\",\"files\":[]}]}";
      "{\"skills\":[{\"name\":\"a\",\"files\":[\"\"]}]}" ]
  in
  List.iteri (fun i b -> line (lab "d" (i + 1)) (decode_str b)) bodies;
  (* --- E. safe segment / relative path / contains_directory --- *)
  let segments =
    [ ""; "."; ".."; "a"; "a/b"; "a\\b"; "a\000b"; "%2e%2e"; "..."; ".a";
      "a."; "a b"; "a:b"; "-"; "..a"; "a.." ]
  in
  List.iteri
    (fun i v -> line (lab "s" (i + 1)) (b2s (Instructions.is_safe_segment v)))
    segments;
  let relpaths =
    [ ""; "SKILL.md"; "a/b.md"; "../x"; "/abs"; "a//b"; "a/./b"; "a/../b";
      "%2e%2e/x"; "a%2fb"; "a\\b"; "a?b"; "a#b"; "http://evil/x"; "C:/x";
      "a:b"; "a/"; "%zz"; "%2"; "a%00b"; "%41.md"; "a%20b"; "."; "..";
      "a/%2e/b"; "a/%2E%2E/b"; "C:x"; "a+b:c"; "1a:b"; "a.:b"; "x/y/../../z";
      "sub/SKILL.md"; "%2e"; "a/%2e%2e" ]
  in
  List.iteri
    (fun i v ->
      line (lab "r" (i + 1)) (b2s (Instructions.is_safe_relative_path v)))
    relpaths;
  let contains =
    [ ("/fix/a", "/fix/a"); ("/fix/a", "/fix/a/b"); ("/fix/a", "/fix/a-b");
      ("/", "/x"); ("/", "/"); ("/fix", "/fix"); ("a", "a/b");
      ("/fix/a", "/fix/a/../b"); ("/fix/a/", "/fix/a/b");
      ("/fix/a", "/fix/a//b"); ("", "x"); ("/fix/a", "/fix/a/.") ]
  in
  List.iteri
    (fun i (p, c) ->
      line (lab "c" (i + 1)) (b2s (Instructions.contains_directory p c)))
    contains;
  (* --- F. split_head / exit_code --- *)
  let head_str raw =
    match Http_engine.split_head raw with
    | None -> "none"
    | Some (status, headers, body) ->
        string_of_int status ^ "|" ^ headers_str headers ^ "|" ^ esc body
  in
  let raws =
    [ "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\nhello";
      "HTTP/1.1 404 Not Found\n\nnope";
      "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\nX: y\r\n\r\nbody";
      "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\nX-Long-Header: value\r\n\r\nBODY";
      "HTTP/1.1 200 Connection Established\r\n\r\nHTTP/1.1 200 OK\r\nX-Header: 1234567\r\n\r\nbody";
      "HTTP/1.1 200 CONNECTION ESTABLISHED\r\n\r\nHTTP/1.1 200 OK\r\nX-Header: 1234567\r\n\r\nbody";
      "no header end here"; "HTTP/1.1 20x Bad\r\n\r\nz";
      "HTTP/1.1  200 OK\r\n\r\nz"; "HTTP/1.1 +200 OK\r\n\r\nz";
      "HTTP/1.1 0xC8 OK\r\n\r\nz"; "HTTP/1.1 2_00 OK\r\n\r\nz";
      "HTTP/1.1 -5 Weird\r\n\r\nz";
      "HTTP/1.1 200 OK\r\nBadHeaderLine\r\nX-A: 1\r\nx-b:two\r\n\r\nb";
      "\r\n\r\nbody"; "HTTP/1.1 301 Moved\r\nLocation: /x\r\n\r\n";
      "HTTP/1.1 200 OK\r\n\r\n"; "HTTP/1.1 199 Early\r\n\r\nHTTP/1.1 500 Error\r\nX: e\r\n\r\nerr";
      "HTTP/1.1 99999999999999999999 Big\r\n\r\nz";
      "HTTP/1.1 200 OK\nX: y\n\nlf body";
      "HTTP/1.1 200 OK\r\nX: a:b:c\r\n\r\ncolon" ]
  in
  List.iteri (fun i r -> line (lab "h" (i + 1)) (head_str r)) raws;
  let statuses =
    [ Unix.WEXITED 0; Unix.WEXITED 3; Unix.WSIGNALED 9; Unix.WSTOPPED 19;
      Unix.WEXITED 255 ]
  in
  List.iteri
    (fun i s -> line (lab "x" (i + 1)) (string_of_int (Http_engine.exit_code s)))
    statuses
  ;
  (* --- G. fetch_ok direct --- *)
  let run_fetch_ok label url responses headers =
    set_fetch [ (url, responses) ];
    let body = Skill_discovery.fetch_ok scripted_fetch ~url ~headers in
    line label (optesc body);
    flush_events ()
  in
  run_fetch_ok "f01" "http://f.example/a" [ Some (200, "OK") ] [];
  run_fetch_ok "f02" "http://f.example/b"
    [ Some (500, "e"); Some (500, "e"); Some (200, "LATE") ] [];
  run_fetch_ok "f03" "http://f.example/c"
    [ Some (404, "e"); Some (404, "e"); Some (404, "e") ] [];
  run_fetch_ok "f04" "http://f.example/d" [ None; Some (201, "CREATED") ] [];
  run_fetch_ok "f05" "http://f.example/e"
    [ Some (300, "e"); Some (300, "e"); Some (200, "OK") ] [];
  run_fetch_ok "f06" "http://f.example/f" [ Some (199, "e"); Some (204, "") ] [];
  set_fetch [];
  line "f07"
    (optesc
       (Skill_discovery.fetch_ok scripted_fetch ~url:"http://f.example/g"
          ~headers:[]));
  flush_events ();
  run_fetch_ok "f08" "http://f.example/h" [ Some (200, "H") ]
    [ ("Accept", "application/json"); ("X-A", "1") ];
  run_fetch_ok "f09" "http://f.example/i" [ Some (500, "e") ] [];
  run_fetch_ok "f10" "http://f.example/j" [ Some (299, "edge") ] [];
  (* --- H. http_fetch direct --- *)
  let mk_collected raw status : Http_engine.collected =
    { Http_engine.raw; stderr = ""; status; timed_out = false;
      too_large = false; engine = 0 }
  in
  let raw200 body = "HTTP/1.1 200 OK\r\n\r\n" ^ body in
  let run_http label url outcomes =
    set_http [ (url, outcomes) ];
    let resp = Skill_discovery.http_fetch ~url ~headers:[] in
    line label
      (match resp with
      | None -> "none"
      | Some (s, b) -> string_of_int s ^ "|" ^ esc b);
    flush_raw ()
  in
  run_http "w01" "http://w.example/a"
    [ Ok (mk_collected (raw200 "BODY") (Unix.WEXITED 0)) ];
  run_http "w02" "http://w.example/b" [ Error "boom" ];
  run_http "w03" "http://w.example/c"
    [ Ok (mk_collected (raw200 "BODY") (Unix.WEXITED 1)) ];
  run_http "w04" "http://w.example/d"
    [ Ok (mk_collected (raw200 "BODY") (Unix.WSIGNALED 9)) ];
  run_http "w05" "http://w.example/e"
    [ Ok (mk_collected "junk" (Unix.WEXITED 0)) ];
  run_http "w06" "http://w.example/f"
    [ Ok
        (mk_collected
           "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\nX: y\r\n\r\nAFTER"
           (Unix.WEXITED 0)) ];
  run_http "w07" "http://w.example/g"
    [ Ok (mk_collected "HTTP/1.1 404 NF\r\n\r\nmissing" (Unix.WEXITED 0)) ];
  set_http [];
  line "w08"
    (match Skill_discovery.http_fetch ~url:"http://w.example/h" ~headers:[] with
    | None -> "none"
    | Some (s, b) -> string_of_int s ^ "|" ^ esc b);
  flush_raw ();
  run_http "w09" "http://w.example/i"
    [ Ok (mk_collected (raw200 "BODY") (Unix.WSTOPPED 19)) ];
  run_http "w10" "http://w.example/j"
    [ Ok
        (mk_collected
           "HTTP/1.1 200 Connection Established\r\n\r\nHTTP/1.1 200 OK\r\nX-Header: 1234567\r\n\r\nPROXIED"
           (Unix.WEXITED 0)) ];
  (* --- I. filesystem primitives --- *)
  let t = fixdir ^ "/t" in
  Unix.mkdir t 0o755;
  Unix.mkdir (t ^ "/realdir") 0o755;
  let write_real path text =
    let channel = open_out_bin path in
    output_string channel text;
    close_out channel
  in
  write_real (t ^ "/real.txt") "REAL\n";
  write_real (t ^ "/realdir/inner.txt") "IN\n";
  Unix.symlink "real.txt" (t ^ "/linkfile");
  Unix.symlink "realdir" (t ^ "/linkdir");
  Unix.symlink "nope.txt" (t ^ "/dangle");
  Unix.symlink "loop2" (t ^ "/loop1");
  Unix.symlink "loop1" (t ^ "/loop2");
  line "t01" (b2s (Skill_discovery.exists (t ^ "/real.txt")));
  line "t02" (b2s (Skill_discovery.exists (t ^ "/missing.txt")));
  line "t03" (b2s (Skill_discovery.exists (t ^ "/linkfile")));
  line "t04" (b2s (Skill_discovery.exists (t ^ "/dangle")));
  line "t05" (b2s (Skill_discovery.exists (t ^ "/loop1")));
  line "t06" (b2s (Skill_discovery.exists (t ^ "/realdir/inner.txt")));
  line "t07" (b2s (Skill_discovery.exists (t ^ "/real.txt/sub")));
  line "t08" (optesc (Skill_discovery.read_file_opt (t ^ "/real.txt")));
  line "t09" (optesc (Skill_discovery.read_file_opt (t ^ "/realdir")));
  line "t10" (optesc (Skill_discovery.read_file_opt (t ^ "/linkfile")));
  line "t11" (optesc (Skill_discovery.read_file_opt (t ^ "/dangle")));
  line "t12" (optesc (Skill_discovery.read_file_opt (t ^ "/missing.txt")));
  line "t13" (optesc (Skill_discovery.read_file_opt (t ^ "/loop1")));
  let try_write label path text =
    line label
      (try
         Skill_discovery.write_file path text;
         "ok"
       with Sys_error _ | Unix.Unix_error _ -> "raise")
  in
  try_write "t14" (t ^ "/new.txt") "NEW\n";
  try_write "t15" (t ^ "/real.txt/sub/x.txt") "X\n";
  try_write "t16" (t ^ "/realdir") "X\n";
  try_write "t17" (t ^ "/dangle") "MADE\n";
  try_write "t18" (t ^ "/linkfile") "CHANGED\n";
  try_write "t19" (t ^ "/a/b/c.txt") "DEEP\n";
  dump_tree ();
  Global_paths.mkdir_p (t ^ "/x/y/z");
  line "t21" "done";
  Global_paths.mkdir_p (t ^ "/real.txt/sub");
  line "t22" "done";
  dump_tree ();
  Skill_discovery.remove_tree (t ^ "/linkdir");
  line "t23" "done";
  dump_tree ();
  Skill_discovery.remove_tree (t ^ "/realdir");
  line "t24" "done";
  dump_tree ();
  Skill_discovery.remove_tree (t ^ "/missing-dir");
  line "t25" "done";
  Skill_discovery.remove_tree (t ^ "/loop1");
  line "t26" "done";
  dump_tree ();
  Skill_discovery.remove_tree t;
  line "t27" "done";
  dump_tree ();
  (* rename probes *)
  let rn = fixdir ^ "/rn" in
  Unix.mkdir rn 0o755;
  write_real (rn ^ "/a.txt") "A\n";
  write_real (rn ^ "/b.txt") "B\n";
  Unix.mkdir (rn ^ "/d1") 0o755;
  Unix.mkdir (rn ^ "/d2") 0o755;
  write_real (rn ^ "/d2/f.txt") "F\n";
  Unix.mkdir (rn ^ "/d3") 0o755;
  let try_rename label from_path to_path =
    line label
      (try
         Unix.rename from_path to_path;
         "ok"
       with Unix.Unix_error _ -> "fail")
  in
  try_rename "rn01" (rn ^ "/a.txt") (rn ^ "/b.txt");
  try_rename "rn02" (rn ^ "/d2") (rn ^ "/d1");
  try_rename "rn03" (rn ^ "/d1") (rn ^ "/d3");
  try_rename "rn04" (rn ^ "/b.txt") (rn ^ "/d3");
  try_rename "rn05" (rn ^ "/d3") (rn ^ "/b.txt");
  try_rename "rn06" (rn ^ "/missing") (rn ^ "/x");
  try_rename "rn07" (rn ^ "/d3") (rn ^ "/d3/sub");
  try_rename "rn08" (rn ^ "/b.txt") (rn ^ "/b.txt");
  try_rename "rn09" (rn ^ "/d3") (rn ^ "/nope/x");
  dump_tree ();
  Skill_discovery.log_error "probe one";
  line "t30" "done";
  dump_tree ();
  Skill_discovery.log_error "probe two";
  line "t31" "done";
  dump_tree ();
  (* --- J. download direct --- *)
  let dl = fixdir ^ "/dl" in
  let run_download label url destination responses =
    set_fetch [ (url, responses) ];
    line label
      (b2s
         (Skill_discovery.download scripted_fetch ~url ~destination));
    flush_events ();
    dump_tree ()
  in
  run_download "n01" "http://n.example/exist" (dl ^ "/exist.txt")
    [ Some (200, "SHOULD-NOT-FETCH") ];
  run_download "n02" "http://n.example/new" (dl ^ "/new.txt")
    [ Some (200, "DL\n") ];
  run_download "n03" "http://n.example/fail" (dl ^ "/fail.txt")
    [ Some (500, "e"); Some (500, "e"); Some (500, "e") ];
  run_download "n04" "http://n.example/blocked" (dl ^ "/block/x.txt")
    [ Some (200, "X\n") ];
  run_download "n05" "http://n.example/dir" (dl ^ "/adir")
    [ Some (200, "SHOULD-NOT-FETCH") ]
  ;
  (* --- K. pull scenarios --- *)
  let b1 = "http://skills.example.com" in
  let b1s = "http://skills.example.com/" in
  let idx_url = b1s ^ "index.json" in
  let file_url name file = b1s ^ name ^ "/" ^ file in
  let skill_json name version files =
    "{\"name\":\"" ^ name ^ "\""
    ^ (match version with
      | None -> ""
      | Some v -> ",\"version\":\"" ^ v ^ "\"")
    ^ ",\"files\":["
    ^ String.concat "," (List.map (fun f -> "\"" ^ f ^ "\"") files)
    ^ "]}"
  in
  let idx skills = "{\"skills\":[" ^ String.concat "," skills ^ "]}" in
  let ok200 body = [ Some (200, body) ] in
  (* p01 basic *)
  set_fetch
    [ (idx_url, ok200 (idx [ skill_json "alpha" None [ "SKILL.md"; "guide.md" ] ]));
      (file_url "alpha" "SKILL.md", ok200 "ALPHA\n");
      (file_url "alpha" "guide.md", ok200 "GUIDE\n") ];
  pull "p01" ~cache:cache b1;
  (* p02 index 404 x3 *)
  set_fetch
    [ (idx_url, [ Some (404, "e"); Some (404, "e"); Some (404, "e") ]) ];
  pull "p02" ~cache:cache b1;
  (* p03 index 500 then 200, name.md manifest *)
  set_fetch
    [ (idx_url,
       [ Some (500, "e");
         Some (200, idx [ skill_json "beta" None [ "beta.md" ] ]) ]);
      (file_url "beta" "beta.md", ok200 "BETA\n") ];
  pull "p03" ~cache:cache b1;
  (* p04 invalid index *)
  set_fetch [ (idx_url, ok200 "not json") ];
  pull "p04" ~cache:cache b1;
  (* p05 JSONC index *)
  set_fetch
    [ (idx_url,
       ok200
         "{// c\n\"skills\":[{\"name\":\"gamma\",\"files\":[\"SKILL.md\",],],}");
      (file_url "gamma" "SKILL.md", ok200 "GAMMA\n") ];
  pull "p05" ~cache:cache b1;
  (* p06 schema-bad index *)
  set_fetch
    [ (idx_url, ok200 "{\"skills\":[{\"name\":\"a\",\"version\":3,\"files\":[]}]}") ];
  pull "p06" ~cache:cache b1;
  (* p07 origin None *)
  set_fetch [];
  pull "p07" ~cache:cache "not-a-url";
  (* p08 empty url *)
  set_fetch [];
  pull "p08" ~cache:cache "";
  (* p09 unsafe name skipped, good skill pulled *)
  set_fetch
    [ (idx_url,
       ok200
         (idx
            [ skill_json "../evil" None [ "SKILL.md" ];
              skill_json "gamma2" None [ "SKILL.md" ] ]));
      (file_url "gamma2" "SKILL.md", ok200 "G2\n") ];
  pull "p09" ~cache:cache b1;
  (* p10 no manifest *)
  set_fetch
    [ (idx_url, ok200 (idx [ skill_json "nomanifest" None [ "readme.md" ] ])) ];
  pull "p10" ~cache:cache b1;
  (* p11 unsafe file skips whole skill *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "escaper" None [ "SKILL.md"; "../escape.md" ] ])) ];
  pull "p11" ~cache:cache b1;
  (* p12 empty segment file *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "gapper" None [ "SKILL.md"; "sub//x.md" ] ])) ];
  pull "p12" ~cache:cache b1;
  (* p13 percent-encoded dotdot file *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "pct" None [ "SKILL.md"; "%2e%2e/x.md" ] ])) ];
  pull "p13" ~cache:cache b1;
  (* p14 delta in-place fill *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "delta" None [ "SKILL.md"; "new.md" ] ]));
      (file_url "delta" "SKILL.md", ok200 "SHOULD-NOT-FETCH");
      (file_url "delta" "new.md", ok200 "NEW\n") ];
  pull "p14" ~cache:cache b1;
  (* p15 manifest fetch fails *)
  set_fetch
    [ (idx_url, ok200 (idx [ skill_json "epsilon" None [ "SKILL.md" ] ]));
      ( file_url "epsilon" "SKILL.md",
        [ Some (500, "e"); Some (500, "e"); Some (500, "e") ] ) ];
  pull "p15" ~cache:cache b1;
  (* p16 non-manifest failure tolerated *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "zeta" None [ "SKILL.md"; "extra.md" ] ]));
      (file_url "zeta" "SKILL.md", ok200 "ZETA\n");
      ( file_url "zeta" "extra.md",
        [ Some (404, "e"); Some (404, "e"); Some (404, "e") ] ) ];
  pull "p16" ~cache:cache b1;
  (* p17 version match fills in place *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "eta" (Some "v1") [ "SKILL.md"; "fill.md" ] ]));
      (file_url "eta" "SKILL.md", ok200 "SHOULD-NOT-FETCH");
      (file_url "eta" "fill.md", ok200 "FILL\n") ];
  pull "p17" ~cache:cache b1;
  (* p18 version change swaps *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "theta" (Some "v2") [ "SKILL.md"; "doc.md" ] ]));
      (file_url "theta" "SKILL.md", ok200 "V2\n");
      (file_url "theta" "doc.md", ok200 "DOC\n") ];
  pull "p18" ~cache:cache b1;
  (* p19 version change failure keeps old cache *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "iota" (Some "v2") [ "SKILL.md"; "doc.md" ] ]));
      (file_url "iota" "SKILL.md", ok200 "V2I\n");
      ( file_url "iota" "doc.md",
        [ Some (500, "e"); Some (500, "e"); Some (500, "e") ] ) ];
  pull "p19" ~cache:cache b1;
  (* p20 fresh versioned skill *)
  set_fetch
    [ (idx_url, ok200 (idx [ skill_json "kappa" (Some "v1") [ "SKILL.md" ] ]));
      (file_url "kappa" "SKILL.md", ok200 "KAPPA\n") ];
  pull "p20" ~cache:cache b1;
  (* p21 root is a file, versioned *)
  set_fetch
    [ (idx_url, ok200 (idx [ skill_json "lambda" (Some "v9") [ "SKILL.md" ] ]));
      (file_url "lambda" "SKILL.md", ok200 "LAMBDA\n") ];
  pull "p21" ~cache:cache b1;
  (* p22 write blocked by file parent *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "mu" None [ "SKILL.md"; "sub/x.md" ] ]));
      (file_url "mu" "SKILL.md", ok200 "MU\n");
      (file_url "mu" "sub/x.md", ok200 "X\n") ];
  pull "p22" ~cache:cache b1;
  (* p23 duplicate skill names *)
  set_fetch
    [ (idx_url,
       ok200
         (idx
            [ skill_json "nu" None [ "SKILL.md" ];
              skill_json "nu" None [ "SKILL.md" ] ]));
      (file_url "nu" "SKILL.md", ok200 "NU\n") ];
  pull "p23" ~cache:cache b1;
  (* p24 name encoding *)
  set_fetch
    [ (idx_url,
       ok200
         (idx
            [ skill_json "my skill" None [ "SKILL.md" ];
              skill_json "a+b" None [ "SKILL.md" ];
              skill_json "%2e%2e" None [ "SKILL.md" ] ]));
      (b1s ^ "my%20skill/SKILL.md", ok200 "MS\n");
      (b1s ^ "a%2Bb/SKILL.md", ok200 "AB\n");
      (b1s ^ "%252e%252e/SKILL.md", ok200 "PCT\n") ];
  pull "p24" ~cache:cache b1;
  (* p25 uppercase host + nested files *)
  let b2 = "https://EXAMPLE.org:8443/skills/" in
  set_fetch
    [ (b2 ^ "index.json",
       ok200 (idx [ skill_json "xi" None [ "SKILL.md"; "a/b/c.md" ] ]));
      (b2 ^ "xi/SKILL.md", ok200 "XI\n");
      (b2 ^ "xi/a/b/c.md", ok200 "DEEP\n") ];
  pull "p25" ~cache:cache b2;
  (* p26 userinfo base *)
  let b3 = "http://user@host.example/base/" in
  set_fetch
    [ (b3 ^ "index.json", ok200 (idx [ skill_json "upsilon" None [ "SKILL.md" ] ]));
      (b3 ^ "upsilon/SKILL.md", ok200 "UP\n") ];
  pull "p26" ~cache:cache b3;
  (* p27 default cache *)
  set_fetch
    [ (idx_url, ok200 (idx [ skill_json "omicron" None [ "SKILL.md" ] ]));
      (file_url "omicron" "SKILL.md", ok200 "OMI\n") ];
  pull "p27" b1;
  (* p28 relative cache *)
  set_fetch
    [ (idx_url, ok200 (idx [ skill_json "pi" None [ "SKILL.md" ] ]));
      (file_url "pi" "SKILL.md", ok200 "PI\n") ];
  pull "p28" ~cache:"relcache" b1;
  (* p29 index unscripted *)
  set_fetch [];
  pull "p29" ~cache:cache b1;
  (* p30 empty skills *)
  set_fetch [ (idx_url, ok200 "{\"skills\":[]}") ];
  pull "p30" ~cache:cache b1;
  (* p31 empty files *)
  set_fetch [ (idx_url, ok200 (idx [ skill_json "emptyfiles" None [] ])) ];
  pull "p31" ~cache:cache b1;
  (* p32 subdir manifest does not count *)
  set_fetch
    [ (idx_url, ok200 (idx [ skill_json "subman" None [ "sub/SKILL.md" ] ])) ];
  pull "p32" ~cache:cache b1;
  (* p33 version null fails decode *)
  set_fetch
    [ (idx_url,
       ok200 "{\"skills\":[{\"name\":\"a\",\"version\":null,\"files\":[]}]}") ];
  pull "p33" ~cache:cache b1;
  (* p34 duplicate JSON keys: first wins *)
  set_fetch
    [ (idx_url,
       ok200
         "{\"skills\":[{\"name\":\"dupkey\",\"files\":[\"SKILL.md\"]}],\"skills\":[]}");
      (file_url "dupkey" "SKILL.md", ok200 "DK\n") ];
  pull "p34" ~cache:cache b1;
  (* p35 index 300 retries *)
  set_fetch
    [ (idx_url,
       [ Some (300, "e"); Some (300, "e");
         Some (200, idx [ skill_json "sigma2" None [ "SKILL.md" ] ]) ]);
      (file_url "sigma2" "SKILL.md", ok200 "S2\n") ];
  pull "p35" ~cache:cache b1;
  (* p36 @ in file name stays same-origin *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "rho" None [ "SKILL.md"; "a@b.md" ] ]));
      (file_url "rho" "SKILL.md", ok200 "RHO\n");
      (file_url "rho" "a@b.md", ok200 "AT\n") ];
  pull "p36" ~cache:cache b1;
  (* p37 log path blocked by a file: log_error swallows *)
  let log_dir = (Global_paths.current ()).Global_paths.log in
  Skill_discovery.remove_tree log_dir;
  write_real log_dir "BLOCK\n";
  set_fetch
    [ (idx_url, [ Some (404, "e"); Some (404, "e"); Some (404, "e") ]) ];
  pull "p37" ~cache:cache b1;
  Unix.unlink log_dir;
  (* p38 source root is a file: staging writes fail *)
  set_fetch
    [ (idx_url, ok200 (idx [ skill_json "tau" (Some "v1") [ "SKILL.md" ] ]));
      (file_url "tau" "SKILL.md", ok200 "TAU\n") ];
  pull "p38" ~cache:cache_b b1;
  (* p39 duplicate file entries *)
  set_fetch
    [ (idx_url,
       ok200 (idx [ skill_json "phi" None [ "SKILL.md"; "SKILL.md" ] ]));
      (file_url "phi" "SKILL.md", ok200 "PHI\n") ];
  pull "p39" ~cache:cache b1;
  (* p40 scheme-less origin "://x" still parses *)
  set_fetch
    [ ("://x/index.json", ok200 (idx [ skill_json "chi" None [ "SKILL.md" ] ]));
      ("://x/chi/SKILL.md", ok200 "CHI\n") ];
  pull "p40" ~cache:cache "://x";
  (* p41 pull with default http_fetch *)
  set_http
    [ (idx_url,
       [ Ok
           (mk_collected
              (raw200 (idx [ skill_json "psi" None [ "SKILL.md" ] ]))
              (Unix.WEXITED 0)) ]);
      ( file_url "psi" "SKILL.md",
        [ Ok (mk_collected (raw200 "PSI\n") (Unix.WEXITED 0)) ] ) ];
  line "p41"
    (roots_str (Skill_discovery.pull ~cache:cache b1));
  flush_events ();
  dump_tree ();
  (* --- L. pull_memoized --- *)
  let memo label url =
    line label (roots_str (Skill_discovery.pull_memoized url));
    flush_events ();
    dump_tree ()
  in
  set_http
    [ (idx_url,
       [ Ok
           (mk_collected
              (raw200 (idx [ skill_json "sigma" None [ "SKILL.md" ] ]))
              (Unix.WEXITED 0)) ]);
      ( file_url "sigma" "SKILL.md",
        [ Ok (mk_collected (raw200 "SIGMA\n") (Unix.WEXITED 0)) ] ) ];
  memo "z01" b1;
  memo "z02" b1;
  set_http
    [ (idx_url,
       [ Ok
           (mk_collected
              (raw200 (idx [ skill_json "sigma" None [ "SKILL.md" ] ]))
              (Unix.WEXITED 0)) ]) ];
  memo "z03" b1s;
  let down = "http://down.example/" in
  set_http
    [ ( down ^ "index.json",
        [ Ok (mk_collected "HTTP/1.1 500 E\r\n\r\ne" (Unix.WEXITED 0));
          Ok (mk_collected "HTTP/1.1 500 E\r\n\r\ne" (Unix.WEXITED 0));
          Ok (mk_collected "HTTP/1.1 500 E\r\n\r\ne" (Unix.WEXITED 0)) ] ) ];
  memo "z04" down;
  set_http
    [ ( down ^ "index.json",
        [ Ok
            (mk_collected
               (raw200 (idx [ skill_json "omega" None [ "SKILL.md" ] ]))
               (Unix.WEXITED 0)) ]);
      ( down ^ "omega/SKILL.md",
        [ Ok (mk_collected (raw200 "OMEGA\n") (Unix.WEXITED 0)) ] ) ];
  memo "z05" down;
  memo "z06" down;
  memo "z07" "not-a-url";
  memo "z08" "not-a-url"
