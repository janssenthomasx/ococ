(* Oracle for the tool_read SLA port: runs the real
   lib/tool_read.ml (+ lib/file_access.ml, lib/mime.ml,
   lib/unicode_norm.ml) against a real fixture tree and
   prints normalized lines mirrored by tool_read_harness.sla.

   Run twice by the runner: once with HOME=$FIX/home (main
   sections) and once with HOME unset (NOHOME section). *)

let fix =
  "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-ad2-evidence/tool_read/fix"

let proj = fix ^ "/proj"

(* ---------- normalized printing ---------- *)

let hex2 n =
  let digits = "0123456789abcdef" in
  String.make 1 digits.[n / 16] ^ String.make 1 digits.[n mod 16]

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && n <> 92 && n <> 124 then Buffer.add_char buf c
      else begin
        Buffer.add_string buf "\\x";
        Buffer.add_string buf (hex2 n)
      end)
    s;
  Buffer.contents buf

let checksum s =
  let h = ref 0 in
  String.iter (fun c -> h := (!h * 31 + Char.code c) mod 1000000007) s;
  !h

let show_str s =
  let n = String.length s in
  if n <= 3000 then esc s
  else
    Printf.sprintf "L%d S%d H%s T%s" n (checksum s)
      (esc (String.sub s 0 100))
      (esc (String.sub s (n - 100) 100))

let show_opt = function None -> "-" | Some v -> string_of_int v

let show_strs entries =
  let n = List.length entries in
  let joined = String.concat "\n" entries in
  let take k l =
    let rec go i = function
      | [] -> []
      | x :: rest -> if i < k then x :: go (i + 1) rest else []
    in
    go 0 l
  in
  let first = take 6 entries in
  let tail =
    if n > 8 then
      let rev = List.rev entries in
      " ... [" ^ String.concat "," (List.map esc (List.rev (take 2 rev))) ^ "]"
    else ""
  in
  Printf.sprintf "n=%d S%d [%s]%s" n (checksum joined)
    (String.concat "," (List.map esc first))
    tail

let show_output (output : Tool_read.output) =
  match output with
  | Tool_read.Text { offset; next; content; line_count; oversized } ->
      let ov =
        match oversized with
        | None -> "-"
        | Some o ->
            Printf.sprintf "%d,%d,%s" o.Tool_read.line o.Tool_read.bytes
              (show_str o.Tool_read.excerpt)
      in
      Printf.sprintf "TEXT off=%d next=%s lc=%d ov=%s c=%s" offset
        (show_opt next) line_count ov (show_str content)
  | Tool_read.Directory { next; entries } ->
      Printf.sprintf "DIR next=%s e=%s" (show_opt next) (show_strs entries)
  | Tool_read.Media { mime; name; uri; bytes } ->
      Printf.sprintf "MEDIA mime=%s name=%s uri=%s b=L%d S%d" (esc mime)
        (esc name) (esc uri) (String.length bytes) (checksum bytes)

let show_out_result = function
  | Ok output -> "OK " ^ show_output output
  | Error message -> "ERR " ^ show_str message

let line fmt = Printf.ksprintf print_endline fmt

(* ---------- fixture ---------- *)

let mkdir_p path =
  let rec go p =
    if p <> "/" && p <> "." && not (Sys.file_exists p) then begin
      go (Filename.dirname p);
      Unix.mkdir p 0o755
    end
  in
  go path

let write_file path content =
  mkdir_p (Filename.dirname path);
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let png_bytes = "\x89PNG\r\n\x1a\nPNGDATA"

let build_fixture () =
  let p rel = proj ^ "/" ^ rel in
  mkdir_p (p ".git");
  write_file (p "hello.txt") "hello\nworld\n";
  write_file (p "empty.txt") "";
  write_file (p "nonl.txt") "abc";
  write_file (p "crlf.txt") "a\r\nb\r\nc\r";
  write_file (p "blank.txt") "\n\n\n";
  let many = Buffer.create 32768 in
  for i = 1 to 2500 do
    Buffer.add_string many (Printf.sprintf "line %d\n" i)
  done;
  write_file (p "many.txt") (Buffer.contents many);
  write_file (p "bigline.txt")
    ("first\n" ^ String.make 60000 'x' ^ "\nthird\n");
  write_file (p "hugefirst.txt") (String.make 60000 'y' ^ "\ntail\n");
  write_file (p "exact50k.txt") (String.make 51200 'z' ^ "\nnext\n");
  write_file (p "over50k.txt") (String.make 51201 'w' ^ "\n");
  write_file (p "binary.txt") "ab\000cd\n";
  let bl = Buffer.create 64 in
  for i = 1 to 7 do
    Buffer.add_string bl (Printf.sprintf "L%d\n" i)
  done;
  Buffer.add_string bl "L8\000x\nL9\nL10\n";
  write_file (p "binarylate.txt") (Buffer.contents bl);
  write_file (p "bom.txt") "\xef\xbb\xbftext\n";
  write_file (p "badutf.txt")
    ("a\xff\xfe b\n" ^ "\xc3\x28\n" ^ "\xe0\x80\x80\n" ^ "\xed\xa0\x80\n"
   ^ "\xf4\x90\x80\x80\n" ^ "\xc2A\n" ^ "\xf0\x9f\x98\x80 ok\n"
   ^ "\xe2\x82\n" ^ "end\xc3");
  write_file (p "caf\xc3\xa9.txt") "cafe nfc\n";
  write_file (p "a\xc2\xa0b.txt") "nbsp name\n";
  write_file (p "it\xe2\x80\x99s.txt") "curly\n";
  write_file (p "Readme.md") "readme\n";
  write_file (p "readme.txt") "readme txt\n";
  write_file (p "notes.txt") "notes\n";
  write_file (p "config.json") "{}\n";
  write_file (p "note/inner.txt") "inner\n";
  write_file (p "sub/deep.txt") "deep\n";
  write_file (p "sub/inner/more.txt") "more\n";
  write_file (p "sub/ghost.txt") "ghost in sub\n";
  for i = 0 to 2099 do
    write_file (p (Printf.sprintf "manydir/f%04d.txt" i)) "x\n"
  done;
  mkdir_p (p "manydir/d1");
  mkdir_p (p "manydir/d2");
  write_file (p "media/png.png") png_bytes;
  write_file (p "media/jpg.jpg") "\xff\xd8\xff\xe0JPEG";
  write_file (p "media/gif.gif") "GIF89aGIF";
  write_file (p "media/webp.webp") "RIFF\x24\000\000\000WEBPVP8 ";
  write_file (p "media/doc.pdf") "%PDF-1.4\nbody";
  write_file (p "media/song.mp3") "ID3\x03\000\000\000\000\000\000MP3";
  write_file (p "media/movie.mp4")
    "\000\000\000\x18ftypisom\000\000\000\000isomiso2";
  write_file (p "media/wav.wav") "RIFF\x24\000\000\000WAVEfmt ";
  write_file (p "media/webm.webm") "\x1a\x45\xdf\xa3\000\000\000\000";
  write_file (p "media/bmp.bmp")
    "BM\x36\000\000\000\000\000\000\000\x36\000\000\000\x28\000\000\000junk";
  write_file (p "media/fake.png") "not a png\n";
  write_file (p "media/avif.avif")
    "\000\000\000\x18ftypavif\000\000\000\000avif";
  write_file (p "media/latepdf.pdf") "junk\n%PDF-1.4\n%\x80\x80\x80\x80rest";
  write_file (p "media/bigmedia.png")
    ("\x89PNG\r\n\x1a\n" ^ String.make (20971521 - 8) 'A');
  write_file (p "media/exactmedia.png")
    ("\x89PNG\r\n\x1a\n" ^ String.make (20971520 - 8) 'A');
  write_file (p "media/100%.png") png_bytes;
  write_file (p "media/uni-\xc3\xa9.png") png_bytes;
  write_file (p "sp ace/pic one.png") png_bytes;
  Unix.symlink "hello.txt" (p "linkfile");
  Unix.symlink "sub" (p "linkdir");
  Unix.symlink (fix ^ "/outside.txt") (p "abslink");
  Unix.symlink "nowhere" (p "dangling");
  Unix.symlink "loopb" (p "loopa");
  Unix.symlink "loopa" (p "loopb");
  Unix.symlink "../outside2.txt" (p "caf\xc3\xa92.txt");
  Unix.mkfifo (p "fifo") 0o644;
  write_file (fix ^ "/outside.txt") "outside\n";
  write_file (fix ^ "/outside2.txt") "outside two\n";
  mkdir_p (fix ^ "/otherproj/.git");
  write_file (fix ^ "/otherproj/file.txt") "other proj\n";
  write_file (fix ^ "/noproj/top.txt") "top\n";
  write_file (fix ^ "/noproj/sub/file.txt") "noproj file\n";
  write_file (fix ^ "/home/homefile.txt") "home file\n";
  write_file (fix ^ "/home/sub2/h2.txt") "h2\n";
  mkdir_p (fix ^ "/emptydir")

(* ---------- skills ---------- *)

let skill_lookup id =
  match id with
  | "demo" ->
      Some
        {
          Tool_read.skill_id = "demo";
          approval_resources = [ "demo-skill" ];
          approval_save = [ "demo-skill" ];
          manifest = "# Demo Skill\nUse it well.\n";
          files =
            [
              ("SKILL.md", "SHADOW\n");
              ("docs/guide.md", "# Guide\nline two\n");
              ("docs/api/ref.md", "ref\n");
              ("docs/big.md", String.make 60000 'x' ^ "\n");
              ("logo.png", png_bytes);
              ("notes.txt", "skill notes\n");
            ];
        }
  | "big" ->
      Some
        {
          Tool_read.skill_id = "big";
          approval_resources = [ "big-skill" ];
          approval_save = [ "big-skill" ];
          manifest = "big\n";
          files =
            [ ("logo.png", "\x89PNG\r\n\x1a\n" ^ String.make (20971521 - 8) 'A') ];
        }
  | "bare" ->
      Some
        {
          Tool_read.skill_id = "bare";
          approval_resources = [ "bare-skill" ];
          approval_save = [ "bare-skill" ];
          manifest = "";
          files = [];
        }
  | _ -> None

(* ---------- execute driver ---------- *)

let requests_log : Tool_read.permission_request list ref = ref []
let discover_log : Tool_read.discover_info list ref = ref []

let run_exec ?(cwd = proj) ?project_directory ?home ?(deny = [])
    ?(allow = []) ?(discover = 1) ?(codemode = false) id
    (input : Tool_read.input) =
  requests_log := [];
  discover_log := [];
  let authorize (req : Tool_read.permission_request) =
    requests_log := !requests_log @ [ req ];
    not
      (List.exists
         (fun (action, resource) ->
           action = req.Tool_read.action
           && List.mem resource req.Tool_read.resources)
         deny)
  in
  let allows_read resource = List.mem resource allow in
  let discover_fn =
    match discover with
    | 0 -> None
    | 2 ->
        Some
          (fun info ->
            discover_log := !discover_log @ [ info ];
            failwith "discover boom")
    | _ -> Some (fun info -> discover_log := !discover_log @ [ info ])
  in
  let result =
    Tool_read.execute ~cwd ~authorize ?project_directory ?home
      ~skill_lookup ~allows_read ?discover:discover_fn ~codemode input
  in
  (match result with
   | Ok r ->
       line "%s OK path=%s trunc=%d %s" id (esc r.Tool_read.path)
         (if r.Tool_read.truncated then 1 else 0)
         (show_output r.Tool_read.output)
   | Error message -> line "%s ERR %s" id (show_str message));
  List.iter
    (fun (req : Tool_read.permission_request) ->
      line "  REQ %s|%s|%s" (esc req.Tool_read.action)
        (String.concat "," (List.map esc req.Tool_read.resources))
        (String.concat "," (List.map esc req.Tool_read.save)))
    !requests_log;
  List.iter
    (fun (info : Tool_read.discover_info) ->
      line "  DISC %s|%d|%d" (esc info.Tool_read.absolute)
        (if info.Tool_read.is_directory then 1 else 0)
        (if info.Tool_read.external_ then 1 else 0))
    !discover_log

let inp ?offset ?limit path : Tool_read.input = { path; offset; limit }

(* ---------- sections ---------- *)

let section_const () =
  line "CONST name=%s id=%s" (esc Tool_read.name) (esc Tool_read.id);
  line "CONST desc=%s" (show_str Tool_read.description);
  line "CONST cdesc=%s" (show_str Tool_read.codemode_description);
  List.iter
    (fun b -> line "SIZE %d %s" b (Tool_read.size_text b))
    [ 0; 1; 512; 1023; 1024; 1025; 51200; 51201; 60000; 1048575; 1048576;
      1101004; 1310720; 1572864; 1835008; 2621440; 20971520 ];
  let ov line_no bytes : Tool_read.oversized_line =
    { line = line_no; bytes; excerpt = "" }
  in
  line "TOOLARGE %s" (esc (Tool_read.too_large (ov 1 60000) (Some 2)));
  line "TOOLARGE %s" (esc (Tool_read.too_large (ov 3 51201) None));
  line "TOOLARGE %s" (esc (Tool_read.too_large (ov 2 20971520) (Some 3)));
  List.iter
    (fun m -> line "MKIND %s %s" (esc m) (Tool_read.media_kind m))
    [ "application/pdf"; "audio/x"; "video/x"; "image/png"; "text/plain"; "" ];
  let media_cases =
    [
      ("png", png_bytes);
      ("jpg", "\xff\xd8\xff\xe0x");
      ("gif87", "GIF87ax");
      ("gif89", "GIF89ax");
      ("webp", "RIFF\x24\000\000\000WEBPx");
      ("wave", "RIFF\x24\000\000\000WAVEx");
      ("avi", "RIFF\x24\000\000\000AVI x");
      ("pdf", "%PDF-1.4x");
      ("pdfjunk", "junk\n%PDF-1.4\n%\x80\x80\x80\x80rest");
      ("bmp", "BM\x36\000\000\000\000\000\000\000\x36\000\000\000\x28\000\000\000x");
      ("avif", "\000\000\000\x18ftypavif\000\000\000\000");
      ("heic", "\000\000\000\x18ftypheic\000\000\000\000");
      ("mp3id3", "ID3\x03\000x");
      ("mp3frame", "\xff\xfb\x90\000x");
      ("aac", "\xff\xf1\x50\000x");
      ("ogg", "OggS\000x");
      ("flac", "fLaCx");
      ("matroska", "\x1a\x45\xdf\xa3\000\000\000\000\x42\x82\x88matroska");
      ("webm", "\x1a\x45\xdf\xa3\000\000\000\000");
      ("mp4", "\000\000\000\x18ftypisom\000\000\000\000");
      ("qt", "\000\000\000\x18ftypqt  \000\000\000\000");
      ("m4a", "\000\000\000\x18ftypM4A \000\000\000\000");
      ("aiff", "FORM\000\000\000\000AIFFx");
      ("empty", "");
      ("text", "hello");
      ("pngshort", "\x89PNG");
      ("gifshort", "GIF8");
    ]
  in
  List.iter
    (fun (id, bytes) ->
      line "MMIME %s %s" id
        (match Tool_read.media_mime bytes with
         | Some m -> esc m
         | None -> "-"))
    media_cases

let section_path () =
  List.iter
    (fun p -> line "NORM %s -> %s" (esc p) (esc (Tool_read.normalize p)))
    [ ""; "."; "/"; "//"; "/a//b/"; "a/./b"; "a/../b"; "../a"; "../../a";
      "/../a"; "a/../../b"; "a/b/../../.."; "/a/b/../../.."; "~"; "a//..//b";
      "a/b/c"; "/a/b/c/" ];
  List.iter
    (fun p ->
      line "RESOLVE %s -> %s" (esc p) (esc (Tool_read.resolve ~cwd:"/x/y" p)))
    [ "a"; "/a"; "../a"; "~"; "~/a"; "~x"; ""; "./a"; "a/../../b" ];
  List.iter
    (fun (root, path) ->
      line "CONTAINS %s %s %d" (esc root) (esc path)
        (if Tool_read.contains ~root path then 1 else 0))
    [ ("/a", "/a"); ("/a", "/a/b"); ("/a", "/ab"); ("/", "/a"); ("/", "/");
      ("/a/b", "/a"); ("/a", "/a/"); ("a", "a/b") ];
  List.iter
    (fun (cwd, abs) ->
      line "RESOF %s %s -> %s" (esc cwd) (esc abs)
        (esc (Tool_read.resource_of ~cwd abs)))
    [ ("/x/y", "/x/y"); ("/x/y", "/x/y/z"); ("/x/y", "/x/z"); ("/", "/a");
      ("/", "/"); ("/x/y", "/x/yz") ];
  List.iter
    (fun p ->
      line "DIRBASE %s -> %s | %s" (esc p) (esc (Tool_read.dirname p))
        (esc (Tool_read.basename p)))
    [ ""; "a"; "/a"; "a/b"; "/"; "/a/b"; "a/"; "a/b/c"; ".."; "." ];
  List.iter
    (fun p ->
      line "EXPAND %s -> %s" (esc p) (esc (Tool_read.expand_home p)))
    [ "~"; "~/a"; "~x"; "/~"; "a~"; "~/" ];
  List.iter
    (fun p ->
      line "ISABS %s %d" (esc p) (if Tool_read.is_absolute p then 1 else 0))
    [ ""; "/"; "a"; "/a" ];
  List.iter
    (fun (s, pre) ->
      line "STARTSW %s %s %d" (esc s) (esc pre)
        (if Tool_read.starts_with s pre then 1 else 0))
    [ ("abc", "ab"); ("abc", "abcd"); ("", ""); ("abc", "") ]

let section_utf8 () =
  List.iter
    (fun s -> line "LOSSY %s -> %s" (esc s) (esc (Tool_read.utf8_lossy s)))
    [ ""; "abc"; "\xef\xbb\xbf"; "\xef\xbb\xbfa"; "\xff"; "\xc2\x80";
      "\xc2\x7f"; "\xc0\x80"; "\xe0\x80\x80"; "\xed\xa0\x80";
      "\xf4\x8f\xbf\xbf"; "\xf4\x90\x80\x80"; "\xf5\x80"; "\xe2\x82";
      "a\xc3\xa9b"; "a\xf0\x9f\x98\x80b"; "\x80\x80"; "\xef\xbb";
      "\xdf\xbf"; "\xe0\xa0\x80"; "\xf0\x90\x80\x80" ];
  let excerpt_case id s =
    let e = Tool_read.excerpt s in
    line "EXCERPT %s L%d %s" id (String.length e) (show_str e)
  in
  excerpt_case "a2500" (String.make 2500 'a');
  excerpt_case "e2100" (String.concat "" (List.init 2100 (fun _ -> "\xc3\xa9")));
  excerpt_case "mix" (String.make 1999 'a' ^ "\xc3\xa9" ^ String.make 10 'b');
  excerpt_case "steps" "\x80\x80\x80";
  excerpt_case "short" "abc";
  List.iter
    (fun s ->
      line "LINES %s split=%s count=%d strip=%s" (esc s)
        (show_strs (Tool_read.split_lines s))
        (Tool_read.count_lines_text s)
        (esc (Tool_read.strip_cr s)))
    [ ""; "a"; "a\n"; "a\n\n"; "\n"; "a\nb"; "a\r"; "\r"; "a\r\r"; "a\nb\n" ]

let cps_str cps = String.concat "," (List.map string_of_int cps)

let section_similar () =
  List.iter
    (fun s ->
      line "CPS %s -> %s" (esc s) (cps_str (Tool_read.codepoints s)))
    [ ""; "abc"; "\xc3\xa9"; "\xff\xfe"; "\xc3"; "\xe2\x82\xac";
      "\xf0\x9f\x98\x80"; "\xc3\x28"; "\xe2\x82"; "\xf4\x8f\xbf\xbf" ];
  List.iter
    (fun s -> line "CANON %s -> %s" (esc s) (cps_str (Tool_read.canonical s)))
    [ "caf\xc3\xa9"; "cafe\xcc\x81"; "a\xc2\xa0b"; "a\xe2\x80\xafb";
      "it\xe2\x80\x99s"; "\xc3\x85"; "A\xcc\x8a"; "\xc3\xbc";
      "u\xcc\x88"; "plain" ];
  List.iter
    (fun s ->
      line "EXTSTEM %s -> %s | %s" (esc s) (esc (Tool_read.extname s))
        (esc (Tool_read.stem s)))
    [ "a.txt"; "a"; ".txt"; "..foo"; "..."; "a."; "a.tar.gz"; ".a.b"; "..";
      "a..b"; ""; ".a" ];
  List.iter
    (fun (a, b) ->
      line "EDIT %s %s %d" (esc a) (esc b) (Tool_read.edit_distance a b))
    [ ("", ""); ("a", ""); ("kitten", "sitting"); ("abc", "abc");
      ("abc", "abd"); ("flaw", "lawn"); ("\xc3\xa9", "e"); ("abc", "xyz") ];
  List.iter
    (fun (h, n) ->
      line "CONTSUB %s %s %d" (esc h) (esc n)
        (if Tool_read.contains_sub h n then 1 else 0))
    [ ("abc", "b"); ("abc", "d"); ("abc", ""); ("", "a"); ("", "") ];
  let names =
    [ "Readme.md"; "readme.txt"; "notes.txt"; "note"; "config.json";
      "caf\xc3\xa9.txt"; "main.ml" ]
  in
  List.iter
    (fun req ->
      line "SIMILAR %s -> %s" (esc req)
        (show_strs (Tool_read.similar names req)))
    [ "README.md"; "readm.md"; "notes2.txt"; "config2.json";
      "cafe\xcc\x81.txt"; "main2.ml"; "m.ml"; "not.txt"; "readme.md";
      "xyz.txt"; "note"; "NOTES.TXT" ]

let section_text () =
  let many = Buffer.create 32768 in
  for i = 1 to 2500 do
    Buffer.add_string many (Printf.sprintf "line %d\n" i)
  done;
  let many = Buffer.contents many in
  let bigline = "first\n" ^ String.make 60000 'x' ^ "\nthird\n" in
  let hugefirst = String.make 60000 'y' ^ "\ntail\n" in
  let exact = String.make 51200 'z' ^ "\nnext\n" in
  let over = String.make 51201 'w' ^ "\n" in
  let bl = Buffer.create 64 in
  for i = 1 to 7 do
    Buffer.add_string bl (Printf.sprintf "L%d\n" i)
  done;
  Buffer.add_string bl "L8\000x\nL9\nL10\n";
  let binarylate = Buffer.contents bl in
  let tailtrim =
    String.make 30000 'a' ^ "\n" ^ String.make 30000 'b' ^ "\n"
    ^ String.make 30000 'c' ^ "\n"
  in
  let lines2001 = String.concat "" (List.init 2001 (fun _ -> "x\n")) in
  let cases =
    [
      ("T01", "hello\nworld\n", inp "r");
      ("T02", "hello\nworld\n", inp ~offset:2 "r");
      ("T03", "hello\nworld\n", inp ~offset:0 "r");
      ("T04", "hello\nworld\n", inp ~offset:(-1) "r");
      ("T05", "hello\nworld\n", inp ~offset:(-5) "r");
      ("T06", "hello\nworld\n", inp ~offset:3 "r");
      ("T07", "hello\nworld\n", inp ~offset:3 ~limit:1 "r");
      ("T08", "hello\nworld\n", inp ~limit:0 "r");
      ("T09", "hello\nworld\n", inp ~limit:(-3) "r");
      ("T10", "hello\nworld\n", inp ~offset:2 ~limit:0 "r");
      ("T11", "", inp "r");
      ("T12", "", inp ~offset:5 "r");
      ("T13", "abc", inp ~offset:2 "r");
      ("T14", "a\r\nb\r\nc\r", inp "r");
      ("T15", "a\r\nb\r\nc\r", inp ~offset:2 "r");
      ("T16", "\n\n\n", inp "r");
      ("T17", "\n\n\n", inp ~offset:2 ~limit:1 "r");
      ("T18", many, inp ~offset:2501 ~limit:100 "r");
      ("T19", many, inp ~offset:2501 ~limit:(-5) "r");
      ("T20", many, inp ~limit:2001 "r");
      ("T21", bigline, inp ~offset:1 "r");
      ("T22", bigline, inp ~offset:2 "r");
      ("T23", bigline, inp ~offset:3 "r");
      ("T24", bigline, inp ~offset:(-2) "r");
      ("T25", hugefirst, inp ~offset:1 "r");
      ("T26", hugefirst, inp ~offset:99 "r");
      ("T27", exact, inp ~offset:1 "r");
      ("T28", exact, inp ~offset:2 "r");
      ("T29", over, inp ~offset:2 "r");
      ("T30", binarylate, inp ~limit:3 "r");
      ("T31", binarylate, inp ~offset:9 "r");
      ("T32", binarylate, inp ~offset:8 ~limit:1 "r");
      ("T33", binarylate, inp ~offset:8 ~limit:0 "r");
      ("T34", tailtrim, inp ~offset:99 "r");
      ("T35", "a\n", inp ~offset:2 "r");
      ("T36", "\n", inp ~offset:1 "r");
      ("T37", lines2001, inp "r");
      ("T38", over, inp ~offset:1 ~limit:0 "r");
      ("T39", exact, inp ~offset:2 ~limit:0 "r");
      ("T40", "ab\000cd\n", inp "r");
      ("T41", "ab\000cd\n", inp ~offset:2 "r");
      ("T42", many, inp ~offset:(-2500) "r");
      ("T43", many, inp ~offset:2500 ~limit:10 "r");
      ("T44", "one\ntwo", inp ~offset:2 "r");
      ("T45", "one\ntwo", inp ~offset:3 "r");
    ]
  in
  List.iter
    (fun (id, content, input) ->
      line "%s %s" id (show_out_result (Tool_read.text_output ~resource:"R" content input)))
    cases

let section_dirpage () =
  let entries =
    [ ("b.txt", false); ("A.txt", false); ("a.txt", false); ("dir1/", true);
      ("Dir2/", true) ]
  in
  let cases =
    [
      ("D01", entries, inp "r");
      ("D02", entries, inp ~offset:2 ~limit:2 "r");
      ("D03", entries, inp ~offset:0 "r");
      ("D04", entries, inp ~offset:(-1) "r");
      ("D05", entries, inp ~limit:0 "r");
      ("D06", entries, inp ~limit:(-1) "r");
      ("D07", entries, inp ~offset:99 "r");
      ("D08", [], inp "r");
      ("D09", [ ("x", false) ], inp ~offset:2 "r");
      ("D10", entries, inp ~offset:5 ~limit:5 "r");
      ("D11", [ ("z/", true); ("a", false); ("M", false) ], inp "r");
    ]
  in
  List.iter
    (fun (id, entries, input) ->
      line "%s %s" id
        (show_out_result (Tool_read.directory_page entries input "RES")))
    cases

let section_skilladdr () =
  List.iter
    (fun v ->
      line "SKADDR %s -> %s" (esc v)
        (match Tool_read.parse_skill_address v with
         | None -> "-"
         | Some a ->
             Printf.sprintf "%s|%s|%s" (esc a.Tool_read.address_id)
               (match a.Tool_read.file with None -> "-" | Some f -> esc f)
               (esc a.Tool_read.uri)))
    [ "skill://demo"; "skill://demo/"; "skill://demo//";
      "skill://demo/docs/a.md"; "skill://demo/docs/"; "skill://";
      "skill:///"; "skill://../x"; "skill://de mo"; "skill://demo/%41.md";
      "skill://demo/a%2Fb"; "skill://demo/%2e%2e"; "skill://demo/a/../b";
      "skill://demo/a:b"; "skill://demo/1a:b"; "skill://demo/a?b";
      "skill://demo/a#b"; "skill://demo/a\\b"; "skill://demo//a";
      "skill://demo/a//b"; "http://demo"; "skill:/demo"; "skill://demo/a%2";
      "skill://demo/%zz"; "skill://.demo"; "skill://demo/.hidden";
      "skill://demo/..hidden"; "skill://demo/a%20b"; "skill://demo/%2e/a" ];
  List.iter
    (fun v ->
      line "SAFEREL %s %d" (esc v)
        (if Tool_read.is_safe_relative_path v then 1 else 0))
    [ ""; "a"; "a/b"; "/a"; "a:b"; "1a:b"; "a+b:c"; "a b"; "a%20b"; "%2e";
      "a//b"; "a/./b"; "a/../b"; "%41" ];
  List.iter
    (fun v ->
      line "DECODE %s -> %s" (esc v)
        (match Tool_read.decode_uri_component v with
         | None -> "-"
         | Some d -> esc d))
    [ ""; "%41"; "%4"; "%"; "%%41"; "%4g"; "a%42c"; "%ff"; "abc"; "%2f" ];
  List.iter
    (fun v ->
      line "SAFESEG %s %d" (esc v)
        (if Tool_read.is_safe_segment v then 1 else 0))
    [ ""; "."; ".."; "..."; "a/b"; "a\\b"; "a"; ".a" ]

let section_perm () =
  let cases =
    [
      ("P01", proj, None, None, inp "hello.txt");
      ("P02", proj, None, None, inp "../outside.txt");
      ("P03", proj, None, None, inp "../otherproj");
      ("P04", proj, None, None, inp ".");
      ("P05", proj, None, None, inp "~/homefile.txt");
      ("P06", proj, None, None, inp "abslink");
      ("P07", proj, None, None, inp "dangling");
      ("P08", proj, None, None, inp "loopa");
      ("P09", proj ^ "/sub", None, None, inp "../hello.txt");
      ("P10", fix ^ "/noproj/sub", None, None, inp "../top.txt");
      ("P11", fix ^ "/noproj/sub", Some (fix ^ "/noproj"), None, inp "../top.txt");
      ("P12", proj, None, Some (fix ^ "/otherproj"), inp "~/file.txt");
      ("P13", proj, None, None, inp "linkdir/deep.txt");
      ("P14", proj, None, None, inp (proj ^ "/hello.txt"));
      ("P15", proj, None, None, inp "caf\xc3\xa92.txt");
      ("P16", proj, None, None, inp "fifo");
      ("P17", proj, None, None, inp "missing.txt");
      ("P18", proj, None, None, inp "~");
    ]
  in
  List.iter
    (fun (id, cwd, pd, home, input) ->
      let reqs =
        Tool_read.permission_requests ~cwd ?project_directory:pd ?home input
      in
      line "%s n=%d" id (List.length reqs);
      List.iter
        (fun (req : Tool_read.permission_request) ->
          line "  REQ %s|%s|%s" (esc req.Tool_read.action)
            (String.concat "," (List.map esc req.Tool_read.resources))
            (String.concat "," (List.map esc req.Tool_read.save)))
        reqs)
    cases

let section_readwhole () =
  List.iter
    (fun (id, path) ->
      line "RW %s %s" id
        (try "OK " ^ show_str (Tool_read.read_whole path)
         with Sys_error _ -> "EXN"))
    [ ("RW1", proj ^ "/hello.txt"); ("RW2", proj ^ "/missing.txt");
      ("RW3", proj ^ "/sub"); ("RW4", proj ^ "/empty.txt") ]

let section_exec () =
  let sub = proj ^ "/sub" in
  run_exec "E01" (inp "hello.txt");
  run_exec "E02" (inp ~offset:2 "hello.txt");
  run_exec "E03" (inp ~offset:5 "hello.txt");
  run_exec "E04" (inp "empty.txt");
  run_exec "E05" (inp "nonl.txt");
  run_exec "E06" (inp "crlf.txt");
  run_exec "E07" (inp "blank.txt");
  run_exec "E08" (inp "many.txt");
  run_exec "E09" (inp ~offset:2001 "many.txt");
  run_exec "E10" (inp ~offset:2500 ~limit:10 "many.txt");
  run_exec "E11" (inp ~offset:(-3) "many.txt");
  run_exec "E12" (inp ~offset:(-3000) "many.txt");
  run_exec "E13" (inp ~offset:9999 "many.txt");
  run_exec "E14" (inp ~offset:9999 ~limit:5 "many.txt");
  run_exec "E15" (inp ~limit:0 "many.txt");
  run_exec "E16" (inp ~limit:(-1) "many.txt");
  run_exec "E17" (inp ~offset:0 "many.txt");
  run_exec "E18" (inp "bigline.txt");
  run_exec "E19" (inp ~offset:2 "bigline.txt");
  run_exec "E20" ~codemode:true (inp ~offset:2 "bigline.txt");
  run_exec "E21" (inp "hugefirst.txt");
  run_exec "E22" (inp ~offset:2 "hugefirst.txt");
  run_exec "E23" (inp ~offset:99 "hugefirst.txt");
  run_exec "E24" (inp "exact50k.txt");
  run_exec "E25" (inp ~offset:2 "exact50k.txt");
  run_exec "E26" (inp "over50k.txt");
  run_exec "E27" (inp "binary.txt");
  run_exec "E28" (inp "binarylate.txt");
  run_exec "E29" (inp ~limit:3 "binarylate.txt");
  run_exec "E30" (inp ~offset:9 ~limit:2 "binarylate.txt");
  run_exec "E31" (inp "bom.txt");
  run_exec "E32" (inp "badutf.txt");
  run_exec "E33" (inp "sub/deep.txt");
  run_exec "E34" (inp "sub");
  run_exec "E35" (inp ".");
  run_exec "E36" ~cwd:fix (inp "emptydir");
  run_exec "E37" (inp "manydir");
  run_exec "E38" (inp ~offset:2001 "manydir");
  run_exec "E39" (inp ~offset:2103 "manydir");
  run_exec "E40" (inp ~offset:(-1) "manydir");
  run_exec "E41" (inp ~offset:2 ~limit:3 "manydir");
  run_exec "E42" (inp "linkfile");
  run_exec "E43" (inp "linkdir");
  run_exec "E44" (inp "linkdir/deep.txt");
  run_exec "E45" (inp "abslink");
  run_exec "E46" ~deny:[ ("external_directory", fix ^ "/*") ] (inp "abslink");
  run_exec "E47" (inp "dangling");
  run_exec "E48" (inp "loopa");
  run_exec "E49" (inp "fifo");
  run_exec "E50" (inp "missing.txt");
  run_exec "E51" (inp "README.md");
  run_exec "E52" (inp "readm.md");
  run_exec "E53" (inp "notes2.txt");
  run_exec "E54" (inp "config2.json");
  run_exec "E55" (inp "xyzqq.txt");
  run_exec "E56" (inp "notes/deep.txt");
  run_exec "E57" (inp "nope/deep/file.txt");
  run_exec "E58" (inp "hello.txt/sub");
  run_exec "E59" (inp "cafe\xcc\x81.txt");
  run_exec "E60" (inp "a b.txt");
  run_exec "E61" (inp "it's.txt");
  run_exec "E62" (inp "cafe\xcc\x812.txt");
  run_exec "E63" ~deny:[ ("external_directory", fix ^ "/*") ]
    (inp "cafe\xcc\x812.txt");
  run_exec "E64" (inp "../outside.txt");
  run_exec "E65" ~deny:[ ("read", fix ^ "/outside.txt") ] (inp "../outside.txt");
  run_exec "E66" (inp "../otherproj/file.txt");
  run_exec "E67" (inp "../otherproj");
  run_exec "E68" (inp "sub/../hello.txt");
  run_exec "E69" (inp "./hello.txt");
  run_exec "E70" (inp (proj ^ "/hello.txt"));
  run_exec "E71" (inp "~/homefile.txt");
  run_exec "E72" (inp "~");
  run_exec "E73" (inp "~nosuch");
  run_exec "E74" ~cwd:sub ~allow:[ "ghost.txt" ] (inp "../ghost.txt");
  run_exec "E75" ~cwd:sub (inp "../ghost.txt");
  run_exec "E76" ~cwd:sub ~allow:[ "ghost.txt" ] (inp (proj ^ "/ghost.txt"));
  run_exec "E77" ~cwd:(fix ^ "/noproj/sub") (inp "../top.txt");
  run_exec "E78" ~cwd:(fix ^ "/noproj/sub")
    ~project_directory:(fix ^ "/noproj") (inp "../top.txt");
  run_exec "E79" (inp "media/png.png");
  run_exec "E80" (inp "media/jpg.jpg");
  run_exec "E81" (inp "media/gif.gif");
  run_exec "E82" (inp "media/webp.webp");
  run_exec "E83" (inp "media/doc.pdf");
  run_exec "E84" (inp "media/song.mp3");
  run_exec "E85" (inp "media/movie.mp4");
  run_exec "E86" (inp "media/wav.wav");
  run_exec "E87" (inp "media/webm.webm");
  run_exec "E88" (inp "media/bmp.bmp");
  run_exec "E89" (inp "media/fake.png");
  run_exec "E90" (inp "media/avif.avif");
  run_exec "E91" (inp "media/latepdf.pdf");
  run_exec "E92" (inp "media/bigmedia.png");
  run_exec "E93" (inp "media/exactmedia.png");
  run_exec "E94" (inp "sp ace/pic one.png");
  run_exec "E95" (inp "media/100%.png");
  run_exec "E96" (inp "media/uni-\xc3\xa9.png");
  run_exec "E97" (inp "skill://demo");
  run_exec "E98" (inp "skill://demo/docs");
  run_exec "E99" (inp "skill://demo/docs/guide.md");
  run_exec "E100" (inp "skill://demo/SKILL.md");
  run_exec "E101" (inp "skill://demo/logo.png");
  run_exec "E102" (inp "skill://demo/nope.txt");
  run_exec "E103" (inp "skill://demo/docs/nope/x.md");
  run_exec "E104" (inp "skill://demo/docs/api");
  run_exec "E105" (inp "skill://nope");
  run_exec "E106" (inp "skill://demo/%2e%2e/secret");
  run_exec "E107" ~deny:[ ("skill", "demo-skill") ] (inp "skill://demo");
  run_exec "E108" ~deny:[ ("read", "skill://demo") ] (inp "skill://demo");
  run_exec "E109" (inp "skill://big/logo.png");
  run_exec "E110" (inp ~offset:2 "skill://demo/docs/guide.md");
  run_exec "E111" (inp ~offset:(-1) "skill://demo");
  run_exec "E112" (inp "skill://bare");
  run_exec "E113" ~discover:2 (inp "hello.txt");
  run_exec "E114" ~codemode:true (inp "hugefirst.txt");
  run_exec "E115" ~codemode:true (inp "over50k.txt");
  run_exec "E116" (inp ~limit:0 "skill://demo");
  run_exec "E117" (inp "");
  run_exec "E118" (inp "sub//deep.txt");
  run_exec "E119" ~deny:[ ("read", "hello.txt") ] (inp "hello.txt");
  run_exec "E120" ~deny:[ ("external_directory", fix ^ "/*") ]
    (inp "../outside.txt");
  run_exec "E121" (inp ~offset:2501 "many.txt");
  run_exec "E122" (inp ~offset:2500 "many.txt");
  run_exec "E123" (inp ~offset:3 "bigline.txt");
  run_exec "E124" (inp ~offset:(-1) "bigline.txt");
  run_exec "E125" (inp ~offset:2 "over50k.txt");
  run_exec "E126" (inp "note");
  run_exec "E127" (inp "sub/inner");
  run_exec "E128" (inp "linkdir/inner/more.txt");
  run_exec "E129" (inp "dangling/x");
  run_exec "E130" (inp "loopa/x");
  run_exec "E131" ~home:(fix ^ "/otherproj") (inp "~/file.txt");
  run_exec "E132" (inp "media");
  run_exec "E133" (inp ~offset:1 ~limit:1 "hello.txt");
  run_exec "E134" (inp ~offset:1 ~limit:2001 "many.txt");
  run_exec "E135" ~codemode:true (inp "skill://demo/docs/big.md");
  run_exec "E136" (inp "skill://demo/docs/big.md");
  run_exec "E137" (inp ~offset:2 ~limit:1 "sub");
  run_exec "E138" (inp proj);
  run_exec "E139" (inp "..");
  run_exec "E140" ~discover:0 (inp "hello.txt");
  run_exec "E141" (inp ~offset:(-2) "bigline.txt");
  run_exec "E142" (inp "skill://demo/notes.txt");
  run_exec "E143" (inp "sub/inner/more.txt");
  run_exec "E144" (inp "manydir/d1");
  run_exec "E145" ~deny:[ ("read", "sub/deep.txt") ] (inp "sub/deep.txt");
  run_exec "E146" (inp "caf\xc3\xa9.txt");
  run_exec "E147" (inp "a\xc2\xa0b.txt");
  run_exec "E148" ~cwd:sub (inp "deep.txt");
  run_exec "E149" ~cwd:sub (inp "..");
  run_exec "E150" (inp "media/png.png")

let section_model () =
  let text_out content input =
    match Tool_read.text_output ~resource:"R" content input with
    | Ok output -> output
    | Error message -> failwith message
  in
  let many = Buffer.create 32768 in
  for i = 1 to 2500 do
    Buffer.add_string many (Printf.sprintf "line %d\n" i)
  done;
  let many = Buffer.contents many in
  let bigline = "first\n" ^ String.make 60000 'x' ^ "\nthird\n" in
  let hugefirst = String.make 60000 'y' ^ "\ntail\n" in
  let mc id path offset output =
    line "%s %s" id
      (show_str (Tool_read.to_model_content ~path ~offset output))
  in
  mc "M01" "hello.txt" None (text_out "hello\nworld\n" (inp "r"));
  mc "M02" "many.txt" (Some 9999) (text_out many (inp ~offset:9999 "r"));
  mc "M03" "bigline.txt" (Some 2) (text_out bigline (inp ~offset:2 "r"));
  mc "M04" "bigline.txt" (Some 5) (text_out bigline (inp ~offset:2 "r"));
  mc "M05" "hugefirst.txt" (Some 3) (text_out hugefirst (inp ~offset:1 "r"));
  mc "M06" "empty.txt" None (text_out "" (inp "r"));
  mc "M07" "many.txt" (Some 2001) (text_out many (inp ~offset:2001 "r"));
  mc "M08" "hello.txt" (Some 2) (text_out "hello\nworld\n" (inp ~offset:2 "r"));
  let dir_out =
    match
      Tool_read.directory_page
        [ ("a.txt", false); ("dir/", true); ("b.txt", false) ]
        (inp ~offset:2 ~limit:1 "r") "RES"
    with
    | Ok output -> output
    | Error message -> failwith message
  in
  mc "M09" "somedir" (Some 2) dir_out;
  let dir_empty =
    match Tool_read.directory_page [] (inp "r") "RES" with
    | Ok output -> output
    | Error message -> failwith message
  in
  mc "M10" "emptydir" None dir_empty;
  List.iter
    (fun (id, mime) ->
      mc id "media" None
        (Tool_read.Media { mime; name = "n"; uri = "u"; bytes = "" }))
    [ ("M11", "application/pdf"); ("M12", "audio/mpeg"); ("M13", "video/mp4");
      ("M14", "image/png"); ("M15", "text/plain") ];
  mc "M16" "crlf.txt" None (text_out "a\r\nb\r\nc\r" (inp "r"));
  mc "M17" "hello.txt" (Some 5) (text_out "hello\nworld\n" (inp ~offset:5 "r"))

let section_nohome () =
  List.iter
    (fun p ->
      line "NEXPAND %s -> %s" (esc p) (esc (Tool_read.expand_home p)))
    [ "~"; "~/a"; "~x" ];
  run_exec "N01" (inp "~/homefile.txt");
  run_exec "N02" (inp "~");
  run_exec "N03" (inp "hello.txt");
  let reqs = Tool_read.permission_requests ~cwd:proj (inp "~/homefile.txt") in
  line "N04 n=%d" (List.length reqs);
  List.iter
    (fun (req : Tool_read.permission_request) ->
      line "  REQ %s|%s|%s" (esc req.Tool_read.action)
        (String.concat "," (List.map esc req.Tool_read.resources))
        (String.concat "," (List.map esc req.Tool_read.save)))
    reqs

let () =
  match Sys.getenv_opt "HOME" with
  | None -> section_nohome ()
  | Some _ ->
      build_fixture ();
      section_const ();
      section_path ();
      section_utf8 ();
      section_similar ();
      section_text ();
      section_dirpage ();
      section_skilladdr ();
      section_perm ();
      section_readwhole ();
      section_exec ();
      section_model ()
