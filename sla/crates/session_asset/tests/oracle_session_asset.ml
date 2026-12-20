(* Oracle for session_asset: drives the real Session_asset module
   (oracle_src/session_asset.ml, a verbatim copy of
   lib/session_asset.ml, with verbatim lib/message.ml and a
   sha256-only Provider_bedrock face) and prints the canonical
   lines the SLA harness prints. Message ids/times are fixed;
   neither is rendered. *)

let esc s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string b "\\\\"
      | '|' -> Buffer.add_string b "\\p"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c when Char.code c >= 0x20 && Char.code c <= 0x7e -> Buffer.add_char b c
      | c -> Printf.bprintf b "\\x%02x" (Char.code c))
    s;
  Buffer.contents b

let hex s =
  let b = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Printf.bprintf b "%02x" (Char.code c)) s;
  Buffer.contents b

let opt_str = function None -> "-" | Some s -> esc s
let opt_int = function None -> "-" | Some n -> string_of_int n

let cands = function
  | None -> "-"
  | Some cs -> "[" ^ String.concat ";" (List.map esc cs) ^ "]"

let draft_line (d : Session_asset.draft) =
  String.concat "|"
    [
      "d";
      esc d.slot;
      string_of_int d.position;
      esc d.source;
      esc d.type_;
      esc d.mime;
      opt_str d.name;
      opt_str d.call_id;
      opt_str d.hash;
      opt_int d.bytes;
      cands d.candidates;
      opt_str d.text;
    ]

let print_drafts tag ds =
  Printf.printf "%s n=%d\n" tag (List.length ds);
  List.iter (fun d -> print_endline (draft_line d)) ds

(* ---- Message builders (fixed ids/times) ---- *)

let mk_base ?(metadata : (string * Message.json) list option = None) () =
  Message.base ~id:"m1" ?metadata ~time_created:0L ()

let mk_user ?(files = None) ?(metadata = None) () : Message.t =
  Message.User
    { base = mk_base ~metadata (); text = "hi"; files; agents = None; skills = None }

let mk_synth ?(metadata = None) text : Message.t =
  Message.Synthetic { base = mk_base ~metadata (); text; description = None }

let mk_system text : Message.t =
  Message.System { base = mk_base (); text; description = None }

let mk_idle () : Message.t =
  Message.Idle { base = mk_base (); outcome = "done"; error = None }

let mk_text text : Message.assistant_content = Message.Text { text; native = None }

let mk_reasoning text : Message.assistant_content =
  Message.Reasoning
    { text; native = None; time_created = None; time_completed = None }

let mk_tool ~id ~name ~state : Message.assistant_content =
  Message.Tool
    {
      id;
      name;
      executed = None;
      native = None;
      state;
      time_created = 0L;
      time_ran = None;
      time_completed = None;
    }

let mk_completed ~input ~content : Message.tool_state =
  Message.Completed { input; content; metadata = None }

let mk_running : Message.tool_state =
  Message.Running { input = []; metadata = []; data = None }

let mk_tfile ~uri ~mime ~name : Message.tool_content =
  Message.ToolFile { uri; mime; name }

let mk_ttext text : Message.tool_content = Message.ToolText { text }

let mk_asst ?(tc = Some 100L) content : Message.t =
  Message.Assistant
    {
      base = mk_base ();
      agent = "a";
      model = { Message.id = "m"; providerID = "p"; variant = None };
      credentialID = None;
      content;
      snapshot = None;
      finish = None;
      rawFinish = None;
      native = None;
      cost = None;
      tokens = None;
      error = None;
      retry = None;
      time_first_token = None;
      time_streamed = None;
      time_completed = tc;
    }

(* ---- JSON helpers ---- *)

let js s = Message.String s
let ji n = Message.Int n
let jobj fs = Message.Object fs
let jarr xs = Message.Array xs

let gen_meta source state = Some [ ("source", js source); ("state", js state) ]

let att_item name mime path =
  jobj [ ("name", js name); ("mime", js mime); ("path", js path) ]

let att_meta items = Some [ ("attachments", jarr items) ]

let hex64 c = String.make 64 c

(* ---- probe printers ---- *)

let p_extname s =
  Printf.printf "extname|%s|%s\n" (esc s) (esc (Session_asset.extname s))

let p_mime s =
  Printf.printf "mime|%s|%s\n" (esc s) (opt_str (Session_asset.asset_mime s))

let p_atype mime name =
  Printf.printf "atype|%s|%s|%s\n" (esc mime) (opt_str name)
    (opt_str (Session_asset.asset_type ?name mime))

let p_netpath s =
  Printf.printf "netpath|%s|%d\n" (esc s)
    (if Session_asset.network_path s then 1 else 0)

let p_windir s =
  Printf.printf "windir|%s|%d\n" (esc s)
    (if Session_asset.is_windows_directory s then 1 else 0)

let p_abs w s =
  Printf.printf "abs|%d|%s|%d\n" w (esc s)
    (if Session_asset.is_absolute ~windows:(w = 1) s then 1 else 0)

let p_resolve w dir path =
  Printf.printf "resolve|%d|%s|%s|%s\n" w (esc dir) (esc path)
    (esc (Session_asset.resolve ~windows:(w = 1) dir path))

let p_relative w from target =
  Printf.printf "relative|%d|%s|%s|%s\n" w (esc from) (esc target)
    (esc (Session_asset.relative ~windows:(w = 1) from target))

let p_pct s =
  Printf.printf "pct|%s|%s\n" (esc s)
    (match Session_asset.percent_decode s with None -> "-" | Some d -> hex d)

let p_furl s =
  Printf.printf "furl|%s|%s\n" (esc s) (opt_str (Session_asset.file_url_path s))

let p_local w uri dir =
  Printf.printf "local|%d|%s|%s|%s\n" w (esc uri) (esc dir)
    (opt_str (Session_asset.local_file ~windows:(w = 1) uri dir))

let p_b64 s =
  Printf.printf "b64|%s|%s\n" (esc s) (hex (Session_asset.base64_decode s))

let p_sha s =
  Printf.printf "sha|%s|%s\n" (esc s) (Provider_bedrock.sha256_hex s)

let p_splitcs s =
  let parts = Session_asset.split_comma_space s in
  Printf.printf "splitcs|%s|%d|%s\n" (esc s) (List.length parts)
    (String.concat ";" (List.map esc parts))

let p_findsub hay needle from =
  Printf.printf "findsub|%s|%s|%d|%d\n" (esc hay) (esc needle) from
    (match Session_asset.find_substring hay needle from with
     | None -> -1
     | Some i -> i)

let p_jsonstr fields key =
  Printf.printf "jsonstr|%s|%s\n" (esc key)
    (opt_str (Session_asset.json_string fields key))

let p_gen tag text meta = print_drafts tag (Session_asset.generated text meta)

let p_att tag w meta dir =
  print_drafts tag (Session_asset.attachments ~windows:(w = 1) meta dir)

let p_mentioned tag w texts dir home =
  let res = Session_asset.mentioned_assets ~windows:(w = 1) texts dir home in
  Printf.printf "%s texts=%d\n" tag (List.length res);
  List.iteri
    (fun ti ms ->
      Printf.printf "%s|%d|%d\n" tag ti (List.length ms);
      List.iter
        (fun (text, mime, candidates) ->
          Printf.printf "m|%s|%s|%s\n" (esc text) (esc mime)
            (cands (Some candidates)))
        ms)
    res

let p_drafts tag msg dir home =
  print_drafts tag (Session_asset.drafts_of msg dir home)

let p_extract tag msg dir home =
  print_drafts tag (Session_asset.extract ?home msg dir)

let () =
  (* ---- extname ---- *)
  p_extname "photo.png";
  p_extname "PHOTO.PNG";
  p_extname "noext";
  p_extname ".hidden";
  p_extname "a/b/c.txt";
  p_extname "a\\b\\c.txt";
  p_extname "a/b\\c.txt";
  p_extname "a\\b/c";
  p_extname "dir.with.dot/file";
  p_extname "file.tar.gz";
  p_extname "";
  p_extname "x.";
  p_extname "a/b/";
  p_extname ".png";
  p_extname "..png";
  p_extname "a..b";
  p_extname "C:\\a\\B.JPEG";
  (* ---- asset_mime ---- *)
  p_mime "x.png";
  p_mime "x.PNG";
  p_mime "x.jpg";
  p_mime "x.jpeg";
  p_mime "x.gif";
  p_mime "x.webp";
  p_mime "x.svg";
  p_mime "x.avif";
  p_mime "x.bmp";
  p_mime "x.ico";
  p_mime "x.tif";
  p_mime "x.tiff";
  p_mime "x.mp4";
  p_mime "x.webm";
  p_mime "x.mov";
  p_mime "x.m4v";
  p_mime "x.mp3";
  p_mime "x.wav";
  p_mime "x.ogg";
  p_mime "x.m4a";
  p_mime "x.flac";
  p_mime "x.aac";
  p_mime "x.pdf";
  p_mime "x.doc";
  p_mime "x.docx";
  p_mime "x.xls";
  p_mime "x.xlsx";
  p_mime "x.ppt";
  p_mime "x.pptx";
  p_mime "x.odt";
  p_mime "x.ods";
  p_mime "x.odp";
  p_mime "x.rtf";
  p_mime "x.csv";
  p_mime "x.md";
  p_mime "x.txt";
  p_mime "x.json";
  p_mime "x.zip";
  p_mime "x.html";
  p_mime "x.htm";
  p_mime "x.exe";
  p_mime "noext";
  p_mime ".png";
  p_mime "x.png ";
  p_mime "dir/x.png";
  p_mime "a.b.png";
  p_mime "x.heic";
  p_mime "x.heif";
  p_mime "x.avi";
  p_mime "x.mkv";
  p_mime "x.ogv";
  p_mime "x.aif";
  p_mime "x.caf";
  p_mime "x.oga";
  p_mime "x.opus";
  p_mime "x.weba";
  p_mime "x.epub";
  p_mime "x.key";
  p_mime "x.numbers";
  p_mime "x.pages";
  (* ---- asset_type ---- *)
  p_atype "image/png" None;
  p_atype "IMAGE/PNG" None;
  p_atype " image/png " None;
  p_atype "\timage/png\n" None;
  p_atype "\012image/png" None;
  p_atype "\011image/png" None;
  p_atype "video/mp4" None;
  p_atype "audio/mpeg" None;
  p_atype "application/pdf" None;
  p_atype "application/json" None;
  p_atype "application/zip" None;
  p_atype "application/octet-stream" None;
  p_atype "application/octet-stream" (Some "x.png");
  p_atype "application/octet-stream" (Some "x.pdf");
  p_atype "application/octet-stream" (Some "x.bin");
  p_atype "application/octet-stream" (Some "x.txt");
  p_atype "text/plain" None;
  p_atype "text/plain" (Some "x.png");
  p_atype "" None;
  p_atype "" (Some "x.png");
  p_atype "" (Some "x.zip");
  p_atype "   " (Some "x.mp4");
  p_atype "image/png; charset=binary" None;
  p_atype "application/pdf;name=x" None;
  p_atype ";image/png" None;
  p_atype ";image/png" (Some "x.gif");
  p_atype "application/rtf" None;
  p_atype "application/x-iwork-keynote-sffkey" None;
  p_atype "application/vnd.ms-excel" None;
  p_atype "application/x-unknown" None;
  p_atype "image/" None;
  p_atype "image" None;
  p_atype "application/octet-stream " (Some "x.png");
  p_atype "APPLICATION/PDF" None;
  p_atype "text/csv" None;
  p_atype "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
    None;
  p_atype "text/rtf" None;
  p_atype "application/epub+zip" None;
  p_atype "application/x-zip-compressed" None;
  p_atype "application/vnd.apple.pages" None;
  p_atype "application/vnd.apple.keynote" None;
  p_atype "video/x-msvideo" None;
  p_atype "audio/x-caf" None;
  p_atype "" (Some "x.epub");
  p_atype "application/octet-stream" (Some "x.pages");
  (* ---- network_path / is_windows_directory / is_absolute ---- *)
  p_netpath "//srv/share";
  p_netpath "\\\\srv\\share";
  p_netpath "/\\srv";
  p_netpath "\\/srv";
  p_netpath "/srv";
  p_netpath "srv";
  p_netpath "/";
  p_netpath "";
  p_netpath "//";
  p_netpath "a//b";
  p_windir "C:\\work";
  p_windir "C:/work";
  p_windir "c:\\";
  p_windir "/work";
  p_windir "\\\\srv\\share";
  p_windir "work";
  p_windir "C:";
  p_windir "1:\\x";
  p_windir "";
  p_windir "//srv/share";
  p_abs 1 "C:\\x";
  p_abs 1 "C:/x";
  p_abs 1 "\\x";
  p_abs 1 "/x";
  p_abs 1 "\\\\srv\\x";
  p_abs 1 "x\\y";
  p_abs 1 "C:x";
  p_abs 1 "";
  p_abs 0 "/x";
  p_abs 0 "x/y";
  p_abs 0 "\\x";
  p_abs 0 "";
  p_abs 0 "//srv";
  (* ---- resolve ---- *)
  p_resolve 0 "/a/b" "c.txt";
  p_resolve 0 "/a/b/" "c.txt";
  p_resolve 0 "/a/b" "/c/d.txt";
  p_resolve 0 "/a/b" "../c.txt";
  p_resolve 0 "/a/b" "../../c.txt";
  p_resolve 0 "/a/b" "../../../c.txt";
  p_resolve 0 "/a/b" "./c/./d.txt";
  p_resolve 0 "/a/b" "c//d.txt";
  p_resolve 0 "" "c.txt";
  p_resolve 0 "rel/dir" "c.txt";
  p_resolve 0 "/a/b" "";
  p_resolve 0 "/" "x.txt";
  p_resolve 0 "/a/b" "..";
  p_resolve 0 "/a/b" "../..";
  p_resolve 0 "a" "..";
  p_resolve 0 "/a/b" "c\\d.txt";
  p_resolve 0 "/a/b" ".";
  p_resolve 0 "/a" "b/../c";
  p_resolve 0 "" "/abs/x";
  p_resolve 0 "/a/b" "x/../../y";
  p_resolve 1 "C:\\work" "a\\b.txt";
  p_resolve 1 "C:\\work" "a/b.txt";
  p_resolve 1 "C:\\work" "D:\\x.txt";
  p_resolve 1 "" "C:foo";
  p_resolve 1 "C:\\work" "..\\x.txt";
  p_resolve 1 "\\\\srv\\share" "a.txt";
  p_resolve 1 "\\\\srv\\share" "..\\..\\x";
  p_resolve 1 "C:\\work" "\\rooted.txt";
  p_resolve 1 "C:\\work" "//srv/share/x";
  p_resolve 1 "C:/work" "a.txt";
  p_resolve 1 "" "C:\\x";
  p_resolve 1 "C:\\work" "";
  p_resolve 0 "/a/b" "C:\\x";
  (* ---- relative ---- *)
  p_relative 0 "/a/b" "/a/b";
  p_relative 0 "/a/b" "/a/b/c.txt";
  p_relative 0 "/a/b" "/a/c.txt";
  p_relative 0 "/a/b" "c.txt";
  p_relative 0 "/a/b" "../c.txt";
  p_relative 1 "C:\\a" "C:\\a\\b.txt";
  p_relative 1 "C:\\a" "D:\\b.txt";
  p_relative 0 "/" "/x";
  p_relative 0 "/a/b/" "/a/b";
  (* ---- percent_decode ---- *)
  p_pct "hello";
  p_pct "a%20b";
  p_pct "%41%42";
  p_pct "%4a";
  p_pct "%4A";
  p_pct "%";
  p_pct "%4";
  p_pct "%zz";
  p_pct "%4z";
  p_pct "100%";
  p_pct "%00";
  p_pct "%ff";
  p_pct "a+b";
  p_pct "%2";
  p_pct "%25";
  p_pct "";
  (* ---- file_url_path / local_file ---- *)
  p_furl "file:///a/b.txt";
  p_furl "file:/a/b.txt";
  p_furl "file:a/b.txt";
  p_furl "file://localhost/a.txt";
  p_furl "file://LOCALHOST/a.txt";
  p_furl "file://host/a.txt";
  p_furl "file:///C:/a.txt";
  p_furl "file:///c:/a.txt";
  p_furl "file:///a%20b.txt";
  p_furl "file:///a%zz.txt";
  p_furl "file:///a.txt#frag";
  p_furl "FILE:///a.txt";
  p_furl "filex:///a.txt";
  p_furl "file:////evil/share/x";
  p_furl "file://localhost";
  p_furl "file://";
  p_furl "file:";
  p_furl "http://x/a";
  p_furl "file:///a%2Fb.txt";
  p_furl "file://localhost:80/a";
  p_furl "file:///C:a.txt";
  p_furl "file:///1:/a";
  p_local 0 "file:///a/b.txt" "/x";
  p_local 0 "file:relative.txt" "/x/y";
  p_local 1 "file:///C:/a.txt" "D:\\w";
  p_local 0 "https://x/a" "/x";
  p_local 1 "file:a\\b.txt" "C:\\w";
  p_local 0 "file:///a/../b.txt" "/x";
  (* ---- base64_decode ---- *)
  p_b64 "QUJD";
  p_b64 "QQ==";
  p_b64 "QUI=";
  p_b64 "QQ";
  p_b64 "";
  p_b64 "Q Q\nJ D";
  p_b64 "Q!U@J#D";
  p_b64 "====";
  p_b64 "QUJDRA==";
  p_b64 "/w==";
  p_b64 "+w==";
  p_b64 (String.concat "" (List.init 1000 (fun _ -> "QUJD")));
  p_b64 "QQQQ";
  p_b64 "Q";
  p_b64 "QUJDREVG";
  (* ---- sha256 ---- *)
  p_sha "";
  p_sha "abc";
  p_sha "ABC";
  p_sha (String.make 1000 'a');
  p_sha "\000\255";
  (* ---- split_comma_space ---- *)
  p_splitcs "a, b, c";
  p_splitcs "a,b";
  p_splitcs "";
  p_splitcs "a, ";
  p_splitcs ", a";
  p_splitcs "a,  b";
  p_splitcs "a , b";
  p_splitcs ", ";
  (* ---- find_substring ---- *)
  p_findsub "hello" "ll" 0;
  p_findsub "hello" "ll" 3;
  p_findsub "hello" "" 0;
  p_findsub "hello" "" 5;
  p_findsub "hello" "" 6;
  p_findsub "aaaa" "aa" 1;
  p_findsub "abc" "abcd" 0;
  p_findsub "" "a" 0;
  p_findsub "abc" "c" 2;
  p_findsub "abc" "c" 3;
  (* ---- json_string ---- *)
  let f1 = [ ("a", js "1"); ("b", ji 2); ("a", js "2") ] in
  p_jsonstr f1 "a";
  p_jsonstr f1 "b";
  p_jsonstr f1 "c";
  let f2 = [ ("b", js "x"); ("b", ji 3) ] in
  p_jsonstr f2 "b";
  let f3 = [ ("a", jarr []); ("a", js "y") ] in
  p_jsonstr f3 "a";
  p_jsonstr [] "a";
  (* ---- generated ---- *)
  let gm = gen_meta "generate_image" "completed" in
  let gv = gen_meta "generate_video" "completed" in
  p_gen "gen1" "Saved 1 image: /tmp/a.png (gpt-image-1)." gm;
  p_gen "gen2" "Saved 2 images: /tmp/a.png, /tmp/b.jpg (model)." gm;
  p_gen "gen3" "Saved 1 image: relative.png (m)." gm;
  p_gen "gen4" "Saved 1 image: /tmp/a.bin (m)." gm;
  p_gen "gen5" "Saved 1 image: /tmp/a.pdf (m)." gm;
  p_gen "gen6" "Saved 1 image: /tmp/a.mp4 (m)." gm;
  p_gen "gen7" "Saved 1 video: /tmp/v.mp4." gv;
  p_gen "gen8" "Saved 1 video: /tmp/v.mp4" gv;
  p_gen "gen9" "Saved 1 video: /tmp/v.mov.\nDone" gv;
  p_gen "gen10" "Saved 1 image: /tmp/a.png (m); stopped at 3" gm;
  p_gen "gen11" "Saved 1 image: /tmp/a.png (m) extra" gm;
  p_gen "gen12" "Saved 1 image: /tmp/a (x).png (m)." gm;
  p_gen "gen13" "Saved 1 image: C:\\pics\\a.png (m)." gm;
  p_gen "gen14" "Saved 1 image: /tmp/a.png (m)." None;
  p_gen "gen15" "Saved 1 image: /tmp/a.png (m)."
    (gen_meta "generate_image" "pending");
  p_gen "gen16" "Saved 1 image: /tmp/a.png (m)." (gen_meta "other" "completed");
  p_gen "gen17" "Saved 1 image: /tmp/a.png (m)."
    (gen_meta "experimental_image_generate" "completed");
  p_gen "gen18" "No saved here" gm;
  p_gen "gen19" "Saved image: /tmp/a.png (m)." gm;
  p_gen "gen20" "Saved 1 video: /tmp/v.mp4.\n" gv;
  p_gen "gen21" "Saved 2 images: /tmp/a.png, rel.png, /tmp/b.gif (m)." gm;
  p_gen "gen22" "Saved 1 image: /tmp/a.png (m).\nMore text" gm;
  p_gen "gen23" "Saved 1 image: /tmp/a.png (m" gm;
  p_gen "gen24" "Saved 1 image: /tmp/a.png" gm;
  p_gen "gen25" "Saved 1 video: /tmp/a.png (m)." gv;
  p_gen "gen26" "Saved 1 image: /tmp/a.png, /tmp/b.png (m).\n" gm;
  p_gen "gen27" "Saved 1 image: /tmp/a.zip (m)." gm;
  p_gen "gen28" "Saved 1 video: /tmp/v.mp3." gv;
  (* ---- attachments ---- *)
  p_att "att1" 0 (att_meta [ att_item "a.png" "image/png" "a.png" ]) "/work";
  p_att "att2" 0
    (att_meta [ att_item "doc.pdf" "application/pdf" "docs/doc.pdf" ]) "/work";
  p_att "att3" 0 (att_meta [ att_item "notes.txt" "text/plain" "notes.txt" ])
    "/work";
  p_att "att4" 0 (att_meta [ att_item "notes.rtf" "text/plain" "notes.rtf" ])
    "/work";
  p_att "att5" 0 (att_meta [ att_item "icon.svg" "text/plain" "icon.svg" ])
    "/work";
  p_att "att6" 0 (att_meta [ att_item "pic.png" "text/plain" "pic.png" ])
    "/work";
  p_att "att7" 0
    (att_meta
       [
         att_item "a.png" "image/png" "a.png";
         js "junk";
         att_item "b.jpg" "image/jpeg" "b.jpg";
       ])
    "/work";
  p_att "att8" 0 None "/work";
  p_att "att9" 0 (Some [ ("attachments", js "x") ]) "/work";
  p_att "att10" 0
    (att_meta [ jobj [ ("name", js "a.png"); ("mime", js "image/png") ] ])
    "/work";
  p_att "att11" 0
    (att_meta
       [
         jobj
           [ ("name", js "a.png"); ("mime", ji 3); ("path", js "a.png") ];
       ])
    "/work";
  p_att "att12" 1 (att_meta [ att_item "a.png" "image/png" "sub\\a.png" ])
    "C:\\work";
  p_att "att13" 0
    (att_meta [ att_item "a.png" "application/octet-stream" "a.png" ]) "/work";
  p_att "att14" 0
    (att_meta [ att_item "a.bin" "application/octet-stream" "a.bin" ]) "/work";
  p_att "att15" 0
    (Some
       [
         ("attachments", jarr [ att_item "a.png" "image/png" "a.png" ]);
         ("attachments", jarr []);
       ])
    "/work";
  p_att "att16" 0 (att_meta [ att_item "a.png" "IMAGE/PNG" "a.png" ]) "/work";
  p_att "att17" 0 (att_meta [ att_item "a.png" " image/png ; x" "a.png" ])
    "/work";
  (* ---- mentioned_assets ---- *)
  p_mentioned "men1" 0 [ "see /tmp/a.png please" ] "/work" None;
  p_mentioned "men2" 0 [ "see a.png and b.jpg" ] "/work" None;
  p_mentioned "men3" 0 [ "`code/a.png`" ] "/work" None;
  p_mentioned "men4" 0 [ "(a.png)" ] "/work" None;
  p_mentioned "men5" 0 [ "a.png." ] "/work" None;
  p_mentioned "men6" 0 [ "a.png, b.jpg;" ] "/work" None;
  p_mentioned "men7" 0 [ "a.png a.png" ] "/work" None;
  p_mentioned "men8" 0 [ "@a.png" ] "/work" None;
  p_mentioned "men9" 0 [ "-a.png" ] "/work" None;
  p_mentioned "men10" 0 [ "*.png" ] "/work" None;
  p_mentioned "men11" 0 [ "a?.png" ] "/work" None;
  p_mentioned "men12" 0 [ "http://x/a.png" ] "/work" None;
  p_mentioned "men13" 0 [ "file:///tmp/a.png" ] "/work" None;
  p_mentioned "men14" 0 [ "~/a.png" ] "/work" (Some "/home/u");
  p_mentioned "men15" 0 [ "~/a.png" ] "/work" None;
  p_mentioned "men16" 0 [ "//srv/a.png" ] "/work" None;
  p_mentioned "men17" 0 [ "no assets here" ] "/work" None;
  p_mentioned "men18" 0 [ "a.txt b.png" ] "/work" None;
  p_mentioned "men19" 1 [ "C:\\pics\\a.png" ] "C:\\work" None;
  p_mentioned "men20" 0 [ "C:\\pics\\a.png" ] "/work" None;
  p_mentioned "men21" 0 [ "\"a.png\"" ] "/work" None;
  p_mentioned "men22" 0 [ "'a.png'" ] "/work" None;
  p_mentioned "men23" 0 [ "<a.png>" ] "/work" None;
  p_mentioned "men24" 0 [ "[a.png]" ] "/work" None;
  p_mentioned "men25" 0 [ "a.png\nb.jpg" ] "/work" None;
  p_mentioned "men26" 0 [ "`a.png b.jpg`" ] "/work" None;
  p_mentioned "men27" 0 [ "a.png!" ] "/work" None;
  p_mentioned "men28" 0 [ "a.png..." ] "/work" None;
  p_mentioned "men29" 0 [ "x=a.png" ] "/work" None;
  p_mentioned "men30" 0 [ "a.png\rb.jpg" ] "/work" None;
  p_mentioned "men31" 0 [ "see a.PNG" ] "/work" None;
  p_mentioned "men32" 0 [ "a.png"; "b.jpg" ] "/work" None;
  p_mentioned "men33" 0 [ "file://host/a.png" ] "/work" None;
  p_mentioned "men34" 0 [ "a:b.png" ] "/work" None;
  p_mentioned "men35" 0 [ "1:a.png" ] "/work" None;
  p_mentioned "men36" 0 [ "./a.png" ] "/work" None;
  p_mentioned "men37" 0 [ "../a.png" ] "/work" None;
  p_mentioned "men38" 0 [ "a.png?x=1" ] "/work" None;
  p_mentioned "men39" 0 [ "`unclosed a.png" ] "/work" None;
  p_mentioned "men40" 0 [ "``a.png``" ] "/work" None;
  (* ---- drafts_of ---- *)
  let home = Some "/home/u" in
  let ufile fields = jobj fields in
  let png_file =
    ufile
      [
        ("mime", js "image/png"); ("name", js "a.png"); ("data", js "QUJD");
      ]
  in
  p_drafts "q1" (mk_user ()) "/work" home;
  p_drafts "q2" (mk_user ~files:(Some [ png_file ]) ()) "/work" home;
  p_drafts "q3"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "image/png");
                  ("name", js "a.png");
                  ( "source",
                    jobj
                      [
                        ("type", js "uri"); ("uri", js "file:///tmp/a.png");
                      ] );
                ];
            ])
       ())
    "/work" home;
  p_drafts "q4"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [ ("mime", js "image/png"); ("uri", js "media:abcdef") ];
            ])
       ())
    "/work" home;
  p_drafts "q5"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "image/png");
                  ("uri", js "media:");
                  ("data", js "QUJD");
                ];
            ])
       ())
    "/work" home;
  p_drafts "q6"
    (mk_user
       ~files:
         (Some [ ufile [ ("mime", js "image/png"); ("data", js "QQ==") ] ])
       ())
    "/work" home;
  p_drafts "q7"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "text/plain");
                  ("name", js "a.txt");
                  ("data", js "QUJD");
                ];
            ])
       ())
    "/work" home;
  p_drafts "q8"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "application/octet-stream");
                  ("name", js "a.png");
                  ("data", js "QUJD");
                ];
            ])
       ())
    "/work" home;
  p_drafts "q9" (mk_user ~files:(Some [ js "junk"; png_file ]) ()) "/work" home;
  p_drafts "q10"
    (mk_user ~files:(Some [ ufile [ ("mime", ji 3) ] ]) ()) "/work" home;
  p_drafts "q11"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "image/png");
                  ( "source",
                    jobj
                      [
                        ("type", js "other"); ("uri", js "file:///tmp/a.png");
                      ] );
                ];
            ])
       ())
    "/work" home;
  p_drafts "q12"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "image/png");
                  ( "source",
                    jobj
                      [ ("type", js "uri"); ("uri", js "https://x/a.png") ] );
                ];
            ])
       ())
    "/work" home;
  p_drafts "q13"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "image/png");
                  ("uri", js "media:xyz");
                  ("data", js "QUJD");
                ];
            ])
       ())
    "/work" home;
  p_drafts "q14"
    (mk_user ~files:(Some [ png_file ])
       ~metadata:(att_meta [ att_item "b.jpg" "image/jpeg" "b.jpg" ])
       ())
    "/work" home;
  p_drafts "q15" (mk_user ~files:(Some []) ()) "/work" home;
  p_drafts "q16"
    (mk_synth ~metadata:gm "Saved 1 image: /tmp/a.png (m).") "/work" home;
  p_drafts "q17" (mk_synth "Saved 1 image: /tmp/a.png (m).") "/work" home;
  p_drafts "q18" (mk_asst [ mk_text "see a.png" ]) "/work" home;
  p_drafts "q19" (mk_asst ~tc:None [ mk_text "see a.png" ]) "/work" home;
  p_drafts "q20"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/a.png") ]
                ~content:
                  [
                    mk_tfile ~uri:("media:" ^ hex64 'a') ~mime:"image/png"
                      ~name:(Some "a.png");
                  ]);
       ])
    "/work" home;
  p_drafts "q21"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/doc.pdf") ]
                ~content:[ mk_ttext "x" ]);
       ])
    "/work" home;
  p_drafts "q22"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/a.png") ]
                ~content:[ mk_ttext "x" ]);
       ])
    "/work" home;
  p_drafts "q23"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"write"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/a.png") ] ~content:[]);
       ])
    "/work" home;
  p_drafts "q24"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"write"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/b.png") ]
                ~content:
                  [
                    mk_tfile ~uri:"data:image/png;base64,QUJD"
                      ~mime:"image/png" ~name:(Some "a.png");
                  ]);
       ])
    "/work" home;
  p_drafts "q25"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"generate_image"
           ~state:
             (mk_completed ~input:[]
                ~content:
                  [
                    mk_tfile ~uri:"data:image/png;base64,QUJD"
                      ~mime:"image/png" ~name:None;
                  ]);
       ])
    "/work" home;
  p_drafts "q26"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/a.png") ]
                ~content:
                  [
                    mk_tfile ~uri:"file:///tmp/a.png" ~mime:"image/png"
                      ~name:(Some "a.png");
                  ]);
       ])
    "/work" home;
  p_drafts "q27"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/doc.pdf") ]
                ~content:
                  [
                    mk_tfile ~uri:"https://x/a.png" ~mime:"image/png"
                      ~name:(Some "a.png");
                  ]);
       ])
    "/work" home;
  p_drafts "q28"
    (mk_asst [ mk_tool ~id:"t1" ~name:"read" ~state:mk_running ]) "/work" home;
  p_drafts "q29"
    (mk_asst
       [
         mk_text "a.png";
         mk_tool ~id:"t1" ~name:"write"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/w.png") ] ~content:[]);
         mk_text "b.jpg";
       ])
    "/work" home;
  p_drafts "q30"
    (mk_asst [ mk_reasoning "a.png"; mk_text "b.jpg" ]) "/work" home;
  p_drafts "q31"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"write"
           ~state:
             (mk_completed ~input:[ ("filePath", js "/work/a.png") ]
                ~content:[]);
       ])
    "/work" home;
  p_drafts "q32"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"write"
           ~state:
             (mk_completed ~input:[ ("file_path", js "/work/a.png") ]
                ~content:[]);
       ])
    "/work" home;
  p_drafts "q33"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"write"
           ~state:
             (mk_completed
                ~input:[ ("path", ji 1); ("filePath", js "/work/a.png") ]
                ~content:[]);
       ])
    "/work" home;
  p_drafts "q34"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "~/doc.pdf") ] ~content:[]);
       ])
    "/work" home;
  p_drafts "q35"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "https://x/doc.pdf") ]
                ~content:[]);
       ])
    "/work" home;
  p_drafts "q36"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "C:\\doc.pdf") ] ~content:[]);
       ])
    "/work" home;
  p_drafts "q37"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "C:\\doc.pdf") ] ~content:[]);
       ])
    "C:\\work" home;
  p_drafts "q38"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/doc.pdf") ]
                ~content:
                  [
                    mk_tfile ~uri:("media:" ^ hex64 'A') ~mime:"image/png"
                      ~name:(Some "a.png");
                  ]);
       ])
    "/work" home;
  p_drafts "q39"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"write"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/a.png") ]
                ~content:
                  [
                    mk_tfile ~uri:("media:" ^ String.make 63 'a')
                      ~mime:"image/png" ~name:(Some "a.png");
                  ]);
       ])
    "/work" home;
  p_drafts "q40"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"generate_image"
           ~state:
             (mk_completed ~input:[]
                ~content:
                  [
                    mk_tfile ~uri:"DATA:image/png;base64,QUJD"
                      ~mime:"image/png" ~name:None;
                  ]);
       ])
    "/work" home;
  p_drafts "q41"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"generate_image"
           ~state:
             (mk_completed ~input:[]
                ~content:
                  [
                    mk_tfile ~uri:"x;base64,QUJD" ~mime:"image/png" ~name:None;
                  ]);
       ])
    "/work" home;
  p_drafts "q42"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"generate_image"
           ~state:
             (mk_completed ~input:[]
                ~content:
                  [
                    mk_tfile ~uri:"data:text/plain;base64,QQ=="
                      ~mime:"text/plain" ~name:(Some "a.txt");
                  ]);
       ])
    "/work" home;
  p_drafts "q43" (mk_asst []) "/work" home;
  p_drafts "q44" (mk_system "a.png") "/work" home;
  p_drafts "q45" (mk_idle ()) "/work" home;
  p_drafts "q46"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "image/png");
                  ("name", js "a.png");
                  ( "data",
                    js (String.concat "" (List.init 1000 (fun _ -> "QUJD"))) );
                ];
            ])
       ())
    "/work" home;
  p_drafts "q47"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "image/png"); ("name", js "a.png"); ("data", js "");
                ];
            ])
       ())
    "/work" home;
  p_drafts "q48"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "https://x/a.png") ]
                ~content:
                  [
                    mk_tfile ~uri:("media:" ^ hex64 'b') ~mime:"image/png"
                      ~name:(Some "a.png");
                  ]);
       ])
    "/work" home;
  p_drafts "q49"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"write"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/a.png") ] ~content:[]);
         mk_tool ~id:"t2" ~name:"write"
           ~state:
             (mk_completed ~input:[ ("path", js "/work/b.jpg") ] ~content:[]);
       ])
    "/work" home;
  p_drafts "q50"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"experimental_video_generate"
           ~state:
             (mk_completed ~input:[]
                ~content:
                  [
                    mk_tfile ~uri:"data:video/mp4;base64,QUJD" ~mime:"video/mp4"
                      ~name:None;
                  ]);
       ])
    "/work" home;
  p_drafts "q51"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "image/png");
                  ( "source",
                    jobj
                      [ ("type", js "uri"); ("uri", js "file:relative.png") ] );
                ];
            ])
       ())
    "/work" home;
  p_drafts "q52"
    (mk_synth ~metadata:gv "Saved 1 video: /tmp/v.mp4.") "/work" home;
  (* ---- extract ---- *)
  p_extract "r1" (mk_user ~files:(Some [ png_file ]) ()) "/work" home;
  p_extract "r2"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "image/png");
                  ("name", js "a.png");
                  ( "source",
                    jobj
                      [
                        ("type", js "uri"); ("uri", js "file:///tmp/a.png");
                      ] );
                ];
            ])
       ())
    "/work" home;
  p_extract "r3"
    (mk_synth ~metadata:gm "Saved 1 image: /tmp/a.png (m).") "/work" home;
  p_extract "r4"
    (mk_user
       ~metadata:
         (att_meta [ att_item "a.png" "image/png" "\\\\evil\\share\\a.png" ])
       ())
    "\\\\srv\\share" None;
  p_extract "r5"
    (mk_user
       ~metadata:(att_meta [ att_item "a.png" "image/png" "sub\\a.png" ])
       ())
    "\\\\srv\\share" None;
  p_extract "r6"
    (mk_asst
       [
         mk_tool ~id:"t1" ~name:"read"
           ~state:
             (mk_completed ~input:[ ("path", js "\\\\evil\\share\\doc.pdf") ]
                ~content:
                  [
                    mk_tfile ~uri:("media:" ^ hex64 'c') ~mime:"image/png"
                      ~name:(Some "a.png");
                  ]);
       ])
    "\\\\srv\\share" None;
  p_extract "r7" (mk_asst [ mk_text "a.png" ]) "\\\\srv\\share" None;
  p_extract "r8"
    (mk_user
       ~files:
         (Some
            [
              ufile
                [
                  ("mime", js "image/png");
                  ( "source",
                    jobj
                      [
                        ("type", js "other"); ("uri", js "file:///tmp/a.png");
                      ] );
                ];
            ])
       ())
    "/work" home;
  p_extract "r9"
    (mk_user
       ~metadata:(att_meta [ att_item "a.png" "image/png" "/etc/a.png" ])
       ())
    "/work" home;
  p_extract "r10"
    (mk_user
       ~metadata:(att_meta [ att_item "a.png" "image/png" "D:\\a.png" ])
       ())
    "C:\\work" home;
  print_endline "done"
