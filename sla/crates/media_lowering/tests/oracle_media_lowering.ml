(* Differential oracle for media_lowering: runs the real
   lib/media_lowering.ml (oracle_src copy) over the case list
   mirrored in media_lowering_harness.sla and prints one escaped
   line per observation. *)

module Ml = Media_lowering
module Media = Ai_core.Media

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code < 32 || code > 126 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" code)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let opt = function None -> "-" | Some s -> esc s
let bool_s b = if b then "1" else "0"

let rec show_json = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> "i" ^ string_of_int i
  | Message.Float f -> Printf.sprintf "f%016Lx" (Int64.bits_of_float f)
  | Message.String s -> "s:" ^ esc s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map show_json items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ show_json v) fields)
      ^ "}"

let opt_json = function None -> "-" | Some j -> show_json j

let show_asset (asset : Media.asset) =
  let kind, data, provider, src_mt, expires =
    match asset.source with
    | Media.Bytes r -> ("bytes", r.data, "", Some r.media_type, None)
    | Media.Base64 r -> ("base64", r.data, "", Some r.media_type, None)
    | Media.Url r -> ("url", r.url, "", r.media_type, r.expires_at)
    | Media.Ref r -> ("ref", r.id, r.provider, r.media_type, None)
  in
  String.concat ":"
    [
      kind;
      esc data;
      opt src_mt;
      esc provider;
      (match expires with
       | None -> "-"
       | Some f -> Printf.sprintf "%016Lx" (Int64.bits_of_float f));
      esc asset.media_type;
    ]

let show_part = function
  | Ai_core.Content_part.Text text -> "T:" ^ esc text
  | Ai_core.Content_part.Media { asset; filename; native } ->
      "M:" ^ show_asset asset ^ "|" ^ opt filename ^ "|" ^ opt_json native

let show_parts parts = String.concat "\n" (List.map show_part parts)

let show_attachment (a : Ml.attachment) =
  String.concat "|"
    [
      esc a.data;
      esc a.mime;
      opt a.source_uri;
      bool_s a.source_inline;
      opt a.stored_hash;
      opt a.name;
      opt a.description;
      opt a.mention_text;
      opt_json a.native;
    ]

let show_tool_content = function
  | Message.ToolText { text } -> "T:" ^ esc text
  | Message.ToolFile { uri; mime; name } ->
      "F:" ^ esc uri ^ "|" ^ esc mime ^ "|" ^ opt name

let show_message = function
  | Message.User { text; files; skills; _ } ->
      "user:" ^ esc text ^ "|"
      ^ (match files with
         | None -> "-"
         | Some fs -> "[" ^ String.concat "," (List.map show_json fs) ^ "]")
      ^ "|"
      ^ (match skills with
         | None -> "-"
         | Some ss -> "[" ^ String.concat "," (List.map show_json ss) ^ "]")
  | Message.Assistant { content; _ } ->
      "assistant:"
      ^ String.concat ","
          (List.map
             (function
               | Message.Tool { state; _ } -> (
                   match state with
                   | Message.Streaming _ -> "tool:streaming"
                   | Message.Running _ -> "tool:running"
                   | Message.Completed { content; _ } ->
                       "tool:completed:["
                       ^ String.concat "," (List.map show_tool_content content)
                       ^ "]"
                   | Message.Error { content; _ } ->
                       "tool:error:"
                       ^ (match content with
                          | None -> "-"
                          | Some cs ->
                              "["
                              ^ String.concat ","
                                  (List.map show_tool_content cs)
                              ^ "]"))
               | _ -> "other")
             content)
  | _ -> "other"

let show_update = function
  | Ml.Keep -> "keep"
  | Ml.Replace_text text -> "replace:" ^ esc text
  | Ml.Repair_mime mime -> "repair:" ^ esc mime

let line s = print_endline s

let hash64 = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
let hash64b = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

let obj fields = Message.Object fields
let str s = Message.String s

(* Stored-blob files for the attachment_paths cases: the runner
   passes ML_BLOB_DIR; the harness injects the same contents as
   path facts. *)
let blob_dir =
  match Sys.getenv_opt "ML_BLOB_DIR" with Some d -> d | None -> "/nonexistent"

let paths =
  [
    (hash64, blob_dir ^ "/blob1");
    (hash64b, blob_dir ^ "/missing-blob");
  ]

(* Literal saved paths for attachment_content cases (no file
   read is involved there, so both sides print the same text). *)
let saved_paths = [ (hash64, "/blobs/blob1"); (hash64b, "/blobs/missing-blob") ]

let attachment_case label ?paths json =
  match Ml.attachment_of_json ?paths json with
  | None -> line ("A " ^ label ^ " none")
  | Some a -> line ("A " ^ label ^ " " ^ show_attachment a)

let () =
  (* ---- attachment_of_json ---- *)
  attachment_case "full"
    (obj
       [
         ("data", str "aGVsbG8=");
         ("mime", str "image/png");
         ("name", str "pic.png");
         ("description", str "a pic");
         ("source", obj [ ("type", str "inline"); ("uri", str "file:///tmp/pic.png") ]);
         ("mention", obj [ ("text", str "@pic.png") ]);
         ("native", obj [ ("openai", obj [ ("detail", str "high") ]) ]);
       ]);
  attachment_case "minimal"
    (obj [ ("data", str "AAAA"); ("mime", str "text/plain") ]);
  attachment_case "no-data" (obj [ ("mime", str "image/png") ]);
  attachment_case "no-mime" (obj [ ("data", str "AAAA") ]);
  attachment_case "data-nonstring"
    (obj [ ("data", Message.Int 3); ("mime", str "image/png") ]);
  attachment_case "mime-nonstring"
    (obj [ ("data", str "AAAA"); ("mime", Message.Bool true) ]);
  attachment_case "non-object" (str "hello");
  attachment_case "array" (Message.Array [ str "x" ]);
  attachment_case "null" Message.Null;
  attachment_case "source-uri-type"
    (obj
       [
         ("data", str "AAAA");
         ("mime", str "image/png");
         ("source", obj [ ("type", str "uri"); ("uri", str "https://x/y.png") ]);
       ]);
  attachment_case "source-nonobject"
    (obj
       [
         ("data", str "AAAA");
         ("mime", str "image/png");
         ("source", str "inline");
       ]);
  attachment_case "source-empty"
    (obj
       [ ("data", str "AAAA"); ("mime", str "image/png"); ("source", obj []) ]);
  attachment_case "mention-nonobject"
    (obj
       [
         ("data", str "AAAA");
         ("mime", str "image/png");
         ("mention", str "@x");
       ]);
  attachment_case "mention-no-text"
    (obj
       [
         ("data", str "AAAA");
         ("mime", str "image/png");
         ("mention", obj [ ("other", str "x") ]);
       ]);
  attachment_case "dup-keys"
    (obj
       [
         ("data", str "AAAA");
         ("data", str "BBBB");
         ("mime", str "image/png");
         ("mime", str "image/gif");
         ("name", str "first");
         ("name", str "second");
       ]);
  attachment_case "native-null"
    (obj
       [ ("data", str "AAAA"); ("mime", str "image/png"); ("native", Message.Null) ]);
  attachment_case "stored-with-data"
    (obj
       [
         ("uri", str ("media:" ^ hash64));
         ("data", str "AAAA");
         ("mime", str "image/png");
       ]);
  attachment_case "stored-hydrate" ~paths
    (obj
       [
         ("uri", str ("media:" ^ hash64));
         ("mime", str "image/png");
         ("name", str "stored.png");
       ]);
  attachment_case "stored-missing-blob" ~paths
    (obj
       [
         ("uri", str ("media:" ^ hash64b));
         ("mime", str "image/png");
         ("name", str "gone.png");
       ]);
  attachment_case "stored-no-paths"
    (obj
       [
         ("uri", str ("media:" ^ hash64));
         ("mime", str "application/pdf");
       ]);
  attachment_case "stored-not-in-paths" ~paths:[]
    (obj
       [
         ("uri", str ("media:" ^ hash64));
         ("mime", str "image/gif");
         ("mention", obj [ ("text", str "@g.gif") ]);
         ("description", str "desc");
         ("native", Message.Int 7);
       ]);
  attachment_case "stored-uppercase-hash" ~paths
    (obj
       [
         ("uri", str "media:0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF");
         ("mime", str "image/png");
       ]);
  attachment_case "stored-short-hash" ~paths
    (obj [ ("uri", str "media:abc123"); ("mime", str "image/png") ]);
  attachment_case "stored-long-hash" ~paths
    (obj [ ("uri", str ("media:" ^ hash64 ^ "a")); ("mime", str "image/png") ]);
  attachment_case "stored-empty-suffix" ~paths
    (obj [ ("uri", str "media:"); ("mime", str "image/png") ]);
  attachment_case "uri-nonstring"
    (obj
       [
         ("uri", Message.Int 1);
         ("data", str "AAAA");
         ("mime", str "image/png");
       ]);
  (* attachments_of_files / stored_hashes *)
  let files =
    [
      obj [ ("data", str "AAAA"); ("mime", str "image/png") ];
      obj [ ("mime", str "image/png") ];
      str "junk";
      obj [ ("uri", str ("media:" ^ hash64)); ("mime", str "image/png") ];
    ]
  in
  line
    ("AF some "
    ^ String.concat "\n"
        (List.map show_attachment (Ml.attachments_of_files (Some files))));
  line
    ("AF paths "
    ^ String.concat "\n"
        (List.map show_attachment (Ml.attachments_of_files ~paths (Some files))));
  line
    ("AF none "
    ^ string_of_int (List.length (Ml.attachments_of_files None)));
  line ("AF empty " ^ string_of_int (List.length (Ml.attachments_of_files (Some []))));
  let history =
    [
      Message.user ~files:[
        
          obj [ ("uri", str ("media:" ^ hash64)) ];
          obj [ ("uri", str "media:nope") ];
          str "x";
          obj [ ("uri", str ("media:" ^ hash64b)) ];
        ]
        "hi";
      Message.system "sys";
      Message.user "no files";
      Message.user
        ~files:[ obj [ ("uri", str ("media:" ^ hash64)) ] ]
        "again";
    ]
  in
  line ("SH " ^ String.concat "," (Ml.stored_hashes history));
  line ("SH empty " ^ string_of_int (List.length (Ml.stored_hashes [])))

let mk_att ?(data = "aGVsbG8=") ?(mime = "image/png") ?source_uri
    ?(source_inline = false) ?stored_hash ?name ?description ?mention_text
    ?native () : Ml.attachment =
  {
    data;
    mime;
    source_uri;
    source_inline;
    stored_hash;
    name;
    description;
    mention_text;
    native;
  }

let () =
  (* ---- predicates / decode ---- *)
  let mimes =
    [
      "image/png"; "image/jpeg"; "image/gif"; "image/webp"; "image/bmp";
      "application/pdf"; "audio/wav"; "video/mp4"; "audio/x-custom";
      "text/plain"; "application/x-directory"; "application/zip"; "";
      "IMAGE/PNG";
    ]
  in
  List.iter
    (fun mime ->
      let a = mk_att ~mime () in
      line
        (Printf.sprintf "PRED %s media=%s inline=%s" (esc mime)
           (bool_s (Ml.is_media_attachment a))
           (bool_s (Ml.can_inline a))))
    mimes;
  List.iter
    (fun data -> line ("DEC " ^ esc data ^ " -> " ^ esc (Ml.decode_text data)))
    [ "aGVsbG8="; "aGVsbG8"; "####"; ""; "YWI="; "YQ=="; "YQ"; "aGVs bG8=" ];
  (* ---- attachment_location ---- *)
  List.iter
    (fun uri ->
      line
        ("LOC " ^ esc uri ^ " -> "
        ^ opt (Ml.attachment_location (mk_att ~source_uri:uri ()))))
    [
      "file:///tmp/a%20b.png";
      "file://localhost/tmp/x.png";
      "file://LOCALHOST/tmp/x.png";
      "FILE:///tmp/x.png";
      "file://example.com/tmp/x.png";
      "file:relative/path.png";
      "file://";
      "file:///";
      "file:/tmp/x.png";
      "https://x/y.png";
      "file:///tmp/%zz%2%41%4";
      "file:///tmp/%2fetc%5cwin";
      "file://localhost";
      "file://localhost/";
      "file://localhos/tmp";
      "file://a/b";
    ];
  line ("LOC none -> " ^ opt (Ml.attachment_location (mk_att ())));
  (* ---- text / directory attachment ---- *)
  let show1 label part = line (label ^ " " ^ show_part part) in
  show1 "TA name"
    (Ml.text_attachment
       (mk_att ~mime:"text/plain" ~name:"notes.txt" ~description:"desc" ()));
  show1 "TA uri"
    (Ml.text_attachment
       (mk_att ~mime:"text/plain" ~source_uri:"file:///tmp/notes.txt" ()));
  show1 "TA inline" (Ml.text_attachment (mk_att ~mime:"text/plain" ()));
  show1 "TA empty-data"
    (Ml.text_attachment (mk_att ~mime:"text/plain" ~data:"" ~name:"e.txt" ()));
  show1 "DA location"
    (Ml.directory_attachment
       (mk_att ~mime:"application/x-directory" ~source_uri:"file:///tmp/dir%20one"
          ~description:"d" ~data:"bGluZTEKbGluZTI=" ()));
  show1 "DA name"
    (Ml.directory_attachment
       (mk_att ~mime:"application/x-directory" ~name:"mydir" ~data:"" ()));
  show1 "DA uri"
    (Ml.directory_attachment
       (mk_att ~mime:"application/x-directory" ~source_uri:"https://x/dir" ()));
  show1 "DA bare"
    (Ml.directory_attachment (mk_att ~mime:"application/x-directory" ~data:"" ()));
  (* ---- media_label ---- *)
  let label_case label att all =
    line
      ("ML " ^ label ^ " all=" ^ bool_s all ^ " -> "
      ^ opt (Ml.media_label att all))
  in
  label_case "not-inline" (mk_att ~name:"a.png" ~mention_text:"@a.png" ()) true;
  label_case "mention-same"
    (mk_att ~source_inline:true ~name:"a.png" ~mention_text:"@a.png" ()) false;
  label_case "mention-path-same"
    (mk_att ~source_inline:true ~name:"dir/a.png" ~mention_text:"@a.png" ())
    false;
  label_case "mention-diff"
    (mk_att ~source_inline:true ~name:"b.png" ~mention_text:"@a.png" ()) false;
  label_case "mention-no-name"
    (mk_att ~source_inline:true ~mention_text:"@a.png" ()) false;
  label_case "mention-at-only"
    (mk_att ~source_inline:true ~name:"a.png" ~mention_text:"@" ()) false;
  label_case "mention-no-at-all"
    (mk_att ~source_inline:true ~name:"a.png" ~mention_text:"a.png" ()) true;
  label_case "mention-no-at"
    (mk_att ~source_inline:true ~name:"a.png" ~mention_text:"a.png" ()) false;
  label_case "mention-plain-no-name"
    (mk_att ~source_inline:true ~mention_text:"hello" ()) true;
  label_case "name-only-all" (mk_att ~source_inline:true ~name:"a.png" ()) true;
  label_case "name-only" (mk_att ~source_inline:true ~name:"a.png" ()) false;
  label_case "bare-all" (mk_att ~source_inline:true ()) true;
  label_case "empty-mention"
    (mk_att ~source_inline:true ~name:"a.png" ~mention_text:"" ()) true;
  (* ---- file_extension ---- *)
  List.iter
    (fun (name, mime) ->
      line
        (Printf.sprintf "EXT %s %s -> %s" (opt name) (esc mime)
           (opt (Ml.file_extension (mk_att ?name ~mime ())))))
    [
      (Some "a.png", "image/gif");
      (Some "a.PNG", "image/gif");
      (Some "archive.tar.gz", "application/zip");
      (Some ".png", "image/jpeg");
      (Some "dir/.png", "image/jpeg");
      (Some "dir/a.png", "image/jpeg");
      (Some "a.verylongext", "image/png");
      (Some "a.p ng", "image/png");
      (Some "a.", "image/png");
      (Some "noext", "image/png");
      (Some "a.12345678", "application/zip");
      (Some "a.123456789", "application/zip");
      (None, "image/jpeg");
      (None, "audio/mp3");
      (None, "audio/x-wav");
      (None, "application/zip");
      (None, "Image/PNG; charset=binary");
      (None, "text/plain");
      (Some "x.bin", "audio/flac");
    ];
  (* ---- stored_file ---- *)
  show1 "SF viewable"
    (Ml.stored_file
       (mk_att ~name:"a.png" ~mention_text:"@a.png" ())
       "/blobs/abc" true);
  show1 "SF plain"
    (Ml.stored_file (mk_att ~mime:"application/zip" ~name:"a.zip" ()) "/blobs/abc" false);
  show1 "SF bare"
    (Ml.stored_file (mk_att ~mime:"application/zip" ()) "/blobs/abc" false);
  show1 "SF mention-only"
    (Ml.stored_file
       (mk_att ~mime:"audio/mp3" ~mention_text:"@song" ())
       "/blobs/abc" true);
  (* ---- attachment_content ---- *)
  let content_case label ?(all = false) ?paths att =
    line
      ("AC " ^ label ^ "\n"
      ^ show_parts (Ml.attachment_content ~label_all_inline:all ?paths att))
  in
  content_case "text" (mk_att ~mime:"text/plain" ~name:"n.txt" ());
  content_case "directory"
    (mk_att ~mime:"application/x-directory" ~name:"d" ~data:"" ());
  content_case "media-location"
    (mk_att ~source_uri:"file:///tmp/a.png" ~name:"a.png" ());
  content_case "media-saved" ~paths:saved_paths
    (mk_att ~stored_hash:hash64 ~name:"a.png" ());
  content_case "media-location-beats-saved" ~paths:saved_paths
    (mk_att ~source_uri:"file:///tmp/a.png" ~stored_hash:hash64 ());
  content_case "media-label"
    (mk_att ~source_inline:true ~name:"a.png" ~mention_text:"@a.png" ());
  content_case "media-no-label" (mk_att ~name:"a.png" ());
  content_case "media-label-all" ~all:true
    (mk_att ~source_inline:true ~name:"a.png" ());
  content_case "nonmedia-saved" ~paths:saved_paths
    (mk_att ~mime:"application/zip" ~stored_hash:hash64 ~name:"a.zip" ());
  content_case "nonmedia-none" (mk_att ~mime:"application/zip" ());
  content_case "nonmedia-saved-miss" ~paths:saved_paths
    (mk_att ~mime:"application/zip" ~stored_hash:hash64b ());
  content_case "media-native"
    (mk_att ~native:(obj [ ("openai", obj [ ("detail", str "low") ]) ]) ());
  (* ---- user_attachment_content dedup ---- *)
  let dup name data =
    mk_att ~data ~source_inline:true ~name ~mention_text:("@" ^ name) ()
  in
  let uac_case label ?paths files =
    line
      ("UAC " ^ label ^ "\n" ^ show_parts (Ml.user_attachment_content ?paths files))
  in
  uac_case "single" [ dup "a.png" "AAAA" ];
  uac_case "two-distinct" [ dup "a.png" "AAAA"; dup "b.png" "BBBB" ];
  uac_case "two-same" [ dup "a.png" "AAAA"; dup "a.png" "AAAA" ];
  uac_case "same-meta-diff-data" [ dup "a.png" "AAAA"; dup "a.png" "BBBB" ];
  uac_case "same-data-diff-meta" [ dup "a.png" "AAAA"; dup "b.png" "AAAA" ];
  uac_case "three-with-dup"
    [ dup "a.png" "AAAA"; dup "b.png" "BBBB"; dup "a.png" "AAAA" ];
  uac_case "mixed-ineligible"
    [
      dup "a.png" "AAAA";
      mk_att ~mime:"text/plain" ~name:"n.txt" ();
      dup "a.png" "AAAA";
      mk_att ~name:"c.png" ();
    ];
  uac_case "desc-differs"
    [
      mk_att ~data:"AAAA" ~source_inline:true ~name:"a.png"
        ~mention_text:"@a.png" ~description:"one" ();
      mk_att ~data:"AAAA" ~source_inline:true ~name:"a.png"
        ~mention_text:"@a.png" ~description:"two" ();
    ];
  uac_case "label-all-trigger"
    [
      mk_att ~source_inline:true ~name:"a.png" ~mention_text:"@a.png" ();
      mk_att ~source_inline:true ~name:"b.png" ();
    ];
  uac_case "no-label-trigger"
    [
      mk_att ~source_inline:true ~name:"a.png" ~mention_text:"plain" ();
      mk_att ~source_inline:true ~name:"b.png" ();
    ];
  uac_case "empty" [];
  (* ---- user_content ---- *)
  let user_case label ?paths message =
    line ("UC " ^ label ^ "\n" ^ show_parts (Ml.user_content ?paths message))
  in
  user_case "full"
    (Message.user
       ~skills:
         [
           obj [ ("text", str "skill one") ];
           obj [ ("other", str "x") ];
           str "junk";
           obj [ ("text", Message.Int 1) ];
           obj [ ("text", str "skill two") ];
         ]
       ~files:
         [
           obj [ ("data", str "aGVsbG8="); ("mime", str "text/plain"); ("name", str "n.txt") ];
           obj [ ("data", str "AAAA"); ("mime", str "image/png"); ("name", str "a.png") ];
         ]
       "prompt text");
  user_case "empty-text" (Message.user "");
  user_case "no-files" (Message.user "hello");
  user_case "stored" ~paths
    (Message.user
       ~files:
         [ obj [ ("uri", str ("media:" ^ hash64)); ("mime", str "image/png"); ("name", str "s.png") ] ]
       "look");
  user_case "system" (Message.system "sys");
  (* ---- has_media / tool_content_parts ---- *)
  line ("HM empty " ^ bool_s (Ml.has_media []));
  line ("HM text " ^ bool_s (Ml.has_media [ Ml.text_part "x" ]));
  line
    ("HM media "
    ^ bool_s
        (Ml.has_media
           [ Ml.text_part "x"; Ml.media_part (Media.base64 "AAAA" "image/png") ]));
  line
    ("TCP\n"
    ^ show_parts
        (Ml.tool_content_parts
           [
             Message.ToolText { text = "hello" };
             Message.ToolFile
               { uri = "data:image/png;base64,iVBORw0KGgo="; mime = "image/jpeg"; name = Some "a.png" };
             Message.ToolFile
               { uri = "https://example.com/a.png"; mime = "image/png"; name = None };
             Message.ToolFile { uri = "aGVsbG8="; mime = "text/plain"; name = Some "n.txt" };
             Message.ToolFile
               { uri = "data:text/plain,hello"; mime = "text/plain"; name = None };
             Message.ToolFile
               { uri = "DATA:IMAGE/PNG;BASE64,AAAA"; mime = "image/gif"; name = None };
           ]))

let hex_of s =
  String.concat ""
    (List.init (String.length s) (fun i ->
         Printf.sprintf "%02x" (Char.code s.[i])))

let unhex hex =
  let value c =
    if c >= '0' && c <= '9' then Char.code c - Char.code '0'
    else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
    else Char.code c - Char.code 'A' + 10
  in
  String.init (String.length hex / 2) (fun i ->
      Char.chr ((value hex.[2 * i] lsl 4) lor value hex.[2 * i + 1]))

let () =
  (* ---- Media asset constructors (mirrored surface) ---- *)
  let asset_case label asset = line ("ASSET " ^ label ^ " " ^ show_asset asset) in
  asset_case "bytes-png" (Media.bytes "\137PNG\r\n\026\nrest");
  asset_case "bytes-unknown" (Media.bytes "hello world");
  asset_case "bytes-typed" (Media.bytes ~media_type:"image/gif" "hello");
  asset_case "base64" (Media.base64 "AAAA" "image/png");
  asset_case "url" (Media.url "https://x/y.png");
  asset_case "url-typed" (Media.url ~media_type:"image/png" ~expires_at:1234.5 "https://x/y.png");
  asset_case "ref" (Media.ref_ "openai" "file-123");
  asset_case "ref-typed" (Media.ref_ ~media_type:"image/png" "openai" "file-123");
  List.iter
    (fun (label, asset) ->
      line
        ("INLINE " ^ label ^ " "
        ^ (match Media.inline asset with
           | None -> "none"
           | Some (mt, data, url) -> esc mt ^ "|" ^ esc data ^ "|" ^ esc url)))
    [
      ("bytes", Media.bytes ~media_type:"IMAGE/PNG" "hello");
      ("base64", Media.base64 "aGVsbG8=" "Image/PNG");
      ("url", Media.url ~media_type:"image/png" "https://x/y.png");
      ("ref", Media.ref_ "openai" "file-1");
    ];
  List.iter
    (fun data -> line ("B64ENC " ^ esc data ^ " -> " ^ Media.base64_encode data))
    [ ""; "f"; "fo"; "foo"; "foob"; "fooba"; "foobar"; "\000\255\128" ];
  List.iter
    (fun uri ->
      line
        ("DATAURL " ^ esc uri ^ " -> "
        ^ (match Media.parse_data_url uri with
           | None -> "none"
           | Some asset -> show_asset asset)))
    [
      "data:image/png;base64,AAAA";
      "data:image/png;charset=utf-8;base64,AAAA";
      "data:;base64,AAAA";
      "data:image/png,AAAA";
      "data:image/png;base64";
      "data:image/png;;base64,AAAA";
      "DATA:IMAGE/PNG;BASE64,AAAA";
      "data:image/png;BASE64,AAAA";
      "https://x/y.png";
      "data:,AAAA";
    ];
  (* ---- crypto primitives ---- *)
  line ("RC4 key " ^ hex_of (Ml.Pdf.rc4 "Key" "Plaintext"));
  line ("RC4 wiki " ^ hex_of (Ml.Pdf.rc4 "Wiki" "pedia"));
  line ("SHA512 abc " ^ hex_of (Ml.Pdf.sha512 "abc"));
  line ("SHA512 empty " ^ hex_of (Ml.Pdf.sha512 ""));
  line ("SHA384 abc " ^ hex_of (Ml.Pdf.sha384 "abc"));
  line
    ("AES "
    ^ hex_of
        (Ml.Pdf.aes128_encrypt_block (String.init 16 Char.chr)
           (String.init 16 (fun i -> Char.chr (0x11 * i)))));
  line ("HARD5 " ^ hex_of (Ml.Pdf.hardened "saltsalt" 5));
  line ("HARD6 " ^ hex_of (Ml.Pdf.hardened "saltsalt" 6));
  line ("HARD6b " ^ hex_of (Ml.Pdf.hardened "" 6))

(* PDF fixtures: owner/id/permissions fixed; U values computed
   independently (empty user password) so both sides judge the
   same bytes. *)
let pdf_owner = "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f"
let pdf_id = "01020304010203040102030401020304"

let pdf_case label bytes =
  let verdict =
    try if Ml.Pdf.needs_password bytes then "true" else "false"
    with _ -> "raise"
  in
  line ("PDF " ^ label ^ " " ^ verdict)

let encrypt_pdf ?(filter = "/Standard") ?(extra = "") ~r ~u () =
  Printf.sprintf
    "%%PDF-1.7\ntrailer << /Encrypt << /Filter %s /R %s /O <%s> /U <%s> /P -3904 %s >> /ID [<%s><%s>] >>"
    filter r pdf_owner u extra pdf_id pdf_id

let () =
  pdf_case "empty" "";
  pdf_case "no-encrypt" "%PDF-1.7\n1 0 obj << /Type /Catalog >> endobj";
  pdf_case "encrypt-word-only" "the /Encrypt word";
  pdf_case "encrypt-x" "/EncryptX << /R 2 >>";
  pdf_case "encrypt-number" "/Encrypt 5";
  pdf_case "encrypt-name" "/Encrypt /Standard";
  pdf_case "filter-other"
    (encrypt_pdf ~filter:"/PubSec" ~r:"2"
       ~u:"c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972" ());
  pdf_case "filter-missing"
    (Printf.sprintf "/Encrypt << /R 2 /O <%s> /U <%s> /P -3904 >> /ID [<%s> <%s>]"
       pdf_owner
       "c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972"
       pdf_id pdf_id);
  pdf_case "rev2-ok"
    (encrypt_pdf ~r:"2"
       ~u:"c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972" ());
  pdf_case "rev2-wrong"
    (encrypt_pdf ~r:"2"
       ~u:"c0b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972" ());
  pdf_case "rev3-ok"
    (encrypt_pdf ~r:"3" ~extra:"/V 2 /Length 128"
       ~u:"50f4aefcd341494a48bcaa9689eed70b00000000000000000000000000000000" ());
  pdf_case "rev3-wrong"
    (encrypt_pdf ~r:"3" ~extra:"/V 2 /Length 128"
       ~u:"51f4aefcd341494a48bcaa9689eed70b00000000000000000000000000000000" ());
  pdf_case "rev4-v4"
    (encrypt_pdf ~r:"4" ~extra:"/V 4"
       ~u:"50f4aefcd341494a48bcaa9689eed70b00000000000000000000000000000000" ());
  pdf_case "rev4-nometa"
    (encrypt_pdf ~r:"4" ~extra:"/V 4 /EncryptMetadata false"
       ~u:"2b20087922efb61ba3b52b0c89c74b7300000000000000000000000000000000" ());
  pdf_case "rev4-meta-true-wrong"
    (encrypt_pdf ~r:"4" ~extra:"/V 4 /EncryptMetadata true"
       ~u:"2b20087922efb61ba3b52b0c89c74b7300000000000000000000000000000000" ());
  pdf_case "rev3-len40"
    (encrypt_pdf ~r:"3" ~extra:"/V 2 /Length 40"
       ~u:"93a2f92c5831e01469d154e005cc91d00000000000000000000000000000000" ());
  pdf_case "rev5-ok"
    (encrypt_pdf ~r:"5"
       ~u:"766edcd872bc061516ae2c8cd27773e4466e9961ccf7041db4e61118e86a657c73616c7473616c7431323334353637383930313233343536"
       ());
  pdf_case "rev5-wrong"
    (encrypt_pdf ~r:"5"
       ~u:"776edcd872bc061516ae2c8cd27773e4466e9961ccf7041db4e61118e86a657c73616c7473616c7431323334353637383930313233343536"
       ());
  pdf_case "rev6-ok"
    (encrypt_pdf ~r:"6"
       ~u:"f383e1cdcd8e7e67f45a599473d3f5a7bd181c381364391074cafe0713e3331d73616c7473616c7431323334353637383930313233343536"
       ());
  pdf_case "rev6-wrong"
    (encrypt_pdf ~r:"6"
       ~u:"f283e1cdcd8e7e67f45a599473d3f5a7bd181c381364391074cafe0713e3331d73616c7473616c7431323334353637383930313233343536"
       ());
  pdf_case "rev7-like-6"
    (encrypt_pdf ~r:"7"
       ~u:"f383e1cdcd8e7e67f45a599473d3f5a7bd181c381364391074cafe0713e3331d73616c7473616c7431323334353637383930313233343536"
       ());
  pdf_case "missing-u"
    (Printf.sprintf "/Encrypt << /Filter /Standard /R 2 /O <%s> >>" pdf_owner);
  pdf_case "missing-r"
    (Printf.sprintf "/Encrypt << /Filter /Standard /O <%s> /U <00> >>" pdf_owner);
  pdf_case "r-name"
    (encrypt_pdf ~r:"/Two" ~u:"00" ());
  pdf_case "o-not-bytes"
    "/Encrypt << /Filter /Standard /R 2 /O /Name /U <00> >>";
  pdf_case "short-u"
    (encrypt_pdf ~r:"2" ~u:"c1b0" ());
  pdf_case "empty-u" (encrypt_pdf ~r:"5" ~u:"" ());
  (* indirect encrypt dict *)
  pdf_case "ref-ok"
    (Printf.sprintf
       "5 0 obj << /Filter /Standard /R 2 /O <%s> /U <%s> /P -3904 >> endobj trailer << /Encrypt 5 0 R /ID [<%s><%s>] >>"
       pdf_owner
       "c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972"
       pdf_id pdf_id);
  pdf_case "ref-missing"
    "trailer << /Encrypt 9 0 R >>";
  pdf_case "ref-digit-before"
    (Printf.sprintf
       "15 0 obj << /Filter /Standard /R 2 /O <%s> /U <%s> /P -3904 >> endobj trailer << /Encrypt 5 0 R /ID [<%s><%s>] >>"
       pdf_owner
       "c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972"
       pdf_id pdf_id);
  pdf_case "ref-two-objs-last-wins"
    (Printf.sprintf
       "5 0 obj << /Filter /PubSec /R 2 /O <%s> /U <00> >> endobj 5 0 obj << /Filter /Standard /R 2 /O <%s> /U <%s> /P -3904 >> endobj trailer << /Encrypt 5 0 R /ID [<%s><%s>] >>"
       pdf_owner pdf_owner
       "c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972"
       pdf_id pdf_id);
  pdf_case "last-encrypt-wins"
    (encrypt_pdf ~r:"2"
       ~u:"c0b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972" ()
     ^ " /Encrypt << /Filter /PubSec >>");
  pdf_case "encrypt-in-comment-then-real"
    ("% /Encrypt << /Filter /PubSec >>\n"
     ^ encrypt_pdf ~r:"2"
         ~u:"c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972"
         ());
  (* literal strings for O/U: owner bytes 0..31 as octal escapes *)
  let owner_literal =
    "("
    ^ String.concat ""
        (List.init 32 (fun i -> Printf.sprintf "\\%03o" i))
    ^ ")"
  in
  let u_literal =
    "("
    ^ String.concat ""
        (List.map
           (fun b -> Printf.sprintf "\\%03o" b)
           [
             0xc1; 0xb0; 0x97; 0x9c; 0x01; 0x43; 0x4d; 0x72; 0xfb; 0xe4; 0xd8;
             0x5a; 0xb3; 0x6f; 0x42; 0x5e; 0x7a; 0x3d; 0x64; 0x2b; 0xbd; 0x92;
             0xc1; 0x1d; 0x84; 0xcc; 0x67; 0x70; 0x36; 0x1d; 0x59; 0x72;
           ])
    ^ ")"
  in
  pdf_case "literal-ou"
    (Printf.sprintf "/Encrypt << /Filter /Standard /R 2 /O %s /U %s /P -3904 >> /ID [<%s><%s>]"
       owner_literal u_literal pdf_id pdf_id);
  pdf_case "literal-escapes"
    "/Encrypt << /Filter /Standard /R 2 /O (a\\(b\\)c\\\\d\\ne\\rf\\tg\\bh\\fi\\053j) /U (x) /P 0 >>";
  pdf_case "literal-nested"
    "/Encrypt << /Filter /Standard /R 2 /O ((nested) parens) /U (x) /P 0 >>";
  pdf_case "literal-unterminated"
    "/Encrypt << /Filter /Standard /R 2 /O (abc";
  pdf_case "literal-backslash-eof" "/Encrypt << /O (abc\\";
  pdf_case "literal-line-continuation"
    "/Encrypt << /Filter /Standard /R 2 /O (ab\\\r\ncd) /U (x) /P 0 >>";
  pdf_case "hex-spaces-odd"
    (Printf.sprintf
       "/Encrypt << /Filter /Standard /R 2 /O <00 01 02 03 04 05 06 07 08 09 0a 0b 0c 0d 0e 0f 10 11 12 13 14 15 16 17 18 19 1a 1b 1c 1d 1e 1f> /U <c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972> /P -3904 >> /ID [<%s><%s>]"
       pdf_id pdf_id);
  pdf_case "hex-odd-digit" "/Encrypt << /Filter /Standard /R 5 /U <abc> /O <00> >>";
  pdf_case "dict-nested-values"
    (Printf.sprintf
       "/Encrypt << /Filter /Standard /R 2 /O <%s> /U <%s> /P -3904 /CF << /StdCF << /AuthEvent /DocOpen /Length 16 >> >> /StmF /StdCF /Perms [1 2.5 true /Name (str) <abcd> null] >> /ID [<%s><%s>]"
       pdf_owner
       "c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972"
       pdf_id pdf_id);
  pdf_case "id-second-array"
    (Printf.sprintf
       "/Encrypt << /Filter /Standard /R 2 /O <%s> /U <%s> /P -3904 >> /ID [123] /ID [<%s><%s>]"
       pdf_owner
       "c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972"
       pdf_id pdf_id);
  pdf_case "id-missing"
    (Printf.sprintf
       "/Encrypt << /Filter /Standard /R 2 /O <%s> /U <%s> /P -3904 >>"
       pdf_owner
       "c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972");
  pdf_case "p-missing"
    (Printf.sprintf "/Encrypt << /Filter /Standard /R 2 /O <%s> /U <%s> >> /ID [<%s><%s>]"
       pdf_owner
       "c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972"
       pdf_id pdf_id);
  pdf_case "p-float"
    (Printf.sprintf "/Encrypt << /Filter /Standard /R 2 /O <%s> /U <%s> /P -3904.9 >> /ID [<%s><%s>]"
       pdf_owner
       "c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972"
       pdf_id pdf_id);
  pdf_case "r-float"
    (encrypt_pdf ~r:"2.9"
       ~u:"c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972" ());
  pdf_case "r-hex-float"
    (encrypt_pdf ~r:"0x2"
       ~u:"c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972" ());
  pdf_case "r-underscore"
    (encrypt_pdf ~r:"_2"
       ~u:"c1b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972" ());
  pdf_case "length-negative-raise"
    (encrypt_pdf ~r:"3" ~extra:"/V 2 /Length -16" ~u:"00" ());
  pdf_case "ref-exponent-raise" "/Encrypt 1e3 0 R";
  pdf_case "ref-plus" "/Encrypt +5 0 R 5 0 obj << /Filter /PubSec >>";
  pdf_case "deep-nesting"
    ("/Encrypt << /Filter /Standard /R 2 /O <" ^ pdf_owner
     ^ "> /U <00> /X " ^ String.concat "" (List.init 40 (fun _ -> "["))
     ^ String.concat "" (List.init 40 (fun _ -> "]")) ^ " >>")

let () =
  (* ---- unsupported_media ---- *)
  let um_case label ~mime ?name ?inline ?(caps = [ "image"; "audio"; "video"; "pdf" ])
      ?provider ?api () =
    let verdict =
      try
        show_update
          (Ml.unsupported_media ~mime ~name ~inline
             ~capabilities_input:caps ~provider ~api)
      with _ -> "raise"
    in
    line ("UM " ^ label ^ " " ^ verdict)
  in
  um_case "text" ~mime:"text/plain" ();
  um_case "zip" ~mime:"application/zip" ();
  um_case "image-ok" ~mime:"image/png" ~inline:"iVBORw0KGgo=" ();
  um_case "image-no-inline" ~mime:"image/png" ();
  um_case "image-invalid-b64" ~mime:"image/png" ~name:"a.png" ~inline:"!!!" ();
  um_case "image-empty-b64" ~mime:"image/png" ~inline:"" ();
  um_case "image-pdf-bytes" ~mime:"image/png" ~name:"a.png" ~inline:"JVBERi0xLjQK" ();
  um_case "image-jpeg-repair" ~mime:"image/png" ~inline:"/9j/4AAQ" ();
  um_case "image-gif-repair" ~mime:"image/png" ~inline:"R0lGODlh" ();
  um_case "image-unknown-bytes" ~mime:"image/png" ~inline:"aGVsbG8=" ();
  um_case "image-essence" ~mime:"Image/PNG; charset=binary" ~inline:"iVBORw0KGgo=" ();
  um_case "image-no-cap" ~mime:"image/png" ~inline:"iVBORw0KGgo=" ~caps:[ "text" ] ();
  um_case "image-cap-prefix" ~mime:"image/png" ~inline:"iVBORw0KGgo="
    ~caps:[ "image-input" ] ();
  um_case "image-cap-short" ~mime:"image/png" ~inline:"iVBORw0KGgo="
    ~caps:[ "imag" ] ();
  um_case "audio-ok" ~mime:"audio/wav" ~api:"responses" ();
  um_case "audio-bad-api" ~mime:"audio/wav" ~name:"s.wav" ~api:"chat" ();
  um_case "audio-no-api" ~mime:"audio/wav" ();
  um_case "video-ok" ~mime:"video/mp4" ~api:"interactions" ();
  um_case "video-bad-api" ~mime:"video/mp4" ~api:"responses" ();
  um_case "xai-gif" ~mime:"image/gif" ~inline:"R0lGODlh" ~provider:"xai" ();
  um_case "xai-png" ~mime:"image/png" ~inline:"iVBORw0KGgo=" ~provider:"xai" ();
  um_case "xai-repair-to-jpeg" ~mime:"image/gif" ~inline:"/9j/4AAQ" ~provider:"xai" ();
  um_case "other-gif" ~mime:"image/gif" ~inline:"R0lGODlh" ~provider:"openai" ();
  um_case "pdf-plain" ~mime:"application/pdf" ~inline:"JVBERi0xLjQK" ();
  let protected_pdf =
    encrypt_pdf ~r:"2"
      ~u:"c0b0979c01434d72fbe4d85ab36f425e7a3d642bbd92c11d84cc6770361d5972" ()
  in
  um_case "pdf-protected" ~mime:"application/pdf" ~name:"doc.pdf"
    ~inline:(Media.base64_encode protected_pdf) ();
  um_case "pdf-protected-noname" ~mime:"application/pdf"
    ~inline:(Media.base64_encode protected_pdf) ();
  um_case "pdf-no-cap" ~mime:"application/pdf" ~caps:[] ();
  um_case "weird-name" ~mime:"image/png" ~name:"a\"b\\c\nd\001e\127f"
    ~inline:"!!!" ();
  um_case "audio-name-label" ~mime:"audio/wav" ~name:"song.wav" ~caps:[] ();
  (* ---- unsupported_parts_parts ---- *)
  let parts_case label ?(caps = [ "image"; "audio"; "video"; "pdf" ]) ?provider
      ?api parts =
    let verdict =
      try
        "ok\n"
        ^ show_parts
            (Ml.unsupported_parts_parts ~capabilities_input:caps ~provider
               ~api parts)
      with _ -> "raise"
    in
    line ("UP " ^ label ^ " " ^ verdict)
  in
  parts_case "mixed"
    [
      Ml.text_part "hello";
      Ml.media_part ~filename:"a.png" (Media.base64 "iVBORw0KGgo=" "image/png");
      Ml.media_part ~filename:"b.png" (Media.base64 "/9j/4AAQ" "image/png");
      Ml.media_part (Media.url ~media_type:"image/gif" "https://x/a.gif");
      Ml.media_part (Media.ref_ ~media_type:"image/png" "openai" "file-1");
      Ml.media_part ~filename:"c.png" (Media.bytes ~media_type:"image/png" "\255\216\255\224");
    ];
  parts_case "no-image-cap" ~caps:[ "text" ]
    [
      Ml.media_part ~filename:"a.png" (Media.base64 "iVBORw0KGgo=" "image/png");
      Ml.media_part (Media.url ~media_type:"image/png" "https://x/a.png");
      Ml.text_part "keep";
    ];
  parts_case "xai" ~provider:"xai"
    [ Ml.media_part ~filename:"a.gif" (Media.base64 "R0lGODlh" "image/gif") ];
  parts_case "native-kept"
    [
      Ml.media_part ~filename:"a.png"
        ~native:(obj [ ("openai", obj [ ("detail", str "high") ]) ])
        (Media.base64 "/9j/4AAQ" "image/png");
    ];
  (* ---- unsupported_tool_content ---- *)
  let tool_case label ?(caps = [ "image"; "audio"; "video"; "pdf" ]) ?provider
      ?api content =
    let verdict =
      try
        "ok\n"
        ^ String.concat "\n"
            (List.map show_tool_content
               (Ml.unsupported_tool_content ~capabilities_input:caps
                  ~provider ~api content))
      with _ -> "raise"
    in
    line ("UT " ^ label ^ " " ^ verdict)
  in
  tool_case "mixed"
    [
      Message.ToolText { text = "hello" };
      Message.ToolFile
        { uri = "data:image/png;base64,/9j/4AAQ"; mime = "image/png"; name = Some "a.png" };
      Message.ToolFile
        { uri = "data:image/png;base64,!!!"; mime = "image/png"; name = Some "b.png" };
      Message.ToolFile
        { uri = "https://x/a.png"; mime = "image/png"; name = None };
      Message.ToolFile
        { uri = "DATA:IMAGE/PNG;BASE64,/9j/4AAQ"; mime = "image/png"; name = None };
      Message.ToolFile
        { uri = "data:image/png;charset=utf-8;base64,/9j/4AAQ"; mime = "image/png"; name = None };
    ];
  tool_case "no-cap" ~caps:[]
    [
      Message.ToolFile
        { uri = "data:audio/wav;base64,AAAA"; mime = "audio/wav"; name = Some "s.wav" };
    ];
  (* ---- unsupported_history ---- *)
  let model : Message.model_ref = { id = "m"; providerID = "p"; variant = None } in
  let tool_content_item state =
    Message.Tool
      {
        id = "t1";
        name = "read";
        executed = None;
        native = None;
        state;
        time_created = 0L;
        time_ran = None;
        time_completed = None;
      }
  in
  let history_case label ?(caps = [ "image"; "audio"; "video"; "pdf" ])
      ?provider ?api history =
    let verdict =
      try
        "ok\n"
        ^ String.concat "\n"
            (List.map show_message
               (Ml.unsupported_history ~capabilities_input:caps ~provider
                  ~api history))
      with _ -> "raise"
    in
    line ("UH " ^ label ^ " " ^ verdict)
  in
  history_case "user-mixed"
    [
      Message.user
        ~files:
          [
            obj [ ("data", str "iVBORw0KGgo="); ("mime", str "image/png"); ("name", str "a.png") ];
            obj [ ("data", str "/9j/4AAQ"); ("mime", str "image/png"); ("name", str "b.png") ];
            obj [ ("data", str "aGVsbG8="); ("mime", str "text/plain"); ("name", str "n.txt") ];
            obj [ ("data", str "AAAA"); ("mime", str "application/zip") ];
            str "junk";
          ]
        "look at these";
    ];
  history_case "user-replace-all" ~caps:[]
    [
      Message.user
        ~files:
          [
            obj [ ("data", str "iVBORw0KGgo="); ("mime", str "image/png"); ("name", str "a.png") ];
            obj [ ("data", str "AAAA"); ("mime", str "audio/wav"); ("name", str "s.wav") ];
          ]
        "hi";
    ];
  history_case "user-dup-mime-repair"
    [
      Message.user
        ~files:
          [
            obj
              [
                ("data", str "/9j/4AAQ");
                ("mime", str "image/png");
                ("mime", str "image/gif");
                ("name", str "b.png");
              ];
          ]
        "hi";
    ];
  history_case "assistant-tools"
    [
      Message.assistant ~agent:"a" ~model
        [
          Message.Text { text = "working"; native = None };
          tool_content_item
            (Message.Completed
               {
                 input = [];
                 content =
                   [
                     Message.ToolFile
                       { uri = "data:image/png;base64,/9j/4AAQ"; mime = "image/png"; name = Some "a.png" };
                     Message.ToolText { text = "done" };
                   ];
                 metadata = None;
               });
          tool_content_item
            (Message.Error
               {
                 input = [];
                 error =
                   {
                     type_ = "unknown";
                     message = "boom";
                     status = None;
                     retryAfterMs = None;
                   };
                 content =
                   Some
                     [
                       Message.ToolFile
                         { uri = "data:image/png;base64,!!!"; mime = "image/png"; name = Some "b.png" };
                     ];
                 metadata = None;
               });
          tool_content_item (Message.Streaming { input = "{}" });
          tool_content_item
            (Message.Running { input = []; metadata = []; data = None });
          tool_content_item
            (Message.Error
               {
                 input = [];
                 error =
                   {
                     type_ = "unknown";
                     message = "boom";
                     status = None;
                     retryAfterMs = None;
                   };
                 content = None;
                 metadata = None;
               });
        ];
      Message.system "sys";
      Message.user "after";
    ];
  history_case "empty" []
