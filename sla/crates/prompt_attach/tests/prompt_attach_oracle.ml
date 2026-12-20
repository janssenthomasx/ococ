(* Differential oracle for the prompt_attach crate. Drives the
   real lib/prompt_attach.ml (copied verbatim by the runner)
   against a real directory tree under /tmp/pa_attach_root and
   real clipboard helper scripts on PATH. Unported dependencies
   are verbatim closure stubs (tui_input/tui_effects/mime/
   provider_bedrock/message); lib/json.ml is real. The SLA
   harness mirrors the same state into PaHost (cwd, virtual FS,
   PATH, clock, scripted run_capture outcomes).
   Mode "unset" (argv[1]): print only the PATH-unset lines; the
   runner invokes it with env -i after the main run. *)

let root = "/tmp/pa_attach_root"
let now_i () = int_of_float (Unix.gettimeofday ())

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '"' then Buffer.add_string buf "\\\""
      else if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code >= 32 && code <= 126 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let out name value = Printf.printf "%s [%s]\n" name (esc value)
let out_raw name value = Printf.printf "%s %s\n" name value
let out_int name v = Printf.printf "%s %d\n" name v
let out_bool name v = Printf.printf "%s %s\n" name (if v then "true" else "false")

let out_opt name = function
  | Some s -> out name ("some:" ^ s)
  | None -> out name "none"

let dump_attachment = function
  | Prompt_attach.Svg_text { content; filename } ->
      "svg(" ^ esc content ^ "," ^ esc filename ^ ")"
  | Prompt_attach.File_data { uri; filename; path } ->
      "file(" ^ esc uri ^ "," ^ esc filename ^ "," ^ esc path ^ ")"

let out_att_opt name = function
  | Some a -> out_raw name ("some:" ^ dump_attachment a)
  | None -> out_raw name "none"

let out_atts_opt name = function
  | Some atts ->
      out_raw name
        ("some:[" ^ String.concat ";" (List.map dump_attachment atts) ^ "]")
  | None -> out_raw name "none"

let dump_chip (f : Tui_input.file_chip) =
  Printf.sprintf "chip(uri=%s,name=%s,path=%s,label=%s,start=%d,stop=%d)"
    (esc f.uri)
    (match f.name with Some s -> esc s | None -> "-")
    (match f.path with Some s -> esc s | None -> "-")
    (esc f.label) f.start f.stop

let dump_mention (m : Tui_input.mention) =
  let kind =
    match m.kind with
    | Tui_input.File -> "file"
    | Tui_input.Agent -> "agent"
    | Tui_input.Skill -> "skill"
    | Tui_input.Reference -> "reference"
  in
  Printf.sprintf "mention(%s,%s,%d,%d,%s)" kind (esc m.name) m.start m.stop
    (esc m.text)

let dump_entry (e : Tui_input.history_entry) =
  Printf.sprintf "entry(text=%s,mode=%s,pasted=[%s],mentions=[%s],files=[%s])"
    (esc e.text)
    (match e.mode with Tui_input.Shell -> "shell" | Tui_input.Normal -> "normal")
    (String.concat ";"
       (List.map
          (fun (p : Tui_input.pasted) ->
            Printf.sprintf "pasted(%s,%s,%d,%d)" (esc p.text) (esc p.label)
              p.start p.stop)
          e.pasted))
    (String.concat ";" (List.map dump_mention e.mentions))
    (String.concat ";" (List.map dump_chip e.files))

let out_entry_result name f =
  match (try `Ok (f ()) with _ -> `Raised) with
  | `Raised -> out_raw name "raised"
  | `Ok None -> out_raw name "none"
  | `Ok (Some e) -> out_raw name ("some:" ^ dump_entry e)

let out_entries_result name f =
  match (try `Ok (f ()) with _ -> `Raised) with
  | `Raised -> out_raw name "raised"
  | `Ok entries ->
      out_raw name
        (Printf.sprintf "entries(%d):[%s]" (List.length entries)
           (String.concat ";" (List.map dump_entry entries)))

let rec dump_msg = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int n -> string_of_int n
  | Message.Float x -> Printf.sprintf "float:%s" (string_of_float x)
  | Message.String s -> "\"" ^ esc s ^ "\""
  | Message.Array items ->
      "[" ^ String.concat "," (List.map dump_msg items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> "\"" ^ esc k ^ "\":" ^ dump_msg v) fields)
      ^ "}"

(* --- filesystem setup helpers --- *)

let rec rm_rf path =
  match (try Some (Unix.lstat path) with _ -> None) with
  | None -> ()
  | Some st ->
      if st.Unix.st_kind = Unix.S_DIR then begin
        Array.iter
          (fun name -> rm_rf (Filename.concat path name))
          (Sys.readdir path);
        Unix.rmdir path
      end
      else Sys.remove path

let mkdir_p path =
  let rec go p =
    if p <> "" && p <> "/" && not (Sys.file_exists p) then begin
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

let write_sparse path size =
  mkdir_p (Filename.dirname path);
  let fd = Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  if size > 0 then begin
    ignore (Unix.lseek fd (size - 1) Unix.SEEK_SET);
    ignore (Unix.write fd (Bytes.of_string "\000") 0 1)
  end;
  Unix.close fd

let write_script dir name body =
  mkdir_p dir;
  let path = Filename.concat dir name in
  write_file path ("#!/bin/sh\n" ^ body);
  Unix.chmod path 0o755

let set_mtime path age =
  let t = float_of_int (now_i () - age) in
  Unix.utimes path t t

let read_whole path =
  let ic = open_in_bin path in
  let data = really_input_string ic (in_channel_length ic) in
  close_in ic;
  data

(* Recursive FS dump, sorted by path: path|kind|size|age|content.
   Directory size is "-", content is omitted past 2000 bytes. *)
let dump_fs name dir =
  let acc = ref [] in
  let rec walk path =
    match (try Some (Unix.lstat path) with _ -> None) with
    | None -> acc := (path, "missing", "-", "-", "") :: !acc
    | Some st ->
        let kind =
          match st.Unix.st_kind with
          | Unix.S_REG -> "reg"
          | Unix.S_DIR -> "dir"
          | _ -> "other"
        in
        let size =
          if kind = "dir" then "-" else string_of_int st.Unix.st_size
        in
        let age_s = now_i () - int_of_float st.Unix.st_mtime in
        let age =
          if age_s >= 86400 then "old"
          else if age_s >= 3600 then "mid"
          else "fresh"
        in
        let content =
          if kind = "reg" && st.Unix.st_size <= 2000 then
            esc (read_whole path)
          else ""
        in
        acc := (path, kind, size, age, content) :: !acc;
        if kind = "dir" then
          Array.iter
            (fun n -> walk (Filename.concat path n))
            (Sys.readdir path)
  in
  walk dir;
  let sorted = List.sort (fun a b -> String.compare (let (p,_,_,_,_) = a in p) (let (p,_,_,_,_) = b in p)) !acc in
  List.iter
    (fun (p, k, s, a, c) ->
      Printf.printf "%s %s|%s|%s|%s|[%s]\n" name p k s a c)
    sorted

let chip ?name ?path ~uri ~label ~start ~stop () : Tui_input.file_chip =
  { uri; name; path; label; start; stop }

let mention kind name start stop text : Tui_input.mention =
  { kind; name; start; stop; text }

let entry ?(mode = Tui_input.Normal) ?(pasted = []) ?(mentions = [])
    ?(files = []) text : Tui_input.history_entry =
  { text; mode; pasted; mentions; files }

let pure () =
  out_int "const_max_bytes" Prompt_attach.max_local_attachment_bytes;
  out_int "const_max_filepaths" Prompt_attach.max_pasted_filepaths;
  List.iteri
    (fun i p ->
      out_opt (Printf.sprintf "mime_%d" i) (Prompt_attach.mime_of_path p))
    [ "a.png"; "a.PNG"; "a.JpEg"; "a.jpg"; "a.gif"; "a.webp"; "a.avif";
      "a.svg"; "a.pdf"; "a.mp4"; "a.mov"; "a.m4v"; "a.txt"; "noext";
      ".png"; "a."; "dir.x/file"; "a.png.bak"; ""; "a.tar.png"; "x.PDF " ];
  List.iteri
    (fun i s -> out (Printf.sprintf "b64_%d" i) (Prompt_attach.base64 s))
    [ ""; "f"; "fo"; "foo"; "foob"; "fooba"; "foobar";
      "\137PNG\r\n\026\n"; "\255\254\253\000\001" ];
  List.iteri
    (fun i p -> out (Printf.sprintf "fileurl_%d" i) (Prompt_attach.file_url_of_path p))
    [ "/abs/path.png"; "rel/path.png"; "a b#c?.png"; ""; ".";
      "/uni/\xc3\xa9.png"; "/a~b-c_d.e/f"; "back\\slash.png";
      "/pct%20.png"; "/quote'.png" ];
  List.iteri
    (fun i p -> out (Printf.sprintf "abspath_%d" i) (Prompt_attach.absolute_path p))
    [ "/abs/x"; "rel/x"; ""; "."; "./x"; "../x" ];
  List.iteri
    (fun i s ->
      out (Printf.sprintf "norm_%d" i) (Prompt_attach.normalize_filepath s))
    [ "/plain/path.png"; "'/quoted/path.png'"; "\"/dq/path.png\"";
      "''/multi.png''"; "'mixed.png\""; "file:///a/b%20c.png";
      "file://localhost/a/b.png"; "file://localhostx/a.png";
      "file:///a%2fb.png"; "file:///a%5Cb.png"; "file:///a%zz.png";
      "file:///a%2"; "file:///a%"; "file://relative.png";
      "C:\\Users\\x\\a.png"; "d:/work/a.png"; "Z:\\a.png";
      "1:\\notdrive.png"; "C:rel.png"; "/a\\ b/c\\'d.png";
      "trailing\\"; "\\\\server\\share.png"; "file:///caf%C3%A9.png";
      "'file:///q%20.png'"; "" ];
  List.iteri
    (fun i s ->
      out_raw (Printf.sprintf "parse_%d" i)
        ("[" ^ String.concat ";"
           (List.map esc (Prompt_attach.parse_filepaths s)) ^ "]"))
    [ "/a.png"; "/a.png /b.jpg"; "  /a.png\t/b.jpg\n/c.gif  ";
      "'/a b.png' /c.png"; "\"/a b.png\" \"/c d.png\"";
      "/a\\ b.png"; "\"a\\\"b.png\""; "'a\\'b.png'";
      "'unterminated"; "\"unterminated"; ""; "   "; "''";
      "'' /a.png"; "a''b.png"; "file:///a%20b.png /c.png";
      "C:\\a.png D:\\b.png"; "/a.png\r/b.png"; "\\/a.png" ];
  let many n =
    String.concat " " (List.init n (fun i -> Printf.sprintf "/f%d.png" i))
  in
  out_int "parse_32" (List.length (Prompt_attach.parse_filepaths (many 32)));
  out_int "parse_33" (List.length (Prompt_attach.parse_filepaths (many 33)));
  out_int "parse_33q"
    (List.length (Prompt_attach.parse_filepaths (many 33 ^ " ")));
  (* label_for *)
  let chips labels =
    List.map (fun label -> chip ~uri:"data:image/png;base64,AA==" ~label ~start:0 ~stop:1 ()) labels
  in
  List.iteri
    (fun i (labels, uri) ->
      out_opt (Printf.sprintf "label_%d" i)
        (Prompt_attach.label_for (chips labels) uri))
    [ ([], "data:image/png;base64,AA==");
      ([ "[Image 1]"; "[Image 3]" ], "data:image/png;base64,AA==");
      ([ "[Image 2]"; "[PDF 9]" ], "data:application/pdf;base64,AA==");
      ([], "data:application/pdf");
      ([ "[Video 4]" ], "data:video/mp4;base64,AA==");
      ([], "file:///a/b.MP4");
      ([], "file:///a/b.mov?x=1");
      ([], "FILE:///a/b.m4v");
      ([], "data:text/plain;base64,AA==");
      ([ "[Image x]"; "[Image ]"; "[Image 0x10]"; "[Image -5]" ],
       "data:image/gif;base64,AA==");
      ([ "[Image 4611686018427387903]" ], "data:image/png;base64,AA==");
      ([ "[Image 1" ; "Image 7]"; "[image 8]" ], "data:image/png;base64,AA==");
      ([ "[PDF 1]"; "[PDF 2]" ], "data:application/pdf;charset=x;base64,AA==") ];
  List.iteri
    (fun i s ->
      out_opt (Printf.sprintf "imgmime_%d" i)
        (Prompt_attach.image_mime_of_bytes s))
    [ "\137PNG\r\n\026\nrest"; "\137PNG"; "\255\216\255\224";
      "\255\216"; "GIF89a"; "GIF8"; "RIFF\000\000\000\000WEBP";
      "RIFF\000\000\000\000WAVE"; "RIFF"; ""; "plain text" ];
  List.iteri
    (fun i m -> out (Printf.sprintf "keptext_%d" i) (Prompt_attach.kept_extension m))
    [ "image/png"; "image/jpeg"; "IMAGE/JPEG"; "video/mp4";
      "application/pdf"; "image/svg+xml"; "video/x-m4v";
      "video/quicktime"; "image/avif"; "image/webp"; "image/gif";
      "video/unknown+codec"; "audio/mpeg"; "noslash"; "video/";
      "image/x.icon"; "text/plain;charset=utf-8"; "" ];
  List.iteri
    (fun i u ->
      out_raw (Printf.sprintf "datauri_%d" i)
        (match Prompt_attach.data_media_uri u with
         | Some (mime, data) -> "some:" ^ esc mime ^ "," ^ esc data
         | None -> "none"))
    [ "data:image/png;base64,AA=="; "data:video/mp4;base64,BB";
      "data:application/pdf;base64,CC"; "data:image/png,DD";
      "data:image/png;charset=utf-8;base64,EE";
      "DATA:image/png;base64,FF"; "data:image/;base64,GG";
      "data:video/;base64,HH"; "data:image/png;base64,";
      "data:image/png;base64"; "https://x/y.png"; "" ];
  out "histpath_0" (Prompt_attach.history_path "/state");
  out "histpath_1" (Prompt_attach.history_path "/state/");
  out "histpath_2" (Prompt_attach.history_path "");
  out "mediadir_0" (Prompt_attach.prompt_media_directory "/state");
  out "mediadir_1" (Prompt_attach.prompt_media_directory "")

let fs_read () =
  write_file (root ^ "/img/a.png") "PNGDATA";
  write_file (root ^ "/img/b.svg") "<svg>hi</svg>";
  write_file (root ^ "/img/c.pdf") "%PDF-1";
  write_file (root ^ "/img/d.mp4") "VIDEODATA";
  write_file (root ^ "/img/e.txt") "text";
  write_file (root ^ "/img/empty.png") "";
  write_file (root ^ "/img/UP.PNG") "UP";
  mkdir_p (root ^ "/img/dir.png");
  write_sparse (root ^ "/img/big.png") (20 * 1024 * 1024 + 1);
  write_sparse (root ^ "/img/exact.mp4") (20 * 1024 * 1024);
  write_sparse (root ^ "/img/over.mp4") (20 * 1024 * 1024 + 1);
  Unix.mkfifo (root ^ "/img/fifo.png") 0o644;
  out_opt "bounded_ok" (Prompt_attach.read_bounded (root ^ "/img/a.png") 100);
  out_opt "bounded_exact" (Prompt_attach.read_bounded (root ^ "/img/a.png") 7);
  out_opt "bounded_small" (Prompt_attach.read_bounded (root ^ "/img/a.png") 6);
  out_opt "bounded_missing" (Prompt_attach.read_bounded (root ^ "/img/no.png") 100);
  out_opt "bounded_dir" (Prompt_attach.read_bounded (root ^ "/img/dir.png") 100);
  out_opt "bounded_fifo" (Prompt_attach.read_bounded (root ^ "/img/fifo.png") 100);
  out_opt "bounded_empty" (Prompt_attach.read_bounded (root ^ "/img/empty.png") 0);
  out_opt "bounded_neg" (Prompt_attach.read_bounded (root ^ "/img/a.png") (-1));
  out_att_opt "local_png" (Prompt_attach.read_local (root ^ "/img/a.png") 100);
  out_att_opt "local_svg" (Prompt_attach.read_local (root ^ "/img/b.svg") 100);
  out_att_opt "local_pdf" (Prompt_attach.read_local (root ^ "/img/c.pdf") 100);
  out_att_opt "local_mp4_novideo" (Prompt_attach.read_local (root ^ "/img/d.mp4") 100);
  out_att_opt "local_mp4_video"
    (Prompt_attach.read_local ~video:true (root ^ "/img/d.mp4") 100);
  out_att_opt "local_txt" (Prompt_attach.read_local (root ^ "/img/e.txt") 100);
  out_att_opt "local_up" (Prompt_attach.read_local (root ^ "/img/UP.PNG") 100);
  out_att_opt "local_rel" (Prompt_attach.read_local "img/a.png" 100);
  out_att_opt "local_rel_video"
    (Prompt_attach.read_local ~video:true "img/d.mp4" 100);
  out_att_opt "local_dir" (Prompt_attach.read_local (root ^ "/img/dir.png") 100);
  out_att_opt "local_big" (Prompt_attach.read_local (root ^ "/img/big.png") (20 * 1024 * 1024));
  out_att_opt "local_exact_video"
    (Prompt_attach.read_local ~video:true (root ^ "/img/exact.mp4") (20 * 1024 * 1024));
  out_att_opt "local_over_video"
    (Prompt_attach.read_local ~video:true (root ^ "/img/over.mp4") (20 * 1024 * 1024));
  out_att_opt "local_missing_video"
    (Prompt_attach.read_local ~video:true (root ^ "/img/no.mp4") 100);
  out_att_opt "local_svg_small" (Prompt_attach.read_local (root ^ "/img/b.svg") 3);
  (* resolve_pasted *)
  write_file (root ^ "/img/sp ace.png") "SP";
  write_sparse (root ^ "/img/v15a.mp4") (15 * 1024 * 1024);
  write_sparse (root ^ "/img/v15b.mp4") (15 * 1024 * 1024);
  out_atts_opt "resolve_single"
    (Prompt_attach.resolve_pasted ("  " ^ root ^ "/img/a.png  "));
  out_atts_opt "resolve_http"
    (Prompt_attach.resolve_pasted "http://example.com/a.png");
  out_atts_opt "resolve_https"
    (Prompt_attach.resolve_pasted "https://example.com/a.png");
  out_atts_opt "resolve_multi"
    (Prompt_attach.resolve_pasted (root ^ "/img/a.png " ^ root ^ "/img/b.svg"));
  out_atts_opt "resolve_multi_missing"
    (Prompt_attach.resolve_pasted (root ^ "/img/a.png " ^ root ^ "/img/no.png"));
  out_atts_opt "resolve_text" (Prompt_attach.resolve_pasted "just some words");
  out_atts_opt "resolve_quoted"
    (Prompt_attach.resolve_pasted ("'" ^ root ^ "/img/sp ace.png'"));
  out_atts_opt "resolve_dup"
    (Prompt_attach.resolve_pasted (root ^ "/img/a.png " ^ root ^ "/img/a.png"));
  out_atts_opt "resolve_video_multi"
    (Prompt_attach.resolve_pasted ~video:true
       (root ^ "/img/v15a.mp4 " ^ root ^ "/img/a.png"));
  out_atts_opt "resolve_video_over"
    (Prompt_attach.resolve_pasted ~video:true
       (root ^ "/img/v15a.mp4 " ^ root ^ "/img/v15b.mp4"));
  out_atts_opt "resolve_video_novideo"
    (Prompt_attach.resolve_pasted (root ^ "/img/d.mp4 " ^ root ^ "/img/a.png"));
  out_atts_opt "resolve_fileurl"
    (Prompt_attach.resolve_pasted ("file://" ^ root ^ "/img/sp%20ace.png"));
  out_atts_opt "resolve_empty" (Prompt_attach.resolve_pasted "");
  out_atts_opt "resolve_big_single"
    (Prompt_attach.resolve_pasted (root ^ "/img/big.png"));
  (* oversized_video *)
  out_opt "over_single" (Prompt_attach.oversized_video (root ^ "/img/over.mp4"));
  out_opt "over_exact" (Prompt_attach.oversized_video (root ^ "/img/exact.mp4"));
  out_opt "over_small" (Prompt_attach.oversized_video (root ^ "/img/d.mp4"));
  out_opt "over_multi"
    (Prompt_attach.oversized_video (root ^ "/img/v15a.mp4 " ^ root ^ "/img/v15b.mp4"));
  out_opt "over_cross_image"
    (Prompt_attach.oversized_video (root ^ "/img/big.png " ^ root ^ "/img/d.mp4"));
  out_opt "over_missing"
    (Prompt_attach.oversized_video (root ^ "/img/over.mp4 " ^ root ^ "/img/no.mp4"));
  out_opt "over_txt"
    (Prompt_attach.oversized_video (root ^ "/img/e.txt " ^ root ^ "/img/over.mp4"));
  out_opt "over_dir" (Prompt_attach.oversized_video (root ^ "/img/dir.png"));
  out_opt "over_text" (Prompt_attach.oversized_video "hello world");
  out_opt "over_empty" (Prompt_attach.oversized_video "")

let clipboard () =
  (* which *)
  mkdir_p (root ^ "/binw");
  write_script (root ^ "/binw") "wl-paste" "printf 'x'\n";
  mkdir_p (root ^ "/binw/xclip");
  Unix.putenv "PATH" (root ^ "/binw:/nonexistent");
  out_bool "which_found" (Prompt_attach.which "wl-paste");
  out_bool "which_dir" (Prompt_attach.which "xclip");
  out_bool "which_missing" (Prompt_attach.which "xsel");
  Unix.putenv "PATH" (":" ^ root ^ "/binw" ^ ":");
  out_bool "which_empty_elems" (Prompt_attach.which "wl-paste");
  Unix.putenv "PATH" "";
  out_bool "which_empty_path" (Prompt_attach.which "wl-paste");
  (* run_capture direct *)
  write_script (root ^ "/binr") "echoer" "printf 'hello %s' \"$1\"\n";
  write_script (root ^ "/binr") "failer" "printf 'nope'\nexit 3\n";
  write_script (root ^ "/binr") "sleeper" "/usr/bin/sleep 5\nprintf 'late'\n";
  write_script (root ^ "/binr") "bigout"
    "/bin/dd if=/dev/zero bs=65536 count=336 2>/dev/null | /usr/bin/tr '\\000' 'A'\n";
  write_script (root ^ "/binr") "exactout"
    "/bin/dd if=/dev/zero bs=1048576 count=20 2>/dev/null | /usr/bin/tr '\\000' 'B'\n";
  Unix.putenv "PATH" (root ^ "/binr");
  out_opt "capture_ok" (Prompt_attach.run_capture [| "echoer"; "world" |]);
  out_opt "capture_fail" (Prompt_attach.run_capture [| "failer" |]);
  out_opt "capture_missing" (Prompt_attach.run_capture [| "no-such-tool-xyz" |]);
  out_opt "capture_empty_argv" (Prompt_attach.run_capture [||]);
  out_opt "capture_timeout0"
    (Prompt_attach.run_capture ~timeout:0.0 [| "echoer"; "x" |]);
  out_opt "capture_timeout_neg"
    (Prompt_attach.run_capture ~timeout:(-1.5) [| "echoer"; "x" |]);
  out_opt "capture_sleep_timeout"
    (Prompt_attach.run_capture ~timeout:0.3 [| "sleeper" |]);
  (match Prompt_attach.run_capture [| "bigout" |] with
   | Some s -> out_int "capture_big_len" (String.length s)
   | None -> out_raw "capture_big_len" "none");
  (match Prompt_attach.run_capture [| "exactout" |] with
   | Some s -> out_int "capture_exact_len" (String.length s)
   | None -> out_raw "capture_exact_len" "none");
  (* read_clipboard scenarios; one bin dir each *)
  let scenario name dir setup =
    setup dir;
    Unix.putenv "PATH" dir;
    match Prompt_attach.read_clipboard () with
    | Some (Prompt_attach.Image (mime, data)) ->
        out_raw name ("image:" ^ esc mime ^ "," ^ esc data)
    | Some (Prompt_attach.Text t) -> out_raw name ("text:" ^ esc t)
    | None -> out_raw name "none"
  in
  scenario "clip_wl_image" (root ^ "/clip_a") (fun dir ->
      write_script dir "wl-paste"
        "printf '\\211PNG\\r\\n\\032\\nDATA'\n");
  scenario "clip_xclip_jpeg" (root ^ "/clip_b") (fun dir ->
      write_script dir "wl-paste" "printf 'not an image'\n";
      write_script dir "xclip" "printf '\\377\\330\\377\\340JPEG'\n");
  scenario "clip_wl_text" (root ^ "/clip_c") (fun dir ->
      write_script dir "wl-paste"
        "if [ \"$1\" = \"--type\" ]; then printf 'plain'; else printf 'hello text'; fi\n");
  scenario "clip_xsel_gif" (root ^ "/clip_d") (fun dir ->
      write_script dir "xsel" "printf 'GIF89a....'\n");
  scenario "clip_pngpaste_webp" (root ^ "/clip_e") (fun dir ->
      write_script dir "pngpaste"
        "printf 'RIFF\\004\\000\\000\\000WEBPxx'\n");
  scenario "clip_pbpaste_text" (root ^ "/clip_f") (fun dir ->
      write_script dir "wl-paste" "printf ''\n";
      write_script dir "pbpaste" "printf 'mac text'\n");
  scenario "clip_all_empty" (root ^ "/clip_g") (fun dir ->
      write_script dir "wl-paste" "printf ''\n";
      write_script dir "xclip" "exit 1\n");
  scenario "clip_none" (root ^ "/clip_h") (fun dir -> mkdir_p dir);
  scenario "clip_wl_fail_xclip_text" (root ^ "/clip_i") (fun dir ->
      write_script dir "wl-paste" "exit 2\n";
      write_script dir "xclip"
        "if [ \"$4\" = \"-t\" ]; then printf 'junk'; else printf 'x text'; fi\n");
  scenario "clip_wl_sleep" (root ^ "/clip_j") (fun dir ->
      write_script dir "wl-paste"
        "if [ \"$1\" = \"--type\" ]; then /usr/bin/sleep 5; else printf 'after sleep'; fi\n")

let media () =
  let dir = root ^ "/media1/prompt-media" in
  mkdir_p (root ^ "/media1");
  out_opt "kept_write_png"
    (Prompt_attach.write_kept_media dir "image/png" "UE5HREFUQQ==");
  dump_fs "kept_fs1" (root ^ "/media1");
  (* second write: exists -> touch; age it first to observe *)
  let kept = root ^ "/media1/prompt-media" in
  Array.iter
    (fun n -> set_mtime (Filename.concat kept n) 90000)
    (Sys.readdir kept);
  out_opt "kept_write_again"
    (Prompt_attach.write_kept_media dir "image/png" "UE5HREFUQQ==");
  dump_fs "kept_fs2" (root ^ "/media1");
  out_opt "kept_write_unknown"
    (Prompt_attach.write_kept_media dir "video/x-custom" "aGVsbG8=");
  out_opt "kept_write_bad64"
    (Prompt_attach.write_kept_media dir "image/gif" "!!not-base64!!");
  out_opt "kept_write_partial64"
    (Prompt_attach.write_kept_media dir "image/gif" "aGVsbG8");
  dump_fs "kept_fs3" (root ^ "/media1");
  (* directory parent missing *)
  out_opt "kept_write_noparent"
    (Prompt_attach.write_kept_media (root ^ "/nope/prompt-media") "image/png"
       "UE5HREFUQQ==");
  (* directory is a file *)
  write_file (root ^ "/mediafile") "x";
  out_opt "kept_write_dirfile"
    (Prompt_attach.write_kept_media (root ^ "/mediafile") "image/png"
       "UE5HREFUQQ==");
  dump_fs "kept_fs4" (root ^ "/mediafile");
  (* persistable_entry *)
  let state = root ^ "/state_p" in
  mkdir_p state;
  let e1 =
    entry ~files:[
        chip ~uri:"data:image/png;base64,UE5HREFUQQ==" ~label:"[Image 1]"
          ~start:0 ~stop:9 ();
        chip ~uri:"data:application/pdf;base64,UERG" ~label:"[PDF 1]"
          ~start:10 ~stop:17 ();
        chip ~uri:"https://x/y.png" ~label:"[Image 2]" ~start:18 ~stop:27 ();
      ] "hello"
  in
  out_raw "persist_nopath" (dump_entry (Prompt_attach.persistable_entry state e1));
  dump_fs "persist_fs1" state;
  write_file (root ^ "/local.png") "LOCAL";
  let e2 =
    entry ~files:[
        chip ~uri:"data:image/png;base64,UE5HREFUQQ=="
          ~path:(root ^ "/local.png") ~label:"[Image 1]" ~start:0 ~stop:9 ();
      ] "with local"
  in
  out_raw "persist_local" (dump_entry (Prompt_attach.persistable_entry state e2));
  let gone_path = state ^ "/prompt-media/deadbeef.png" in
  let e3 =
    entry ~files:[
        chip ~uri:"data:image/png;base64,R09ORQ==" ~path:gone_path
          ~label:"[Image 1]" ~start:0 ~stop:9 ();
      ] "gone"
  in
  out_raw "persist_gone" (dump_entry (Prompt_attach.persistable_entry state e3));
  dump_fs "persist_fs2" state;
  let state_bad = root ^ "/state_bad" in
  mkdir_p state_bad;
  write_file (state_bad ^ "/prompt-media") "iamfile";
  out_raw "persist_writefail"
    (dump_entry (Prompt_attach.persistable_entry state_bad e1));
  (* prune *)
  let mk_state name history stash files =
    let st = root ^ "/" ^ name in
    mkdir_p (st ^ "/prompt-media");
    (match history with
     | Some h -> write_file (st ^ "/prompt-history.jsonl") h
     | None -> ());
    (match stash with
     | Some s -> write_file (st ^ "/prompt-stash.jsonl") s
     | None -> ());
    List.iter
      (fun (fname, age) ->
        write_file (st ^ "/prompt-media/" ^ fname) "data";
        set_mtime (st ^ "/prompt-media/" ^ fname) age)
      files;
    st
  in
  let st1 =
    mk_state "prune1"
      (Some "{\"text\":\"see kept1.png here\"}\n")
      (Some "stash mentions kept2.png\n")
      [ ("kept1.png", 90000); ("kept2.png", 90000);
        ("orphan_old.png", 90000); ("orphan_young.png", 80000);
        ("orphan_edge_old.png", 86410); ("orphan_edge_young.png", 86390);
        ("kept1.png.bak", 90000) ]
  in
  mkdir_p (st1 ^ "/prompt-media/subdir");
  set_mtime (st1 ^ "/prompt-media/subdir") 90000;
  Unix.mkfifo (st1 ^ "/prompt-media/fifo_old") 0o644;
  Prompt_attach.prune_prompt_media st1;
  dump_fs "prune_fs1" st1;
  let st2 = mk_state "prune2" None None [ ("orphan.png", 90000) ] in
  Prompt_attach.prune_prompt_media st2;
  dump_fs "prune_fs2" st2;
  let st3 = root ^ "/prune3" in
  mkdir_p (st3 ^ "/prompt-media");
  mkdir_p (st3 ^ "/prompt-history.jsonl");
  write_file (st3 ^ "/prompt-media/orphan.png") "data";
  set_mtime (st3 ^ "/prompt-media/orphan.png") 90000;
  Prompt_attach.prune_prompt_media st3;
  dump_fs "prune_fs3" st3;
  let st4 = root ^ "/prune4" in
  mkdir_p (st4 ^ "/prompt-media");
  mkdir_p (st4 ^ "/prompt-stash.jsonl");
  write_file (st4 ^ "/prompt-media/orphan.png") "data";
  set_mtime (st4 ^ "/prompt-media/orphan.png") 90000;
  Prompt_attach.prune_prompt_media st4;
  dump_fs "prune_fs4" st4;
  Prompt_attach.prune_prompt_media (root ^ "/prune_missing");
  out_raw "prune_missing_done" "ok";
  let st5 = root ^ "/prune5" in
  mkdir_p (st5 ^ "/prompt-media");
  Prompt_attach.prune_prompt_media st5;
  dump_fs "prune_fs5" st5

let history_json () =
  let full =
    entry ~mode:Tui_input.Shell
      ~pasted:[ { Tui_input.text = "pasted \"text\"\nline2";
                  label = "[Pasted ~2 lines]"; start = 3; stop = 20 } ]
      ~mentions:[
        mention Tui_input.Agent "builder" 0 8 "@builder";
        mention Tui_input.Skill "review" 9 16 "@review";
        mention Tui_input.File "src/main.ml" 17 29 "@src/main.ml";
        mention Tui_input.Reference "docs/spec.md" 30 43 "@docs/spec.md";
      ]
      ~files:[
        chip ~uri:"data:image/png;base64,AA==" ~name:"a.png"
          ~path:"/tmp/a.png" ~label:"[Image 1]" ~start:44 ~stop:53 ();
        chip ~uri:"file:///tmp/b.mp4" ~label:"[Video 1]" ~start:54 ~stop:63 ();
      ]
      "hello \"world\" \xc3\xa9\x01"
  in
  out "entry_json_full" (Json.to_string (Prompt_attach.entry_to_json full));
  out "entry_json_empty"
    (Json.to_string (Prompt_attach.entry_to_json (entry "")));
  out "entry_json_normal"
    (Json.to_string
       (Prompt_attach.entry_to_json
          (entry ~files:[ chip ~uri:"u" ~label:"l" ~start:0 ~stop:1 () ]
             "plain")));
  let parse_json s =
    match Json.parse s with Ok j -> j | Error _ -> Json.Null
  in
  List.iteri
    (fun i s ->
      out_entry_result (Printf.sprintf "entry_of_%d" i)
        (fun () -> Prompt_attach.entry_of_json (parse_json s)))
    [ "{\"text\":\"hi\",\"pasted\":[]}";
      "{\"text\":\"hi\"}";
      "{\"pasted\":[]}";
      "{\"text\":5,\"pasted\":[]}";
      "{\"text\":\"hi\",\"pasted\":[{\"text\":\"p\",\"source\":{\"start\":1,\"end\":4,\"text\":\"[P]\"}},{\"bad\":1},{\"text\":\"q\"}]}";
      "{\"text\":\"hi\",\"pasted\":[],\"files\":[{\"uri\":\"data:image/png;base64,AA\",\"mention\":{\"start\":0,\"end\":9,\"text\":\"[Image 1]\"},\"name\":\"a.png\",\"path\":\"/tmp/a.png\"},{\"uri\":\"file:///x.mp4\"},{\"nouri\":1}]}";
      "{\"text\":\"hi\",\"pasted\":[],\"files\":[{\"uri\":\"file:///src/main.ml\",\"mention\":{\"start\":0,\"end\":12,\"text\":\"@src/main.ml\"},\"name\":\"src/main.ml\"},{\"uri\":\"file:///y\",\"mention\":{\"start\":13,\"end\":15,\"text\":\"@y\"}}]}";
      "{\"text\":\"hi\",\"pasted\":[],\"agents\":[{\"name\":\"builder\",\"mention\":{\"start\":0,\"end\":8,\"text\":\"@builder\"}}],\"skills\":[{\"id\":\"review\",\"mention\":{\"start\":9,\"end\":16,\"text\":\"@review\"}}],\"mode\":\"shell\"}";
      "{\"text\":\"hi\",\"pasted\":[],\"mode\":\"other\"}";
      "{\"text\":\"hi\",\"pasted\":[{\"text\":\"p\",\"source\":{\"start\":1.5,\"end\":4,\"text\":\"[P]\"}}]}";
      "{\"text\":\"hi\",\"pasted\":[],\"files\":[{\"uri\":\"u\",\"mention\":{\"start\":\"3\",\"end\":9,\"text\":\"[Image 1]\"}}]}";
      "{\"text\":\"first\",\"text\":\"second\",\"pasted\":[]}";
      "{\"text\":\"hi\",\"pasted\":[],\"files\":\"nope\",\"agents\":{}}";
      "{\"text\":\"hi\",\"pasted\":[],\"agents\":[{\"mention\":{\"start\":0,\"end\":1,\"text\":\"@x\"}},{\"name\":\"y\"}]}";
      "[1,2,3]";
      "\"just a string\"" ];
  (* constructed Json.Number values int_of_string sees directly *)
  let num_entry raw =
    Json.Object
      [ ("text", Json.String "n");
        ( "pasted",
          Json.Array
            [ Json.Object
                [ ("text", Json.String "p");
                  ( "source",
                    Json.Object
                      [ ("start", Json.Number raw);
                        ("end", Json.Number "9");
                        ("text", Json.String "[P]") ] ) ] ] ) ]
  in
  List.iteri
    (fun i raw ->
      out_entry_result (Printf.sprintf "entry_num_%d" i)
        (fun () -> Prompt_attach.entry_of_json (num_entry raw)))
    [ "0x10"; "0o17"; "1_000"; "+5"; "4611686018427387903";
      "4611686018427387904"; "0x4000000000000000"; "1e3"; "" ];
  (* parse_history *)
  out_entries_result "parse_hist_mixed" (fun () ->
      Prompt_attach.parse_history
        "{\"text\":\"one\",\"pasted\":[]}\nnot json\n\n{\"text\":\"two\",\"pasted\":[],\"mode\":\"shell\"}\n{\"bad\":1}\n");
  out_entries_result "parse_hist_empty" (fun () ->
      Prompt_attach.parse_history "");
  out_entries_result "parse_hist_crlf" (fun () ->
      Prompt_attach.parse_history "{\"text\":\"one\",\"pasted\":[]}\r\n");
  let many =
    String.concat ""
      (List.init 55 (fun i ->
           Printf.sprintf "{\"text\":\"e%d\",\"pasted\":[]}\n" i))
  in
  out_entries_result "parse_hist_cap" (fun () ->
      Prompt_attach.parse_history many);
  out_entries_result "parse_hist_raised" (fun () ->
      Prompt_attach.parse_history
        "{\"text\":\"ok\",\"pasted\":[]}\n{\"text\":\"bad\",\"pasted\":[{\"text\":\"p\",\"source\":{\"start\":1.5,\"end\":2,\"text\":\"x\"}}]}\n")

let history_fs () =
  let st = root ^ "/hist1" in
  mkdir_p st;
  out_entries_result "load_missing" (fun () -> Prompt_attach.load_history st);
  dump_fs "load_missing_fs" st;
  write_file (st ^ "/prompt-history.jsonl")
    "{\"text\":\"one\",\"pasted\":[]}\ngarbage\n{\"text\":\"two\",\"pasted\":[]}\n";
  out_entries_result "load_heal" (fun () -> Prompt_attach.load_history st);
  dump_fs "load_heal_fs" st;
  write_file (st ^ "/prompt-history.jsonl") "garbage only\n";
  out_entries_result "load_invalid" (fun () -> Prompt_attach.load_history st);
  dump_fs "load_invalid_fs" st;
  write_file (st ^ "/prompt-history.jsonl") "";
  out_entries_result "load_empty" (fun () -> Prompt_attach.load_history st);
  dump_fs "load_empty_fs" st;
  (* append *)
  let st2 = root ^ "/hist2" in
  mkdir_p st2;
  let e1 = entry "first" in
  let e2 = entry ~mode:Tui_input.Shell "second" in
  out_entries_result "append_first" (fun () ->
      Prompt_attach.append_history st2 [] e1);
  dump_fs "append_fs1" st2;
  out_entries_result "append_dup" (fun () ->
      Prompt_attach.append_history st2 [ e1 ] e1);
  dump_fs "append_fs2" st2;
  out_entries_result "append_second" (fun () ->
      Prompt_attach.append_history st2 [ e1 ] e2);
  dump_fs "append_fs3" st2;
  (* append with data image: persistable keeps media *)
  let e_img =
    entry ~files:[
        chip ~uri:"data:image/png;base64,UE5HREFUQQ==" ~label:"[Image 1]"
          ~start:0 ~stop:9 ();
      ] "with image"
  in
  out_entries_result "append_image" (fun () ->
      Prompt_attach.append_history st2 [ e1; e2 ] e_img);
  dump_fs "append_fs4" st2;
  (* append cap trim *)
  let st3 = root ^ "/hist3" in
  mkdir_p (st3 ^ "/prompt-media");
  write_file (st3 ^ "/prompt-media/orphan.png") "data";
  set_mtime (st3 ^ "/prompt-media/orphan.png") 90000;
  let fifty = List.init 50 (fun i -> entry (Printf.sprintf "e%d" i)) in
  out_entries_result "append_trim" (fun () ->
      Prompt_attach.append_history st3 fifty (entry "newest"));
  dump_fs "append_trim_fs" st3;
  (* history path is a directory *)
  let st4 = root ^ "/hist4" in
  mkdir_p (st4 ^ "/prompt-history.jsonl");
  out_entries_result "load_dir" (fun () -> Prompt_attach.load_history st4);
  out_entries_result "append_dir" (fun () ->
      Prompt_attach.append_history st4 [] e1);
  dump_fs "hist_dir_fs" st4;
  (* write_history direct *)
  let wp = root ^ "/written.jsonl" in
  Prompt_attach.write_history wp [ e1; e2 ];
  out "write_history_content" (read_whole wp);
  Prompt_attach.write_history (root ^ "/no-dir/written.jsonl") [ e1 ];
  out_bool "write_history_noparent" (Sys.file_exists (root ^ "/no-dir/written.jsonl"))

let payloads () =
  write_file (root ^ "/pay/a.png") "PNGDATA";
  write_file (root ^ "/pay/b.mp4") "VID";
  write_file (root ^ "/pay/c.xyz") "XYZ";
  write_file (root ^ "/pay/d") "NOEXT";
  write_file (root ^ "/pay/e.pdf") "%PDF";
  write_file (root ^ "/pay/f.svg") "<svg/>";
  let kept name f = out_opt name (Prompt_attach.kept_uri f) in
  kept "kept_nonfile"
    (chip ~uri:"data:image/png;base64,AA==" ~label:"[Image 1]" ~start:0 ~stop:9 ());
  kept "kept_nopath"
    (chip ~uri:"file:///pay/a.png" ~label:"[Image 1]" ~start:0 ~stop:9 ());
  kept "kept_png"
    (chip ~uri:("file://" ^ root ^ "/pay/a.png") ~path:(root ^ "/pay/a.png")
       ~label:"[Image 1]" ~start:0 ~stop:9 ());
  kept "kept_mp4"
    (chip ~uri:("file://" ^ root ^ "/pay/b.mp4") ~path:(root ^ "/pay/b.mp4")
       ~label:"[Video 1]" ~start:0 ~stop:9 ());
  kept "kept_xyz"
    (chip ~uri:("file://" ^ root ^ "/pay/c.xyz") ~path:(root ^ "/pay/c.xyz")
       ~label:"[Video 1]" ~start:0 ~stop:9 ());
  kept "kept_noext"
    (chip ~uri:("file://" ^ root ^ "/pay/d") ~path:(root ^ "/pay/d")
       ~label:"[Video 1]" ~start:0 ~stop:9 ());
  kept "kept_pdf"
    (chip ~uri:("file://" ^ root ^ "/pay/e.pdf") ~path:(root ^ "/pay/e.pdf")
       ~label:"[PDF 1]" ~start:0 ~stop:7 ());
  kept "kept_svg"
    (chip ~uri:("file://" ^ root ^ "/pay/f.svg") ~path:(root ^ "/pay/f.svg")
       ~label:"[Image 1]" ~start:0 ~stop:9 ());
  kept "kept_missing"
    (chip ~uri:("file://" ^ root ^ "/pay/no.png") ~path:(root ^ "/pay/no.png")
       ~label:"[Image 1]" ~start:0 ~stop:9 ());
  let files_json name files =
    match Prompt_attach.files_json files with
    | Some items ->
        out_raw name ("some:[" ^ String.concat "," (List.map dump_msg items) ^ "]")
    | None -> out_raw name "none"
  in
  files_json "files_json_empty" [];
  files_json "files_json_mixed"
    [ chip ~uri:"data:image/png;base64,AA==" ~name:"a.png" ~label:"[Image 1]"
        ~start:0 ~stop:9 ();
      chip ~uri:("file://" ^ root ^ "/pay/no.png") ~path:(root ^ "/pay/no.png")
        ~label:"[Image 2]" ~start:10 ~stop:19 ();
      chip ~uri:("file://" ^ root ^ "/pay/b.mp4") ~path:(root ^ "/pay/b.mp4")
        ~label:"[Video 1]" ~start:20 ~stop:29 () ];
  files_json "files_json_alldropped"
    [ chip ~uri:("file://" ^ root ^ "/pay/no.png") ~path:(root ^ "/pay/no.png")
        ~label:"[Image 1]" ~start:0 ~stop:9 () ];
  let mentions =
    [ mention Tui_input.Agent "builder" 0 8 "@builder";
      mention Tui_input.Skill "review" 9 16 "@review";
      mention Tui_input.File "src/main.ml" 17 29 "@src/main.ml";
      mention Tui_input.Reference "/abs/spec.md" 30 43 "@/abs/spec.md";
      mention Tui_input.Agent "tester" 44 51 "@tester" ]
  in
  out_raw "agents_json"
    ("[" ^ String.concat ","
       (List.map dump_msg (Prompt_attach.agents_json mentions)) ^ "]");
  out_raw "skills_json"
    ("[" ^ String.concat ","
       (List.map dump_msg (Prompt_attach.skills_json mentions)) ^ "]");
  out_raw "mention_files_json"
    ("[" ^ String.concat ","
       (List.map dump_msg (Prompt_attach.mention_files_json mentions)) ^ "]");
  out_raw "agents_json_empty"
    ("[" ^ String.concat ","
       (List.map dump_msg (Prompt_attach.agents_json [])) ^ "]")

let () =
  if Array.length Sys.argv > 1 && Sys.argv.(1) = "unset" then begin
    Unix.chdir root;
    out_bool "which_unset_path" (Prompt_attach.which "wl-paste");
    (match Prompt_attach.read_clipboard () with
     | Some _ -> out_raw "clip_unset_path" "some"
     | None -> out_raw "clip_unset_path" "none")
  end
  else begin
    rm_rf root;
    mkdir_p root;
    Unix.chdir root;
    pure ();
    fs_read ();
    clipboard ();
    media ();
    history_json ();
    history_fs ();
    payloads ()
  end
