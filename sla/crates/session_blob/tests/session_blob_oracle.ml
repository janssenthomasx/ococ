(* Differential oracle for session_blob: real
   lib/session_blob.ml over verbatim faces (mime base64,
   bedrock sha256) and a Message slice stub; stage runs
   against a real temp filesystem. *)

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

let line label value = Printf.printf "%s=%s\n" label (esc value)
let bool_s b = if b then "true" else "false"
let opt_s = function Some s -> s | None -> "<none>"

let hex_of s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) s;
  Buffer.contents buf

let rec canon = function
  | Message.Null -> "null"
  | Message.Bool b -> bool_s b
  | Message.Int n -> "num:" ^ string_of_int n
  | Message.Float f -> "num:" ^ string_of_float f
  | Message.String s -> "str:" ^ s
  | Message.Array items -> "[" ^ String.concat "," (List.map canon items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> k ^ ":" ^ canon v) fields)
      ^ "}"

let tc_s = function
  | Message.ToolText { text } -> "text:" ^ text
  | Message.ToolFile { uri; mime; name } ->
      Printf.sprintf "file:%s|%s|%s" uri mime (opt_s name)

let tool_s (tool : Message.tool) =
  let state, items =
    match tool.state with
    | Message.Streaming _ -> ("streaming", [])
    | Message.Running _ -> ("running", [])
    | Message.Completed s -> ("completed", s.content)
    | Message.Error s -> ("error", Option.value s.content ~default:[])
  in
  Printf.sprintf "tool(%s)[%s]" state (String.concat "," (List.map tc_s items))

let msg_s = function
  | Message.System _ -> "other"
  | Message.User m -> (
      match m.files with
      | None -> "user[<none>]"
      | Some files -> "user[" ^ String.concat "," (List.map canon files) ^ "]")
  | Message.Assistant m ->
      "asst["
      ^ String.concat ","
          (List.map
             (function
               | Message.Tool tool -> tool_s tool
               | Message.Text _ | Message.Other -> "textpart")
             m.content)
      ^ "]"

let blobs_s blobs =
  String.concat "~"
    (List.map
       (fun (b : Session_blob.blob) ->
         Printf.sprintf "%s|%s|%s|%s" b.hash b.mime (opt_s b.name)
           (hex_of b.bytes))
       blobs)

let split_case label message =
  let stored, blobs = Session_blob.split message in
  line label (msg_s stored ^ "||" ^ blobs_s blobs)

let refs_case label message =
  line label
    (String.concat "~"
       (List.map
          (fun (h, m, n) -> Printf.sprintf "%s|%s|%s" h m (opt_s n))
          (Session_blob.refs_of message)))

let file_img =
  Message.Object
    [
      ("mime", Message.String "image/png");
      ("data", Message.String "aGVsbG8=");
      ("name", Message.String "a.png");
      ("extra", Message.Int 1);
    ]

let file_text =
  Message.Object
    [ ("mime", Message.String "text/plain"); ("data", Message.String "aGk=") ]

let file_dir =
  Message.Object
    [
      ("mime", Message.String "application/x-directory");
      ("data", Message.String "");
    ]

let file_nomime = Message.Object [ ("data", Message.String "AA==") ]

let file_dup =
  Message.Object
    [
      ("mime", Message.String "image/png");
      ("uri", Message.String "old");
      ("data", Message.String "aGVsbG8=");
    ]

let file_mimenum =
  Message.Object
    [ ("mime", Message.Int 3); ("data", Message.String "AA==") ]

let file_ref uri mime name =
  Message.Object
    (("uri", Message.String uri)
    :: ("mime", Message.String mime)
    :: (match name with Some n -> [ ("name", Message.String n) ] | None -> []))

let user files = Message.User { files = Some files }

let tc_text t = Message.ToolText { text = t }

let tc_file uri mime name = Message.ToolFile { uri; mime; name }

let tool_part state = Message.Tool { Message.state }

let completed items =
  Message.Completed { input = []; content = items; metadata = None }

let error_state content =
  Message.Error
    { input = []; error = { Message.message = "e" }; content; metadata = None }

(* --- stage observables --- *)

let root = "/tmp/ococ-sb-oracle"

let rm_rf path =
  let rec go p =
    if Sys.file_exists p then
      if Sys.is_directory p then begin
        Array.iter (fun e -> go (Filename.concat p e)) (Sys.readdir p);
        Unix.rmdir p
      end
      else Sys.remove p
  in
  go path

let read_file path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

let write_file path contents perm =
  let oc = open_out_bin path in
  output_string oc contents;
  close_out oc;
  Unix.chmod path perm

let stage_obs ~blob_dir (blob : Session_blob.blob) =
  let target = Filename.concat blob_dir blob.hash in
  match Session_blob.stage ~blob_dir blob with
  | Ok () ->
      let exists = Sys.file_exists target in
      let mode =
        if exists then (Unix.stat target).Unix.st_perm else -1
      in
      let bytes = if exists then hex_of (read_file target) else "" in
      let part_left =
        Sys.file_exists (Filename.concat blob_dir "oraclepart.part")
      in
      Printf.sprintf "true||%s|%d|%s|%s" (bool_s exists) mode bytes
        (bool_s part_left)
  | Error message ->
      let exists = Sys.file_exists target in
      let part_left =
        Sys.file_exists (Filename.concat blob_dir "oraclepart.part")
      in
      Printf.sprintf "false|%s|%s|-1||%s" message (bool_s exists)
        (bool_s part_left)

let hello_blob : Session_blob.blob =
  {
    hash = Session_blob.hash_of_bytes "hello";
    bytes = "hello";
    mime = "image/png";
    name = Some "a.png";
  }

let () =
  split_case "s_user_image"
    (user
       [
         file_img;
         file_text;
         file_dir;
         file_nomime;
         Message.String "notobject";
         file_dup;
         file_mimenum;
       ]);
  split_case "s_user_none" (Message.User { files = None });
  split_case "s_user_empty" (user []);

  split_case "s_assistant"
    (Message.Assistant
       {
         content =
           [
             Message.Text { text = "hi" };
             tool_part
               (completed
                  [
                    tc_text "t";
                    tc_file "data:image/png;base64,aGVsbG8=" "image/png"
                      (Some "x");
                    tc_file "https://x/y" "image/png" None;
                  ]);
             tool_part
               (error_state
                  (Some [ tc_file "data:;base64,AA==" "image/png" None ]));
             tool_part (error_state None);
             tool_part (Message.Streaming { input = "" });
             tool_part
               (Message.Running { input = []; metadata = []; data = None });
           ];
       });

  split_case "s_data_uri_edges"
    (Message.Assistant
       {
         content =
           [
             tool_part
               (completed
                  [
                    tc_file "data:text/plain;base64,aGk=" "text/plain" None;
                    tc_file "data:base64,aGk=" "image/png" None;
                    tc_file "data:;BASE64,aGk=" "image/png" None;
                    tc_file "data:x;base64" "image/png" None;
                    tc_file "data:,aGk=" "image/png" None;
                    tc_file "dat:a;base64,x" "image/png" None;
                    tc_file "data:;base64," "image/png" None;
                  ]);
           ];
       });

  split_case "s_other" (Message.System { text = "sys" });

  split_case "s_dedup_order"
    (user
       [
         Message.Object
           [
             ("mime", Message.String "image/png");
             ("data", Message.String "QQ==");
           ];
         Message.Object
           [
             ("mime", Message.String "image/jpeg");
             ("data", Message.String "QUE=");
           ];
         file_img;
         Message.Object
           [
             ("mime", Message.String "image/png");
             ("data", Message.String "QQ==");
           ];
       ]);

  let h1 = String.make 64 'a' in
  let h2 = String.make 64 'b' in
  let h3 = String.make 64 'c' in
  refs_case "r_user"
    (user
       [
         file_ref ("media:" ^ h1) "image/png" (Some "a");
         file_ref "media:xyz" "image/png" None;
         file_ref ("media:" ^ h1) "image/jpeg" None;
         Message.Object [ ("mime", Message.String "image/png") ];
         Message.Object [ ("uri", Message.String ("media:" ^ h2)) ];
         Message.String "str";
       ]);
  refs_case "r_assistant"
    (Message.Assistant
       {
         content =
           [
             tool_part
               (completed
                  [
                    tc_file ("media:" ^ h3) "image/png" (Some "n");
                    tc_text "x";
                  ]);
             tool_part
               (error_state
                  (Some [ tc_file ("media:" ^ h3) "image/jpeg" None ]));
             tool_part (Message.Streaming { input = "" });
           ];
       });
  refs_case "r_other" (Message.System { text = "sys" });

  line "hash_ok" (opt_s (Session_blob.hash_of_ref ("media:" ^ h1)));
  line "hash_short"
    (opt_s (Session_blob.hash_of_ref ("media:" ^ String.sub h1 0 63)));
  line "hash_upper"
    (opt_s (Session_blob.hash_of_ref ("media:" ^ String.make 64 'A')));
  line "hash_bare" (opt_s (Session_blob.hash_of_ref "media:"));
  line "hash_prefix" (opt_s (Session_blob.hash_of_ref ("xmedia:" ^ h1)));
  line "is_hash_digits" (bool_s (Session_blob.is_hash (String.make 64 '0')));
  line "is_hash_g" (bool_s (Session_blob.is_hash (String.make 64 'g')));
  line "ref_of" (Session_blob.ref_of_hash h1);

  line "b64_empty" (hex_of (Mime.base64_decode ""));
  line "b64_qq" (hex_of (Mime.base64_decode "QQ=="));
  line "b64_que" (hex_of (Mime.base64_decode "QUE="));
  line "b64_qufb" (hex_of (Mime.base64_decode "QUFB"));
  line "b64_six" (hex_of (Mime.base64_decode "QUFBQQ"));
  line "b64_eq_mid" (hex_of (Mime.base64_decode "QU=FB"));
  line "b64_hashes" (hex_of (Mime.base64_decode "####"));
  line "b64_two" (hex_of (Mime.base64_decode "QQ"));
  line "sha_empty" (Session_blob.hash_of_bytes "");
  line "sha_abc" (Session_blob.hash_of_bytes "abc");
  line "sha_hello" (Session_blob.hash_of_bytes "hello");

  rm_rf root;
  Unix.mkdir root 0o755;
  let fresh_dir = Filename.concat root "fresh/nested" in
  line "st_fresh" (stage_obs ~blob_dir:fresh_dir hello_blob);

  let existing_dir = Filename.concat root "existing" in
  Unix.mkdir existing_dir 0o755;
  write_file (Filename.concat existing_dir hello_blob.hash) "hello" 0o600;
  line "st_existing" (stage_obs ~blob_dir:existing_dir hello_blob);

  let blocker = Filename.concat root "blocker" in
  write_file blocker "x" 0o644;
  line "st_mkdir_fail"
    (stage_obs ~blob_dir:(Filename.concat blocker "sub") hello_blob);

  let open_dir = Filename.concat root "openfail" in
  Unix.mkdir open_dir 0o755;
  write_file (Filename.concat open_dir "oraclepart.part") "stale" 0o644;
  line "st_open_fail" (stage_obs ~blob_dir:open_dir hello_blob);

  let blob2 : Session_blob.blob =
    {
      hash = Session_blob.hash_of_bytes "A";
      bytes = "A";
      mime = "image/png";
      name = None;
    }
  in
  let all_dir = Filename.concat root "all" in
  (match Session_blob.stage_all ~blob_dir:all_dir [ hello_blob; blob2 ] with
   | Ok () -> line "stage_all_ok" "true|2"
   | Error m -> line "stage_all_ok" ("false|" ^ m));
  (match
     Session_blob.stage_all
       ~blob_dir:(Filename.concat blocker "sub")
       [ hello_blob; blob2 ]
   with
   | Ok () -> line "stage_all_fail" "true||0"
   | Error m -> line "stage_all_fail" ("false|" ^ m ^ "|1"));

  let msgx = user [ file_img ] in
  (match Session_blob.externalize ~enabled:false ~blob_dir:all_dir msgx with
   | Ok (stored, blobs) ->
       line "x_disabled"
         ("true|" ^ msg_s stored ^ "||" ^ blobs_s blobs)
   | Error m -> line "x_disabled" ("false|" ^ m));
  let x_dir = Filename.concat root "x" in
  (match Session_blob.externalize ~enabled:true ~blob_dir:x_dir msgx with
   | Ok (stored, blobs) ->
       line "x_enabled" ("true|" ^ msg_s stored ^ "||" ^ blobs_s blobs)
   | Error m -> line "x_enabled" ("false|" ^ m));
  (match
     Session_blob.externalize ~enabled:true
       ~blob_dir:(Filename.concat blocker "sub") msgx
   with
   | Ok _ -> line "x_stage_fail" "true|"
   | Error m -> line "x_stage_fail" ("false|" ^ m))
