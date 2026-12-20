(* Blob_store oracle: real lib/blob_store.ml over a temp dir,
   stub Sqlite_store/Message/Provider_bedrock faces, real
   Json/Mime. Canonical lines mirror the SLA harness. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let show_error = function
  | Blob_store.Not_found _ as e -> "notfound:" ^ esc (Blob_store.error_message e)
  | Blob_store.In_use _ as e -> "inuse:" ^ esc (Blob_store.error_message e)
  | Blob_store.Invalid_cursor as e -> "invalidcursor:" ^ esc (Blob_store.error_message e)
  | Blob_store.Unavailable message ->
      let prefix =
        match String.rindex_opt message ':' with
        | Some i -> String.sub message 0 (i + 1)
        | None -> message
      in
      "unavailable:" ^ esc prefix

let show_info json = esc (Json.to_string json)

let b64url_encode s =
  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_" in
  let buf = Buffer.create 32 in
  let n = String.length s in
  let rec go i =
    if i < n then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < n then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < n then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < n then Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < n then Buffer.add_char buf alphabet.[c land 63];
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let () =
  let dir = Filename.concat (Sys.getcwd ()) "blobdir" in
  let db = () in
  let set_now ms = Sqlite_store.clock := Int64.of_int ms in
  let print_stage label bytes =
    match Blob_store.stage dir bytes with
    | Ok hash -> Printf.printf "%s ok %s\n" label hash
    | Error e -> Printf.printf "%s err %s\n" label (show_error e)
  in
  let print_write label ?session_id ?name ?mime bytes =
    match Blob_store.write db dir ?session_id ?name ?mime bytes with
    | Ok info -> Printf.printf "%s ok %s\n" label (show_info info)
    | Error e -> Printf.printf "%s err %s\n" label (show_error e)
  in
  let id_of info =
    match Json.find "id" info with Some (Json.String id) -> id | _ -> "?"
  in
  (* probes *)
  Printf.printf "is_hash %b %b %b\n"
    (Blob_store.is_hash (String.make 64 'a'))
    (Blob_store.is_hash (String.make 64 'A'))
    (Blob_store.is_hash (String.make 63 'a'));
  Printf.printf "is_id %b %b %b\n"
    (Blob_store.is_id "blob_0123456789abABCDEFGHIJKLMN")
    (Blob_store.is_id "blob_0123456789abABCDEFGHIJKLM")
    (Blob_store.is_id "blob_0123456789abABCDEFGHIJKLM-");
  Printf.printf "errmsg %s | %s | %s | %s\n"
    (esc (Blob_store.error_message (Blob_store.Not_found "x")))
    (esc (Blob_store.error_message (Blob_store.In_use "y")))
    (esc (Blob_store.error_message Blob_store.Invalid_cursor))
    (esc (Blob_store.error_message (Blob_store.Unavailable "z")));
  (* stage *)
  print_stage "stage1" "hello";
  print_stage "stage2" "hello";
  print_stage "stage3" "world!";
  (* writes *)
  set_now 1000;
  let info1 =
    match Blob_store.write db dir ~session_id:"ses1" ~name:"a.txt" ~mime:"text/plain" "hello blob" with
    | Ok info -> Printf.printf "write1 ok %s\n" (show_info info); info
    | Error e -> Printf.printf "write1 err %s\n" (show_error e); Json.Null
  in
  let id1 = id_of info1 in
  set_now 1001;
  let png = "\137PNG\r\n\026\nrest-of-png" in
  print_write "write2" ~session_id:"ses1" ~mime:"image/jpeg" png;
  set_now 1002;
  let info3 =
    match Blob_store.write db dir "\001\002\003binary" with
    | Ok info -> Printf.printf "write3 ok %s\n" (show_info info); info
    | Error e -> Printf.printf "write3 err %s\n" (show_error e); Json.Null
  in
  let id3 = id_of info3 in
  set_now 1003;
  print_write "write4" ~session_id:"ses2" ~mime:"audio/mpeg" "audiobytes";
  (* get / content *)
  (match Blob_store.get db id1 with
   | Ok info -> Printf.printf "get1 ok %s\n" (show_info info)
   | Error e -> Printf.printf "get1 err %s\n" (show_error e));
  (match Blob_store.get db "blob_0000000000000000000000000" with
   | Ok info -> Printf.printf "getmissing ok %s\n" (show_info info)
   | Error e -> Printf.printf "getmissing err %s\n" (show_error e));
  let print_content label id range =
    match Blob_store.content db dir id ?range () with
    | Ok (_, bytes) -> Printf.printf "%s ok %s\n" label (esc bytes)
    | Error e -> Printf.printf "%s err %s\n" label (show_error e)
  in
  print_content "content1" id1 None;
  print_content "content2" id1 (Some (2, 3));
  print_content "content3" id1 (Some (8, 99));
  print_content "content4" id1 (Some (50, 3));
  print_content "content5" "blob_0000000000000000000000000" None;
  (* list *)
  let print_list label ?session_id ?mime ?limit ?cursor () =
    match Blob_store.list db ?session_id ?mime ?limit ?cursor () with
    | Ok (items, prev, next) ->
        Printf.printf "%s ok [%s] prev=%s next=%s\n" label
          (String.concat ";" (List.map show_info items))
          (match prev with Some c -> c | None -> "-")
          (match next with Some c -> c | None -> "-");
        (prev, next)
    | Error e ->
        Printf.printf "%s err %s\n" label (show_error e);
        (None, None)
  in
  let _ = print_list "listall" () in
  let _, next1 = print_list "listlimit2" ~limit:2 () in
  let prev2, _ = print_list "listpage2" ?cursor:next1 () in
  let _ = print_list "listback" ?cursor:prev2 () in
  let _ = print_list "listsession" ~session_id:"ses1" () in
  let _ = print_list "listmime" ~mime:"image/" () in
  let _ = print_list "listbadcursor" ~cursor:"!!!" () in
  let bad_id_cursor =
    b64url_encode "{\"time\":1000,\"id\":\"nope\",\"direction\":\"next\"}"
  in
  let _ = print_list "listbadid" ~cursor:bad_id_cursor () in
  let bad_time_cursor =
    b64url_encode
      (Printf.sprintf "{\"time\":\"x\",\"id\":\"%s\",\"direction\":\"next\"}" id1)
  in
  let _ = print_list "listbadtime" ~cursor:bad_time_cursor () in
  (* update *)
  set_now 2000;
  (match Blob_store.update db id1 ~name:"b.txt" () with
   | Ok info -> Printf.printf "update1 ok %s\n" (show_info info)
   | Error e -> Printf.printf "update1 err %s\n" (show_error e));
  set_now 2001;
  (match Blob_store.update db id1 ~metadata:(Json.Object [ ("k", Json.Number "7") ]) () with
   | Ok info -> Printf.printf "update2 ok %s\n" (show_info info)
   | Error e -> Printf.printf "update2 err %s\n" (show_error e));
  (match Blob_store.update db id1 () with
   | Ok info -> Printf.printf "update3 ok %s\n" (show_info info)
   | Error e -> Printf.printf "update3 err %s\n" (show_error e));
  (match Blob_store.update db "blob_0000000000000000000000000" ~name:"x" () with
   | Ok info -> Printf.printf "update4 ok %s\n" (show_info info)
   | Error e -> Printf.printf "update4 err %s\n" (show_error e));
  (* injected rows for kind shapes *)
  let inject id mime width height duration metadata =
    Sqlite_store.rows :=
      !(Sqlite_store.rows)
      @ [
          [
            Some id; None; Some (String.make 64 'b'); Some mime; Some "5";
            None; width; height; duration; metadata; Some "3000"; Some "3001";
          ];
        ];
    let oc = open_out_bin (Filename.concat dir (String.make 64 'b')) in
    output_string oc "12345";
    close_out oc
  in
  inject "blob_1111111111111111111111111" "image/png" (Some "640") (Some "480") None (Some "{\"a\":[1,2]}");
  inject "blob_2222222222222222222222222" "video/mp4" (Some "320") (Some "240") (Some "9000") (Some "not json");
  inject "blob_3333333333333333333333333" "audio/ogg" None None (Some "1234") None;
  inject "blob_4444444444444444444444444" "image/gif" (Some "10") None None None;
  let print_get label id =
    match Blob_store.get db id with
    | Ok info -> Printf.printf "%s ok %s\n" label (show_info info)
    | Error e -> Printf.printf "%s err %s\n" label (show_error e)
  in
  print_get "getimg" "blob_1111111111111111111111111";
  print_get "getvid" "blob_2222222222222222222222222";
  print_get "getaud" "blob_3333333333333333333333333";
  print_get "getgif" "blob_4444444444444444444444444";
  (* remove / refs / shared hash *)
  Sqlite_store.refs := [ id1 ];
  (match Blob_store.remove db dir id1 with
   | Ok () -> Printf.printf "remove1 ok\n"
   | Error e -> Printf.printf "remove1 err %s\n" (show_error e));
  Sqlite_store.refs := [];
  set_now 4000;
  let info5 =
    match Blob_store.write db dir "hello blob" with
    | Ok info -> Printf.printf "write5 ok %s\n" (show_info info); info
    | Error e -> Printf.printf "write5 err %s\n" (show_error e); Json.Null
  in
  let id5 = id_of info5 in
  (match Blob_store.remove db dir id1 with
   | Ok () -> Printf.printf "remove2 ok\n"
   | Error e -> Printf.printf "remove2 err %s\n" (show_error e));
  print_content "content6" id5 None;
  (match Blob_store.remove db dir id5 with
   | Ok () -> Printf.printf "remove3 ok\n"
   | Error e -> Printf.printf "remove3 err %s\n" (show_error e));
  print_content "content7" id5 None;
  (match Blob_store.remove db dir id5 with
   | Ok () -> Printf.printf "remove4 ok\n"
   | Error e -> Printf.printf "remove4 err %s\n" (show_error e));
  (* release / reclaim *)
  let staged_hash =
    match Blob_store.stage dir "orphan bytes" with
    | Ok hash -> hash
    | Error _ -> "?"
  in
  Printf.printf "staged %s exists=%b\n" staged_hash
    (Sys.file_exists (Filename.concat dir staged_hash));
  Blob_store.release db dir [ staged_hash ];
  Blob_store.flush_released db dir;
  Printf.printf "reclaimed exists=%b\n"
    (Sys.file_exists (Filename.concat dir staged_hash));
  let kept_hash =
    match Blob_store.stage dir "audiobytes" with Ok h -> h | Error _ -> "?"
  in
  Blob_store.release db dir [ kept_hash ];
  Blob_store.flush_released db dir;
  Printf.printf "kept exists=%b\n" (Sys.file_exists (Filename.concat dir kept_hash));
  (* write failure: injected exec failure *)
  Sqlite_store.fail_next_exec := true;
  print_write "writefail" "doomed";
  let parts =
    Sys.readdir dir |> Array.to_list
    |> List.filter (fun name ->
           String.length name > 5
           && String.sub name (String.length name - 5) 5 = ".part")
  in
  Printf.printf "parts %d\n" (List.length parts);
  (* stage/write against a file-as-dir *)
  let file_dir = Filename.concat (Sys.getcwd ()) "afile" in
  let oc = open_out_bin file_dir in
  output_string oc "x";
  close_out oc;
  let bad_dir = file_dir in
  (match Blob_store.stage bad_dir "zzz" with
   | Ok hash -> Printf.printf "stagebad ok %s\n" hash
   | Error e -> Printf.printf "stagebad err %s\n" (show_error e));
  (match Blob_store.write db bad_dir "zzz" with
   | Ok info -> Printf.printf "writebad ok %s\n" (show_info info)
   | Error e -> Printf.printf "writebad err %s\n" (show_error e));
  (* content with missing file *)
  let missing_hash = String.make 64 'c' in
  Sqlite_store.rows :=
    !(Sqlite_store.rows)
    @ [
        [
          Some "blob_5555555555555555555555555"; None; Some missing_hash;
          Some "text/plain"; Some "3"; None; None; None; None; None;
          Some "5000"; Some "5000";
        ];
      ];
  print_content "content8" "blob_5555555555555555555555555" None;
  Printf.printf "done\n"
