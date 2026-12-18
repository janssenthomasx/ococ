(* par72: generic BlobStore (blob-store.ts + handlers/blob.ts),
   repl release wiring (epoch anti-resurrection, warm cap,
   EMPTY_NOTICE), session-delete repl release. *)
open Ocaml_opencode_lib

module CE = Codemode_exec
module BS = Blob_store

let check name condition =
  if not condition then failwith ("par72: " ^ name)

let temp_dir name =
  let dir = Filename.temp_file name "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  dir

let open_db dir =
  match Sqlite_store.open_store (Filename.concat dir "opencode.db") with
  | Ok db ->
      ignore (Sqlite_store.exec db "PRAGMA foreign_keys=OFF;");
      db
  | Error e -> failwith (Sqlite_store.error_to_string e)

let field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let id_of info =
  match field "id" info with
  | Some (Json.String id) -> id
  | _ -> failwith "par72: info id"

let write_ok db dir ?session_id ?name ?mime bytes =
  match BS.write db dir ?session_id ?name ?mime bytes with
  | Ok info -> info
  | Error e -> failwith ("par72: write " ^ BS.error_message e)

let perm path = (Unix.stat path).Unix.st_perm land 0o777

let png = "\137PNG\r\n\026\n" ^ String.make 32 'p'

let () =
  let dir = temp_dir "par72" in
  let db = open_db dir in
  let blobs = Filename.concat dir "blobs" in
  (* sniffed type wins over the claimed mime *)
  let a = write_ok db blobs ~mime:"text/plain" ~name:"a.png" png in
  check "id format" (BS.is_id (id_of a));
  check "sniff beats declared" (field "mime" a = Some (Json.String "image/png"));
  check "type image" (field "type" a = Some (Json.String "image"));
  let hash = Provider_bedrock.sha256_hex png in
  check "file read-only" (perm (Filename.concat blobs hash) = 0o400);
  (* dedupe: same bytes, new id, one shared file *)
  let b = write_ok db blobs png in
  check "dedupe new id" (id_of b <> id_of a);
  check "dedupe one file" (Array.length (Sys.readdir blobs) = 1);
  (* content + range *)
  (match BS.content db blobs (id_of a) () with
  | Ok (_, bytes) -> check "content bytes" (bytes = png)
  | Error e -> failwith (BS.error_message e));
  (match BS.content db blobs (id_of a) ~range:(8, 4) () with
  | Ok (_, bytes) -> check "content range" (bytes = String.sub png 8 4)
  | Error e -> failwith (BS.error_message e));
  (* anchor pagination over 4 blobs *)
  let c = write_ok db blobs "third blob" in
  let d = write_ok db blobs "fourth blob" in
  let all_ids = [ id_of a; id_of b; id_of c; id_of d ] in
  let page1, _prev1, next1 =
    match BS.list db ~limit:2 () with
    | Ok page -> page
    | Error e -> failwith (BS.error_message e)
  in
  check "page1 size" (List.length page1 = 2);
  let next1 = Option.get next1 in
  let page2, prev2, _next2 =
    match BS.list db ~limit:2 ~cursor:next1 () with
    | Ok page -> page
    | Error e -> failwith (BS.error_message e)
  in
  let ids page = List.map id_of page in
  check "pages disjoint cover"
    (List.sort compare (ids page1 @ ids page2) = List.sort compare all_ids);
  let back, _, _ =
    match BS.list db ~limit:2 ~cursor:(Option.get prev2) () with
    | Ok page -> page
    | Error e -> failwith (BS.error_message e)
  in
  check "previous cursor returns page1" (ids back = ids page1);
  (match BS.list db ~cursor:"not-a-cursor" () with
  | Error BS.Invalid_cursor -> ()
  | _ -> check "invalid cursor" false);
  (* cursor carries its filter *)
  let e1 = write_ok db blobs ~session_id:"ses_x" "x one" in
  let e2 = write_ok db blobs ~session_id:"ses_x" "x two" in
  let _f = write_ok db blobs ~session_id:"ses_y" "y one" in
  let xpage, _, xnext =
    match BS.list db ~session_id:"ses_x" ~limit:1 () with
    | Ok page -> page
    | Error e -> failwith (BS.error_message e)
  in
  let xpage2, _, _ =
    match BS.list db ~session_id:"ses_y" ~limit:1 ~cursor:(Option.get xnext) () with
    | Ok page -> page
    | Error e -> failwith (BS.error_message e)
  in
  check "cursor filter kept"
    (List.sort compare (ids xpage @ ids xpage2)
    = List.sort compare [ id_of e1; id_of e2 ]);
  (* update renames + refreshes, never drops references *)
  ignore
    (Sqlite_store.exec db
       (Printf.sprintf
          "INSERT INTO blob_ref_v2 (session_id, message_id, blob_id, seq) \
           VALUES ('ses_x', 'msg_1', %s, 0);"
          (Sqlite_store.sql_text (id_of a))));
  (match
     BS.update db (id_of a) ~name:"renamed.png"
       ~metadata:(Json.Object [ ("k", Json.String "v") ]) ()
   with
  | Ok info ->
      check "update name" (field "name" info = Some (Json.String "renamed.png"))
  | Error e -> failwith (BS.error_message e));
  (match
     Sqlite_store.query_one db [ "blob_id" ]
       ("FROM blob_ref_v2 WHERE blob_id = " ^ Sqlite_store.sql_text (id_of a))
   with
  | Ok (Some _) -> ()
  | _ -> check "update keeps refs" false);
  (* referenced blob cannot be removed *)
  (match BS.remove db blobs (id_of a) with
  | Error (BS.In_use _) -> ()
  | _ -> check "remove in use" false);
  ignore
    (Sqlite_store.exec db
       ("DELETE FROM blob_ref_v2 WHERE blob_id = "
       ^ Sqlite_store.sql_text (id_of a) ^ ";"));
  (match BS.remove db blobs (id_of a) with
  | Ok () -> ()
  | Error e -> failwith (BS.error_message e));
  check "shared file survives" (Sys.file_exists (Filename.concat blobs hash));
  (match BS.remove db blobs (id_of b) with
  | Ok () -> ()
  | Error e -> failwith (BS.error_message e));
  check "last remove unlinks" (not (Sys.file_exists (Filename.concat blobs hash)));
  (* missing file: get/list still answer, content is NotFound *)
  let g = write_ok db blobs "gone soon" in
  let ghash = Provider_bedrock.sha256_hex "gone soon" in
  Unix.chmod (Filename.concat blobs ghash) 0o600;
  Unix.unlink (Filename.concat blobs ghash);
  (match BS.get db (id_of g) with
  | Ok _ -> ()
  | Error _ -> check "get without file" false);
  (match BS.content db blobs (id_of g) () with
  | Error (BS.Not_found _) -> ()
  | _ -> check "content without file" false);
  (* stage: dedupe + read-only, pre-existing writable file fixed *)
  (match BS.stage blobs "staged bytes" with
  | Ok h ->
      check "stage hash" (h = Provider_bedrock.sha256_hex "staged bytes");
      check "stage read-only" (perm (Filename.concat blobs h) = 0o400)
  | Error e -> failwith (BS.error_message e));
  let legacy = "legacy bytes" in
  let lhash = Provider_bedrock.sha256_hex legacy in
  let oc = open_out_bin (Filename.concat blobs lhash) in
  output_string oc legacy;
  close_out oc;
  Unix.chmod (Filename.concat blobs lhash) 0o644;
  (match BS.stage blobs legacy with
  | Ok _ -> check "stage fixes perms" (perm (Filename.concat blobs lhash) = 0o400)
  | Error e -> failwith (BS.error_message e));

  (* ---- repl epoch / warm cap / empty notice ---- *)
  let handler =
    { CE.call_tool = (fun _ _ -> Ok Message.Null); agents = None }
  in
  let host = CE.spawn ~entries:[] ~handler () in
  CE.set_repl_db host db ~agents:false;
  let mode =
    { Codemode.full = false; agents = false; repl = true; subagent = false }
  in
  (match CE.execute host ~session_id:"ses_r" ~mode "let x = 41 ;; return x" with
  | CE.Success _ -> ()
  | CE.Failure { error; _ } -> failwith error.message);
  check "bindings warm" (List.mem_assoc "x" (CE.bindings host ~session_id:"ses_r"));
  (* a cell that started before release must not resurrect *)
  ignore (CE.repl_get host ~session_id:"ses_r");
  CE.repl_release_session host db ~session_id:"ses_r";
  CE.repl_put host ~session_id:"ses_r"
    [ ("y", Codemode_ocaml.Json (Message.Int 1)) ];
  check "stale put discarded" (CE.bindings host ~session_id:"ses_r" = []);
  check "is_empty after release" (CE.repl_is_empty host db ~session_id:"ses_r");
  (* warm empty list counts empty *)
  ignore (CE.repl_get host ~session_id:"ses_empty");
  check "warm empty is empty"
    (CE.repl_is_empty host db ~session_id:"ses_empty");
  (* warm cap: 65 sessions touched, at most 64 stay warm *)
  for i = 1 to 65 do
    ignore
      (CE.repl_get host ~session_id:(Printf.sprintf "ses_cap_%d" i))
  done;
  check "warm cap 64" (CE.repl_warm_count () <= 64);
  (* needs_empty_notice *)
  let model = { Message.id = "m"; providerID = "p"; variant = None } in
  let execute_done =
    Message.assistant ~agent:"build" ~model
      [
        Message.Tool
          {
            id = "call_1";
            name = "execute";
            executed = None;
            native = None;
            state =
              Message.Completed
                { input = []; content = []; metadata = None };
            time_created = 0L;
            time_ran = None;
            time_completed = None;
          };
      ]
  in
  check "notice after execute"
    (CE.needs_empty_notice [ Message.user "hi"; execute_done ]);
  check "no notice plain" (not (CE.needs_empty_notice [ Message.user "hi" ]));
  let notice_msg =
    Message.synthetic
      ~metadata:[ ("notice", Message.String "repl-reset") ]
      ~description:"Code Mode REPL reset" CE.empty_notice
  in
  check "notice only once"
    (not (CE.needs_empty_notice [ execute_done; notice_msg ]));
  let compacted =
    Message.Compaction
      {
        base = Message.base ();
        reason = "auto";
        status =
          Message.Compaction_completed
            {
              model = None;
              credentialID = None;
              native_messages = None;
              native_extra = [];
              summary = "s";
              cost = None;
              tokens = None;
            };
      }
  in
  check "notice after compaction" (CE.needs_empty_notice [ compacted ]);
  check "notice text"
    (String.length CE.empty_notice > 0
    && CE.empty_notice.[0] = 'T');
  print_endline "par72 ok"
