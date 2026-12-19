(* Session media blob externalization, aligned with opencode
   packages/core/src/session/blob.ts (externalize/externalizePayload/
   externalizePart/split/recordRefs/syncRefs/release) and
   blob-store.ts (stage: bytes under <data>/blobs/<sha256>,
   read-only). With experimental.media_blob on, inline user files
   (except text/plain and application/x-directory, kept inline) and
   tool data: files move into the blob store; the stored row keeps
   a media:<hash> ref and blob_ref_v2 links the owning message.
   Existing refs pass through. *)

type blob = { hash : string; bytes : string; mime : string; name : string option }

let kept_inline = [ "text/plain"; "application/x-directory" ]

let is_hash value =
  String.length value = 64
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       value

let ref_of_hash hash = "media:" ^ hash

let hash_of_ref uri =
  if String.length uri > 6 && String.sub uri 0 6 = "media:" then
    let hash = String.sub uri 6 (String.length uri - 6) in
    if is_hash hash then Some hash else None
  else None

let hash_of_bytes bytes = Provider_bedrock.sha256_hex bytes

let mkdir_p dir =
  let rec go path =
    if path <> "/" && path <> "." && path <> "" && not (Sys.file_exists path)
    then begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go dir

(* BlobStore.stage: publish bytes under their hash, read-only;
   an existing file already holds the same bytes and is made
   read-only again. The .part write is exclusive, fsynced, and
   renamed over nothing: losing a race drops the .part. *)
let stage ~blob_dir blob =
  try
    mkdir_p blob_dir;
    let target = Filename.concat blob_dir blob.hash in
    if Sys.file_exists target then begin
      (try Unix.chmod target 0o400 with _ -> ());
      Ok ()
    end
    else begin
      let part =
        Filename.concat blob_dir
          (Message.Identifier.descending () ^ ".part")
      in
      let cleanup () =
        (try Unix.chmod part 0o600 with _ -> ());
        try Sys.remove part with _ -> ()
      in
      match
        try
          let fd =
            Unix.openfile part
              [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o600
          in
          Fun.protect
            ~finally:(fun () -> try Unix.close fd with _ -> ())
            (fun () ->
              let rec loop offset =
                if offset < String.length blob.bytes then
                  loop
                    (offset
                    + Unix.write_substring fd blob.bytes offset
                        (String.length blob.bytes - offset))
              in
              loop 0;
              Unix.fsync fd);
          if Sys.file_exists target then begin
            cleanup ();
            Ok ()
          end
          else begin
            (try Unix.chmod part 0o400 with _ -> ());
            try
              Unix.rename part target;
              Ok ()
            with Unix.Unix_error (_, message, _) ->
              if Sys.file_exists target then begin
                cleanup ();
                Ok ()
              end
              else Error message
          end
        with
        | Unix.Unix_error (_, message, _) -> Error message
        | Sys_error message -> Error message
      with
      | Ok () -> Ok ()
      | Error message ->
          cleanup ();
          Error message
    end
  with Sys_error message | Unix.Unix_error (_, message, _) -> Error message

let stage_all ~blob_dir blobs =
  List.fold_left
    (fun acc blob ->
      match acc with Error _ as e -> e | Ok () -> stage ~blob_dir blob)
    (Ok ()) blobs

(* ---------- externalize (pure split) ---------- *)

let take pending bytes mime name =
  let hash = hash_of_bytes bytes in
  if not (List.exists (fun (b : blob) -> b.hash = hash) !pending) then
    pending := { hash; bytes; mime; name } :: !pending;
  ref_of_hash hash

let string_field name fields =
  match List.assoc_opt name fields with
  | Some (Message.String value) -> Some value
  | _ -> None

let file_ref pending = function
  | Message.Object fields as file -> (
      match (string_field "mime" fields, string_field "data" fields) with
      | Some mime, Some data when not (List.mem mime kept_inline) ->
          let uri =
            take pending (Mime.base64_decode data) mime
              (string_field "name" fields)
          in
          Message.Object
            (("uri", Message.String uri)
            :: List.filter (fun (name, _) -> name <> "data" && name <> "uri")
                 fields)
      | _ -> file)
  | file -> file

let data_uri_payload uri =
  (* /^data:[^,]*;base64,.../s *)
  if String.length uri > 5 && String.sub uri 0 5 = "data:" then
    match String.index_opt uri ',' with
    | Some comma ->
        let header = String.sub uri 5 (comma - 5) in
        let suffix = ";base64" in
        let n = String.length header and m = String.length suffix in
        if n >= m && String.sub header (n - m) m = suffix then
          Some (String.sub uri (comma + 1) (String.length uri - comma - 1))
        else None
    | None -> None
  else None

let tool_ref pending = function
  | Message.ToolFile { uri; mime; name } -> (
      match data_uri_payload uri with
      | Some data ->
          Message.ToolFile
            { uri = take pending (Mime.base64_decode data) mime name; mime; name }
      | None -> Message.ToolFile { uri; mime; name })
  | item -> item

let part_refs pending = function
  | Message.Tool tool -> (
      let content =
        match tool.state with
        | Message.Completed s -> Some s.content
        | Message.Error s -> s.content
        | Message.Streaming _ | Message.Running _ -> None
      in
      match content with
      | None -> Message.Tool tool
      | Some items ->
          let items = List.map (tool_ref pending) items in
          let state =
            match tool.state with
            | Message.Completed s -> Message.Completed { s with content = items }
            | Message.Error s -> Message.Error { s with content = Some items }
            | other -> other
          in
          Message.Tool { tool with state })
  | part -> part

(* split: moves inline media whatever the flag says (offline
   backfill / fork copy); returns stored message + staged blobs. *)
let split message =
  let pending = ref [] in
  let stored =
    match message with
    | Message.User m ->
        Message.User
          { m with files = Option.map (List.map (file_ref pending)) m.files }
    | Message.Assistant m ->
        Message.Assistant { m with content = List.map (part_refs pending) m.content }
    | other -> other
  in
  if !pending = [] then (message, []) else (stored, List.rev !pending)

(* externalize: only while media_blob is on; stages bytes before
   the row transaction, as save() in the original. *)
let externalize ~enabled ~blob_dir message =
  if not enabled then Ok (message, [])
  else
    let stored, blobs = split message in
    match stage_all ~blob_dir blobs with
    | Ok () -> Ok (stored, blobs)
    | Error message -> Error message

(* Refs a stored message names: (hash, mime, name). *)
let refs_of message =
  let refs = ref [] in
  let add uri mime name =
    match hash_of_ref uri with
    | Some hash ->
        if not (List.exists (fun (h, _, _) -> h = hash) !refs) then
          refs := (hash, mime, name) :: !refs
    | None -> ()
  in
  (match message with
   | Message.User m ->
       List.iter
         (function
           | Message.Object fields -> (
               match (string_field "uri" fields, string_field "mime" fields) with
               | Some uri, Some mime -> add uri mime (string_field "name" fields)
               | _ -> ())
           | _ -> ())
         (Option.value m.files ~default:[])
   | Message.Assistant m ->
       List.iter
         (function
           | Message.Tool tool ->
               let items =
                 match tool.state with
                 | Message.Completed s -> s.content
                 | Message.Error s -> Option.value s.content ~default:[]
                 | _ -> []
               in
               List.iter
                 (function
                   | Message.ToolFile { uri; mime; name } -> add uri mime name
                   | Message.ToolText _ -> ())
                 items
           | _ -> ())
         m.content
   | _ -> ());
  List.rev !refs
