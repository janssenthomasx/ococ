(* Stub face for lib/session_blob.ml: blob shape, is_hash
   verbatim; externalize is scripted (queue of outcomes set by
   the oracle; disabled passes the message through with no
   blobs, exactly like the original) and refs_of reads the
   stored message's refs. Log lines record each call. *)

type blob = { hash : string; bytes : string; mime : string; name : string option }

let is_hash value =
  String.length value = 64
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       value

type outcome =
  | Ext_ok of {
      refs : (string * string * string option) list;
      blobs : blob list;
    }
  | Ext_error of string

let script : outcome list ref = ref []
let log : string list ref = ref []
let set_script values = script := values
let take_log () =
  let entries = List.rev !log in
  log := [];
  entries

let with_refs message refs =
  match message with
  | Message.User m -> Message.User { m with base = { m.base with refs } }
  | Message.Assistant m ->
      Message.Assistant { m with base = { m.base with refs } }
  | Message.Other m -> Message.Other { m with base = { m.base with refs } }

let externalize ~enabled ~blob_dir message =
  log :=
    Printf.sprintf "externalize enabled=%b dir=%s id=%s" enabled blob_dir
      (Message.id message)
    :: !log;
  if not enabled then Ok (message, [])
  else
    match !script with
    | [] -> Ok (message, [])
    | Ext_error message_text :: rest ->
        script := rest;
        Error message_text
    | Ext_ok { refs; blobs } :: rest ->
        script := rest;
        Ok (with_refs message refs, blobs)

let refs_of message = (Message.base_of message).refs
