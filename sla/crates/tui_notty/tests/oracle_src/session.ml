(* Stub Session: add_user records into a log. *)
type t = { id : int }

let make id = { id }

let log_entries : string list ref = ref []

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if code >= 0x20 && code < 0x7F then Buffer.add_char buf c
      else Printf.bprintf buf "\\x%02x" code)
    s;
  Buffer.contents buf

let add_user session text =
  log_entries :=
    !log_entries
    @ [ Printf.sprintf "session.add_user id=%d %s" session.id (esc text) ]

let take_log () =
  let entries = !log_entries in
  log_entries := [];
  entries

let reset () = log_entries := []
