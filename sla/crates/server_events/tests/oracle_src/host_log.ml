(* Shared scripted-host log for the server_events oracle
   stubs: every host call appends one line, in call order.
   The SLA SeHost.log mirrors it line for line. *)
let lines : string list ref = ref []
let mutex = Mutex.create ()

let add line =
  Mutex.lock mutex;
  lines := line :: !lines;
  Mutex.unlock mutex

let drain () =
  Mutex.lock mutex;
  let out = List.rev !lines in
  lines := [];
  Mutex.unlock mutex;
  out

let opt_json = function None -> "-" | Some value -> Json.to_string value
let opt_str = function None -> "-" | Some value -> value

let esc text =
  let buf = Buffer.create (String.length text) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | ';' -> Buffer.add_string buf "\\;"
      | c -> Buffer.add_char buf c)
    text;
  Buffer.contents buf
