type spawned = { pid : int; out : Unix.file_descr; writer : Thread.t; err_fd : Unix.file_descr }
type head = { status : int; headers : (string * string) list; reason : string; prefix : string }
type head_error = Timeout | Eof_without_head of string
let spawn_stream ~method_:_ ~url:_ ~headers:_ ~body:_ ~redirects:_ ~curl_argv:_ () : (spawned, string) result = Error "stub"
let read_head ~deadline:_ _spawned : (head, head_error) result = Error (Eof_without_head "stub")
let abort_stream _spawned = ()
let finish_stream _spawned = (Unix.WEXITED 0, "")
let exit_code = function Unix.WEXITED n -> n | _ -> -1
let read_chunk ~deadline:_ _spawned : (string option, head_error) result = Ok None
type collected = { status : Unix.process_status; raw : string; stderr : string; engine : Sqrequest.engine }
let request ~method_:_ ~url:_ ~headers:_ ~body:_ ~redirects:_ ~curl_argv:_ ?deadline:_ () : (collected, string) result = Error "stub"
let split_head _raw : (int * (string * string) list * string) option = None

let spawn ~method_:_ ~url:_ ~headers:_ ~body:_ ~redirects:_ ~curl_argv:_ () : (spawned, string) result = Error "stub"
