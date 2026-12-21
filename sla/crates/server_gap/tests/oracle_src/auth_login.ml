(* Face: Auth_login attempt types. *)
type answer = (string * Json.t) list
type attempt = { attempt_id : string; url : string; instructions : string; mode : string; paste : bool; notice : string option; created_ms : int; expires_ms : int }
type attempt_status = Pending | Complete | Failed of string | Expired
type command_attempt = { command_attempt_id : string; command_created_ms : int; command_expires_ms : int }
type command_status = Command_pending of string option | Command_complete | Command_failed of string | Command_expired
