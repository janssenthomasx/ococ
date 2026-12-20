(* session/environment.ts (SessionEnvironment): per-session environment
   variable snapshots. [set] replaces the whole snapshot for a session
   (a copy, so later mutation of the caller's record cannot leak in);
   [clear] drops it. *)

type variables = (string * string) list

type t = { environments : (string, variables) Hashtbl.t }

let create () = { environments = Hashtbl.create 16 }
let get t session_id = Hashtbl.find_opt t.environments session_id

let set t session_id variables =
  Hashtbl.replace t.environments session_id (List.map (fun pair -> pair) variables)

let clear t session_id = Hashtbl.remove t.environments session_id

(* Process-global instance the server routes and session removal
   share (the original service is a global node). *)
let global = create ()
