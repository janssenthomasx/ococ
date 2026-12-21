(* Face: Pty scripted registries (no real processes). *)
type info = { id : string; mutable title : string; command : string; args : string list; cwd : string; mutable status : string; pid : int; mutable exit_code : int option }
let info_json info =
  Json.Object
    ([ ("id", Json.String info.id); ("title", Json.String info.title); ("command", Json.String info.command);
       ("args", Json.Array (List.map (fun arg -> Json.String arg) info.args)); ("cwd", Json.String info.cwd);
       ("status", Json.String info.status); ("pid", Json.Number (string_of_int info.pid)) ]
     @ (match info.exit_code with Some code -> [ ("exitCode", Json.Number (string_of_int code)) ] | None -> []))
type create_input = { command : string option; args : string list; cwd : string option; title : string option; env : (string * string) list }
type registry = { mutable sessions : info list; mutable next_id : int; on_event : string -> Json.t -> unit; directory : string }
let make_registry ?(on_event = fun _ _ -> ()) ~directory () = { sessions = []; next_id = 1; on_event; directory }
let poll _registry = ()
let list registry = registry.sessions
let get registry id = List.find_opt (fun i -> i.id = id) registry.sessions
let create registry input =
  match input.command with
  | None -> Error "command is required"
  | Some command ->
      let id = "pty_" ^ string_of_int registry.next_id in
      registry.next_id <- registry.next_id + 1;
      let info = { id; title = Option.value input.title ~default:command; command; args = input.args; cwd = Option.value input.cwd ~default:registry.directory; status = "running"; pid = 1000 + registry.next_id; exit_code = None } in
      registry.sessions <- registry.sessions @ [ info ];
      registry.on_event "pty.created" (info_json info);
      Ok info
let update registry id ~title ~size =
  ignore size;
  match get registry id with
  | None -> None
  | Some info -> (match title with Some t -> info.title <- t | None -> ()); Some info
let remove registry id =
  if List.exists (fun i -> i.id = id) registry.sessions then begin
    registry.sessions <- List.filter (fun i -> i.id <> id) registry.sessions; true
  end else false
let shutdown registry = registry.sessions <- []
module Ticket = struct
  type scope = { pty_id : string option; mcp_client : string option; directory : string option; workspace_id : string option }
  let scope ?directory ?workspace_id pty_id = { pty_id = Some pty_id; mcp_client = None; directory; workspace_id }
  type stored = { scope : scope; expires : float }
  type t = { tickets : (string, stored) Hashtbl.t; ttl_seconds : float; capacity : int; mutable counter : int }
  let make ?(ttl_seconds = 60.) () = { tickets = Hashtbl.create 64; ttl_seconds; capacity = 10_000; counter = 0 }
  let issue t scope =
    t.counter <- t.counter + 1;
    let ticket = "ticket_" ^ string_of_int t.counter in
    Hashtbl.replace t.tickets ticket { scope; expires = Unix.gettimeofday () +. t.ttl_seconds };
    (ticket, max 1 (int_of_float (Float.round t.ttl_seconds)))
  let consume t scope ticket =
    match Hashtbl.find_opt t.tickets ticket with
    | Some stored when stored.scope = scope && stored.expires > Unix.gettimeofday () -> Hashtbl.remove t.tickets ticket; true
    | _ -> false
  let json (ticket, expires_in) =
    Json.Object [ ("ticket", Json.String ticket); ("expires_in", Json.Number (string_of_int expires_in)) ]
end
module Persistent = struct
  type daemon_error = { kind : string; message : string; pid : int option }
  exception Daemon_error of daemon_error
  type create_input = { command : string option; args : string list; cwd : string option; title : string; env : (string * string) list; cols : int option; rows : int option }
  type terminal = { id : string; session_id : string; mutable title : string; command : string; args : string list; cwd : string; mutable cols : int; mutable rows : int; mutable lines : string list; mutable exited : bool }
  type registry = { mutable terminals : terminal list; mutable next_id : int; current : (string, string) Hashtbl.t; on_event : string -> Json.t -> unit }
  let make ?(on_event = fun _ _ -> ()) ?root:_ ?handoff:_ ?(daemon = true) () =
    ignore daemon; { terminals = []; next_id = 1; current = Hashtbl.create 16; on_event }
  let poll _registry = ()
  let term_json t =
    Json.Object [ ("id", Json.String t.id); ("sessionID", Json.String t.session_id); ("title", Json.String t.title); ("command", Json.String t.command); ("args", Json.Array (List.map (fun a -> Json.String a) t.args)); ("cwd", Json.String t.cwd); ("cols", Json.Number (string_of_int t.cols)); ("rows", Json.Number (string_of_int t.rows)); ("status", Json.String (if t.exited then "exited" else "running")) ]
  let list registry session_id =
    List.filter_map (fun t -> match session_id with Some s when s <> t.session_id -> None | _ -> Some (term_json t)) registry.terminals
  let get registry id = List.find_opt (fun t -> t.id = id) registry.terminals |> Option.map term_json
  let create registry ~session_id (input : create_input) =
    match input.command with
    | None -> Error (`Unavailable "command is required")
    | Some command ->
        (match input.cwd with
         | Some cwd when not (try Sys.is_directory cwd with Sys_error _ -> false) -> Error (`Invalid_cwd (cwd, "cwd does not exist: " ^ cwd))
         | _ ->
             let id = "pty_" ^ string_of_int registry.next_id in
             registry.next_id <- registry.next_id + 1;
             let t = { id; session_id; title = (if input.title = "" then command else input.title); command; args = input.args; cwd = Option.value input.cwd ~default:""; cols = Option.value input.cols ~default:80; rows = Option.value input.rows ~default:24; lines = []; exited = false } in
             registry.terminals <- registry.terminals @ [ t ];
             Hashtbl.replace registry.current session_id id;
             Ok (term_json t))
  let resize registry id ~cols ~rows ~attachment_id:_ =
    match List.find_opt (fun t -> t.id = id) registry.terminals with
    | None -> false
    | Some t -> t.cols <- cols; t.rows <- rows; true
  let rename registry id title =
    match List.find_opt (fun t -> t.id = id) registry.terminals with
    | None -> None
    | Some t -> t.title <- Option.value title ~default:t.command; Some (term_json t)
  let snapshot registry id =
    match List.find_opt (fun t -> t.id = id) registry.terminals with
    | None -> None
    | Some t -> Some (Json.Object [ ("id", Json.String t.id); ("lines", Json.Array (List.map (fun l -> Json.String l) t.lines)); ("cols", Json.Number (string_of_int t.cols)); ("rows", Json.Number (string_of_int t.rows)) ])
  let read registry ~session_id ~lines =
    match Hashtbl.find_opt registry.current session_id with
    | None -> None
    | Some id ->
        (match List.find_opt (fun t -> t.id = id) registry.terminals with
         | None -> None
         | Some t ->
             let ls = match lines with Some n -> List.filteri (fun i _ -> i >= List.length t.lines - n) t.lines | None -> t.lines in
             Some (Json.Object [ ("id", Json.String t.id); ("lines", Json.Array (List.map (fun l -> Json.String l) ls)) ]))
  let remove registry id =
    if List.exists (fun t -> t.id = id) registry.terminals then begin
      registry.terminals <- List.filter (fun t -> t.id <> id) registry.terminals; true
    end else false
  let shutdown registry = registry.terminals <- []
  let handoff _registry = None
  let remove_session registry session_id =
    registry.terminals <- List.filter (fun t -> t.session_id <> session_id) registry.terminals
end
