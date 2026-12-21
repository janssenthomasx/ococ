(* Face: Machine_link scripted registry (no live links by default;
   tests may register scripted connections). *)
let link_path = "/api/experimental/machine/link"
let handshake_deadline_s = 10.0
let max_handshakes = 32
let worker_version = "0.2.0"
let invite_ttl_ms = 5 * 60 * 1000
let invite_prefix = "machine.invite:"
let base64url_encode text =
  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_" in
  let buf = Buffer.create ((String.length text + 2) / 3 * 4) in
  let rec go i =
    if i < String.length text then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < String.length text then Char.code text.[i+1] else 0 in
      let c = if i + 2 < String.length text then Char.code text.[i+2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < String.length text then Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < String.length text then Buffer.add_char buf alphabet.[c land 63];
      go (i + 3) end in
  go 0; Buffer.contents buf
type identity = { seed : string; public_key : string }
let identity_of_seed seed =
  if String.length seed <> 32 then None
  else Some { seed; public_key = "pub:" ^ base64url_encode seed }
module Join = struct
  let max_length = 4096
end
type hello = { protocol : int; os : string; arch : string; home : string; shell : string option; instance : string; version : string option; capabilities : string list; raw : Json.t }
type fs_error = { kind : string; message : string; actual : string option }
type relay_mode = Public_relays | Custom_relays
type machine_entry = { name : string; mutable key : string option; mutable paired : bool }
type connection = { machine : string; key : string; hello : hello; mutable alive : bool; mutable files : (string * string) list; mutable dirs : (string * (string * string) list) list; mutable update_reply : Json.t option }
type registry = { identity : identity; machines : (string, machine_entry) Hashtbl.t; mutex : Mutex.t; db : Sqlite_store.t option ref; mutable relay_mode : relay_mode; connections : (string, connection) Hashtbl.t; mutable counter : int }
let make_registry identity = { identity; machines = Hashtbl.create 16; mutex = Mutex.create (); db = ref None; relay_mode = Public_relays; connections = Hashtbl.create 8; counter = 0 }
let attach_db registry db = registry.db := Some db
let configure_relays registry mode = registry.relay_mode <- mode
let valid_machine_name name =
  let n = String.length name in
  n >= 2 && n <= 63 && name <> "local"
  && name.[0] >= 'a' && name.[0] <= 'z'
  && String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-') name
type invite_error = Invalid_name of string | Already_paired of string | Join_too_long of int
let invite registry ~name ~reach ~replace =
  if not (valid_machine_name name) then Error (Invalid_name name)
  else begin
    let join = invite_prefix ^ name ^ ":" ^ String.concat "," (List.map Json.to_string reach) ^ ":" ^ base64url_encode registry.identity.public_key in
    let length = String.length join in
    if length > Join.max_length then Error (Join_too_long length)
    else
      match Hashtbl.find_opt registry.machines name with
      | Some entry when entry.key <> None && not replace -> Error (Already_paired name)
      | _ ->
          registry.counter <- registry.counter + 1;
          let entry = match Hashtbl.find_opt registry.machines name with Some e -> e | None -> let e = { name; key = None; paired = false } in Hashtbl.replace registry.machines name e; e in
          entry.key <- Some ("key_" ^ string_of_int registry.counter);
          let expires = int_of_float (Unix.gettimeofday () *. 1000.) + invite_ttl_ms in
          Ok (join, expires)
  end
let status_json registry entry =
  let online = Hashtbl.mem registry.connections entry.name in
  Json.Object [ ("type", Json.String (if online then "online" else if entry.paired then "offline" else "unpaired")) ]
let list_json registry =
  let entries = Hashtbl.fold (fun _ entry acc -> entry :: acc) registry.machines [] |> List.sort (fun a b -> String.compare a.name b.name) in
  Json.Array (List.map (fun entry -> Json.Object [ ("id", Json.String entry.name); ("status", status_json registry entry) ]) entries)
let known registry name = Hashtbl.mem registry.machines name
let remove registry name =
  if Hashtbl.mem registry.machines name then begin Hashtbl.remove registry.machines name; Hashtbl.remove registry.connections name; true end else false
let connection_of registry name = Hashtbl.find_opt registry.connections name
let register_connection registry connection =
  Hashtbl.replace registry.connections connection.machine connection;
  (match Hashtbl.find_opt registry.machines connection.machine with
   | Some entry -> entry.paired <- true
   | None -> Hashtbl.replace registry.machines connection.machine { name = connection.machine; key = Some connection.key; paired = true })
let remote_read connection path =
  match List.assoc_opt path connection.files with
  | Some contents -> Ok (Json.Object [ ("size", Json.Number (string_of_int (String.length contents))); ("mime", Json.String "text/plain") ], contents)
  | None -> Error { kind = "not_found"; message = "no such file: " ^ path; actual = None }
let remote_list connection path =
  match List.assoc_opt path connection.dirs with
  | Some items -> Ok items
  | None -> Error { kind = "not_found"; message = "no such directory: " ^ path; actual = None }
let remote_update connection ~version:_ ~mode:_ = connection.update_reply
let is_websocket_upgrade (request : Http_server.request) =
  let contains_ci haystack needle =
    let haystack = String.lowercase_ascii haystack in
    let rec go i = i + String.length needle <= String.length haystack && (String.sub haystack i (String.length needle) = needle || go (i + 1)) in
    go 0 in
  request.method_ = "GET"
  && (match Http_server.header request "upgrade" with Some v -> contains_ci v "websocket" | None -> false)
  && (match Http_server.header request "connection" with Some v -> contains_ci v "upgrade" | None -> false)
type carrier = { fd : Unix.file_descr }
let ws_server_carrier fd (_request : Http_server.request) = Some { fd }
let serve ?persist:_ ?hello_refused:_ ?budgets:_ _registry _carrier = ()
