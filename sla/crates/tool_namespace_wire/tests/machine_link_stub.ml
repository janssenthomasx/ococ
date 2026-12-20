(* Stub: lib/machine_link.ml surface tool_namespace_wire uses.
   known/connection_of/list_json (with status_json) and
   unforward keep the real semantics over scripted entries;
   forward/remote_read/remote_write/fs_call are scripted host
   operations over a per-machine file table, all logged. *)

type hello = {
  protocol : int;
  os : string;
  arch : string;
  home : string;
  shell : string option;
  instance : string;
  version : string option;
  capabilities : string list;
  raw : Json.t;
}

type refusal =
  | Protocol_mismatch of { worker : int; server : int }
  | Protocol_error

type connection = {
  machine : string;
  hello : hello;
  mutable alive : bool;
  describe : Json.t option;
  files : (string, string) Hashtbl.t;
  mutable read_errors : string list;
  mutable write_errors : string list;
}

type machine_entry = {
  name : string;
  mutable key : string option;
  mutable connection : connection option;
  mutable refused : refusal option;
}

type registry = {
  machines : (string, machine_entry) Hashtbl.t;
  forwards : (string, string * string * string) Hashtbl.t;
  mutable forward_queue : (string, string) result list;
}


let make_registry () =
  {
    machines = Hashtbl.create 8;
    forwards = Hashtbl.create 4;
    forward_queue = [];
  }

let add_entry registry entry =
  Hashtbl.replace registry.machines entry.name entry

let entry_of registry name = Hashtbl.find_opt registry.machines name

let known registry name = entry_of registry name <> None

let connection_of registry name =
  match entry_of registry name with
  | Some { connection = Some connection; _ } when connection.alive ->
      Some connection
  | _ -> None

let refusal_json = function
  | Protocol_mismatch { worker; server } ->
      Json.Object
        [
          ("type", Json.String "protocol-mismatch");
          ("worker", Json.Number (string_of_int worker));
          ("server", Json.Number (string_of_int server));
        ]
  | Protocol_error -> Json.Object [ ("type", Json.String "protocol-error") ]

let status_json entry =
  match entry.connection with
  | Some connection when connection.alive ->
      Json.Object
        ([
           ("type", Json.String "online");
           ("os", Json.String connection.hello.os);
           ("arch", Json.String connection.hello.arch);
         ]
         @ (match connection.hello.version with
            | Some version -> [ ("version", Json.String version) ]
            | None -> [])
         @ [
             ( "connection",
               match connection.describe with
               | Some describe -> describe
               | None -> Json.Object [ ("type", Json.String "websocket") ] );
           ])
  | _ -> (
      match entry.refused with
      | Some refusal ->
          Json.Object
            [
              ("type", Json.String "incompatible");
              ("reason", refusal_json refusal);
            ]
      | None ->
          Json.Object
            [
              ( "type",
                Json.String
                  (if entry.key <> None then "offline" else "unpaired") );
            ])

let list_json registry =
  Log.add ("machine.list_json");
  let entries =
    Hashtbl.fold (fun _ entry acc -> entry :: acc) registry.machines []
    |> List.sort (fun a b -> String.compare a.name b.name)
  in
  Json.Array
    (List.map
       (fun entry ->
         Json.Object
           [
             ("id", Json.String entry.name);
             ("status", status_json entry);
           ])
       entries)

type fs_error = { kind : string; message : string; actual : string option }
type fs_result = (Json.t, fs_error) result

let fs_call connection fields =
  Log.add (Printf.sprintf "machine.fs_call machine=%s fields=%s" connection.machine
          (Json.to_string (Json.Object fields));
     );
  (match List.assoc_opt "type" fields with
   | Some (Json.String "fs.remove") -> (
       match List.assoc_opt "path" fields with
       | Some (Json.String path) -> Hashtbl.remove connection.files path
       | _ -> ())
   | _ -> ());
  Ok Json.Null

let remote_write connection path ~mode bytes =
  Log.add (Printf.sprintf "machine.remote_write machine=%s path=%s mode=%s bytes=%d"
          connection.machine path mode (String.length bytes);
     );
  if List.mem path connection.write_errors then
    Error { kind = "failed"; message = "scripted write failure"; actual = None }
  else begin
    Hashtbl.replace connection.files path bytes;
    Ok ()
  end

let remote_read connection path =
  Log.add (Printf.sprintf "machine.remote_read machine=%s path=%s"
          connection.machine path;
     );
  if List.mem path connection.read_errors then
    Error { kind = "failed"; message = "scripted read failure"; actual = None }
  else
    match Hashtbl.find_opt connection.files path with
    | Some content ->
        Ok
          ( Json.Object
              [ ("size", Json.Number (string_of_int (String.length content))) ],
            content )
    | None ->
        Error { kind = "failed"; message = "not found"; actual = None }

let forward registry ~from:(from_name, from_port) ~to_:(to_name, to_port) =
  Log.add (Printf.sprintf "machine.forward from=%s:%d to=%s:%d" from_name
          from_port to_name to_port;
     );
  match registry.forward_queue with
  | [] -> Error "unscripted forward"
  | result :: rest ->
      registry.forward_queue <- rest;
      (match result with
       | Ok id ->
           Hashtbl.replace registry.forwards id (from_name, to_name, "grant");
           Ok id
       | Error _ as error -> error)

let unforward registry id =
  Log.add ("machine.unforward id=" ^ id);
  let forward = Hashtbl.find_opt registry.forwards id in
  (match forward with
   | Some _ -> Hashtbl.remove registry.forwards id
   | None -> ());
  match forward with
  | None -> false
  | Some (from_name, to_name, _grant) ->
      Log.add (Printf.sprintf "machine.revoke from=%s to=%s" from_name to_name);
      true
