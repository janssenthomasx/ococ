(* bus.ts (core decisions): durable definitions carry an
   aggregate field and version; publishing assigns per-aggregate
   sequence numbers starting at 0. Without persistence (the
   default) payloads are not encoded for storage; with it, the
   encoder runs once per durable event. Ephemeral events carry no
   durable envelope. *)

type definition = {
  type_ : string;
  durable_spec : (int * string) option; (* version, aggregate field *)
  encode : Json.t -> Json.t;
}

let durable ~type_ ~version ~aggregate ?(encode = Fun.id) () =
  { type_; durable_spec = Some (version, aggregate); encode }

let ephemeral ~type_ ?(encode = Fun.id) () =
  { type_; durable_spec = None; encode }

type envelope = { aggregate_id : string; seq : int; version : int }

type payload = {
  type_ : string;
  data : Json.t;
  durable : envelope option;
}

type t = {
  persist : bool;
  sequences : (string, int) Hashtbl.t;
  stored : (string * Json.t) list ref;
  mutable listeners : (payload -> unit) list;
}

let create ?(persist = false) () =
  {
    persist;
    sequences = Hashtbl.create 16;
    stored = ref [];
    listeners = [];
  }

let listen t listener =
  t.listeners <- t.listeners @ [ listener ];
  fun () -> t.listeners <- List.filter (fun l -> l != listener) t.listeners

let publish t definition data =
  let envelope =
    match definition.durable_spec with
    | None -> None
    | Some (version, aggregate_field) ->
        let aggregate_id =
          match Option.bind (Json.find aggregate_field data) Json.as_string with
          | Some id -> id
          | None ->
              failwith
                (Printf.sprintf "Missing aggregate %s for %s" aggregate_field
                   definition.type_)
        in
        let seq =
          match Hashtbl.find_opt t.sequences aggregate_id with
          | Some last -> last + 1
          | None -> 0
        in
        Hashtbl.replace t.sequences aggregate_id seq;
        if t.persist then
          t.stored := (definition.type_, definition.encode data) :: !(t.stored);
        Some { aggregate_id; seq; version }
  in
  let payload = { type_ = definition.type_; data; durable = envelope } in
  List.iter (fun listener -> listener payload) t.listeners;
  payload

let publish_all t inputs =
  List.map (fun (definition, data) -> publish t definition data) inputs

let stored t = List.rev !(t.stored)

(* ---------- session routing (bus.ts subscribe/publish) ----------
   A location-scoped subscription receives session events only for
   sessions owned by that location (directory + workspace), plus
   broadcasts. Ownership is snapshotted at publish time: created
   claims, moved delivers to both owners then transfers, deleted
   delivers to the owner then releases, forked routes through the
   parent before the child exists. Explicit publish location
   overrides ownership; global (unscoped) subscribers and listen
   callbacks receive everything. Public payloads carry no
   location except an explicit one. *)

module Routing = struct
  type location = { directory : string; workspace_id : string option }

  type event = {
    id : string;
    type_ : string;
    data : Json.t;
    location : location option;
  }

  type subscriber = {
    scope : location option;
    types : string list option;
    queue : event list ref;
  }

  type t = {
    owners : (string, location) Hashtbl.t;
    mutable subscribers : subscriber list;
    mutable listeners : (event -> unit) list;
    mutable next_id : int;
  }

  let create () =
    {
      owners = Hashtbl.create 16;
      subscribers = [];
      listeners = [];
      next_id = 0;
    }

  let seed t session_id location =
    Hashtbl.replace t.owners session_id location

  let subscribe ?scope ?types t =
    let subscriber = { scope; types; queue = ref [] } in
    t.subscribers <- t.subscribers @ [ subscriber ];
    subscriber

  let listen t listener = t.listeners <- t.listeners @ [ listener ]

  let received subscriber = List.rev !(subscriber.queue)

  let string_field name data =
    Option.bind (Json.find name data) Json.as_string

  let location_of_json json =
    match Option.bind (Json.find "directory" json) Json.as_string with
    | None -> None
    | Some directory ->
        Some
          {
            directory;
            workspace_id =
              Option.bind (Json.find "workspaceID" json) Json.as_string;
          }

  let is_session_event type_ =
    String.length type_ >= 8 && String.sub type_ 0 8 = "session."

  (* Delivery scopes for one publish: [None] in the list means
     broadcast to every scoped subscriber. Snapshot taken before
     the ownership transition, so a slow subscriber still drains
     events queued before a move or deletion (bus.ts routes). *)
  let scopes_of ?location t ~type_ data : location option list =
    let session_id = string_field "sessionID" data in
    let owner =
      Option.bind session_id (Hashtbl.find_opt t.owners)
    in
      match location with
      | Some explicit ->
          (* A moved event also reaches the destination owner. *)
          if type_ = "session.moved" then
            match Option.bind (Json.find "location" data) location_of_json with
            | Some destination when destination <> explicit ->
                [ Some explicit; Some destination ]
            | _ -> [ Some explicit ]
          else [ Some explicit ]
      | None ->
          if not (is_session_event type_) then [ None ]
          else if type_ = "session.created" then
            match Option.bind (Json.find "location" data) location_of_json with
            | Some created -> [ Some created ]
            | None -> [ None ]
          else if type_ = "session.moved" then
            match
              ( owner,
                Option.bind (Json.find "location" data) location_of_json )
            with
            | Some old, Some destination when old <> destination ->
                [ Some old; Some destination ]
            | _, Some destination -> [ Some destination ]
            | Some old, None -> [ Some old ]
            | None, None -> [ None ]
          else if type_ = "session.forked" then
            match
              Option.bind (string_field "parentID" data)
                (Hashtbl.find_opt t.owners)
            with
            | Some parent -> [ Some parent ]
            | None -> [ None ]
          else
            match owner with
            | Some owner -> [ Some owner ]
            | None -> [ None ]

  let apply_transition t ~type_ data =
    let session_id = string_field "sessionID" data in
    match (type_, session_id) with
    | "session.created", Some session_id -> (
        match Option.bind (Json.find "location" data) location_of_json with
        | Some created -> Hashtbl.replace t.owners session_id created
        | None -> ())
    | "session.moved", Some session_id -> (
        match Option.bind (Json.find "location" data) location_of_json with
        | Some destination -> Hashtbl.replace t.owners session_id destination
        | None -> ())
    | "session.forked", Some session_id -> (
        match
          Option.bind (string_field "parentID" data)
            (Hashtbl.find_opt t.owners)
        with
        | Some parent -> Hashtbl.replace t.owners session_id parent
        | None -> ())
    | "session.deleted", Some session_id ->
        Hashtbl.remove t.owners session_id
    | _ -> ()

  (* Route one event for an external feed (server SSE): snapshot
     scopes, apply the ownership transition, return the scopes
     for per-subscriber filtering. *)
  let route ?location t ~type_ data =
    let scopes = scopes_of ?location t ~type_ data in
    apply_transition t ~type_ data;
    scopes

  let scope_matches scopes = function
    | None -> true
    | Some scope ->
        List.exists
          (function None -> true | Some target -> target = scope)
          scopes

  let publish ?id ?location t ~type_ data =
    t.next_id <- t.next_id + 1;
    let event =
      {
        id = Option.value id ~default:(Printf.sprintf "evt_%d" t.next_id);
        type_;
        data;
        location;
      }
    in
    let scopes = scopes_of ?location t ~type_ data in
    List.iter
      (fun subscriber ->
        let type_ok =
          match subscriber.types with
          | None -> true
          | Some types -> List.mem type_ types
        in
        let scope_ok =
          match subscriber.scope with
          | None -> true
          | Some scope ->
              List.exists
                (function None -> true | Some target -> target = scope)
                scopes
        in
        if type_ok && scope_ok then
          subscriber.queue := event :: !(subscriber.queue))
      t.subscribers;
    List.iter (fun listener -> listener event) t.listeners;
    (* Ownership transitions apply after delivery snapshot. *)
    apply_transition t ~type_ data;
    event

  let publish_all t inputs =
    List.map (fun (type_, data) -> publish t ~type_ data) inputs

  (* Replay updates cached ownership; published replay is routed
     like a publish, silent replay delivers nothing. *)
  let replay ?(publish_event = false) t ~id ~type_ data =
    if publish_event then publish ~id t ~type_ data
    else begin
      let session_id = string_field "sessionID" data in
      (match (type_, session_id) with
       | ("session.created" | "session.moved"), Some session_id -> (
           match Option.bind (Json.find "location" data) location_of_json with
           | Some location -> Hashtbl.replace t.owners session_id location
           | None -> ())
       | "session.deleted", Some session_id ->
           Hashtbl.remove t.owners session_id
       | _ -> ());
      { id; type_; data; location = None }
    end
end
