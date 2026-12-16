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
