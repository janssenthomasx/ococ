(* Stub: lib/kv.ml get/set/remove over the Sqlite_store stub's
   table. The real Kv stores Json.to_string and parses on read;
   the round trip is the identity on Json.t values, so the stub
   stores values directly (G352). Every operation is logged. *)


let get db ?on_invalid key =
  ignore on_invalid;
  let value = Hashtbl.find_opt db.Sqlite_store.kv key in
  Log.add (Printf.sprintf "kv.get db=%d key=%s -> %s" db.Sqlite_store.id key
          (match value with
           | Some json -> Json.to_string json
           | None -> "-");
     );
  value

let set db key value =
  Log.add (Printf.sprintf "kv.set db=%d key=%s value=%s" db.Sqlite_store.id key
          (Json.to_string value);
     );
  Hashtbl.replace db.Sqlite_store.kv key value

let remove db key =
  Log.add (Printf.sprintf "kv.remove db=%d key=%s" db.Sqlite_store.id key);
  Hashtbl.remove db.Sqlite_store.kv key
