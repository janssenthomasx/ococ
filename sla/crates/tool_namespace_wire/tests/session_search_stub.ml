(* Stub: lib/session_search.ml build_all/search surface
   tool_namespace_wire uses, scripted (G353): the FTS index
   itself is host state; the wire only branches on Ok/Error and
   forwards the input record, which is logged verbatim. *)

type input = {
  query : string option;
  project_id : string option;
  session_id : string option;
  directory : string option;
  subagents : bool option;
  limit : int option;
  offset : int option;
}

let build_queue : (unit, string) result list ref = ref []
let search_queue : (Json.t, string) result list ref = ref []

let opt_string = function None -> "-" | Some value -> value
let opt_bool = function None -> "-" | Some value -> string_of_bool value
let opt_int = function None -> "-" | Some value -> string_of_int value

let build_all db =
  Log.add (Printf.sprintf "search.build_all db=%d" db.Sqlite_store.id);
  match !build_queue with
  | [] -> Ok ()
  | result :: rest ->
      build_queue := rest;
      result

let search db input =
  Log.add (Printf.sprintf
          "search.search db=%d query=%s project=%s session=%s directory=%s \
           subagents=%s limit=%s offset=%s"
          db.Sqlite_store.id (opt_string input.query)
          (opt_string input.project_id) (opt_string input.session_id)
          (opt_string input.directory) (opt_bool input.subagents)
          (opt_int input.limit) (opt_int input.offset));
  match !search_queue with
  | [] -> Ok (Json.Object [ ("results", Json.Array []) ])
  | result :: rest ->
      search_queue := rest;
      result
