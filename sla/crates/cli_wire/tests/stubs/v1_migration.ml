type progress = {
  label : string;
  numerator : int option;
  denominator : int option;
}

type status = Required | Completed | Running of progress | Error of string

let status_to_json = function
  | Required -> Json.Object [ ("status", Json.String "required") ]
  | Completed -> Json.Object [ ("status", Json.String "completed") ]
  | Running progress ->
      Json.Object
        [
          ("status", Json.String "running");
          ( "progress",
            Json.Object
              ([ ("label", Json.String progress.label) ]
              @ (match progress.numerator with
                 | Some n -> [ ("numerator", Json.Number (string_of_int n)) ]
                 | None -> [])
              @
              match progress.denominator with
              | Some n -> [ ("denominator", Json.Number (string_of_int n)) ]
              | None -> []) );
        ]
  | Error message ->
      Json.Object
        [ ("status", Json.String "error"); ("error", Json.String message) ]

type resolved_directory = {
  project_id : string;
  project_canonical : string;
  project_vcs : string option;
  path : string;
}

type options = {
  data_dir : string;
  next_database_path : string option;
  resolve_directory : string -> resolved_directory option;
  now_ms : unit -> int;
  on_warning : string -> unit;
}

let default_options ~data_dir =
  {
    data_dir;
    next_database_path = None;
    resolve_directory = (fun _ -> None);
    now_ms = (fun () -> int_of_float (Unix.gettimeofday () *. 1000.));
    on_warning = (fun _ -> ());
  }

let run_result : (status, string) result ref = ref (Ok Completed)
let status_script : status ref = ref Completed

let run_layer db options =
  Trace.add
    ("v1.run_layer|" ^ Sqlite_store.path db ^ "|" ^ options.data_dir);
  match !run_result with
  | Ok _ ->
      Trace.add "v1.run|completed";
      Ok Completed
  | Error message ->
      Trace.add ("v1.run|error|" ^ message);
      Error (Sqlite_store.Sqlite_error message)

let status _db =
  let status = !status_script in
  Trace.add ("v1.status|" ^ Json.to_string (status_to_json status));
  Ok status
