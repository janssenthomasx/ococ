open Ocaml_opencode_lib

let () =
  let store = Session_store.create_store () in
  let err text =
    match Session_cmd.import_into store text with
    | Error message -> message
    | Ok _ -> "ok"
  in
  assert (err "not json" = "SchemaError: Expected a valid JSON string");
  assert (err "[]" = "SchemaError: Expected object");
  assert (err "{}" = "Error: Failed to import session: Bad Request");
  assert (
    err {|{"info":{"id":"ses_x","title":"T"},"messages":[]}|}
    = "Error: Failed to import session: Bad Request");
  let full =
    {|{"info":{"id":"ses_test123","projectID":"p","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"time":{"created":1,"updated":2},"location":{"directory":"/tmp"}},"messages":[]}|}
  in
  (match Session_cmd.import_into store full with
   | Ok (Session_cmd.Imported "ses_test123") -> ()
   | _ -> assert false);
  print_endline "test_par14 ok"
