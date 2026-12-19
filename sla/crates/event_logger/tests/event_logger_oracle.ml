(* Differential oracle for the event_logger crate: canonical
   lines from the OCaml original (lib/event_logger.ml) with real
   closures recording a trace. *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let rec canon = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number raw -> "num(" ^ esc raw ^ ")"
  | Json.String s -> "str(" ^ esc s ^ ")"
  | Json.Array items -> "[" ^ String.concat "," (List.map canon items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ canon v) fields)
      ^ "}"

let trace = ref []

let listener id _event = trace := Printf.sprintf "n%d" id :: !trace

let report_publish label t event =
  trace := [];
  Event_logger.publish t event;
  Printf.printf "%s %s -> [%s]\n" label (esc event.Event_logger.type_)
    (String.concat "," (List.rev !trace))

let ev type_ data = { Event_logger.type_; data }
let data_obj = Json.Object [ ("id", Json.String "x1"); ("n", Json.Number "3") ]

let () =
  List.iteri
    (fun k ty ->
      Printf.printf "L%d %s logged=%d\n" k (esc ty)
        (if Event_logger.is_logged ty then 1 else 0))
    [
      "agent.updated"; "provider.updated"; "model.updated";
      "command.updated"; "config.updated"; "agent.created"; "";
      "Agent.updated"; "config.updated ";
    ];
  let report_entry label event =
    Printf.printf "%s %s entry=%s\n" label (esc event.Event_logger.type_)
      (match Event_logger.log_entry event with
       | Some entry -> canon entry
       | None -> "none")
  in
  report_entry "G0" (ev "model.updated" data_obj);
  report_entry "G1" (ev "model.updated" Json.Null);
  report_entry "G2" (ev "session.created" data_obj);
  report_entry "G3" (ev "config.updated" (Json.String "hi"));
  let t = Event_logger.create () in
  report_publish "P0" t (ev "model.updated" Json.Null);
  let u1 = Event_logger.listen t (listener 1) in
  let u2 = Event_logger.listen t (listener 2) in
  report_publish "P1" t (ev "model.updated" Json.Null);
  report_publish "P2" t (ev "session.created" Json.Null);
  (* Same closure value registered twice: physical identity. *)
  let l1 = listener 1 in
  let t = Event_logger.create () in
  let u1 = Event_logger.listen t l1 in
  let _u2 = Event_logger.listen t (listener 2) in
  let _u1b = Event_logger.listen t l1 in
  report_publish "P3" t (ev "agent.updated" Json.Null);
  u1 ();
  report_publish "P4" t (ev "agent.updated" Json.Null);
  report_publish "P5" t (ev "agent.updated" Json.Null);
  _u2 ();
  report_publish "P6" t (ev "agent.updated" Json.Null);
  let t = Event_logger.create () in
  let log entry = trace := ("log:" ^ canon entry) :: !trace in
  let a1 = Event_logger.attach ~bus:t ~log in
  let _u7 = Event_logger.listen t (listener 7) in
  report_publish "P7" t (ev "provider.updated" data_obj);
  report_publish "P8" t (ev "session.created" data_obj);
  let a2 = Event_logger.attach ~bus:t ~log in
  report_publish "P9" t (ev "command.updated" Json.Null);
  a1 ();
  report_publish "P10" t (ev "command.updated" Json.Null);
  a2 ();
  report_publish "P11" t (ev "command.updated" Json.Null);
  report_publish "P12" t (ev "config.updated" (Json.Bool true));
  let t = Event_logger.create () in
  for i = 0 to 19 do
    ignore (Event_logger.listen t (listener i))
  done;
  report_publish "P13" t (ev "model.updated" Json.Null);
  let t = Event_logger.create () in
  let unsubs =
    List.init 20 (fun i -> Event_logger.listen t (listener i))
  in
  List.nth unsubs 10 ();
  report_publish "P14" t (ev "model.updated" Json.Null);
  let alias = t in
  ignore (Event_logger.listen alias (listener 99));
  report_publish "P15" t (ev "model.updated" Json.Null)
