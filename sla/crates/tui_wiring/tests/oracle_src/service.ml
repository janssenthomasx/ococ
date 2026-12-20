let random_uuid () =
  let n = Twlog.next_id "uuid" in
  Twlog.logf "service.random_uuid -> uuid-%d" n;
  Printf.sprintf "uuid-%d" n
