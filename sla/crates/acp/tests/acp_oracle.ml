let () =
  Printf.printf "protocol %d %s %s\n" Acp.protocol_version Acp.auth_method_id Acp.default_version;
  Printf.printf "error %d %s\n" (Acp.invalid_params "bad").Acp.code (Acp.invalid_params "bad").Acp.message;
  Printf.printf "not-found %d %s\n" (Acp.session_not_found "ses_9").Acp.code (Acp.session_not_found "ses_9").Acp.message;
  Printf.printf "field %s\n" (match Acp.string_field "name" (Json.Object [("name", Json.String "x")]) with Some s -> s | None -> "none");
  ()
