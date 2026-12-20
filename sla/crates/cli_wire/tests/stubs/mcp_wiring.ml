let identity_provider (service : Identity.service) ~server ~identity :
    Mcp_remote.auth_provider =
  let refused = ref None in
  {
    Mcp_remote.token =
      (fun () ->
        match service.token identity with
        | Ok token ->
            refused := None;
            Some token
        | Error error ->
            refused := Some (Identity.error_message error);
            None);
    on_unauthorized =
      (fun _ ->
        match !refused with
        | Some message -> Error message
        | None ->
            let name =
              match service.get identity with
              | Some info -> Identity.name_of info
              | None -> identity
            in
            Error
              (Printf.sprintf
                 "MCP server \"%s\" refused the %s token. Sign in to %s \
                  again in /connect."
                 server name name));
  }
