(* Oauth_refresh stub: refresh_via_endpoint with the real
   lib/oauth_refresh.ml semantics (form body, token response
   parse, invalid_grant handling, apply with scope rewrite). *)

type token_request = { url : string; content_type : string; body : string }

type tokens = {
  access_token : string;
  refresh_token : string;
  expires_in : int option;
  scope : string option;
}

let parse_token_response body =
  match Json.parse body with
  | Error _ -> Error "token response is not valid JSON"
  | Ok json -> (
      let string_field name =
        match Json.find name json with
        | Some (Json.String value) -> Some value
        | _ -> None
      in
      match (string_field "access_token", string_field "refresh_token") with
      | Some access_token, Some refresh_token ->
          Ok
            {
              access_token;
              refresh_token;
              expires_in =
                (match Json.find "expires_in" json with
                 | Some value -> Json.as_int value
                 | None -> None);
              scope = string_field "scope";
            }
      | _ -> Error "token response is missing access_token or refresh_token")

let is_invalid_grant body =
  match Json.parse body with
  | Ok json -> Json.find "error" json = Some (Json.String "invalid_grant")
  | Error _ -> false

let form_encode pairs =
  let encode text =
    let buffer = Buffer.create (String.length text) in
    String.iter
      (fun c ->
        match c with
        | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
            Buffer.add_char buffer c
        | ' ' -> Buffer.add_char buffer '+'
        | c -> Printf.bprintf buffer "%%%02X" (Char.code c))
      text;
    Buffer.contents buffer
  in
  pairs
  |> List.map (fun (name, value) -> encode name ^ "=" ^ encode value)
  |> String.concat "&"

let refresh_request ~url ~client_id ?resource current =
  match current with
  | Credential.OAuth { refresh = refresh_token; _ } ->
      Ok
        {
          url;
          content_type = "application/x-www-form-urlencoded";
          body =
            form_encode
              ([
                 ("grant_type", "refresh_token");
                 ("client_id", client_id);
                 ("refresh_token", refresh_token);
               ]
              @
              match resource with
              | Some resource -> [ ("resource", resource) ]
              | None -> []);
        }
  | _ -> Error "credential is not an OAuth credential"

let apply_token_response ~now_ms current tokens =
  match current with
  | Credential.OAuth { method_id; metadata; _ } ->
      let metadata =
        match (metadata, tokens.scope) with
        | fields_opt, Some scope ->
            let fields = Option.value fields_opt ~default:[] in
            let scopes =
              String.split_on_char ' ' scope
              |> List.filter (fun part -> part <> "")
              |> List.map (fun part -> Json.String part)
            in
            Some
              (List.filter (fun (name, _) -> name <> "scopes") fields
              @ [ ("scopes", Json.Array scopes) ])
        | _ -> metadata
      in
      Credential.OAuth
        {
          method_id;
          refresh = tokens.refresh_token;
          access = tokens.access_token;
          expires = now_ms + (Option.value tokens.expires_in ~default:3600 * 1000);
          metadata;
        }
  | other -> other

let refresh_via_endpoint ~url ~client_id ?resource ?rejected_message ~send
    ~now_ms current =
  match refresh_request ~url ~client_id ?resource current with
  | Error message -> Error message
  | Ok request -> (
      match send request with
      | Error message -> Error message
      | Ok (status, body) ->
          if status >= 200 && status < 300 then
            match parse_token_response body with
            | Ok tokens -> Ok (apply_token_response ~now_ms current tokens)
            | Error message -> Error message
          else if is_invalid_grant body then
            Error
              (Option.value rejected_message
                 ~default:(Printf.sprintf "Request failed: %d" status))
          else Error (Printf.sprintf "Request failed: %d" status))
