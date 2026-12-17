(* simulation/src/manifest.ts DriveManifest.resolve: OPENCODE_DRIVE
   names an instance; "1" yields the default endpoints, otherwise
   the manifest JSON is read from
   $DRIVE_REGISTRY_DIR/<name>.json (default
   $XDG_STATE_HOME/opencode-drive/instances, XDG default
   ~/.local/state) and schema-validated: loopback ws endpoints with
   explicit ports, optional viewport PositiveInt cols/rows,
   optional recording.timeline absolute path. *)

type t = {
  ui : string;
  backend : string;
  viewport : (int * int) option;
  timeline : string option;
}

type error = { reason : string; path : string option; message : string }

let defaults =
  {
    ui = "ws://127.0.0.1:40900";
    backend = "ws://127.0.0.1:40950";
    viewport = None;
    timeline = None;
  }

let valid_name name =
  let n = String.length name in
  n >= 1 && n <= 64
  && (let c = name.[0] in
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9'))
  &&
  let rec go i =
    i >= n
    ||
    let c = name.[i] in
    ((c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c = '.' || c = '_' || c = '-')
    && go (i + 1)
  in
  go 1

let valid_endpoint value =
  let prefix = "ws://127.0.0.1:" in
  let plen = String.length prefix in
  String.length value > plen
  && String.sub value 0 plen = prefix
  &&
  let rest = String.sub value plen (String.length value - plen) in
  (* explicit port, optionally followed by a path *)
  let port_text =
    match String.index_opt rest '/' with
    | Some i -> String.sub rest 0 i
    | None -> rest
  in
  port_text <> ""
  && (try
        let port = int_of_string port_text in
        port >= 0 && string_of_int port = port_text
      with _ -> false)

let decode contents =
  match Json.parse contents with
  | Error e -> Error e.Json.message
  | Ok json -> (
      let endpoints = Json.find "endpoints" json in
      let string_field obj name =
        match obj with
        | Some obj -> (
            match Json.find name obj with
            | Some (Json.String value) -> Some value
            | _ -> None)
        | None -> None
      in
      match (string_field endpoints "ui", string_field endpoints "backend") with
      | Some ui, Some backend
        when valid_endpoint ui && valid_endpoint backend -> (
          let viewport =
            match Json.find "viewport" json with
            | None -> Ok None
            | Some obj -> (
                let pos name =
                  match Json.find name obj with
                  | Some (Json.Number text) -> (
                      match int_of_string_opt text with
                      | Some value when value > 0 -> Some value
                      | _ -> None)
                  | _ -> None
                in
                match (pos "cols", pos "rows") with
                | Some cols, Some rows -> Ok (Some (cols, rows))
                | _ -> Error "viewport cols/rows must be positive integers")
          in
          let timeline =
            match Json.find "recording" json with
            | None -> Ok None
            | Some obj -> (
                match Json.find "timeline" obj with
                | Some (Json.String path)
                  when String.length path > 0 && path.[0] = '/' ->
                    Ok (Some path)
                | _ -> Error "recording.timeline must be an absolute path")
          in
          match (viewport, timeline) with
          | Ok viewport, Ok timeline -> Ok { ui; backend; viewport; timeline }
          | Error message, _ | _, Error message -> Error message)
      | _ ->
          Error
            "endpoints.ui/backend must be loopback WebSocket endpoints with \
             an explicit port")

let resolve ?getenv () =
  let getenv = Option.value getenv ~default:Sys.getenv_opt in
  match getenv "OPENCODE_DRIVE" with
  | None ->
      Error
        {
          reason = "config";
          path = None;
          message = "Invalid Drive configuration: OPENCODE_DRIVE is not set";
        }
  | Some name when not (valid_name name) ->
      Error
        {
          reason = "config";
          path = None;
          message =
            "Invalid Drive configuration: OPENCODE_DRIVE must be a valid \
             Drive instance name";
        }
  | Some "1" -> Ok defaults
  | Some name ->
      let state =
        Option.value (getenv "XDG_STATE_HOME")
          ~default:
            (Filename.concat
               (Option.value (getenv "HOME") ~default:"")
               ".local/state")
      in
      let directory =
        Option.value (getenv "DRIVE_REGISTRY_DIR")
          ~default:(Filename.concat state "opencode-drive/instances")
      in
      let file = Filename.concat directory (name ^ ".json") in
      let read =
        try
          let ic = open_in_bin file in
          let contents = really_input_string ic (in_channel_length ic) in
          close_in ic;
          Ok contents
        with Sys_error _ ->
          if Sys.file_exists file then
            Error
              {
                reason = "read";
                path = Some file;
                message = "Failed to read Drive manifest: " ^ file;
              }
          else
            Error
              {
                reason = "not-found";
                path = Some file;
                message = "Drive manifest not found: " ^ file;
              }
      in
      Result.bind read (fun contents ->
          match decode contents with
          | Ok manifest -> Ok manifest
          | Error message ->
              Error
                {
                  reason = "decode";
                  path = Some file;
                  message =
                    "Invalid Drive manifest: " ^ file ^ ": " ^ message;
                })
