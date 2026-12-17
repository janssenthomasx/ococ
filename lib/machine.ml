(* Machine commands (cli machine add/list/remove/update), aligned
   with packages/cli/src/commands/handlers/machine/{common,add,list,
   remove,update}.ts. The CLI is a client of the background service:
   ensureMachineClient refuses --standalone and a disabled service,
   then talks to experimental.machine.* on the resolved server
   (protocol groups/machine.ts, schema/machine.ts). *)

let link_path = "/api/experimental/machine/link"

(* --- schema/machine.ts shapes --- *)

type refusal =
  | Protocol_mismatch of { worker : int; server : int }
  | Protocol_error

type connection = { kind : string; route_path : string option; rtt : float option }

type status =
  | Unpaired
  | Offline
  | Online of {
      os : string;
      arch : string;
      version : string option;
      connection : connection option;
    }
  | Incompatible of refusal

type info = { id : string; status : status }

type reach = Url of string | Iroh

type invite = {
  name : string;
  join : string;
  expires : int;
  reach : reach list option;
}

type update_result = {
  machine : string;
  version : string;
  state : string;
  running_processes : int option;
  active_forwards : int option;
}

(* TaggedError envelope {_tag, message, ...fields}. *)
type api_error = {
  tag : string;
  message : string;
  kind : string option;
  resource : string option;
  machine : string option;
}

let plain_error message =
  { tag = ""; message; kind = None; resource = None; machine = None }

let status_type = function
  | Unpaired -> "unpaired"
  | Offline -> "offline"
  | Online _ -> "online"
  | Incompatible _ -> "incompatible"

(* --- decoding --- *)

let string_field json key =
  match Json.find key json with Some (Json.String s) -> Some s | _ -> None

let int_field json key =
  match Json.find key json with Some value -> Json.as_int value | None -> None

let decode_refusal json =
  match string_field json "type" with
  | Some "protocol-mismatch" ->
      Some
        (Protocol_mismatch
           {
             worker = Option.value (int_field json "worker") ~default:0;
             server = Option.value (int_field json "server") ~default:0;
           })
  | Some "protocol-error" -> Some Protocol_error
  | _ -> None

let decode_connection json =
  match string_field json "type" with
  | Some kind ->
      let route = Json.find "route" json in
      Some
        {
          kind;
          route_path =
            (match route with
             | Some route -> string_field route "path"
             | None -> None);
          rtt =
            (match route with
             | Some route -> (
                 match Json.find "rtt" route with
                 | Some value -> Json.as_float value
                 | None -> None)
             | None -> None);
        }
  | None -> None

let decode_status json =
  match string_field json "type" with
  | Some "unpaired" -> Some Unpaired
  | Some "offline" -> Some Offline
  | Some "online" ->
      Some
        (Online
           {
             os = Option.value (string_field json "os") ~default:"";
             arch = Option.value (string_field json "arch") ~default:"";
             version = string_field json "version";
             connection =
               (match Json.find "connection" json with
                | Some value -> decode_connection value
                | None -> None);
           })
  | Some "incompatible" -> (
      match Json.find "reason" json with
      | Some reason -> (
          match decode_refusal reason with
          | Some refusal -> Some (Incompatible refusal)
          | None -> None)
      | None -> None)
  | _ -> None

let decode_info json =
  match (string_field json "id", Json.find "status" json) with
  | Some id, Some status -> (
      match decode_status status with
      | Some status -> Some { id; status }
      | None -> None)
  | _ -> None

let decode_reach json =
  match string_field json "type" with
  | Some "url" -> (
      match string_field json "url" with
      | Some url -> Some (Url url)
      | None -> None)
  | Some "iroh" -> Some Iroh
  | _ -> None

let decode_invite json =
  match
    ( string_field json "name",
      string_field json "join",
      int_field json "expires" )
  with
  | Some name, Some join, Some expires ->
      let reach =
        match Json.find "reach" json with
        | Some (Json.Array items) -> Some (List.filter_map decode_reach items)
        | _ -> None
      in
      Some { name; join; expires; reach }
  | _ -> None

let decode_update_result json =
  match
    ( string_field json "machine",
      string_field json "version",
      string_field json "state" )
  with
  | Some machine, Some version, Some state ->
      Some
        {
          machine;
          version;
          state;
          running_processes = int_field json "runningProcesses";
          active_forwards = int_field json "activeForwards";
        }
  | _ -> None

let decode_error status body =
  match Json.parse body with
  | Ok json -> (
      match string_field json "_tag" with
      | Some tag ->
          {
            tag;
            message =
              Option.value (string_field json "message")
                ~default:(Printf.sprintf "HTTP %d" status);
            kind = string_field json "kind";
            resource = string_field json "resource";
            machine = string_field json "machine";
          }
      | None ->
          plain_error
            (match string_field json "message" with
             | Some message -> message
             | None -> Printf.sprintf "HTTP %d" status))
  | Error _ -> plain_error (Printf.sprintf "HTTP %d" status)

(* --- formatting (common.ts) --- *)

let pad_end width s =
  if String.length s >= width then s
  else s ^ String.make (width - String.length s) ' '

let format_details = function
  | Online { os; arch; version; connection } ->
      let carrier =
        match connection with
        | None -> None
        | Some connection ->
            let parts =
              [ Some connection.kind ]
              @ (if connection.kind = "iroh" then
                   [
                     connection.route_path;
                     Option.map
                       (fun rtt ->
                         Printf.sprintf "%dms" (int_of_float (Float.round rtt)))
                       connection.rtt;
                   ]
                 else [])
            in
            Some (String.concat " " (List.filter_map Fun.id parts))
      in
      let parts =
        [ Some (os ^ "/" ^ arch) ]
        @ [ Option.map (fun v -> "v" ^ v) version; carrier ]
      in
      Some (String.concat "  " (List.filter_map Fun.id parts))
  | Incompatible Protocol_error ->
      Some
        "worker sent a first message this server can't read; update \
         opencode-worker on that machine"
  | Incompatible (Protocol_mismatch { worker; server }) ->
      let update =
        if worker < server then "update opencode-worker on that machine"
        else "update OpenCode on this server"
      in
      Some
        (Printf.sprintf "worker speaks protocol %d, this server needs %d; %s"
           worker server update)
  | Unpaired | Offline -> None

let format_list machines =
  match machines with
  | [] -> "No machines added."
  | _ ->
      let name_width =
        List.fold_left (fun acc m -> max acc (String.length m.id)) 0 machines
      in
      let status_width =
        List.fold_left
          (fun acc m -> max acc (String.length (status_type m.status)))
          0 machines
      in
      machines
      |> List.map (fun machine ->
             match format_details machine.status with
             | None ->
                 Printf.sprintf "%s  %s" (pad_end name_width machine.id)
                   (status_type machine.status)
             | Some details ->
                 Printf.sprintf "%s  %s  %s" (pad_end name_width machine.id)
                   (pad_end status_width (status_type machine.status))
                   details)
      |> String.concat "\n"

let format_expiry ~expires ~now =
  let remaining = max 0 (expires - now) in
  let minutes = int_of_float (Float.round (float_of_int remaining /. 60_000.0)) in
  let time = Unix.localtime (float_of_int expires /. 1000.0) in
  let at = Printf.sprintf "%02d:%02d" time.Unix.tm_hour time.Unix.tm_min in
  if minutes = 0 then
    Printf.sprintf "Expires in less than a minute (at %s)." at
  else
    Printf.sprintf "Expires in %d %s (at %s)." minutes
      (if minutes = 1 then "minute" else "minutes")
      at

let url_hostname url =
  match Service.split_url url with
  | Some (_, authority, _) ->
      let authority =
        match String.rindex_opt authority '@' with
        | Some i ->
            String.sub authority (i + 1) (String.length authority - i - 1)
        | None -> authority
      in
      if String.length authority > 0 && authority.[0] = '[' then
        match String.index_opt authority ']' with
        | Some i -> String.sub authority 0 (i + 1)
        | None -> authority
      else
        (match String.rindex_opt authority ':' with
         | Some i -> String.sub authority 0 i
         | None -> authority)
  | None -> ""

let format_add ~name ~join ~expires ~reach ~tty ~now =
  if not tty then join ^ "\n"
  else
    let addresses =
      match reach with
      | [] -> [ "  (none)" ]
      | _ ->
          List.map
            (function Url url -> "  " ^ url | Iroh -> "  iroh")
            reach
    in
    let access =
      if List.exists (function Iroh -> true | Url _ -> false) reach then
        "Works from any network."
      else if
        List.exists
          (function
            | Url url -> not (Service.is_loopback (url_hostname url))
            | Iroh -> false)
          reach
      then "Works from computers that can reach one of these addresses."
      else
        "Only works on this computer. Pass --url with an address other \
         computers can reach."
    in
    String.concat "\n"
      ([ Printf.sprintf "Machine: %s" name; format_expiry ~expires ~now; "";
         join; ""; access; "Addresses:" ]
      @ addresses)
    ^ "\n"

let json_string s = Json.to_string (Json.String s)

let format_error ?name error =
  match error.tag with
  | "ForbiddenError" ->
      "Machines are experimental and disabled on this server. Turn them on \
       with OPENCODE_FLAGS=machines or experimental.machines: true in your \
       config."
  | "InvalidRequestError" when error.kind = Some "invalid_name" ->
      let label =
        match name with None -> "That name" | Some name -> json_string name
      in
      Printf.sprintf
        "%s is not a valid machine name. Use lowercase letters, digits, and \
         hyphens, starting with a letter, 2 to 63 characters, and not \
         \"local\"."
        label
  | "MachineNotFoundError" ->
      let target =
        match name with
        | Some name -> name
        | None -> Option.value error.machine ~default:""
      in
      Printf.sprintf "No machine named %s." (json_string target)
  | "ConflictError" ->
      let target =
        match name with Some _ -> name | None -> error.resource
      in
      let label =
        match target with
        | None -> "This machine"
        | Some target -> Printf.sprintf "Machine %s" (json_string target)
      in
      Printf.sprintf
        "%s is already paired. Pass --replace to issue a new join string; \
         once the new computer joins, the computer currently paired stops \
         being able to connect."
        label
  | _ -> error.message

let plural count noun =
  Printf.sprintf "%d %s%s" count noun (if count = 1 then "" else "s")

let format_update result =
  match result.state with
  | "up-to-date" ->
      Printf.sprintf "%s already runs worker %s." result.machine
        result.version
  | "downloading" ->
      Printf.sprintf "%s is downloading worker %s." result.machine
        result.version
  | "draining" ->
      Printf.sprintf
        "%s has worker %s ready and restarts once %s and %s finish."
        result.machine result.version
        (plural (Option.value result.running_processes ~default:0)
           "running command")
        (plural (Option.value result.active_forwards ~default:0)
           "port forward")
  | "restarting" ->
      Printf.sprintf "%s is restarting on worker %s." result.machine
        result.version
  | _ -> result.machine

let format_update_error ?name error =
  match error.tag with
  | "ConflictError" | "ServiceUnavailableError" -> error.message
  | "InvalidRequestError" when error.kind = Some "invalid_version" ->
      error.message
  | _ -> format_error ?name error

(* machineReach: link URL per server URL, ws/wss, non-loopback first,
   deduplicated. *)
let machine_reach urls =
  let parsed =
    List.filter_map
      (fun raw ->
        match Service.split_url raw with
        | Some (scheme, authority, _) when authority <> "" ->
            let ws_scheme = if scheme = "https" then "wss" else "ws" in
            let href =
              Printf.sprintf "%s://%s%s" ws_scheme authority link_path
            in
            Some (href, Service.is_loopback (url_hostname raw))
        | _ -> None)
      urls
  in
  let ordered =
    List.filter (fun (_, loopback) -> not loopback) parsed
    @ List.filter (fun (_, loopback) -> loopback) parsed
  in
  let seen = ref [] in
  ordered
  |> List.filter_map (fun (href, _) ->
         if List.mem href !seen then None
         else begin
           seen := href :: !seen;
           Some (Url href)
         end)

(* --- client --- *)

type client = {
  request :
    method_name:string ->
    path:string ->
    body:Json.t option ->
    (int * string, api_error) result;
}

let data_of body =
  match Json.parse body with
  | Ok json -> Json.find "data" json
  | Error _ -> None

let call client ~method_name ~path ~body decode =
  match client.request ~method_name ~path ~body with
  | Error _ as error -> error
  | Ok (status, response_body) ->
      if status >= 200 && status < 300 then
        match decode response_body with
        | Some value -> Ok value
        | None ->
            Error
              (plain_error
                 (Printf.sprintf
                    "Server returned an unexpected machine response (HTTP %d)"
                    status))
      else Error (decode_error status response_body)

let list client =
  call client ~method_name:"GET" ~path:"/api/experimental/machine" ~body:None
    (fun body ->
      match data_of body with
      | Some (Json.Array items) -> Some (List.filter_map decode_info items)
      | _ -> None)

let info_urls client =
  call client ~method_name:"GET" ~path:"/api/info" ~body:None (fun body ->
      match Json.parse body with
      | Ok json -> (
          match Json.find "urls" json with
          | Some (Json.Array items) ->
              Some
                (List.filter_map
                   (function Json.String s -> Some s | _ -> None)
                   items)
          | _ -> Some [])
      | Error _ -> None)

let add client ~name ~reach ~replace =
  let reach_json =
    Json.Array
      (List.map
         (function
           | Url url ->
               Json.Object
                 [ ("type", Json.String "url"); ("url", Json.String url) ]
           | Iroh -> Json.Object [ ("type", Json.String "iroh") ])
         reach)
  in
  let fields =
    [ ("name", Json.String name); ("reach", reach_json) ]
    @ (if replace then [ ("replace", Json.Bool true) ] else [])
  in
  call client ~method_name:"POST" ~path:"/api/experimental/machine"
    ~body:(Some (Json.Object fields))
    (fun body ->
      match data_of body with
      | Some data -> decode_invite data
      | None -> None)

let percent_encode s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
          Buffer.add_char buf c
      | c -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents buf

let remove client ~name =
  match
    client.request ~method_name:"DELETE"
      ~path:("/api/experimental/machine/" ^ percent_encode name)
      ~body:None
  with
  | Error _ as error -> error
  | Ok (status, body) ->
      if status >= 200 && status < 300 then Ok ()
      else Error (decode_error status body)

let update client ~name ~version ~force =
  let fields =
    (match version with
     | Some version -> [ ("version", Json.String version) ]
     | None -> [])
    @ [ ("mode", Json.String (if force then "force" else "drain")) ]
  in
  call client ~method_name:"POST"
    ~path:("/api/experimental/machine/" ^ percent_encode name ^ "/update")
    ~body:(Some (Json.Object fields))
    (fun body ->
      match data_of body with
      | Some data -> decode_update_result data
      | None -> None)

(* --- update flow (update.ts runMachineUpdate) --- *)

type output = { stdout : string -> unit; stderr : string -> unit }

let skip_reason status =
  match status with
  | Incompatible _ ->
      "incompatible, " ^ Option.value (format_details status) ~default:""
  | _ -> status_type status

let describe_now = function
  | None -> ""
  | Some (Online { version = Some version; _ }) -> "; it runs " ^ version
  | Some (Online _) -> "; it is online"
  | Some status -> "; it is " ^ status_type status

(* Polls every two seconds, at most 45 attempts (90s). *)
let reconnect client ~pending ~output ~interval_ms ~attempts ~sleep =
  let pending = ref pending in
  let refused = ref false in
  let last = ref [] in
  let attempt = ref 0 in
  let failure = ref None in
  while !attempt < attempts && !pending <> [] && !failure = None do
    if !attempt > 0 then sleep interval_ms;
    (match list client with
     | Error error -> failure := Some error
     | Ok machines ->
         List.iter
           (fun machine ->
             match List.assoc_opt machine.id !pending with
             | None -> ()
             | Some version ->
                 last :=
                   (machine.id, machine.status)
                   :: List.remove_assoc machine.id !last;
                 match machine.status with
                 | Online { version = Some current; _ }
                   when current = version ->
                     output.stdout
                       (Printf.sprintf "%s is online on worker %s." machine.id
                          version);
                     pending := List.remove_assoc machine.id !pending
                 | Incompatible _ ->
                     output.stderr
                       (Printf.sprintf "%s came back incompatible: %s."
                          machine.id
                          (Option.value (format_details machine.status)
                             ~default:""));
                     refused := true;
                     pending := List.remove_assoc machine.id !pending
                 | _ -> ())
           machines);
    incr attempt
  done;
  match !failure with
  | Some error -> Error error
  | None ->
      let seconds =
        int_of_float
          (Float.round (float_of_int interval_ms /. 1000.0 *. float_of_int attempts))
      in
      List.iter
        (fun (name, version) ->
          output.stderr
            (Printf.sprintf
               "Timed out after %ds waiting for %s to come back on worker \
                %s%s."
               seconds name version
               (describe_now (List.assoc_opt name !last))))
        !pending;
      Ok (!refused || !pending <> [])

let run_update client ~name ~all ~version ~force ~wait ~output
    ?(interval_ms = 2_000) ?(attempts = 45)
    ?(sleep = fun ms -> ignore (Unix.select [] [] [] (float_of_int ms /. 1000.0)))
    () =
  let targets =
    match (name, all) with
    | Some _, true -> Error (plain_error "Pass a machine name or --all, not both.")
    | Some name, false -> Ok [ name ]
    | None, false ->
        Error
          (plain_error
             "Pass a machine name, or --all to update every online machine.")
    | None, true -> (
        match list client with
        | Error _ as error -> error
        | Ok machines ->
            List.iter
              (fun machine ->
                if status_type machine.status <> "online" then
                  output.stdout
                    (Printf.sprintf "Skipping %s: %s." machine.id
                       (skip_reason machine.status)))
              machines;
            let online =
              machines
              |> List.filter (fun m -> status_type m.status = "online")
              |> List.map (fun m -> m.id)
            in
            if online = [] then output.stdout "No online machines to update.";
            Ok online)
  in
  match targets with
  | Error _ as error -> error
  | Ok targets ->
      let results =
        List.map
          (fun name ->
            match update client ~name ~version ~force with
            | Ok result ->
                output.stdout (format_update result);
                Some result
            | Error error ->
                output.stderr (format_update_error ~name error);
                None)
          targets
      in
      let updated = List.filter_map Fun.id results in
      let failed = List.length updated < List.length targets in
      if not wait then Ok failed
      else
        let pending =
          updated
          |> List.filter (fun result -> result.state <> "up-to-date")
          |> List.map (fun (result : update_result) -> (result.machine, result.version))
        in
        (match reconnect client ~pending ~output ~interval_ms ~attempts ~sleep with
         | Error _ as error -> error
         | Ok reconnect_failed -> Ok (reconnect_failed || failed))

(* --- real HTTP client over curl (headers via config pipe) --- *)

let curl_escape value =
  let buf = Buffer.create (String.length value + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' | '\r' -> ()
      | c -> Buffer.add_char buf c)
    value;
  Buffer.contents buf

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec loop offset =
    if offset < Bytes.length bytes then
      loop (offset + Unix.write fd bytes offset (Bytes.length bytes - offset))
  in
  loop 0

(* Split a curl -i response, skipping interim 1xx and proxy CONNECT
   header blocks. *)
let split_response raw =
  let rec find_header_end i =
    if i + 4 <= String.length raw && String.sub raw i 4 = "\r\n\r\n" then
      Some (i, 4)
    else if i + 2 <= String.length raw && String.sub raw i 2 = "\n\n" then
      Some (i, 2)
    else if i < String.length raw then find_header_end (i + 1)
    else None
  in
  let rec go raw =
    match find_header_end 0 with
    | None -> None
    | Some (index, sep) ->
        let head = String.sub raw 0 index in
        let body =
          String.sub raw (index + sep) (String.length raw - index - sep)
        in
        let lines =
          head |> String.split_on_char '\n' |> List.map String.trim
        in
        (match lines with
         | status_line :: _ -> (
             match String.split_on_char ' ' status_line with
             | _ :: code :: _ -> (
                 match int_of_string_opt code with
                 | Some code when code >= 100 && code < 200 -> go body
                 | Some 200
                   when String.lowercase_ascii status_line
                        |> fun s ->
                        let needle = "connection established" in
                        let rec contains i =
                          i + String.length needle <= String.length s
                          && (String.sub s i (String.length needle) = needle
                              || contains (i + 1))
                        in
                        contains 0 ->
                     go body
                 | Some code -> Some (code, body)
                 | None -> None)
             | _ -> None)
         | [] -> None)
  in
  go raw

let http_client ~endpoint =
  let base =
    let url = endpoint.Service.url in
    let rec strip s =
      if String.length s > 0 && s.[String.length s - 1] = '/' then
        strip (String.sub s 0 (String.length s - 1))
      else s
    in
    strip url
  in
  {
    request =
      (fun ~method_name ~path ~body ->
        let url = base ^ path in
        let headers =
          Service.auth_headers endpoint
          @ [ ("accept", "application/json") ]
          @ (match body with
             | Some _ -> [ ("content-type", "application/json") ]
             | None -> [])
        in
        let body_text =
          match body with Some json -> Json.to_string json | None -> ""
        in
        let config_r, config_w = Unix.pipe ~cloexec:false () in
        Unix.set_close_on_exec config_w;
        let body_r, body_w = Unix.pipe ~cloexec:true () in
        let out_r, out_w = Unix.pipe ~cloexec:true () in
        Unix.set_close_on_exec body_w;
        Unix.set_close_on_exec out_r;
        let err_path = Filename.temp_file "opencode-machine-" ".err" in
        let err_fd = Unix.openfile err_path [ Unix.O_CLOEXEC; Unix.O_RDWR ] 0o600 in
        Unix.unlink err_path;
        Unix.set_close_on_exec err_fd;
        let args =
          [|
            "curl"; "-sS"; "-i"; "-X"; method_name; "-K";
            Printf.sprintf "/dev/fd/%d" (Obj.magic config_r : int);
            "--data-binary"; "@-"; url;
          |]
        in
        match
          (try Ok (Unix.create_process "curl" args body_r out_w err_fd)
           with Unix.Unix_error (err, _, _) ->
             Error (Unix.error_message err))
        with
        | Error message ->
            List.iter
              (fun fd -> try Unix.close fd with _ -> ())
              [ config_r; config_w; body_r; body_w; out_r; out_w; err_fd ];
            Error (plain_error message)
        | Ok pid ->
            Unix.close config_r;
            Unix.close body_r;
            Unix.close out_w;
            let config =
              headers
              |> List.map (fun (name, value) ->
                     Printf.sprintf "header = \"%s: %s\"\n" name
                       (curl_escape value))
              |> String.concat ""
            in
            (try write_all config_w config with _ -> ());
            Unix.close config_w;
            (try write_all body_w body_text with _ -> ());
            Unix.close body_w;
            let buf = Buffer.create 8192 in
            let chunk = Bytes.create 8192 in
            let rec read_loop () =
              match Unix.read out_r chunk 0 (Bytes.length chunk) with
              | 0 -> ()
              | count ->
                  Buffer.add_subbytes buf chunk 0 count;
                  read_loop ()
            in
            (try read_loop () with Unix.Unix_error _ -> ());
            let _, status = Unix.waitpid [] pid in
            Unix.close out_r;
            let stderr_text =
              let size = (Unix.fstat err_fd).Unix.st_size in
              ignore (Unix.lseek err_fd 0 Unix.SEEK_SET);
              let bytes = Bytes.create size in
              let rec fill offset =
                if offset < size then
                  fill (offset + Unix.read err_fd bytes offset (size - offset))
              in
              fill 0;
              String.trim (Bytes.to_string bytes)
            in
            Unix.close err_fd;
            (match status with
             | Unix.WEXITED 0 -> (
                 match split_response (Buffer.contents buf) with
                 | Some response -> Ok response
                 | None ->
                     Error
                       (plain_error "Invalid HTTP response from server"))
             | Unix.WEXITED code ->
                 Error
                   (plain_error
                      (if stderr_text = "" then
                         Printf.sprintf "curl exited with code %d" code
                       else stderr_text))
             | Unix.WSIGNALED _ | Unix.WSTOPPED _ ->
                 Error
                   (plain_error "Connection lost while reading the response")));
  }
