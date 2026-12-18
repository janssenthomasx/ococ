(* Service / serve lifecycle, 1:1 semantic replica of opencode.
   Mirrors packages/cli/src/commands/handlers/{serve,service/*}.ts,
   packages/cli/src/server-process.ts, services/{service-config,
   service-registration,standalone,server-connection,service-urls}.ts,
   packages/client/src/{service,service-probe,service-timing,
   service-version,service-contender,effect/service}.ts and
   packages/server/src/{cors,process,service-status}.ts.

   The v2 serve command has no --mdns flag (that was v1); its flags are
   --hostname, --port (0..65535), repeatable non-empty --cors, --service
   and --stdio, and --service/--stdio cannot be combined. The background
   service advertises itself through a registration file in the state
   directory (service.json, mode 0600: id?, version?, url, pid,
   password?); clients discover it by probing GET /api/info and checking
   pid/version against the registration. Service configuration lives in
   the config directory under the same filename. *)

(* --- small helpers --- *)

let starts_with prefix s =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

let ends_with suffix s =
  let n = String.length suffix and m = String.length s in
  m >= n && String.sub s (m - n) n = suffix

let trim = Http_server.trim

let mkdir_p dir =
  let rec go path =
    if path = "" || path = "." || path = "/" then ()
    else if Sys.file_exists path then ()
    else begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o777 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go dir

let read_file path =
  try
    let ic = open_in_bin path in
    let buf = Buffer.create 1024 in
    (try
       while true do
         Buffer.add_channel buf ic 4096
       done
     with End_of_file -> ());
    close_in ic;
    Some (Buffer.contents buf)
  with Sys_error _ -> None

(* Atomic write like the original: temp file mode 0600, then rename. *)
let write_file_atomic path contents =
  mkdir_p (Filename.dirname path);
  let temp =
    Printf.sprintf "%s.%d.tmp" path (Unix.getpid ())
  in
  let fd =
    Unix.openfile temp [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
  in
  Unix.fchmod fd 0o600;
  Http_server.write_all fd contents;
  Unix.close fd;
  Unix.rename temp path

let random_bytes n =
  let ic = open_in_bin "/dev/urandom" in
  let bytes = Bytes.create n in
  really_input ic bytes 0 n;
  close_in ic;
  Bytes.to_string bytes

let base64url_encode s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < String.length s then
        Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < String.length s then Buffer.add_char buf alphabet.[c land 63];
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let base64_encode s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < String.length s then
           alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < String.length s then alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

(* randomBytes(32).toString("base64url") in the original. *)
let random_password () = base64url_encode (random_bytes 32)

(* 64 random bits as 16 hex characters, a valid DNS label (remote route). *)
let random_route () =
  let bytes = random_bytes 8 in
  let buf = Buffer.create 16 in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) bytes;
  Buffer.contents buf

let random_uuid () =
  let bytes = Bytes.of_string (random_bytes 16) in
  Bytes.set bytes 6
    (Char.chr ((Char.code (Bytes.get bytes 6) land 0x0f) lor 0x40));
  Bytes.set bytes 8
    (Char.chr ((Char.code (Bytes.get bytes 8) land 0x3f) lor 0x80));
  let hex i = Printf.sprintf "%02x" (Char.code (Bytes.get bytes i)) in
  String.concat ""
    [
      hex 0; hex 1; hex 2; hex 3; "-"; hex 4; hex 5; "-"; hex 6; hex 7; "-";
      hex 8; hex 9; "-"; hex 10; hex 11; hex 12; hex 13; hex 14; hex 15;
    ]

(* SHA-1, for Hash.fast in packages/util/src/hash.ts (channel port and
   legacy registration filename). *)
let sha1_hex input =
  let len = String.length input in
  let bitlen = Int64.mul (Int64.of_int len) 8L in
  let padded_len = ((len + 9 + 63) / 64) * 64 in
  let msg = Bytes.make padded_len '\000' in
  Bytes.blit_string input 0 msg 0 len;
  Bytes.set msg len '\128';
  for i = 0 to 7 do
    Bytes.set msg (padded_len - 1 - i)
      (Char.chr
         (Int64.to_int (Int64.shift_right_logical bitlen (8 * i)) land 0xff))
  done;
  let ( <<< ) x n =
    Int32.logor (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n))
  in
  let h =
    [|
      0x67452301l; 0xEFCDAB89l; 0x98BADCFEl; 0x10325476l; 0xC3D2E1F0l;
    |]
  in
  let w = Array.make 80 0l in
  for chunk = 0 to padded_len / 64 - 1 do
    for i = 0 to 15 do
      let o = (chunk * 64) + (i * 4) in
      w.(i) <-
        Int32.logor
          (Int32.shift_left (Int32.of_int (Char.code (Bytes.get msg o))) 24)
          (Int32.logor
             (Int32.shift_left
                (Int32.of_int (Char.code (Bytes.get msg (o + 1))))
                16)
             (Int32.logor
                (Int32.shift_left
                   (Int32.of_int (Char.code (Bytes.get msg (o + 2))))
                   8)
                (Int32.of_int (Char.code (Bytes.get msg (o + 3))))))
    done;
    for i = 16 to 79 do
      w.(i) <-
        (Int32.logxor w.(i - 3)
           (Int32.logxor w.(i - 8) (Int32.logxor w.(i - 14) w.(i - 16))))
        <<< 1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) in
    let d = ref h.(3) and e = ref h.(4) in
    for i = 0 to 79 do
      let f, k =
        if i < 20 then
          ( Int32.logor
              (Int32.logand !b !c)
              (Int32.logand (Int32.lognot !b) !d),
            0x5A827999l )
        else if i < 40 then
          (Int32.logxor !b (Int32.logxor !c !d), 0x6ED9EBA1l)
        else if i < 60 then
          ( Int32.logor (Int32.logand !b !c)
              (Int32.logor (Int32.logand !b !d) (Int32.logand !c !d)),
            0x8F1BBCDCl )
        else (Int32.logxor !b (Int32.logxor !c !d), 0xCA62C1D6l)
      in
      let temp =
        Int32.add
          (Int32.add
             (Int32.add (!a <<< 5) f)
             (Int32.add !e k))
          w.(i)
      in
      e := !d;
      d := !c;
      c := !b <<< 30;
      b := !a;
      a := temp
    done;
    h.(0) <- Int32.add h.(0) !a;
    h.(1) <- Int32.add h.(1) !b;
    h.(2) <- Int32.add h.(2) !c;
    h.(3) <- Int32.add h.(3) !d;
    h.(4) <- Int32.add h.(4) !e
  done;
  let buf = Buffer.create 40 in
  Array.iter (fun x -> Printf.bprintf buf "%08lx" x) h;
  Buffer.contents buf

(* --- channel, filenames, default port (service-config.ts) --- *)

(* OPENCODE_CHANNEL is a build-time constant in the original; an
   unchannelled build is "local". *)
let default_channel = "local"

let filename ?(channel = default_channel) () =
  match channel with
  | "latest" | "dev" | "beta" | "next" -> "service.json"
  | _ ->
      let sanitized =
        String.map
          (fun c ->
            match c with
            | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '_' | '-' -> c
            | _ -> '-')
          channel
      in
      "service-" ^ sanitized ^ ".json"

let legacy_filename ?(channel = default_channel) () =
  match channel with
  | "latest" | "local" -> None
  | _ -> Some ("service-" ^ sha1_hex channel ^ ".json")

let channel_port channel =
  match channel with
  | "latest" | "dev" | "beta" | "next" -> 0xc0de
  | "local" -> 0xc0df
  | _ ->
      let hash = sha1_hex channel in
      10_000 + (int_of_string ("0x" ^ String.sub hash 0 8) mod 50_000)

let default_port ?(channel = default_channel) ?(platform = "linux") () =
  let port = channel_port channel in
  (* Windows reserved ranges: 0xC0DE becomes 0x70DE (see original). *)
  if platform = "win32" && port >= 0x8000 then 0x7000 lor (port land 0xfff)
  else port

let registration_file paths ?channel () =
  Global_paths.join paths.Global_paths.state (filename ?channel ())

let config_file paths ?channel () =
  Global_paths.join paths.Global_paths.config (filename ?channel ())

(* --- service configuration (ServiceConfig.Info) --- *)

type config = {
  disabled : bool option;
  remote_route : string option;
  remote_accepted : bool;
  hostname : string option;
  port : int option;
  password : string option;
  cors : string list option;
  env : (string * string) list option;
}

let empty_config =
  {
    disabled = None;
    remote_route = None;
    remote_accepted = false;
    hostname = None;
    port = None;
    password = None;
    cors = None;
    env = None;
  }

let config_keys =
  [ "disabled"; "remote"; "hostname"; "port"; "password"; "cors"; "env" ]

let config_to_json config =
  let fields = ref [] in
  let add name value = fields := (name, value) :: !fields in
  (match config.disabled with
   | Some value -> add "disabled" (Json.Bool value)
   | None -> ());
  (match config.remote_route with
   | Some route ->
       add "remote" (Json.Object [ ("route", Json.String route) ])
   | None -> ());
  if config.remote_accepted then add "remoteAccepted" (Json.Bool true);
  (match config.hostname with
   | Some value -> add "hostname" (Json.String value)
   | None -> ());
  (match config.port with
   | Some value -> add "port" (Json.Number (string_of_int value))
   | None -> ());
  (match config.password with
   | Some value -> add "password" (Json.String value)
   | None -> ());
  (match config.cors with
   | Some values ->
       add "cors" (Json.Array (List.map (fun v -> Json.String v) values))
   | None -> ());
  (match config.env with
   | Some values ->
       add "env"
         (Json.Object (List.map (fun (k, v) -> (k, Json.String v)) values))
   | None -> ());
  Json.Object (List.rev !fields)

(* Returns (config, legacy_remote) where legacy_remote is [Some enabled]
   when the file used the old boolean remote form. *)
let config_of_json json =
  match json with
  | Json.Object _ ->
      let bool_field name =
        match Json.find name json with
        | None -> Ok None
        | Some (Json.Bool value) -> Ok (Some value)
        | Some _ -> Error (name ^ " must be a boolean")
      in
      let string_field name =
        match Json.find name json with
        | None -> Ok None
        | Some (Json.String value) -> Ok (Some value)
        | Some _ -> Error (name ^ " must be a string")
      in
      let ( let* ) = Result.bind in
      let* disabled = bool_field "disabled" in
      let* remote_accepted =
        match Json.find "remoteAccepted" json with
        | None -> Ok false
        | Some (Json.Bool true) -> Ok true
        | Some _ -> Error "remoteAccepted must be true"
      in
      let* hostname = string_field "hostname" in
      let* password = string_field "password" in
      let* port =
        match Json.find "port" json with
        | None -> Ok None
        | Some value -> (
            match Json.as_int value with
            | Some port when port >= 1 && port <= 65_535 -> Ok (Some port)
            | _ -> Error "port must be an integer between 1 and 65535")
      in
      let* cors =
        match Json.find "cors" json with
        | None -> Ok None
        | Some (Json.Array items) ->
            let rec go acc = function
              | [] -> Ok (Some (List.rev acc))
              | Json.String value :: rest -> go (value :: acc) rest
              | _ -> Error "cors must be an array of strings"
            in
            go [] items
        | Some _ -> Error "cors must be an array of strings"
      in
      let* env =
        match Json.find "env" json with
        | None -> Ok None
        | Some (Json.Object fields) ->
            let rec go acc = function
              | [] -> Ok (Some (List.rev acc))
              | (key, Json.String value) :: rest -> go ((key, value) :: acc) rest
              | _ -> Error "env must be a record of strings"
            in
            go [] fields
        | Some _ -> Error "env must be a record of strings"
      in
      let* remote_route, legacy_remote =
        match Json.find "remote" json with
        | None -> Ok (None, None)
        | Some (Json.Bool enabled) -> Ok (None, Some enabled)
        | Some (Json.Object _ as remote) -> (
            match Json.find "route" remote with
            | Some (Json.String route) -> Ok (Some route, None)
            | _ -> Error "remote.route must be a string")
        | Some _ -> Error "remote must be an object with a route"
      in
      Ok
        ( {
            disabled;
            remote_route;
            remote_accepted;
            hostname;
            port;
            password;
            cors;
            env;
          },
          legacy_remote )
  | _ -> Error "service config must be a JSON object"

let write_config_file path config =
  write_file_atomic path (Json.to_string_pretty (config_to_json config) ^ "\n")

let read_config_file path =
  match read_file path with
  | None -> Ok empty_config
  | Some text -> (
      match Json.parse text with
      | Error parse_error ->
          Error
            (Printf.sprintf "Invalid service config at %s: %s" path
               (Json.error_to_string parse_error))
      | Ok json -> (
          match config_of_json json with
          | Error issue ->
              Error
                (Printf.sprintf "Invalid service config at %s: %s" path issue)
          | Ok (config, None) -> Ok config
          | Ok (config, Some enabled) ->
              (* Repair the legacy boolean form in place, as the original. *)
              let repaired =
                if enabled then
                  { config with remote_route = Some (random_route ()) }
                else config
              in
              write_config_file path repaired;
              Ok repaired))

let read_config paths ?channel () =
  read_config_file (config_file paths ?channel ())

let write_config paths ?channel config =
  write_config_file (config_file paths ?channel ()) config

(* Saved env for the service process; XDG_STATE_HOME is dropped so the
   registration stays where clients look for it. *)
let process_env config =
  match config.env with
  | None -> []
  | Some env -> List.filter (fun (key, _) -> key <> "XDG_STATE_HOME") env

let config_password paths ?channel ?value () =
  match read_config paths ?channel () with
  | Error _ as error -> error
  | Ok existing -> (
      match (value, existing.password) with
      | None, Some password -> Ok password
      | _ ->
          let next = Option.value value ~default:(random_password ()) in
          write_config paths ?channel { existing with password = Some next };
          Ok next)

(* --- registration file (Service.Info) --- *)

type info = {
  id : string option;
  version : string option;
  url : string;
  pid : int;
  password : string option;
}

type endpoint = { url : string; password : string option }

let endpoint_of_info (info : info) : endpoint =
  { url = info.url; password = info.password }

let info_to_json info =
  let fields = ref [] in
  let add name value = fields := (name, value) :: !fields in
  (match info.id with Some id -> add "id" (Json.String id) | None -> ());
  (match info.version with
   | Some version -> add "version" (Json.String version)
   | None -> ());
  add "url" (Json.String info.url);
  add "pid" (Json.Number (string_of_int info.pid));
  (match info.password with
   | Some password -> add "password" (Json.String password)
   | None -> ());
  Json.Object (List.rev !fields)

let info_of_json json =
  match (Json.find "url" json, Json.find "pid" json) with
  | Some (Json.String url), Some pid_value -> (
      match Json.as_int pid_value with
      | Some pid when pid > 0 ->
          let string_field name =
            match Json.find name json with
            | Some (Json.String value) -> Some value
            | _ -> None
          in
          Some
            {
              id = string_field "id";
              version = string_field "version";
              url;
              pid;
              password = string_field "password";
            }
      | _ -> None)
  | _ -> None

(* A missing or corrupt file means no valid info. *)
let read_info file =
  match read_file file with
  | None -> None
  | Some text -> (
      match Json.parse text with Ok json -> info_of_json json | Error _ -> None)

let write_info file info =
  mkdir_p (Filename.dirname file);
  let temp =
    file ^ "." ^ Option.value info.id ~default:(string_of_int info.pid)
    ^ ".tmp"
  in
  let fd =
    Unix.openfile temp [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
  in
  Unix.fchmod fd 0o600;
  Http_server.write_all fd (Json.to_string (info_to_json info));
  Unix.close fd;
  Unix.rename temp file

let same_info left right =
  left.id = right.id && left.version = right.version && left.url = right.url
  && left.pid = right.pid

let owns_info registered info =
  same_info registered info && registered.password = info.password

let auth_headers endpoint =
  match endpoint.password with
  | None -> []
  | Some password ->
      [ ("authorization", "Basic " ^ base64_encode ("opencode:" ^ password)) ]

(* --- health probe (service-probe.ts) --- *)

type probe_state = Ready | Waiting | Failed

type probed = {
  info : info;
  endpoint : endpoint;
  version : string option;
  state : probe_state;
  compatible : bool;
}

(* Parse http://host[:port][/path]; https is not probed locally. *)
let parse_http_url url =
  if not (starts_with "http://" url) then None
  else
    let rest = String.sub url 7 (String.length url - 7) in
    let authority, path =
      match String.index_opt rest '/' with
      | Some i ->
          (String.sub rest 0 i, String.sub rest i (String.length rest - i))
      | None -> (rest, "")
    in
    let host, port =
      if starts_with "[" authority then
        match String.index_opt authority ']' with
        | Some i ->
            let host = String.sub authority 1 (i - 1) in
            let tail =
              String.sub authority (i + 1) (String.length authority - i - 1)
            in
            if starts_with ":" tail then
              ( host,
                int_of_string_opt
                  (String.sub tail 1 (String.length tail - 1)) )
            else (host, Some 80)
        | None -> (authority, None)
      else
        match String.rindex_opt authority ':' with
        | Some i ->
            ( String.sub authority 0 i,
              int_of_string_opt
                (String.sub authority (i + 1)
                   (String.length authority - i - 1)) )
        | None -> (authority, Some 80)
    in
    match port with
    | Some port when host <> "" && port > 0 && port <= 65_535 ->
        Some (host, port, path)
    | _ -> None

let http_get ~timeout_ms url headers path =
  if starts_with "https://" url then
    (* Remote --server health check over TLS goes through the
       generic sqrequest/curl engine, like fetch in the original. *)
    let full =
      let base =
        if String.length url > 0 && url.[String.length url - 1] = '/' then
          String.sub url 0 (String.length url - 1)
        else url
      in
      base ^ path
    in
    let seconds = max 1 ((timeout_ms + 999) / 1000) in
    let curl_argv _config =
      [ "curl"; "-sS"; "-i"; "--max-time"; string_of_int seconds ]
      @ List.concat_map
          (fun (name, value) -> [ "-H"; name ^ ": " ^ value ])
          headers
      @ [ full ]
    in
    match
      Http_engine.request ~method_:"GET" ~url:full ~headers ~body:None
        ~redirects:0 ~curl_argv
        ~deadline:(Unix.gettimeofday () +. float_of_int seconds)
        ()
    with
    | Error _ -> None
    | Ok collected -> (
        match Http_engine.split_head collected.raw with
        | Some (status, _headers, body) -> Some (status, body)
        | None -> None)
  else
  match parse_http_url url with
  | None -> None
  | Some (host, port, base_path) -> (
      try
        let address =
          (Unix.gethostbyname host).Unix.h_addr_list.(0)
        in
        let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
        Unix.set_close_on_exec fd;
        Unix.set_nonblock fd;
        (try Unix.connect fd (Unix.ADDR_INET (address, port))
         with Unix.Unix_error (Unix.EINPROGRESS, _, _) -> ());
        let timeout = float_of_int timeout_ms /. 1000.0 in
        let _, writable, _ = Unix.select [] [ fd ] [] timeout in
        if writable = [] then begin
          Unix.close fd;
          raise Exit
        end;
        (match Unix.getsockopt_error fd with
         | Some error -> raise (Unix.Unix_error (error, "connect", ""))
         | None -> ());
        Unix.clear_nonblock fd;
        let target = base_path ^ path in
        let request =
          Printf.sprintf "GET %s HTTP/1.1\r\nhost: %s\r\n%sconnection: close\r\n\r\n"
            target host
            (String.concat ""
               (List.map
                  (fun (name, value) -> name ^ ": " ^ value ^ "\r\n")
                  headers))
        in
        Http_server.write_all fd request;
        let buf = Buffer.create 4096 in
        let chunk = Bytes.create 4096 in
        let deadline = Unix.gettimeofday () +. timeout in
        let rec loop () =
          let remaining = deadline -. Unix.gettimeofday () in
          if remaining <= 0.0 then raise Exit;
          let readable, _, _ = Unix.select [ fd ] [] [] remaining in
          if readable = [] then raise Exit;
          let n = Unix.read fd chunk 0 (Bytes.length chunk) in
          if n > 0 then begin
            Buffer.add_subbytes buf chunk 0 n;
            loop ()
          end
        in
        loop ();
        Unix.close fd;
        let raw = Buffer.contents buf in
        match Http_server.parse_request raw with
        | _ -> (
            (* Response line is not a request line; parse it directly. *)
            let line_end =
              Option.value (String.index_opt raw '\n') ~default:0
            in
            let status_line = trim (String.sub raw 0 line_end) in
            match String.split_on_char ' ' status_line with
            | _version :: code :: _ -> (
                match int_of_string_opt code with
                | Some status ->
                    let body =
                      match
                        let rec find i =
                          if
                            i + 4 <= String.length raw
                            && String.sub raw i 4 = "\r\n\r\n"
                          then Some (i + 4)
                          else if i < String.length raw then find (i + 1)
                          else None
                        in
                        find 0
                      with
                      | Some start ->
                          String.sub raw start (String.length raw - start)
                      | None -> ""
                    in
                    Some (status, body)
                | None -> None)
            | _ -> None)
      with _ -> None)

(* probeResult: classify a registered owner's /api/info answer. *)
let probe ?(timeout_ms = 2_000) (info : info) =
  let endpoint = endpoint_of_info info in
  match http_get ~timeout_ms info.url (auth_headers endpoint) "/api/info" with
  | None -> None
  | Some (404, _) ->
      Some
        {
          info;
          endpoint;
          version = info.version;
          state = Ready;
          compatible = false;
        }
  | Some (status, body) -> (
      match Json.parse body with
      | Error _ -> None
      | Ok json -> (
          match (Json.find "version" json, Json.find "pid" json) with
          | Some (Json.String version), Some pid_value -> (
              match Json.as_int pid_value with
              | Some pid when pid >= 0 ->
                  if pid <> info.pid then None
                  else if
                    info.version <> None && info.version <> Some version
                  then None
                  else
                    Some
                      {
                        info;
                        endpoint;
                        version = Some version;
                        state =
                          (if status >= 200 && status < 300 then Ready
                           else if status = 500 then Failed
                           else Waiting);
                        compatible = true;
                      }
              | _ -> None)
          | _ -> None))

let matches_version version required =
  match required with
  | None -> true
  | Some required -> version = Some required

(* discover: read-only lookup, never spawns. *)
let discover ?file ?version () =
  let file =
    Option.value file
      ~default:(registration_file (Global_paths.current ()) ())
  in
  match read_info file with
  | None -> None
  | Some info -> (
      match probe info with
      | Some found
        when found.state = Ready && found.compatible
             && matches_version found.version version ->
          Some found.endpoint
      | _ -> None)

(* incumbent: an authenticated compatible service at an expected URL,
   including while it starts or fails. *)
let incumbent ?file ?version ~url () =
  let file =
    Option.value file
      ~default:(registration_file (Global_paths.current ()) ())
  in
  match read_info file with
  | None -> None
  | Some info -> (
      match probe { info with url } with
      | Some found
        when found.compatible && matches_version found.version version ->
          Some (found.endpoint, found.state)
      | _ -> None)

type decision =
  | Reuse
  | Wait
  | Replace of [ `Handoff | `Clear ]
  | Fail of string

let decide found ?version () =
  if not (matches_version found.version version) then
    Replace (if found.state = Ready then `Handoff else `Clear)
  else if not found.compatible then
    Fail
      "Background service uses an incompatible health protocol. Update this \
       client or explicitly restart the service."
  else
    match found.state with
    | Ready -> Reuse
    | Failed -> Fail "Background service failed to start"
    | Waiting -> Wait

(* --- stop (effect/service.ts terminate) --- *)

let shutdown_deadline_ms = 10_000
let shutdown_log_flush_ms = 1_500

type timing = {
  poll_interval_ms : int;
  request_timeout_ms : int;
  spawn_delay_ms : int;
  max_spawn_delay_ms : int;
  promise_timeout_ms : int;
  stop_poll_interval_ms : int;
  stop_poll_attempts : int;
}

let default_timing =
  {
    poll_interval_ms = 25;
    request_timeout_ms = 2_000;
    spawn_delay_ms = 5_000;
    max_spawn_delay_ms = 30_000;
    promise_timeout_ms = 120_000;
    stop_poll_interval_ms = 50;
    stop_poll_attempts =
      (shutdown_deadline_ms + shutdown_log_flush_ms + 49) / 50;
  }

let sleep_ms ms =
  if ms > 0 then ignore (Unix.select [] [] [] (float_of_int ms /. 1000.0))

let process_running pid =
  (* Reap our own child first: a zombie still answers kill(pid, 0). *)
  match Unix.waitpid [ Unix.WNOHANG ] pid with
  | 0, _ -> true
  | _, _ -> false
  | exception Unix.Unix_error (Unix.ECHILD, _, _) -> (
      try
        Unix.kill pid 0;
        true
      with Unix.Unix_error (Unix.ESRCH, _, _) -> false
           | Unix.Unix_error (Unix.EPERM, _, _) -> true
           | Unix.Unix_error _ -> false)

let signal pid signum = try Unix.kill pid signum with Unix.Unix_error _ -> ()

let wait_stopped timing pid =
  let rec go attempts =
    if not (process_running pid) then true
    else if attempts <= 0 then false
    else begin
      sleep_ms timing.stop_poll_interval_ms;
      go (attempts - 1)
    end
  in
  go timing.stop_poll_attempts

let terminate ?(timing = default_timing) ~file info =
  match read_info file with
  | Some current when same_info current info ->
      signal info.pid Sys.sigterm;
      if not (wait_stopped timing info.pid) then begin
        signal info.pid Sys.sigkill;
        ignore (wait_stopped timing info.pid)
      end;
      (match read_info file with
       | Some latest when same_info latest info ->
           (try Sys.remove file with Sys_error _ -> ())
       | _ -> ())
  | _ -> ()

let stop ?file ?(timing = default_timing) () =
  let file =
    Option.value file
      ~default:(registration_file (Global_paths.current ()) ())
  in
  match read_info file with
  | None -> ()
  | Some info -> terminate ~timing ~file info

(* --- ensure / start / status / restart --- *)

type contender = {
  pid : int;
  stderr_file : string;
  mutable exited : (int, int) result option;
}

let spawn_contender ~command ~env =
  match command with
  | [] -> Error "Missing service command"
  | executable :: args -> (
      try
        let stderr_file =
          Filename.temp_file "opencode-service-" ".stderr"
        in
        let stderr_fd =
          Unix.openfile stderr_file [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_TRUNC ] 0o600
        in
        let devnull =
          Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0
        in
        let environment =
          let inherited = Unix.environment () |> Array.to_list in
          let overridden = List.map fst env in
          let kept =
            List.filter
              (fun entry ->
                match String.index_opt entry '=' with
                | Some i ->
                    not
                      (List.mem (String.sub entry 0 i) overridden)
                | None -> true)
              inherited
          in
          Array.of_list
            (kept @ List.map (fun (k, v) -> k ^ "=" ^ v) env)
        in
        let pid =
          Unix.create_process_env executable
            (Array.of_list (executable :: args))
            environment devnull stderr_fd stderr_fd
        in
        Unix.close devnull;
        Unix.close stderr_fd;
        Ok { pid; stderr_file; exited = None }
      with Unix.Unix_error (error, _, _) ->
        Error ("Failed to start server: " ^ Unix.error_message error))

let contender_finished contender =
  match contender.exited with
  | Some _ -> true
  | None -> (
      match Unix.waitpid [ Unix.WNOHANG ] contender.pid with
      | 0, _ -> false
      | _, Unix.WEXITED code ->
          contender.exited <- Some (Ok code);
          true
      | _, Unix.WSIGNALED signum ->
          contender.exited <- Some (Error signum);
          true
      | _, Unix.WSTOPPED _ -> false
      | exception Unix.Unix_error (Unix.ECHILD, _, _) ->
          contender.exited <- Some (Ok 0);
          true)

let signal_name signum =
  if signum = Sys.sigkill then "SIGKILL"
  else if signum = Sys.sigterm then "SIGTERM"
  else if signum = Sys.sigill then "SIGILL"
  else if signum = Sys.sigsegv then "SIGSEGV"
  else if signum = Sys.sigabrt then "SIGABRT"
  else Printf.sprintf "signal %d" signum

let contender_failure contender =
  let stderr =
    match read_file contender.stderr_file with
    | Some text ->
        let text = trim text in
        let limit = 8 * 1024 in
        if String.length text > limit then
          String.sub text (String.length text - limit) limit
        else text
    | None -> ""
  in
  let with_stderr message =
    if stderr = "" then message else message ^ "\n" ^ stderr
  in
  match contender.exited with
  | Some (Ok code) when code <> 0 ->
      Some
        (with_stderr
           (Printf.sprintf "Server process exited with code %d" code))
  | Some (Error signum) ->
      Some
        (with_stderr
           (Printf.sprintf "Server process terminated by %s"
              (signal_name signum)))
  | _ -> None

(* ensure: reuse a healthy compatible service, replace a version
   mismatch, otherwise spawn contenders until one registers. *)
let ensure ?file ?version ?(command = [ "opencode"; "serve"; "--service" ])
    ?(env = []) ?on_start ?(timing = default_timing) () =
  let file =
    Option.value file
      ~default:(registration_file (Global_paths.current ()) ())
  in
  let deadline =
    Unix.gettimeofday () +. (float_of_int timing.promise_timeout_ms /. 1000.0)
  in
  let contenders = ref [] in
  let failure = ref None in
  let spawn_delay = ref timing.spawn_delay_ms in
  let last_spawn = ref 0.0 in
  let announced = ref false in
  let announce reason previous =
    if not !announced then begin
      announced := true;
      match on_start with Some f -> f reason previous | None -> ()
    end
  in
  let rec loop () =
    if Unix.gettimeofday () >= deadline then
      Error
        (Option.value !failure
           ~default:"Timed out waiting for the background service to start")
    else
      let info = read_info file in
      let found =
        match info with
        | None -> None
        | Some info -> probe ~timeout_ms:timing.request_timeout_ms info
      in
      match found with
      | Some found -> (
          spawn_delay := timing.spawn_delay_ms;
          match decide found ?version () with
          | Reuse -> Ok found.endpoint
          | Fail message -> Error message
          | Replace _ ->
              announce "version-mismatch" found.version;
              stop ~file ~timing ();
              contenders :=
                List.filter
                  (fun contender -> contender.pid <> found.info.pid)
                  !contenders;
              failure := None;
              last_spawn := 0.0;
              loop ()
          | Wait ->
              sleep_ms timing.poll_interval_ms;
              loop ())
      | None ->
          let finished, alive =
            List.partition contender_finished !contenders
          in
          (match !failure with
           | None ->
               failure :=
                 List.find_map contender_failure finished
           | Some _ -> ());
          if
            List.exists
              (fun contender -> contender.exited = Some (Ok 0))
              finished
          then
            spawn_delay :=
              min (!spawn_delay * 2) timing.max_spawn_delay_ms;
          contenders := alive;
          if alive = [] && !failure <> None then
            Error (Option.get !failure)
          else begin
            let now = Unix.gettimeofday () in
            if !last_spawn = 0.0 && info <> None then last_spawn := now;
            let should_recruit =
              !failure = None && List.length alive < 2
              && now -. !last_spawn
                 >= float_of_int !spawn_delay /. 1000.0
            in
            if should_recruit then begin
              announce "missing" None;
              match spawn_contender ~command ~env with
              | Ok contender ->
                  contenders := contender :: !contenders;
                  last_spawn := Unix.gettimeofday ()
              | Error message -> failure := Some message
            end;
            sleep_ms timing.poll_interval_ms;
            loop ()
          end
  in
  loop ()

let start ?file ?version ?command ?env ?on_start ?timing () =
  ensure ?file ?version ?command ?env ?on_start ?timing ()

(* service status prints the url or "stopped". *)
let status ?file () =
  match discover ?file () with
  | Some endpoint -> endpoint.url
  | None -> "stopped"

let restart ?file ?version ?command ?env ?on_start ?timing () =
  stop ?file ~timing:(Option.value timing ~default:default_timing) ();
  ensure ?file ?version ?command ?env ?on_start ?timing ()

(* --- service get / set / unset --- *)

let config_key key =
  if List.mem key config_keys then Ok key
  else Error ("Unknown service config key: " ^ key)

let service_get paths ?channel ?key ?name () =
  let ( let* ) = Result.bind in
  match key with
  | None ->
      let* config = read_config paths ?channel () in
      let safe = { config with password = None } in
      let json =
        match config_to_json safe with
        | Json.Object fields ->
            Json.Object
              (List.map
                 (fun (name, value) ->
                   if name = "remote" then (name, Json.Object [])
                   else (name, value))
                 fields)
        | other -> other
      in
      Ok (Json.to_string_pretty json)
  | Some key ->
      let* key = config_key key in
      if key <> "env" && name <> None then
        Error ("Usage: opencode service get " ^ key)
      else
        let* config = read_config paths ?channel () in
        (match key with
         | "disabled" ->
             Ok (string_of_bool (Option.value config.disabled ~default:false))
         | "remote" -> Ok (string_of_bool (config.remote_route <> None))
         | "hostname" -> Ok (Option.value config.hostname ~default:"")
         | "port" ->
             Ok
               (match config.port with
                | Some port -> string_of_int port
                | None -> "")
         | "password" -> config_password paths ?channel ()
         | "cors" ->
             Ok
               (Json.to_string_pretty
                  (Json.Array
                     (List.map
                        (fun value -> Json.String value)
                        (Option.value config.cors ~default:[]))))
         | "env" ->
             let env = Option.value config.env ~default:[] in
             (match name with
              | None ->
                  Ok
                    (Json.to_string_pretty
                       (Json.Object
                          (List.map
                             (fun (k, v) -> (k, Json.String v))
                             env)))
              | Some name -> Ok (Option.value (List.assoc_opt name env) ~default:""))
         | _ -> Error ("Unknown service config key: " ^ key))

(* service-config.ts: URL.parse(origin) with http/https protocol and
   url.origin === origin (no path, query, fragment, userinfo, or
   default port). *)
let valid_cors_origin origin =
  let scheme, rest =
    if starts_with "http://" origin then
      ("http", String.sub origin 7 (String.length origin - 7))
    else if starts_with "https://" origin then
      ("https", String.sub origin 8 (String.length origin - 8))
    else ("", "")
  in
  if scheme = "" || rest = "" then false
  else if
    String.exists
      (fun c -> c = '/' || c = '?' || c = '#' || c = '@' || c = ' ')
      rest
  then false
  else
    let host, port =
      if starts_with "[" rest then
        match String.index_opt rest ']' with
        | Some i ->
            let tail =
              String.sub rest (i + 1) (String.length rest - i - 1)
            in
            if tail = "" then (String.sub rest 0 (i + 1), None)
            else if starts_with ":" tail then
              ( String.sub rest 0 (i + 1),
                int_of_string_opt
                  (String.sub tail 1 (String.length tail - 1)) )
            else ("", None)
        | None -> ("", None)
      else
        match String.rindex_opt rest ':' with
        | Some i ->
            ( String.sub rest 0 i,
              int_of_string_opt
                (String.sub rest (i + 1) (String.length rest - i - 1)) )
        | None -> (rest, None)
    in
    let host_ok =
      host <> ""
      && (starts_with "[" host
          || String.for_all
               (fun c ->
                 (c >= 'a' && c <= 'z')
                 || (c >= '0' && c <= '9')
                 || c = '-' || c = '.')
               host)
    in
    let port_ok =
      match port with
      | None -> rest = host
      | Some port ->
          port >= 1 && port <= 65535
          && port <> (if scheme = "https" then 443 else 80)
          && rest = host ^ ":" ^ string_of_int port
    in
    host_ok && port_ok

let service_set paths ?channel ?(stop_service = fun () -> ()) ~key ~value
    ?nested_value () =
  let ( let* ) = Result.bind in
  let* key = config_key key in
  if key <> "env" && nested_value <> None then
    Error ("Usage: opencode service set " ^ key ^ " <value>")
  else
    let* config = read_config paths ?channel () in
    let write updated =
      write_config paths ?channel updated;
      Ok ()
    in
    match key with
    | "disabled" ->
        if value <> "true" && value <> "false" then
          Error "Disabled must be true or false"
        else begin
          if value = "true" then stop_service ();
          write { config with disabled = Some (value = "true") }
        end
    | "remote" ->
        if value <> "true" && value <> "false" then
          Error "Remote must be true or false"
        else begin
          stop_service ();
          if value = "true" then
            write
              {
                config with
                remote_route =
                  Some
                    (Option.value config.remote_route
                       ~default:(random_route ()));
              }
          else
            write
              {
                config with
                remote_route = None;
                remote_accepted =
                  config.remote_accepted || config.remote_route <> None;
              }
        end
    | "hostname" ->
        stop_service ();
        write { config with hostname = Some value }
    | "port" -> (
        match int_of_string_opt value with
        | Some port when port >= 1 && port <= 65_535 ->
            stop_service ();
            write { config with port = Some port }
        | _ -> Error "Port must be between 1 and 65535")
    | "password" ->
        stop_service ();
        write { config with password = Some value }
    | "env" -> (
        match nested_value with
        | None -> Error "Usage: opencode service set env <key> <value>"
        | Some nested ->
            stop_service ();
            let env =
              (value, nested)
              :: List.remove_assoc value (Option.value config.env ~default:[])
            in
            write { config with env = Some env })
    | "cors" ->
        let cors =
          String.split_on_char ',' value |> List.map trim
        in
        if List.exists (fun origin -> not (valid_cors_origin origin)) cors
        then
          Error
            "CORS must be a comma-separated list of HTTP(S) origins without \
             paths or trailing slashes"
        else begin
          stop_service ();
          write { config with cors = Some cors }
        end
    | _ -> Error ("Unknown service config key: " ^ key)

let service_unset paths ?channel ?(stop_service = fun () -> ()) ~key ?name () =
  let ( let* ) = Result.bind in
  let* key = config_key key in
  if key <> "env" && name <> None then
    Error ("Usage: opencode service unset " ^ key)
  else
    let* config = read_config paths ?channel () in
    let write updated =
      write_config paths ?channel updated;
      Ok ()
    in
    match key with
    | "disabled" -> write { config with disabled = None }
    | "remote" ->
        stop_service ();
        write
          {
            config with
            remote_route = None;
            remote_accepted =
              config.remote_accepted || config.remote_route <> None;
          }
    | "hostname" ->
        stop_service ();
        write { config with hostname = None }
    | "port" ->
        stop_service ();
        write { config with port = None }
    | "password" ->
        stop_service ();
        write { config with password = None }
    | "env" -> (
        match name with
        | None -> Error "Usage: opencode service unset env <key>"
        | Some name ->
            stop_service ();
            let env =
              List.remove_assoc name (Option.value config.env ~default:[])
            in
            write
              { config with env = (if env = [] then None else Some env) })
    | "cors" ->
        stop_service ();
        write { config with cors = None }
    | _ -> Error ("Unknown service config key: " ^ key)

(* --- CORS (server/src/cors.ts) --- *)

let is_opencode_origin origin =
  let suffix = ".opencode.ai" in
  starts_with "https://" origin
  && (origin = "https://opencode.ai" || ends_with suffix origin)
  &&
  let host = String.sub origin 8 (String.length origin - 8) in
  host <> ""
  && String.for_all
       (fun c ->
         match c with
         | 'a' .. 'z' | '0' .. '9' | '-' | '.' -> true
         | _ -> false)
       host

let is_allowed_cors_origin ?(cors = []) origin =
  match origin with
  | None -> true
  | Some origin ->
      starts_with "http://localhost:" origin
      || starts_with "http://127.0.0.1:" origin
      || starts_with "oc://renderer" origin
      || origin = "tauri://localhost"
      || origin = "http://tauri.localhost"
      || origin = "https://tauri.localhost"
      || is_opencode_origin origin
      || List.mem origin cors

let is_allowed_request_origin ?cors origin host =
  match origin with
  | None -> true
  | Some origin ->
      let same_host =
        match host with
        | Some host ->
            let authority =
              match String.index_opt origin ':' with
              | Some i when starts_with "://" (String.sub origin i (min 3 (String.length origin - i))) ->
                  let rest =
                    String.sub origin (i + 3) (String.length origin - i - 3)
                  in
                  (match String.index_opt rest '/' with
                   | Some j -> String.sub rest 0 j
                   | None -> rest)
              | _ -> ""
            in
            authority = host
        | None -> false
      in
      same_host || is_allowed_cors_origin ?cors (Some origin)

(* --- server-info.ts connectionURLs --- *)

type interface_entry = { address : string; family : string; internal : bool }

let connection_urls value ?requested_hostname ~interfaces () =
  (* split scheme://authority/rest *)
  let scheme_end =
    match String.index_opt value ':' with
    | Some i when starts_with "://" (String.sub value i (min 3 (String.length value - i))) -> i + 3
    | _ -> 0
  in
  let rest = String.sub value scheme_end (String.length value - scheme_end) in
  let authority, suffix =
    match String.index_opt rest '/' with
    | Some i -> (String.sub rest 0 i, String.sub rest i (String.length rest - i))
    | None -> (rest, "")
  in
  let hostname, port =
    if starts_with "[" authority then
      match String.index_opt authority ']' with
      | Some i ->
          ( String.sub authority 0 (i + 1),
            String.sub authority (i + 1) (String.length authority - i - 1) )
      | None -> (authority, "")
    else
      match String.index_opt authority ':' with
      | Some i ->
          ( String.sub authority 0 i,
            String.sub authority i (String.length authority - i) )
      | None -> (authority, "")
  in
  let requested = Option.value requested_hostname ~default:hostname in
  let family =
    if requested = "0.0.0.0" then Some "IPv4"
    else if requested = "::" || requested = "[::]" then Some "IPv6"
    else None
  in
  match family with
  | None -> [ value ]
  | Some family ->
      let entries =
        try List.concat_map snd (interfaces ()) with _ -> []
      in
      let build host =
        let url =
          String.sub value 0 scheme_end ^ host ^ port ^ suffix
        in
        if ends_with "/" url then String.sub url 0 (String.length url - 1)
        else url
      in
      let loopback = build (if family = "IPv6" then "[::1]" else "127.0.0.1") in
      let extras =
        entries
        |> List.filter (fun e -> (not e.internal) && e.family = family)
        |> List.map (fun e ->
               build (if family = "IPv6" then "[" ^ e.address ^ "]" else e.address))
      in
      loopback
      :: (extras
         |> List.filter (fun u -> u <> loopback)
         |> List.fold_left
              (fun acc u -> if List.mem u acc then acc else acc @ [ u ])
              [])

(* --- request-site.ts --- *)

let request_pathname url =
  let without_origin =
    if starts_with "/" url then url
    else
      (* strip scheme://authority *)
      let rec find i =
        if i + 1 < String.length url && url.[i] = '/' && url.[i + 1] = '/' then
          match String.index_from_opt url (i + 2) '/' with
          | Some j -> String.sub url j (String.length url - j)
          | None -> ""
        else if i < String.length url then find (i + 1)
        else url
      in
      find 0
  in
  let raw =
    let cut =
      List.fold_left
        (fun acc c ->
          match String.index_opt without_origin c with
          | Some i -> min acc i
          | None -> acc)
        (String.length without_origin) [ '?'; ';'; '#' ]
    in
    String.sub without_origin 0 cut
  in
  let decoded =
    (* decodeURI: percent-decode, leaving malformed sequences raw *)
    let buf = Buffer.create (String.length raw) in
    let hex c =
      match c with
      | '0' .. '9' -> Char.code c - Char.code '0'
      | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
      | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
      | _ -> -1
    in
    let rec go i =
      if i < String.length raw then
        if
          raw.[i] = '%' && i + 2 < String.length raw
          && hex raw.[i + 1] >= 0 && hex raw.[i + 2] >= 0
        then begin
          Buffer.add_char buf
            (Char.chr ((hex raw.[i + 1] * 16) + hex raw.[i + 2]));
          go (i + 3)
        end
        else begin
          Buffer.add_char buf raw.[i];
          go (i + 1)
        end
    in
    go 0;
    Buffer.contents buf
  in
  (* collapse duplicate slashes *)
  let buf = Buffer.create (String.length decoded) in
  let prev_slash = ref false in
  String.iter
    (fun c ->
      if c = '/' then begin
        if not !prev_slash then Buffer.add_char buf c;
        prev_slash := true
      end
      else begin
        Buffer.add_char buf c;
        prev_slash := false
      end)
    decoded;
  Buffer.contents buf

let request_site_rejected ?cors ~url ~headers () =
  let header name = List.assoc_opt name headers in
  match header "sec-fetch-site" with
  | Some ("cross-site" | "same-site") ->
      let pathname = String.lowercase_ascii (request_pathname url) in
      if pathname <> "/api" && not (starts_with "/api/" pathname) then false
      else if
        (* ARTIFACT_VIEW ^/api/experimental/artifacts/[^/]+/view(/|$) *)
        let prefix = "/api/experimental/artifacts/" in
        starts_with prefix pathname
        &&
        let rest =
          String.sub pathname (String.length prefix)
            (String.length pathname - String.length prefix)
        in
        match String.index_opt rest '/' with
        | Some i when i > 0 ->
            let tail =
              String.sub rest i (String.length rest - i)
            in
            tail = "/view" || starts_with "/view/" tail
        | _ -> false
      then false
      else if header "sec-fetch-mode" = Some "navigate" then true
      else
        (match header "origin" with
         | None -> false
         | Some origin ->
             not
               (is_allowed_request_origin ?cors (Some origin)
                  (header "host")))
  | _ -> false

(* HttpMiddleware.cors with maxAge 86400 around the app. *)
let cors_handler ?(cors = []) (handler : Http_server.handler) request route
    params =
  let origin = Http_server.header request "origin" in
  let allowed = is_allowed_cors_origin ~cors origin in
  let decorate response =
    match origin with
    | Some origin when allowed ->
        {
          response with
          Http_server.headers =
            ("access-control-allow-origin", origin)
            :: ("vary", "Origin") :: response.Http_server.headers;
        }
    | _ -> response
  in
  if request.Http_server.method_ = "OPTIONS" && origin <> None then
    Some
      (decorate
         {
           Http_server.status = 204;
           headers =
             (if allowed then
                [
                  ("access-control-allow-methods", "GET, POST, PUT, PATCH, DELETE, OPTIONS");
                  ("access-control-max-age", "86400");
                ]
                @ (match Http_server.header request "access-control-request-headers" with
                   | Some headers ->
                       [ ("access-control-allow-headers", headers) ]
                   | None -> [])
              else []);
           body = "";
         })
  else Option.map decorate (handler request route params)

(* --- serve options (commands.ts serve spec + server-process.ts) --- *)

type serve_mode = Default | Service_mode | Stdio_mode

type serve_options = {
  hostname : string option;
  port : int option;
  cors : string list;
  service : bool;
  stdio : bool;
}

let default_serve_options =
  { hostname = None; port = None; cors = []; service = false; stdio = false }

let validate_serve_options options =
  if options.service && options.stdio then
    Error "--service and --stdio cannot be combined"
  else
    match options.port with
    | Some port when port < 0 || port > 65_535 ->
        Error
          (Printf.sprintf
             "Invalid value for flag --port: \"%d\". Expected: Schema \
              validation failed: Expected a value between 0 and 65535"
             port)
    | _ ->
        if List.exists (fun origin -> origin = "") options.cors then
          Error "cors origin must not be empty"
        else Ok ()

(* options.ts ServerOptions decode (pure fields; fetch is a host
   function and cannot arrive as JSON). *)
type server_options = {
  port : int option;
  cors : string list option;
  app_name : string option;
  app_version : string option;
  app_channel : string option;
  events_persist : bool option;
}

let decode_server_options json =
  let port =
    match Json.find "port" json with
    | None -> Ok None
    | Some value -> (
        match Json.as_int value with
        | Some port when port >= 0 && port <= 65_535 -> Ok (Some port)
        | _ -> Error "port must be between 0 and 65535")
  in
  let cors =
    match Json.find "cors" json with
    | None -> Ok None
    | Some (Json.Array items) ->
        if
          List.for_all
            (function Json.String _ -> true | _ -> false)
            items
        then
          Ok
            (Some
               (List.filter_map
                  (function Json.String s -> Some s | _ -> None)
                  items))
        else Error "cors must be an array of strings"
    | Some _ -> Error "cors must be an array of strings"
  in
  let app_field name =
    match Json.find "app" json with
    | Some app -> (
        match Json.find name app with
        | Some (Json.String value) -> Some value
        | _ -> None)
    | None -> None
  in
  match (port, cors) with
  | Ok port, Ok cors ->
      Ok
        {
          port;
          cors;
          app_name = app_field "name";
          app_version = app_field "version";
          app_channel = app_field "channel";
          events_persist =
            (match Json.find "events" json with
             | Some events -> (
                 match Json.find "persist" events with
                 | Some (Json.Bool value) -> Some value
                 | _ -> None)
             | None -> None);
        }
  | Error e, _ | _, Error e -> Error e

let serve_mode options =
  if options.service then Service_mode
  else if options.stdio then Stdio_mode
  else Default

type resolved_serve = {
  mode : serve_mode;
  hostname : string;
  port : int option;
  cors : string list;
  password : string;
  environment_password : bool;
}

let env_password env =
  match env "OPENCODE_PASSWORD" with
  | Some value when value <> "" -> Some value
  | _ -> (
      match env "OPENCODE_SERVER_PASSWORD" with
      | Some value when value <> "" -> Some value
      | _ -> None)

let resolve_serve ?(env = Sys.getenv_opt) ?channel paths options =
  match validate_serve_options options with
  | Error _ as error -> error
  | Ok () -> (
      let mode = serve_mode options in
      let config_result =
        if mode = Service_mode then read_config paths ?channel ()
        else Ok empty_config
      in
      match config_result with
      | Error _ as error -> error
      | Ok config ->
          let hostname =
            Option.value options.hostname
              ~default:(Option.value config.hostname ~default:"127.0.0.1")
          in
          let port =
            match options.port with
            | Some _ as port -> port
            | None -> (
                match config.port with
                | Some _ as port -> port
                | None ->
                    if mode = Service_mode then
                      Some (default_port ?channel ())
                    else None)
          in
          let cors =
            if options.cors <> [] then options.cors
            else Option.value config.cors ~default:[]
          in
          let environment = env_password env in
          let password =
            match mode with
            | Service_mode ->
                Option.value config.password ~default:(random_password ())
            | Default | Stdio_mode ->
                Option.value environment ~default:(random_password ())
          in
          if password = "" then Error "Missing server password"
          else
            Ok
              {
                mode;
                hostname;
                port;
                cors;
                password;
                environment_password = environment <> None;
              })

let service_url hostname port =
  Printf.sprintf "http://%s:%d"
    (if String.contains hostname ':' then "[" ^ hostname ^ "]" else hostname)
    port

(* listen(): an explicit port binds once; no port tries 4096 upward. *)
let listen_serve resolved =
  match resolved.port with
  | Some port -> Http_server.listen ~host:resolved.hostname ~port ()
  | None ->
      let rec go port =
        try Http_server.listen ~host:resolved.hostname ~port ()
        with Unix.Unix_error (Unix.EADDRINUSE, _, _) when port < 65_535 ->
          go (port + 1)
      in
      go 4096

(* Run the server process. [handler] is the app; [version] is registered
   in service mode. Returns when a service-mode registration is replaced
   or [should_stop] fires; default mode runs until killed. *)
let run_serve ?env ?channel ?(version = "unknown") ?(should_stop = fun () -> false)
    paths options (handler : Http_server.handler) =
  match resolve_serve ?env ?channel paths options with
  | Error _ as error -> error
  | Ok resolved -> (
      let file = registration_file paths ?channel () in
      let incumbent_found =
        if resolved.mode = Service_mode then
          match resolved.port with
          | Some port ->
              incumbent ~file ~url:(service_url resolved.hostname port) ()
              <> None
          | None -> false
        else false
      in
      if incumbent_found then Ok ()
      else
        try
          let fd = listen_serve resolved in
          let bound_port = Http_server.port_of_socket fd in
          let url = service_url resolved.hostname bound_port in
          let info =
            {
              id = Some (random_uuid ());
              version = Some version;
              url;
              pid = Unix.getpid ();
              password = Some resolved.password;
            }
          in
          if resolved.mode = Service_mode then begin
            (match read_config paths ?channel () with
             | Ok config when config.password = None ->
                 ignore
                   (config_password paths ?channel
                      ~value:resolved.password ())
             | _ -> ());
            write_info file info
          end;
          (match resolved.mode with
           | Stdio_mode ->
               print_endline
                 (Json.to_string
                    (Json.Object [ ("url", Json.String url) ]));
               flush stdout
           | Default | Service_mode ->
               print_endline ("server listening on " ^ url);
               if resolved.mode = Default && not resolved.environment_password
               then print_endline ("server password " ^ resolved.password);
               flush stdout);
          let handler = cors_handler ~cors:resolved.cors handler in
          let last_check = ref (Unix.gettimeofday ()) in
          let rec loop () =
            if should_stop () then ()
            else if
              resolved.mode = Service_mode
              && Unix.gettimeofday () -. !last_check >= 5.0
            then begin
              last_check := Unix.gettimeofday ();
              match read_info file with
              | Some registered when owns_info registered info -> loop ()
              | _ -> ()
            end
            else begin
              let readable, _, _ = Unix.select [ fd ] [] [] 0.25 in
              if readable <> [] then
                ignore
                  (Http_server.accept_one_async
                     ~password:resolved.password ~handler fd);
              loop ()
            end
          in
          loop ();
          Unix.close fd;
          if resolved.mode = Service_mode then
            (match read_info file with
             | Some registered when owns_info registered info ->
                 (try Sys.remove file with Sys_error _ -> ())
             | _ -> ());
          Ok ()
        with Unix.Unix_error (error, _, _) ->
          Error (Unix.error_message error))

(* --- server URL flags (service-urls.ts) --- *)

let is_loopback hostname =
  let normalized =
    if ends_with "." hostname then
      String.sub hostname 0 (String.length hostname - 1)
    else hostname
  in
  normalized = "localhost"
  || ends_with ".localhost" normalized
  || normalized = "::1" || normalized = "[::1]"
  || starts_with "127." normalized

let split_url value =
  match String.index_opt value ':' with
  | Some i when starts_with "://" (String.sub value i (min 3 (String.length value - i))) ->
      let scheme = String.sub value 0 i in
      let rest = String.sub value (i + 3) (String.length value - i - 3) in
      let authority, tail =
        let rec find j =
          if j >= String.length rest then (rest, "")
          else if rest.[j] = '/' || rest.[j] = '?' || rest.[j] = '#' then
            (String.sub rest 0 j, String.sub rest j (String.length rest - j))
          else find (j + 1)
        in
        find 0
      in
      Some (scheme, authority, tail)
  | _ -> None

let parse_server_url value =
  match split_url value with
  | Some (scheme, authority, tail)
    when (scheme = "http" || scheme = "https")
         && authority <> ""
         && not (String.contains authority '@')
         && not (String.contains tail '?')
         && not (String.contains tail '#') ->
      let rec strip s =
        if ends_with "/" s then strip (String.sub s 0 (String.length s - 1))
        else s
      in
      Ok (strip value)
  | _ -> Error "Invalid server URL"

let infer_server_url value =
  if
    let rec contains i =
      i + 3 <= String.length value
      && (String.sub value i 3 = "://" || contains (i + 1))
    in
    contains 0
  then
    match split_url value with
    | Some (scheme, authority, _) when (scheme = "http" || scheme = "https") && authority <> "" ->
        Ok value
    | _ -> Error "Invalid server URL"
  else
    let host =
      match String.index_opt value '/' with
      | Some i -> String.sub value 0 i
      | None -> value
    in
    let hostname =
      if starts_with "[" host then
        match String.index_opt host ']' with
        | Some i -> String.sub host 0 (i + 1)
        | None -> host
      else
        match String.rindex_opt host ':' with
        | Some i -> String.sub host 0 i
        | None -> host
    in
    if host = "" then Error "Invalid server URL"
    else
      Ok
        ((if is_loopback hostname then "http" else "https")
         ^ "://" ^ value)

(* --- standalone private server (standalone.ts) --- *)

type standalone = {
  endpoint : endpoint;
  pid : int;
  stdin : Unix.file_descr;
}

let start_standalone ?(command = [ "opencode"; "serve" ]) () =
  match command with
  | [] -> Error "Failed to resolve standalone server command"
  | executable :: args -> (
      let password = random_password () in
      try
        let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
        let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
        let stderr_fd =
          if Sys.getenv_opt "OPENCODE_PRINT_LOGS" = Some "1" then Unix.stderr
          else Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_WRONLY ] 0
        in
        let environment =
          let inherited = Unix.environment () |> Array.to_list in
          let kept =
            List.filter
              (fun entry -> not (starts_with "OPENCODE_PASSWORD=" entry))
              inherited
          in
          Array.of_list (kept @ [ "OPENCODE_PASSWORD=" ^ password ])
        in
        let pid =
          Unix.create_process_env executable
            (Array.of_list
               (executable :: args @ [ "--stdio"; "--port"; "0" ]))
            environment stdin_read stdout_write stderr_fd
        in
        Unix.close stdin_read;
        Unix.close stdout_write;
        if stderr_fd <> Unix.stderr then Unix.close stderr_fd;
        (* First stdout line is the readiness JSON {"url": ...}. *)
        let buf = Buffer.create 256 in
        let chunk = Bytes.create 1 in
        let rec read_line () =
          let readable, _, _ = Unix.select [ stdout_read ] [] [] 30.0 in
          if readable = [] then raise Exit;
          let n = Unix.read stdout_read chunk 0 1 in
          if n = 0 then raise Exit;
          if Bytes.get chunk 0 = '\n' then Buffer.contents buf
          else begin
            Buffer.add_bytes buf chunk;
            read_line ()
          end
        in
        let line = read_line () in
        Unix.close stdout_read;
        match Json.parse line with
        | Ok json -> (
            match Json.find "url" json with
            | Some (Json.String url) ->
                Ok
                  {
                    endpoint = { url; password = Some password };
                    pid;
                    stdin = stdin_write;
                  }
            | _ ->
                signal pid Sys.sigterm;
                Error "Standalone server exited before reporting readiness")
        | Error _ ->
            signal pid Sys.sigterm;
            Error "Standalone server exited before reporting readiness"
      with
      | Exit -> Error "Standalone server exited before reporting readiness"
      | Unix.Unix_error (error, _, _) ->
          Error ("Failed to start server: " ^ Unix.error_message error))

let stop_standalone standalone =
  (try Unix.close standalone.stdin with Unix.Unix_error _ -> ());
  signal standalone.pid Sys.sigterm;
  let deadline = Unix.gettimeofday () +. 3.0 in
  let rec wait () =
    match Unix.waitpid [ Unix.WNOHANG ] standalone.pid with
    | 0, _ ->
        if Unix.gettimeofday () >= deadline then begin
          signal standalone.pid Sys.sigkill;
          ignore (Unix.waitpid [] standalone.pid)
        end
        else begin
          sleep_ms 25;
          wait ()
        end
    | _ -> ()
    | exception Unix.Unix_error (Unix.ECHILD, _, _) -> ()
  in
  wait ()

(* --- connection resolution (server-connection.ts) --- *)

type connection =
  | Explicit of endpoint
  | Standalone_conn of standalone
  | Managed of endpoint

let connection_endpoint = function
  | Explicit endpoint -> endpoint
  | Standalone_conn standalone -> standalone.endpoint
  | Managed endpoint -> endpoint

let resolve_connection ?(env = Sys.getenv_opt) ?server ?(standalone = false)
    ?(autostart = true) ?(mismatch = `Ignore) ?version ?file ?command
    ?standalone_command paths () =
  if server <> None && standalone then
    Error "--server and --standalone cannot be combined"
  else
    match server with
    | Some url -> (
        let password = env_password env in
        let endpoint = { url; password } in
        match
          http_get ~timeout_ms:5_000 url (auth_headers endpoint) "/api/info"
        with
        | Some (status, body) when status >= 200 && status < 300 -> (
            match Json.parse body with
            | Ok json -> (
                match Json.find "version" json with
                | Some (Json.String _) -> Ok (Explicit endpoint)
                | _ ->
                    Error
                      (Printf.sprintf
                         "Server at %s did not provide a compatible V2 \
                          health response"
                         url))
            | Error _ ->
                Error
                  (Printf.sprintf
                     "Server at %s did not provide a compatible V2 health \
                      response"
                     url))
        | Some (status, body) ->
            (* server-connection health: the client error reason
               rides the headline; cause encoded after \x00 for
               the CLI Cause.pretty shape. 401 with a named JSON
               error surfaces data.message; non-JSON bodies are
               UnsupportedContentType; other statuses are
               UnexpectedStatus. *)
            let headline reason =
              Printf.sprintf
                "Server at %s did not provide a compatible V2 health \
                 response: %s"
                url reason
            in
            if status = 401 then
              match Json.parse body with
              | Ok json -> (
                  match
                    ( Json.find "name" json,
                      Option.bind (Json.find "data" json)
                        (Json.find "message") )
                  with
                  | Some (Json.String name), Some (Json.String message) ->
                      Error
                        (headline message ^ "\x00" ^ name ^ ": " ^ message)
                  | _ -> Error (headline "" ^ "\x00Error: "))
              | Error _ ->
                  Error
                    (headline "UnsupportedContentType"
                    ^ "\x00ClientError: UnsupportedContentType")
            else
              Error
                (headline
                   (Printf.sprintf "UnexpectedStatus: %d" status)
                ^ Printf.sprintf
                    "\x00ClientError: UnexpectedStatus: %d\x01%d" status
                    status)
        | None ->
            Error
              (Printf.sprintf
                 "Could not reach server at %s: ECONNREFUSED: Unable to \
                  connect. Is the computer able to access the url?"
                 url))
    | None -> (
        let disabled =
          match read_config paths () with
          | Ok config -> config.disabled = Some true
          | Error _ -> false
        in
        if standalone || disabled then
          match start_standalone ?command:standalone_command () with
          | Ok standalone -> Ok (Standalone_conn standalone)
          | Error _ as error -> error
        else if not autostart then
          match discover ?file () with
          | Some endpoint -> Ok (Managed endpoint)
          | None -> (
              match start_standalone ?command:standalone_command () with
              | Ok standalone -> Ok (Standalone_conn standalone)
              | Error _ as error -> error)
        else
          let ensure_version =
            match mismatch with `Ignore -> None | `Replace | `Error -> version
          in
          match mismatch with
          | `Error -> (
              match discover ?file ?version () with
              | Some endpoint -> Ok (Managed endpoint)
              | None -> (
                  match discover ?file () with
                  | Some _ ->
                      Error
                        "Background server version does not match this client"
                  | None -> (
                      match ensure ?file ?version ?command () with
                      | Ok endpoint -> Ok (Managed endpoint)
                      | Error _ as error -> error)))
          | `Ignore | `Replace -> (
              match ensure ?file ?version:ensure_version ?command () with
              | Ok endpoint -> Ok (Managed endpoint)
              | Error _ as error -> error))
