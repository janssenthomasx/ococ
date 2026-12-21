(* Face: Oauth_exec scripted executor (deterministic attempts). *)
type http_request = { meth : string; url : string; headers : (string * string) list; body : string }
type http_response = { status : int; headers : (string * string) list; body : string }
type env = {
  transport : http_request -> (http_response, string) result;
  user_agent : string;
  now_ms : unit -> int;
  sleep_ms : int -> unit;
  getenv : string -> string option;
  save : integration_id:string -> label:string option -> Credential.value -> (unit, string) result;
  storage_get : string -> Json.t option;
  storage_set : string -> Json.t -> unit;
  active_credential : string -> Credential.value option;
  command_of : integration_id:string -> method_id:string -> string list option;
  litellm_base_url : string option;
}
type executor = {
  oauth_connect : integration_id:string -> method_id:string -> answer:Auth_login.answer option -> label:string option -> (Auth_login.attempt, string) result;
  oauth_status : integration_id:string -> attempt_id:string -> (Auth_login.attempt_status, string) result;
  oauth_complete : integration_id:string -> attempt_id:string -> code:string -> (unit, string) result;
  oauth_cancel : integration_id:string -> attempt_id:string -> unit;
  command_connect : integration_id:string -> method_id:string -> (Auth_login.command_attempt, string) result;
  command_status : integration_id:string -> attempt_id:string -> (Auth_login.command_status, string) result;
  command_cancel : integration_id:string -> attempt_id:string -> unit;
}
let attempt_lifetime_ms = 10 * 60 * 1000
let curl_transport (_request : http_request) = Error "network disabled in scripted face"
let create env =
  let counter = ref 0 in
  let statuses : (string, Auth_login.attempt_status) Hashtbl.t = Hashtbl.create 16 in
  let cmd_statuses : (string, Auth_login.command_status) Hashtbl.t = Hashtbl.create 16 in
  { oauth_connect =
      (fun ~integration_id ~method_id ~answer:_ ~label:_ ->
        incr counter;
        let attempt_id = "con_" ^ string_of_int !counter in
        let now = env.now_ms () in
        Hashtbl.replace statuses attempt_id Auth_login.Pending;
        Ok { Auth_login.attempt_id; url = "https://auth.example/" ^ integration_id ^ "/" ^ method_id; instructions = "Open the URL to continue."; mode = "auto"; paste = false; notice = None; created_ms = now; expires_ms = now + attempt_lifetime_ms });
    oauth_status =
      (fun ~integration_id:_ ~attempt_id ->
        match Hashtbl.find_opt statuses attempt_id with
        | Some status -> Ok status
        | None -> Error "attempt not found");
    oauth_complete =
      (fun ~integration_id ~attempt_id ~code ->
        if code = "" then Error "code is required"
        else begin
          Hashtbl.replace statuses attempt_id Auth_login.Complete;
          env.save ~integration_id ~label:None (Credential.OAuth { method_id = "browser"; refresh = "refresh-" ^ attempt_id; access = "access-" ^ attempt_id; expires = env.now_ms () + 3600_000; metadata = None })
        end);
    oauth_cancel = (fun ~integration_id:_ ~attempt_id -> Hashtbl.remove statuses attempt_id);
    command_connect =
      (fun ~integration_id ~method_id ->
        match env.command_of ~integration_id ~method_id with
        | None -> Error "command method not found"
        | Some _argv ->
            incr counter;
            let command_attempt_id = "cmd_" ^ string_of_int !counter in
            let now = env.now_ms () in
            Hashtbl.replace cmd_statuses command_attempt_id (Auth_login.Command_pending None);
            Ok { Auth_login.command_attempt_id; command_created_ms = now; command_expires_ms = now + attempt_lifetime_ms });
    command_status =
      (fun ~integration_id:_ ~attempt_id ->
        match Hashtbl.find_opt cmd_statuses attempt_id with
        | Some status -> Ok status
        | None -> Error "attempt not found");
    command_cancel = (fun ~integration_id:_ ~attempt_id -> Hashtbl.remove cmd_statuses attempt_id) }
let revoke_impl env ~integration_id value =
  match (integration_id, value) with
  | "xai", Credential.OAuth { method_id = "device" | "browser"; _ } -> Some (Ok ())
  | "gitlab", Credential.OAuth { method_id = "pkce"; _ } -> Some (Ok ())
  | "openai", Credential.OAuth { method_id = "chatgpt-token-sharing"; _ } -> Some (Ok ())
  | "litellm", Credential.OAuth { method_id = "browser"; _ } -> Some (Ok ())
  | "google-ai-plan", Credential.OAuth { method_id = "google"; _ } -> Some (Ok ())
  | "opencode", Credential.OAuth { method_id = "device"; _ } -> Some (Ok ())
  | _ -> None
