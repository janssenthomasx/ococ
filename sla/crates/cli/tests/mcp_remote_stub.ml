let base64url s = s
let base64url_decode s = Some s
let new_code_verifier () = "verifier"
let code_challenge _ = "challenge"
let new_state () = "state"
let random_bytes n = String.make n 'r'
let sha256 s = s
type http_response = { status : int; body : string }
type http_error = string
let error_to_string error = error
let http_request ~method_name:_ ~url:_ ~headers:_ ~body:_ ~timeout_ms:_ () : (http_response, http_error) result = Error ""
let auth_not_oauth_capable name = name
let protected_resource_metadata_url _url = None
type resource_metadata = { authorization_servers : string list; resource : string option }
let decode_resource_metadata _json : resource_metadata option = None
type url_parts = { authority : string }
let parse_url _url : url_parts option = None
let origin_of _parts = ""
let authorization_server_metadata_urls _issuer = []
type server_metadata = { issuer : string option; registration_endpoint : string option; token_endpoint : string option }
let decode_server_metadata _json : server_metadata option = None
type discovery = { authorization_server : string; metadata : server_metadata option; resource : string option }
type client_information = { client_id : string; client_secret : string option; redirect_uris : string list option; raw : Json.t }
let registration_kind ~oauth:_ ~metadata:_ = `Dynamic
let client_metadata_url = ""
let loopback_redirects ~port:_ ~path:_ = []
let client_metadata ~redirect_uris:_ ~scope:_ ~has_secret:_ = Json.Object []
let decode_client_information _json : client_information option = None
let authorize_instructions name = name
let parse_callback ~state:_ ~host:_ _url = ""
let select_resource ~configured:_ ~published:_ = Error ""
let token_request_body ~grant:_ ~client:_ ~redirect_uri:_ ~code:_ ~verifier:_ ~refresh_token:_ ~scope:_ ~resource:_ = ""
let decode_tokens _json = Error ""
type authorize_result = { credential : Credential.value }
type authorize_steps = {
  discover : unit -> (discovery, string) result;
  register : discovery -> (client_information, string) result;
  open_url : string -> (unit, string) result;
  wait_callback : unit -> (string, string) result;
  exchange : discovery -> client_information -> code:string -> redirect_uri:string -> verifier:string -> (Json.t, string) result;
}
let run_authorize ~name:_ ~server_url:_ ~method_id:_ ~scope:_ ~redirect_uri:_ ~state:_ ~verifier:_ ~now_ms:_ _steps = Error ""
type auth_choice = { label : string; connected : bool; hint : string option }
let auth_pass_name = ""
let auth_intro = ""
let auth_no_servers = ""
