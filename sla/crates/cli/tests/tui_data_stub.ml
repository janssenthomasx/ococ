type env = {
  paths : Global_paths.t; directory : string; version : string; channel : string;
  store : Session_store.t; deep : Session_deep.state option;
  current_session_id : string option; server_urls : string list;
  signed_in : bool; fetch_limits : unit -> Json.t option;
  project_info : (string -> (string * string) option) option;
  fetch_update : unit -> Json.t option;
  model_name : string option; tokens : int; cost : float;
}
let server_urls ~port:_ () = []
let curl_fetch () = None
let screens_of_env ~light:_ ~plugin_lines:_ ~plugin_infos:_ ~terminal_lines:_ _env : Tui_screens.data = Tui_screens.default_data
let usage_view_of_env _env = Json.Object []
let settings_stored_of_env _env = Json.Object []
let update_pending () = false
