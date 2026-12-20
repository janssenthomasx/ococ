type usage_state =
  | Usage_signed_out
  | Usage_loading
  | Usage_limits of {
      workspace : string option;
      resets : string option;
      go : (string * string * string) list;
      rows : (string * string option) list;
    }
let get_path json path =
  let rec go json = function
    | [] -> Some json
    | key :: rest -> (
        match Json.find key json with Some next -> go next rest | None -> None)
  in
  go json path
let set_path json _ _ = json
let mkdir_p _ = ()
let read_file _ = None
let load_config _ = Json.Object []
let stored_lookup _ = fun _ -> None
let usage_lines _ = []
let usage_lines_of_session ~tokens:_ ~cost:_ ~model_name:_ = []
