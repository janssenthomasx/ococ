(* model-preference.ts + context/local.tsx: state/model.json
   {recent, favorite, variant} per-model preferences. Variant
   "default" is stored explicitly so it can override an agent's
   configured variant; normalize maps it back to None. *)

type model = { provider_id : string; model_id : string }

type t = {
  recent : model list;
  favorite : model list;
  variant : (string * string) list;
}

let empty = { recent = []; favorite = []; variant = [] }

let key model = model.provider_id ^ "/" ^ model.model_id

let normalize_variant = function Some "default" -> None | value -> value

let decode (json : Json.t) =
  let models name =
    match Json.find name json with
    | Some (Json.Array items) ->
        List.filter_map
          (fun item ->
            match
              ( Option.bind (Json.find "providerID" item) Json.as_string,
                Option.bind (Json.find "modelID" item) Json.as_string )
            with
            | Some provider_id, Some model_id
              when provider_id <> "" && model_id <> "" ->
                Some { provider_id; model_id }
            | _ -> None)
          items
    | _ -> []
  in
  let variant =
    match Json.find "variant" json with
    | Some (Json.Object fields) ->
        List.filter_map
          (fun (name, value) ->
            match Json.as_string value with
            | Some value when name <> "" && value <> "" -> Some (name, value)
            | _ -> None)
          fields
    | _ -> []
  in
  { recent = models "recent"; favorite = models "favorite"; variant }

let encode pref =
  let models list =
    Json.Array
      (List.map
         (fun model ->
           Json.Object
             [
               ("providerID", Json.String model.provider_id);
               ("modelID", Json.String model.model_id);
             ])
         list)
  in
  Json.Object
    [
      ("recent", models pref.recent);
      ("favorite", models pref.favorite);
      ( "variant",
        Json.Object
          (List.map (fun (name, value) -> (name, Json.String value))
             pref.variant) );
    ]

let file_path () =
  Filename.concat (Global_paths.of_env Sys.getenv_opt).Global_paths.state
    "model.json"

let load ?path () =
  let path = Option.value path ~default:(file_path ()) in
  try
    let channel = open_in_bin path in
    let text =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    match Json.parse text with Ok json -> decode json | Error _ -> empty
  with _ -> empty

let save ?path pref =
  let path = Option.value path ~default:(file_path ()) in
  try
    let dir = Filename.dirname path in
    (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
    let tmp = path ^ ".tmp" in
    let channel = open_out_bin tmp in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel (Json.to_string_pretty (encode pref)));
    Unix.rename tmp path
  with _ -> ()

let resolve_variant pref model =
  normalize_variant (List.assoc_opt (key model) pref.variant)

let save_variant ?path model value =
  let pref = load ?path () in
  let stored = Option.value (normalize_variant value) ~default:"default" in
  let variant =
    (key model, stored)
    :: List.filter (fun (name, _) -> name <> key model) pref.variant
  in
  save ?path { pref with variant }

let recent_models model recent =
  let seen = Hashtbl.create 16 in
  (model :: recent)
  |> List.filter (fun item ->
         let name = key item in
         if Hashtbl.mem seen name then false
         else begin
           Hashtbl.add seen name ();
           true
         end)
  |> List.filteri (fun i _ -> i < 10)

let add_recent ?path model =
  let pref = load ?path () in
  save ?path { pref with recent = recent_models model pref.recent }

let favorite_models model favorite enabled =
  let current = List.filter (fun item -> key item <> key model) favorite in
  if enabled then model :: current else current

let set_favorite ?path model enabled =
  let pref = load ?path () in
  save ?path
    { pref with favorite = favorite_models model pref.favorite enabled }

(* local.model.toggleFavorite *)
let toggle_favorite ?path model =
  let pref = load ?path () in
  let enabled =
    not (List.exists (fun item -> key item = key model) pref.favorite)
  in
  save ?path
    { pref with favorite = favorite_models model pref.favorite enabled };
  enabled
