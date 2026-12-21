(* Face: Config_update scripted write. *)
let last_patch : Json.t option ref = ref None
let update ?directory:_ patch =
  match patch with
  | Json.Object _ -> last_patch := Some patch; Ok "config.json"
  | _ -> Error "config patch must be an object"
