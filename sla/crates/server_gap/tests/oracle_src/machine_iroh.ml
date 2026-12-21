(* Face: Machine_iroh (no binding). *)
type relays = string list option
let relay_mode_of ~offline (relays : relays) =
  if (not offline) && (match relays with Some (_ :: _) -> true | _ -> false)
  then Machine_link.Custom_relays
  else Machine_link.Public_relays
let listen _registry ~admit:_ ?(offline = false) ?(relays : relays = None) () =
  ignore offline; ignore relays; Error "no Iroh build for this platform"
