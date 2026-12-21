(* Stub face for lib/session_asset.ml: draft shape verbatim;
   extract is scripted (queue of draft lists set by the oracle,
   one per call) and logs its arguments. *)

type draft = {
  slot : string;
  position : int;
  source : string;
  type_ : string;
  mime : string;
  name : string option;
  call_id : string option;
  hash : string option;
  bytes : int option;
  candidates : string list option;
  text : string option;
}

let script : draft list list ref = ref []
let log : string list ref = ref []
let set_script values = script := values
let take_log () =
  let entries = List.rev !log in
  log := [];
  entries

let extract ?home message directory =
  log :=
    Printf.sprintf "extract home=%s id=%s dir=%s"
      (Option.value home ~default:"<none>")
      (Message.id message) directory
    :: !log;
  match !script with
  | [] -> []
  | drafts :: rest ->
      script := rest;
      drafts
