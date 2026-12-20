(* Verbatim Plugin.info surface from lib/plugin.ml. *)
type source =
  | Builtin
  | Package of {
      target : string;
      version : string option;
      outdated : bool;
      updating : bool;
    }
  | Local of string
  | Sdk

type features = { server : bool; tui : bool; rpc : bool; gui : bool }

let no_features = { server = false; tui = false; rpc = false; gui = false }

type state = Active | Failed of { error : string; ref_ : string option }

type info = {
  id : string option;
  source : source;
  features : features;
  state : state;
}

