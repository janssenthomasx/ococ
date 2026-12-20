(* Stub of lib/message.ml carrying only the surface provider3_wire
   and effort_updates use: the json type, model_ref, base, and the
   ModelSelected message constructor. *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

type model_ref = { id : string; providerID : string; variant : string option }

type base = {
  id : string;
  metadata : (string * json) list option;
  time_created : int64;
}

type t =
  | ModelSelected of {
      base : base;
      model : model_ref;
      previous : model_ref option;
    }
  | Other of string
