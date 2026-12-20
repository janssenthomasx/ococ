(* Minimal Config stub: only the fields cli_wire and the wiring
   stubs read. [tag] names the document for harness display. *)

type provider = { name : string option; identity : string option }

type t = {
  tag : string;
  extra : (string * Json.t) list;
  identities : (string * Json.t) list option;
  providers : (string * provider) list option;
}

let make ~tag ~extra ~identities ~providers =
  { tag; extra; identities; providers }
