(* Form presentation seam (form.ts Form.ask + tui FormPrompt):
   the core form service blocks the asking tool until the attached
   surface answers. The TUI installs a presenter that renders the
   form as a dialog over the session; without one (serve, run,
   mini) the caller falls back to its own surface handling.
   Before this seam the TUI fell through to a cooked-terminal
   prompt while notty owned stdin in raw mode, so provider
   selection (websearch) and question forms hung invisibly. *)

type field = {
  key : string;
  title : string option;
  description : string option;
  type_ : string;
  required : bool;
  custom : bool;
  default : string option;
  options : (string * string * string option) list;
}

type outcome =
  | Answered of (string * Json.t) list
  | Cancelled

type presenter =
  title:string ->
  fields:field list ->
  timeout_ms:int option ->
  outcome option

let presenter : presenter option ref = ref None

let present ~title ~fields ~timeout_ms =
  match !presenter with
  | None -> None
  | Some present -> present ~title ~fields ~timeout_ms
