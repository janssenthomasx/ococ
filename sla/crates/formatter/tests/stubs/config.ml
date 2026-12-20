(* Mirror stub for the formatter differential: the
   formatter-reachable closure of lib/config.ml (the
   formatter_entry / formatter_config types and the
   formatter field of Config.t, copied verbatim). *)

type formatter_entry = {
  disabled : bool option;
  command : string list option;
  environment : (string * string) list option;
  extensions : string list option;
}

type formatter_config =
  | Formatter_bool of bool
  | Formatter_entries of (string * formatter_entry) list

type t = { formatter : formatter_config option }
