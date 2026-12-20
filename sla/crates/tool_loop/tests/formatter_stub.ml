(* Mirror stub for lib/formatter.ml: file reports whether
   the path is in the scripted formatted set. *)

type t = { formatted : string list }

let file service filepath = List.mem filepath service.formatted
