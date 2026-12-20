(* Differential stub for lib/message.ml: the json type
   lib/image_resize.ml patterns on, and the now_ms seam
   Tui_dialog.session_options defaults to (fixed instant; the
   runner also pins TZ=UTC). *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

let now_ms () = 1767225600000L (* 2026-01-01T00:00:00Z *)
