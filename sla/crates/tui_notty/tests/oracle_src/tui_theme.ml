(* Stub Tui_theme: color + rgb/of_hex verbatim from
   lib/tui_theme.ml; theme record reduced to the one field
   Tui_notty reads (background_base). *)
type color = { r : int; g : int; b : int; a : int }

let clamp_channel v = max 0 (min 255 v)

let rgb r g b =
  { r = clamp_channel r; g = clamp_channel g; b = clamp_channel b; a = 255 }

let transparent = { r = 0; g = 0; b = 0; a = 0 }

let hex_digit c =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> invalid_arg "Tui_theme.of_hex"

let of_hex s =
  if s = "transparent" then transparent
  else if String.length s < 2 || s.[0] <> '#' then
    invalid_arg ("Tui_theme.of_hex: " ^ s)
  else
    let digits = String.sub s 1 (String.length s - 1) in
    let pair i = (hex_digit digits.[i] * 16) + hex_digit digits.[i + 1] in
    let single i = hex_digit digits.[i] * 17 in
    match String.length digits with
    | 3 -> rgb (single 0) (single 1) (single 2)
    | 4 -> { (rgb (single 0) (single 1) (single 2)) with a = single 3 }
    | 6 -> rgb (pair 0) (pair 2) (pair 4)
    | 8 -> { (rgb (pair 0) (pair 2) (pair 4)) with a = pair 6 }
    | _ -> invalid_arg ("Tui_theme.of_hex: " ^ s)

type t = { background_base : color }

let make background_base = { background_base }
