(* Tui_theme surface needed by tui_feature: color, clamp_channel,
   rgb (verbatim from lib/tui_theme.ml), plus terminal_palette.
   The real terminal_palette derives the 16-color palette from a
   full theme record; the stub theme carries the palette directly
   so the differential pins palette plumbing, not theme derivation
   (theme derivation is the tui_theme crate's own differential). *)
type color = { r : int; g : int; b : int; a : int }

let clamp_channel v = max 0 (min 255 v)

let rgb r g b =
  { r = clamp_channel r; g = clamp_channel g; b = clamp_channel b; a = 255 }

type theme = { palette : color list; fg : color; bg : color }

let terminal_palette theme = (theme.palette, theme.fg, theme.bg)
