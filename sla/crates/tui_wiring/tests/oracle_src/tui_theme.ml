type mode = Dark | Light
type t = { name:string; mode:mode }
let default = { name="default"; mode=Dark }
let mode_s = function Dark -> "dark" | Light -> "light"
