(* Notty.Unescape event surface (the real notty library type):
   tui_feature pattern-matches `Key (key, mods) only. *)
module Unescape = struct
  type direction = [ `Up | `Down | `Left | `Right ]

  type key =
    [ `ASCII of char
    | `Uchar of Uchar.t
    | `Enter
    | `Escape
    | `Tab
    | `Backspace
    | `Arrow of direction
    | `Home
    | `End
    | `Page of direction
    | `Insert
    | `Delete
    | `Function of int ]

  type mods = [ `Shift | `Ctrl | `Meta ] list

  type event =
    [ `Key of key * mods
    | `Mouse of [ `Press of int | `Drag | `Release ] * int * int * mods
    | `Paste of [ `Start | `End ]
    | `Resize of int * int ]
end
