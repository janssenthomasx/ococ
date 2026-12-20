module Unescape = struct
  type event = [ `Key of [ `Uchar of Uchar.t | `Enter | `Escape | `Tab
                          | `Backspace | `Arrow of [ `Up | `Down | `Left | `Right ]
                          | `ASCII of char | `Function of int ]
                 * [ `Ctrl | `Alt | `Shift ] list
               | `Mouse of [ `Press of [ `Left | `Middle | `Right ]
                           | `Drag | `Release | `Scroll of [ `Up | `Down ] ]
                 * (int * int) * [ `Ctrl | `Alt | `Shift ] list
               | `Paste of [ `Start | `End ] ]
end
