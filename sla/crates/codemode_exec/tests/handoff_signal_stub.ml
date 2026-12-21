type t = { mutable active : bool }
let make () = { active=false }
let active t = t.active
let clear t = t.active <- false
let begin_ t = t.active <- true
let refused = "handoff refused"
