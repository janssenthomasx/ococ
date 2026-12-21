let now_ms () = 1700000000000
type registry = { mutable next : int }
let make_registry () = { next = 0 }
type info = { title : string; status : string }
let list _registry = []

let unsetenv _name = ()
