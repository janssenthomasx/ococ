type t = int
let create () = Twlog.next_id "mutex"
let lock _ = ()
let unlock _ = ()
