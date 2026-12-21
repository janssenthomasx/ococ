type service = { root : string }
let capture _service = None
let diff _service ~from:_ ~to_:_ ~context:_ () = Ok []

let files _service ~from:_ ~to_:_ = Ok []
