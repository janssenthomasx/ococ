type registry = { id : string }
type body = { body : string option; bytes : string }
let create ~read_skill:_ ~get_skill:_ _skills = { id = "" }
let skills _registry = []
let resolve _registry _name = Ok None
