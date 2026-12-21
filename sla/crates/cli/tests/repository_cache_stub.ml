type refresh = Forced | Never | Daily
let ensure ~repos:_ ~kv_get:_ ~kv_set:_ ?branch:_ ~refresh:_ _reference = Ok ()
let error_message error = error
