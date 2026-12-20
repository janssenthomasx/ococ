type activity = { date : string; steps : int }
type policy = Policy_notify
type action = Action_notify | Action_none
let release_url ~channel:_ ~artifact:_ ~method_:_ ~current:_ ~brew_core:_ = ""
let update_action ~current:_ ~latest:_ _ = Action_none
(* Verbatim from lib/stats_debug.ml. *)
let days_from_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = if y >= 0 then y else y - 399 in
  let era = era / 400 in
  let yoe = y - era * 400 in
  let mp = (m + 9) mod 12 in
  let doy = (153 * mp + 2) / 5 + d - 1 in
  let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy in
  era * 146097 + doe - 719468
