let provider_headers (service:Identity.service) ~identity ~headers =
  match service.token identity with Error _ as e -> e | Ok token ->
  match service.headers headers with Error _ as e -> e | Ok filled ->
  Ok ((Option.value filled ~default:(Option.value headers ~default:[])) @ [("authorization","Bearer " ^ token)])

let configured _configs = []
let shared_groups ~entries:_ ~provider_id:_ = []
