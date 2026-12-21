let timeout_ms = 30000
let max_redirects = 5
let strip_fragment url = match String.index_opt url '#' with Some i -> String.sub url 0 i | None -> url
let validate_initial url = Ok url
let validate_redirect ~from:_ next = Ok next
let scheme_of url = match String.index_opt url ':' with Some i -> Some (String.sub url 0 i) | None -> None
let origin_of url = url
let is_redirect_status status = status >= 300 && status < 400
let redirected_method ~status:_ ~method_ = (method_, true)
let opencode_headers ~directory:_ ~path:_ headers = headers
