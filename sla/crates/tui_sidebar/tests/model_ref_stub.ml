type t = { provider_id : string; model_id : string; variant : string option }
let parse text =
  match String.index_opt text '/' with
  | None -> Error "invalid model ref"
  | Some i ->
      let provider_id = String.sub text 0 i in
      let rest = String.sub text (i+1) (String.length text - i - 1) in
      if provider_id = "" || rest = "" then Error "invalid model ref"
      else (match String.index_opt rest '#' with
        | Some j -> Ok { provider_id; model_id=String.sub rest 0 j; variant=Some (String.sub rest (j+1) (String.length rest - j - 1)) }
        | None -> Ok { provider_id; model_id=rest; variant=None })
