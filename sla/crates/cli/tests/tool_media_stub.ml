module Image = struct
  let field_descriptions=[("prompt","Image prompt");("size","Image size")]
  let max_input_bytes = 10485760
  let input_types = ["image/png";"image/jpeg";"image/webp";"image/gif"]
  let extensions = [("image/png",".png");("image/jpeg",".jpg");("image/webp",".webp");("image/gif",".gif")]
  let finished_output ~written:_ ~total:_ ~ref:_ ~warnings:_ ~failed:_ = ""
  let started_output ~id:_ ~ref:_ ~stem:_ ~note:_ ~wait:_ = ""
end
module Video = struct
  let field_descriptions=[("prompt","Video prompt");("duration","Video duration")]
  let max_input_bytes = 104857600
  let url_type _value = None
  let finished_output _files = ""
  let started_output ~id:_ ~ref:_ ~model_given:_ ~file:_ ~wait:_ = ""
end
type model = { provider_id : string; id : string; variants : string list; input : string list }
type configured = { model : string option; variant : string option; duration : int option }
type setting = Disabled | Enabled of configured option
let setting_of_json _value = Disabled
type resolved = { model : model; variant : string option; note : string }
let resolve ~kind:_ ~available ~configured:_ ~session_provider:_ ~images:_ _requested =
  match available with model :: _ -> Ok { model; variant=None; note="" } | [] -> Error "no model"
let valid_aspect _aspect = true
let valid_video_aspect _aspect = true
let ref_string model variant = model.provider_id ^ "/" ^ model.id ^ (match variant with Some v -> "#" ^ v | None -> "")
let background_notice ~kind:_ ~id:_ ~state:_ body = body
let configured_duration configured _model = match configured with Some c -> c.duration | None -> None
