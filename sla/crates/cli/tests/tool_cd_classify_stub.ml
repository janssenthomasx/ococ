module Cd = struct
  let path_description="Directory path"
  type classification = Machine of string | Refused of string | Local of string
  let classify path = Local path
  type authorize = action:string -> resources:string list -> save:string list option -> metadata:(string * Message.json) list -> (unit, string) result
  let reset_content = ""
  let set_content _path = ""
  let unable _path = ""
  let not_exist _path = ""
  let not_directory _path = ""
end
module Classify = struct
  let input_description="Classify input"
  let questions_description="Classify questions"
  let model_description="Classify model"
  let invalid_model _input = ""
  let unavailable_model _provider _id = ""
  let no_model = ""
  let unable = ""
  let line _answer = ""
  let output_of_answers _answers = Message.Null
end
