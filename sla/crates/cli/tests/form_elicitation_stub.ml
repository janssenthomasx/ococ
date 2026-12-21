let unshown_question_message = ""
let requested_schema ~form_elicitation:_ ~metadata:_ ~fields:_ = None
let create_params ~session_id:_ ?tool_call_id:_ ~message:_ ~requested_schema:_ () = Json.Object []
let answer ~fields:_ ~action:_ ~content:_ = None
