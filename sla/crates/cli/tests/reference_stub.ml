type source = Local of { path : string; description : string option; hidden : bool option } | Git of { repository : string; branch : string option; description : string option; hidden : bool option }
type editor = { add : string -> source -> unit }
type ensure_input = { branch : string option; refresh : string; reference : string }
type service = { id : string }
let make_service ~repos:_ ~ensure:_ ~publish:_ ~schedule:_ = { id = "" }
let transform_scoped _service editor_fn = editor_fn { add = (fun _ _ -> ()) }; fun () -> ()
let list _service = []
let updated_event = "reference.updated"
