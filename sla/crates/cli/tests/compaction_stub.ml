type limit = { context : int; input : int; output : int }
type estimate = { measured : int; estimated : int }
let window_history history = List.filter (function Message.Compaction _ -> false | _ -> true) history
let window_entries history = window_history history
let estimate_prompt ?(system=[]) ?(tools=[]) ~model:_ entries =
  let text_len = List.fold_left (fun a s -> a + String.length s) 0 system + List.fold_left (fun a s -> a + String.length s) 0 tools in
  { measured=0; estimated=(text_len + List.length entries * 10) / 4 }
let output_limit ?input_tokens ?(headroom=0.) limit =
  let requested = min (if limit.output>0 then limit.output else 32000) 256000 in
  match input_tokens with None -> requested | Some input ->
    if limit.context<=0 then requested else
    let room = int_of_float (Float.floor (float_of_int limit.context *. (1. -. headroom))) - input.measured - int_of_float (Float.ceil (float_of_int input.estimated *. 1.1)) in
    min requested (max 1024 room)

type entry = { message : Message.t }
let entry_of_message message = { message }
let retained_window_json _entries _keep = []
let settings_of_config _config = Json.Object []
