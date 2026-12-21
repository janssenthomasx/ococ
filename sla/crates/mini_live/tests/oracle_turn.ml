(* Turn face: scripted events fold to content + terminal finish.
   complete wording copied from lib/turn.ml. *)
type finish_reason = Stop | Length | Tool_calls | Content_filter | Error | Unknown
type finish_details = { reason : finish_reason; detail : string option; raw : string option }
type event =
  | Text_ev of string | Reasoning_ev of string
  | Content_ev of Message.assistant_content
  | Finish_ev of finish_reason * string option
type state = { mutable content_rev : Message.assistant_content list; mutable terminal : finish_details option }
let empty () = { content_rev=[]; terminal=None }
let reduce state event =
  (match event with
   | Text_ev text -> state.content_rev <- Message.Text { text; native=None } :: state.content_rev
   | Reasoning_ev text -> state.content_rev <- Message.Reasoning { text; native=None; time_created=None; time_completed=None } :: state.content_rev
   | Content_ev c -> state.content_rev <- c :: state.content_rev
   | Finish_ev (reason, detail) -> state.terminal <- Some { reason; detail; raw=None });
  state
let content state = List.rev state.content_rev
type result = { content : Message.assistant_content list; finish : finish_details }
let complete state = match state.terminal with
  | None -> Stdlib.Error "The stream ended without a finish event."
  | Some finish -> Ok { content = content state; finish }
