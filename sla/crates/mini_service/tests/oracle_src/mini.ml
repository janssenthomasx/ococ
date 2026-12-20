(* Stub: the Mini surface mini_service reads. entry_kind/entry
   verbatim from lib/mini.ml; is_*_command one-liners verbatim;
   replay_entries / prompt_history_of_session are host
   computations over a live session, scripted here by tag (the
   SLA port takes their results as injected facts). *)
type entry_kind =
  | User
  | Assistant
  | Reasoning
  | Tool
  | System
  | Error_entry
  | Summary

type entry = { kind : entry_kind; text : string }

type options = { tag : int }

let trim = String.trim
let lower = String.lowercase_ascii

let is_exit_command input =
  let text = lower (trim input) in
  text = ":q" || List.mem text [ "/exit"; "/quit"; "/q" ]

let is_new_command input = lower (trim input) = "/new"
let is_compact_command input = lower (trim input) = "/compact"
let is_settings_command input = lower (trim input) = "/settings"

let replay_entries options _session =
  match options.tag with
  | 0 -> [ { kind = User; text = "u1" }; { kind = Assistant; text = "a1" } ]
  | 2 ->
      [
        { kind = Tool; text = "t" };
        { kind = Error_entry; text = "e" };
        { kind = Summary; text = "s" };
        { kind = Reasoning; text = "r" };
        { kind = System; text = "sys" };
      ]
  | _ -> []

let prompt_history_of_session session =
  match session.Session.hist_tag with
  | 0 -> [ "h1"; "h2" ]
  | 2 -> [ "only" ]
  | _ -> []
