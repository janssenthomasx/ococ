(* Message face stub: the closure lib/tui.ml reaches
   (Assistant tokens option, type_name, text_of), extracted
   from lib/message.ml lines 169-175 (tokens), 349-411 (t
   variants), 413-425 (type_name), 509-523 (text_of). The
   Assistant text field carries the text_of result (content
   Text parts concatenated); other record payloads tui.ml
   never reads are dropped. *)

type tokens = {
  input : float;
  output : float;
  reasoning : float;
  cache_read : float;
  cache_write : float;
}

type t =
  | User of { text : string }
  | Assistant of { text : string; tokens : tokens option }
  | System of { text : string }
  | Synthetic of { text : string }
  | AgentSelected
  | ModelSelected
  | Idle
  | Compaction
  | LocationSwitched
  | Skill of { text : string }
  | Shell

let type_name = function
  | User _ -> "user"
  | Assistant _ -> "assistant"
  | System _ -> "system"
  | Synthetic _ -> "synthetic"
  | AgentSelected -> "agent-switched"
  | ModelSelected -> "model-switched"
  | Idle -> "idle"
  | Compaction -> "compaction"
  | LocationSwitched -> "location-switched"
  | Skill _ -> "skill"
  | Shell -> "shell"

let text_of = function
  | User m -> m.text
  | System m -> m.text
  | Synthetic m -> m.text
  | Assistant m -> m.text
  | Skill m -> m.text
  | AgentSelected | ModelSelected | Idle | Compaction
  | LocationSwitched | Shell ->
      ""
