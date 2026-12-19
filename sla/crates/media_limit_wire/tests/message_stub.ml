(* Minimal Message type surface for the media_limit_wire oracle:
   exactly the shapes lib/media_limit_wire.ml pattern-matches on,
   transcribed from lib/message.ml (json type lines 64-71,
   tool_content 178-180, tool_state Completed/Error content
   fields, assistant_content Text/Tool, shell_output.output,
   location_ref.directory, and the Message.t variants the wire
   distinguishes). The full Message module pulls the session
   graph; the wire observes only these fields. *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

type tool_content =
  | ToolText of { text : string }
  | ToolFile of { uri : string; mime : string; name : string option }

type tool_state =
  | Running
  | Completed of { content : tool_content list }
  | Error of { content : tool_content list option }

type assistant_content =
  | Text of { text : string; native : (string * json) list option }
  | Reasoning of { text : string }
  | Compaction_part of { text : string option }
  | Tool of { state : tool_state }

type shell_output = { output : string }

type location_ref = { directory : string }

type t =
  | User of { text : string; files : json list option }
  | Assistant of { content : assistant_content list }
  | System of { text : string }
  | Synthetic of { text : string }
  | AgentSelected of int
  | ModelSelected of int
  | Idle of int
  | Compaction of int
  | LocationSwitched of { location : location_ref }
  | Skill of { text : string }
  | Shell of { command : string; output : shell_output option }
