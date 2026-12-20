type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
type tokens = {
  input : float;
  output : float;
  reasoning : float;
  cache_read : float;
  cache_write : float;
}
type tool_state =
  | Streaming of { input : string }
  | Running of { input : (string * json) list }
  | Completed of { input : (string * json) list }
  | Error of { input : (string * json) list }
type assistant_content =
  | Text of { text : string }
  | Tool of { name : string; state : tool_state }
type base = { time_created : int64 }
type t =
  | User of { base : base; text : string }
  | Assistant of {
      base : base;
      content : assistant_content list;
      tokens : tokens option;
    }
  | System of { base : base; text : string }
