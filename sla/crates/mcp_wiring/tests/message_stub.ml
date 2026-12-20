(* Message stub: the json / tool_content / error surface
   mcp_wiring and the Tool_loop stub use. Timestamps are fixed
   at 0 (excluded from canonical prints on both sides). *)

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

type error = {
  type_ : string;
  message : string;
  status : int option;
  retryAfterMs : int option;
}

type tool_state =
  | Completed of {
      input : (string * json) list;
      content : tool_content list;
      metadata : (string * json) list option;
    }
  | Error of {
      input : (string * json) list;
      error : error;
      content : tool_content list option;
      metadata : (string * json) list option;
    }

type assistant_content =
  | Tool of {
      id : string;
      name : string;
      executed : bool option;
      native : json option;
      state : tool_state;
      time_created : int;
      time_ran : int option;
      time_completed : int option;
    }

let now_ms () = 0

module Identifier = struct
  let counter = ref 0

  let ascending () =
    incr counter;
    string_of_int !counter
end
