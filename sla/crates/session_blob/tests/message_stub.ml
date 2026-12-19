(* Message slice stub for the session_blob oracle: only the
   types lib/session_blob.ml touches, with the same shapes as
   lib/message.ml (json :64, tool_content :178, tool_state
   :183, assistant_content Tool :229, t User/Assistant :349).
   Identifier.descending is pinned so the .part name is
   deterministic ("oraclepart"). *)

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

type error = { message : string }

type tool_state =
  | Streaming of { input : string }
  | Running of {
      input : (string * json) list;
      metadata : (string * json) list;
      data : json option;
    }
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

type tool = { state : tool_state }

type assistant_content =
  | Text of { text : string }
  | Tool of tool
  | Other

type t =
  | User of { files : json list option }
  | Assistant of { content : assistant_content list }
  | System of { text : string }

module Identifier = struct
  let descending () = "oraclepart"
end
