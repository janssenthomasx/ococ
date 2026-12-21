(* Scripted-face Message: only the surface runner_routing
   pattern-matches, with the real field names/shapes.
   llm_user_text is the real lib/message.ml logic. *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

type model_ref = { id : string; providerID : string; variant : string option }

type error = {
  type_ : string;
  message : string;
  status : int option;
  retryAfterMs : int option;
}

type tool_state = { status : string; input : json }

type assistant_content =
  | Text of { text : string; native : (string * json) list option }
  | Reasoning of { text : string; native : (string * json) list option }
  | Compaction_part of {
      provider : string;
      id : string option;
      encrypted : string option;
      text : string option;
    }
  | Tool of {
      id : string;
      name : string;
      executed : bool option;
      native : (string * json) list option;
      state : tool_state;
    }

type location_ref = { directory : string; workspaceID : string option }
type shell_output = { output : string }

type t =
  | User of { text : string }
  | Assistant of {
      agent : string;
      model : model_ref;
      content : assistant_content list;
    }
  | System of { text : string }
  | Synthetic of { text : string }
  | AgentSelected of { agent : string }
  | ModelSelected of { model : model_ref }
  | Idle of { outcome : string }
  | Compaction of { reason : string }
  | LocationSwitched of { location : location_ref }
  | Skill of { skill : string; name : string; text : string }
  | Shell of {
      command : string;
      output : shell_output option;
      background : bool;
    }

let llm_user_text = function
  | LocationSwitched { location; _ } ->
      Some
        ("The working directory has been changed to " ^ location.directory
       ^ ".")
  | Skill { text; _ } -> Some text
  | Shell { command; output; background; _ } ->
      if background then None
      else
        Some
          ("The following shell command was executed by the user:\n\n\
            Command:\n" ^ command ^ "\n\nOutput:\n"
          ^ (match output with Some o -> o.output | None -> ""))
  | User _ | Assistant _ | System _ | Synthetic _ | AgentSelected _
  | ModelSelected _ | Idle _ | Compaction _ ->
      None
