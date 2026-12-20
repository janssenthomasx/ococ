(* Mirror stub for lib/message.ml: only the surface
   lib/tool_loop.ml uses (json, error, tool_content,
   tool_state, assistant_content, now_ms). now_ms is a
   deterministic counter (reset per case) so settled
   timestamps are differentially observable; the real
   wall clock is not. See sla/GAPS.md G340. *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

type error = {
  type_ : string;
  message : string;
  status : int option;
  retryAfterMs : int option;
}

type tool_content =
  | ToolText of { text : string }
  | ToolFile of { uri : string; mime : string; name : string option }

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

type assistant_content =
  | Text of { text : string; native : (string * json) list option }
  | Reasoning of {
      text : string;
      native : (string * json) list option;
      time_created : int64 option;
      time_completed : int64 option;
    }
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
      time_created : int64;
      time_ran : int64 option;
      time_completed : int64 option;
    }

let clock = ref 1000L
let clock_mutex = Mutex.create ()

let reset_clock () =
  Mutex.lock clock_mutex;
  clock := 1000L;
  Mutex.unlock clock_mutex

let now_ms () =
  Mutex.lock clock_mutex;
  let value = !clock in
  clock := Int64.succ value;
  Mutex.unlock clock_mutex;
  value
