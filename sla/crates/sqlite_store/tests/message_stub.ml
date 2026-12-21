(* Stub face for lib/message.ml: exactly the surface
   lib/sqlite_store.ml uses (json/model_ref/assistant_content/t
   shapes collapsed to the fields sqlite_store observes, id /
   type_name / time_created / assistant_content_type, scripted
   now_ms clock and Identifier ascending/descending scripts,
   create_session_id). [uid] in base models physical identity
   (==) for the incremental-save cache; [refs] carries the
   Session_blob.refs_of result of a stored message. The SLA
   SqMessage mirrors this shape field for field. *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

type model_ref = { id : string; providerID : string; variant : string option }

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
  | Tool of { id : string; name : string }

let assistant_content_type = function
  | Text _ -> "text"
  | Reasoning _ -> "reasoning"
  | Compaction_part _ -> "compaction"
  | Tool _ -> "tool"

type base = {
  id : string;
  metadata : (string * json) list option;
  time_created : int64;
  uid : int;
  refs : (string * string * string option) list;
}

type t =
  | User of { base : base; text : string; files : json list option }
  | Assistant of {
      base : base;
      agent : string;
      model : model_ref;
      content : assistant_content list;
    }
  | Other of { base : base; type_ : string; fields : (string * json) list }

let base_of = function
  | User m -> m.base
  | Assistant m -> m.base
  | Other m -> m.base

let id message = (base_of message).id
let time_created message = (base_of message).time_created

let type_name = function
  | User _ -> "user"
  | Assistant _ -> "assistant"
  | Other m -> m.type_

(* --- scripted clock / identifiers --- *)

let now_ref = ref 0L
let set_now v = now_ref := v
let now_ms () = !now_ref

let asc_script : string list ref = ref []
let desc_script : string list ref = ref []
let asc_counter = ref 0
let desc_counter = ref 0

module Identifier = struct
  let ascending () =
    match !asc_script with
    | next :: rest ->
        asc_script := rest;
        next
    | [] ->
        incr asc_counter;
        "asc" ^ string_of_int !asc_counter

  let descending () =
    match !desc_script with
    | next :: rest ->
        desc_script := rest;
        next
    | [] ->
        incr desc_counter;
        "desc" ^ string_of_int !desc_counter
end

let set_asc_script values = asc_script := values
let set_desc_script values = desc_script := values
let create_id () = "msg_" ^ Identifier.ascending ()
let create_session_id () = "ses_" ^ Identifier.descending ()
