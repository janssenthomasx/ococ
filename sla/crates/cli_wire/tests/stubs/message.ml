type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

type base = {
  id : string;
  metadata : (string * json) list;
  time_created : int64;
}

type t =
  | User of {
      base : base;
      text : string;
      files : json list option;
      agents : json list option;
      skills : json list option;
    }
  | Synthetic of { base : base; text : string; description : string option }

let counter = ref 0
let reset_counter () = counter := 0

let create_id () =
  incr counter;
  "msg_" ^ string_of_int !counter

let now_ref = ref 1700000000000L
let now_ms () = !now_ref

let base_of = function User { base; _ } -> base | Synthetic { base; _ } -> base
let id message = (base_of message).id

let synthetic ~metadata ?description text =
  Synthetic
    {
      base = { id = create_id (); metadata; time_created = now_ms () };
      text;
      description;
    }

let user ~metadata ?files ?agents ?skills text =
  User
    {
      base = { id = create_id (); metadata; time_created = now_ms () };
      text;
      files;
      agents;
      skills;
    }
