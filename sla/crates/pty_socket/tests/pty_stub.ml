(* Stub Pty for the pty_socket differential oracle.
   meta_frame/chunks/decode_input/valid_utf8/role_string are
   the real implementations from lib/pty.ml; registry, ticket
   and attach surfaces are scripted refs. *)

type registry = unit

let replay_chunk = 64 * 1024

let meta_frame cursor =
  "\x00" ^ Json.to_string (Json.Object [ ("cursor", Json.Number (string_of_int cursor)) ])

let chunks data =
  let rec go offset acc =
    if offset >= String.length data then List.rev acc
    else
      let take = min replay_chunk (String.length data - offset) in
      go (offset + take) (String.sub data offset take :: acc)
  in
  go 0 []

let valid_utf8 s =
  let len = String.length s in
  let rec go i =
    if i >= len then true
    else
      let c = Char.code s.[i] in
      if c < 0x80 then go (i + 1)
      else
        let width, min_value =
          if c >= 0xc2 && c <= 0xdf then (2, 0x80)
          else if c >= 0xe0 && c <= 0xef then (3, 0x800)
          else if c >= 0xf0 && c <= 0xf4 then (4, 0x10000)
          else (0, 0)
        in
        if width = 0 || i + width > len then false
        else
          let value = ref (c land (0x7f lsr width)) in
          let ok = ref true in
          for j = 1 to width - 1 do
            let cc = Char.code s.[i + j] in
            if cc land 0xc0 <> 0x80 then ok := false;
            value := (!value lsl 6) lor (cc land 0x3f)
          done;
          !ok && !value >= min_value && !value <= 0x10ffff
          && not (!value >= 0xd800 && !value <= 0xdfff)
          && go (i + width)
  in
  go 0

let decode_input data = if valid_utf8 data then Some data else None

let random_uuid_value = ref "uuid-0000"

let random_uuid () = !random_uuid_value

module Ticket = struct
  type scope = {
    pty_id : string option;
    mcp_client : string option;
    directory : string option;
    workspace_id : string option;
  }

  type t = unit

  let scope ?directory ?workspace_id pty_id =
    { pty_id = Some pty_id; mcp_client = None; directory; workspace_id }

  let ok = ref false
  let consumed = ref 0
  let last_scope : scope option ref = ref None
  let last_ticket = ref ""

  let consume _t scope ticket =
    incr consumed;
    last_scope := Some scope;
    last_ticket := ticket;
    !ok
end

type attachment = {
  replay : string;
  cursor : int;
  write : string -> unit;
  activate : unit -> unit;
  detach : unit -> unit;
}

let exists = ref true
let poll_calls = ref 0
let get _registry _id = if !exists then Some () else None
let poll _registry = incr poll_calls

let attach_kind = ref 0 (* 0 ok, 1 not_found, 2 exited *)
let attach_replay = ref ""
let attach_cursor = ref 0
let attach_last_cursor : int option ref = ref None
let pending_data : string list ref = ref []
let pending_ended = ref false
let written_inputs : string list ref = ref []
let detach_calls = ref 0
let activate_calls = ref 0

let attach _registry _id ~cursor ~on_data ~on_end =
  incr poll_calls;
  attach_last_cursor := cursor;
  match !attach_kind with
  | 1 -> Error `Not_found
  | 2 -> Error `Exited
  | _ ->
      Ok
        {
          replay = !attach_replay;
          cursor = !attach_cursor;
          write = (fun data -> written_inputs := !written_inputs @ [ data ]);
          activate =
            (fun () ->
              incr activate_calls;
              List.iter on_data !pending_data;
              if !pending_ended then on_end ());
          detach = (fun () -> incr detach_calls);
        }

module Persistent = struct
  type role = Controller | Observer

  let role_string = function Controller -> "controller" | Observer -> "observer"

  type event =
    | Output of { start : int; end_ : int; data : string }
    | Resized of { cols : int; rows : int; generation : int; checkpoint : string }
    | Exited of { exit_code : int option; final_offset : int }
    | Controller_changed of { attachment_id : string option; generation : int }
    | Title_changed of string
    | Foreground_changed of string option

  type attachment = {
    info : Json.t;
    role : role;
    generation : int;
    replay_requested : int;
    replay_available : int;
    replay_end : int;
    replay_truncated : bool;
    replay_data : string;
    activate : unit -> unit;
    detach : unit -> unit;
  }

  let poll_calls = ref 0
  let poll _registry = incr poll_calls

  let attach_ok = ref true
  let info : Json.t ref = ref Json.Null
  let role = ref Controller
  let generation = ref 0
  let replay_requested = ref 0
  let replay_available = ref 0
  let replay_end = ref 0
  let replay_truncated = ref false
  let replay_data = ref ""
  let pending_events : event list ref = ref []
  let pending_ended = ref false
  let detach_calls = ref 0
  let activate_calls = ref 0
  let last_cursor = ref (-1)
  let last_attachment_id = ref ""
  let last_role = ref Controller
  let last_takeover = ref false
  let input_calls : (int * int * string) list ref = ref []
  let control_calls : (int * int) list ref = ref []

  let attach _registry _id ~cursor ~attachment_id ~role:requested_role ~takeover
      ~on_event ~on_end =
    last_cursor := cursor;
    last_attachment_id := attachment_id;
    last_role := requested_role;
    last_takeover := takeover;
    if not !attach_ok then Error `Not_found
    else
      Ok
        {
          info = !info;
          role = !role;
          generation = !generation;
          replay_requested = !replay_requested;
          replay_available = !replay_available;
          replay_end = !replay_end;
          replay_truncated = !replay_truncated;
          replay_data = !replay_data;
          activate =
            (fun () ->
              incr activate_calls;
              List.iter on_event !pending_events;
              if !pending_ended then on_end ());
          detach = (fun () -> incr detach_calls);
        }

  let input _registry _id ~attachment_id:_ ~cols ~rows data =
    input_calls := !input_calls @ [ (cols, rows, data) ]

  let control _registry _id ~attachment_id:_ ~cols ~rows =
    control_calls := !control_calls @ [ (cols, rows) ]
end
