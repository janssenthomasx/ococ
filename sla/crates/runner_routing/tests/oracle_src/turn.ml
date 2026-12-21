(* Scripted-face Turn events: Reasoning_end carries the real
   record runner_routing decorates; every other event is a
   named token the scripted parsers emit. *)
type event =
  | Reasoning_end of {
      id : string;
      text : string option;
      native : (string * Message.json) list option;
    }
  | Named of string

type usage = { input : int; output : int }

let show = function
  | Reasoning_end r ->
      "reasoning_end:" ^ Rrlog.esc r.id ^ ":"
      ^ Rrlog.opt_s r.text ^ ":"
      ^ (match r.native with
         | None -> "-"
         | Some fields ->
             Rrlog.json_s (Message.Object fields))
  | Named name -> "ev:" ^ Rrlog.esc name

(* Script token: "reasoning_end:<id>:<text or ->" or any other
   token becomes Named. *)
let of_token token =
  if Rrlog.starts_with "reasoning_end:" token then
    let rest = Rrlog.drop_prefix "reasoning_end:" token in
    match String.index_opt rest ':' with
    | Some i ->
        let text = String.sub rest (i + 1) (String.length rest - i - 1) in
        Reasoning_end
          {
            id = String.sub rest 0 i;
            text = (if text = "-" then None else Some text);
            native = None;
          }
    | None -> Named token
  else Named token

let of_tokens tokens =
  if tokens = "" then []
  else List.map of_token (String.split_on_char ',' tokens)

(* Scripted parser step/finish result shared by provider
   parser stubs. Item forms:
     "ok:<event tokens>" | "err:<problem>|<message>|<status>"
     | "fin" (mark finished, no events) | "fin:<event tokens>"
   No item: [default_events]. Returns (events, error option,
   mark_finished). *)
let scripted_step queue default_events =
  match Rrlog.pop queue with
  | None -> (default_events, None, false)
  | Some "fin" -> ([], None, true)
  | Some item when Rrlog.starts_with "fin:" item ->
      (of_tokens (Rrlog.drop_prefix "fin:" item), None, true)
  | Some item when Rrlog.starts_with "ok:" item ->
      (of_tokens (Rrlog.drop_prefix "ok:" item), None, false)
  | Some item when Rrlog.starts_with "err:" item ->
      let rest = Rrlog.drop_prefix "err:" item in
      ( [],
        Some
          ( Rrlog.field rest 0,
            Rrlog.field rest 1,
            (match int_of_string_opt (Rrlog.field rest 2) with
             | Some _ as status -> status
             | None -> None) ),
        false )
  | Some _ -> (default_events, None, false)
