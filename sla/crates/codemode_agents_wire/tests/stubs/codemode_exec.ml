(* Mirror stub for Codemode_exec: the surface codemode_agents_wire
   uses, with check_output/compile_output/option parsing and
   agents_handler_of_ops copied from lib/codemode_exec.ml (same
   wording and validation semantics), running_jobs scripted via
   [jobs_ref], notice/notice_id copied from the job section. *)

type diagnostic = {
  kind : string;
  message : string;
  line : int option;
  column : int option;
  suggestions : string list;
}

let diagnostic ?line ?column ?(suggestions = []) kind message =
  { kind; message; line; column; suggestions }

type agent_durable = {
  agent_start :
    Message.json list -> (Message.json, diagnostic) result;
  agent_wait :
    Message.json -> Message.json list -> (Message.json, diagnostic) result;
  agent_cancel : Message.json -> unit;
}

type agents_handler = {
  agent : Message.json list -> (Message.json, string) result;
  llm : Message.json list -> (Message.json, string) result;
  agent_start : Message.json list -> (Message.json, string) result;
  worker : string -> Message.json list -> (Message.json, string) result;
}

type call_error = { message : string; limit : bool }

let call_error ?(limit = false) message = { message; limit }

type output_schema = { json : Message.json; wrapped : bool }

type agent_input = {
  prompt : string;
  agent : string option;
  model : string option;
  label : string option;
  output : output_schema option;
  retries : int;
}

type llm_input = {
  prompt : string;
  model : string option;
  system : string option;
  label : string option;
  output : output_schema option;
  retries : int;
}

type start_input = {
  agent : string option;
  model : string option;
  label : string option;
}

type ask_input = {
  message : string;
  output : output_schema option;
  retries : int;
}

type worker_ops = {
  ask : ask_input -> (Message.json, call_error) result;
  jobs : unit -> (Message.json, call_error) result;
  stop : unit -> (Message.json, call_error) result;
  close : unit -> unit;
}

type agents_ops = {
  agent_turn : agent_input -> (Message.json, call_error) result;
  llm_turn : llm_input -> (Message.json, call_error) result;
  start_worker : start_input -> (string * worker_ops, call_error) result;
}

let json_field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

(* output(): wrap a non-object root as { value }, moving root-only
   keywords and definitions up to the wrapper. *)
let compile_output schema =
  match schema with
  | Message.Object fields ->
      if json_field "type" schema = Some (Message.String "object") then
        Ok { json = schema; wrapped = false }
      else
        let root_only = [ "$schema"; "$id"; "$defs"; "definitions" ] in
        let lifted =
          List.filter (fun (key, _) -> List.mem key root_only) fields
        in
        let value =
          Message.Object
            (List.filter (fun (key, _) -> not (List.mem key root_only)) fields)
        in
        Ok
          {
            json =
              Message.Object
                (lifted
                @ [
                    ("type", Message.String "object");
                    ("properties", Message.Object [ ("value", value) ]);
                    ("required", Message.Array [ Message.String "value" ]);
                    ("additionalProperties", Message.Bool false);
                  ]);
            wrapped = true;
          }
  | _ -> Error "schema must be a JSON Schema object."

(* check(): validate an answer against the schema; the failure
   lists what to fix, at most 8 issues. Patterns are not enforced,
   matching the original. *)
let rec validate schema value path issues =
  let add message = issues := (path, message) :: !issues in
  (match json_field "const" schema with
  | Some expected when expected <> value ->
      add ("Expected " ^ Codemode.json_compact expected)
  | _ -> ());
  (match json_field "enum" schema with
  | Some (Message.Array values) when not (List.mem value values) ->
      add "Expected one of the enumerated values"
  | _ -> ());
  let alternatives name =
    match json_field name schema with
    | Some (Message.Array items) -> Some items
    | _ -> None
  in
  (match alternatives "anyOf" with
  | Some items
    when not
           (List.exists
              (fun item ->
                let sub = ref [] in
                validate item value path sub;
                !sub = [])
              items) ->
      add "Expected a value matching one of the alternatives"
  | _ -> ());
  (match alternatives "oneOf" with
  | Some items ->
      let matches =
        List.filter
          (fun item ->
            let sub = ref [] in
            validate item value path sub;
            !sub = [])
          items
      in
      if List.length matches <> 1 then
        add "Expected a value matching exactly one alternative"
  | _ -> ());
  (match alternatives "allOf" with
  | Some items ->
      List.iter (fun item -> validate item value path issues) items
  | None -> ());
  let type_matches type_ =
    match (type_, value) with
    | "string", Message.String _ -> true
    | "number", (Message.Int _ | Message.Float _) -> true
    | "integer", Message.Int _ -> true
    | "integer", Message.Float f -> f = Float.round f
    | "boolean", Message.Bool _ -> true
    | "null", Message.Null -> true
    | "array", Message.Array _ -> true
    | "object", Message.Object _ -> true
    | _ -> false
  in
  (match json_field "type" schema with
  | Some (Message.String type_) when not (type_matches type_) ->
      add ("Expected " ^ type_)
  | Some (Message.Array types)
    when not
           (List.exists
              (function
                | Message.String type_ -> type_matches type_ | _ -> false)
              types) ->
      add "Expected one of the listed types"
  | _ -> ());
  (match value with
  | Message.Object fields ->
      let properties =
        match json_field "properties" schema with
        | Some (Message.Object properties) -> properties
        | _ -> []
      in
      (match json_field "required" schema with
      | Some (Message.Array required) ->
          List.iter
            (function
              | Message.String name when not (List.mem_assoc name fields) ->
                  issues := (path, "Missing required property " ^ name) :: !issues
              | _ -> ())
            required
      | _ -> ());
      List.iter
        (fun (name, item) ->
          let child_path = if path = "" then name else path ^ "." ^ name in
          match List.assoc_opt name properties with
          | Some property -> validate property item child_path issues
          | None -> (
              match json_field "additionalProperties" schema with
              | Some (Message.Bool false) ->
                  issues :=
                    (child_path, "Unexpected property " ^ name) :: !issues
              | Some (Message.Object _ as additional) ->
                  validate additional item child_path issues
              | _ -> ()))
        fields
  | Message.Array items -> (
      match json_field "items" schema with
      | Some item_schema ->
          List.iteri
            (fun i item ->
              validate item_schema item
                (Printf.sprintf "%s[%d]" path i)
                issues)
            items
      | None -> ())
  | Message.String text ->
      let length = String.length text in
      (match json_field "minLength" schema with
      | Some (Message.Int min) when length < min ->
          add (Printf.sprintf "Expected at least %d characters" min)
      | _ -> ());
      (match json_field "maxLength" schema with
      | Some (Message.Int max) when length > max ->
          add (Printf.sprintf "Expected at most %d characters" max)
      | _ -> ())
  | Message.Int _ | Message.Float _ ->
      let number =
        match value with
        | Message.Int n -> float_of_int n
        | Message.Float f -> f
        | _ -> 0.
      in
      let bound name label compare =
        match json_field name schema with
        | Some (Message.Int bound) when compare number (float_of_int bound) ->
            add (label ^ " " ^ string_of_int bound)
        | Some (Message.Float bound) when compare number bound ->
            add (label ^ " " ^ Printf.sprintf "%g" bound)
        | _ -> ()
      in
      bound "minimum" "Expected a number greater than or equal to" ( < );
      bound "maximum" "Expected a number less than or equal to" ( > );
      bound "exclusiveMinimum" "Expected a number greater than" ( <= );
      bound "exclusiveMaximum" "Expected a number less than" ( >= )
  | _ -> ())

let check_output output value =
  let value =
    match value with
    | Message.String text -> (
        match Json.parse text with
        | Ok parsed ->
            let rec convert = function
              | Json.Null -> Message.Null
              | Json.Bool b -> Message.Bool b
              | Json.Number raw -> (
                  match int_of_string_opt raw with
                  | Some n -> Message.Int n
                  | None -> Message.Float (float_of_string raw))
              | Json.String s -> Message.String s
              | Json.Array items -> Message.Array (List.map convert items)
              | Json.Object fields ->
                  Message.Object
                    (List.map (fun (k, v) -> (k, convert v)) fields)
            in
            convert parsed
        | Error _ -> value)
    | other -> other
  in
  let issues = ref [] in
  validate output.json value "" issues;
  match List.rev !issues with
  | [] ->
      Ok
        (if output.wrapped then
           Option.value (json_field "value" value) ~default:Message.Null
         else value)
  | issues ->
      let shown = List.filteri (fun i _ -> i < 8) issues in
      let lines =
        List.map
          (fun (path, message) ->
            "- " ^ (if path = "" then "root" else path) ^ ": " ^ message)
          shown
        @
        if List.length issues > 8 then
          [ Printf.sprintf "- ...and %d more" (List.length issues - 8) ]
        else []
      in
      Error (String.concat "\n" lines)

(* Option parsing: excess properties and wrong types fail with the
   original valid-options wording. *)
let parse_options name valid value =
  match value with
  | None | Some Message.Null -> Ok []
  | Some (Message.Object fields) ->
      let invalid detail =
        Error
          (Printf.sprintf "%s() options are invalid (valid options: %s): %s"
             name (String.concat ", " valid) detail)
      in
      let rec go = function
        | [] -> Ok fields
        | (key, item) :: rest ->
            if not (List.mem key valid) then
              invalid ("unexpected property " ^ key)
            else if key = "retries" then
              match item with
              | Message.Int n when n >= 0 && n <= 3 -> go rest
              | _ -> invalid "retries must be an integer between 0 and 3"
            else if key = "schema" then go rest
            else
              match item with
              | Message.String _ -> go rest
              | _ -> invalid (key ^ " must be a string")
      in
      go fields
  | Some _ ->
      Error
        (Printf.sprintf "%s() options are invalid (valid options: %s): %s" name
           (String.concat ", " valid) "options must be an object")

let option_string fields name =
  match List.assoc_opt name fields with
  | Some (Message.String value) -> Some value
  | _ -> None

let option_retries fields =
  match List.assoc_opt "retries" fields with
  | Some (Message.Int n) -> n
  | _ -> 0

let option_output name fields =
  match List.assoc_opt "schema" fields with
  | None -> Ok None
  | Some schema -> (
      match compile_output schema with
      | Ok output -> Ok (Some output)
      | Error message -> Error (Printf.sprintf "%s(): %s" name message))

let parse_prompt name args valid =
  match args with
  | Message.String prompt :: rest when Codemode.trim prompt <> "" -> (
      let options = match rest with options :: _ -> Some options | [] -> None in
      match parse_options name valid options with
      | Ok fields -> Ok (prompt, fields)
      | Error message -> Error message)
  | _ ->
      Error
        (Printf.sprintf "%s(prompt, options?) needs a non-empty prompt string."
           name)

(* agent() argument parsing, shared by the plain handler and the
   durable phases (agents.ts parseAgent runs in start and wait). *)
let agent_input_of_args args =
  match
    parse_prompt "agent" args [ "agent"; "model"; "label"; "schema"; "retries" ]
  with
  | Error message -> Error message
  | Ok (prompt, fields) -> (
      match option_output "agent" fields with
      | Error message -> Error message
      | Ok output ->
          Ok
            {
              prompt;
              agent = option_string fields "agent";
              model = option_string fields "model";
              label = option_string fields "label";
              output;
              retries = option_retries fields;
            })

let agents_handler_of_ops ops =
  let stopped = ref None in
  let workers = Hashtbl.create 8 in
  let not_started kind =
    match !stopped with
    | Some message ->
        Some
          (Printf.sprintf
             "%s() was not started: an earlier call hit a limit (%s)." kind
             message)
    | None -> None
  in
  (* gateCall + runCall: retries for non-limit failures, a limit
     stops the run from starting more calls of either kind. *)
  let run kind retries call =
    match not_started kind with
    | Some message -> Error message
    | None ->
        let rec attempt remaining =
          match !stopped with
          | Some message ->
              Error
                (Printf.sprintf "an earlier call hit a limit (%s)" message)
          | None -> (
              match call () with
              | Ok value -> Ok value
              | Error error ->
                  if error.limit then (
                    if !stopped = None then stopped := Some error.message;
                    Error error.message)
                  else if remaining > 0 then attempt (remaining - 1)
                  else Error error.message)
        in
        attempt retries
  in
  let with_output output result =
    match (output, result) with
    | Some output, Ok value -> check_output output value
    | _, other -> other
  in
  {
    agent =
      (fun args ->
        match
          parse_prompt "agent" args
            [ "agent"; "model"; "label"; "schema"; "retries" ]
        with
        | Error message -> Error message
        | Ok (prompt, fields) -> (
            match option_output "agent" fields with
            | Error message -> Error message
            | Ok output ->
                let input =
                  {
                    prompt;
                    agent = option_string fields "agent";
                    model = option_string fields "model";
                    label = option_string fields "label";
                    output;
                    retries = option_retries fields;
                  }
                in
                with_output output
                  (run "agent" input.retries (fun () -> ops.agent_turn input))));
    llm =
      (fun args ->
        match
          parse_prompt "llm" args
            [ "model"; "system"; "label"; "schema"; "retries" ]
        with
        | Error message -> Error message
        | Ok (prompt, fields) -> (
            match option_output "llm" fields with
            | Error message -> Error message
            | Ok output ->
                let input =
                  {
                    prompt;
                    model = option_string fields "model";
                    system = option_string fields "system";
                    label = option_string fields "label";
                    output;
                    retries = option_retries fields;
                  }
                in
                with_output output
                  (run "llm" input.retries (fun () -> ops.llm_turn input))));
    agent_start =
      (fun args ->
        let options = match args with options :: _ -> Some options | [] -> None in
        match parse_options "agent.start" [ "agent"; "model"; "label" ] options with
        | Error message -> Error message
        | Ok fields -> (
            match not_started "agent" with
            | Some message -> Error message
            | None -> (
                let input =
                  {
                    agent = option_string fields "agent";
                    model = option_string fields "model";
                    label = option_string fields "label";
                  }
                in
                match ops.start_worker input with
                | Error error ->
                    if error.limit && !stopped = None then
                      stopped := Some error.message;
                    Error error.message
                | Ok (id, worker) ->
                    Hashtbl.replace workers id (worker, ref false);
                    Ok (Message.Object [ ("id", Message.String id) ]))));
    worker =
      (fun op args ->
        let id =
          match args with
          | Message.String id :: _ -> id
          | _ -> ""
        in
        match Hashtbl.find_opt workers id with
        | None -> Error (Printf.sprintf "Worker %s is closed." id)
        | Some (worker, closed) -> (
            match op with
            | "ask" ->
                if !closed then
                  Error (Printf.sprintf "Worker %s is closed." id)
                else
                  let rest = match args with _ :: rest -> rest | [] -> [] in
                  (match
                     parse_prompt "handle.ask" rest [ "schema"; "retries" ]
                   with
                  | Error message -> Error message
                  | Ok (message, fields) -> (
                      match option_output "handle.ask" fields with
                      | Error message -> Error message
                      | Ok output ->
                          let input =
                            {
                              message;
                              output;
                              retries = option_retries fields;
                            }
                          in
                          with_output output
                            (run "agent" input.retries (fun () ->
                                 worker.ask input))))
            | "jobs" -> (
                match worker.jobs () with
                | Ok value -> Ok value
                | Error error -> Error error.message)
            | "stop" -> (
                match worker.stop () with
                | Ok value -> Ok value
                | Error error -> Error error.message)
            | "close" ->
                if not !closed then (
                  closed := true;
                  worker.close ());
                Ok Message.Null
            | _ -> Error ("unknown worker operation " ^ op)));
  }


(* ---------- job notice surface (copied semantics) ---------- *)

type job_info = { id : string; session_id : string; started_at : float }

let jobs_ref : job_info list ref = ref []

let running_jobs session_id =
  List.filter (fun (job : job_info) -> job.session_id = session_id) !jobs_ref
  |> List.sort (fun (a : job_info) b -> compare a.started_at b.started_at)

let notice ~id ~status ?output ?error () =
  let state = if status = "running" then "cancelled" else status in
  let body =
    if status = "running" then "Interrupted by server restart."
    else
      match (output, error) with
      | Some output, _ -> output
      | None, Some error -> error
      | None, None -> state
  in
  ( "Script",
    Printf.sprintf
      "<background-result kind=\"codemode\" id=\"%s\" state=\"%s\">\n%s\n</background-result>"
      id state body,
    Message.Object
      [
        ("source", Message.String "codemode");
        ("jobID", Message.String id);
        ("state", Message.String state);
      ] )

let starts_with s prefix =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

let notice_id run_id =
  let stripped =
    if starts_with run_id "cmr_" then
      String.sub run_id 4 (String.length run_id - 4)
    else if starts_with run_id "cm_" then
      String.sub run_id 3 (String.length run_id - 3)
    else run_id
  in
  "msg_" ^ stripped
