(* Command service (core/src/command.ts): transform-registered
   callback commands; later definitions replace earlier ones in
   place; execution errors surface as ExecutionError with the
   callback's message and no stack trace. *)

type invocation = {
  session_id : string;
  prompt_text : string;
  prompt_files : string list;
  delivery : string;
}

type definition = {
  name : string;
  description : string option;
  execute : invocation -> (unit, string) result;
}

type info = { name : string; description : string option }

type error =
  | Not_found of { command : string; message : string }
  | Execution of { command : string; message : string }

let error_tag = function
  | Not_found _ -> "Command.NotFoundError"
  | Execution _ -> "Command.ExecutionError"

let error_message = function
  | Not_found { message; _ } -> message
  | Execution { message; _ } -> message

type editor = { add : definition -> unit }
type t = { mutable definitions : definition list }


let create () = { definitions = [] }

let transform (service : t) callback =
  let editor =
    {
      add =
        (fun definition ->
          if
            List.exists
              (fun (existing : definition) -> existing.name = definition.name)
              service.definitions
          then
            service.definitions <-
              List.map
                (fun (existing : definition) ->
                  if existing.name = definition.name then definition
                  else existing)
                service.definitions
          else service.definitions <- service.definitions @ [ definition ]);
    }
  in
  callback editor

let info_of (definition : definition) : info =
  { name = definition.name; description = definition.description }

let get (service : t) name =
  List.find_opt (fun (d : definition) -> d.name = name) service.definitions
  |> Option.map info_of

let list (service : t) = List.map info_of service.definitions

let execute (service : t) ~name invocation =
  match List.find_opt (fun (d : definition) -> d.name = name) service.definitions with
  | None ->
      Error (Not_found { command = name; message = "Command not found: " ^ name })
  | Some definition -> (
      match definition.execute invocation with
      | Ok () -> Ok ()
      | Error message -> Error (Execution { command = name; message }))
