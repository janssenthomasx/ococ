(* Oracle stub for Shell_registry: scripted create/get; output
   slicing copied from lib/shell_registry.ml over scripted file
   contents. *)

type info = {
  id : string;
  mutable status : string;
  command : string;
  cwd : string;
  shell : string;
  file : string;
  mutable pid : int option;
  mutable exit : int option;
  mutable signal : string option;
  mutable killed : string option;
  metadata : Json.t;
  started : int;
  mutable completed : int option;
}

let info_json info =
  Json.Object
    ([
       ("id", Json.String info.id);
       ("status", Json.String info.status);
       ("command", Json.String info.command);
       ("cwd", Json.String info.cwd);
       ("shell", Json.String info.shell);
       ("file", Json.String info.file);
     ]
    @ (match info.pid with
       | Some pid -> [ ("pid", Json.Number (string_of_int pid)) ]
       | None -> [])
    @ (match info.exit with
       | Some exit -> [ ("exit", Json.Number (string_of_int exit)) ]
       | None -> [])
    @ (match info.signal with
       | Some signal -> [ ("signal", Json.String signal) ]
       | None -> [])
    @ [
        ("metadata", info.metadata);
        ( "time",
          Json.Object
            ([
               ("started", Json.Number (string_of_int info.started));
             ]
            @
            match info.completed with
            | Some completed ->
                [ ("completed", Json.Number (string_of_int completed)) ]
            | None -> []) );
      ])

type registry = { mutable current : info option }

let make ?on_event:_ ~output_dir:_ ~directory:_ () = { current = None }

let directory_name = "shell"

type create_input = {
  command : string;
  cwd : string option;
  timeout_ms : int option;
  metadata : Json.t;
}

let script_create_error : string option ref = ref None
let script_created : info option ref = ref None
let script_terminal : info option ref = ref None
let script_get_missing : bool ref = ref false
let script_output_missing : bool ref = ref false
let script_output_text : string ref = ref ""

let create ?shell:_ ?env:_ registry _input =
  match !script_create_error with
  | Some message -> Error message
  | None -> (
      match !script_created with
      | Some info ->
          registry.current <- Some info;
          Ok info
      | None -> Error "no scripted shell")

let get registry _id =
  if !script_get_missing then None
  else
    match !script_terminal with
    | Some _ as terminal -> terminal
    | None -> registry.current

let list registry =
  match registry.current with
  | Some info when info.status = "running" -> [ info ]
  | _ -> []

let output registry _id ~cursor ~limit =
  if !script_output_missing || registry.current = None then None
  else
    let cursor = Option.value cursor ~default:0 in
    let limit = Option.value limit ~default:65536 in
    let contents = !script_output_text in
    let size = String.length contents in
    if cursor >= size then
      Some
        (Json.Object
           [
             ("output", Json.String "");
             ("cursor", Json.Number (string_of_int size));
             ("size", Json.Number (string_of_int size));
             ("truncated", Json.Bool false);
           ])
    else if limit <= 0 then
      Some
        (Json.Object
           [
             ("output", Json.String "");
             ("cursor", Json.Number (string_of_int (max 0 cursor)));
             ("size", Json.Number (string_of_int size));
             ("truncated", Json.Bool false);
           ])
    else
      let start = max 0 cursor in
      let rec first i =
        if i < size && Char.code contents.[i] land 0xc0 = 0x80 then
          first (i + 1)
        else i
      in
      let from = first start in
      let raw_end = min size (from + limit) in
      let rec last i =
        if i > from && i < size && Char.code contents.[i] land 0xc0 = 0x80
        then last (i - 1)
        else i
      in
      let upto = if raw_end < size then last raw_end else raw_end in
      let upto = if upto <= from then raw_end else upto in
      Some
        (Json.Object
           [
             ( "output",
               Json.String (String.sub contents from (upto - from)) );
             ("cursor", Json.Number (string_of_int upto));
             ("size", Json.Number (string_of_int size));
             ("truncated", Json.Bool false);
           ])

let poll _registry = ()
let stop _registry _id _reason = ()
let set_timeout _registry _id _duration_ms = ()
let release _registry _id = ()
let remove _registry _id = ()
let cleanup _registry = ()
