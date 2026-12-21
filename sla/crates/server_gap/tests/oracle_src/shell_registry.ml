(* Face: Shell_registry scripted (real info/output shapes). *)
let directory_name = "shell"
type info = { id : string; mutable status : string; command : string; cwd : string; shell : string; file : string; mutable pid : int option; mutable exit : int option; mutable signal : string option; mutable killed : string option; metadata : Json.t; started : int; mutable completed : int option; mutable output : string }
let info_json info =
  Json.Object
    ([ ("id", Json.String info.id); ("status", Json.String info.status); ("command", Json.String info.command); ("cwd", Json.String info.cwd); ("shell", Json.String info.shell); ("file", Json.String info.file) ]
     @ (match info.pid with Some pid -> [ ("pid", Json.Number (string_of_int pid)) ] | None -> [])
     @ (match info.exit with Some exit -> [ ("exit", Json.Number (string_of_int exit)) ] | None -> [])
     @ (match info.signal with Some signal -> [ ("signal", Json.String signal) ] | None -> [])
     @ [ ("metadata", info.metadata);
         ("time", Json.Object ([ ("started", Json.Number (string_of_int info.started)) ] @ (match info.completed with Some completed -> [ ("completed", Json.Number (string_of_int completed)) ] | None -> []))) ])
type create_input = { command : string; cwd : string option; timeout_ms : int option; metadata : Json.t }
type registry = { mutable runs : info list; mutable next_id : int; output_dir : string; directory : string; on_event : string -> Json.t -> unit }
let make ?(on_event = fun _ _ -> ()) ~output_dir ~directory () = { runs = []; next_id = 1; output_dir; directory; on_event }
let poll _registry = ()
let list registry = registry.runs
let get registry id = List.find_opt (fun i -> i.id = id) registry.runs
let create ?shell ?env:_ registry input =
  let cwd = match input.cwd with Some cwd when cwd <> "" -> if Filename.is_relative cwd then Filename.concat registry.directory cwd else cwd | _ -> registry.directory in
  let id = "sh_" ^ string_of_int registry.next_id in
  registry.next_id <- registry.next_id + 1;
  let info = { id; status = "running"; command = input.command; cwd; shell = Option.value shell ~default:"/bin/sh"; file = Filename.concat registry.output_dir (id ^ ".out"); pid = Some (2000 + registry.next_id); exit = None; signal = None; killed = None; metadata = input.metadata; started = 0; completed = None; output = "" } in
  registry.runs <- registry.runs @ [ info ];
  Ok info
let output registry id ~cursor ~limit =
  match get registry id with
  | None -> None
  | Some info ->
      let cursor = Option.value cursor ~default:0 in
      let limit = Option.value limit ~default:65536 in
      let contents = info.output in
      let size = String.length contents in
      if cursor >= size then
        Some (Json.Object [ ("output", Json.String ""); ("cursor", Json.Number (string_of_int size)); ("size", Json.Number (string_of_int size)); ("truncated", Json.Bool false) ])
      else if limit <= 0 then
        Some (Json.Object [ ("output", Json.String ""); ("cursor", Json.Number (string_of_int (max 0 cursor))); ("size", Json.Number (string_of_int size)); ("truncated", Json.Bool false) ])
      else
        let start = max 0 cursor in
        let rec first i = if i < size && Char.code contents.[i] land 0xc0 = 0x80 then first (i + 1) else i in
        let from = first start in
        let raw_end = min size (from + limit) in
        let rec last i = if i > from && i < size && Char.code contents.[i] land 0xc0 = 0x80 then last (i - 1) else i in
        let upto = if raw_end < size then last raw_end else raw_end in
        let upto = if upto <= from then raw_end else upto in
        Some (Json.Object [ ("output", Json.String (String.sub contents from (upto - from))); ("cursor", Json.Number (string_of_int upto)); ("size", Json.Number (string_of_int size)); ("truncated", Json.Bool false) ])
let remove registry id =
  if List.exists (fun i -> i.id = id) registry.runs then begin
    registry.runs <- List.filter (fun i -> i.id <> id) registry.runs; true
  end else false
let cleanup _registry = ()
