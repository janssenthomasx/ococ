(* Scripted host-face infrastructure for the runner_routing
   differential: dependency stubs log their call (name +
   arguments) and pull scripted results from named queues; the
   SLA world mirrors the same queues, log format, env table,
   filesystem table and clock, so the differential compares the
   routing decisions exactly. *)

let entries : string list ref = ref []
let queues : (string, string list ref) Hashtbl.t = Hashtbl.create 64
let env_table : (string * string) list ref = ref []
let fs_table : (string * string) list ref = ref []
let clock : string ref = ref "20261221072839"

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let add s = entries := s :: !entries
let logf fmt = Printf.ksprintf add fmt
let dump () = List.rev !entries
let clear () = entries := []

let set_queue name items = Hashtbl.replace queues name (ref items)

let push_queue name item =
  match Hashtbl.find_opt queues name with
  | Some q -> q := !q @ [ item ]
  | None -> Hashtbl.replace queues name (ref [ item ])

let pop name =
  match Hashtbl.find_opt queues name with
  | Some q -> (
      match !q with
      | item :: rest ->
          q := rest;
          Some item
      | [] -> None)
  | None -> None

let pop_or name default =
  match pop name with Some item -> item | None -> default

let peek_len name =
  match Hashtbl.find_opt queues name with
  | Some q -> List.length !q
  | None -> 0

let queue_names () =
  Hashtbl.fold (fun name _ acc -> name :: acc) queues []
  |> List.sort String.compare

let set_env name value =
  env_table :=
    (name, value) :: List.filter (fun (n, _) -> n <> name) !env_table

let getenv name = List.assoc_opt name !env_table

let set_fs path content =
  fs_table :=
    (path, content) :: List.filter (fun (p, _) -> p <> path) !fs_table

let fs_exists path = List.mem_assoc path !fs_table
let fs_read path = List.assoc_opt path !fs_table
let set_clock value = clock := value
let now_stamp () = !clock

let reset () =
  entries := [];
  Hashtbl.clear queues;
  env_table := [];
  fs_table := [];
  clock := "20261221072839"

(* split a script entry on '|' (test strings avoid '|') *)
let fields s = String.split_on_char '|' s

let field s i =
  match List.nth_opt (fields s) i with Some v -> v | None -> ""

let opt_s = function Some s -> esc s | None -> "-"
let bool_s b = if b then "1" else "0"
let int_opt_s = function Some i -> string_of_int i | None -> "-"

let bool_opt_s = function
  | Some b -> if b then "1" else "0"
  | None -> "-"

let float_bits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let float_opt_s = function
  | Some f -> float_bits f
  | None -> "-"

let list_s items = String.concat "," (List.map esc items)

let pairs_s pairs =
  String.concat ","
    (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) pairs)

let starts_with prefix value =
  String.length value >= String.length prefix
  && String.sub value 0 (String.length prefix) = prefix

let drop_prefix prefix value =
  String.sub value (String.length prefix)
    (String.length value - String.length prefix)

let int_of_string_default default s =
  match int_of_string_opt s with Some i -> i | None -> default

(* Canonical Message.json rendering shared with the SLA side:
   float payloads render as f64 bits. *)
let rec json_s = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> string_of_int i
  | Message.Float f -> "f:" ^ float_bits f
  | Message.String s -> "\"" ^ esc s ^ "\""
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_s items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ json_s v) fields)
      ^ "}"

let json_opt_s = function Some j -> json_s j | None -> "-"

(* Canonical Json.t rendering: Number keeps its raw text. *)
let rec j_s = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number raw -> "n:" ^ raw
  | Json.String s -> "\"" ^ esc s ^ "\""
  | Json.Array items -> "[" ^ String.concat "," (List.map j_s items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ j_s v) fields)
      ^ "}"

let j_opt_s = function Some j -> j_s j | None -> "-"

(* Json.t -> Message.json, the Runner_provider conversion. *)
let rec message_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool value -> Message.Bool value
  | Json.Number text -> (
      match int_of_string_opt text with
      | Some value -> Message.Int value
      | None -> (
          match float_of_string_opt text with
          | Some value -> Message.Float value
          | None -> Message.String text))
  | Json.String value -> Message.String value
  | Json.Array values -> Message.Array (List.map message_of_json values)
  | Json.Object fields ->
      Message.Object
        (List.map (fun (name, value) -> (name, message_of_json value)) fields)

let parse_message_json text =
  match Json.parse text with
  | Ok json -> Some (message_of_json json)
  | Error _ -> None

(* Scripted provider body: queue item is JSON text for the
   body, "fail:<message>" raises Failure, empty queue yields
   the deterministic default object. *)
let scripted_body queue default =
  match pop queue with
  | None -> default
  | Some item when starts_with "fail:" item ->
      failwith (drop_prefix "fail:" item)
  | Some item -> (
      match parse_message_json item with
      | Some body -> body
      | None -> default)

let default_body name model =
  Message.Object
    [
      ("provider_body", Message.String name);
      ("model", Message.String model);
      ("stream", Message.Bool false);
      ("messages", Message.Array []);
    ]

