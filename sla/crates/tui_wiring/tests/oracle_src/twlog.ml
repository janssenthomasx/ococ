(* Scripted host-face infrastructure for the tui_wiring oracle:
   every dependency stub logs its call (name + arguments) and
   pulls scripted results from named queues. The SLA harness
   mirrors the same queues and log format over its world table,
   so the differential compares the wiring decisions (which
   calls, in which order, with which arguments) exactly. *)

let entries : string list ref = ref []
let queues : (string, string list ref) Hashtbl.t = Hashtbl.create 32
let counters : (string, int ref) Hashtbl.t = Hashtbl.create 32
let flags : (string, bool ref) Hashtbl.t = Hashtbl.create 32
let strings : (string, string ref) Hashtbl.t = Hashtbl.create 32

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

let set_queue name items =
  Hashtbl.replace queues name (ref items)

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

let counter name =
  match Hashtbl.find_opt counters name with
  | Some c -> c
  | None ->
      let c = ref 0 in
      Hashtbl.replace counters name c;
      c

let next_id name =
  let c = counter name in
  incr c;
  !c

let set_counter name value = (counter name) := value
let get_counter name = !(counter name)

let flag name =
  match Hashtbl.find_opt flags name with
  | Some f -> f
  | None ->
      let f = ref false in
      Hashtbl.replace flags name f;
      f

let set_flag name value = (flag name) := value
let get_flag name = !(flag name)

let string_slot name =
  match Hashtbl.find_opt strings name with
  | Some s -> s
  | None ->
      let s = ref "" in
      Hashtbl.replace strings name s;
      s

let set_string name value = (string_slot name) := value
let get_string name = !(string_slot name)

let reset () =
  entries := [];
  Hashtbl.clear queues;
  Hashtbl.clear counters;
  Hashtbl.clear flags;
  Hashtbl.clear strings

(* split a script entry on '|' (test strings avoid '|') *)
let fields s = String.split_on_char '|' s

let field s i =
  match List.nth_opt (fields s) i with Some v -> v | None -> ""

let opt_s = function Some s -> esc s | None -> "-"
let bool_s b = if b then "1" else "0"
let int_opt_s = function Some i -> string_of_int i | None -> "-"
let float_bits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let list_s items = String.concat "," (List.map esc items)
