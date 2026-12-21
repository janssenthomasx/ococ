(* Shared scripted-host log for the generate_ops oracle stubs.
   Every injected face (http, sleep, background jobs, decision /
   embedding / video-generation scripts, configure) appends one
   rendered line here; the oracle drains it after each case and
   the SLA harness mirrors the same lines from its world log. *)
let log : string list ref = ref []
let add line = log := !log @ [ line ]
let drain () =
  let lines = !log in
  log := [];
  lines
let escape s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\\' -> Buffer.add_string buf "\\\\"
      | c when Char.code c >= 32 && Char.code c < 127 -> Buffer.add_char buf c
      | c -> Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c)))
    s;
  Buffer.contents buf
let opt = function None -> "-" | Some v -> v
let opt_int = function None -> "-" | Some v -> string_of_int v
let pairs ps =
  String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ escape v) ps)
