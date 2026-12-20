type limits = { mutable max_lines : int; mutable max_bytes : int }

type t = { limits : limits; mutable transforms : (limits -> unit) list }

let max_lines = 2_000
let max_bytes = 50 * 1024
let create () = { limits = { max_lines; max_bytes }; transforms = [] }

let reload t =
  t.limits.max_lines <- max_lines;
  t.limits.max_bytes <- max_bytes;
  List.iter (fun editor -> editor t.limits) t.transforms

let transform t editor =
  t.transforms <- t.transforms @ [ editor ];
  reload t

let configure ?max_lines ?max_bytes limits =
  Option.iter (fun value -> limits.max_lines <- value) max_lines;
  Option.iter (fun value -> limits.max_bytes <- value) max_bytes
