(* Transform-face extract of lib/tool_output.ml for the
   config_wire differential oracle: limits, create/reload/
   transform/configure (lines 7-10, 55-85), verbatim.
   cleanup is the retention sweep seam: over the empty data
   directory the differential uses, the original sweep also
   removes nothing and returns 0 retained files. *)
let max_lines = 2_000
let max_bytes = 50 * 1024
let directory_name = "tool-output"

type limits = { mutable max_lines : int; mutable max_bytes : int }

type t = {
  directory : string;
  limits : limits;
  mutable transforms : (limits -> unit) list;
  wake : unit -> unit;
}

let create ~data ?(wake = fun () -> ()) () =
  {
    directory = Filename.concat data directory_name;
    limits = { max_lines; max_bytes };
    transforms = [];
    wake;
  }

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

let cleanup ?(now = Unix.gettimeofday ()) t =
  ignore now;
  ignore t;
  0
