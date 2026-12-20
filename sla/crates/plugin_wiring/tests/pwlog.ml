(* Shared canonical log for the plugin_wiring differential:
   stub modules append host-visible events here; the oracle
   driver prints slices since a mark, mirroring the SLA
   harness log. *)

let lines : string list ref = ref []

let add line = lines := !lines @ [ line ]

let mark () = List.length !lines

let since mark =
  let rec drop n = function
    | [] -> []
    | _ :: rest when n > 0 -> drop (n - 1) rest
    | list -> list
  in
  drop mark !lines
