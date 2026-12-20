(* Project_id stub: resolve is scripted by a checkout -> id table
   (the real resolve derives the id from the checkout's git remote /
   root commit; the wire only consumes the resulting id). *)

let table : (string * string) list ref = ref []

let resolve checkout =
  match List.assoc_opt checkout !table with
  | Some id -> id
  | None -> checkout
