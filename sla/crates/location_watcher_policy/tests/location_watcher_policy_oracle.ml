(* Differential oracle for the location_watcher_policy crate:
   the identical scenario script against the OCaml original
   (lib/location_watcher_policy.ml over Plugin_transform.State). *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let pats_canon pats = "[" ^ String.concat "," (List.map esc pats) ^ "]"

type world = {
  policy : Location_watcher_policy.t;
  mutable observed : string list;
  mutable notes : string list;
  mutable reentered : bool;
  mutable disposers : (int * (unit -> unit)) list;
}

let new_world () =
  {
    policy = Location_watcher_policy.create ();
    observed = [];
    notes = [];
    reentered = false;
    disposers = [];
  }

let trace w tag =
  Printf.printf "%s current=%s observed=[%s] notes=[%s]\n" tag
    (pats_canon (Location_watcher_policy.current w.policy))
    (String.concat ";" (List.rev w.observed))
    (String.concat ";" (List.rev w.notes))

let observe w id =
  let listener =
    match id with
    | 1 ->
        fun ignore ->
          w.notes <-
            (if Location_watcher_policy.current w.policy = ignore then
               "assert-ok"
             else "assert-FAIL")
            :: w.notes;
          w.observed <- pats_canon ignore :: w.observed
    | 2 ->
        fun _ ->
          if not w.reentered then begin
            w.reentered <- true;
            let _dispose =
              Location_watcher_policy.transform w.policy (fun editor ->
                  editor.Location_watcher_policy.add [ ".git" ])
            in
            w.notes <-
              (if
                 Location_watcher_policy.current w.policy
                 = [ "node_modules"; ".git" ]
               then "reenter-ok"
               else "reenter-FAIL")
              :: w.notes
          end
    | _ -> fun _ -> ()
  in
  let dispose = Location_watcher_policy.observe w.policy listener in
  w.disposers <- (100 + id, dispose) :: w.disposers

let transform w id =
  let dispose =
    Location_watcher_policy.transform w.policy (fun editor ->
        match id with
        | 1 -> editor.Location_watcher_policy.add [ "node_modules" ]
        | 2 -> editor.Location_watcher_policy.add [ ".git" ]
        | 3 ->
            if editor.Location_watcher_policy.list () = [] then
              editor.Location_watcher_policy.add [ "dist" ]
            else editor.Location_watcher_policy.add [ "build" ]
        | 4 ->
            editor.Location_watcher_policy.add [ "x" ];
            (match List.assoc_opt 1 w.disposers with
             | Some dispose -> dispose ()
             | None -> ())
        | 5 -> editor.Location_watcher_policy.add [ "y" ]
        | 7 -> editor.Location_watcher_policy.add [ "a"; "b" ]
        | _ -> ())
  in
  w.disposers <- (id, dispose) :: w.disposers

let dispose_transform w id =
  match List.assoc_opt id w.disposers with
  | Some dispose -> dispose ()
  | None -> ()

let dispose_listener w id =
  match List.assoc_opt (100 + id) w.disposers with
  | Some dispose -> dispose ()
  | None -> ()

let scenario1 () =
  let w = new_world () in
  observe w 1;
  Plugin_transform.State.batch (fun () ->
      transform w 1;
      trace w "S1a";
      transform w 2;
      trace w "S1b";
      dispose_transform w 2;
      trace w "S1c");
  trace w "S1d"

let scenario2 () =
  let w = new_world () in
  observe w 2;
  observe w 1;
  transform w 1;
  trace w "S2"

let scenario3 () =
  let w = new_world () in
  observe w 1;
  transform w 1;
  dispose_listener w 1;
  transform w 2;
  trace w "S3"

let scenario4 () =
  let w = new_world () in
  observe w 1;
  Location_watcher_policy.reload w.policy;
  trace w "S4"

let scenario5 () =
  let w = new_world () in
  observe w 1;
  transform w 1;
  dispose_transform w 1;
  dispose_transform w 1;
  trace w "S5"

let scenario6 () =
  let w = new_world () in
  observe w 1;
  transform w 3;
  transform w 7;
  transform w 3;
  trace w "S6"

let scenario7 () =
  let w = new_world () in
  observe w 1;
  transform w 1;
  transform w 4;
  trace w "S7"

let scenario8 () =
  let w = new_world () in
  trace w "S8a";
  observe w 1;
  Plugin_transform.State.batch (fun () ->
      Plugin_transform.State.batch (fun () -> transform w 1);
      trace w "S8b");
  trace w "S8c"

let scenario9 () =
  let w = new_world () in
  observe w 1;
  Plugin_transform.State.shutdown (fun () -> transform w 1);
  transform w 2;
  trace w "S9"

let () =
  scenario1 ();
  scenario2 ();
  scenario3 ();
  scenario4 ();
  scenario5 ();
  scenario6 ();
  scenario7 ();
  scenario8 ();
  scenario9 ()
