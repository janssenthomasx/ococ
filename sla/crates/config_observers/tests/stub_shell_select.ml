type t = {
  mutable shell : string option;
  mutable transforms : (string option ref -> unit) list;
  on_updated : unit -> unit;
}

let create ?(on_updated = fun () -> ()) () =
  { shell = None; transforms = []; on_updated }

let reload t =
  let before = t.shell in
  let editor = ref None in
  List.iter (fun transform -> transform editor) t.transforms;
  t.shell <- !editor;
  if t.shell <> before then t.on_updated ()

let transform t editor =
  t.transforms <-
    t.transforms @ [ (fun cell -> editor (fun shell -> cell := Some shell)) ];
  reload t
