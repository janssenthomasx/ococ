(* Transform-face extract of lib/shell_select.ml for the
   config_wire differential oracle: the service state and
   create/reload/transform (lines 230-250), verbatim apart
   from the resolve/list faces Config_wire never calls. *)
type t = {
  mutable shell : string option;
  mutable transforms : (string option ref -> unit) list;
  bin : string option;
  options_gitbash : string option;
  on_updated : unit -> unit;
}

let create ?bin ?options_gitbash ?(on_updated = fun () -> ()) () =
  { shell = None; transforms = []; bin; options_gitbash; on_updated }

let reload t =
  let before = t.shell in
  let editor = ref None in
  List.iter (fun transform -> transform editor) t.transforms;
  t.shell <- !editor;
  if t.shell <> before then t.on_updated ()

let transform t editor =
  t.transforms <- t.transforms @ [ (fun cell -> editor (fun shell -> cell := Some shell)) ];
  reload t
