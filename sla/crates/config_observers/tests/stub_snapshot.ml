type t = {
  vcs_git : bool;
  local : bool;
  mutable enabled : bool;
  mutable transforms : (bool ref -> unit) list;
}

let create ~vcs_git ?(local = true) () =
  { vcs_git; local; enabled = true; transforms = [] }

let reload t =
  let editor = ref true in
  List.iter (fun transform -> transform editor) t.transforms;
  t.enabled <- !editor

let transform t editor =
  t.transforms <- t.transforms @ [ (fun cell -> editor (fun v -> cell := v)) ];
  reload t

let enabled t = t.local && t.vcs_git && t.enabled
