(* Transform-face extract of lib/snapshot.ml for the
   config_wire differential oracle: the service record and
   create/reload/transform/enabled (lines 11-48), verbatim. *)
type t = {
  directory : string;
  project_directory : string;
  data : string;
  project_id : string;
  vcs_git : bool;
  local : bool;
  mutable enabled : bool;
  mutable transforms : (bool ref -> unit) list;
  mutable discovered : (string * string * string) option option;
}

let create ~directory ~project_directory ~data ~project_id ~vcs_git
    ?(local = true) () =
  {
    directory;
    project_directory;
    data;
    project_id;
    vcs_git;
    local;
    enabled = true;
    transforms = [];
    discovered = None;
  }

let reload t =
  let editor = ref true in
  List.iter (fun transform -> transform editor) t.transforms;
  t.enabled <- !editor

let transform t editor =
  t.transforms <- t.transforms @ [ (fun cell -> editor (fun v -> cell := v)) ];
  reload t

let enabled t = t.local && t.vcs_git && t.enabled
