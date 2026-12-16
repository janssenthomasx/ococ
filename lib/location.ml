(* location.ts: a bound location resolves its project and vcs
   through Project.resolve. A remote workspace location does not
   probe host git metadata: the project is the directory itself
   and there is no vcs. Local non-directory paths are not
   persisted as project rows. *)

type vcs = { type_ : string; store : string }

type project = { id : string; directory : string; canonical : string }

type resolved_project = { project : project; vcs : vcs option }

type ref_ = { directory : string; workspace_id : string option }

type t = {
  directory : string;
  workspace_id : string option;
  project : project;
  vcs : vcs option;
}

let is_dir path =
  try (Unix.stat path).Unix.st_kind = Unix.S_DIR
  with Unix.Unix_error _ -> false

let bind ~host_available ~resolve (ref_ : ref_) : t =
  let local = ref_.workspace_id = None && host_available in
  let persist =
    ref_.workspace_id <> None || (local && is_dir ref_.directory)
  in
  let resolved : resolved_project =
    resolve ref_.directory ~persist ~local
  in
  {
    directory = ref_.directory;
    workspace_id = ref_.workspace_id;
    project = resolved.project;
    vcs = resolved.vcs;
  }

(* Project.resolve for a remote workspace: no host probing. *)
let resolve_remote directory ~persist:_ ~local:_ =
  {
    project =
      { id = "global"; directory; canonical = directory };
    vcs = None;
  }
