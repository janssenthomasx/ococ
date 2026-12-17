(* Built-in instructions aligned with opencode
   packages/core/src/instructions/builtins.ts
   (InstructionBuiltIns): core/date and core/environment. *)

type cwd = { path : string; machine : string option }

type local = {
  directory : string;
  project_directory : string;
  git : bool;
  platform : string;
  temporary : string;
}

type entry = {
  key : string;
  value : string;
  initial : string;
  changed : string -> string;
}

let box lines = String.concat "\n" ("<env>" :: lines @ [ "</env>" ])

let prefer_temporary path =
  Printf.sprintf
    "  Prefer %s over generic system temporary directories such as \
     /tmp; it is pre-created and approved for external access."
    path

(* A cwd on a paired machine is a different computer, so this
   server's workspace, repository and platform are left out rather
   than claimed for it. *)
let local_box local =
  box
    [
      "  Working directory: " ^ local.directory;
      "  Workspace root folder: " ^ local.project_directory;
      "  Is directory a git repo: " ^ if local.git then "yes" else "no";
      "  Platform: " ^ local.platform;
      prefer_temporary local.temporary;
    ]

let environment cwd local =
  match cwd with
  | None -> local_box local
  | Some { machine = None; path } when path = local.directory ->
      local_box local
  | Some { machine = Some machine; path } ->
      box
        [
          "  Working directory: " ^ path;
          "  Machine: " ^ machine;
          Printf.sprintf
            "  Commands and relative paths run on %s, not on this \
             server."
            machine;
        ]
  | Some { machine = None; path } ->
      box
        [
          "  Working directory: " ^ path;
          "  Platform: " ^ local.platform;
          prefer_temporary local.temporary;
        ]

let weekdays = [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |]

let months =
  [|
    "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep";
    "Oct"; "Nov"; "Dec";
  |]

(* JS Date.toDateString: "Wed Jun 03 2026" in host-local time. *)
let date_string time =
  let tm = Unix.localtime time in
  Printf.sprintf "%s %s %02d %04d" weekdays.(tm.Unix.tm_wday)
    months.(tm.Unix.tm_mon) tm.Unix.tm_mday (tm.Unix.tm_year + 1900)

let load ?cwd ~now local =
  let date = date_string now in
  let env = environment cwd local in
  [
    {
      key = "core/date";
      value = date;
      initial = "Today's date: " ^ date;
      changed = (fun date -> "Today's date is now: " ^ date);
    };
    {
      key = "core/environment";
      value = env;
      initial =
        "Here is some useful information about the environment you \
         are running in:\n"
        ^ env;
      changed =
        (fun env -> "The environment you are running in is now:\n" ^ env);
    };
  ]

(* Instructions initial render: entries joined by a blank line. *)
let render_initial entries =
  String.concat "\n\n" (List.map (fun entry -> entry.initial) entries)

(* Instructions update render against a previous load: only entries
   whose value changed, rendered with their changed form. *)
let render_update ~previous entries =
  let changed =
    List.filter_map
      (fun entry ->
        match
          List.find_opt (fun old -> old.key = entry.key) previous
        with
        | Some old when old.value = entry.value -> None
        | _ -> Some (entry.changed entry.value))
      entries
  in
  (changed <> [], String.concat "\n\n" changed)
