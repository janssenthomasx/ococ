(* Differential stub for lib/worktree.ml: verbatim dialog surface
   (types, normalize_path/contains, dialog_options) that
   lib/tui_screens.ml consumes. *)

type directory_entry = { directory : string; strategy : string option }

type session_binding = {
  session_id : string;
  parent_id : string option;
  project_id : string;
  directory : string;
  workspace_id : string option;
  subpath : string option;
}

let normalize_path value =
  let value =
    String.map (fun c -> if c = '\\' then '/' else c) value
  in
  String.split_on_char '/' value
  |> List.fold_left
       (fun result segment ->
         if segment = "" || segment = "." then result
         else if segment = ".." then
           match String.rindex_opt result '/' with
           | Some index -> String.sub result 0 index
           | None -> ""
         else result ^ "/" ^ segment)
       ""


type selection =
  | Directory of { directory : string; subdirectory : bool }
  | New of string

type dialog_option = {
  title : string;
  title_view : string option;
  deleting : bool;
  removing : bool;
  value : selection;
  category : string; (* "Current" | "Other" *)
}

let dialog_title = "Worktrees"
let dialog_empty_loading = "Loading worktrees…"
let dialog_empty_none = "No worktrees available"
let dialog_no_match = "No worktrees found"
let dialog_error_title = "Could not load worktrees"
let dialog_error_hint = "Close and reopen Worktrees to try again."

(* keybind.ts dialog.move_session.* *)
let dialog_actions ~in_session =
  (if in_session then [ ("dialog.move_session.move", "move", "ctrl+m") ] else [])
  @ [
      ("dialog.move_session.new", "new", "ctrl+a");
      ("dialog.move_session.delete", "delete", "ctrl+d");
      ("dialog.move_session.refresh", "refresh", "ctrl+r");
    ]

let dialog_height ~terminal_height =
  max 8 (min 16 (terminal_height - terminal_height / 4 - 2))

let contains ~root ~directory =
  if root = directory then true
  else
    let root = normalize_path root and directory = normalize_path directory in
    String.length directory > String.length root
    && String.sub directory 0 (String.length root + 1) = root ^ "/"

let abbreviate_home ~home path =
  if path = home then "~"
  else if
    String.length path > String.length home
    && String.sub path 0 (String.length home + 1) = home ^ "/"
  then
    "~" ^ String.sub path (String.length home) (String.length path - String.length home)
  else path

let dialog_options ~(roots : directory_entry list) ~current_directory ~(sessions : session_binding list) ~project_id ~home
    ~to_delete ~removing ~delete_shortcut =
  let current_root =
    match current_directory with
    | None -> None
    | Some directory ->
        roots
        |> List.filter (fun (root : directory_entry) -> contains ~root:root.directory ~directory)
        |> List.sort (fun (a : directory_entry) (b : directory_entry) ->
               compare (String.length b.directory) (String.length a.directory))
        |> (function [] -> None | root :: _ -> Some root.directory)
  in
  let sorted_roots : directory_entry list =
    List.stable_sort
      (fun (a : directory_entry) (b : directory_entry) ->
        if Some a.directory = current_root then -1
        else if Some b.directory = current_root then 1
        else if (a.strategy <> None) <> (b.strategy <> None) then
          if a.strategy <> None then 1 else -1
        else if a.strategy = None && b.strategy = None then
          compare (String.length a.directory) (String.length b.directory)
        else 0)
      roots
  in
  if sorted_roots = [] then []
  else
    let subdirectories =
      sessions
      |> List.filter (fun (session : session_binding) ->
             session.project_id = project_id
             &&
             match session.subpath with
             | Some subpath -> subpath <> "." && subpath <> "/"
             | None -> false)
      |> List.map (fun (session : session_binding) -> session.directory)
      |> List.filter (fun directory ->
             current_root <> None || Some directory <> current_directory)
      |> List.filter (fun directory ->
             not (List.exists (fun (root : directory_entry) -> root.directory = directory) sorted_roots))
      |> List.sort_uniq String.compare
      |> List.filter_map (fun location ->
             let root =
               sorted_roots
               |> List.filter (fun (root : directory_entry) -> contains ~root:root.directory ~directory:location)
               |> List.sort (fun (a : directory_entry) (b : directory_entry) ->
                      compare (String.length b.directory)
                        (String.length a.directory))
               |> (function [] -> None | root :: _ -> Some root)
             in
             Option.map (fun root -> (location, root)) root)
    in
    let items =
      (List.map (fun (root : directory_entry) -> (root.directory, root)) sorted_roots
      @ subdirectories)
      |> List.stable_sort (fun (a_location, a_root) (b_location, b_root) ->
             let root_index (root : directory_entry) =
               let rec go index = function
                 | [] -> index
                 | (r : directory_entry) :: _ when r.directory = root.directory -> index
                 | _ :: rest -> go (index + 1) rest
               in
               go 0 sorted_roots
             in
             let by_root = compare (root_index a_root) (root_index b_root) in
             if by_root <> 0 then by_root
             else if a_location = a_root.directory then -1
             else if b_location = b_root.directory then 1
             else String.compare a_location b_location)
    in
    List.map
      (fun (location, (root : directory_entry)) ->
        let deleting = to_delete = Some location in
        let is_removing = removing = Some location in
        {
          title = abbreviate_home ~home location;
          title_view =
            (if is_removing then Some ("Deleting " ^ location)
             else if deleting then
               Some ("Press " ^ delete_shortcut ^ " again to confirm")
             else None);
          deleting;
          removing = is_removing;
          value =
            Directory
              { directory = location; subdirectory = location <> root.directory };
          category =
            (if Some root.directory = current_root then "Current" else "Other");
        })
      items

