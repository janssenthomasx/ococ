(* Face: Fs_search walk + Fuzzy.go ranking (real tail logic). *)
type entry = { path : string; kind : string }
let rec walk dir prefix acc =
  match Sys.readdir dir with
  | names ->
      Array.fold_left (fun acc name ->
        let full = Filename.concat dir name in
        let rel = if prefix = "" then name else prefix ^ "/" ^ name in
        if try Sys.is_directory full with Sys_error _ -> false then walk full rel (rel :: acc)
        else rel :: acc) acc names
  | exception _ -> acc
let directories_of files =
  let dirs = ref [] in
  List.iter (fun path ->
    let parts = String.split_on_char '/' path in
    let rec go prefix = function
      | [] | [ _ ] -> ()
      | part :: rest ->
          let dir = if prefix = "" then part else prefix ^ "/" ^ part in
          if not (List.mem dir !dirs) then dirs := dir :: !dirs;
          go dir rest in
    go "" parts) files;
  !dirs
let find ~directory ~query ~kind ~limit =
  let files = walk directory "" [] in
  let directories = directories_of files in
  let items =
    match kind with
    | Some "file" -> List.map (fun path -> { path; kind = "file" }) files
    | Some "directory" -> List.map (fun path -> { path; kind = "directory" }) directories
    | _ -> List.map (fun path -> { path; kind = "file" }) files @ List.map (fun path -> { path; kind = "directory" }) directories in
  let take entries =
    let rec go n = function [] -> [] | _ when n <= 0 -> [] | entry :: rest -> entry :: go (n - 1) rest in
    go limit entries in
  if query = "" then []
  else
    let paths = List.map (fun entry -> entry.path) items in
    let arr = Array.of_list items in
    Fuzzy.go ~limit ~keys:(fun item -> [ Some item ]) ~score_fn:(fun _scores combined _index -> combined) query paths
    |> List.map (fun i -> arr.(i)) |> take
