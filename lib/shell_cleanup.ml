(* Shell output retention sweep (core/src/shell.ts cleanup +
   core/src/file-retention.ts, read as plain text). Expired
   sh_<12 hex>*.out files under <data>/shell/<project>/ are removed
   across projects; unrelated files and a running command's file
   are kept. A finished process whose file expired (or is gone) is
   forgotten through terminate. The daemon process list and
   terminate are injected; the sweep never starts the daemon. *)

let directory = "shell"
let retention_seconds = 7. *. 24. *. 60. *. 60.

(* ShellCapture.OUTPUT_FILE_PATTERN: /^sh_[0-9a-f]{12}.*\.out$/ *)
let is_output_file name =
  let len = String.length name in
  len >= 3 + 12 + 4
  && String.sub name 0 3 = "sh_"
  && String.sub name (len - 4) 4 = ".out"
  &&
  let rec hex i =
    i = 15
    || (let c = name.[i] in
        (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       && hex (i + 1)
  in
  hex 3

(* FileRetention.cleanup: remove files whose mtime is before the
   cutoff; stat/remove failures are ignored. *)
let cleanup_files ~now files =
  let cutoff = now -. retention_seconds in
  List.iter
    (fun file ->
      match Unix.stat file with
      | exception Unix.Unix_error _ -> ()
      | stat ->
          if stat.Unix.st_mtime < cutoff then
            try Unix.unlink file with Unix.Unix_error _ -> ())
    files

type process = {
  id : string;
  output_path : string;
  running : bool;
  started_at : float;
  exited_at : float option;
}

let read_entries dir =
  match Sys.readdir dir with
  | exception Sys_error _ -> []
  | names -> Array.to_list names

let is_directory path =
  match Unix.stat path with
  | exception Unix.Unix_error _ -> false
  | stat -> stat.Unix.st_kind = Unix.S_DIR

let is_file path =
  match Unix.stat path with
  | exception Unix.Unix_error _ -> false
  | stat -> stat.Unix.st_kind = Unix.S_REG

let cleanup ~data_dir ?(now = Unix.gettimeofday ()) ?(processes = [])
    ?(terminate = fun _ -> ()) () =
  let root = Filename.concat data_dir directory in
  let projects =
    read_entries root
    |> List.filter (fun name -> is_directory (Filename.concat root name))
  in
  let files =
    List.concat_map
      (fun project ->
        let dir = Filename.concat root project in
        read_entries dir
        |> List.filter_map (fun name ->
               let path = Filename.concat dir name in
               if is_file path && is_output_file name then Some path
               else None))
      projects
  in
  let by_output =
    List.map (fun process -> (process.output_path, process)) processes
  in
  cleanup_files ~now
    (List.filter
       (fun file ->
         match List.assoc_opt file by_output with
         | Some process -> not process.running
         | None -> true)
       files);
  let cutoff = now -. retention_seconds in
  List.iter
    (fun process ->
      if not process.running then begin
        let stale =
          Option.value process.exited_at ~default:process.started_at < cutoff
        in
        if stale || not (Sys.file_exists process.output_path) then
          terminate process.id
      end)
    processes
