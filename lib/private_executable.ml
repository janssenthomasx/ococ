(* util/private-executable.ts: copies an executable embedded in the
   release binary into <root>/<version>-<sha16>/<name>, in directories
   only the current user can write, and returns its path. A copy
   already there is checked against [sha256] before reuse. Synchronous
   form of the original's async install/write/privateDirectory. *)

let sha256 bytes = Provider_bedrock.sha256_hex bytes

let mkdir_p mode path =
  let rec go path =
    if path = "" || path = "." || path = "/" then ()
    else if Sys.file_exists path then ()
    else (
      go (Filename.dirname path);
      try Unix.mkdir path mode with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  go path

let private_directory directory name =
  mkdir_p 0o700 directory;
  let info = Unix.lstat directory in
  if info.Unix.st_kind <> Unix.S_DIR then
    failwith (Printf.sprintf "Unsafe %s directory: %s" name directory);
  (* lstat does not follow symlinks: a symlink reports S_LNK above. *)
  let uid = Unix.getuid () in
  if info.Unix.st_uid <> uid then
    failwith
      (Printf.sprintf "%s directory is owned by another user: %s" name directory);
  Unix.chmod directory 0o700

let read_file path =
  let channel = open_in_bin path in
  let length = in_channel_length channel in
  let bytes = really_input_string channel length in
  close_in channel;
  bytes

let validate file expected name =
  let info = Unix.lstat file in
  if info.Unix.st_kind <> Unix.S_REG then
    failwith (Printf.sprintf "Unsafe %s executable: %s" name file);
  let uid = Unix.getuid () in
  if info.Unix.st_uid <> uid then
    failwith (Printf.sprintf "%s executable is owned by another user: %s" name file);
  if sha256 (read_file file) <> expected then
    failwith (Printf.sprintf "Cached %s checksum mismatch: %s" name file);
  Unix.chmod file 0o755;
  file

let validate_if_present file expected name =
  try
    ignore (validate file expected name);
    true
  with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> false
  | Sys_error _ when not (Sys.file_exists file) -> false

let counter = ref 0

(* Writes [bytes] to [destination] through a temporary file and a
   rename, so no one runs a partly written copy. *)
let write ~directory ~destination ~name ~bytes ~sha256:expected =
  incr counter;
  let temporary =
    Filename.concat directory
      (Printf.sprintf "%s.%d.%d-%d.tmp" name (Unix.getpid ()) !counter
         (int_of_float (Unix.gettimeofday () *. 1_000_000.) land 0xFFFFFF))
  in
  (try
     let fd =
       Unix.openfile temporary [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o700
     in
     (try
        let rec write_all offset =
          if offset < String.length bytes then
            let written =
              Unix.write_substring fd bytes offset (String.length bytes - offset)
            in
            write_all (offset + written)
        in
        write_all 0;
        Unix.fsync fd
      with exn ->
        Unix.close fd;
        raise exn);
     Unix.close fd;
     Unix.chmod temporary 0o755;
     (try Unix.rename temporary destination
      with exn ->
        if not (validate_if_present destination expected name) then raise exn)
   with exn ->
     (try Sys.remove temporary with Sys_error _ -> ());
     raise exn);
  (try Sys.remove temporary with Sys_error _ -> ());
  validate destination expected name

let install ?(platform = "linux") ?(replace_invalid = false) ~root ~name ~version
    ~sha256:expected ~read () =
  private_directory root name;
  let directory =
    Filename.concat root
      (Printf.sprintf "%s-%s" version
         (String.sub expected 0 (min 16 (String.length expected))))
  in
  private_directory directory name;
  (* Windows only launches executables with their extension. *)
  let destination =
    Filename.concat directory (if platform = "win32" then name ^ ".exe" else name)
  in
  let present =
    if replace_invalid then
      try validate_if_present destination expected name with _ -> false
    else validate_if_present destination expected name
  in
  if present then destination
  else
    let bytes = read () in
    if sha256 bytes <> expected then
      failwith (Printf.sprintf "Embedded %s checksum mismatch" name);
    write ~directory ~destination ~name ~bytes ~sha256:expected
