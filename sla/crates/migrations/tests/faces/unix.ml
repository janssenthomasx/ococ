(* Scripted Unix face: only the surface lib/migrations.ml
   uses (stat st_size/st_mtime, link, rename, unlink,
   Unix_error, error_message), driven by the Mig_fs fact
   table. Shadows the stdlib Unix for the oracle build. *)

type error =
  | EACCES
  | EPERM
  | EISDIR
  | ENOTDIR
  | EINVAL
  | ENOENT
  | EEXIST
  | EBUSY
  | EAGAIN
  | EMFILE
  | ENFILE
  | ENOSPC
  | EROFS
  | ELOOP
  | ENAMETOOLONG

exception Unix_error of error * string * string

type stats = { st_size : int; st_mtime : float }

let error_of_tag = function
  | "EACCES" -> EACCES
  | "EPERM" -> EPERM
  | "EISDIR" -> EISDIR
  | "ENOTDIR" -> ENOTDIR
  | "EINVAL" -> EINVAL
  | "ENOENT" -> ENOENT
  | "EEXIST" -> EEXIST
  | "EBUSY" -> EBUSY
  | "EAGAIN" -> EAGAIN
  | "EMFILE" -> EMFILE
  | "ENFILE" -> ENFILE
  | "ENOSPC" -> ENOSPC
  | "EROFS" -> EROFS
  | "ELOOP" -> ELOOP
  | "ENAMETOOLONG" -> ENAMETOOLONG
  | _ -> EINVAL

let tag_of_error = function
  | EACCES -> "EACCES"
  | EPERM -> "EPERM"
  | EISDIR -> "EISDIR"
  | ENOTDIR -> "ENOTDIR"
  | EINVAL -> "EINVAL"
  | ENOENT -> "ENOENT"
  | EEXIST -> "EEXIST"
  | EBUSY -> "EBUSY"
  | EAGAIN -> "EAGAIN"
  | EMFILE -> "EMFILE"
  | ENFILE -> "ENFILE"
  | ENOSPC -> "ENOSPC"
  | EROFS -> "EROFS"
  | ELOOP -> "ELOOP"
  | ENAMETOOLONG -> "ENAMETOOLONG"

let error_message = function
  | EACCES -> "Permission denied"
  | EPERM -> "Operation not permitted"
  | EISDIR -> "Is a directory"
  | ENOTDIR -> "Not a directory"
  | EINVAL -> "Invalid argument"
  | ENOENT -> "No such file or directory"
  | EEXIST -> "File exists"
  | EBUSY -> "Device or resource busy"
  | EAGAIN -> "Resource temporarily unavailable"
  | EMFILE -> "Too many open files"
  | ENFILE -> "Too many open files in system"
  | ENOSPC -> "No space left on device"
  | EROFS -> "Read-only file system"
  | ELOOP -> "Too many levels of symbolic links"
  | ENAMETOOLONG -> "File name too long"

let wrap f a =
  try f a with Mig_fs.Fs_error tag -> raise (Unix_error (error_of_tag tag, "", ""))

let stat path =
  let size, mtime = wrap Mig_fs.stat path in
  { st_size = size; st_mtime = mtime }

let link from_path to_path =
  try Mig_fs.link from_path to_path
  with Mig_fs.Fs_error tag -> raise (Unix_error (error_of_tag tag, "", ""))

let rename from_path to_path =
  try Mig_fs.rename from_path to_path
  with Mig_fs.Fs_error tag -> raise (Unix_error (error_of_tag tag, "", ""))

let unlink path =
  try Mig_fs.unlink path
  with Mig_fs.Fs_error tag -> raise (Unix_error (error_of_tag tag, "", ""))
