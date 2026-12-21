(* Sqlite_store face: an opaque db handle plus scripted
   blob_dir_of. *)
type t = { name : string }
let make name = { name }
let blob_dir_value = ref "/tmp/go-blobs"
let blob_dir_of _db = !blob_dir_value
