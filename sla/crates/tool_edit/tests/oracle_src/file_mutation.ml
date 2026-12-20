(* file-mutation.ts: one process-global keyed mutex per file path.
   Every write path (edit/write/patch tools, codemode Bun.write and
   Bun.file delete) holds the same lock from reading the file to
   writing it, so concurrent jobs/sessions cannot interleave a
   read-modify-write of the same file. Multi-path transactions lock
   in sorted order to avoid deadlock; re-entry from the owning
   thread is counted (a formatter or nested tool call on the same
   file must not self-deadlock). *)

type entry = {
  mutex : Mutex.t;
  mutable owner : int; (* Thread.id, -1 when free *)
  mutable depth : int;
}

let locks : (string, entry) Hashtbl.t = Hashtbl.create 64
let locks_mutex = Mutex.create ()

let key_of path =
  let absolute =
    if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path
    else path
  in
  (* Normalize "." and ".." lexically so different spellings of the
     same file share one lock (FileAccess.key). *)
  let parts = String.split_on_char '/' absolute in
  let rec go acc = function
    | [] -> List.rev acc
    | "" :: rest | "." :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with _ :: tail -> go tail rest | [] -> go [] rest)
    | part :: rest -> go (part :: acc) rest
  in
  "/" ^ String.concat "/" (go [] parts)

let entry_of key =
  Mutex.lock locks_mutex;
  let entry =
    match Hashtbl.find_opt locks key with
    | Some entry -> entry
    | None ->
        let entry = { mutex = Mutex.create (); owner = -1; depth = 0 } in
        Hashtbl.replace locks key entry;
        entry
  in
  Mutex.unlock locks_mutex;
  entry

let acquire entry =
  let self = Thread.id (Thread.self ()) in
  Mutex.lock locks_mutex;
  let mine = entry.owner = self in
  if mine then entry.depth <- entry.depth + 1;
  Mutex.unlock locks_mutex;
  if not mine then (
    Mutex.lock entry.mutex;
    Mutex.lock locks_mutex;
    entry.owner <- self;
    entry.depth <- 1;
    Mutex.unlock locks_mutex)

let release entry =
  Mutex.lock locks_mutex;
  entry.depth <- entry.depth - 1;
  let done_ = entry.depth <= 0 in
  if done_ then entry.owner <- -1;
  Mutex.unlock locks_mutex;
  if done_ then Mutex.unlock entry.mutex

let with_lock paths f =
  let keys =
    paths |> List.map key_of |> List.sort_uniq String.compare
  in
  let entries = List.map entry_of keys in
  List.iter acquire entries;
  Fun.protect
    ~finally:(fun () -> List.iter release (List.rev entries))
    f

let with_path path f = with_lock [ path ] f
