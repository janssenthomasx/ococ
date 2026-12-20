type t = {
  shell : string option;
  snapshots : bool option;
  extra : (string * Json.t) list;
}

let empty = { shell = None; snapshots = None; extra = [] }
