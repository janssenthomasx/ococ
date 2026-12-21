(* Stub face for lib/global_paths.ml: t shape verbatim; current
   is scripted by the oracle (db path under the oracle root). *)

type t = {
  home : string;
  data : string;
  cache : string;
  config : string;
  state : string;
  tmp : string;
  bin : string;
  log : string;
  repos : string;
  db : string;
}

let current_ref =
  ref
    {
      home = "/home/sq";
      data = "/data";
      cache = "/cache";
      config = "/config";
      state = "/state";
      tmp = "/tmp";
      bin = "/bin";
      log = "/log";
      repos = "/repos";
      db = "/tmp/sq_oracle_root/default.db";
    }

let set_db db = current_ref := { !current_ref with db }
let current () = !current_ref
