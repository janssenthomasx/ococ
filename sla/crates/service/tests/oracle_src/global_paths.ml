(* Scripted Global_paths stub: type and join copied from
   lib/global_paths.ml; current returns the Host-scripted
   state/config directories. *)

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

let join dir name =
  if dir = "" then name
  else if dir.[String.length dir - 1] = '/' then dir ^ name
  else dir ^ "/" ^ name

let current () =
  {
    home = "/home";
    data = "/data";
    cache = "/cache";
    config = !Host.cur_config;
    state = !Host.cur_state;
    tmp = "/tmp";
    bin = "/bin";
    log = "/log";
    repos = "/repos";
    db = "/db";
  }
