(* Which_util stub: scripted gzip availability. When [gzip_path] is
   set, which "gzip" returns it (the runner installs a deterministic
   stored-block gzip script there); other commands are absent. *)
let gzip_path : string option ref = ref None
let which ?env ?bin cmd =
  ignore env; ignore bin;
  if cmd = "gzip" then !gzip_path else None
