(* Verbatim extract of lib/pty.ml lines 302-311 (the info
   record type) for the pty_info differential oracle. The full
   Pty module is a later slice. *)

type info = {
  id : string;
  mutable title : string;
  command : string;
  args : string list;
  cwd : string;
  mutable status : string;
  pid : int;
  mutable exit_code : int option;
}
