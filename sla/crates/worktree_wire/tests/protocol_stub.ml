(* Protocol stub: the route record shape from lib/protocol.ml. *)

type route = {
  group : string;
  method_ : string;
  operation : string;
  path : string;
  experimental : bool;
}
