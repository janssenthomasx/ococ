(* App metadata (core/src/app.ts, read as plain text): the Info
   record, its defaults, and the user-agent formatting. The Effect
   Service/layer/node wiring has no counterpart here; callers pass
   the Info value explicitly. *)

type info = { name : string; version : string; channel : string }

let make ?name ?version ?channel () =
  {
    name = Option.value name ~default:"opencode";
    version = Option.value version ~default:"unknown";
    channel = Option.value channel ~default:"unknown";
  }

let useragent app =
  Printf.sprintf "opencode/%s/%s/%s" app.channel app.version app.name
