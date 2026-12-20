(* Shell_analysis.parse_powershell calls
   Permission.wildcard_match, but that path is
   unreachable from tool_bash (shell defaults to bash,
   G285). Any implementation satisfies the link. *)
let wildcard_match _pattern _value = false
