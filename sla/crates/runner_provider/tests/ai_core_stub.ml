module Media = struct
  type source = Bytes of { data : string; media_type : string } | Base64 of { data : string; media_type : string } | Url of { url : string; media_type : string option; expires_at : float option } | Ref of { provider : string; id : string; media_type : string option }
  type asset = { source : source; media_type : string }
end
module Content_part = struct
  type t = Text of string | Media of { asset : Media.asset; filename : string option; native : Message.json option }
end
module Cache_policy = struct
  type hint = { ttl : string option }
  type messages_strategy = Latest_user_message | Latest_assistant | Tail of int
  type policy = Auto | None_policy | Object of { tools : bool option; system : bool option; messages : messages_strategy option option; ttl : string option }
  type explicit = No_explicit | Explicit_all | Explicit_targets of { targets : string list; max_breakpoints : int option }
  type manual = { tool_hints : (int * hint) list; system_hints : (int * hint) list; message_hints : ((int * int) * hint) list }
  let empty_manual = { tool_hints = []; system_hints = []; message_hints = [] }
  let qwen = Explicit_targets { targets = [ "system"; "messages" ]; max_breakpoints = None }
end
module Request_encoding = struct
  type t = Zstd | Gzip | None_encoding
  let of_string = function "zstd" -> Some Zstd | "gzip" -> Some Gzip | "none" -> Some None_encoding | _ -> None
  let to_string = function Zstd -> "zstd" | Gzip -> "gzip" | None_encoding -> "none"
end
let sanitize_surrogates s = s
