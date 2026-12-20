(* Mirror stub for lib/ai_core.ml: the Content_part and
   Cache_policy type shapes provider_alibaba reaches, verbatim
   except Media.asset (source collapsed to its tag string; the
   real asset record/source variants are outside this closure)
   and Cache_policy's placement engine (not reached: Alibaba
   only forwards policy/explicit/manual values to the protocol
   stubs, whose cache_markers mirrors read them). The SLA side
   mirrors these shapes in provider_alibaba.sla. *)

module Media = struct
  type asset = { source : string; media_type : string }
end

module Content_part = struct
  type t =
    | Text of string
    | Media of {
        asset : Media.asset;
        filename : string option;
        native : Message.json option;
      }
end

module Cache_policy = struct
  type hint = { ttl : string option }

  type messages_strategy =
    | Latest_user_message
    | Latest_assistant
    | Tail of int

  type policy =
    | Auto
    | None_policy
    | Object of {
        tools : bool option;
        system : bool option;
        messages : messages_strategy option option;
        ttl : string option;
      }

  type explicit =
    | No_explicit
    | Explicit_all
    | Explicit_targets of {
        targets : string list;
        max_breakpoints : int option;
      }

  type manual = {
    tool_hints : (int * hint) list;
    system_hints : (int * hint) list;
    message_hints : ((int * int) * hint) list;
  }

  let empty_manual = { tool_hints = []; system_hints = []; message_hints = [] }
end
