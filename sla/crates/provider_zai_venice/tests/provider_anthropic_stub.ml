(* Closure face of lib/provider_anthropic.ml reached by
   lib/provider_zai_venice.ml. Host-injected modeling (AD1/AD3):
   body returns the injected request.base when thinking is None
   and prepends a ("thinking", String t) marker otherwise, so a
   missing thinking-strip in the dialect module is observable;
   parse_sse echoes metadata key, include_raw and the framed
   payloads as one raw event, framing with the real
   Stream.parse_all and the verbatim sse_events list
   (lib/provider_anthropic.ml 1452-1464) when include_raw is
   not set, exactly like the original's branch. *)
type request = { thinking : string option; base : Message.json }

let body request =
  match request.thinking with
  | None -> request.base
  | Some t -> (
      match request.base with
      | Message.Object fields ->
          Message.Object (("thinking", Message.String t) :: fields)
      | other ->
          Message.Object
            [ ("thinking", Message.String t); ("base", other) ])

let sse_events =
  [
    "message";
    "message_start";
    "message_delta";
    "message_stop";
    "content_block_start";
    "content_block_delta";
    "content_block_stop";
    "ping";
    "error";
  ]

let parse_sse ?metadata_key ?include_raw body =
  let payloads =
    if Option.value include_raw ~default:false then Stream.parse_all body
    else Stream.parse_all ~events:sse_events body
  in
  Ok
    [
      Turn.Raw
        (Message.Object
           [
             ( "metadataKey",
               Message.String
                 (Option.value metadata_key ~default:"anthropic") );
             ( "includeRaw",
               Message.Bool (Option.value include_raw ~default:false) );
             ( "payloads",
               Message.Array (List.map (fun p -> Message.String p) payloads) );
           ]);
    ]
