(* Mirror stub for lib/ai_core.ml: Media/Content_part surface
   provider_mistral touches; base64_encode and inline verbatim. *)

module Media = struct
  type source =
    | Bytes of { data : string; media_type : string }
    | Base64 of { data : string; media_type : string }
    | Url of { url : string; media_type : string option; expires_at : float option }
    | Ref of { provider : string; id : string; media_type : string option }

  type asset = { source : source; media_type : string }

  exception Invalid of string

  let base64_encode data =
    let alphabet =
      "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
    in
    let n = String.length data in
    let buf = Buffer.create ((n + 2) / 3 * 4) in
    let rec go i =
      if i < n then begin
        let a = Char.code data.[i] in
        let b = if i + 1 < n then Char.code data.[i + 1] else 0 in
        let c = if i + 2 < n then Char.code data.[i + 2] else 0 in
        Buffer.add_char buf alphabet.[a lsr 2];
        Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
        Buffer.add_char buf
          (if i + 1 < n then alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
           else '=');
        Buffer.add_char buf (if i + 2 < n then alphabet.[c land 63] else '=');
        go (i + 3)
      end
    in
    go 0;
    Buffer.contents buf

  let inline asset =
    match asset.source with
    | Bytes r ->
        let media_type = String.lowercase_ascii asset.media_type in
        let encoded = base64_encode r.data in
        Some
          ( media_type,
            encoded,
            Printf.sprintf "data:%s;base64,%s" media_type encoded )
    | Base64 r ->
        let media_type = String.lowercase_ascii asset.media_type in
        Some
          ( media_type,
            r.data,
            Printf.sprintf "data:%s;base64,%s" media_type r.data )
    | Url _ | Ref _ -> None
end

module Content_part = struct
  type t =
    | Text of string
    | Media of {
        asset : Media.asset;
        filename : string option;
        (* MediaPart.native: per-provider metadata records
           (schema/messages.ts), e.g. {openai:{detail:"low"}}. *)
        native : Message.json option;
      }
end
