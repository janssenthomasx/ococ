(* MediaLimit wiring into the runner request path, aligned with
   packages/core/src/session/model-request.ts (prepare applies
   boundMedia(messages, mediaLimits?.bounds(session.id, model)))
   and session/runner/{llm,step}.ts (recoverMedia: a MediaLimit /
   PayloadTooLarge failure before any output records the learned
   cap and retries with trimmed media, at most MAX_MEDIA_RECOVERIES
   times; compaction clears the session's learned caps).

   The OCaml history model carries user attachments as Prompt
   FileAttachment JSON ({data, mime, source, name?}) in
   Message.User.files and tool media as ToolFile content. This
   module converts that history to the Media_limit message shape,
   bounds it, and converts back: media the bound drops becomes the
   original removed-note text (user text / tool text), media it
   keeps is left untouched. Kept media still is not lowered into
   provider parts by the current adapters; that gap is unchanged. *)

let service = Media_limit.make_service ()

let max_media_recoveries = 4

let route ~provider_id ~model_id ~base_url =
  Media_limit.route_key ~provider_id ~model_id
    ~base_url:(if base_url = "" then None else Some base_url)

(* ---------- history <-> Media_limit.message ---------- *)

let string_field name fields =
  match List.assoc_opt name fields with
  | Some (Message.String value) -> Some value
  | _ -> None

(* One user attachment. Inline base64 counts toward the budget;
   a uri source is remote and carries no local payload, matching
   mediaBytes. The declared mime is classified by essence, as
   mediaKind does. *)
let attachment_part = function
  | Message.Object fields -> (
      match string_field "mime" fields with
      | None -> None
      | Some mime ->
          let source =
            match string_field "data" fields with
            | Some data -> Media_limit.Base64 data
            | None -> Media_limit.Remote
          in
          Some
            (Media_limit.Media
               { mime; name = string_field "name" fields; source }))
  | _ -> None

let tool_content = function
  | Message.ToolText { text } -> Media_limit.Tool_text text
  | Message.ToolFile { uri; mime; name } ->
      Media_limit.Tool_file { uri; mime; name }

let of_history history =
  List.map
    (function
      | Message.User { text; files; _ } ->
          let media =
            Option.value files ~default:[] |> List.filter_map attachment_part
          in
          {
            Media_limit.role = "user";
            content =
              (if text = "" then [] else [ Media_limit.Text text ]) @ media;
          }
      | Message.Synthetic { text; _ } ->
          { Media_limit.role = "user"; content = [ Media_limit.Text text ] }
      | Message.System { text; _ } ->
          { Media_limit.role = "system"; content = [ Media_limit.Text text ] }
      | Message.Assistant { content; _ } ->
          let parts =
            List.concat_map
              (function
                | Message.Text { text; _ } -> [ Media_limit.Text text ]
                | Message.Tool
                    {
                      state = Message.Completed { content; _ };
                      _;
                    } ->
                    [
                      Media_limit.Tool_result
                        (List.map tool_content content);
                    ]
                | Message.Tool
                    {
                      state =
                        Message.Error { content = Some content; _ };
                      _;
                    } ->
                    [
                      Media_limit.Tool_result
                        (List.map tool_content content);
                    ]
                | _ -> [])
              content
          in
          { Media_limit.role = "assistant"; content = parts }
      | Message.Skill { text; _ } ->
          { Media_limit.role = "user"; content = [ Media_limit.Text text ] }
      | Message.Shell { command; output; _ } ->
          let text =
            command
            ^ (match output with
               | Some o -> "\n" ^ o.output
               | None -> "")
          in
          { Media_limit.role = "user"; content = [ Media_limit.Text text ] }
      | Message.LocationSwitched { location; _ } ->
          {
            Media_limit.role = "user";
            content =
              [
                Media_limit.Text
                  ("The working directory has been changed to "
                  ^ location.directory ^ ".");
              ];
          }
      | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
      | Message.Compaction _ ->
          { Media_limit.role = "user"; content = [] })
    history

(* The removed notes are the only text the bound introduces, and
   they all start with "[This "; match exactly those so ordinary
   bracketed history text is never mistaken for a removal. *)
let is_removed_note text =
  let prefix = "[This " in
  String.length text >= String.length prefix
  && String.sub text 0 (String.length prefix) = prefix

let removed_notes bounded =
  List.map
    (fun (message : Media_limit.message) ->
      List.concat_map
        (function
          | Media_limit.Text text when is_removed_note text -> [ text ]
          | Media_limit.Tool_result content ->
              List.filter_map
                (function
                  | Media_limit.Tool_text text when is_removed_note text ->
                      Some text
                  | _ -> None)
                content
          | _ -> [])
        message.content)
    bounded

let append_notes history notes =
  List.map2
    (fun message notes ->
      if notes = [] then message
      else
        let note = String.concat "\n\n" notes in
        match message with
        | Message.User user ->
            Message.User
              {
                user with
                text =
                  (if user.text = "" then note
                   else user.text ^ "\n\n" ^ note);
                (* Dropped attachments must not be measured again on
                   the retry; the bound already decided the newest
                   ones stay, but this history copy is request-local,
                   so clearing files only drops the note duplicates
                   on re-prepare. Kept media lowering is unchanged. *)
                files = None;
              }
        | Message.Synthetic synthetic ->
            Message.Synthetic
              { synthetic with text = synthetic.text ^ "\n\n" ^ note }
        | Message.Assistant assistant ->
            Message.Assistant
              {
                assistant with
                content =
                  assistant.content
                  @ [ Message.Text { text = note; native = None } ];
              }
        | other -> other)
    history notes

(** Bounds [history] for one request: default image/audio-video
    budgets plus the learned caps for (session, route), exactly
    where model-request prepare applies boundMedia. Returns the
    request-local history and the measured sent media (counts and
    inline bytes of the bounded request) for failure recording. *)
let bound_history ~session_id ~route history =
  let messages = of_history history in
  let overrides = Media_limit.bounds service ~session_id ~route in
  let bounded = Media_limit.bound_media messages overrides in
  let measured = Media_limit.measure_media bounded in
  (append_notes history (removed_notes bounded), measured)

let measure_history history =
  Media_limit.measure_media (of_history history)

(** recoverMedia (runner/llm.ts): MediaLimit records the count
    cap from the provider detail, PayloadTooLarge tightens the
    byte budget. Returns true when the retry will send less. *)
let record_failure ~session_id ~route ~problem ~message ~sent =
  let counts, bytes = sent in
  match problem with
  | "media-limit" ->
      Media_limit.record_count_failure service ~session_id ~route ~message
        ~sent:counts
  | "payload-too-large" ->
      Media_limit.record_payload_failure service ~session_id ~route
        ~sent_bytes:bytes
  | _ -> false

let recoverable problem =
  problem = "media-limit" || problem = "payload-too-large"

(** Compaction shrinks the history, so the session's learned caps
    no longer apply (runner/llm.ts clearSession on compaction). *)
let clear_session session_id = Media_limit.clear_session service session_id
