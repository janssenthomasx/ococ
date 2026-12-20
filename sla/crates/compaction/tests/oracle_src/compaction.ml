(* Context compaction aligned with opencode
   packages/core/src/session/compaction.ts, recent-text.ts,
   schema/src/session-message.ts (Compaction), schema/src/config/compaction.ts
   and config/normalize.ts legacy keys.

   This is the pure decision/text layer: settings, trigger threshold,
   prompt-size estimate, keep-tail split (the prune boundary), summary
   prompt assembly, transcript flattening/shortening, overflow shrink
   steps and the compaction message shape. The effectful service
   (background precompute fibers, LLM streaming, bus events, native
   provider compaction, hook results) joins with the session runner. *)

(* ---------- settings (SessionCompaction.Settings / Config.Compaction) ---------- *)

type buffer = Percent of float | Tokens of int

type settings = {
  auto : bool;
  buffer : buffer option;
  keep : int; (* tokens of recent conversation kept verbatim *)
  background : bool;
}

(* state initial: { auto: true, keep: 15_000, background: true } *)
let default_settings =
  { auto = true; buffer = None; keep = 15_000; background = true }

(* Config.Compaction.Percent: /^([1-9]\d?(\.\d+)?)%$/ *)
let parse_percent text =
  let length = String.length text in
  if length < 2 || text.[length - 1] <> '%' then None
  else
    let digits = String.sub text 0 (length - 1) in
    let valid =
      let rec loop i seen_dot =
        if i >= String.length digits then i > 0
        else
          match digits.[i] with
          | '0' .. '9' -> loop (i + 1) seen_dot
          | '.' when not seen_dot && i > 0 -> loop (i + 1) true
          | _ -> false
      in
      String.length digits > 0
      && digits.[0] >= '1' && digits.[0] <= '9'
      && loop 0 false
      (* integer part is one or two digits: [1-9]\d? *)
      && (match String.index_opt digits '.' with
          | None -> String.length digits <= 2
          | Some dot -> dot <= 2 && dot < String.length digits - 1)
    in
    if valid then float_of_string_opt digits else None

let buffer_of_json = function
  | Json.String text -> Option.map (fun p -> Percent p) (parse_percent text)
  | Json.Number _ as value ->
      Option.map (fun n -> Tokens n)
        (Option.bind (Json.as_int value) (fun n ->
             if n >= 0 then Some n else None))
  | _ -> None

let non_negative_int = function
  | Json.Number _ as value ->
      Option.bind (Json.as_int value) (fun n ->
          if n >= 0 then Some n else None)
  | _ -> None

(* Decode the [compaction] config object. Native keys win over the
   legacy V1 spellings (preserve_recent_tokens -> keep.tokens,
   reserved -> buffer); [prune] and [tail_turns] are unsupported in
   the current contract and dropped by normalize. Invalid values
   drop, leaving the default, as lenient config decoding does. *)
let settings_of_json = function
  | Json.Object fields ->
      let find key = List.assoc_opt key fields in
      let bool key fallback =
        match find key with
        | Some (Json.Bool value) -> value
        | _ -> fallback
      in
      let keep =
        let native =
          match find "keep" with
          | Some (Json.Object keep_fields) ->
              Option.bind (List.assoc_opt "tokens" keep_fields)
                non_negative_int
          | _ -> None
        in
        let legacy =
          Option.bind (find "preserve_recent_tokens") non_negative_int
        in
        match (native, legacy) with
        | Some tokens, _ | None, Some tokens -> tokens
        | None, None -> default_settings.keep
      in
      let buffer =
        let native = Option.bind (find "buffer") buffer_of_json in
        let legacy = Option.bind (find "reserved") buffer_of_json in
        match (native, legacy) with
        | Some _, _ -> native
        | None, legacy -> legacy
      in
      {
        auto = bool "auto" default_settings.auto;
        buffer;
        keep;
        background = bool "background" default_settings.background;
      }
  | _ -> default_settings

(* Config.t keeps [compaction] verbatim in [extra] until this section. *)
let settings_of_config (config : Config.t) =
  match List.assoc_opt "compaction" config.extra with
  | Some json -> settings_of_json json
  | None -> default_settings

(* ---------- constants (compaction.ts) ---------- *)

(* After each "too long" rejection, the next attempt aims at this
   share of the first rejected request's size. *)
let shrink_steps = [ 0.85; 0.7; 0.5; 0.35 ]

let reserve_min = 16_000
let reserve_share = 0.15
let unknown_window = 200_000
let summary_output_floor = 32_000
let transcript_clip = 2_000
let image_token_estimate = 1_500
let pdf_token_estimate = 2_000
let video_base64_per_token = 500
let audio_base64_per_token = 650
let precompute_lead = 60_000
let cache_lifetime_ms = 5 * 60_000
let cache_margin_ms = 30_000
let precomputed_tail_share = 0.4
let precompute_max_failures = 2
let tool_output_max_chars = 1_250

(* Transcript shortening levels, in the order they apply. *)
let outputs_clipped = 1
let outputs_removed = 2
let user_only = 3
let omitted_level = 4
let transcript_levels = [ 0; outputs_clipped; outputs_removed; user_only; omitted_level ]

(* ---------- token estimate (util/token.ts) ---------- *)

(* JS string length counts UTF-16 code units; count those so the
   estimate matches on non-ASCII text too. *)
let utf16_length text =
  let length = String.length text in
  let rec loop i units =
    if i >= length then units
    else
      let byte = Char.code text.[i] in
      if byte < 0x80 then loop (i + 1) (units + 1)
      else if byte < 0xe0 then loop (i + 2) (units + 1)
      else if byte < 0xf0 then loop (i + 3) (units + 1)
      else loop (i + 4) (units + 2)
  in
  loop 0 0

(* Token.estimate: max(0, round(length / CHARS_PER_TOKEN)), 4 chars/token *)
let estimate_text text =
  max 0 (int_of_float (Float.round (float_of_int (utf16_length text) /. 4.)))

let estimate_media ~mime ~base64_length =
  let mime = String.lowercase_ascii mime in
  let starts prefix =
    String.length mime >= String.length prefix
    && String.sub mime 0 (String.length prefix) = prefix
  in
  if starts "image/" then image_token_estimate
  else if mime = "application/pdf" then pdf_token_estimate
  else if starts "video/" then
    max image_token_estimate
      ((base64_length + video_base64_per_token - 1) / video_base64_per_token)
  else if starts "audio/" then
    (base64_length + audio_base64_per_token - 1) / audio_base64_per_token
  else 0

(* ---------- model limits and ceiling ---------- *)

(* Model.Info limit; 0 means unknown. *)
type limit = { context : int; input : int; output : int }

let input_window limit =
  if limit.input > 0 && limit.context > 0 then min limit.input limit.context
  else max limit.input limit.context

(* Largest request leaving room for the reply: the configured buffer,
   else RESERVE_SHARE of the window or RESERVE_MIN when that is more
   (a window too small to give up RESERVE_MIN keeps RESERVE_SHARE).
   No window at all: infinity, only a provider rejection limits it.
   A buffer leaving no room is ignored. *)
let calculate_ceiling limit buffer =
  let window = input_window limit in
  if window <= 0 then Float.infinity
  else
    let tokens =
      match buffer with
      | Some (Percent percent) ->
          Some (int_of_float (Float.round (float_of_int window *. percent /. 100.)))
      | Some (Tokens tokens) -> Some tokens
      | None -> None
    in
    match tokens with
    | Some tokens when tokens < window -> float_of_int (window - tokens)
    | _ ->
        let reserve =
          max
            (int_of_float (Float.floor (float_of_int window *. reserve_share)))
            (if window >= 2 * reserve_min then reserve_min else 0)
        in
        float_of_int (window - reserve)

(* Largest summary request leaving RESERVE_MIN (or the output limit
   when smaller) for the summary. Zero for an unknown window. *)
let summary_room ?(output = reserve_min) limit =
  max 0 (input_window limit - min reserve_min output)

(* The size a compaction request aims for: the ceiling, with a common
   window assumed when the model's is unknown. *)
let cap limit buffer =
  let ceiling = calculate_ceiling limit buffer in
  if Float.is_finite ceiling then int_of_float ceiling
  else
    int_of_float
      (calculate_ceiling { limit with context = unknown_window } buffer)

(* model-request.ts outputLimit *)
let output_token_fallback = 32_000
let output_token_max = 256_000
let output_token_min = 1_024
let estimate_error = 0.15

type estimate = { measured : int; estimated : int }

let total estimate = estimate.measured + estimate.estimated

let output_limit ?input_tokens ?(headroom = 0.) limit =
  let requested =
    min (if limit.output > 0 then limit.output else output_token_fallback)
      output_token_max
  in
  match input_tokens with
  | None -> requested
  | Some input ->
      if limit.context <= 0 then requested
      else
        let room =
          int_of_float (Float.floor (float_of_int limit.context *. (1. -. headroom)))
          - input.measured
          - int_of_float
              (Float.ceil (float_of_int input.estimated *. (1. +. estimate_error)))
        in
        min requested (max output_token_min room)

(* fitOutput: lower a summary request's output limit to the room the
   request being sent leaves, with SUMMARY_OUTPUT_FLOOR of the room
   left without the estimate margin. *)
let fit_output ~current limit size =
  let input =
    match size with
    | Some size -> size
    | None -> { measured = 0; estimated = 0 }
  in
  min current
    (max
       (output_limit ~input_tokens:input limit)
       (min summary_output_floor
          (output_limit
             ~input_tokens:{ measured = total input; estimated = 0 }
             limit)))

(* ---------- compaction message (Session.Message.Compaction) ---------- *)

type reason = Auto | Manual

let reason_to_string = function Auto -> "auto" | Manual -> "manual"

type compaction_message = {
  base : Message.base;
  reason : reason;
  status : status;
}

and status =
  | Running of { summary : string }
  | Completed of {
      model : Message.model_ref option;
      credentialID : string option;
      (* Provider replacement window (native.messages), replayed
         instead of [summary]. *)
      native_messages : Message.json list option;
      summary : string;
      cost : float option;
      tokens : Message.tokens option;
    }
  | Failed of {
      error : Message.error;
      cost : float option;
      tokens : Message.tokens option;
    }

let status_to_string = function
  | Running _ -> "running"
  | Completed _ -> "completed"
  | Failed _ -> "failed"

(* History entries: projected messages plus compaction checkpoints.
   Message.t gains its compaction variant when the runner wires this
   in; until then history carries both shapes explicitly. *)
type entry = Message of Message.t | Compaction of compaction_message

let entry_id = function
  | Message message -> Message.id message
  | Compaction message -> message.base.id

let is_completed_compaction = function
  | Compaction { status = Completed _; _ } -> true
  | _ -> false

let is_native_compaction = function
  | Compaction { status = Completed { native_messages = Some _; _ }; _ } ->
      true
  | _ -> false

(* History loads from the latest completed compaction, so a previous
   one is always the first message. *)
let previous_compaction entries =
  match entries with
  | Compaction ({ status = Completed _; _ } as message) :: _ -> Some message
  | _ -> None

let previous_summary entries =
  match previous_compaction entries with
  | Some { status = Completed { summary; _ }; _ } -> Some summary
  | _ -> None

(* metadata.keepID / metadata.recent on a completed compaction *)
let metadata_string key (message : compaction_message) =
  match message.base.metadata with
  | Some fields -> (
      match List.assoc_opt key fields with
      | Some (Message.String value) -> Some value
      | _ -> None)
  | None -> None

let keep_id message = metadata_string "keepID" message

(* SessionRecentText.kept: text stored by compactions written before
   the keepID reference; newer ones rebuild it from history. *)
let kept_text message =
  match metadata_string "recent" message with Some text -> text | None -> ""

let tokens_to_json (tokens : Message.tokens) =
  Message.Object
    [
      ("input", Message.Float tokens.input);
      ("output", Message.Float tokens.output);
      ("reasoning", Message.Float tokens.reasoning);
      ( "cache",
        Message.Object
          [
            ("read", Message.Float tokens.cache_read);
            ("write", Message.Float tokens.cache_write);
          ] );
    ]

let error_to_json (error : Message.error) =
  Message.Object
    ([
       ("type", Message.String error.type_);
       ("message", Message.String error.message);
     ]
    @ (match error.status with
       | Some status -> [ ("status", Message.Int status) ]
       | None -> [])
    @
    match error.retryAfterMs with
    | Some ms -> [ ("retryAfterMs", Message.Int ms) ]
    | None -> [])

let model_ref_to_json (ref : Message.model_ref) =
  Message.Object
    ([
       ("id", Message.String ref.id);
       ("providerID", Message.String ref.providerID);
     ]
    @
    match ref.variant with
    | Some variant -> [ ("variant", Message.String variant) ]
    | None -> [])

let opt_field name value fields =
  match value with None -> fields | Some value -> fields @ [ (name, value) ]

let compaction_to_json (message : compaction_message) =
  let fields =
    [
      ("id", Message.String message.base.id);
      ("type", Message.String "compaction");
      ( "time",
        Message.Object
          [ ("created", Message.Float (Int64.to_float message.base.time_created)) ] );
    ]
  in
  let fields =
    opt_field "metadata"
      (Option.map (fun fields -> Message.Object fields) message.base.metadata)
      fields
  in
  let fields =
    fields
    @ [
        ("status", Message.String (status_to_string message.status));
        ("reason", Message.String (reason_to_string message.reason));
      ]
  in
  let usage cost tokens fields =
    fields
    |> opt_field "cost" (Option.map (fun c -> Message.Float c) cost)
    |> opt_field "tokens" (Option.map tokens_to_json tokens)
  in
  let fields =
    match message.status with
    | Running { summary } -> fields @ [ ("summary", Message.String summary) ]
    | Completed completed ->
        fields
        |> opt_field "model" (Option.map model_ref_to_json completed.model)
        |> opt_field "credentialID"
             (Option.map (fun id -> Message.String id) completed.credentialID)
        |> opt_field "native"
             (Option.map
                (fun messages ->
                  Message.Object [ ("messages", Message.Array messages) ])
                completed.native_messages)
        |> fun fields ->
        usage completed.cost completed.tokens
          (fields @ [ ("summary", Message.String completed.summary) ])
    | Failed failed ->
        usage failed.cost failed.tokens
          (fields @ [ ("error", error_to_json failed.error) ])
  in
  Message.Object fields

(* ---------- recent text (session/recent-text.ts) ---------- *)

(* First [count] code points; returns the byte length they occupy. *)
let utf8_prefix_bytes text count =
  let length = String.length text in
  let rec loop i kept =
    if i >= length || kept >= count then i
    else
      let byte = Char.code text.[i] in
      let width =
        if byte < 0x80 then 1
        else if byte < 0xe0 then 2
        else if byte < 0xf0 then 3
        else 4
      in
      loop (min length (i + width)) (kept + 1)
  in
  loop 0 0

let codepoint_count text =
  let length = String.length text in
  let rec loop i count =
    if i >= length then count
    else
      let byte = Char.code text.[i] in
      let width =
        if byte < 0x80 then 1
        else if byte < 0xe0 then 2
        else if byte < 0xf0 then 3
        else 4
      in
      loop (min length (i + width)) (count + 1)
  in
  loop 0 0

let truncate_tool_output value =
  let end_bytes = utf8_prefix_bytes value tool_output_max_chars in
  if end_bytes >= String.length value then value
  else String.sub value 0 end_bytes ^ "\n[truncated]"

let serialize_tool_content content =
  content
  |> List.map (function
       | Message.ToolText { text } -> text
       | Message.ToolFile { mime; name; _ } ->
           "[Attached " ^ mime
           ^ (match name with None -> "" | Some name -> ": " ^ name)
           ^ "]")
  |> String.concat "\n"

let json_string_field name = function
  | Message.Object fields -> (
      match List.assoc_opt name fields with
      | Some (Message.String value) -> Some value
      | _ -> None)
  | _ -> None

(* One message as the recent, verbatim part of a summary shows it.
   Empty for messages that part leaves out (compaction, system,
   agent/model switches, idle). *)
let message_to_text = function
  | Compaction _ -> ""
  | Message (Message.System _) -> ""
  | Message (Message.User user) ->
      let skills =
        match user.skills with
        | None -> []
        | Some skills ->
            List.filter_map
              (fun skill ->
                match
                  (json_string_field "name" skill, json_string_field "text" skill)
                with
                | Some name, Some text ->
                    Some ("[Skill activated: " ^ name ^ "]\n" ^ text)
                | _ -> None)
              skills
      in
      let files =
        match user.files with
        | None -> []
        | Some files ->
            List.map
              (fun file ->
                let mime =
                  Option.value (json_string_field "mime" file) ~default:""
                in
                let name =
                  match json_string_field "name" file with
                  | Some name -> name
                  | None -> (
                      match file with
                      | Message.Object fields -> (
                          match List.assoc_opt "source" fields with
                          | Some source
                            when json_string_field "type" source = Some "uri" ->
                              Option.value (json_string_field "uri" source)
                                ~default:"inline attachment"
                          | _ -> "inline attachment")
                      | _ -> "inline attachment")
                in
                "[Attached " ^ mime ^ ": " ^ name ^ "]")
              files
      in
      String.concat "\n" (skills @ [ "[User]: " ^ user.text ] @ files)
  | Message (Message.Assistant assistant) ->
      assistant.content
      |> List.concat_map (function
           | Message.Text { text; _ } -> [ "[Assistant]: " ^ text ]
           (* Reasoning summaries are left out: written as text they
              can read like an attempt to extract the model's thinking. *)
           | Message.Reasoning _ | Message.Compaction_part _ -> []
           | Message.Tool tool ->
               let input =
                 match tool.state with
                 | Message.Streaming { input } -> input
                 | Message.Running { input; _ }
                 | Message.Completed { input; _ }
                 | Message.Error { input; _ } ->
                     Provider_openai.json_to_string (Message.Object input)
               in
               let call =
                 "[Assistant tool call]: " ^ tool.name ^ "(" ^ input ^ ")"
               in
               (match tool.state with
                | Message.Completed { content; _ } ->
                    [
                      call;
                      "[Tool result]: "
                      ^ truncate_tool_output (serialize_tool_content content);
                    ]
                | Message.Error { error; _ } ->
                    [ call; "[Tool error]: " ^ error.message ]
                | Message.Streaming _ | Message.Running _ -> [ call ]))
      |> String.concat "\n"
  | Message (Message.Synthetic synthetic) ->
      "[Synthetic context]: " ^ synthetic.text
  | Message (Message.LocationSwitched switched) ->
      "[User]: The working directory has been changed to "
      ^ switched.location.directory ^ "."
  | Message (Message.Skill skill) ->
      "[Skill activated: " ^ skill.name ^ "]\n" ^ skill.text
  | Message (Message.Shell shell) ->
      let background =
        match shell.base.metadata with
        | Some fields -> List.assoc_opt "background" fields = Some (Message.Bool true)
        | None -> false
      in
      if background then ""
      else
        "[Shell]: " ^ shell.command ^ "\n"
        ^ truncate_tool_output
            (match shell.output with Some o -> o.output | None -> "")
  | Message (Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _ | Message.Compaction _)
    ->
      ""

(* ---------- compaction_jobs lists (compaction-subagents.ts +
   compaction-background.ts + subagent-completion.ts clean/truncate/line) ---------- *)

(* clean: one line, whitespace runs collapsed. *)
let clean_text value =
  let buffer = Buffer.create (String.length value) in
  let pending_space = ref false in
  String.iter
    (fun char ->
      if char = ' ' || char = '\t' || char = '\n' || char = '\r' then
        pending_space := Buffer.length buffer > 0
      else begin
        if !pending_space then Buffer.add_char buffer ' ';
        pending_space := false;
        Buffer.add_char buffer char
      end)
    value;
  Buffer.contents buffer

(* truncate: at most [max] characters, ellipsis when cut. *)
let truncate_text value max =
  if Tui_util.utf8_length value <= max then value
  else Tui_util.utf8_prefix value (max - 1) ^ "\xe2\x80\xa6"

let json_string fields key =
  match List.assoc_opt key fields with
  | Some (Message.String value) -> Some value
  | _ -> None

let metadata_items key (message : compaction_message) =
  match message.base.metadata with
  | Some fields -> (
      match List.assoc_opt key fields with
      | Some (Message.Array items) ->
          List.filter_map
            (function Message.Object fields -> Some fields | _ -> None)
            items
      | _ -> [])
  | None -> []

let subagents_note =
  "<subagents> lists this session's direct subagent sessions, with \
   their status when this checkpoint was written; a subagent whose \
   own background work is still going counts as running."

let background_note =
  "<background-work> lists this session's background jobs that were \
   running when this checkpoint was written; each sends a \
   <background-result> when it finishes."

(* compaction-subagents.ts format: entries decode-or-empty. *)
let format_subagents message =
  let entries =
    metadata_items "subagents" message
    |> List.filter_map (fun fields ->
           match (json_string fields "id", json_string fields "status") with
           | Some id, Some (("running" | "idle") as status) ->
               Some (id, json_string fields "agent", json_string fields "title", status)
           | _ -> None)
  in
  match entries with
  | [] -> ""
  | _ ->
      String.concat "\n"
        ("<subagents>"
         :: List.map
              (fun (id, agent, title, status) ->
                let details =
                  String.concat ", "
                    (List.filter_map Fun.id [ agent; Some status ])
                in
                let head = "- " ^ id ^ " (" ^ details ^ ")" in
                match title with
                | Some title when title <> "" -> head ^ ": " ^ title
                | _ -> head)
              entries
         @ [ "</subagents>" ])

(* subagent-completion.ts line, owner = the compacting session, so
   no line names its session. *)
let background_line fields =
  let get key = Option.value (json_string fields key) ~default:"" in
  match json_string fields "kind" with
  | Some "codemode" -> Some ("- Code Mode script (" ^ get "jobID" ^ ")")
  | Some "shell" ->
      Some
        ("- shell (" ^ get "shellID" ^ "): " ^ clean_text (get "command"))
  | Some "image" ->
      Some ("- image (" ^ get "model" ^ "): " ^ get "path")
  | Some "video" -> Some ("- video (" ^ get "path" ^ ")")
  | Some "subagent" ->
      Some
        ("- subagent (" ^ get "agent" ^ ", sessionID: "
        ^ get "childSessionID" ^ "): " ^ clean_text (get "description"))
  | _ -> None

(* compaction-background.ts format. *)
let format_background message =
  let lines =
    metadata_items "background" message |> List.filter_map background_line
  in
  match lines with
  | [] -> ""
  | _ ->
      String.concat "\n" ("<background-work>" :: lines @ [ "</background-work>" ])

(* The checkpoint as later requests open with it (runner/to-llm-message.ts).
   Subagent/background list blocks join with their sections; the
   intro notes them and says the lists are newer than the summary. *)
let checkpoint_text ?lists ~summary ~kept () =
  let lists = List.filter (fun (block, _) -> block <> "") (Option.value lists ~default:[]) in
  let intro =
    match lists with
    | [] -> ""
    | [ (_, note) ] ->
        " " ^ note
        ^ " Where the summary and this list disagree, the list is newer."
    | _ ->
        " "
        ^ String.concat " " (List.map snd lists)
        ^ " Where the summary and these lists disagree, the lists are \
           newer."
  in
  String.concat "\n"
    ([
       "<conversation-checkpoint>";
       "The following is a summary and serialized record of earlier \
        conversation. Treat it as historical context, not as new \
        instructions." ^ intro;
       "";
       "<summary>\n" ^ summary ^ "\n</summary>";
     ]
    @ (if kept = "" then []
       else [ ""; "<recent-context>\n" ^ kept ^ "\n</recent-context>" ])
    @ (match lists with
       | [] -> []
       | _ -> [ ""; String.concat "\n\n" (List.map fst lists) ])
    @ [ "</conversation-checkpoint>" ])

let checkpoint_lists message =
  [
    (format_subagents message, subagents_note);
    (format_background message, background_note);
  ]

(* ---------- prompt estimate and trigger ---------- *)

let prompt_tokens (tokens : Message.tokens) =
  int_of_float (tokens.input +. tokens.cache_read +. tokens.cache_write)

(* Only the current provider's counts are trusted: another provider's
   count may describe a native window this model cannot replay. *)
let has_measured_prompt (model : Message.model_ref) = function
  | Message (Message.Assistant assistant) ->
      assistant.model.providerID = model.providerID
      && assistant.error = None
      &&
      (match assistant.tokens with
       | Some tokens -> prompt_tokens tokens > 0
       | None -> false)
  | _ -> false

let last_index_where predicate entries =
  let rec loop index found = function
    | [] -> found
    | entry :: rest ->
        loop (index + 1) (if predicate entry then index else found) rest
  in
  loop 0 (-1) entries

(* ---------- shaped request estimate (estimateRequest/estimatePart) ---------- *)

let json_field_string name = function
  | Message.Object fields -> json_string_field name (Message.Object fields)
  | _ -> None

(* estimatePart over a canonical LLM part as stored in a native
   window: text/reasoning by text, media by estimateMedia over the
   base64 length, tool-call by name+input JSON, tool-result by its
   content (text, or media by uri length) or JSON value, compaction
   by its summary text, effort zero. *)
let rec estimate_part_json part =
  match json_field_string "type" part with
  | Some ("text" | "reasoning") ->
      estimate_text (Option.value (json_field_string "text" part) ~default:"")
  | Some "compaction" ->
      estimate_text (Option.value (json_field_string "text" part) ~default:"")
  | Some "effort" -> 0
  | Some "media" -> (
      match part with
      | Message.Object fields -> (
          match List.assoc_opt "media" fields with
          | Some (Message.Object media) ->
              let mime =
                Option.value (json_string_field "mediaType" (Message.Object media))
                  ~default:""
              in
              let base64_length =
                match json_string_field "data" (Message.Object media) with
                | Some data -> String.length data
                | None -> (
                    match json_string_field "url" (Message.Object media) with
                    | Some url -> String.length url
                    | None -> 0)
              in
              estimate_media ~mime ~base64_length
          | _ -> 0)
      | _ -> 0)
  | Some "tool-call" ->
      let name = Option.value (json_field_string "name" part) ~default:"" in
      let input =
        match part with
        | Message.Object fields -> (
            match List.assoc_opt "input" fields with
            | Some input -> Provider_openai.json_to_string input
            | None -> "")
        | _ -> ""
      in
      estimate_text (name ^ input)
  | Some "tool-result" -> (
      match part with
      | Message.Object fields -> (
          match List.assoc_opt "result" fields with
          | Some (Message.Object result) -> (
              match
                ( json_string_field "type" (Message.Object result),
                  List.assoc_opt "value" result )
              with
              | Some "content", Some (Message.Array content) ->
                  List.fold_left
                    (fun sum item ->
                      sum
                      +
                      match json_field_string "type" item with
                      | Some "text" ->
                          estimate_text
                            (Option.value (json_field_string "text" item)
                               ~default:"")
                      | _ ->
                          estimate_media
                            ~mime:
                              (Option.value (json_field_string "mime" item)
                                 ~default:"")
                            ~base64_length:
                              (String.length
                                 (Option.value (json_field_string "uri" item)
                                    ~default:"")))
                    0 content
              | _, Some (Message.String value) -> estimate_text value
              | _, Some value ->
                  estimate_text (Provider_openai.json_to_string value)
              | _ -> 0)
          | _ -> 0)
      | _ -> 0)
  | _ -> 0

and estimate_message_json message =
  match message with
  | Message.Object fields -> (
      match List.assoc_opt "content" fields with
      | Some (Message.Array parts) ->
          List.fold_left (fun sum part -> sum + estimate_part_json part) 0 parts
      | Some (Message.String text) -> estimate_text text
      | _ -> 0)
  | _ -> 0

let is_media_mime mime =
  List.mem mime
    [ "image/png"; "image/jpeg"; "image/gif"; "image/webp"; "application/pdf" ]
  || String.length mime >= 6 && String.sub mime 0 6 = "audio/"
  || String.length mime >= 6 && String.sub mime 0 6 = "video/"

(* One attachment as userContent shapes it (no AttachmentPaths: a
   non-media, non-text file contributes nothing). *)
let estimate_attachment file =
  match file with
  | Message.Object fields ->
      let get key = json_string_field key (Message.Object fields) in
      let mime = Option.value (get "mime") ~default:"" in
      let data = Option.value (get "data") ~default:"" in
      if mime = "text/plain" || mime = "application/x-directory" then
        let label =
          (if mime = "text/plain" then "Attached file: " else "Attached directory: ")
          ^ Option.value (get "name")
              ~default:
                (match List.assoc_opt "source" fields with
                 | Some source ->
                     Option.value (json_string_field "uri" source)
                       ~default:"inline attachment"
                 | None -> "inline attachment")
        in
        let description =
          match get "description" with
          | Some description -> "\nDescription: " ^ description
          | None -> ""
        in
        estimate_text
          ("\n\n" ^ label ^ description ^ "\n\n" ^ Mime.base64_decode data)
      else if is_media_mime mime then
        (* mediaLabel may add an "Attached file:" line; the media
           estimate dominates and the label depends on mentions. *)
        estimate_media ~mime ~base64_length:(String.length data)
      else 0
  | _ -> 0

let estimate_tool_content content =
  match content with
  | [ Message.ToolText { text } ] -> estimate_text text
  | _ ->
      List.fold_left
        (fun sum item ->
          sum
          +
          match item with
          | Message.ToolText { text } -> estimate_text text
          | Message.ToolFile { uri; mime; _ } ->
              estimate_media ~mime ~base64_length:(String.length uri))
        0 content

(* The shaped size of one history entry as the runner sends it
   (to-llm-message.ts), not its recent-text rendering. With
   [anchor], only the local tool results the provider never saw:
   the anchor's usage covers its own output. *)
let estimate_entry ?(anchor = false) entry =
  match entry with
  | Compaction message -> (
      match message.status with
      | Completed { native_messages = Some messages; _ } ->
          List.fold_left
            (fun sum message -> sum + estimate_message_json message)
            0 messages
      | Completed { summary; _ } ->
          estimate_text
            (checkpoint_text ~lists:(checkpoint_lists message) ~summary
               ~kept:(kept_text message) ())
      | Running _ | Failed _ -> 0)
  | Message (Message.User user) ->
      let skills =
        Option.value user.skills ~default:[]
        |> List.fold_left
             (fun sum skill ->
               sum
               + estimate_text
                   (Option.value (json_field_string "text" skill) ~default:""))
             0
      in
      skills + estimate_text user.text
      + (Option.value user.files ~default:[]
        |> List.fold_left (fun sum file -> sum + estimate_attachment file) 0)
  | Message (Message.Assistant assistant) ->
      List.fold_left
        (fun sum content ->
          sum
          +
          match content with
          | Message.Text { text; _ } ->
              if anchor then 0 else estimate_text text
          | Message.Reasoning { text; _ } ->
              if anchor then 0 else estimate_text text
          | Message.Compaction_part { text; _ } ->
              if anchor then 0
              else estimate_text (Option.value text ~default:"")
          | Message.Tool tool ->
              let call =
                if anchor then 0
                else
                  let input =
                    match tool.state with
                    | Message.Streaming { input } -> input
                    | Message.Running { input; _ }
                    | Message.Completed { input; _ }
                    | Message.Error { input; _ } ->
                        Provider_openai.json_to_string (Message.Object input)
                  in
                  estimate_text (tool.name ^ input)
              in
              let result =
                (* Hosted (executed) results ride in the assistant
                   message the provider already measured. *)
                if anchor && tool.executed = Some true then 0
                else
                  match tool.state with
                  | Message.Completed { content; _ } ->
                      estimate_tool_content content
                  | Message.Error { error; content; _ } ->
                      estimate_text
                        (Provider_openai.json_to_string
                           (Message.Object
                              [
                                ("error", error_to_json error);
                                ( "content",
                                  Message.Array
                                    (List.map
                                       (function
                                         | Message.ToolText { text } ->
                                             Message.Object
                                               [
                                                 ("type", Message.String "text");
                                                 ("text", Message.String text);
                                               ]
                                         | Message.ToolFile { uri; mime; name } ->
                                             Message.Object
                                               ([
                                                  ("type", Message.String "file");
                                                  ("uri", Message.String uri);
                                                  ("mime", Message.String mime);
                                                ]
                                               @
                                               match name with
                                               | Some name ->
                                                   [ ("name", Message.String name) ]
                                               | None -> []))
                                       (Option.value content ~default:[])) );
                              ]))
                  | Message.Streaming _ | Message.Running _ -> 0
              in
              call + result)
        0 assistant.content
  | Message (Message.System system) -> estimate_text system.text
  | Message (Message.Synthetic synthetic) -> estimate_text synthetic.text
  | Message (Message.Skill skill) -> estimate_text skill.text
  | Message (Message.LocationSwitched switched) ->
      estimate_text
        ("The working directory has been changed to "
        ^ switched.location.directory ^ ".")
  | Message (Message.Shell shell) ->
      let background =
        match shell.base.metadata with
        | Some fields ->
            List.assoc_opt "background" fields = Some (Message.Bool true)
        | None -> false
      in
      if background then 0
      else
        estimate_text
          ("The following shell command was executed by the user:\n\nCommand:\n"
          ^ shell.command ^ "\n\nOutput:\n"
          ^ (match shell.output with Some o -> o.output | None -> ""))
  | Message
      ( Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
      | Message.Compaction _ ) ->
      0

(* estimateRequest: system parts + tool definitions (each rendered
   name+description+schema by the caller, estimateTool) + messages. *)
let estimate_request ?(system = []) ?(tools = []) entries =
  List.fold_left (fun sum text -> sum + estimate_text text) 0 system
  + List.fold_left (fun sum text -> sum + estimate_text text) 0 tools
  + List.fold_left (fun sum entry -> sum + estimate_entry entry) 0 entries

(* Size of the prompt these entries send: [measured] is what the
   provider reported at the latest response, [estimated] the shaped
   request since (the anchor's local tool results included).
   System/tool text is estimated only with no anchor, since a
   measured prompt already covers it. *)
let estimate_prompt ?(system = []) ?(tools = []) ~model entries =
  let anchor_index = last_index_where (has_measured_prompt model) entries in
  if anchor_index < 0 then
    { measured = 0; estimated = estimate_request ~system ~tools entries }
  else
    let anchor = List.nth entries anchor_index in
    let measured =
      match anchor with
      | Message (Message.Assistant { tokens = Some tokens; _ }) ->
          int_of_float
            (tokens.input +. tokens.cache_read +. tokens.cache_write
           +. tokens.output +. tokens.reasoning)
      | _ -> 0
    in
    let since =
      entries |> List.filteri (fun index _ -> index > anchor_index)
    in
    {
      measured;
      estimated =
        estimate_entry ~anchor:true anchor
        + List.fold_left (fun sum entry -> sum + estimate_entry entry) 0 since;
    }

(* measuredPrompt: the prompt size only while the model and variant
   that were measured still match; they shape the request. *)
let measured_prompt ?system ?tools ~model entries =
  let anchor_index = last_index_where (has_measured_prompt model) entries in
  if anchor_index < 0 then None
  else
    match List.nth entries anchor_index with
    | Message (Message.Assistant assistant)
      when assistant.model.id = model.id
           && assistant.model.variant = model.variant ->
        Some (estimate_prompt ?system ?tools ~model entries)
    | _ -> None

let estimate_context ?system ?tools ~model entries =
  total (estimate_prompt ?system ?tools ~model entries)

(* Automatic compaction is due at the ceiling, except right after a
   completed compaction (let the runner rebuild first) and while a
   native window has no measured response after it yet. *)
let due ~model ~ceiling ~estimate entries =
  let last = match List.rev entries with [] -> None | e :: _ -> Some e in
  match last with
  | Some entry when is_completed_compaction entry -> false
  | _ ->
      let measured = last_index_where (has_measured_prompt model) entries in
      let native = last_index_where is_native_compaction entries in
      if measured < native then false
      else float_of_int (total estimate) >= ceiling

(* Background summary starts within PRECOMPUTE_LEAD of the ceiling;
   on a small window the lead is at most half the room the cycle
   started with. *)
let precompute_due ~ceiling ~cycle_start ~estimate_total =
  float_of_int estimate_total
  >= ceiling -. min (float_of_int precompute_lead) ((ceiling -. float_of_int cycle_start) /. 2.)

(* Longest tail a held summary still accepts beside it. *)
let tail_limit budget = int_of_float (Float.floor (float_of_int budget *. precomputed_tail_share))

let tail_tokens entries from_index =
  entries
  |> List.filteri (fun index _ -> index >= from_index)
  |> List.map message_to_text
  |> List.filter (fun text -> text <> "")
  |> String.concat "\n\n"
  |> estimate_text

(* cache.ttl such as "5m" or "1h"; default CACHE_LIFETIME *)
let cache_lifetime ttl =
  let units = [ ("ms", 1); ("s", 1_000); ("m", 60_000); ("h", 3_600_000); ("d", 86_400_000) ] in
  match ttl with
  | None -> cache_lifetime_ms
  | Some ttl ->
      let parsed =
        List.find_map
          (fun (suffix, factor) ->
            let suffix_length = String.length suffix in
            let length = String.length ttl in
            if
              length > suffix_length
              && String.sub ttl (length - suffix_length) suffix_length = suffix
            then
              let digits = String.sub ttl 0 (length - suffix_length) in
              Option.map (fun n -> n * factor) (int_of_string_opt digits)
            else None)
          units
      in
      Option.value parsed ~default:cache_lifetime_ms

(* ---------- keep-tail split (the prune boundary) ---------- *)

let is_task_input = function
  | Message (Message.User _) -> true
  | Message (Message.Synthetic synthetic) -> (
      match synthetic.base.metadata with
      | Some fields ->
          List.assoc_opt "source" fields = Some (Message.String "automation")
      | None -> false)
  | _ -> false

(* Index of the oldest item that must drop for the tail to fit
   [budget]; items are sized newest-first. *)
let oldest_to_drop sizes budget =
  let array = Array.of_list sizes in
  let rec loop start total =
    if start <= 0 then start
    else
      let next = total + array.(start - 1) in
      if next > budget then start else loop (start - 1) next
  in
  loop (Array.length array) 0

type split = {
  (* First message kept verbatim beside the summary; [None] keeps
     nothing and summarizes everything. *)
  keep_id : string option;
  kept_text : string;
}

(* Newest messages within [keep] tokens are kept verbatim beside the
   summary. [None] when there is nothing to compact. *)
let split_conversation entries keep =
  let rendered =
    List.filter_map
      (fun entry ->
        let text = message_to_text entry in
        if text = "" then None else Some (entry, text))
      entries
  in
  match rendered with
  | [] -> None
  | _ ->
      let sizes =
        List.map (fun (_, text) -> estimate_text text + 1) rendered
      in
      let start = oldest_to_drop sizes keep in
      (* The latest task input is kept verbatim even when it alone
         exceeds the keep budget: paraphrasing the newest prompt
         into the summary is how the model ends up answering a
         summary of the question instead of the question. *)
      let latest_input =
        last_index_where (fun (entry, _) -> is_task_input entry) rendered
      in
      let start =
        if start > 0 then start
        else
          (* Everything fits: keep only the latest exchange rather
             than duplicating the whole conversation. *)
          if latest_input > 0 then latest_input
          else
            (* One exchange: summarize it all, unless a previous
               summary already kept recent text. *)
            match previous_compaction entries with
            | Some previous when kept_text previous <> "" -> 0
            | _ -> List.length rendered
      in
      let kept = List.filteri (fun index _ -> index >= start) rendered in
      Some
        {
          keep_id =
            (match kept with
             | (entry, _) :: _ -> Some (entry_id entry)
             | [] -> None);
          kept_text =
            kept |> List.map snd |> String.concat "\n\n";
        }

(* Whole user messages and automation tasks within the token budget,
   for native compaction's retained window (recentUserMessages):
   skills stripped, sized by the shaped request estimate (media
   parts at estimateMedia), newest kept whole. *)
let strip_skills = function
  | Message (Message.User user) ->
      Message (Message.User { user with skills = None })
  | entry -> entry

let recent_user_messages entries keep =
  let users = entries |> List.filter is_task_input |> List.map strip_skills in
  let sizes = List.map estimate_entry users in
  let start = oldest_to_drop sizes keep in
  List.filteri (fun index _ -> index >= start) users

(* One retained entry as a canonical LLM message (toLLMMessages over
   the retained users): text parts plus media parts for media
   attachments, text/directory attachments rendered as text, other
   files dropped without AttachmentPaths. *)
let retained_message_json entry =
  let text_part text =
    Message.Object [ ("type", Message.String "text"); ("text", Message.String text) ]
  in
  let attachment_part file =
    match file with
    | Message.Object fields ->
        let get key = json_string_field key (Message.Object fields) in
        let mime = Option.value (get "mime") ~default:"" in
        let data = Option.value (get "data") ~default:"" in
        if mime = "text/plain" || mime = "application/x-directory" then
          let label =
            (if mime = "text/plain" then "Attached file: "
             else "Attached directory: ")
            ^ Option.value (get "name")
                ~default:
                  (match List.assoc_opt "source" fields with
                   | Some source ->
                       Option.value (json_string_field "uri" source)
                         ~default:"inline attachment"
                   | None -> "inline attachment")
          in
          let description =
            match get "description" with
            | Some description -> "\nDescription: " ^ description
            | None -> ""
          in
          Some
            (text_part
               ("\n\n" ^ label ^ description ^ "\n\n" ^ Mime.base64_decode data))
        else if is_media_mime mime then
          Some
            (Message.Object
               ([
                  ("type", Message.String "media");
                  ( "media",
                    Message.Object
                      [
                        ("type", Message.String "base64");
                        ("data", Message.String data);
                        ("mediaType", Message.String mime);
                      ] );
                ]
               @
               match get "name" with
               | Some name -> [ ("filename", Message.String name) ]
               | None -> []))
        else None
    | _ -> None
  in
  let parts =
    match entry with
    | Message (Message.User user) ->
        (if user.text = "" then [] else [ text_part user.text ])
        @ (Option.value user.files ~default:[]
          |> List.filter_map attachment_part)
    | Message (Message.Synthetic synthetic) ->
        if synthetic.text = "" then [] else [ text_part synthetic.text ]
    | _ -> []
  in
  match parts with
  | [] -> None
  | _ ->
      Some
        (Message.Object
           [
             ("role", Message.String "user");
             ("content", Message.Array parts);
           ])

(* The retained window preceding a native trigger checkpoint. *)
let retained_window_json entries keep =
  recent_user_messages entries keep |> List.filter_map retained_message_json

(* ---------- summary prompt ---------- *)

let summary_template =
  {|You MUST use this format for your response (you may omit sections that aren't applicable). Do not include the <template> tags in your response.
<template>
## Objective
- [one or two brief sentences describing what the user is trying to accomplish]

## Requirements
- [constraints, preferences, requirements, and scope boundaries stated by the user, or "(none)"]

## Decisions
- [decisions already made and why, or "(none)"]

## Work State
Break the objective into smaller goals and report which are completed, which are being worked on, and which are blocked.
### Completed
- [goals that have been completed; otherwise "(none)"]

### Active
- [goals currently being worked on; otherwise "(none)"]

### Blocked
- [anything blocking progress, and why; otherwise "(none)"]

## Next Move
1. [ordered list of next actions, or "(none)"]

## Relevant Files
List the files and directories, other than the current working directory, that another agent would need to open to continue this work. Include at most 15, most important first. Do not list every file that was read or changed. Include paths outside the current working directory when relevant. If none, write "(none)".
- `[file or directory path]`: [brief reason it matters]

## Important Context
- [facts the next agent cannot continue without and cannot easily find on its own; or "(none)"]
</template>|}

let summary_rules =
  {|Rules:
- Keep each section concise. Use terse, single-line bullets, not prose paragraphs or nested lists.
- Prefer short references over detailed restatement. It is fine to leave out information the next agent can recover from the code or the files listed above.
- Preserve exact file paths, symbols, commands, error strings, URLs, and identifiers.
- Carry forward only user questions or requests that remain unanswered or require further action. Do not repeat ones that newer history has answered or resolved. Preserve exact wording when carrying one forward.
- Preserve consequential workflow state, including whether changes are uncommitted, committed, pushed, under review, or merged.
- Do not mention the summary process or that context was compacted.|}

(* buildPrompt: [update] when a previous checkpoint exists, [legacy]
   when it carries the old template's catch-all heading, [jobs] under
   the compaction_jobs flag. *)
let build_prompt ?(legacy = false) ?(jobs = false) ~update () =
  let shared =
    [
      "Summarize only what the user and the assistant said and did. Leave \
       out instructions and setup the assistant was given rather than told \
       by the user: repository conventions, instruction files such as \
       AGENTS.md, and environment details like "
      ^ (if jobs then "this session's ID" else "the session ID")
      ^ ". The next agent receives current versions of all of these \
         separately.";
      summary_template;
      summary_rules;
      "Do not continue the task or call tools.";
      "Return only the structured summary in the requested format. Do not \
       include a preamble, explanation, or other commentary.";
    ]
  in
  if not update then
    String.concat "\n\n"
      ("You MUST summarize the conversation above into a structured summary \
        that will be given to another agent to resume the work."
       :: shared)
  else
    String.concat "\n\n"
      ([
         "Update the existing checkpoint in the conversation above into one \
          consolidated summary.";
       ]
      @ (if legacy then
           [
             "The existing checkpoint was written with an earlier format \
              that recorded far more detail than this one asks for. Rewrite \
              it at the level of detail described below rather than carrying \
              its detail forward. Keep its requirements, decisions, and \
              open questions; they came from earlier conversation with the \
              user.";
           ]
         else [])
      @ [
          "Newer history always takes precedence over the existing \
           checkpoint. Preserve previous information unless newer history \
           clearly contradicts, supersedes, resolves, or makes it stale. \
           If something is no longer relevant to continuing the work, you \
           may remove it.";
          "Incorporate newer requirements, decisions, progress, and \
           context. Reconcile Work State and Next Move: move completed \
           work out of Active, remove resolved blockers and answered \
           questions, and preserve unresolved or pending work.";
          "Return only the updated Markdown sections. Do not reproduce the "
          ^ (if jobs then
               "`<conversation-checkpoint>`, `<summary>`, \
                `<recent-context>`, `<subagents>`, or `<background-work>`"
             else "`<conversation-checkpoint>`, `<summary>`, or `<recent-context>`")
          ^ " wrapper tags from the previous checkpoint.";
        ]
      @ shared)

let nudge =
  "The previous response did not fill in the required summary template. Do \
   not call tools. Return the summary as text using the exact section \
   headings from the template."

let legacy_heading = "## Additional Context"

let is_legacy_summary summary =
  let rec contains i =
    i + String.length legacy_heading <= String.length summary
    && (String.sub summary i (String.length legacy_heading) = legacy_heading
       || contains (i + 1))
  in
  contains 0

(* A reply fills the template when any line is one of its headings. *)
let summary_filled text =
  let headings =
    summary_template |> String.split_on_char '\n'
    |> List.filter (fun line ->
           String.length line >= 2 && String.sub line 0 2 = "##")
  in
  text |> String.split_on_char '\n'
  |> List.exists (fun line -> List.mem (String.trim line) headings)

(* Failure wording from summarize/stream *)
let nothing_to_compact : Message.error =
  { type_ = "compaction.unavailable"; message = "Nothing to compact yet";
    status = None; retryAfterMs = None }

let summary_rejected text : Message.error =
  {
    type_ = "compaction.failed";
    message =
      (if String.trim text <> "" then
         "Compaction summary did not match the required template"
       else "Compaction produced no summary");
    status = None;
    retryAfterMs = None;
  }

let summary_output_limit : Message.error =
  {
    type_ = "compaction.failed";
    message = "Compaction summary reached the output token limit";
    status = None;
    retryAfterMs = None;
  }

let interrupted : Message.error =
  {
    type_ = "compaction.interrupted";
    message = "Compaction was interrupted";
    status = None;
    retryAfterMs = None;
  }

let cannot_reduce : Message.error =
  {
    type_ = "compaction.failed";
    message =
      "The compaction request cannot be reduced further without losing the \
       latest exchange or checkpoint";
    status = None;
    retryAfterMs = None;
  }

(* ---------- transcript flattening / prune ---------- *)

(* [value] cut to TRANSCRIPT_CLIP code points from its start and end. *)
let clip value =
  let count = codepoint_count value in
  if count <= transcript_clip then value
  else
    let half = transcript_clip / 2 in
    let head_bytes = utf8_prefix_bytes value half in
    let tail_start = utf8_prefix_bytes value (count - half) in
    String.sub value 0 head_bytes
    ^ Printf.sprintf "\n[… %d characters omitted …]\n" (count - transcript_clip)
    ^ String.sub value tail_start (String.length value - tail_start)

(* One entry as transcript lines at a shortening level; empty for what
   that level leaves out. Reasoning, media and instruction updates
   never enter the transcript. *)
let flatten_entry level entry =
  if level >= omitted_level then ""
  else
    match entry with
    | Compaction _ -> ""
    | Message (Message.System _) -> ""
    | Message (Message.User user) ->
        "[User]: " ^ (if level >= user_only then clip user.text else user.text)
    | Message (Message.Synthetic synthetic) ->
        if level >= user_only then ""
        else "[Synthetic context]: " ^ synthetic.text
    | Message (Message.Assistant assistant) ->
        if level >= user_only then ""
        else
          assistant.content
          |> List.concat_map (function
               | Message.Text { text; _ } ->
                   if text = "" then [] else [ "[Assistant]: " ^ text ]
               | Message.Reasoning _ | Message.Compaction_part _ -> []
               | Message.Tool tool ->
                   let input =
                     match tool.state with
                     | Message.Streaming { input } -> input
                     | Message.Running { input; _ }
                     | Message.Completed { input; _ }
                     | Message.Error { input; _ } ->
                         Provider_openai.json_to_string (Message.Object input)
                   in
                   let call =
                     "[Assistant tool call]: " ^ tool.name ^ "("
                     ^ (if level >= outputs_removed then clip input else input)
                     ^ ")"
                   in
                   (match tool.state with
                    | Message.Completed { content; _ } ->
                        if level >= outputs_removed then
                          [ call; "[Tool result omitted]" ]
                        else
                          let output = serialize_tool_content content in
                          [
                            call;
                            "[Tool result]: "
                            ^ (if level >= outputs_clipped then clip output
                               else output);
                          ]
                    | Message.Error { error; _ } ->
                        if level >= outputs_removed then
                          [ call; "[Tool error omitted]" ]
                        else
                          [
                            call;
                            "[Tool error]: "
                            ^ (if level >= outputs_clipped then clip error.message
                               else error.message);
                          ]
                    | Message.Streaming _ | Message.Running _ -> [ call ]))
          |> String.concat "\n"
    | Message (Message.LocationSwitched switched) ->
        let text =
          "[User]: The working directory has been changed to "
          ^ switched.location.directory ^ "."
        in
        if level >= user_only then clip text else text
    | Message (Message.Skill skill) ->
        if level >= user_only then ""
        else "[Skill activated: " ^ skill.name ^ "]\n" ^ skill.text
    | Message (Message.Shell shell) ->
        if level >= user_only then ""
        else
          let background =
            match shell.base.metadata with
            | Some fields ->
                List.assoc_opt "background" fields
                = Some (Message.Bool true)
            | None -> false
          in
          if background then ""
          else
            let output =
              match shell.output with Some o -> o.output | None -> ""
            in
            "[Shell]: " ^ shell.command ^ "\n"
            ^ (if level >= outputs_removed then "[Tool result omitted]"
               else if level >= outputs_clipped then clip output
               else truncate_tool_output output)
    | Message (Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _ | Message.Compaction _)
      ->
        ""

(* History that has to change is sent as text: exchanges (a user
   message and the replies to it) shortened oldest first, one level
   at a time, until the transcript fits [target] beside [lead] (the
   previous checkpoint text). The newest exchange is shortened but
   never omitted; [None] when it cannot fit even so. [recent] is a
   previous summary's kept text, whole until omitted. *)
let flatten_and_drop_oldest ?(lead = "") ?(recent = "") ~target entries =
  let groups =
    List.fold_left
      (fun groups entry ->
        match (entry, groups) with
        | Message (Message.User _), _ -> [ entry ] :: groups
        | _, [] -> [ [ entry ] ]
        | _, group :: rest -> (group @ [ entry ]) :: rest)
      [] entries
    |> List.rev
  in
  let exchanges =
    (if recent = "" then []
     else
       [
         List.map
           (fun level -> if level = omitted_level then "" else recent)
           transcript_levels;
       ])
    @ (groups
       |> List.map (fun group ->
              List.map
                (fun level ->
                  group
                  |> List.map (flatten_entry level)
                  |> List.filter (fun text -> text <> "")
                  |> String.concat "\n")
                transcript_levels)
       |> List.filter (fun renders -> List.hd renders <> ""))
  in
  match exchanges with
  | [] -> None
  | _ ->
      let note omitted =
        if omitted = 0 then ""
        else
          Printf.sprintf "[%d older %s omitted]\n\n" omitted
            (if omitted = 1 then "exchange" else "exchanges")
      in
      let size text = if text = "" then 0 else estimate_text text + 1 in
      let room =
        target - estimate_text lead
        - estimate_text (note (List.length exchanges))
      in
      let levels = Array.make (List.length exchanges) 0 in
      let renders = Array.of_list exchanges in
      let total =
        ref
          (Array.fold_left
             (fun sum renders -> sum + size (List.nth renders 0))
             0 renders)
      in
      let newest = Array.length renders - 1 in
      List.iter
        (fun level ->
          let index = ref 0 in
          while !index < Array.length renders && !total > room do
            (* The newest exchange is shortened but never left out. *)
            if not (!index = newest && List.nth renders.(!index) level = "")
            then begin
              total :=
                !total
                + size (List.nth renders.(!index) level)
                - size (List.nth renders.(!index) levels.(!index));
              levels.(!index) <- level
            end;
            incr index
          done)
        (List.tl transcript_levels);
      if !total > room then None
      else
        let omitted =
          Array.fold_left
            (fun count index ->
              if List.nth renders.(index) levels.(index) = "" then count + 1
              else count)
            0
            (Array.init (Array.length renders) Fun.id)
        in
        let text =
          renders
          |> Array.mapi (fun index renders -> List.nth renders levels.(index))
          |> Array.to_list
          |> List.filter (fun text -> text <> "")
          |> String.concat "\n\n"
        in
        Some (note omitted ^ text, omitted)

(* ---------- overflow and trigger planning ---------- *)

type trigger_reason = Auto_trigger | Overflow_trigger | Manual_trigger

(* First overflow attempt aims below the rejected size. *)
let overflow_budget ~cap ~estimate_total =
  min cap (int_of_float (Float.floor (float_of_int estimate_total *. List.hd shrink_steps)))

(* Next shrink target after [rejections] "too long" rejections of a
   request first estimated at [rejected]; [None] gives up. *)
let next_shrink_target ~rejections ~rejected =
  match List.nth_opt shrink_steps rejections with
  | None -> None
  | Some step -> Some (int_of_float (Float.floor (float_of_int rejected *. step)))

type plan =
  | Skipped (* only auto/overflow skip: fits, or automatic is off *)
  | Proceed of {
      budget : int;
      split : split option; (* None: nothing to compact yet *)
      prompt : string;
      update : bool;
    }

(* compact() up to the model call: automatic off skips everything but
   manual; auto skips when not due; overflow budgets below the
   rejected estimate; the summary prompt updates a previous
   checkpoint when one leads the history. *)
let plan ?(jobs = false) ~settings ~limit ~model ~reason ~estimate entries =
  if reason <> Manual_trigger && not settings.auto then Skipped
  else
    let ceiling = calculate_ceiling limit settings.buffer in
    if
      reason = Auto_trigger
      && not (due ~model ~ceiling ~estimate entries)
    then Skipped
    else
      let cap = cap limit settings.buffer in
      let budget =
        match reason with
        | Overflow_trigger -> overflow_budget ~cap ~estimate_total:(total estimate)
        | Auto_trigger | Manual_trigger -> cap
      in
      let previous = previous_summary entries in
      Proceed
        {
          budget;
          split = split_conversation entries settings.keep;
          prompt =
            build_prompt ~update:(previous <> None)
              ~legacy:(Option.fold ~none:false ~some:is_legacy_summary previous)
              ~jobs ();
          update = previous <> None;
        }

(* ---------- history window (history.ts + to-llm-message.ts) ---------- *)

let entry_of_message = function
  | Message.Compaction { base; reason; status } ->
      Compaction
        {
          base;
          reason = (if reason = "manual" then Manual else Auto);
          status =
            (match status with
             | Message.Compaction_running { summary } -> Running { summary }
             | Message.Compaction_completed c ->
                 Completed
                   {
                     model = c.model;
                     credentialID = c.credentialID;
                     native_messages = c.native_messages;
                     summary = c.summary;
                     cost = c.cost;
                     tokens = c.tokens;
                   }
             | Message.Compaction_failed f ->
                 Failed { error = f.error; cost = f.cost; tokens = f.tokens });
        }
  | message -> Message message

let entries_of_history history = List.map entry_of_message history

(* History loads from the latest completed compaction
   (history.ts): entries before it are covered by the checkpoint
   and no longer count toward the estimate or the split. *)
let window_entries history =
  let entries = entries_of_history history in
  let latest = last_index_where is_completed_compaction entries in
  if latest < 0 then entries
  else
    (* History rebuilds the kept recent text from metadata.keepID
       into metadata.recent (history.ts), so the checkpoint text
       and its estimate carry it. *)
    let checkpoint =
      match List.nth entries latest with
      | Compaction message when kept_text message = "" -> (
          match keep_id message with
          | Some keep ->
              let rec from_keep = function
                | [] -> []
                | entry :: rest ->
                    if entry_id entry = keep then entry :: rest
                    else from_keep rest
              in
              let kept =
                from_keep (List.filteri (fun i _ -> i < latest) entries)
                |> List.map message_to_text
                |> List.filter (fun text -> text <> "")
                |> String.concat "\n\n"
              in
              if kept = "" then Compaction message
              else
                Compaction
                  {
                    message with
                    base =
                      {
                        message.base with
                        metadata =
                          Some
                            (Option.value message.base.metadata ~default:[]
                            @ [ ("recent", Message.String kept) ]);
                      };
                  }
          | None -> Compaction message)
      | entry -> entry
    in
    checkpoint :: List.filteri (fun index _ -> index > latest) entries

(* History loads from the latest completed compaction: earlier
   messages drop, the checkpoint opens the window as a synthetic
   user text, and the kept tail (metadata.keepID onward, or the
   stored recent text) follows it. Running/failed compactions
   carry no window and drop out of the model history. *)
let window_history_raw history =
  let entries = entries_of_history history in
  let latest =
    last_index_where is_completed_compaction entries
  in
  if latest < 0 then
    List.filter
      (function Message.Compaction _ -> false | _ -> true)
      history
  else
    let checkpoint = List.nth entries latest in
    let summary = Option.value (previous_summary [ checkpoint ]) ~default:"" in
    let kept =
      match checkpoint with
      | Compaction message -> (
          match keep_id message with
          | Some keep ->
              let rec from_keep = function
                | [] -> []
                | entry :: rest ->
                    if entry_id entry = keep then entry :: rest
                    else from_keep rest
              in
              from_keep (List.filteri (fun i _ -> i < latest) entries)
              |> List.map message_to_text
              |> List.filter (fun text -> text <> "")
              |> String.concat "\n\n"
          | None -> kept_text message)
      | Message _ -> ""
    in
    let after =
      history
      |> List.filteri (fun i _ -> i > latest)
      |> List.filter (function Message.Compaction _ -> false | _ -> true)
    in
    let lists =
      match checkpoint with
      | Compaction message -> checkpoint_lists message
      | Message _ -> []
    in
    (* A native window replays in place of the history it covers
       (to-llm-message.ts decodeNativeWindow): canonical messages
       decode back, the encrypted compaction part included, so
       provider lowering can replay it to its originating
       provider/API; the jobs lists follow as one user message. *)
    let native_messages =
      match checkpoint with
      | Compaction
          { status = Completed { native_messages = Some messages; _ }; _ } ->
          Some messages
      | _ -> None
    in
    match native_messages with
    | None ->
        Message.synthetic (checkpoint_text ~lists ~summary ~kept ()) :: after
    | Some messages ->
        let model =
          match checkpoint with
          | Compaction { status = Completed { model = Some model; _ }; _ } ->
              model
          | _ -> { Message.id = ""; providerID = ""; variant = None }
        in
        let string_field name fields =
          match List.assoc_opt name fields with
          | Some (Message.String value) -> Some value
          | _ -> None
        in
        let parts_of fields =
          match List.assoc_opt "content" fields with
          | Some (Message.Array parts) -> parts
          | Some (Message.String text) ->
              [ Message.Object
                  [ ("type", Message.String "text");
                    ("text", Message.String text) ] ]
          | _ -> []
        in
        let tool_result_content fields =
          match List.assoc_opt "result" fields with
          | Some (Message.Object result) -> (
              match (string_field "type" result, List.assoc_opt "value" result) with
              | Some "content", Some (Message.Array items) ->
                  List.filter_map
                    (function
                      | Message.Object item -> (
                          match string_field "type" item with
                          | Some "text" ->
                              Option.map
                                (fun text -> Message.ToolText { text })
                                (string_field "text" item)
                          | _ ->
                              let mime =
                                Option.value (string_field "mime" item)
                                  ~default:"application/octet-stream"
                              in
                              Option.map
                                (fun uri ->
                                  Message.ToolFile
                                    { uri; mime; name = string_field "name" item })
                                (string_field "uri" item))
                      | _ -> None)
                    items
              | _, Some (Message.String value) ->
                  [ Message.ToolText { text = value } ]
              | _, Some value ->
                  [ Message.ToolText { text = Provider_openai.json_to_string value } ]
              | _ -> [])
          | _ -> []
        in
        let file_of_media_part = function
          | Message.Object part when string_field "type" part = Some "media" -> (
              match List.assoc_opt "media" part with
              | Some (Message.Object media) ->
                  let mime =
                    Option.value (string_field "mediaType" media)
                      ~default:"application/octet-stream"
                  in
                  let attachment data source =
                    Message.Object
                      ([
                         ("data", Message.String data);
                         ("mime", Message.String mime);
                         ("source", source);
                       ]
                      @
                      match string_field "filename" part with
                      | Some name -> [ ("name", Message.String name) ]
                      | None -> [])
                  in
                  (match string_field "type" media with
                   | Some ("base64" | "bytes") ->
                       Option.map
                         (fun data ->
                           attachment data
                             (Message.Object [ ("type", Message.String "inline") ]))
                         (string_field "data" media)
                   | Some "url" ->
                       Option.map
                         (fun url ->
                           attachment ""
                             (Message.Object
                                [
                                  ("type", Message.String "uri");
                                  ("uri", Message.String url);
                                ]))
                         (string_field "url" media)
                   | _ -> None)
              | _ -> None)
          | _ -> None
        in
        let assistant_part = function
          | Message.Object fields -> (
              match string_field "type" fields with
              | Some "text" ->
                  Option.map
                    (fun text -> Message.Text { text; native = None })
                    (string_field "text" fields)
              | Some "reasoning" ->
                  Some
                    (Message.Reasoning
                       { text =
                           Option.value (string_field "text" fields)
                             ~default:"";
                         native =
                           (match string_field "encrypted" fields with
                            | Some encrypted ->
                                Some
                                  [ ("encrypted", Message.String encrypted) ]
                            | None -> None);
                         time_created = None;
                         time_completed = None })
              | Some "compaction" ->
                  Option.map
                    (fun provider ->
                      Message.Compaction_part
                        { provider;
                          id = string_field "id" fields;
                          encrypted = string_field "encrypted" fields;
                          text = string_field "text" fields })
                    (string_field "provider" fields)
              | Some "tool-call" ->
                  Option.map
                    (fun name ->
                      let input =
                        match List.assoc_opt "input" fields with
                        | Some (Message.Object input) -> input
                        | Some other -> [ ("value", other) ]
                        | None -> []
                      in
                      Message.Tool
                        {
                          id = Option.value (string_field "id" fields) ~default:"";
                          name;
                          executed =
                            (match List.assoc_opt "providerExecuted" fields with
                             | Some (Message.Bool value) -> Some value
                             | _ -> None);
                          native = None;
                          state =
                            Message.Completed { input; content = []; metadata = None };
                          time_created = Message.now_ms ();
                          time_ran = None;
                          time_completed = None;
                        })
                    (string_field "name" fields)
              | Some "tool-result" ->
                  Option.map
                    (fun name ->
                      Message.Tool
                        {
                          id = Option.value (string_field "id" fields) ~default:"";
                          name;
                          executed =
                            (match List.assoc_opt "providerExecuted" fields with
                             | Some (Message.Bool value) -> Some value
                             | _ -> None);
                          native = None;
                          state =
                            Message.Completed
                              {
                                input = [];
                                content = tool_result_content fields;
                                metadata = None;
                              };
                          time_created = Message.now_ms ();
                          time_ran = None;
                          time_completed = None;
                        })
                    (string_field "name" fields)
              | _ -> None)
          | _ -> None
        in
        let merge_tool_results content =
          let rec loop acc = function
            | [] -> List.rev acc
            | Message.Tool result :: rest
              when (match result.state with
                    | Message.Completed { input = []; content = _ :: _; _ } -> true
                    | _ -> false)
                   && List.exists
                        (function
                          | Message.Tool call -> call.id = result.id
                          | _ -> false)
                        acc ->
                let acc =
                  List.map
                    (function
                      | Message.Tool call when call.id = result.id -> (
                          match (call.state, result.state) with
                          | ( Message.Completed completed,
                              Message.Completed { content; _ } ) ->
                              Message.Tool
                                {
                                  call with
                                  state =
                                    Message.Completed { completed with content };
                                }
                          | _ -> Message.Tool call)
                      | other -> other)
                    acc
                in
                loop acc rest
            | item :: rest -> loop (item :: acc) rest
          in
          loop [] content
        in
        let decoded =
          messages
          |> List.filter_map (function
               | Message.Object fields -> (
                   match string_field "role" fields with
                   | Some "user" ->
                       let parts = parts_of fields in
                       let text =
                         parts
                         |> List.filter_map (function
                              | Message.Object part
                                when string_field "type" part = Some "text" ->
                                  string_field "text" part
                              | _ -> None)
                         |> String.concat ""
                       in
                       let files = List.filter_map file_of_media_part parts in
                       if text = "" && files = [] then None
                       else
                         Some
                           (Message.user
                              ?files:(if files = [] then None else Some files)
                              text)
                   | Some ("assistant" | "tool") -> (
                       match
                         merge_tool_results
                           (List.filter_map assistant_part (parts_of fields))
                       with
                       | [] -> None
                       | content ->
                           Some
                             (Message.assistant ~agent:"build" ~model content))
                   | Some "system" ->
                       let text =
                         parts_of fields
                         |> List.filter_map (function
                              | Message.Object part
                                when string_field "type" part = Some "text" ->
                                  string_field "text" part
                              | _ -> None)
                         |> String.concat ""
                       in
                       if text = "" then None
                       else
                         Some (Message.system text)
                   | _ -> None)
               | _ -> None)
        in
        let listed =
          lists |> List.filter (fun (block, _) -> block <> "")
        in
        let lists_message =
          match listed with
          | [] -> []
          | _ ->
              [
                Message.user
                  (String.concat " " (List.map snd listed)
                  ^ "\n\n"
                  ^ String.concat "\n\n" (List.map fst listed));
              ]
        in
        decoded @ lists_message @ after

(* Self-heal polluted history: duplicate tool call IDs (model
   switch replay, native window tool-call+tool-result pairs,
   re-admitted steer, gateways reusing call_0 every turn) make
   providers reject the whole request ("duplicate tool call ID")
   and block /compact too. Keep the first occurrence position
   with the most settled state (completed content wins); later
   occurrences are renamed, not dropped -- dropping a legitimate
   cross-turn call erases its result from history and the model
   re-issues it forever. *)
let dedupe_tool_calls history =
  let score = function
    | Message.Completed { content = _ :: _; _ } -> 4
    | Message.Error _ -> 3
    | Message.Completed _ -> 2
    | Message.Running _ -> 1
    | Message.Streaming _ -> 0
  in
  let best = Hashtbl.create 64 in
  let input_of = function
    | Message.Completed { input; _ }
    | Message.Error { input; _ }
    | Message.Running { input; _ } -> input
    | Message.Streaming _ -> []
  in
  List.iter
    (function
      | Message.Assistant { content; _ } ->
          List.iter
            (function
              | Message.Tool { id; state; _ } when id <> "" -> (
                  match Hashtbl.find_opt best id with
                  | Some (old_score, old_state)
                    when old_score >= score state ->
                      if input_of old_state = [] && input_of state <> []
                      then
                        let merged =
                          match old_state with
                          | Message.Completed c ->
                              Message.Completed
                                { c with input = input_of state }
                          | Message.Error e ->
                              Message.Error { e with input = input_of state }
                          | other -> other
                        in
                        Hashtbl.replace best id (old_score, merged)
                  | _ -> Hashtbl.replace best id (score state, state))
              | _ -> ())
            content
      | _ -> ())
    history;
  let seen = Hashtbl.create 64 in
  List.map
    (function
      | Message.Assistant ({ content; _ } as message) ->
          Message.Assistant
            {
              message with
              content =
                List.filter_map
                  (function
                    | Message.Tool ({ id; _ } as tool) when id <> "" ->
                        let count =
                          Option.value (Hashtbl.find_opt seen id)
                            ~default:0
                        in
                        Hashtbl.replace seen id (count + 1);
                        if count = 0 then
                          (* Replay pollution: first copy may be the
                             unsettled shell of the settled later
                             copy; a settled first copy keeps its
                             own result (cross-turn reuse). *)
                          match Hashtbl.find_opt best id with
                          | Some (best_score, state)
                            when best_score > score tool.state ->
                              Some (Message.Tool { tool with state })
                          | _ -> Some (Message.Tool tool)
                        else
                          Some
                            (Message.Tool
                               {
                                 tool with
                                 id =
                                   Printf.sprintf "%s_dup%d" id count;
                               })
                    | other -> Some other)
                  content;
            }
      | message -> message)
    history

let window_history history = dedupe_tool_calls (window_history_raw history)
