(* Media count/byte limits aligned with opencode
   packages/core/src/session/media-limit.ts and the boundMedia /
   measureMedia half of session/model-request.ts. The part/message
   shapes mirror the LLM request content the original operates on
   (media parts and tool-result file content); the runner wiring
   that feeds real requests through [bound_media] is a later
   section. *)

type kind = Image | Pdf | Video | Audio

let kinds = [ Image; Pdf; Video; Audio ]

let kind_name = function
  | Image -> "image"
  | Pdf -> "pdf"
  | Video -> "video"
  | Audio -> "audio"

type counts = { image : int; pdf : int; video : int; audio : int }

let zero_counts = { image = 0; pdf = 0; video = 0; audio = 0 }

let count_of counts = function
  | Image -> counts.image
  | Pdf -> counts.pdf
  | Video -> counts.video
  | Audio -> counts.audio

type window = { trigger : int; target : int }

type bounds = {
  counts : (kind * window) list;
  total_bytes : window option;
}

(* --- parseMediaCountLimit --- *)

(* A tiny backtracking matcher for the original's five
   MAX_COUNT_PATTERNS and KIND_PATTERNS, case-insensitive like the
   /i flag. A matcher maps a position to every (end, capture) it
   can reach. *)
type matcher = string -> int -> (int * string option) list

let is_word_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_'

let is_space c =
  c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\x0b' || c = '\x0c'

let lit text : matcher =
 fun input pos ->
  let len = String.length text in
  if
    pos + len <= String.length input
    && String.lowercase_ascii (String.sub input pos len)
       = String.lowercase_ascii text
  then [ (pos + len, None) ]
  else []

let boundary : matcher =
 fun input pos ->
  let before = pos > 0 && is_word_char input.[pos - 1] in
  let after = pos < String.length input && is_word_char input.[pos] in
  if before <> after then [ (pos, None) ] else []

let seq matchers : matcher =
 fun input pos ->
  List.fold_left
    (fun states matcher ->
      List.concat_map
        (fun (pos, capture) ->
          List.map
            (fun (next, found) ->
              (next, match found with Some _ -> found | None -> capture))
            (matcher input pos))
        states)
    [ (pos, None) ] matchers

let alt matchers : matcher =
 fun input pos -> List.concat_map (fun matcher -> matcher input pos) matchers

let opt matcher : matcher =
 fun input pos -> (pos, None) :: matcher input pos

let plus predicate : matcher =
 fun input pos ->
  let rec go pos acc =
    if pos < String.length input && predicate input.[pos] then
      go (pos + 1) ((pos + 1, None) :: acc)
    else acc
  in
  (* Greedy first, like a regex quantifier. *)
  go pos []

let ws_plus = plus is_space
let ws_star : matcher = fun input pos -> (pos, None) :: plus is_space input pos
let non_ws_plus = plus (fun c -> not (is_space c))

let capture_digits : matcher =
 fun input pos ->
  List.map
    (fun (next, _) -> (next, Some (String.sub input pos (next - pos))))
    (plus (fun c -> c >= '0' && c <= '9') input pos)

let capture_word word : matcher =
 fun input pos ->
  List.map (fun (next, _) -> (next, Some word)) (lit word input pos)

let search matcher input =
  let rec go pos =
    if pos > String.length input then None
    else
      match matcher input pos with
      | (_, capture) :: _ -> Some capture
      | [] -> go (pos + 1)
  in
  go 0

let kind_word =
  alt
    [
      seq [ lit "image"; opt (lit "s") ];
      seq [ lit "pdf"; opt (lit "s") ];
      seq [ lit "document"; opt (lit "s") ];
      seq [ lit "video"; opt (lit "s") ];
      seq [ lit "audio"; opt (lit "s") ];
    ]

let kind_patterns =
  [
    ( Pdf,
      alt
        [
          seq [ boundary; lit "pdf"; opt (lit "s"); boundary ];
          seq [ boundary; lit "document"; opt (lit "s"); boundary ];
          seq [ boundary; lit "too_many_pdfs"; boundary ];
        ] );
    ( Video,
      alt
        [
          seq [ boundary; lit "video"; opt (lit "s"); boundary ];
          seq [ boundary; lit "too_many_videos"; boundary ];
        ] );
    ( Audio,
      alt
        [
          seq [ boundary; lit "audio"; opt (lit "s"); boundary ];
          seq [ boundary; lit "too_many_audios"; boundary ];
        ] );
    ( Image,
      alt
        [
          seq [ boundary; lit "image"; opt (lit "s"); boundary ];
          seq [ boundary; lit "too_many_images"; boundary ];
        ] );
  ]

let max_count_patterns =
  [
    seq
      [
        boundary;
        lit "max";
        opt (lit "imum");
        opt (seq [ ws_plus; lit "allowed" ]);
        opt
          (seq
             [
               ws_plus;
               opt (seq [ lit "number"; ws_plus; lit "of"; ws_plus ]);
               kind_word;
             ]);
        opt (seq [ ws_plus; lit "for"; ws_plus; lit "model"; ws_plus; non_ws_plus ]);
        opt (seq [ ws_plus; alt [ lit "of"; lit "is" ] ]);
        alt
          [
            seq [ ws_star; lit ":"; ws_star ];
            seq [ ws_star; lit "("; ws_star ];
            ws_plus;
          ];
        capture_digits;
        boundary;
      ];
    seq
      [
        boundary;
        lit "at most ";
        capture_digits;
        lit " ";
        opt (lit "new ");
        alt [ lit "image"; lit "pdf"; lit "document"; lit "video"; lit "audio" ];
        opt (alt [ lit "s"; lit "(s)" ]);
        boundary;
      ];
    seq
      [
        boundary;
        alt
          [
            plus (fun c -> c >= '0' && c <= '9');
            kind_word;
            seq [ lit "page"; opt (lit "s") ];
          ];
        ws_star;
        lit ">";
        ws_star;
        capture_digits;
        boundary;
      ];
    seq
      [
        boundary;
        lit "limit";
        ws_star;
        alt [ seq [ lit "of"; ws_plus ]; seq [ lit "("; ws_star ] ];
        capture_digits;
        boundary;
      ];
    seq
      [
        boundary;
        lit "may include ";
        alt [ capture_word "one"; capture_digits ];
        lit " ";
        kind_word;
        boundary;
      ];
  ]

let scoped_cap_pattern =
  seq [ boundary; lit "per "; alt [ lit "turn"; lit "message" ]; boundary ]

(** Extracts which media kind(s) and optional numeric cap a
    provider media-limit error reported. *)
let parse_media_count_limit message =
  let matched =
    List.filter_map
      (fun (kind, pattern) ->
        match search pattern message with Some _ -> Some kind | None -> None)
      kind_patterns
  in
  let found_kinds = if matched = [] then kinds else matched in
  let raw =
    List.find_map
      (fun pattern ->
        match search pattern message with
        | Some (Some value) -> Some value
        | _ -> None)
      max_count_patterns
  in
  let max =
    Option.map
      (fun value ->
        if String.lowercase_ascii value = "one" then 1
        else int_of_string value)
      raw
  in
  (found_kinds, max)

(* --- boundMedia / measureMedia (model-request.ts) --- *)

type media_source =
  | Base64 of string
  | Bytes of string
  | Remote (* url / provider ref: no local payload *)

type tool_content =
  | Tool_text of string
  | Tool_file of { uri : string; mime : string; name : string option }

type part =
  | Text of string
  | Media of { mime : string; name : string option; source : media_source }
  | Tool_result of tool_content list

type message = { role : string; content : part list }

let mime_to_modality mime =
  let starts prefix =
    String.length mime >= String.length prefix
    && String.sub mime 0 (String.length prefix) = prefix
  in
  if starts "image/" then Some Image
  else if starts "audio/" then Some Audio
  else if starts "video/" then Some Video
  else if mime = "application/pdf" then Some Pdf
  else None

let media_kind mime = mime_to_modality (Mime.essence mime)

let image_removed =
  "[This image was removed to reduce the request size and is no longer \
   visible. Do not make claims about its contents from memory. If needed, \
   retrieve it again with an available tool or ask the user to attach it \
   again.]"

let removed_note ~mime ~name =
  match media_kind mime with
  | Some Image -> image_removed
  | kind ->
      let label =
        match kind with
        | Some Pdf -> "PDF"
        | Some kind -> kind_name kind
        | None -> "attachment"
      in
      Printf.sprintf
        "[This %s was removed to reduce the request size and is no longer \
         available. Do not make claims about its contents from memory. If \
         needed, read %s again or ask the user to attach it again.]"
        label
        (Option.value name ~default:"the file")

(* The inline budget counts base64 characters, which are ASCII, so
   a string's length is its size without scanning it. Remote and
   provider-referenced media carry no local payload and never
   count toward the inline budget. *)
let media_bytes = function
  | Base64 data -> String.length data
  | Bytes data -> ((String.length data + 2) / 3) * 4
  | Remote -> 0

let for_each_media messages visit =
  List.iter
    (fun message ->
      List.iter
        (function
          | Media { mime; source; _ } -> visit mime (media_bytes source)
          | Tool_result content ->
              List.iter
                (function
                  | Tool_file { uri; mime; _ } ->
                      visit mime
                        (if
                           String.length uri >= 5
                           && String.sub uri 0 5 = "data:"
                         then String.length uri
                         else 0)
                  | Tool_text _ -> ())
                content
          | Text _ -> ())
        message.content)
    messages

(** Counts sendable media parts per kind and sums their inline
    byte size in [bound_media] units. *)
let measure_media messages =
  let counts = ref zero_counts and bytes = ref 0 in
  for_each_media messages (fun mime size ->
      match media_kind mime with
      | None -> ()
      | Some kind ->
          counts :=
            (match kind with
             | Image -> { !counts with image = !counts.image + 1 }
             | Pdf -> { !counts with pdf = !counts.pdf + 1 }
             | Video -> { !counts with video = !counts.video + 1 }
             | Audio -> { !counts with audio = !counts.audio + 1 });
          bytes := !bytes + size);
  (!counts, !bytes)

(* Replaces media with a note; system messages are left alone,
   matching replaceMedia. [replace] receives mime/name/size and
   returns the note text, or None to keep the part. *)
let replace_media messages replace =
  List.map
    (fun message ->
      if message.role = "system" then message
      else
        {
          message with
          content =
            List.map
              (function
                | Media { mime; name; source } as part -> (
                    match replace ~mime ~name ~size:(media_bytes source) with
                    | Some note -> Text note
                    | None -> part)
                | Tool_result content ->
                    Tool_result
                      (List.map
                         (function
                           | Tool_file { uri; mime; name } as item -> (
                               let size =
                                 if
                                   String.length uri >= 5
                                   && String.sub uri 0 5 = "data:"
                                 then String.length uri
                                 else 0
                               in
                               match replace ~mime ~name ~size with
                               | Some note -> Tool_text note
                               | None -> item)
                           | Tool_text _ as item -> item)
                         content)
                | Text _ as part -> part)
              message.content;
        })
    messages

type budget = { bytes : int; count : int option }

let bound messages ~matches ~trigger ~target =
  let sizes = ref [] in
  for_each_media messages (fun mime size ->
      if matches mime then sizes := size :: !sizes);
  let sizes = Array.of_list (List.rev !sizes) in
  if Array.length sizes = 0 then messages
  else begin
    (* Replay the media in order, dropping the oldest down to the
       target whenever the kept payload passes the trigger. A new
       item then moves the cut only every (trigger - target)
       instead of on every request, so the replaced prefix, and
       with it the provider's prompt cache, stays the same between
       cuts. *)
    let cut = ref 0 and kept = ref 0 in
    let over budget index =
      !kept > budget.bytes
      ||
      match budget.count with
      | Some count -> index + 1 - !cut > count
      | None -> false
    in
    for index = 0 to Array.length sizes - 1 do
      kept := !kept + sizes.(index);
      if over trigger index then
        while over target index do
          kept := !kept - sizes.(!cut);
          incr cut
        done
    done;
    if !cut = 0 then messages
    else
      let index = ref 0 in
      replace_media messages (fun ~mime ~name ~size:_ ->
          if not (matches mime) then None
          else
            let position = !index in
            incr index;
            if position >= !cut then None
            (* Remote media in the trimmed prefix only helps satisfy
               a count limit. *)
            else if trigger.count = None && sizes.(position) = 0 then None
            else Some (removed_note ~mime ~name))
  end

let image_bytes_trigger = 25 * 1024 * 1024 (* 25 MiB *)
let image_bytes_target = 15 * 1024 * 1024 (* 15 MiB *)

(* Audio and video are larger and fewer, so they keep a few of the
   newest within a budget of their own. Together with the image
   budget a request stays under Gemini's 100 MB inline limit. *)
let audio_video_trigger = { bytes = 60 * 1024 * 1024; count = Some 4 }
let audio_video_target = { bytes = 30 * 1024 * 1024; count = Some 2 }

(** Keeps the newest media within default and learned budgets,
    replacing older items with a note to read them again. *)
let bound_media messages overrides =
  let base =
    bound
      (bound messages
         ~matches:(fun mime -> media_kind mime = Some Image)
         ~trigger:{ bytes = image_bytes_trigger; count = None }
         ~target:{ bytes = image_bytes_target; count = None })
      ~matches:(fun mime ->
        match media_kind mime with Some Audio | Some Video -> true | _ -> false)
      ~trigger:audio_video_trigger ~target:audio_video_target
  in
  match overrides with
  | None -> base
  | Some overrides ->
      let counted =
        List.fold_left
          (fun current kind ->
            match List.assoc_opt kind overrides.counts with
            | None -> current
            | Some cap ->
                bound current
                  ~matches:(fun mime -> media_kind mime = Some kind)
                  ~trigger:{ bytes = max_int; count = Some cap.trigger }
                  ~target:{ bytes = max_int; count = Some cap.target })
          base kinds
      in
      (match overrides.total_bytes with
       | None -> counted
       | Some total ->
           bound counted
             ~matches:(fun mime -> media_kind mime <> None)
             ~trigger:{ bytes = total.trigger; count = None }
             ~target:{ bytes = total.target; count = None })

(* --- learned caps service (media-limit.ts layer) --- *)

(* Leaves ~25% headroom below a learned count cap so following
   turns keep the provider's prompt cache warm. *)
let to_window trigger =
  {
    trigger;
    target =
      (if trigger <= 1 then trigger
       else max 1 (int_of_float (floor (float_of_int trigger *. 0.75))));
  }

let merge_counts route session =
  match (route, session) with
  | None, session -> session
  | route, None -> route
  | Some route, Some session ->
      Some
        (List.fold_left
           (fun merged kind ->
             match List.assoc_opt kind session with
             | Some window
               when (match List.assoc_opt kind merged with
                     | None -> true
                     | Some existing -> window.trigger < existing.trigger) ->
                 (kind, window)
                 :: List.filter (fun (key, _) -> key <> kind) merged
             | _ -> merged)
           route kinds)

type cap_update = Reuse | Explicit of int | Halved of int

let next_cap ~count ~max:max_cap ~prev =
  (* Another concurrent session may have already lowered the route
     cap below what this request sent. *)
  if prev < count && (max_cap = None || Option.get max_cap >= prev) then Some Reuse
  else if
    match max_cap with Some max -> max < count && max < prev | None -> false
  then Some (Explicit (Option.get max_cap))
  else
    let halved =
      if count <= 1 then
        if max_cap = Some 0 && prev > 0 then Some 0 else None
      else Some (max 1 (min count prev / 2))
    in
    match halved with
    | None -> None
    | Some halved -> if halved >= prev then None else Some (Halved halved)

type service = {
  route_counts : (string, (kind * window) list) Hashtbl.t;
  sessions : (string, (string, bounds) Hashtbl.t) Hashtbl.t;
}

let make_service () =
  { route_counts = Hashtbl.create 16; sessions = Hashtbl.create 16 }

(* Explicit per-request count caps are shared per pre-hook route
   (provider/model/baseURL). Fallback halving, per-turn/per-message
   caps, and payload byte caps stay scoped to (session, route) so
   model switches don't inherit another route's limit. *)
let route_key ~provider_id ~model_id ~base_url =
  provider_id ^ "/" ^ model_id ^ "/" ^ Option.value base_url ~default:""

let session_bounds service session_id key =
  match Hashtbl.find_opt service.sessions session_id with
  | None -> None
  | Some by_route -> Hashtbl.find_opt by_route key

let set_session service session_id key patch =
  let by_route =
    match Hashtbl.find_opt service.sessions session_id with
    | Some by_route -> by_route
    | None ->
        let by_route = Hashtbl.create 4 in
        Hashtbl.replace service.sessions session_id by_route;
        by_route
  in
  let existing = Hashtbl.find_opt by_route key in
  Hashtbl.replace by_route key
    {
      counts =
        (if patch.counts = [] then
           match existing with Some bounds -> bounds.counts | None -> []
         else patch.counts);
      total_bytes =
        (match patch.total_bytes with
         | Some _ as value -> value
         | None -> (
             match existing with
             | Some bounds -> bounds.total_bytes
             | None -> None));
    }

(** Returns learned per-route and per-session media caps, or None
    when none apply. *)
let bounds service ~session_id ~route =
  let session = session_bounds service session_id route in
  let counts =
    merge_counts
      (Hashtbl.find_opt service.route_counts route)
      (Option.map (fun bounds -> bounds.counts) session)
  in
  let total_bytes =
    match session with Some bounds -> bounds.total_bytes | None -> None
  in
  if counts = None && total_bytes = None then None
  else
    Some
      {
        counts = Option.value counts ~default:[];
        total_bytes;
      }

(** Records a provider media-count rejection; returns true when
    the retry will send fewer items. *)
let record_count_failure service ~session_id ~route ~message ~sent =
  let parsed_kinds, parsed_max = parse_media_count_limit message in
  let current_route = Hashtbl.find_opt service.route_counts route in
  let current_session =
    Option.map
      (fun bounds -> bounds.counts)
      (session_bounds service session_id route)
  in
  let share_across_route =
    parsed_max <> None && search scoped_cap_pattern message = None
  in
  let next_route = ref current_route in
  let next_session = ref current_session in
  let will_shrink = ref false in
  let set_window target kind cap =
    let existing = Option.value !target ~default:[] in
    target :=
      Some
        ((kind, to_window cap)
        :: List.filter (fun (key, _) -> key <> kind) existing)
  in
  List.iter
    (fun kind ->
      let sent_count = count_of sent kind in
      if sent_count <> 0 then
        let trigger_of counts =
          match counts with
          | None -> max_int
          | Some counts -> (
              match List.assoc_opt kind counts with
              | Some window -> window.trigger
              | None -> max_int)
        in
        let prev = min (trigger_of current_route) (trigger_of current_session) in
        match next_cap ~count:sent_count ~max:parsed_max ~prev with
        | None -> ()
        | Some Reuse -> will_shrink := true
        | Some (Explicit cap) ->
            will_shrink := true;
            if share_across_route then set_window next_route kind cap
            else set_window next_session kind cap
        | Some (Halved cap) ->
            will_shrink := true;
            set_window next_session kind cap)
    parsed_kinds;
  if not !will_shrink then false
  else begin
    (match !next_route with
     | Some counts when !next_route <> current_route ->
         Hashtbl.replace service.route_counts route counts
     | _ -> ());
    (match !next_session with
     | Some counts when !next_session <> current_session ->
         set_session service session_id route
           { counts; total_bytes = None }
     | _ -> ());
    true
  end

(** Tightens the session's inline media byte budget for this route
    after a payload-too-large rejection. *)
let record_payload_failure service ~session_id ~route ~sent_bytes =
  if sent_bytes <= 0 then false
  else
    let prev =
      match session_bounds service session_id route with
      | Some { total_bytes = Some window; _ } -> Some window.trigger
      | _ -> None
    in
    let trigger =
      match prev with
      | None -> sent_bytes - 1
      | Some prev -> min (prev - 1) (sent_bytes - 1)
    in
    if trigger < 0 then false
    else begin
      set_session service session_id route
        {
          counts = [];
          total_bytes = Some { trigger; target = trigger / 2 };
        };
      true
    end

(** Clears a session's learned per-session media caps after
    compaction shrinks its history. *)
let clear_session service session_id =
  Hashtbl.remove service.sessions session_id
