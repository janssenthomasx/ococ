(* [opencode run] wiring logic, aligned with the original
   packages/cli/src/run/run.ts, run/noninteractive.ts, run/ui.ts,
   session-target.ts and the [run] spec in commands/commands.ts.

   This module is the transport-independent core: argument parsing
   semantics, input merging, file attachment preparation, session
   target resolution (continue/session/fork/title/archived), and
   rendering one streaming turn in [default] or [json] format.
   The caller injects a [transport] that emits provider-neutral
   [Turn.event]s (mock in tests; the server/provider client joins
   when cli.ml is wired). It does not invent flags or output shapes:
   JSON event lines are {type,timestamp,sessionID,part|error|jobs}
   exactly as noninteractive.ts emits them, default text goes to
   stdout when piped and to a stderr block on a TTY, and UI lines
   (step header, tool lines, errors) go to stderr with the original
   ANSI styles. *)

type format = Default | Json

type worktree = Unnamed | Named of string

type options = {
  message : string list;
  continue_ : bool;
  session : string option;
  fork : bool;
  worktree : worktree option;
  model : string option;
  agent : string option;
  format : format;
  files : string list;
  title : string option;
  archived : bool;
  thinking : bool;
  auto : bool;
  standalone : bool;
  server : string option;
}

let default_options =
  {
    message = [];
    continue_ = false;
    session = None;
    fork = false;
    worktree = None;
    model = None;
    agent = None;
    format = Default;
    files = [];
    title = None;
    archived = false;
    thinking = false;
    auto = false;
    standalone = false;
    server = None;
  }

(* --- argument parsing (commands.ts [run] spec) --- *)

let starts_with prefix s =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

let split_eq arg =
  match String.index_opt arg '=' with
  | Some i when i > 0 ->
      ( String.sub arg 0 i,
        Some (String.sub arg (i + 1) (String.length arg - i - 1)) )
  | _ -> (arg, None)

let parse args =
  let opts = ref default_options in
  let message = ref [] in
  let error = ref None in
  let set f = opts := f !opts in
  let bool_value name = function
    | None -> Ok true
    | Some "true" -> Ok true
    | Some "false" -> Ok false
    | Some _ -> Error ("Invalid boolean value for " ^ name)
  in
  let rec loop = function
    | [] -> ()
    | "--" :: rest -> message := !message @ rest
    | arg :: rest -> (
        let name, inline = split_eq arg in
        let value_flag apply rest =
          match inline with
          | Some value ->
              apply value;
              loop rest
          | None -> (
              match rest with
              | value :: rest' ->
                  apply value;
                  loop rest'
              | [] -> error := Some ("Missing value for " ^ name))
        in
        let bool_flag apply rest =
          match bool_value name inline with
          | Ok value ->
              apply value;
              loop rest
          | Error message -> error := Some message
        in
        match name with
        | "--continue" | "-c" ->
            bool_flag (fun v -> set (fun o -> { o with continue_ = v })) rest
        | "--fork" -> bool_flag (fun v -> set (fun o -> { o with fork = v })) rest
        | "--archived" ->
            bool_flag (fun v -> set (fun o -> { o with archived = v })) rest
        | "--thinking" ->
            bool_flag (fun v -> set (fun o -> { o with thinking = v })) rest
        | "--auto" | "--yolo" | "--dangerously-skip-permissions" ->
            (* PermissionParams: hidden aliases feed the same auto
               approval as --auto. *)
            bool_flag (fun v -> set (fun o -> { o with auto = o.auto || v })) rest
        | "--standalone" ->
            bool_flag (fun v -> set (fun o -> { o with standalone = v })) rest
        | "--print-logs" | "--wizard" ->
            bool_flag (fun _ -> ()) rest
        | "--session" | "-s" ->
            value_flag (fun v -> set (fun o -> { o with session = Some v })) rest
        | "--model" | "-m" ->
            value_flag (fun v -> set (fun o -> { o with model = Some v })) rest
        | "--agent" ->
            value_flag (fun v -> set (fun o -> { o with agent = Some v })) rest
        | "--title" ->
            value_flag (fun v -> set (fun o -> { o with title = Some v })) rest
        | "--server" ->
            value_flag (fun v -> set (fun o -> { o with server = Some v })) rest
        | "--log-level" | "--completions" -> value_flag (fun _ -> ()) rest
        | "--format" ->
            value_flag
              (fun v ->
                match v with
                | "default" -> set (fun o -> { o with format = Default })
                | "json" -> set (fun o -> { o with format = Json })
                | _ ->
                    error :=
                      Some
                        (Printf.sprintf
                           "Invalid format: %s (choices: default, json)" v))
              rest
        | "--file" | "-f" ->
            value_flag
              (fun v ->
                if List.length !opts.files >= 100 then
                  error := Some "--file can be specified at most 100 times"
                else set (fun o -> { o with files = o.files @ [ v ] }))
              rest
        | "--worktree" | "-w" ->
            (* CliFlag.optionalValue: bare flag is [true] (unnamed),
               [=name] names it; an empty value is also unnamed
               (value || true). The next argument is never consumed. *)
            set (fun o ->
                {
                  o with
                  worktree =
                    Some
                      (match inline with
                       | Some name when name <> "" -> Named name
                       | _ -> Unnamed);
                });
            loop rest
        | _ when String.length arg > 1 && arg.[0] = '-' && arg <> "-" ->
            (* Short value flags may carry the value inline: -s<id>. *)
            if
              String.length arg > 2 && arg.[1] <> '-'
              && List.mem arg.[1] [ 's'; 'm'; 'f' ]
            then begin
              let value = String.sub arg 2 (String.length arg - 2) in
              let value =
                if starts_with "=" value then
                  String.sub value 1 (String.length value - 1)
                else value
              in
              (match arg.[1] with
               | 's' -> set (fun o -> { o with session = Some value })
               | 'm' -> set (fun o -> { o with model = Some value })
               | _ ->
                   if List.length !opts.files >= 100 then
                     error := Some "--file can be specified at most 100 times"
                   else set (fun o -> { o with files = o.files @ [ value ] }));
              loop rest
            end
            else if
              String.length arg > 2 && arg.[1] = 'w' && arg.[2] = '='
            then begin
              let name = String.sub arg 3 (String.length arg - 3) in
              set (fun o ->
                  {
                    o with
                    worktree = Some (if name = "" then Unnamed else Named name);
                  });
              loop rest
            end
            else error := Some ("Unknown flag: " ^ name)
        | _ ->
            message := !message @ [ arg ];
            loop rest)
  in
  loop args;
  match !error with
  | Some message -> Error message
  | None -> Ok { !opts with message = !message }

(* run.ts validation order: fork, then worktree combination, then
   the merged message must be non-blank. *)
let validate (options : options) =
  if options.fork && not options.continue_ && options.session = None then
    Error "--fork requires --continue or --session"
  else if
    options.worktree <> None && (options.continue_ || options.session <> None)
  then
    Error
      "--worktree starts a new session and cannot be combined with \
       --continue or --session"
  else Ok ()

(* run.ts mergeInput: argument first, piped stdin appended. *)
let merge_input message piped =
  match (message, piped) with
  | None, piped -> (match piped with Some "" -> None | other -> other)
  | Some message, None -> Some message
  | Some message, Some piped -> Some (message ^ "\n" ^ piped)

let prepare_message (options : options) piped =
  let argument =
    match String.concat " " options.message with "" -> None | text -> Some text
  in
  match merge_input argument piped with
  | Some message when String.trim message <> "" -> Ok message
  | _ -> Error "You must provide a message"

(* --- file attachments (run.ts prepareFile) --- *)

type file_part =
  | Text_file of string (* already wrapped in <file name=...> *)
  | Attachment of { uri : string; name : string }

let attach_file_max_bytes = 10 * 1024 * 1024

let base64_encode bytes =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let len = String.length bytes in
  let buf = Buffer.create ((len + 2) / 3 * 4) in
  let rec go i =
    if i < len then begin
      let b0 = Char.code bytes.[i] in
      let b1 = if i + 1 < len then Char.code bytes.[i + 1] else 0 in
      let b2 = if i + 2 < len then Char.code bytes.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[b0 lsr 2];
      Buffer.add_char buf alphabet.[((b0 land 3) lsl 4) lor (b1 lsr 4)];
      Buffer.add_char buf
        (if i + 1 < len then alphabet.[((b1 land 15) lsl 2) lor (b2 lsr 6)]
         else '=');
      Buffer.add_char buf (if i + 2 < len then alphabet.[b2 land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let mime_of_name name =
  let lower = String.lowercase_ascii name in
  let has suffix =
    let n = String.length suffix and len = String.length lower in
    len >= n && String.sub lower (len - n) n = suffix
  in
  if has ".png" then "image/png"
  else if has ".jpg" || has ".jpeg" then "image/jpeg"
  else if has ".gif" then "image/gif"
  else if has ".webp" then "image/webp"
  else if has ".svg" then "image/svg+xml"
  else if has ".pdf" then "application/pdf"
  else "application/octet-stream"

let is_binary_content bytes =
  let len = String.length bytes in
  if len = 0 then false
  else if String.contains bytes '\000' then true
  else
    let controls = ref 0 in
    String.iter
      (fun c ->
        let code = Char.code c in
        if code < 9 || (code > 13 && code < 32) then incr controls)
      bytes;
    float_of_int !controls /. float_of_int len > 0.3

let valid_utf8 s =
  let len = String.length s in
  let rec go i =
    if i >= len then true
    else
      let c = Char.code s.[i] in
      let extra =
        if c < 0x80 then 0
        else if c >= 0xc2 && c <= 0xdf then 1
        else if c >= 0xe0 && c <= 0xef then 2
        else if c >= 0xf0 && c <= 0xf4 then 3
        else -1
      in
      if extra < 0 || i + extra >= len && extra > 0 then false
      else
        let rec cont j =
          j > extra
          || (Char.code s.[i + j] land 0xc0 = 0x80 && cont (j + 1))
        in
        cont 1 && go (i + extra + 1)
  in
  go 0

let prepare_file ~directory input =
  let path =
    if Filename.is_relative input then Filename.concat directory input else input
  in
  match
    (try Some (Unix.stat path) with Unix.Unix_error _ -> None)
  with
  | None -> Error ("File not found: " ^ input)
  | Some stat ->
      if stat.Unix.st_kind <> Unix.S_REG || stat.Unix.st_size > attach_file_max_bytes
      then
        Error
          ("Cannot attach a directory, special file, or file larger than \
            10 MiB: "
          ^ input)
      else
        let bytes =
          let channel = open_in_bin path in
          let content = really_input_string channel stat.Unix.st_size in
          close_in channel;
          content
        in
        let name = Filename.basename path in
        let detected = mime_of_name name in
        let mime =
          if starts_with "image/" detected || detected = "application/pdf"
          then detected
          else if (not (is_binary_content bytes)) && valid_utf8 bytes then
            "text/plain"
          else detected
        in
        if mime = "text/plain" then
          Ok (Text_file (Printf.sprintf "<file name=\"%s\">\n%s\n</file>" name bytes))
        else
          Ok
            (Attachment
               {
                 uri = "data:" ^ mime ^ ";base64," ^ base64_encode bytes;
                 name;
               })

let prepare_files ~directory files =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | file :: rest -> (
        match prepare_file ~directory file with
        | Ok part -> go (part :: acc) rest
        | Error message -> Error message)
  in
  go [] files

(* --- session target (session-target.ts + run.ts title/archived) --- *)

type target = {
  session : Session.t;
  resume : bool;
  forked_from : string option;
  agent : string;
  model : Message.model_ref option;
}

let fork_session store (source : Session.t) =
  match
    Session_store.create store ?agent:source.agent ?model:source.model
      ?title:source.title ()
  with
  | Ok session ->
      session.Session.messages_rev <- source.Session.messages_rev;
      session
  | Error _ -> source

let resolve_target store (options : options) ~explicit_model =
  let selected, forked_from =
    match options.session with
    | Some session_id -> (
        match Session_store.get store session_id with
        | Some session ->
            if options.fork then
              (Some (fork_session store session), Some session_id)
            else (Some session, None)
        | None -> (None, None))
    | None ->
        if options.continue_ then
          (* latestSession: newest root, non-archived session in the
             directory; the store carries no location/archived yet,
             so this is the newest root session overall. *)
          match Session_store.list store ~parent:Session_store.Root ~limit:50 () with
          | session :: _ ->
              if options.fork then
                (Some (fork_session store session), Some session.Session.id)
              else (Some session, None)
          | [] -> (None, None)
        else (None, None)
  in
  match (options.session, selected) with
  | Some _, None when options.fork -> Error "Session not found"
  | _ ->
      let selected_model =
        match explicit_model with
        | Some _ -> explicit_model
        | None -> Option.bind selected (fun s -> s.Session.model)
      in
      (match explicit_model with
       | Some (ref : Message.model_ref)
         when ref.variant <> None && selected_model = None ->
           Error "Cannot select a variant before selecting a model"
       | _ ->
           let agent =
             match options.agent with
             | Some agent -> Some agent
             | None -> Option.bind selected (fun s -> s.Session.agent)
           in
           let session, resume =
             match selected with
             | Some session -> (session, true)
             | None -> (
                 match
                   Session_store.create store ?id:options.session ?agent
                     ?model:selected_model ()
                 with
                 | Ok session -> (session, false)
                 | Error (Session_store.Not_found id) ->
                     (* create only fails on a missing parent, which run
                        never passes; keep a fresh session regardless. *)
                     (Session.create id, false))
           in
           (match options.agent with
            | Some agent -> session.Session.agent <- Some agent
            | None -> ());
           (match explicit_model with
            | Some model -> session.Session.model <- Some model
            | None -> ());
           Ok
             {
               session;
               resume;
               forked_from;
               agent = Option.value agent ~default:Session.default_agent;
               model = selected_model;
             })

(* run.ts: title only for a fresh session; an empty --title falls
   back to the first 50 chars of the message plus "..." when longer.
   Archived applies to a fresh session or a fork, before the prompt. *)
let title_update (options : options) ~resume ~message =
  if resume then None
  else
    match options.title with
    | None -> None
    | Some "" ->
        let len = String.length message in
        Some
          (String.sub message 0 (min 50 len) ^ if len > 50 then "..." else "")
    | Some title -> Some title

let archived_update (options : options) ~resume =
  options.archived && ((not resume) || options.fork)

(* --- rendering (noninteractive.ts renderer + ui.ts) --- *)

type sink = {
  stdout : string -> unit;
  stderr : string -> unit;
  is_tty : bool;
}

let text_dim = "\x1b[90m"
let text_normal = "\x1b[0m"
let text_warning_bold = "\x1b[93m\x1b[1m"
let text_danger_bold = "\x1b[91m\x1b[1m"

let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f ->
      Json.Number
        (if Float.is_integer f && abs_float f < 9.007199254740992e15 then
           string_of_int (int_of_float f)
         else
           let text = Printf.sprintf "%.15g" f in
           text)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)

let json_line fields = Json.to_string (Json.Object fields) ^ "\n"

(* reportRunError: json error line on stdout with sessionID ("" when
   unknown), otherwise the red UI error on stderr; exit code 1. *)
let report_error ~sink ~format ?session_id message =
  match format with
  | Json ->
      sink.stdout
        (json_line
           [
             ("type", Json.String "error");
             ( "timestamp",
               Json.Number (Int64.to_string (Message.now_ms ())) );
             ("sessionID", Json.String (Option.value session_id ~default:""));
             ( "error",
               Json.Object
                 [
                   ("type", Json.String "unknown");
                   ("message", Json.String message);
                 ] );
           ])
  | Default ->
      let message =
        if starts_with "Error: " message then
          String.sub message 7 (String.length message - 7)
        else message
      in
      sink.stderr (text_danger_bold ^ "Error: " ^ text_normal ^ message ^ "\n")

type request = {
  session_id : string;
  message : string;
  files : (string * string) list; (* (uri, name) attachments *)
  agent : string;
  model : Message.model_ref option;
  auto : bool;
  thinking : bool;
  format : format;
}

(* The transport emits one turn's events through the callback and
   returns Ok when the stream ends, Error message on failure. *)
type transport = request -> (Turn.event -> unit) -> (unit, string) result

type outcome = {
  exit_code : int;
  session_id : string option;
  resume : bool;
  forked_from : string option;
  title : string option;
  archived : bool;
  worktree : worktree option;
}

let failed_outcome (options : options) =
  {
    exit_code = 1;
    session_id = None;
    resume = false;
    forked_from = None;
    title = None;
    archived = false;
    worktree = options.worktree;
  }

let execute ~store ~transport ~sink ?piped ?(directory = Sys.getcwd ())
    ?(now = Message.now_ms) (options : options) =
  let fail ?session_id message =
    report_error ~sink ~format:options.format ?session_id message;
    { (failed_outcome options) with session_id }
  in
  match validate options with
  | Error message -> fail message
  | Ok () -> (
      match prepare_message options piped with
      | Error message -> fail message
      | Ok message -> (
          match prepare_files ~directory options.files with
          | Error message -> fail message
          | Ok file_parts -> (
              let explicit_model =
                match options.model with
                | None -> Ok None
                | Some value -> (
                    match Model_ref.parse value with
                    | Ok ref ->
                        Ok
                          (Some
                             {
                               Message.id = ref.Model_ref.model_id;
                               providerID = ref.Model_ref.provider_id;
                               variant = ref.Model_ref.variant;
                             })
                    | Error message -> Error message)
              in
              match explicit_model with
              | Error message -> fail message
              | Ok explicit_model -> (
                  match resolve_target store options ~explicit_model with
                  | Error message -> fail message
                  | Ok target ->
                      let session = target.session in
                      let session_id = session.Session.id in
                      let title =
                        title_update options ~resume:target.resume ~message
                      in
                      let archived =
                        archived_update options ~resume:target.resume
                      in
                      (match title with
                       | Some title -> session.Session.title <- Some title
                       | None -> ());
                      let prompt_text =
                        String.concat "\n\n"
                          (message
                          :: List.filter_map
                               (function
                                 | Text_file text -> Some text
                                 | Attachment _ -> None)
                               file_parts)
                      in
                      let attachments =
                        List.filter_map
                          (function
                            | Attachment { uri; name } -> Some (uri, name)
                            | Text_file _ -> None)
                          file_parts
                      in
                      ignore
                        (Session.add_message session
                           (Message.user prompt_text));
                      let assistant_id = Message.create_id () in
                      let part_id suffix =
                        let base =
                          if starts_with "msg_" assistant_id then
                            String.sub assistant_id 4
                              (String.length assistant_id - 4)
                          else assistant_id
                        in
                        "prt_" ^ base ^ "_" ^ suffix
                      in
                      let emit type_ timestamp data =
                        match options.format with
                        | Default -> false
                        | Json ->
                            sink.stdout
                              (json_line
                                 (("type", Json.String type_)
                                 :: ( "timestamp",
                                      Json.Number (Int64.to_string timestamp)
                                    )
                                 :: ("sessionID", Json.String session_id)
                                 :: data));
                            true
                      in
                      let blank = ref false in
                      let ui_line line =
                        sink.stderr (line ^ "\n");
                        blank := false
                      in
                      let ui_empty () =
                        if not !blank then begin
                          sink.stderr (text_normal ^ "\n");
                          blank := true
                        end
                      in
                      let block line =
                        ui_empty ();
                        ui_line line;
                        ui_empty ()
                      in
                      let printed = Hashtbl.create 8 in
                      let render_text ~kind ~ordinal ~text ~metadata ~start
                          ~finish =
                        if kind = "reasoning" && not options.thinking then ()
                        else
                          let key =
                            kind ^ "\000" ^ string_of_int ordinal
                          in
                          let previous =
                            Option.value (Hashtbl.find_opt printed key)
                              ~default:""
                          in
                          if
                            Hashtbl.mem printed key
                            && (previous = text
                               || not (starts_with previous text))
                          then ()
                          else begin
                            Hashtbl.replace printed key text;
                            let value =
                              String.sub text (String.length previous)
                                (String.length text - String.length previous)
                            in
                            let part =
                              Json.Object
                                ([
                                   ( "id",
                                     Json.String
                                       (part_id
                                          (kind ^ "-"
                                          ^ string_of_int ordinal)) );
                                   ("sessionID", Json.String session_id);
                                   ("messageID", Json.String assistant_id);
                                   ("type", Json.String kind);
                                   ("text", Json.String value);
                                 ]
                                @ (if kind = "reasoning" then
                                     [
                                       ( "metadata",
                                         match metadata with
                                         | Some fields ->
                                             json_of_message
                                               (Message.Object fields)
                                         | None -> Json.Null );
                                     ]
                                   else [])
                                @ [
                                    ( "time",
                                      Json.Object
                                        [
                                          ( "start",
                                            Json.Number
                                              (Int64.to_string start) );
                                          ( "end",
                                            Json.Number
                                              (Int64.to_string finish) );
                                        ] );
                                  ])
                            in
                            if emit kind finish [ ("part", part) ] then ()
                            else
                              let trimmed = String.trim value in
                              if trimmed <> "" then
                                let line =
                                  if kind = "text" then trimmed
                                  else "Thinking: " ^ trimmed
                                in
                                if not sink.is_tty then
                                  sink.stdout (line ^ "\n")
                                else
                                  block
                                    (if kind = "text" then line
                                     else
                                       text_dim ^ "\x1b[3m" ^ line ^ "\x1b[0m"
                                       ^ text_normal)
                          end
                      in
                      let step_started = ref false in
                      let ordinals = Hashtbl.create 4 in
                      let next_ordinal kind =
                        let n =
                          Option.value (Hashtbl.find_opt ordinals kind)
                            ~default:0
                        in
                        Hashtbl.replace ordinals kind (n + 1);
                        n
                      in
                      let slots = Hashtbl.create 8 in
                      let slot_text kind id =
                        Option.value
                          (Hashtbl.find_opt slots (kind ^ "\000" ^ id))
                          ~default:""
                      in
                      let tool_inputs = Hashtbl.create 4 in
                      let tool_names = Hashtbl.create 4 in
                      let tool_started = Hashtbl.create 4 in
                      let render_tool ~id ~name ~input ~result ~timestamp =
                        if Hashtbl.mem printed ("tool\000" ^ id) then ()
                        else begin
                          Hashtbl.replace printed ("tool\000" ^ id) "";
                          let start =
                            Option.value (Hashtbl.find_opt tool_started id)
                              ~default:timestamp
                          in
                          let time =
                            Json.Object
                              [
                                ("start", Json.Number (Int64.to_string start));
                                ( "end",
                                  Json.Number (Int64.to_string timestamp) );
                              ]
                          in
                          let state, output_text, error_message =
                            match result with
                            | Message.Object fields
                              when List.assoc_opt "type" fields
                                   = Some (Message.String "error") ->
                                let message =
                                  match List.assoc_opt "value" fields with
                                  | Some (Message.String s) -> s
                                  | _ -> ""
                                in
                                ( Json.Object
                                    [
                                      ("status", Json.String "error");
                                      ("input", json_of_message input);
                                      ("error", Json.String message);
                                      ("metadata", Json.Object []);
                                      ("time", time);
                                    ],
                                  "",
                                  Some message )
                            | Message.String text ->
                                ( Json.Object
                                    [
                                      ("status", Json.String "completed");
                                      ("input", json_of_message input);
                                      ("output", Json.String text);
                                      ("title", Json.String name);
                                      ("metadata", Json.Object []);
                                      ("time", time);
                                    ],
                                  text,
                                  None )
                            | other ->
                                let text = Json.to_string (json_of_message other) in
                                ( Json.Object
                                    [
                                      ("status", Json.String "completed");
                                      ("input", json_of_message input);
                                      ("output", Json.String text);
                                      ("title", Json.String name);
                                      ("metadata", Json.Object []);
                                      ("time", time);
                                    ],
                                  text,
                                  None )
                          in
                          let part =
                            Json.Object
                              [
                                ("partID", Json.String (part_id ("tool-" ^ id)));
                                ("sessionID", Json.String session_id);
                                ("messageID", Json.String assistant_id);
                                ("type", Json.String "tool");
                                ("id", Json.String id);
                                ("tool", Json.String name);
                                ("state", state);
                              ]
                          in
                          if emit "tool_use" timestamp [ ("part", part) ] then ()
                          else
                            (* toolInlineInfo fallback shape; per-tool
                               titles join with the mini tool segment. *)
                            let title =
                              match input with
                              | Message.Object [] -> "Unknown"
                              | _ -> Json.to_string (json_of_message input)
                            in
                            match error_message with
                            | Some message ->
                                ui_line
                                  (text_normal ^ "✗ " ^ text_normal ^ name
                                 ^ " " ^ title ^ " failed");
                                report_error ~sink ~format:Default message
                            | None ->
                                if name = "bash" || name = "shell" then begin
                                  let command =
                                    match input with
                                    | Message.Object fields -> (
                                        match List.assoc_opt "command" fields with
                                        | Some (Message.String s) -> s
                                        | _ -> "")
                                    | _ -> ""
                                  in
                                  ui_empty ();
                                  ui_line (text_normal ^ "$ " ^ text_normal ^ command);
                                  if String.trim output_text <> "" then
                                    ui_line output_text;
                                  ui_empty ()
                                end
                                else
                                  ui_line
                                    (text_normal ^ "⚙ " ^ text_normal ^ name
                                   ^ " " ^ title)
                        end
                      in
                      let state = Turn.empty () in
                      let on_event event =
                        let timestamp = now () in
                        ignore (Turn.reduce state event);
                        match event with
                        | Turn.Step_start _ ->
                            if not !step_started then begin
                              step_started := true;
                              let part =
                                Json.Object
                                  [
                                    ("id", Json.String (part_id "step-start"));
                                    ("sessionID", Json.String session_id);
                                    ("messageID", Json.String assistant_id);
                                    ("type", Json.String "step-start");
                                  ]
                              in
                              if
                                not
                                  (emit "step_start" timestamp
                                     [ ("part", part) ])
                              then
                                block
                                  ("> " ^ target.agent ^ " · "
                                  ^ Option.fold ~none:""
                                      ~some:(fun (m : Message.model_ref) -> m.id)
                                      target.model)
                            end
                        | Turn.Step_finish { finish; usage; _ } ->
                            let tokens = Turn.tokens_of_usage usage in
                            let cost =
                              Option.bind usage (fun u -> u.Turn.cost_usd)
                              |> Option.value ~default:0.
                            in
                            let part =
                              Json.Object
                                [
                                  ("id", Json.String (part_id "step-finish"));
                                  ("sessionID", Json.String session_id);
                                  ("messageID", Json.String assistant_id);
                                  ("type", Json.String "step-finish");
                                  ( "reason",
                                    Json.String
                                      (Turn.finish_reason_to_string
                                         finish.Turn.reason) );
                                  ( "cost",
                                    json_of_message (Message.Float cost) );
                                  ( "tokens",
                                    json_of_message
                                      (Message_json.tokens_to_json tokens) );
                                ]
                            in
                            ignore
                              (emit "step_finish" timestamp [ ("part", part) ])
                        | Turn.Text_start { id; _ } ->
                            Hashtbl.replace slots ("text\000" ^ id) ""
                        | Turn.Reasoning_start { id; _ } ->
                            Hashtbl.replace slots ("reasoning\000" ^ id) ""
                        | Turn.Text_delta { id; text; _ } ->
                            Hashtbl.replace slots ("text\000" ^ id)
                              (slot_text "text" id ^ text)
                        | Turn.Reasoning_delta { id; text; _ } ->
                            Hashtbl.replace slots ("reasoning\000" ^ id)
                              (slot_text "reasoning" id ^ text)
                        | Turn.Text_end { id; text; _ } ->
                            let full =
                              Option.value text ~default:(slot_text "text" id)
                            in
                            render_text ~kind:"text"
                              ~ordinal:(next_ordinal "text") ~text:full
                              ~metadata:None ~start:timestamp ~finish:timestamp
                        | Turn.Reasoning_end { id; text; native } ->
                            let full =
                              Option.value text
                                ~default:(slot_text "reasoning" id)
                            in
                            render_text ~kind:"reasoning"
                              ~ordinal:(next_ordinal "reasoning") ~text:full
                              ~metadata:native ~start:timestamp
                              ~finish:timestamp
                        | Turn.Tool_input_start { id; name; _ } ->
                            Hashtbl.replace tool_names id name;
                            Hashtbl.replace tool_started id timestamp
                        | Turn.Tool_call { id; name; input; _ } ->
                            Hashtbl.replace tool_names id name;
                            Hashtbl.replace tool_inputs id input;
                            if not (Hashtbl.mem tool_started id) then
                              Hashtbl.replace tool_started id timestamp
                        | Turn.Tool_result { id; name; result; _ } ->
                            render_tool ~id
                              ~name:
                                (Option.value (Hashtbl.find_opt tool_names id)
                                   ~default:name)
                              ~input:
                                (Option.value (Hashtbl.find_opt tool_inputs id)
                                   ~default:(Message.Object []))
                              ~result ~timestamp
                        | Turn.Finish _ | Turn.Raw _ | Turn.Tool_input_delta _
                        | Turn.Tool_input_end _ | Turn.Tool_input_error _ ->
                            ()
                      in
                      let request =
                        {
                          session_id;
                          message = prompt_text;
                          files = attachments;
                          agent = target.agent;
                          model = target.model;
                          auto = options.auto;
                          thinking = options.thinking;
                          format = options.format;
                        }
                      in
                      let base_outcome =
                        {
                          exit_code = 0;
                          session_id = Some session_id;
                          resume = target.resume;
                          forked_from = target.forked_from;
                          title;
                          archived;
                          worktree = options.worktree;
                        }
                      in
                      match transport request on_event with
                      | Error message ->
                          report_error ~sink ~format:options.format
                            ~session_id message;
                          { base_outcome with exit_code = 1 }
                      | Ok () -> (
                          match Turn.complete state with
                          | Error message ->
                              report_error ~sink ~format:options.format
                                ~session_id message;
                              { base_outcome with exit_code = 1 }
                          | Ok result ->
                              let model =
                                Option.value target.model
                                  ~default:
                                    {
                                      Message.id = "";
                                      providerID = "";
                                      variant = None;
                                    }
                              in
                              ignore
                                (Session.add_message session
                                   (Message.assistant
                                      ~finish:
                                        (Turn.finish_reason_to_string
                                           result.Turn.finish.Turn.reason)
                                      ?cost:
                                        (Option.bind result.Turn.usage
                                           (fun u -> u.Turn.cost_usd))
                                      ~tokens:result.Turn.tokens
                                      ~agent:target.agent ~model
                                      result.Turn.content));
                              if result.Turn.finish.Turn.reason = Turn.Error
                              then begin
                                let message =
                                  Option.value result.Turn.finish.Turn.detail
                                    ~default:"Session failed"
                                in
                                ignore
                                  (Session.add_message session
                                     (Message.idle
                                        ~error:
                                          {
                                            Message.type_ = "unknown";
                                            message;
                                            status = None;
                                            retryAfterMs = None;
                                          }
                                        "failed"));
                                report_error ~sink ~format:options.format
                                  ~session_id message;
                                { base_outcome with exit_code = 1 }
                              end
                              else begin
                                ignore
                                  (Session.add_message session
                                     (Message.idle "succeeded"));
                                base_outcome
                              end)))))

(* Convenience for cli wiring later: parse then execute; parse
   failures are reported like run errors (help display stays in
   cli.ml, which owns the help text). *)
let run_args ~store ~transport ~sink ?piped ?directory ?now args =
  match parse args with
  | Error message ->
      report_error ~sink ~format:Default message;
      { (failed_outcome default_options) with exit_code = 1 }
  | Ok options ->
      execute ~store ~transport ~sink ?piped ?directory ?now options
