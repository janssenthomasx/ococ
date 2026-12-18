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

let bool_expected =
  "\"true\" | \"yes\" | \"on\" | \"1\" | \"y\" | \"false\" | \"no\" | \"off\" | \
   \"0\" | \"n\""

let bool_of_string_opt = function
  | "true" | "yes" | "on" | "1" | "y" -> Some true
  | "false" | "no" | "off" | "0" | "n" -> Some false
  | _ -> None

let flag_like token =
  String.length token > 1 && token.[0] = '-'
  && (token.[1] = '-' || (token.[1] >= 'a' && token.[1] <= 'z')
     || (token.[1] >= 'A' && token.[1] <= 'Z'))

(* Negative numeric tokens are message positionals, never flag
   clusters (verified against the original binary). *)
let negative_numeric token =
  let n = String.length token in
  let digit i = i < n && token.[i] >= '0' && token.[i] <= '9' in
  let rec digits i = if digit i then digits (i + 1) else i in
  if n < 2 || token.[0] <> '-' then false
  else
    let int_end = digits 1 in
    let mantissa_end, ok =
      if int_end > 1 then
        if int_end < n && token.[int_end] = '.' then
          (digits (int_end + 1), true)
        else (int_end, true)
      else if token.[1] = '.' then
        let frac_end = digits 2 in
        (frac_end, frac_end > 2)
      else (1, false)
    in
    if not ok then false
    else if mantissa_end = n then true
    else if token.[mantissa_end] = 'e' || token.[mantissa_end] = 'E' then
      let j =
        if
          mantissa_end + 1 < n
          && (token.[mantissa_end + 1] = '+'
             || token.[mantissa_end + 1] = '-')
        then mantissa_end + 2
        else mantissa_end + 1
      in
      let exp_end = digits j in
      exp_end > j && exp_end = n
    else false

(* Did-you-mean candidates in run spec order; global flags and
   help/version excluded (verified against the original binary). *)
let run_candidates =
  [ "--continue"; "-c"; "--session"; "-s"; "--fork"; "--worktree"; "-w";
    "--model"; "-m"; "--agent"; "--format"; "--file"; "-f"; "--title";
    "--archived"; "--thinking"; "--auto" ]

let levenshtein a b =
  let la = String.length a and lb = String.length b in
  let prev = Array.init (lb + 1) (fun j -> j) in
  for i = 1 to la do
    let cur = Array.make (lb + 1) i in
    for j = 1 to lb do
      let cost = if a.[i - 1] = b.[j - 1] then 0 else 1 in
      cur.(j) <-
        min (min (prev.(j) + 1) (cur.(j - 1) + 1)) (prev.(j - 1) + cost)
    done;
    Array.blit cur 0 prev 0 (lb + 1)
  done;
  prev.(lb)

let strip_dashes name =
  let rec go i =
    if i < String.length name && name.[i] = '-' then go (i + 1) else i
  in
  let i = go 0 in
  String.sub name i (String.length name - i)

let unrecognized name =
  let target = strip_dashes name in
  let scored =
    List.map
      (fun candidate -> (candidate, levenshtein target (strip_dashes candidate)))
      run_candidates
  in
  let best = List.fold_left (fun acc (_, d) -> min acc d) max_int scored in
  let found =
    if best > 2 then []
    else
      List.filter_map
        (fun (candidate, d) -> if d = best then Some candidate else None)
        scored
  in
  Printf.sprintf "Unrecognized flag: %s in command opencode run%s" name
    (match found with
     | [] -> ""
     | _ ->
         "

  Did you mean this?
"
         ^ String.concat "
" (List.map (fun c -> "    " ^ c) found))

let format_errors = function
  | [ error ] -> "
  " ^ error
  | errors -> "S
  " ^ String.concat "
  " errors

let parse args =
  let opts = ref default_options in
  let message = ref [] in
  let errors = ref [] in
  let validation = ref [] in
  let counts = ref [] in
  let set f = opts := f !opts in
  let count canonical =
    let n =
      match List.assoc_opt canonical !counts with
      | Some n -> n + 1
      | None -> 1
    in
    counts := (canonical, n) :: List.remove_assoc canonical !counts;
    if n = 2 && canonical <> "--file" then
      validation :=
        !validation
        @ [
            Printf.sprintf
              "Invalid value for flag %s: \"2 occurrences\". Expected: at \
               most 1 value"
              canonical;
          ]
  in
  let expected_of = function
    | "--format" -> "default | json"
    | "--log-level" ->
        "all | trace | debug | info | warn | warning | error | fatal | none"
    | "--completions" -> "bash | zsh | fish | powershell | sh | pwsh"
    | _ -> "string"
  in
  let missing canonical =
    errors :=
      !errors
      @ [
          Printf.sprintf "Missing value for flag %s. Expected: %s" canonical
            (expected_of canonical);
        ]
  in
  let apply_bool canonical value =
    match canonical with
    | "--continue" -> set (fun o -> { o with continue_ = value })
    | "--fork" -> set (fun o -> { o with fork = value })
    | "--archived" -> set (fun o -> { o with archived = value })
    | "--thinking" -> set (fun o -> { o with thinking = value })
    | "--auto" | "--yolo" | "--dangerously-skip-permissions" ->
        set (fun o -> { o with auto = o.auto || value })
    | "--standalone" -> set (fun o -> { o with standalone = value })
    | _ -> ()
  in
  let bool_flag canonical negated inline rest loop =
    count canonical;
    (* A boolean flag consumes a following boolean literal token
       as its value (run --thinking true = no message). *)
    let inline, rest, space_form =
      match (inline, rest) with
      | None, next :: rest' when bool_of_string_opt next <> None ->
          (Some next, rest', true)
      | _ -> (inline, rest, false)
    in
    (match inline with
     | None -> apply_bool canonical (not negated)
     | Some value when negated ->
         errors :=
           !errors
           @ [
               Printf.sprintf
                 "Invalid value for flag %s: %S. Expected: omit the value \
                  and use --no-%s%s by itself to set %s to false"
                 canonical value
                 (String.sub canonical 2 (String.length canonical - 2))
                 (if space_form then "" else "=" ^ value)
                 canonical;
             ]
     | Some "" ->
         errors :=
           !errors
           @ [
               Printf.sprintf "Missing value for flag %s. Expected %s"
                 canonical bool_expected;
             ]
     | Some value -> (
         match bool_of_string_opt value with
         | Some parsed -> apply_bool canonical parsed
         | None ->
             validation :=
               !validation
               @ [
                   Printf.sprintf
                     "Invalid value for flag %s: %S. Expected %s" canonical
                     value bool_expected;
                 ]));
    loop rest
  in
  let apply_value canonical value =
    match canonical with
    | "--session" -> set (fun o -> { o with session = Some value })
    | "--model" -> set (fun o -> { o with model = Some value })
    | "--agent" -> set (fun o -> { o with agent = Some value })
    | "--title" -> set (fun o -> { o with title = Some value })
    | "--server" ->
        (* Parse-level shape validation, same rule as the generic
           flag parser: http(s) URL or host[:port], no credentials
           or whitespace. *)
        let valid =
          let authority =
            match String.index_opt value ':' with
            | Some i
              when i + 2 < String.length value
                   && String.sub value (i + 1) 2 = "//" ->
                if not (List.mem (String.sub value 0 i) [ "http"; "https" ])
                then None
                else
                  let rest =
                    String.sub value (i + 3) (String.length value - i - 3)
                  in
                  Some
                    (match String.index_opt rest '/' with
                     | Some j -> String.sub rest 0 j
                     | None -> rest)
            | _ ->
                Some
                  (match String.index_opt value '/' with
                   | Some j -> String.sub value 0 j
                   | None -> value)
          in
          (not
             (String.exists
                (fun c -> c = ' ' || c = '\t' || c = '\n' || c = '@')
                value))
          &&
          match authority with
          | None -> false
          | Some host ->
              let hostname, port =
                if String.length host > 0 && host.[0] = '[' then
                  match String.index_opt host ']' with
                  | Some i ->
                      ( String.sub host 0 (i + 1),
                        if i + 1 < String.length host && host.[i + 1] = ':'
                        then
                          Some
                            (String.sub host (i + 2)
                               (String.length host - i - 2))
                        else if i + 1 = String.length host then None
                        else Some "" )
                  | None -> (host, Some "")
                else
                  match String.rindex_opt host ':' with
                  | Some i ->
                      ( String.sub host 0 i,
                        Some
                          (String.sub host (i + 1)
                             (String.length host - i - 1)) )
                  | None -> (host, None)
              in
              hostname <> ""
              && String.for_all
                   (fun c ->
                     (c >= 'a' && c <= 'z')
                     || (c >= 'A' && c <= 'Z')
                     || (c >= '0' && c <= '9')
                     || String.contains "._-[]:" c)
                   hostname
              &&
              match port with
              | None -> true
              | Some port ->
                  port <> ""
                  && String.for_all (fun c -> c >= '0' && c <= '9') port
        in
        if valid then set (fun o -> { o with server = Some value })
        else
          validation :=
            !validation
            @ [
                Printf.sprintf
                  "Invalid value for flag --server: %S. Expected an \
                   http(s) server URL or a host such as example.com"
                  value;
              ]
    | "--format" -> (
        match value with
        | "default" -> set (fun o -> { o with format = Default })
        | "json" -> set (fun o -> { o with format = Json })
        | _ ->
            validation :=
              !validation
              @ [
                  Printf.sprintf
                    "Invalid value for flag --format: %S. Expected: \
                     \"default\" | \"json\""
                    value;
                ])
    | "--log-level" ->
        if
          not
            (List.mem value
               [ "all"; "trace"; "debug"; "info"; "warn"; "warning";
                 "error"; "fatal"; "none" ])
        then
          validation :=
            !validation
            @ [
                Printf.sprintf
                  "Invalid value for flag --log-level: %S. Expected: \
                   \"all\" | \"trace\" | \"debug\" | \"info\" | \"warn\" | \
                   \"warning\" | \"error\" | \"fatal\" | \"none\""
                  value;
              ]
    | "--completions" ->
        if
          not
            (List.mem value
               [ "bash"; "zsh"; "fish"; "powershell"; "sh"; "pwsh" ])
        then
          validation :=
            !validation
            @ [
                Printf.sprintf
                  "Invalid value for flag --completions: %S. Expected: \
                   \"bash\" | \"zsh\" | \"fish\" | \"powershell\" | \"sh\" | \
                   \"pwsh\""
                  value;
              ]
    | "--file" ->
        if List.length !opts.files >= 100 then
          validation :=
            !validation @ [ "--file can be specified at most 100 times" ]
        else set (fun o -> { o with files = o.files @ [ value ] })
    | _ -> ()
  in
  let value_flag canonical inline rest loop =
    count canonical;
    match inline with
    | Some "" when canonical = "--format" || canonical = "--log-level"
                   || canonical = "--completions" ->
        errors :=
          !errors
          @ [
              Printf.sprintf "Missing value for flag %s. Expected: %s"
                canonical
                (String.concat " | "
                   (List.map
                      (fun choice ->
                        Printf.sprintf "%S" (String.trim choice))
                      (String.split_on_char '|' (expected_of canonical))));
            ];
        loop rest
    | Some "" when canonical = "--server" ->
        errors :=
          !errors
          @ [
              "Missing value for flag --server. Expected an http(s) server \
               URL or a host such as example.com";
            ];
        loop rest
    | Some value ->
        apply_value canonical value;
        loop rest
    | None -> (
        match rest with
        | value :: rest' when not (flag_like value) ->
            apply_value canonical value;
            loop rest'
        | _ ->
            missing canonical;
            loop rest)
  in
  let worktree_flag inline rest loop =
    count "--worktree";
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
  in
  let bool_canonical = function
    | "--continue" | "-c" | "--c" -> Some "--continue"
    | "--fork" -> Some "--fork"
    | "--archived" -> Some "--archived"
    | "--thinking" -> Some "--thinking"
    | "--auto" -> Some "--auto"
    | "--yolo" -> Some "--yolo"
    | "--dangerously-skip-permissions" ->
        Some "--dangerously-skip-permissions"
    | "--standalone" -> Some "--standalone"
    | "--print-logs" -> Some "--print-logs"
    | "--wizard" -> Some "--wizard"
    | _ -> None
  in
  let value_canonical = function
    | "--session" | "-s" | "--s" -> Some "--session"
    | "--model" | "-m" | "--m" -> Some "--model"
    | "--agent" -> Some "--agent"
    | "--title" -> Some "--title"
    | "--server" -> Some "--server"
    | "--log-level" -> Some "--log-level"
    | "--completions" -> Some "--completions"
    | "--format" -> Some "--format"
    | "--file" | "-f" | "--f" -> Some "--file"
    | _ -> None
  in
  let rec loop = function
    | [] -> ()
    | "--" :: rest -> message := !message @ rest
    | arg :: rest -> (
        let name, inline = split_eq arg in
        if String.length name >= 2 && name.[0] = '-' && name.[1] = '-' then
          match (bool_canonical name, value_canonical name) with
          | Some canonical, _ -> bool_flag canonical false inline rest loop
          | _, Some canonical -> value_flag canonical inline rest loop
          | None, None ->
              if name = "--worktree" || name = "--w" then
                worktree_flag inline rest loop
              else if
                String.length name > 5
                && String.sub name 0 5 = "--no-"
                && bool_canonical
                     ("--" ^ String.sub name 5 (String.length name - 5))
                   <> None
              then
                let canonical =
                  Option.get
                    (bool_canonical
                       ("--" ^ String.sub name 5 (String.length name - 5)))
                in
                bool_flag canonical true inline rest loop
              else begin
                errors := !errors @ [ unrecognized name ];
                loop rest
              end
        else if negative_numeric arg then begin
          message := !message @ [ arg ];
          loop rest
        end
        else if String.length name > 1 && name.[0] = '-' then
          let chars =
            List.init (String.length name - 1) (fun i -> name.[i + 1])
          in
          let rec cluster = function
            | [] -> loop rest
            | [ last ] -> (
                let short = "-" ^ String.make 1 last in
                match (bool_canonical short, value_canonical short) with
                | Some canonical, _ ->
                    bool_flag canonical false inline rest loop
                | _, Some canonical -> value_flag canonical inline rest loop
                | None, None ->
                    if last = 'w' then worktree_flag inline rest loop
                    else if last = 'h' || last = 'v' then loop rest
                    else begin
                      errors := !errors @ [ unrecognized short ];
                      loop rest
                    end)
            | char :: more -> (
                let short = "-" ^ String.make 1 char in
                match (bool_canonical short, value_canonical short) with
                | Some canonical, _ ->
                    count canonical;
                    apply_bool canonical true;
                    cluster more
                | _, Some canonical ->
                    count canonical;
                    missing canonical;
                    cluster more
                | None, None ->
                    if char = 'w' then begin
                      count "--worktree";
                      set (fun o -> { o with worktree = Some Unnamed });
                      cluster more
                    end
                    else if char = 'h' || char = 'v' then cluster more
                    else begin
                      errors := !errors @ [ unrecognized short ];
                      cluster more
                    end)
          in
          cluster chars
        else begin
          message := !message @ [ arg ];
          loop rest
        end)
  in
  loop args;
  match (!errors, !validation) with
  | [], [] -> Ok { !opts with message = !message }
  | [], validation :: _ -> Error (format_errors [ validation ])
  | errors, _ -> Error (format_errors errors)

(* run.ts validation order: fork, then worktree combination, then
   the merged message must be non-blank. *)
let validate (options : options) =
  if options.server <> None && options.standalone then
    Error "--server and --standalone cannot be combined"
  else if
    options.fork && not options.continue_
    && (options.session = None || options.session = Some "")
  then
    Error "--fork requires --continue or --session"
  else if
    options.worktree <> None
    && (options.continue_
       || (options.session <> None && options.session <> Some ""))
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

(* run.ts prepareFile: FSUtil.mimeType(file) is an extension
   lookup with an octet-stream fallback. *)
let mime_of_name name =
  Option.value (Mime.extension_media_type name)
    ~default:"application/octet-stream"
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
          match
            (try
               let channel = open_in_bin path in
               let content =
                 really_input_string channel stat.Unix.st_size
               in
               close_in channel;
               Some content
             with Sys_error _ -> None)
          with
          | Some content -> content
          | None -> raise_notrace Exit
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
        match
          (try prepare_file ~directory file
           with Exit -> Error ("File not found: " ^ file))
        with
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

(* Fork (session-target.ts + Session.fork projector): a new root
   session inheriting project/location/agent/model, title with the
   fork suffix, and a copy of the settled history whose messages
   get fresh ids. Sharing the source message objects/ids made
   id-keyed lookups (prompt idempotency, message owner) resolve to
   the wrong conversation, and dropping project/location ran the
   fork with another project's context. *)
let fork_session ?db store (source : Session.t) =
  match
    Session_store.create store ?agent:source.agent ?model:source.model
      ?title:(Session_deep.fork_title source.title)
      ~projectID:source.projectID ~location:source.location
      ?subpath:source.subpath ?metadata:source.metadata
      ?permissions:source.permissions ()
  with
  | Ok session ->
      let history =
        Session.history source |> List.filter Session_deep.is_settled
      in
      let event_id = Message.create_id () in
      List.iteri
        (fun seq message ->
          ignore
            (Session.add_message session
               (Session_deep.copy_message
                  (Printf.sprintf "%s_%d" event_id seq)
                  message)))
        history;
      (match List.rev history with
       | last :: _ ->
           session.Session.fork <-
             Some
               {
                 Session.sessionID = source.Session.id;
                 boundary_type = "through";
                 boundary_messageID = Message.id last;
               }
       | [] -> ());
      Session.touch session;
      (match (db, List.rev history) with
      | Some db, last :: _ ->
          let copied_seq =
            match Sqlite_store.message_seq db source.Session.id (Message.id last) with
            | Some seq -> seq
            | None -> List.length history - 1
          in
          Session_deep.repl_fork db ~source_id:source.Session.id
            ~target_id:session.Session.id ~through_seq:(Some copied_seq)
      | _ -> ());
      session
  | Error _ -> source

let resolve_target store (options : options) ~directory ~explicit_model =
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
          (* latestSession: newest root, non-archived session in
             this directory. Continuing another project's newest
             session fed its history to this project's prompt. *)
          match
            Session_store.list store ~parent:Session_store.Root
              ~directory ~archived:false ~limit:50 ()
          with
          | listed :: _ ->
              (* materialize with history; listed may be metadata *)
              let session =
                Option.value
                  (Session_store.get store listed.Session.id)
                  ~default:listed
              in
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
                     ?model:selected_model
                     ~location:{ Session.directory; workspaceID = None }
                     ()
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

(* The transport result is a bare message (run.ts reads the
   SessionError off the idle marker); the cli transport parks the
   structured error here so the json line and the recorded idle
   marker keep type/status/retryAfterMs. *)
let structured_error : Message.error option ref = ref None

let set_structured_error error = structured_error := error

(* SIGINT/SIGTERM (run.ts signal): the run cancels its session and
   returns without an error line; exit code comes from the signal. *)
let cancelled = ref false
let set_cancelled value = cancelled := value
let is_cancelled () = !cancelled

let take_structured_error message =
  let error = !structured_error in
  structured_error := None;
  match error with
  | Some error when error.Message.message = message -> Some error
  | _ -> None

(* reportRunError: json error line on stdout with sessionID (""
   when unknown), otherwise the red UI error on stderr; exit
   code 1. The json error is the full SessionError
   (noninteractive.ts renderer.error), unknown/message only for
   a bare failure. *)
let report_error ~sink ~format ?session_id ?error message =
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
                 (match error with
                  | Some error ->
                      [ ("type", Json.String error.Message.type_);
                        ("message", Json.String error.Message.message) ]
                      @ (match error.Message.status with
                         | Some status ->
                             [ ("status", Json.Number (string_of_int status)) ]
                         | None -> [])
                      @ (match error.Message.retryAfterMs with
                         | Some ms ->
                             [ ("retryAfterMs",
                                Json.Number (string_of_int ms)) ]
                         | None -> [])
                  | None ->
                      [ ("type", Json.String "unknown");
                        ("message", Json.String message) ]) );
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
    ?(now = Message.now_ms) ?(validate_agent = fun _ -> Ok ())
    (options : options) =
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
              (* The sessionID schema (string starting with "ses")
                 is validated by the session create/get route after
                 message/file preparation and before model/agent
                 resolution; an empty id fails on the create "id"
                 field instead. *)
              match options.session with
              | Some session_id
                when String.length session_id < 3
                     || String.sub session_id 0 3 <> "ses" ->
                  fail
                    (Printf.sprintf
                       "Expected a string starting with \"ses\"\n  at \
                        [\"%s\"]"
                       (if session_id = "" then "id" else "sessionID"))
              | _ -> (
              let explicit_model =
                match options.model with
                | None | Some "" -> Ok None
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
                  (* Session creation validates the agent before the
                     model is resolved for the prompt, so an unknown
                     --agent beats an unavailable -m model. *)
                  match
                    match options.agent with
                    | None -> Ok ()
                    | Some agent -> validate_agent agent
                  with
                  | Error message -> fail message
                  | Ok () -> (
                  match resolve_target store options ~directory ~explicit_model with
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
                      if archived then
                        session.Session.time_archived <-
                          Some (Message.now_ms ());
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
                      let steps_started = Hashtbl.create 4 in
                      let tool_progress = Hashtbl.create 4 in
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
                      let render_tool ~id ~name ~input ~result ~metadata ~timestamp =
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
                                      ("metadata", metadata);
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
                                      ("metadata", metadata);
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
                                      ("metadata", metadata);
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
                        | Turn.Step_start { index } ->
                            (* noninteractive.ts: every step (incl.
                               retries/multi-step tool loops) emits
                               its own step_start / header. *)
                            if not (Hashtbl.mem steps_started index) then begin
                              Hashtbl.replace steps_started index ();
                              let part =
                                Json.Object
                                  [
                                    ( "id",
                                      Json.String
                                        (part_id
                                           (Printf.sprintf "step-start-%d"
                                              index)) );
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
                        | Turn.Step_finish { index; finish; usage; _ } ->
                            let tokens = Turn.tokens_of_usage usage in
                            let cost =
                              Option.bind usage (fun u -> u.Turn.cost_usd)
                              |> Option.value ~default:0.
                            in
                            let part =
                              Json.Object
                                [
                                  ( "id",
                                    Json.String
                                      (part_id
                                         (Printf.sprintf "step-finish-%d"
                                            index)) );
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
                        | Turn.Tool_result { id; name; result; metadata; _ } ->
                            let metadata =
                              match metadata with
                              | Some fields ->
                                  json_of_message (Message.Object fields)
                              | None -> (
                                  match Hashtbl.find_opt tool_progress id with
                                  | Some fields ->
                                      json_of_message (Message.Object fields)
                                  | None -> Json.Object [])
                            in
                            render_tool ~metadata ~id
                              ~name:
                                (Option.value (Hashtbl.find_opt tool_names id)
                                   ~default:name)
                              ~input:
                                (Option.value (Hashtbl.find_opt tool_inputs id)
                                   ~default:(Message.Object []))
                              ~result ~timestamp
                        | Turn.Tool_progress { id; metadata } ->
                            Hashtbl.replace tool_progress id metadata
                        | Turn.Finish _ | Turn.Raw _ | Turn.Compaction _
                        | Turn.Tool_input_delta _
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
                          let error = take_structured_error message in
                          Session.record_turn_failure ?error session message;
                          if not !cancelled then
                            report_error ~sink ~format:options.format
                              ~session_id ?error message;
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
                                      ~time_completed:(Message.now_ms ())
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
                                let idle_message =
                                  Message.idle
                                    ~error:(Message.error_of_message message)
                                    "failed"
                                in
                                ignore
                                  (Session.add_message session idle_message);
                                Session_view.apply_execution session
                                  ~now:(Message.time_created idle_message)
                                  ~outcome:"failed" ~reason:"user";
                                report_error ~sink ~format:options.format
                                  ~session_id message;
                                { base_outcome with exit_code = 1 }
                              end
                              else begin
                                let idle_message =
                                  Message.idle "succeeded"
                                in
                                ignore
                                  (Session.add_message session idle_message);
                                Session_view.apply_execution session
                                  ~now:(Message.time_created idle_message)
                                  ~outcome:"succeeded" ~reason:"user";
                                base_outcome
                              end)))))))

(* Convenience for cli wiring: parse then execute; parse
   failures are reported like run errors (help display stays in
   cli.ml, which owns the help text). *)
let run_args ~store ~transport ~sink ?piped ?directory ?now args =
  match parse args with
  | Error message ->
      report_error ~sink ~format:Default message;
      { (failed_outcome default_options) with exit_code = 1 }
  | Ok options ->
      execute ~store ~transport ~sink ?piped ?directory ?now options
