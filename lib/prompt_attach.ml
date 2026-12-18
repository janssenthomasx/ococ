(* Prompt attachments + history persistence, mirroring
   component/prompt/local-attachment.ts, prompt/attachment.ts and
   prompt/history.tsx. Clipboard reads are bounded: tool probe is
   PATH lookup only, the read itself runs with a hard timeout so a
   wedged xclip/wl-paste never blocks the TUI. *)

let max_local_attachment_bytes = 20 * 1024 * 1024
let max_pasted_filepaths = 32

let mime_of_path path =
  let ext =
    match String.rindex_opt path '.' with
    | Some i ->
        String.lowercase_ascii (String.sub path i (String.length path - i))
    | None -> ""
  in
  match ext with
  | ".avif" -> Some "image/avif"
  | ".gif" -> Some "image/gif"
  | ".jpeg" | ".jpg" -> Some "image/jpeg"
  | ".m4v" -> Some "video/x-m4v"
  | ".mov" -> Some "video/quicktime"
  | ".mp4" -> Some "video/mp4"
  | ".pdf" -> Some "application/pdf"
  | ".png" -> Some "image/png"
  | ".svg" -> Some "image/svg+xml"
  | ".webp" -> Some "image/webp"
  | _ -> None

let base64 = Tui_effects.base64

let read_bounded path max_bytes =
  try
    let st = Unix.stat path in
    if st.Unix.st_kind <> Unix.S_REG || st.Unix.st_size > max_bytes then None
    else
      let ic = open_in_bin path in
      let data = really_input_string ic st.Unix.st_size in
      close_in ic;
      if String.length data > max_bytes then None else Some data
  with _ -> None

type attachment =
  | Svg_text of { content : string; filename : string }
  | File_data of { uri : string; filename : string; path : string }

let read_local path max_bytes =
  match mime_of_path path with
  | None -> None
  | Some mime
    when not
           (String.length mime >= 6
           && String.sub mime 0 6 = "image/"
           || mime = "application/pdf") ->
      None
  | Some "image/svg+xml" -> (
      match read_bounded path max_bytes with
      | Some content ->
          Some (Svg_text { content; filename = Filename.basename path })
      | None -> None)
  | Some mime -> (
      match read_bounded path max_bytes with
      | Some content ->
          Some
            (File_data
               {
                 uri = "data:" ^ mime ^ ";base64," ^ base64 content;
                 filename = Filename.basename path;
                 path =
                   (if Filename.is_relative path then
                      Filename.concat (Sys.getcwd ()) path
                    else path);
               })
      | None -> None)

(* normalizePastedFilepath (non-win32): strip quotes, file:// decode,
   WSL drive mapping, backslash unescape *)
let normalize_filepath value =
  let raw =
    let n = String.length value in
    let a = ref 0 and b = ref n in
    while !a < n && (value.[!a] = '\'' || value.[!a] = '"') do
      incr a
    done;
    while !b > !a && (value.[!b - 1] = '\'' || value.[!b - 1] = '"') do
      decr b
    done;
    String.sub value !a (!b - !a)
  in
  if String.length raw >= 7 && String.sub raw 0 7 = "file://" then
    let rest = String.sub raw 7 (String.length raw - 7) in
    let path =
      if String.length rest >= 9 && String.sub rest 0 9 = "localhost" then
        String.sub rest 9 (String.length rest - 9)
      else rest
    in
    (* percent-decode, reject encoded separators like the original *)
    let lower = String.lowercase_ascii path in
    let contains sub =
      let rec go i =
        i + String.length sub <= String.length lower
        && (String.sub lower i (String.length sub) = sub || go (i + 1))
      in
      go 0
    in
    if contains "%2f" || contains "%5c" then raw
    else
      let buf = Buffer.create (String.length path) in
      let rec go i =
        if i < String.length path then
          if
            path.[i] = '%' && i + 2 < String.length path
          then
            match int_of_string_opt ("0x" ^ String.sub path (i + 1) 2) with
            | Some c ->
                Buffer.add_char buf (Char.chr c);
                go (i + 3)
            | None ->
                Buffer.add_char buf path.[i];
                go (i + 1)
          else begin
            Buffer.add_char buf path.[i];
            go (i + 1)
          end
      in
      go 0;
      Buffer.contents buf
  else if
    String.length raw >= 3
    && raw.[1] = ':'
    && (raw.[2] = '\\' || raw.[2] = '/')
    && ((raw.[0] >= 'A' && raw.[0] <= 'Z') || (raw.[0] >= 'a' && raw.[0] <= 'z'))
  then
    "/mnt/"
    ^ String.make 1 (Char.lowercase_ascii raw.[0])
    ^ "/"
    ^ String.map
        (fun c -> if c = '\\' then '/' else c)
        (String.sub raw 3 (String.length raw - 3))
  else
    let buf = Buffer.create (String.length raw) in
    let rec go i =
      if i < String.length raw then
        if raw.[i] = '\\' && i + 1 < String.length raw then begin
          Buffer.add_char buf raw.[i + 1];
          go (i + 2)
        end
        else begin
          Buffer.add_char buf raw.[i];
          go (i + 1)
        end
    in
    go 0;
    Buffer.contents buf

(* parsePastedFilepaths: shell-ish split with quotes/escapes *)
let parse_filepaths value =
  let result = ref [] in
  let current = Buffer.create 64 in
  let quote = ref None in
  let ok = ref true in
  let push () =
    if Buffer.length current > 0 then begin
      result := normalize_filepath (Buffer.contents current) :: !result;
      Buffer.clear current
    end
  in
  let n = String.length value in
  let rec go i =
    if i < n && !ok then
      let c = value.[i] in
      match !quote with
      | Some q ->
          if c = q then begin
            quote := None;
            go (i + 1)
          end
          else if c = '\\' && q = '"' && i + 1 < n then begin
            Buffer.add_char current value.[i + 1];
            go (i + 2)
          end
          else begin
            Buffer.add_char current c;
            go (i + 1)
          end
      | None ->
          if c = '\'' || c = '"' then begin
            quote := Some c;
            go (i + 1)
          end
          else if c = '\\' && i + 1 < n then begin
            Buffer.add_char current value.[i + 1];
            go (i + 2)
          end
          else if c = ' ' || c = '\t' || c = '\n' || c = '\r' then begin
            push ();
            if List.length !result > max_pasted_filepaths then ok := false;
            go (i + 1)
          end
          else begin
            Buffer.add_char current c;
            go (i + 1)
          end
  in
  go 0;
  if !quote <> None || not !ok then []
  else begin
    push ();
    if List.length !result > max_pasted_filepaths then []
    else List.rev !result
  end

(* resolvePastedAttachments: single path, else multi-path within the
   shared 20MB budget; any failure leaves the paste as text *)
let resolve_pasted text =
  let pasted = String.trim text in
  let filepath = normalize_filepath pasted in
  if
    (String.length filepath >= 7 && String.sub filepath 0 7 = "http://")
    || (String.length filepath >= 8 && String.sub filepath 0 8 = "https://")
  then None
  else
    match read_local filepath max_local_attachment_bytes with
    | Some attachment -> Some [ attachment ]
    | None -> (
        let filepaths = parse_filepaths pasted in
        if List.length filepaths <= 1 then None
        else
          let rec go remaining acc = function
            | [] -> Some (List.rev acc)
            | candidate :: rest -> (
                match read_local candidate remaining with
                | None -> None
                | Some attachment ->
                    let size =
                      match attachment with
                      | Svg_text { content; _ } -> String.length content
                      | File_data { uri; _ } ->
                          (* base64 inflates 4/3; budget on raw approx *)
                          String.length uri * 3 / 4
                    in
                    go (remaining - size) (attachment :: acc) rest)
          in
          go max_local_attachment_bytes [] filepaths)

(* promptAttachmentLabel: [Image N]/[PDF N], N past highest existing *)
let label_for files uri =
  let kind =
    if String.length uri >= 11 && String.sub uri 0 11 = "data:image/" then
      Some "Image"
    else if
      String.length uri >= 21 && String.sub uri 0 21 = "data:application/pdf;"
    then Some "PDF"
    else None
  in
  match kind with
  | None -> None
  | Some kind ->
      let prefix = "[" ^ kind ^ " " in
      let highest =
        List.fold_left
          (fun acc (f : Tui_input.file_chip) ->
            let label = f.label in
            if
              String.length label > String.length prefix
              && String.sub label 0 (String.length prefix) = prefix
              && label.[String.length label - 1] = ']'
            then
              match
                int_of_string_opt
                  (String.sub label (String.length prefix)
                     (String.length label - String.length prefix - 1))
              with
              | Some n -> max acc n
              | None -> acc
            else acc)
          0 files
      in
      Some (Printf.sprintf "[%s %d]" kind (highest + 1))

(* --- clipboard read (ctrl+v prompt.paste) --- *)

type clipboard_content = Image of string * string (* mime, base64 *)
  | Text of string

let which name =
  let path = try Sys.getenv "PATH" with Not_found -> "" in
  String.split_on_char ':' path
  |> List.exists (fun dir ->
         dir <> "" && Sys.file_exists (Filename.concat dir name))

(* Run argv capturing stdout with a hard deadline; kill on timeout.
   Returns None on any failure. Never blocks past [timeout]. *)
let run_capture ?(timeout = 2.0) argv =
  try
    let read_fd, write_fd = Unix.pipe ~cloexec:true () in
    let devnull = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0 in
    let pid =
      Unix.create_process argv.(0) argv Unix.stdin write_fd devnull
    in
    Unix.close write_fd;
    Unix.close devnull;
    Unix.set_nonblock read_fd;
    let buf = Buffer.create 65536 in
    let chunk = Bytes.create 65536 in
    let deadline = Unix.gettimeofday () +. timeout in
    let rec loop () =
      let remaining = deadline -. Unix.gettimeofday () in
      if remaining <= 0. then `Timeout
      else
        match Unix.select [ read_fd ] [] [] remaining with
        | [], _, _ -> `Timeout
        | _ -> (
            match Unix.read read_fd chunk 0 (Bytes.length chunk) with
            | 0 -> `Done
            | n ->
                Buffer.add_subbytes buf chunk 0 n;
                if Buffer.length buf > max_local_attachment_bytes then
                  `Timeout
                else loop ()
            | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> loop ())
    in
    let outcome = loop () in
    Unix.close read_fd;
    (match outcome with
     | `Timeout -> (try Unix.kill pid Sys.sigkill with _ -> ())
     | `Done -> ());
    let _, status = Unix.waitpid [] pid in
    match (outcome, status) with
    | `Done, Unix.WEXITED 0 -> Some (Buffer.contents buf)
    | _ -> None
  with _ -> None

let image_mime_of_bytes data =
  let starts prefix =
    String.length data >= String.length prefix
    && String.sub data 0 (String.length prefix) = prefix
  in
  if starts "\137PNG\r\n\026\n" then Some "image/png"
  else if starts "\255\216\255" then Some "image/jpeg"
  else if starts "GIF8" then Some "image/gif"
  else if starts "RIFF" && String.length data >= 12 && String.sub data 8 4 = "WEBP"
  then Some "image/webp"
  else None

(* Linux first (wl-paste/xclip/xsel), then pngpaste/pbpaste, then
   WSL powershell. Image wins over text, as clipboard.read does. *)
let read_clipboard () =
  let image_cmds =
    [
      ("wl-paste", [| "wl-paste"; "--type"; "image/png" |]);
      ("xclip", [| "xclip"; "-selection"; "clipboard"; "-t"; "image/png"; "-o" |]);
      ("xsel", [| "xsel"; "--clipboard"; "--output" |]);
      ("pngpaste", [| "pngpaste"; "-" |]);
    ]
  in
  let rec try_image = function
    | [] -> None
    | (name, argv) :: rest ->
        if not (which name) then try_image rest
        else
          match run_capture argv with
          | Some data -> (
              match image_mime_of_bytes data with
              | Some mime -> Some (Image (mime, base64 data))
              | None -> try_image rest)
          | None -> try_image rest
  in
  match try_image image_cmds with
  | Some _ as found -> found
  | None ->
      let text_cmds =
        [
          ("wl-paste", [| "wl-paste"; "--no-newline" |]);
          ("xclip", [| "xclip"; "-selection"; "clipboard"; "-o" |]);
          ("xsel", [| "xsel"; "--clipboard"; "--output" |]);
          ("pbpaste", [| "pbpaste" |]);
        ]
      in
      let rec try_text = function
        | [] -> None
        | (name, argv) :: rest ->
            if not (which name) then try_text rest
            else
              match run_capture argv with
              | Some data when data <> "" -> Some (Text data)
              | _ -> try_text rest
      in
      try_text text_cmds

(* --- prompt-history.jsonl (prompt/history.tsx) --- *)

let history_path state_dir = Filename.concat state_dir "prompt-history.jsonl"

let entry_to_json (entry : Tui_input.history_entry) =
  let pasted =
    Json.Array
      (List.map
         (fun (p : Tui_input.pasted) ->
           Json.Object
             [
               ("text", Json.String p.text);
               ( "source",
                 Json.Object
                   [
                     ("start", Json.Number (string_of_int p.start));
                     ("end", Json.Number (string_of_int p.stop));
                     ("text", Json.String p.label);
                   ] );
             ])
         entry.pasted)
  in
  let files =
    List.map
      (fun (f : Tui_input.file_chip) ->
        Json.Object
          ([
             ("uri", Json.String f.uri);
             ( "mention",
               Json.Object
                 [
                   ("start", Json.Number (string_of_int f.start));
                   ("end", Json.Number (string_of_int f.stop));
                   ("text", Json.String f.label);
                 ] );
           ]
          @ (match f.name with
             | Some name -> [ ("name", Json.String name) ]
             | None -> [])
          @ match f.path with
            | Some path -> [ ("path", Json.String path) ]
            | None -> []))
      entry.files
  in
  Json.Object
    ([
       ("text", Json.String entry.text);
       ("pasted", pasted);
     ]
    @ (if files = [] then [] else [ ("files", Json.Array files) ])
    @
    match entry.mode with
    | Tui_input.Shell -> [ ("mode", Json.String "shell") ]
    | Tui_input.Normal -> [])

let entry_of_json json =
  match (Json.find "text" json, Json.find "pasted" json) with
  | Some (Json.String text), Some (Json.Array pasted_items) ->
      let pasted =
        List.filter_map
          (fun item ->
            match (Json.find "text" item, Json.find "source" item) with
            | Some (Json.String text), Some source -> (
                match
                  ( Json.find "start" source,
                    Json.find "end" source,
                    Json.find "text" source )
                with
                | Some (Json.Number start), Some (Json.Number stop), Some (Json.String label) ->
                    Some
                      {
                        Tui_input.text;
                        label;
                        start = int_of_string start;
                        stop = int_of_string stop;
                      }
                | _ -> None)
            | _ -> None)
          pasted_items
      in
      let files =
        match Json.find "files" json with
        | Some (Json.Array items) ->
            List.filter_map
              (fun item ->
                match Json.find "uri" item with
                | Some (Json.String uri) ->
                    let mention = Json.find "mention" item in
                    let get key =
                      match mention with
                      | Some m -> Json.find key m
                      | None -> None
                    in
                    let start =
                      match get "start" with
                      | Some (Json.Number n) -> int_of_string n
                      | _ -> 0
                    in
                    let stop =
                      match get "end" with
                      | Some (Json.Number n) -> int_of_string n
                      | _ -> start
                    in
                    let label =
                      match get "text" with
                      | Some (Json.String s) -> s
                      | _ -> ""
                    in
                    let name =
                      match Json.find "name" item with
                      | Some (Json.String s) -> Some s
                      | _ -> None
                    in
                    let path =
                      match Json.find "path" item with
                      | Some (Json.String s) -> Some s
                      | _ -> None
                    in
                    Some { Tui_input.uri; name; path; label; start; stop }
                | _ -> None)
              items
        | _ -> []
      in
      let mode =
        match Json.find "mode" json with
        | Some (Json.String "shell") -> Tui_input.Shell
        | _ -> Tui_input.Normal
      in
      Some { Tui_input.text; mode; pasted; mentions = []; files }
  | _ -> None

let parse_history text =
  let entries =
    String.split_on_char '\n' text
    |> List.filter (fun line -> line <> "")
    |> List.filter_map (fun line ->
           match Json.parse line with
           | Ok json -> entry_of_json json
           | Error _ -> None)
  in
  let excess = List.length entries - Tui_input.max_history_entries in
  if excess > 0 then List.filteri (fun i _ -> i >= excess) entries else entries

let write_history path entries =
  try
    let oc = open_out path in
    List.iter
      (fun entry ->
        output_string oc (Json.to_string (entry_to_json entry));
        output_char oc '\n')
      entries;
    close_out oc
  with _ -> ()

(* Load + self-heal: rewrite valid retained entries, enforcing cap *)
let load_history state_dir =
  let path = history_path state_dir in
  let text =
    try
      let ic = open_in path in
      let data = really_input_string ic (in_channel_length ic) in
      close_in ic;
      data
    with _ -> ""
  in
  let entries = parse_history text in
  if entries <> [] then write_history path entries;
  entries

(* Append one entry; trimmed history rewrites the whole file *)
let append_history state_dir entries entry =
  let duplicate =
    match List.rev entries with
    | last :: _ ->
        Json.to_string (entry_to_json last)
        = Json.to_string (entry_to_json entry)
    | [] -> false
  in
  if duplicate then entries
  else
    let entries = entries @ [ entry ] in
    let excess = List.length entries - Tui_input.max_history_entries in
    if excess > 0 then begin
      let trimmed = List.filteri (fun i _ -> i >= excess) entries in
      write_history (history_path state_dir) trimmed;
      trimmed
    end
    else begin
      (try
         let oc =
           open_out_gen [ Open_append; Open_creat; Open_text ] 0o644
             (history_path state_dir)
         in
         output_string oc (Json.to_string (entry_to_json entry));
         output_char oc '\n';
         close_out oc
       with _ -> ());
      entries
    end

(* Submit files payload (PromptInput.FileAttachment shape) *)
let files_json (files : Tui_input.file_chip list) =
  match files with
  | [] -> None
  | _ ->
      Some
        (List.map
           (fun (f : Tui_input.file_chip) ->
             Message.Object
               ([
                  ("uri", Message.String f.uri);
                  ( "mention",
                    Message.Object
                      [
                        ("start", Message.Int ( f.start));
                        ("end", Message.Int ( f.stop));
                        ("text", Message.String f.label);
                      ] );
                ]
               @
               match f.name with
               | Some name -> [ ("name", Message.String name) ]
               | None -> []))
           files)
