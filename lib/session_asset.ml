(* Session asset extraction, aligned with
   packages/core/src/session/asset.ts [extract] and
   packages/util/src/media.ts (asset extensions/type, networkPath,
   fileURLPath, mentionedAssets subset). Reads nothing: drafts name
   bytes (hash) or candidate paths for later lookup. *)

type draft = {
  slot : string;
  position : int;
  source : string;
  type_ : string;
  mime : string;
  name : string option;
  call_id : string option;
  hash : string option;
  bytes : int option;
  candidates : string list option;
  text : string option;
}

let slots = 1_000_000
let ordinal part item = (part * slots) + item

let asset_extensions =
  [
    (".avif", "image/avif"); (".bmp", "image/bmp"); (".gif", "image/gif");
    (".heic", "image/heic"); (".heif", "image/heif"); (".ico", "image/x-icon");
    (".jpeg", "image/jpeg"); (".jpg", "image/jpeg"); (".png", "image/png");
    (".svg", "image/svg+xml"); (".tif", "image/tiff"); (".tiff", "image/tiff");
    (".webp", "image/webp"); (".avi", "video/x-msvideo"); (".m4v", "video/mp4");
    (".mkv", "video/x-matroska"); (".mov", "video/quicktime");
    (".mp4", "video/mp4"); (".ogv", "video/ogg"); (".webm", "video/webm");
    (".aac", "audio/aac"); (".aif", "audio/aiff"); (".aiff", "audio/aiff");
    (".caf", "audio/x-caf"); (".flac", "audio/flac"); (".m4a", "audio/mp4");
    (".mp3", "audio/mpeg"); (".oga", "audio/ogg"); (".ogg", "audio/ogg");
    (".opus", "audio/ogg"); (".wav", "audio/wav"); (".weba", "audio/webm");
    (".doc", "application/msword");
    (".docx", "application/vnd.openxmlformats-officedocument.wordprocessingml.document");
    (".epub", "application/epub+zip"); (".key", "application/vnd.apple.keynote");
    (".numbers", "application/vnd.apple.numbers");
    (".odp", "application/vnd.oasis.opendocument.presentation");
    (".ods", "application/vnd.oasis.opendocument.spreadsheet");
    (".odt", "application/vnd.oasis.opendocument.text");
    (".pages", "application/vnd.apple.pages"); (".pdf", "application/pdf");
    (".ppt", "application/vnd.ms-powerpoint");
    (".pptx", "application/vnd.openxmlformats-officedocument.presentationml.presentation");
    (".rtf", "application/rtf"); (".xls", "application/vnd.ms-excel");
    (".xlsx", "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet");
    (".zip", "application/zip");
  ]

let document_mimes =
  List.filter_map
    (fun (_, mime) ->
      if String.length mime > 12 && String.sub mime 0 12 = "application/"
      then Some mime
      else None)
    asset_extensions
  @ [
      "application/x-iwork-pages-sffpages";
      "application/x-iwork-numbers-sffnumbers";
      "application/x-iwork-keynote-sffkey";
      "application/x-iwork-keynote-sffkeynote";
      "application/x-zip-compressed"; "text/rtf";
    ]

let extname name =
  let base =
    match String.rindex_opt name '/' with
    | Some i -> String.sub name (i + 1) (String.length name - i - 1)
    | None -> (
        match String.rindex_opt name '\\' with
        | Some i -> String.sub name (i + 1) (String.length name - i - 1)
        | None -> name)
  in
  match String.rindex_opt base '.' with
  | Some 0 -> ""
  | Some i ->
      String.lowercase_ascii (String.sub base i (String.length base - i))
  | None -> ""

let asset_mime name = List.assoc_opt (extname name) asset_extensions

let rec asset_type ?name mime =
  let base =
    match String.index_opt mime ';' with
    | Some i -> String.trim (String.sub mime 0 i)
    | None -> String.trim mime
  in
  let type_ = String.lowercase_ascii base in
  let starts prefix =
    String.length type_ >= String.length prefix
    && String.sub type_ 0 (String.length prefix) = prefix
  in
  if starts "image/" then Some "image"
  else if starts "video/" then Some "video"
  else if starts "audio/" then Some "audio"
  else if List.mem type_ document_mimes then Some "document"
  else if type_ <> "" && type_ <> "application/octet-stream" then None
  else
    match name with
    | Some n -> (
        match asset_mime n with
        | Some sniffed -> asset_type sniffed
        | None -> None)
    | None -> None

let network_path file =
  String.length file >= 2
  && (file.[0] = '/' || file.[0] = '\\')
  && (file.[1] = '/' || file.[1] = '\\')

let is_windows_directory directory =
  network_path directory
  || (String.length directory >= 3
      && ((directory.[0] >= 'a' && directory.[0] <= 'z')
          || (directory.[0] >= 'A' && directory.[0] <= 'Z'))
      && directory.[1] = ':'
      && (directory.[2] = '\\' || directory.[2] = '/'))

let is_absolute ~windows path =
  if windows then
    network_path path
    || (String.length path >= 3
        && ((path.[0] >= 'a' && path.[0] <= 'z')
            || (path.[0] >= 'A' && path.[0] <= 'Z'))
        && path.[1] = ':'
        && (path.[2] = '\\' || path.[2] = '/'))
    || (String.length path >= 1 && (path.[0] = '\\' || path.[0] = '/'))
  else String.length path >= 1 && path.[0] = '/'

(* Resolve [path] against [directory] in the directory's flavor,
   normalizing . and .. segments like node path.resolve. *)
let resolve ~windows directory path =
  let sep = if windows then '\\' else '/' in
  let normalize_seps s =
    if windows then String.map (fun c -> if c = '/' then '\\' else c) s
    else s
  in
  let path = normalize_seps path in
  let directory = normalize_seps directory in
  let joined =
    if is_absolute ~windows path then path
    else if directory = "" then path
    else if directory.[String.length directory - 1] = sep then directory ^ path
    else directory ^ String.make 1 sep ^ path
  in
  (* split prefix (drive/UNC/root) from segments *)
  let prefix, rest =
    if windows && String.length joined >= 2 && joined.[1] = ':' then
      (String.sub joined 0 2 ^ "\\", String.sub joined 3 (String.length joined - 3))
    else if windows && network_path joined then
      let trimmed =
        let i = ref 0 in
        while !i < String.length joined && (joined.[!i] = '\\' || joined.[!i] = '/') do
          incr i
        done;
        String.sub joined !i (String.length joined - !i)
      in
      ("\\\\", trimmed)
    else if String.length joined >= 1 && joined.[0] = sep then
      let trimmed =
        let i = ref 0 in
        while !i < String.length joined && joined.[!i] = sep do
          incr i
        done;
        String.sub joined !i (String.length joined - !i)
      in
      (String.make 1 sep, trimmed)
    else ("", joined)
  in
  let segments = String.split_on_char sep rest in
  let stack =
    List.fold_left
      (fun acc segment ->
        match segment with
        | "" | "." -> acc
        | ".." -> (match acc with _ :: tl -> tl | [] -> acc)
        | s -> s :: acc)
      [] segments
    |> List.rev
  in
  prefix ^ String.concat (String.make 1 sep) stack

let relative ~windows from target =
  (* Only used for the network reachability check. *)
  let from = resolve ~windows from "" in
  let target = resolve ~windows from target in
  if from = target then "."
  else
    let sep = if windows then '\\' else '/' in
    let prefix = from ^ String.make 1 sep in
    if
      String.length target > String.length prefix
      && String.sub target 0 (String.length prefix) = prefix
    then String.sub target (String.length prefix) (String.length target - String.length prefix)
    else ".." ^ String.make 1 sep ^ target

let percent_decode s =
  let buf = Buffer.create (String.length s) in
  let hex c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> -1
  in
  let rec loop i =
    if i >= String.length s then Some (Buffer.contents buf)
    else if s.[i] = '%' then
      if i + 2 < String.length s && hex s.[i + 1] >= 0 && hex s.[i + 2] >= 0
      then begin
        Buffer.add_char buf (Char.chr ((hex s.[i + 1] * 16) + hex s.[i + 2]));
        loop (i + 3)
      end
      else None
    else begin
      Buffer.add_char buf s.[i];
      loop (i + 1)
    end
  in
  loop 0

(* fileURLPath: nothing for a host, a fragment or a malformed escape.
   A POSIX server reads //evil in a file: URL as the folder /evil:
   URL parsing collapses the empty host, which this mirrors by
   treating file:////x as pathname //x only when... the original
   relies on WHATWG URL: file:////evil/share parses host="" and
   pathname="//evil/share". *)
let file_url_path uri =
  let lower = String.lowercase_ascii uri in
  if String.length lower < 5 || String.sub lower 0 5 <> "file:" then None
  else if String.contains uri '#' then None
  else
    let rest = String.sub uri 5 (String.length uri - 5) in
    let pathname =
      if String.length rest >= 2 && String.sub rest 0 2 = "//" then
        let after = String.sub rest 2 (String.length rest - 2) in
        match String.index_opt after '/' with
        | Some 0 -> Some after (* empty host: //path stays *)
        | Some i ->
            let host = String.sub after 0 i in
            if host = "" || String.lowercase_ascii host = "localhost"
            then Some (String.sub after i (String.length after - i))
            else None
        | None -> None
      else Some rest
    in
    match pathname with
    | None -> None
    | Some path -> (
        match percent_decode path with
        | None -> None
        | Some decoded ->
            if
              String.length decoded >= 3
              && decoded.[0] = '/'
              && ((decoded.[1] >= 'a' && decoded.[1] <= 'z')
                  || (decoded.[1] >= 'A' && decoded.[1] <= 'Z'))
              && decoded.[2] = ':'
            then
              Some (String.sub decoded 1 (String.length decoded - 1))
            else Some decoded)

let local_file ~windows uri directory =
  match file_url_path uri with
  | None -> None
  | Some file -> Some (resolve ~windows directory file)

let base64_decode s =
  let table =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let value c =
    match String.index_opt table c with Some i -> i | None -> -1
  in
  let clean =
    String.concat ""
      (List.filter_map
         (fun c ->
           if c = '=' || c = '\n' || c = '\r' || c = ' ' then None
           else Some (String.make 1 c))
         (List.init (String.length s) (String.get s)))
  in
  let buf = Buffer.create (String.length clean * 3 / 4 + 3) in
  let rec loop i acc bits =
    if i >= String.length clean then Buffer.contents buf
    else
      let v = value clean.[i] in
      if v < 0 then loop (i + 1) acc bits
      else
        let acc = (acc lsl 6) lor v in
        let bits = bits + 6 in
        if bits >= 8 then begin
          Buffer.add_char buf (Char.chr ((acc lsr (bits - 8)) land 0xff));
          loop (i + 1) acc (bits - 8)
        end
        else loop (i + 1) acc bits
  in
  loop 0 0 0

let sha256_hex = Provider_bedrock.sha256_hex

let json_string fields key =
  match List.assoc_opt key fields with
  | Some (Message.String s) -> Some s
  | _ -> None

let generators =
  [ "generate_image"; "experimental_image_generate"; "generate_video";
    "experimental_video_generate" ]

let split_comma_space s =
  let rec loop acc start i =
    if i + 1 >= String.length s then
      List.rev (String.sub s start (String.length s - start) :: acc)
    else if s.[i] = ',' && s.[i + 1] = ' ' then
      loop (String.sub s start (i - start) :: acc) (i + 2) (i + 2)
    else loop acc start (i + 1)
  in
  loop [] 0 0

let find_substring s needle from =
  let n = String.length needle and len = String.length s in
  let rec loop i =
    if i + n > len then None
    else if String.sub s i n = needle then Some i
    else loop (i + 1)
  in
  loop from

(* generated(): saved-image/video notices *)
let generated text metadata =
  let source =
    match metadata with
    | Some fields -> json_string fields "source"
    | None -> None
  in
  let state =
    match metadata with
    | Some fields -> json_string fields "state"
    | None -> None
  in
  if
    (match source with Some s -> List.mem s generators | None -> false)
    && state = Some "completed"
  then
    let images =
      (* Saved image: X (model). / Saved N images: X, Y (model). /
         Saved N of M images: X (model); stopped at ... *)
      match find_substring text "Saved " 0 with
      | None -> None
      | Some start -> (
          match find_substring text ": " start with
          | None -> None
          | Some colon ->
              let header = String.sub text start (colon - start) in
              let is_image =
                find_substring header "image" 0 <> None
              in
              if not is_image then None
              else
                let rest_start = colon + 2 in
                (* up to " (model)" *)
                let rec find_paren i =
                  if i + 1 >= String.length text then None
                  else if text.[i] = ' ' && text.[i + 1] = '(' then
                    match String.index_from_opt text i ')' with
                    | Some close ->
                        let after =
                          if close + 1 < String.length text
                          then String.sub text (close + 1)
                                 (min 12 (String.length text - close - 1))
                          else ""
                        in
                        if after = "."
                           || (String.length after >= 2
                               && String.sub after 0 2 = ".\n")
                           || (String.length after >= 12
                               && String.sub after 0 12 = "; stopped at")
                        then Some i
                        else find_paren (i + 1)
                    | None -> None
                  else find_paren (i + 1)
                in
                match find_paren rest_start with
                | None -> None
                | Some stop ->
                    Some
                      (split_comma_space
                         (String.sub text rest_start (stop - rest_start))))
    in
    let videos =
      match images with
      | Some _ -> None
      | None -> (
          match find_substring text "Saved " 0 with
          | None -> None
          | Some start -> (
              match find_substring text ": " start with
              | None -> None
              | Some colon ->
                  let header = String.sub text start (colon - start) in
                  if find_substring header "video" 0 = None then None
                  else
                    let rest_start = colon + 2 in
                    let line_end =
                      match String.index_from_opt text rest_start '\n' with
                      | Some i -> i
                      | None -> String.length text
                    in
                    let line =
                      String.sub text rest_start (line_end - rest_start)
                    in
                    if
                      String.length line > 0
                      && line.[String.length line - 1] = '.'
                    then
                      Some
                        (split_comma_space
                           (String.sub line 0 (String.length line - 1)))
                    else None))
    in
    let files = match images with Some f -> Some (f, true) | None -> (
      match videos with Some f -> Some (f, false) | None -> None) in
    match files with
    | None -> []
    | Some (files, is_image) ->
        files
        |> List.filter (fun file ->
               (String.length file >= 1 && file.[0] = '/')
               || (String.length file >= 3
                   && ((file.[0] >= 'a' && file.[0] <= 'z')
                       || (file.[0] >= 'A' && file.[0] <= 'Z'))
                   && file.[1] = ':'
                   && (file.[2] = '\\' || file.[2] = '/')))
        |> List.mapi (fun index file ->
               let named = asset_mime file in
               let mime =
                 match named with
                 | Some m when asset_type m <> Some "document" -> m
                 | _ -> if is_image then "image/png" else "video/mp4"
               in
               {
                 slot = Printf.sprintf "generated:%d" index;
                 position = ordinal 0 index;
                 source = "generated";
                 type_ = Option.get (asset_type mime);
                 mime;
                 name = None;
                 call_id = None;
                 hash = None;
                 bytes = None;
                 candidates = Some [ file ];
                 text = None;
               })
  else []

let attachments ~windows metadata directory =
  let listed =
    match metadata with
    | Some fields -> (
        match List.assoc_opt "attachments" fields with
        | Some (Message.Array items) -> items
        | _ -> [])
    | None -> []
  in
  List.concat
    (List.mapi
       (fun index entry ->
         match entry with
         | Message.Object fields -> (
             match
               ( json_string fields "name", json_string fields "mime",
                 json_string fields "path" )
             with
             | Some name, Some mime0, Some path ->
                 let named =
                   if mime0 = "text/plain" then asset_mime name else None
                 in
                 let mime =
                   match named with
                   | Some ("application/rtf" | "image/svg+xml") as m ->
                       Option.get m
                   | _ -> mime0
                 in
                 (match asset_type ~name mime with
                  | None -> []
                  | Some type_ ->
                      [
                        {
                          slot = Printf.sprintf "attachment:%d" index;
                          position = ordinal 1 index;
                          source = "user";
                          type_;
                          mime;
                          name = Some name;
                          call_id = None;
                          hash = None;
                          bytes = None;
                          candidates =
                            Some [ resolve ~windows directory path ];
                          text = None;
                        };
                      ])
             | _ -> [])
         | _ -> [])
       listed)

(* mentionedAssets subset: backtick/quoted/word mentions of media
   files in reply text, candidates resolved against directory. *)
let mentioned_assets ~windows texts directory home =
  let has_asset_extension line =
    List.exists
      (fun (ext, _) ->
        find_substring (String.lowercase_ascii line) ext 0 <> None)
      asset_extensions
  in
  let mention_path mention =
    if String.contains mention '*' || String.contains mention '?' then None
    else if String.length mention > 0 && (mention.[0] = '@' || mention.[0] = '-')
    then None
    else
      let file =
        if
          String.length mention >= 5
          && String.lowercase_ascii (String.sub mention 0 5) = "file:"
        then file_url_path mention
        else Some mention
      in
      match file with
      | None -> None
      | Some file ->
          if network_path file then None
          else if
            String.length file >= 3
            && ((file.[0] >= 'a' && file.[0] <= 'z')
                || (file.[0] >= 'A' && file.[0] <= 'Z'))
            && file.[1] = ':'
            && (file.[2] = '\\' || file.[2] = '/')
          then if windows then Some file else None
          else if
            (* other schemes name no server file *)
            match String.index_opt file ':' with
            | Some i ->
                i > 0
                && (let scheme = String.sub file 0 i in
                    String.for_all
                      (fun c ->
                        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
                        || (c >= '0' && c <= '9') || c = '+' || c = '-'
                        || c = '.')
                      scheme)
            | None -> false
          then None
          else if
            String.length file >= 2 && file.[0] = '~'
            && (file.[1] = '/' || file.[1] = '\\')
          then
            match home with
            | Some h ->
                Some
                  (resolve ~windows h
                     (String.sub file 2 (String.length file - 2)))
            | None -> None
          else Some file
  in
  List.map
    (fun text ->
      let found = ref [] in
      let seen = ref [] in
      List.iter
        (fun line ->
          if has_asset_extension line then
            (* tokenize on whitespace and delimiters, keeping
               backtick spans whole *)
            let tokens =
              let buf = Buffer.create 64 in
              let acc = ref [] in
              let in_tick = ref false in
              String.iter
                (fun c ->
                  if c = '`' then begin
                    if Buffer.length buf > 0 then begin
                      acc := Buffer.contents buf :: !acc;
                      Buffer.clear buf
                    end;
                    in_tick := not !in_tick
                  end
                  else if
                    (not !in_tick)
                    && (c = ' ' || c = '\t' || c = '"' || c = '\''
                        || c = '(' || c = ')' || c = '[' || c = ']'
                        || c = '<' || c = '>')
                  then begin
                    if Buffer.length buf > 0 then begin
                      acc := Buffer.contents buf :: !acc;
                      Buffer.clear buf
                    end
                  end
                  else Buffer.add_char buf c)
                line;
              if Buffer.length buf > 0 then acc := Buffer.contents buf :: !acc;
              List.rev !acc
            in
            List.iter
              (fun token ->
                let token =
                  (* trailing sentence punctuation *)
                  let rec trim s =
                    if s = "" then s
                    else
                      let last = s.[String.length s - 1] in
                      if List.mem last [ '.'; ','; ';'; ':'; '!'; '?' ]
                         && asset_mime s = None
                      then trim (String.sub s 0 (String.length s - 1))
                      else s
                  in
                  trim token
                in
                match mention_path token with
                | None -> ()
                | Some file -> (
                    match asset_mime file with
                    | None -> ()
                    | Some mime ->
                        if not (List.mem file !seen) then begin
                          seen := file :: !seen;
                          found :=
                            (token, mime, [ resolve ~windows directory file ])
                            :: !found
                        end))
              tokens)
        (String.split_on_char '\n' text);
      List.rev !found)
    texts

let drafts_of (message : Message.t) directory home =
  let windows = is_windows_directory directory in
  match message with
  | Message.User { base; files; _ } ->
      let file_drafts =
        match files with
        | None -> []
        | Some files ->
            List.concat
              (List.mapi
                 (fun index file ->
                   match file with
                   | Message.Object fields -> (
                       let mime = json_string fields "mime" in
                       let name = json_string fields "name" in
                       match mime with
                       | None -> []
                       | Some mime -> (
                           match asset_type ?name mime with
                           | None -> []
                           | Some type_ ->
                               let data = json_string fields "data" in
                               let uri = json_string fields "uri" in
                               let bytes =
                                 Option.map base64_decode data
                               in
                               let from =
                                 match List.assoc_opt "source" fields with
                                 | Some (Message.Object source)
                                   when json_string source "type" = Some "uri" ->
                                     (match json_string source "uri" with
                                      | Some u ->
                                          local_file ~windows u directory
                                      | None -> None)
                                 | _ -> None
                               in
                               let hash =
                                 match uri with
                                 | Some u ->
                                     (* SessionStored.refHash: media:<hash> *)
                                     if
                                       String.length u > 6
                                       && String.sub u 0 6 = "media:"
                                     then
                                       Some
                                         (String.sub u 6
                                            (String.length u - 6))
                                     else None
                                 | None ->
                                     Option.map sha256_hex bytes
                               in
                               [
                                 {
                                   slot = Printf.sprintf "file:%d" index;
                                   position = ordinal 0 index;
                                   source = "user";
                                   type_;
                                   mime;
                                   name;
                                   call_id = None;
                                   hash;
                                   bytes = Option.map String.length bytes;
                                   candidates =
                                     Option.map (fun f -> [ f ]) from;
                                   text = None;
                                 };
                               ]))
                   | _ -> [])
                 files)
      in
      file_drafts @ attachments ~windows base.metadata directory
  | Message.Synthetic { base; text; _ } -> generated text base.metadata
  | Message.Assistant { base = _; content; time_completed; _ } ->
      let resolve_name name =
        if
          String.length name >= 1 && name.[0] = '~'
          && (String.length name = 1 || name.[1] = '/' || name.[1] = '\\')
        then
          match home with
          | Some h ->
              Some
                (resolve ~windows h
                   (if String.length name > 1
                    then String.sub name 2 (String.length name - 2)
                    else ""))
          | None -> None
        else if
          (* machine-qualified path or URL *)
          (match String.index_opt name ':' with
           | Some i ->
               i > 0
               && not
                    (windows && i = 1
                     && String.length name > 2
                     && (name.[2] = '\\' || name.[2] = '/'))
           | None -> false)
          || find_substring name "://" 0 <> None
        then None
        else Some (resolve ~windows directory name)
      in
      let tools =
        List.concat
          (List.mapi
             (fun at part ->
               match part with
               | Message.Tool { id; name; state; _ } -> (
                   match state with
                   | Message.Completed { input; content; _ } ->
                       let named =
                         List.find_map
                           (fun key -> json_string input key)
                           [ "path"; "filePath"; "file_path" ]
                       in
                       let source =
                         if List.mem name generators then "generated"
                         else "tool"
                       in
                       let direct =
                         if name = "read" then
                           Option.bind named resolve_name
                         else None
                       in
                       let files =
                         List.concat
                           (List.mapi
                              (fun index item ->
                                match item with
                                | Message.ToolFile { uri; mime; name = fname } ->
                                    (match asset_type ?name:fname mime with
                                     | None -> []
                                     | Some type_ ->
                                         let common hash bytes candidates =
                                           {
                                             slot =
                                               Printf.sprintf "tool:%s:%d" id
                                                 index;
                                             position = ordinal at index;
                                             source;
                                             type_;
                                             mime;
                                             name = fname;
                                             call_id = Some id;
                                             hash;
                                             bytes;
                                             candidates;
                                             text = None;
                                           }
                                         in
                                         let read_candidates =
                                           Option.map (fun t -> [ t ]) direct
                                         in
                                         if
                                           String.length uri = 70
                                           && String.sub uri 0 6 = "media:"
                                           && String.for_all
                                                (fun c ->
                                                  (c >= '0' && c <= '9')
                                                  || (c >= 'a' && c <= 'f'))
                                                (String.sub uri 6 64)
                                         then
                                           [
                                             common
                                               (Some
                                                  (String.sub uri 6 64))
                                               None read_candidates;
                                           ]
                                         else
                                           let data_prefix =
                                             find_substring uri ";base64," 0
                                           in
                                           match data_prefix with
                                           | Some i
                                             when String.length uri >= 5
                                                  && String.sub uri 0 5
                                                     = "data:" ->
                                               let data =
                                                 String.sub uri (i + 8)
                                                   (String.length uri - i - 8)
                                               in
                                               let bytes =
                                                 base64_decode data
                                               in
                                               [
                                                 common
                                                   (Some (sha256_hex bytes))
                                                   (Some (String.length bytes))
                                                   read_candidates;
                                               ]
                                           | _ -> (
                                               match
                                                 local_file ~windows uri
                                                   directory
                                               with
                                               | Some file ->
                                                   [
                                                     common None None
                                                       (Some [ file ]);
                                                   ]
                                               | None -> []))
                                | Message.ToolText _ -> [])
                              content)
                       in
                       let path_draft tool path =
                         match asset_mime path with
                         | None -> []
                         | Some mime -> (
                             match asset_type mime with
                             | None -> []
                             | Some type_ ->
                                 if tool = "read" && type_ <> "document"
                                 then []
                                 else
                                   match resolve_name path with
                                   | None -> []
                                   | Some target ->
                                       [
                                         {
                                           slot =
                                             Printf.sprintf "%s:%s"
                                               (if tool = "read" then "read"
                                                else "written")
                                               id;
                                           position =
                                             ordinal at (List.length content);
                                           source =
                                             (if tool = "read" then "tool"
                                              else "written");
                                           type_;
                                           mime;
                                           name = None;
                                           call_id = Some id;
                                           hash = None;
                                           bytes = None;
                                           candidates = Some [ target ];
                                           text = None;
                                         };
                                       ])
                       in
                       if name = "write" then
                         files
                         @ (match named with
                            | Some path -> path_draft "write" path
                            | None -> [])
                       else if name = "read" && files = [] then
                         match named with
                         | Some path -> path_draft "read" path
                         | None -> []
                       else files
                   | _ -> [])
               | _ -> [])
             content)
      in
      if time_completed = None then tools
      else
        let texts =
          List.concat
            (List.mapi
               (fun at part ->
                 match part with
                 | Message.Text { text; _ } -> [ (text, at) ]
                 | _ -> [])
               content)
        in
        let mentions =
          mentioned_assets ~windows (List.map fst texts) directory home
        in
        let replies =
          List.concat
            (List.mapi
               (fun part_index part_mentions ->
                 let at = snd (List.nth texts part_index) in
                 List.mapi
                   (fun index (text, mime, candidates) ->
                     {
                       slot = Printf.sprintf "text:%d:%d" part_index index;
                       position = ordinal at index;
                       source = "reply";
                       type_ = Option.get (asset_type mime);
                       mime;
                       name = None;
                       call_id = None;
                       hash = None;
                       bytes = None;
                       candidates = Some candidates;
                       text = Some text;
                     })
                   part_mentions)
               mentions)
        in
        tools @ replies
  | _ -> []

let extract ?home message directory =
  let windows = is_windows_directory directory in
  let reachable file =
    if not (network_path file) then true
    else
      let rel = relative ~windows directory file in
      network_path directory
      && not (String.length rel >= 2 && String.sub rel 0 2 = "..")
      && not (is_absolute ~windows rel)
  in
  List.concat_map
    (fun draft ->
      match draft.candidates with
      | None -> [ draft ]
      | Some candidates ->
          let kept = List.filter reachable candidates in
          if kept <> [] then [ { draft with candidates = Some kept } ]
          else if draft.hash <> None then
            [ { draft with candidates = None } ]
          else [])
    (drafts_of message directory home)
