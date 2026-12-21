(* Prompt_attach face for the mini oracle. Types, mime_of_path,
   read_bounded, label_for, kept_uri and files_json are verbatim
   from lib/prompt_attach.ml (base64 is the standard algorithm
   Tui_effects.base64 implements). resolve_pasted / read_clipboard
   are host computations (filesystem + clipboard helpers) scripted
   by the oracle; the SLA port delegates to the prompt_attach
   crate over its PaHost mirror of the same fixture. *)
let max_local_attachment_bytes = 20 * 1024 * 1024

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

let base64 data =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let n = String.length data in
  let buf = Buffer.create ((n + 2) / 3 * 4) in
  let rec go i =
    if i < n then begin
      let b0 = Char.code data.[i] in
      let b1 = if i + 1 < n then Char.code data.[i + 1] else 0 in
      let b2 = if i + 2 < n then Char.code data.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[b0 lsr 2];
      Buffer.add_char buf alphabet.[((b0 land 3) lsl 4) lor (b1 lsr 4)];
      Buffer.add_char buf
        (if i + 1 < n then alphabet.[((b1 land 15) lsl 2) lor (b2 lsr 6)]
         else '=');
      Buffer.add_char buf (if i + 2 < n then alphabet.[b2 land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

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

type clipboard_content = Image of string * string | Text of string

let scripted_resolve : (string * attachment list option) list ref = ref []
let scripted_clipboard : clipboard_content option ref = ref None

let resolve_pasted ?(video = false) text =
  ignore video;
  match List.assoc_opt text !scripted_resolve with
  | Some result -> result
  | None -> None

let read_clipboard () = !scripted_clipboard

let label_for files uri =
  let kind =
    if String.length uri >= 11 && String.sub uri 0 11 = "data:image/" then
      Some "Image"
    else if
      String.length uri >= 21 && String.sub uri 0 21 = "data:application/pdf;"
    then Some "PDF"
    else if
      (String.length uri >= 11 && String.sub uri 0 11 = "data:video/")
      ||
      let lower = String.lowercase_ascii uri in
      String.length lower >= 5
      && String.sub lower 0 5 = "file:"
      && List.exists
           (fun ext ->
             let n = String.length lower and m = String.length ext in
             n >= m && String.sub lower (n - m) m = ext)
           [ ".mp4"; ".mov"; ".m4v" ]
    then Some "Video"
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


let kept_uri (f : Tui_input.file_chip) =
  if String.length f.uri < 5 || String.sub f.uri 0 5 <> "file:" then
    Some f.uri
  else
    match f.path with
    | None -> Some f.uri
    | Some path -> (
        match read_bounded path max_local_attachment_bytes with
        | None -> None
        | Some content ->
            let mime =
              match mime_of_path path with
              | Some mime
                when String.length mime >= 6
                     && (String.sub mime 0 6 = "video/"
                        || String.sub mime 0 6 = "image/") ->
                  mime
              | _ ->
                  let ext =
                    match String.rindex_opt path '.' with
                    | Some i ->
                        String.lowercase_ascii
                          (String.sub path (i + 1)
                             (String.length path - i - 1))
                    | None -> ""
                  in
                  "video/" ^ ext
            in
            Some ("data:" ^ mime ^ ";base64," ^ base64 content))

(* Submit files payload (PromptInput.FileAttachment shape) *)
let files_json (files : Tui_input.file_chip list) =
  let files =
    List.filter_map
      (fun (f : Tui_input.file_chip) ->
        Option.map (fun uri -> { f with uri }) (kept_uri f))
      files
  in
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
(* Composer mention payloads (prompt/index.tsx entry.agents /
   entry.skills, and file/reference mentions as file parts):
   same shapes entry_to_json persists, as Message.json for
   prompt admission. A /goal command carries all three into
   session.command, and the goal kickoff prompt keeps them
   (goal.ts attached branch). *)
