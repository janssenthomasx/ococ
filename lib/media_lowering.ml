(* Media part lowering into provider requests, aligned with
   opencode packages/core/src/session/runner/to-llm-message.ts
   (userContent / attachmentContent), session/model-request.ts
   (unsupportedParts / unsupportedMedia, applied before boundMedia
   in prepare) and core/src/pdf.ts (needsPassword).

   The canonical part here is the @opencode/ai Message content
   subset this replica routes: text and media (MediaPart). User
   attachments arrive as Prompt.FileAttachment JSON in
   Message.User.files; tool media as Message.ToolFile content.
   Adapters lower [part] into their wire shapes. *)

type part = Ai_core.Content_part.t

open Ai_core.Content_part

let text_part text = Text text

let media_part ?filename asset = Media { asset; filename }

(* ---------- FileAttachment decoding ---------- *)

type attachment = {
  data : string;
  mime : string;
  source_uri : string option; (* None = inline *)
  name : string option;
  description : string option;
  mention_text : string option;
}

let string_field name fields =
  match List.assoc_opt name fields with
  | Some (Message.String value) -> Some value
  | _ -> None

let attachment_of_json = function
  | Message.Object fields -> (
      match (string_field "data" fields, string_field "mime" fields) with
      | Some data, Some mime ->
          let source_uri =
            match List.assoc_opt "source" fields with
            | Some (Message.Object source) -> string_field "uri" source
            | _ -> None
          in
          let mention_text =
            match List.assoc_opt "mention" fields with
            | Some (Message.Object mention) -> string_field "text" mention
            | _ -> None
          in
          Some
            {
              data;
              mime;
              source_uri;
              name = string_field "name" fields;
              description = string_field "description" fields;
              mention_text;
            }
      | _ -> None)
  | _ -> None

let attachments_of_files files =
  Option.value files ~default:[] |> List.filter_map attachment_of_json

(* ---------- to-llm-message attachment content ---------- *)

let image_mimes =
  [ "image/png"; "image/jpeg"; "image/gif"; "image/webp" ]

let is_media_attachment file =
  List.mem file.mime image_mimes
  || file.mime = "application/pdf"
  || List.mem file.mime Mime.audio_video

let can_inline file =
  file.mime = "text/plain"
  || file.mime = "application/x-directory"
  || is_media_attachment file

(* Buffer.from(data, "base64").toString("utf8") *)
let decode_text data = Mime.base64_decode data

let attachment_location file =
  match file.source_uri with
  | None -> None
  | Some uri ->
      let prefix = "file://" in
      let n = String.length prefix in
      if
        String.length uri < n
        || String.lowercase_ascii (String.sub uri 0 n) <> prefix
      then None
      else
        let rest = String.sub uri n (String.length uri - n) in
        (* fileURLToPath: host must be empty or localhost *)
        let path =
          if String.length rest > 0 && rest.[0] = '/' then Some rest
          else
            match String.index_opt rest '/' with
            | Some i
              when String.lowercase_ascii (String.sub rest 0 i)
                   = "localhost" ->
                Some (String.sub rest i (String.length rest - i))
            | _ -> None
        in
        Option.map
          (fun path ->
            (* percent-decode *)
            let buf = Buffer.create (String.length path) in
            let hex c =
              if c >= '0' && c <= '9' then Char.code c - Char.code '0'
              else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
              else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
              else -1
            in
            let rec go i =
              if i < String.length path then begin
                if
                  path.[i] = '%'
                  && i + 2 < String.length path
                  && hex path.[i + 1] >= 0
                  && hex path.[i + 2] >= 0
                then begin
                  Buffer.add_char buf
                    (Char.chr ((hex path.[i + 1] lsl 4) lor hex path.[i + 2]));
                  go (i + 3)
                end
                else begin
                  Buffer.add_char buf path.[i];
                  go (i + 1)
                end
              end
            in
            go 0;
            Buffer.contents buf)
          path

let text_attachment file =
  let label =
    match file.name with
    | Some name -> name
    | None -> (
        match file.source_uri with
        | Some uri -> uri
        | None -> "inline attachment")
  in
  let lines =
    [ "Attached file: " ^ label ]
    @ (match file.description with
       | Some description -> [ "Description: " ^ description ]
       | None -> [])
    @ [ ""; decode_text file.data ]
  in
  Text ("\n\n" ^ String.concat "\n" lines)

let directory_attachment file =
  let label =
    match attachment_location file with
    | Some location -> location
    | None -> (
        match file.name with
        | Some name -> name
        | None -> (
            match file.source_uri with
            | Some uri -> uri
            | None -> "directory"))
  in
  let lines =
    [ "Attached directory: " ^ label ]
    @ (match file.description with
       | Some description -> [ "Description: " ^ description ]
       | None -> [])
    @ (if file.data = "" then [] else [ ""; decode_text file.data ])
  in
  Text ("\n\n" ^ String.concat "\n" lines)

let media_of_attachment file =
  Media
    {
      asset = Ai_core.Media.base64 file.data file.mime;
      filename = file.name;
    }

let get_filename path =
  match String.rindex_opt path '/' with
  | Some i -> String.sub path (i + 1) (String.length path - i - 1)
  | None -> path

let media_label file label_all_inline =
  if file.source_uri <> None then None
  else
    let mention_name =
      match file.mention_text with
      | Some mention
        when String.length mention > 0 && mention.[0] = '@' ->
          Some (String.sub mention 1 (String.length mention - 1))
      | _ -> None
    in
    match mention_name with
    | Some mention_name -> (
        let mention = Option.get file.mention_text in
        match file.name with
        | Some name
          when name <> mention_name && get_filename name <> mention_name ->
            Some (Printf.sprintf "Attached file (%s): %s" mention name)
        | _ ->
            Some
              ("Attached file: "
              ^ Option.value file.name ~default:mention_name))
    | None ->
        if not label_all_inline then None
        else
          match file.mention_text with
          | Some mention -> (
              match file.name with
              | Some name ->
                  Some (Printf.sprintf "Attached file (%s): %s" mention name)
              | None -> Some ("Attached file: " ^ mention))
          | None -> (
              match file.name with
              | Some name -> Some ("Attached file: " ^ name)
              | None -> None)

(* AttachmentPaths (stored blob paths) are not fed by the current
   runner, so the storedFile branch is not reachable here; a type
   the model cannot take as media contributes nothing, exactly as
   attachmentContent without a saved path. *)
let attachment_content ?(label_all_inline = false) file =
  if file.mime = "text/plain" then [ text_attachment file ]
  else if file.mime = "application/x-directory" then
    [ directory_attachment file ]
  else if is_media_attachment file then
    match attachment_location file with
    | Some location ->
        [ Text ("Attached file: " ^ location); media_of_attachment file ]
    | None ->
        (match media_label file label_all_inline with
         | Some label -> [ Text label ]
         | None -> [])
        @ [ media_of_attachment file ]
  else []

let user_attachment_content files =
  let label_all_inline =
    List.exists
      (fun file ->
        is_media_attachment file
        && file.source_uri = None
        &&
        match file.mention_text with
        | Some mention -> String.length mention > 0 && mention.[0] = '@'
        | None -> false)
      files
  in
  let eligible =
    List.filter
      (fun file ->
        is_media_attachment file
        && file.source_uri = None
        && file.mention_text <> None)
      files
  in
  if List.length eligible < 2 then
    List.concat_map (attachment_content ~label_all_inline) files
  else
    let seen = Hashtbl.create 16 in
    List.concat_map
      (fun file ->
        if
          (not (is_media_attachment file))
          || file.source_uri <> None
          || file.mention_text = None
        then attachment_content ~label_all_inline file
        else
          let metadata =
            String.concat "\000"
              [
                file.mime;
                Option.value file.name ~default:"";
                Option.value file.description ~default:"";
                Option.get file.mention_text;
              ]
          in
          let payloads =
            match Hashtbl.find_opt seen metadata with
            | Some payloads -> payloads
            | None ->
                let payloads = Hashtbl.create 4 in
                Hashtbl.replace seen metadata payloads;
                payloads
          in
          if Hashtbl.mem payloads file.data then []
          else begin
            Hashtbl.replace payloads file.data ();
            attachment_content ~label_all_inline file
          end)
      files

(** userContent: skill texts, then the prompt text, then
    attachments. *)
let user_content (message : Message.t) =
  match message with
  | Message.User { text; files; skills; _ } ->
      let skill_parts =
        Option.value skills ~default:[]
        |> List.filter_map (function
             | Message.Object fields -> (
                 match List.assoc_opt "text" fields with
                 | Some (Message.String text) -> Some (Text text)
                 | _ -> None)
             | _ -> None)
      in
      skill_parts
      @ (if text = "" then [] else [ Text text ])
      @ user_attachment_content (attachments_of_files files)
  | _ -> []

let has_media parts =
  List.exists (function Media _ -> true | Text _ -> false) parts

(** Tool result content as canonical parts: text stays text, files
    become media via Media.fromToolFile (toolFileMedia). *)
let tool_content_parts content =
  List.map
    (function
      | Message.ToolText { text } -> Text text
      | Message.ToolFile { uri; mime; name } ->
          Media
            {
              asset = Ai_core.Media.from_tool_file ~uri ~mime;
              filename = name;
            })
    content

(* ---------- pdf.ts needsPassword ---------- *)

module Pdf = struct
  type value =
    | VString of string (* name, slash kept *)
    | VNumber of float
    | VBool of bool
    | VBytes of string
    | VDict of (string * value) list
    | VArray of value list
    | VRef of int * int
    | VUndefined

  let is_ws c =
    c = '\000' || c = '\t' || c = '\n' || c = '\x0c' || c = '\r' || c = ' '

  let is_delimiter c =
    is_ws c || c = '(' || c = ')' || c = '<' || c = '>' || c = '['
    || c = ']' || c = '{' || c = '}' || c = '/' || c = '%'

  let rec skip text at =
    if at >= String.length text then at
    else if is_ws text.[at] then skip text (at + 1)
    else if text.[at] = '%' then
      let rec eol i =
        if i >= String.length text || text.[i] = '\n' || text.[i] = '\r'
        then i
        else eol (i + 1)
      in
      skip text (eol at)
    else at

  let hex_decode hex =
    let hex =
      let buf = Buffer.create (String.length hex) in
      String.iter
        (fun c ->
          if
            (c >= '0' && c <= '9')
            || (c >= 'a' && c <= 'f')
            || (c >= 'A' && c <= 'F')
          then Buffer.add_char buf c)
        hex;
      Buffer.contents buf
    in
    let hex = if String.length hex mod 2 = 1 then hex ^ "0" else hex in
    let value c =
      if c >= '0' && c <= '9' then Char.code c - Char.code '0'
      else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
      else Char.code c - Char.code 'A' + 10
    in
    String.init (String.length hex / 2) (fun i ->
        Char.chr ((value hex.[2 * i] lsl 4) lor value hex.[2 * i + 1]))

  let literal text start =
    let buf = Buffer.create 32 in
    let depth = ref 1 in
    let at = ref (start + 1) in
    let result = ref None in
    while !result = None && !at < String.length text do
      let c = text.[!at] in
      if c = ')' then begin
        decr depth;
        if !depth = 0 then result := Some (Buffer.contents buf, !at + 1)
        else begin
          Buffer.add_char buf c;
          incr at
        end
      end
      else if c = '(' then begin
        incr depth;
        Buffer.add_char buf c;
        incr at
      end
      else if c <> '\\' then begin
        Buffer.add_char buf c;
        incr at
      end
      else begin
        incr at;
        if !at >= String.length text then result := Some ("", -1)
        else
          let next = text.[!at] in
          if next >= '0' && next <= '7' then begin
            let octal = ref 0 in
            let count = ref 0 in
            while
              !count < 3
              && !at < String.length text
              && text.[!at] >= '0'
              && text.[!at] <= '7'
            do
              octal := (!octal * 8) + (Char.code text.[!at] - Char.code '0');
              incr at;
              incr count
            done;
            Buffer.add_char buf (Char.chr (!octal land 255));
            decr at
          end
          else if next = '\r' || next = '\n' then begin
            if next = '\r' && !at + 1 < String.length text && text.[!at + 1] = '\n'
            then incr at
          end
          else
            Buffer.add_char buf
              (match next with
               | 'n' -> '\n'
               | 'r' -> '\r'
               | 't' -> '\t'
               | 'b' -> '\b'
               | 'f' -> '\x0c'
               | other -> other);
        incr at
      end
    done;
    match !result with
    | Some (_, -1) | None -> None
    | Some (bytes, end_) -> Some (VBytes bytes, end_)

  let rec parse text start =
    let index = skip text start in
    if index >= String.length text then None
    else if
      index + 1 < String.length text
      && text.[index] = '<'
      && text.[index + 1] = '<'
    then
      let rec entries at acc =
        let at = skip text at in
        if at + 1 < String.length text && text.[at] = '>' && text.[at + 1] = '>'
        then Some (VDict (List.rev acc), at + 2)
        else if at >= String.length text then None
        else
          match parse text at with
          | Some (VString key, key_end)
            when String.length key > 0 && key.[0] = '/' -> (
              match parse text key_end with
              | Some (value, value_end) ->
                  entries value_end
                    ((String.sub key 1 (String.length key - 1), value) :: acc)
              | None -> None)
          | _ -> None
      in
      entries (index + 2) []
    else if text.[index] = '<' then
      match String.index_from_opt text index '>' with
      | None -> None
      | Some end_ ->
          Some
            ( VBytes
                (hex_decode (String.sub text (index + 1) (end_ - index - 1))),
              end_ + 1 )
    else if text.[index] = '(' then literal text index
    else if text.[index] = '[' then
      let rec items at acc =
        let at = skip text at in
        if at < String.length text && text.[at] = ']' then
          Some (VArray (List.rev acc), at + 1)
        else if at >= String.length text then None
        else
          match parse text at with
          | Some (value, value_end) -> items value_end (value :: acc)
          | None -> None
      in
      items (index + 1) []
    else
      let stop = ref index in
      while
        !stop < String.length text
        && !stop - index < 256
        && not (is_delimiter text.[!stop])
        || (!stop = index && text.[index] = '/')
      do
        incr stop
      done;
      let token = String.sub text index (!stop - index) in
      if token <> "" && token.[0] = '/' then Some (VString token, !stop)
      else if token = "true" then Some (VBool true, !stop)
      else if token = "false" then Some (VBool false, !stop)
      else
        match float_of_string_opt token with
        | None -> if token = "" then None else Some (VUndefined, !stop)
        | Some number ->
            (* indirect reference: <int> <int> R *)
            let reference =
              if String.contains token '.' then None
              else
                let at = skip text !stop in
                let gen_stop = ref at in
                while
                  !gen_stop < String.length text
                  && text.[!gen_stop] >= '0'
                  && text.[!gen_stop] <= '9'
                do
                  incr gen_stop
                done;
                if !gen_stop = at then None
                else
                  let after = skip text !gen_stop in
                  if
                    after < String.length text
                    && text.[after] = 'R'
                    && (after + 1 >= String.length text
                        || is_delimiter text.[after + 1])
                  then
                    Some
                      ( int_of_string token,
                        int_of_string
                          (String.sub text at (!gen_stop - at)),
                        after + 1 )
                  else None
            in
            (match reference with
             | Some (ref_, generation, end_) ->
                 Some (VRef (ref_, generation), end_)
             | None -> Some (VNumber number, !stop))

  let find_all text needle =
    let rec go from acc =
      let rec search i =
        if i + String.length needle > String.length text then None
        else if String.sub text i (String.length needle) = needle then
          Some i
        else search (i + 1)
      in
      match search from with
      | None -> List.rev acc
      | Some i -> go (i + 1) (i :: acc)
    in
    go 0 []

  let last_value ?accept text key =
    let needle = "/" ^ key in
    find_all text needle
    |> List.rev
    |> List.find_map (fun index ->
           let after = index + String.length needle in
           if
             after < String.length text
             && ((text.[after] >= 'A' && text.[after] <= 'Z')
                 || (text.[after] >= 'a' && text.[after] <= 'z')
                 || (text.[after] >= '0' && text.[after] <= '9')
                 || text.[after] = '#')
           then None
           else
             match parse text after with
             | Some (value, _) -> (
                 match accept with
                 | None -> Some value
                 | Some accept -> if accept value then Some value else None)
             | None -> None)

  let encrypt_dictionary text =
    match last_value text "Encrypt" with
    | Some (VDict _ as dict) -> Some dict
    | Some (VRef (ref_, generation)) ->
        let marker = Printf.sprintf "%d %d obj" ref_ generation in
        find_all text marker
        |> List.rev
        |> List.find_map (fun index ->
               let before_ok =
                 index = 0
                 || not (text.[index - 1] >= '0' && text.[index - 1] <= '9')
               in
               let after = index + String.length marker in
               let after_ok =
                 after >= String.length text
                 || not
                      ((text.[after] >= 'A' && text.[after] <= 'Z')
                       || (text.[after] >= 'a' && text.[after] <= 'z')
                       || (text.[after] >= '0' && text.[after] <= '9'))
               in
               if not (before_ok && after_ok) then None
               else
                 match parse text after with
                 | Some (VDict _ as dict, _) -> Some dict
                 | _ -> None)
    | _ -> None

  let padding =
    hex_decode "28bf4e5e4e758a4164004e56fffa01082e2e00b6d0683e802f0ca9fe6453697a"

  let rc4 key data =
    let state = Array.init 256 (fun i -> i) in
    let j = ref 0 in
    for i = 0 to 255 do
      j := (!j + state.(i) + Char.code key.[i mod String.length key]) land 255;
      let tmp = state.(i) in
      state.(i) <- state.(!j);
      state.(!j) <- tmp
    done;
    let i = ref 0 and j = ref 0 in
    String.init (String.length data) (fun n ->
        i := (!i + 1) land 255;
        j := (!j + state.(!i)) land 255;
        let tmp = state.(!i) in
        state.(!i) <- state.(!j);
        state.(!j) <- tmp;
        Char.chr
          (Char.code data.[n]
           lxor state.((state.(!i) + state.(!j)) land 255)))

  let sub bytes start len =
    let len = min len (String.length bytes - start) in
    if len <= 0 then "" else String.sub bytes start len

  let file_key ~owner ~permissions ~id ~revision ~length ~metadata =
    let permissions =
      let value =
        match permissions with Some (VNumber n) -> int_of_float n | _ -> 0
      in
      String.init 4 (fun i -> Char.chr ((value lsr (8 * i)) land 255))
    in
    let hash =
      Digest.string
        (padding ^ sub owner 0 32 ^ permissions ^ id
        ^ if revision >= 4 && not metadata then "\xff\xff\xff\xff" else "")
    in
    let key = ref (sub hash 0 length) in
    if revision >= 3 then
      for _ = 1 to 50 do
        key := sub (Digest.string !key) 0 length
      done;
    !key

  (** Whether the PDF can only be opened with a password
      (pdf.ts needsPassword). Revision 6's hardened hash needs
      SHA-384/512 + AES-128-CBC, which this replica does not
      carry; such PDFs are assumed to open, like an unparseable
      one. *)
  let needs_password bytes =
    if find_all bytes "/Encrypt" = [] then false
    else
      match encrypt_dictionary bytes with
      | None -> false
      | Some (VDict encrypt) -> (
          let get key = List.assoc_opt key encrypt in
          match get "Filter" with
          | Some (VString filter) when filter <> "/Standard" -> true
          | _ -> (
              match (get "R", get "O", get "U") with
              | Some (VNumber revision), Some (VBytes owner), Some (VBytes user)
                ->
                  let revision = int_of_float revision in
                  if revision >= 6 then false
                  else if revision = 5 then
                    Provider_bedrock.sha256_raw (sub user 32 8)
                    <> sub user 0 32
                  else
                    let id =
                      match
                        last_value bytes "ID"
                          ~accept:(function
                            | VArray (VBytes _ :: _) -> true
                            | _ -> false)
                      with
                      | Some (VArray (VBytes first :: _)) -> first
                      | _ -> ""
                    in
                    let length =
                      match (get "V", get "Length") with
                      | Some (VNumber 4.), _ -> 16
                      | _ when revision = 2 -> 5
                      | _, Some (VNumber length) -> int_of_float length / 8
                      | _ -> 5
                    in
                    let key =
                      file_key ~owner ~permissions:(get "P") ~id ~revision
                        ~length
                        ~metadata:(get "EncryptMetadata" <> Some (VBool false))
                    in
                    if revision = 2 then rc4 key padding <> sub user 0 32
                    else
                      let check =
                        ref (Digest.string (padding ^ id))
                      in
                      for round = 0 to 19 do
                        check :=
                          rc4
                            (String.map
                               (fun c -> Char.chr (Char.code c lxor round))
                               key)
                            !check
                      done;
                      !check <> sub user 0 16
              | _ -> false))
      | Some _ -> false
end

(* ---------- unsupportedParts ---------- *)

let mime_to_modality mime =
  let starts prefix =
    String.length mime >= String.length prefix
    && String.sub mime 0 (String.length prefix) = prefix
  in
  if starts "image/" then Some "image"
  else if starts "audio/" then Some "audio"
  else if starts "video/" then Some "video"
  else if mime = "application/pdf" then Some "pdf"
  else None

let xai_image_mimes = [ "image/png"; "image/jpeg"; "image/webp" ]
let audio_apis = [ "generate-content"; "interactions"; "responses" ]
let video_apis = [ "generate-content"; "interactions" ]

type media_update = Keep | Replace_text of string | Repair_mime of string

(** unsupportedMedia: [inline] is the base64 payload when the
    media is inline; [data] decodes it for the PDF check. *)
let unsupported_media ~mime ~name ~inline ~capabilities_input ~provider ~api
    =
  let declared = Mime.essence mime in
  match mime_to_modality declared with
  | None -> Keep
  | Some modality ->
      let label =
        match name with
        | Some name -> Printf.sprintf "%S" name
        | None -> modality
      in
      let mime = ref declared in
      let early = ref None in
      if modality = "image" && inline <> None then begin
        let data = Option.get inline in
        if not (Mime.is_valid_base64 data) then
          early :=
            Some
              (Replace_text
                 (Printf.sprintf
                    "ERROR: Cannot read %s (the image data is empty or not \
                     valid base64). Inform the user."
                    label))
        else
          match Mime.detect_media_from_base64 data with
          | Some detected
            when not
                   (String.length detected >= 6
                    && String.sub detected 0 6 = "image/") ->
              early :=
                Some
                  (Replace_text
                     (Printf.sprintf
                        "ERROR: Cannot read %s (unsupported image format: \
                         %s). Inform the user."
                        label detected))
          | Some detected -> mime := detected
          | None -> ()
      end;
      match !early with
      | Some update -> update
      | None ->
          let apis =
            if modality = "audio" then Some audio_apis
            else if modality = "video" then Some video_apis
            else None
          in
          let unsupported =
            if
              (not
                 (List.exists
                    (fun item ->
                      String.length item >= String.length modality
                      && String.sub item 0 (String.length modality) = modality)
                    capabilities_input))
              ||
              match (apis, api) with
              | Some apis, Some api -> not (List.mem api apis)
              | _ -> false
            then Some modality
            else if
              provider = Some "xai"
              && modality = "image"
              && not (List.mem !mime xai_image_mimes)
            then Some !mime
            else None
          in
          match unsupported with
          | Some unsupported ->
              Replace_text
                (Printf.sprintf
                   "ERROR: Cannot read %s (this model does not support %s \
                    input). Inform the user."
                   label unsupported)
          | None ->
              if
                modality = "pdf"
                &&
                match inline with
                | Some data -> Pdf.needs_password (Mime.base64_decode data)
                | None -> false
              then
                Replace_text
                  (Printf.sprintf
                     "ERROR: Cannot read %s (the PDF is password \
                      protected). Inform the user and ask for a copy \
                      without a password."
                     (match name with
                      | Some name -> Printf.sprintf "%S" name
                      | None -> "pdf"))
              else if !mime <> declared then Repair_mime !mime
              else Keep

let inline_base64 asset =
  match Ai_core.Media.inline asset with
  | Some (_, base64, _) -> Some base64
  | None -> None

let repair_asset asset mime =
  match asset.Ai_core.Media.source with
  | Ai_core.Media.Base64 r -> Ai_core.Media.base64 r.data mime
  | Ai_core.Media.Bytes r -> Ai_core.Media.bytes ~media_type:mime r.data
  | Ai_core.Media.Url _ | Ai_core.Media.Ref _ -> asset

(** unsupportedParts over canonical parts. *)
let unsupported_parts_parts ~capabilities_input ~provider ~api parts =
  List.map
    (function
      | Text _ as part -> part
      | Media { asset; filename } -> (
          match
            unsupported_media ~mime:asset.media_type ~name:filename
              ~inline:(inline_base64 asset) ~capabilities_input ~provider
              ~api
          with
          | Keep -> Media { asset; filename }
          | Replace_text text -> Text text
          | Repair_mime mime ->
              Media { asset = repair_asset asset mime; filename }))
    parts

(** unsupportedParts over tool result content. *)
let unsupported_tool_content ~capabilities_input ~provider ~api content =
  List.map
    (function
      | Message.ToolText _ as item -> item
      | Message.ToolFile { uri; mime; name } -> (
          let base64 =
            let lower = String.lowercase_ascii uri in
            if
              String.length lower >= 5
              && String.sub lower 0 5 = "data:"
              &&
              match String.index_opt uri ',' with
              | Some comma ->
                  let header = String.sub lower 5 (comma - 5) in
                  String.length header >= 7
                  && String.sub header (String.length header - 7) 7
                     = ";base64"
              | None -> false
            then
              let comma = Option.get (String.index_opt uri ',') in
              Some (String.sub uri (comma + 1) (String.length uri - comma - 1))
            else None
          in
          match
            unsupported_media ~mime ~name ~inline:base64
              ~capabilities_input ~provider ~api
          with
          | Keep -> Message.ToolFile { uri; mime; name }
          | Replace_text text -> Message.ToolText { text }
          | Repair_mime mime -> (
              match base64 with
              | None -> Message.ToolFile { uri; mime; name }
              | Some data ->
                  Message.ToolFile
                    {
                      uri = Printf.sprintf "data:%s;base64,%s" mime data;
                      mime;
                      name;
                    })))
    content

(** unsupportedParts over session history, before boundMedia:
    user attachments the model cannot take become the error text
    in place of the attachment; a repaired MIME rewrites the
    attachment; tool files likewise. Text/directory attachments
    are not media parts and pass through. *)
let unsupported_history ~capabilities_input ~provider ~api history =
  List.map
    (function
      | Message.User user ->
          let files =
            Option.value user.files ~default:[]
            |> List.concat_map (fun json ->
                   match attachment_of_json json with
                   | Some file when is_media_attachment file -> (
                       match
                         unsupported_media ~mime:file.mime ~name:file.name
                           ~inline:(Some file.data) ~capabilities_input
                           ~provider ~api
                       with
                       | Keep -> [ json ]
                       | Repair_mime mime -> (
                           match json with
                           | Message.Object fields ->
                               [
                                 Message.Object
                                   (List.map
                                      (fun (key, value) ->
                                        if key = "mime" then
                                          (key, Message.String mime)
                                        else (key, value))
                                      fields);
                               ]
                           | other -> [ other ])
                       | Replace_text _ -> [])
                   | _ -> [ json ])
          in
          let error_texts =
            Option.value user.files ~default:[]
            |> List.filter_map (fun json ->
                   match attachment_of_json json with
                   | Some file when is_media_attachment file -> (
                       match
                         unsupported_media ~mime:file.mime ~name:file.name
                           ~inline:(Some file.data) ~capabilities_input
                           ~provider ~api
                       with
                       | Replace_text text -> Some text
                       | _ -> None)
                   | _ -> None)
          in
          (* The error replaces the media part in sequence, after
             the prompt text; text parts concatenate. *)
          let text = user.text ^ String.concat "" error_texts
          in
          Message.User
            {
              user with
              text;
              files = (if files = [] then None else Some files);
            }
      | Message.Assistant assistant ->
          Message.Assistant
            {
              assistant with
              content =
                List.map
                  (function
                    | Message.Tool tool -> (
                        let state =
                          match tool.state with
                          | Message.Completed completed ->
                              Message.Completed
                                {
                                  completed with
                                  content =
                                    unsupported_tool_content
                                      ~capabilities_input ~provider ~api
                                      completed.content;
                                }
                          | Message.Error error ->
                              Message.Error
                                {
                                  error with
                                  content =
                                    Option.map
                                      (unsupported_tool_content
                                         ~capabilities_input ~provider ~api)
                                      error.content;
                                }
                          | other -> other
                        in
                        Message.Tool { tool with state })
                    | other -> other)
                  assistant.content;
            }
      | other -> other)
    history
