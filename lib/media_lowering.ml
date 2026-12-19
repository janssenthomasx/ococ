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

let media_part ?filename ?native asset = Media { asset; filename; native }

(* ---------- FileAttachment decoding ---------- *)

type attachment = {
  data : string;
  mime : string;
  source_uri : string option; (* None = inline *)
  source_inline : bool;
  (* Hash of a stored [media:<hash>] ref this attachment was decoded
     from (SessionBlob.noteStored); inline attachments never stored
     as blobs have none, so they get no saved path. *)
  stored_hash : string option;
  name : string option;
  description : string option;
  mention_text : string option;
  (* Provider native metadata stored on the file JSON (ai
     MediaPart.native, e.g. {openai:{detail:"high"}}); fed through
     so Responses image detail survives session storage. Chat
     lowering ignores it, as the original. *)
  native : Message.json option;
}

(* AttachmentPaths: stored blob hash -> read-only file path, for
   attachments decoded from stored refs (SessionBlob.attachmentPaths).
   The runner builds it from history while media_blob is on. *)
type attachment_paths = (string * string) list

let string_field name fields =
  match List.assoc_opt name fields with
  | Some (Message.String value) -> Some value
  | _ -> None

let is_hash value =
  String.length value = 64
  &&
  let rec go i =
    i = 64
    || ((value.[i] >= '0' && value.[i] <= '9')
        || (value.[i] >= 'a' && value.[i] <= 'f'))
       && go (i + 1)
  in
  go 0

let stored_hash_of_uri = function
  | Some uri
    when String.length uri > 6 && String.sub uri 0 6 = "media:"
         && is_hash (String.sub uri 6 (String.length uri - 6)) ->
      Some (String.sub uri 6 (String.length uri - 6))
  | _ -> None

let read_file_base64 path =
  try
    let ic = open_in_bin path in
    let bytes = really_input_string ic (in_channel_length ic) in
    close_in ic;
    Some (Ai_core.Media.base64_encode bytes)
  with _ -> None

let attachment_of_json ?paths = function
  | Message.Object fields -> (
      let stored_hash = stored_hash_of_uri (string_field "uri" fields) in
      let data =
        match string_field "data" fields with
        | Some _ as data -> data
        | None -> (
            (* A stored ref hydrates from its blob file; a missing
               blob reads as the unavailable placeholder, as
               SessionBlob.hydrate. *)
            match (stored_hash, paths) with
            | Some hash, Some paths -> (
                match List.assoc_opt hash paths with
                | Some path -> read_file_base64 path
                | None -> None)
            | _ -> None)
      in
      match (data, string_field "mime" fields) with
      | Some data, Some mime ->
          let source_uri, source_inline =
            match List.assoc_opt "source" fields with
            | Some (Message.Object source) ->
                ( string_field "uri" source,
                  string_field "type" source = Some "inline" )
            | _ -> (None, stored_hash <> None)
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
              source_inline;
              stored_hash;
              name = string_field "name" fields;
              description = string_field "description" fields;
              mention_text;
              native = List.assoc_opt "native" fields;
            }
      | None, Some mime when stored_hash <> None ->
          let unavailable =
            Printf.sprintf "[media unavailable: %s]"
              (match string_field "name" fields with
               | Some name -> Printf.sprintf "%s (%s)" name mime
               | None -> mime)
          in
          Some
            {
              data = Ai_core.Media.base64_encode unavailable;
              mime = "text/plain";
              source_uri = None;
              source_inline = true;
              stored_hash = None;
              name = string_field "name" fields;
              description = string_field "description" fields;
              mention_text =
                (match List.assoc_opt "mention" fields with
                 | Some (Message.Object mention) ->
                     string_field "text" mention
                 | _ -> None);
              native = List.assoc_opt "native" fields;
            }
      | _ -> None)
  | _ -> None

let attachments_of_files ?paths files =
  Option.value files ~default:[] |> List.filter_map (attachment_of_json ?paths)

(* Stored hashes named by user attachments in [messages], in order. *)
let stored_hashes messages =
  List.concat_map
    (function
      | Message.User { files; _ } ->
          Option.value files ~default:[]
          |> List.filter_map (function
               | Message.Object fields ->
                   stored_hash_of_uri (string_field "uri" fields)
               | _ -> None)
      | _ -> [])
    messages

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
      native = file.native;
    }

let get_filename path =
  match String.rindex_opt path '/' with
  | Some i -> String.sub path (i + 1) (String.length path - i - 1)
  | None -> path

let media_label file label_all_inline =
  if not file.source_inline then None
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

let file_extension file =
  let from_name =
    match file.name with
    | None -> ""
    | Some name -> (
        match String.rindex_opt name '.' with
        | Some i
          when i > 0
               && (match String.rindex_opt name '/' with
                   | Some slash -> i > slash + 1
                   | None -> true) ->
            String.sub name i (String.length name - i)
        | _ -> "")
  in
  let valid =
    String.length from_name >= 2
    && String.length from_name <= 9
    &&
    let rec go i =
      i = String.length from_name
      || ((from_name.[i] >= 'A' && from_name.[i] <= 'Z')
          || (from_name.[i] >= 'a' && from_name.[i] <= 'z')
          || (from_name.[i] >= '0' && from_name.[i] <= '9'))
         && go (i + 1)
    in
    go 1
  in
  if valid then Some from_name
  else
    let mime = Mime.essence file.mime in
    match
      List.find_opt (fun (_, candidate) -> candidate = mime) Mime.extensions
    with
    | Some (extension, _) -> Some ("." ^ extension)
    | None -> (
        match List.assoc_opt mime Mime.extension_aliases with
        | Some extension -> Some ("." ^ extension)
        | None -> None)

(* storedFile: names the read-only stored file, with the copy hint. *)
let stored_file file saved_path viewable =
  let label =
    String.concat " "
      (List.filter_map
         (fun part -> part)
         [
           Some (if viewable then "The attached file" else "File");
           Option.map (fun name -> "\"" ^ name ^ "\"") file.name;
           Option.map (fun mention -> "(" ^ mention ^ ")") file.mention_text;
         ])
  in
  let copy_hint =
    match file_extension file with
    | Some extension -> "copy it to a path ending in " ^ extension
    | None -> "copy it"
  in
  Text
    (String.concat " "
       (List.filter_map
          (fun line -> line)
          [
            Some
              (Printf.sprintf "%s %s saved, read-only, at \"%s\" (%s)." label
                 (if viewable then "is also" else "is")
                 saved_path file.mime);
            (if viewable then None
             else Some "Read it with your file tools when you need its contents.");
            Some
              (Printf.sprintf "To edit or move it, %s and make the copy writable."
                 copy_hint);
          ]))

let saved_path paths file =
  match (paths, file.stored_hash) with
  | Some paths, Some hash -> List.assoc_opt hash paths
  | _ -> None

let attachment_content ?(label_all_inline = false) ?paths file =
  if file.mime = "text/plain" then [ text_attachment file ]
  else if file.mime = "application/x-directory" then
    [ directory_attachment file ]
  else if is_media_attachment file then
    match attachment_location file with
    | Some location ->
        [ Text ("Attached file: " ^ location); media_of_attachment file ]
    | None -> (
        match saved_path paths file with
        | Some saved -> [ stored_file file saved true; media_of_attachment file ]
        | None ->
            (match media_label file label_all_inline with
             | Some label -> [ Text label ]
             | None -> [])
            @ [ media_of_attachment file ])
  else
    (* A type the model cannot take as media is still a file its
       tools can open. *)
    match saved_path paths file with
    | Some saved -> [ stored_file file saved false ]
    | None -> []

let user_attachment_content ?paths files =
  let label_all_inline =
    List.exists
      (fun file ->
        is_media_attachment file
        && file.source_inline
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
        && file.source_inline
        && file.mention_text <> None)
      files
  in
  if List.length eligible < 2 then
    List.concat_map (attachment_content ~label_all_inline ?paths) files
  else
    let seen = Hashtbl.create 16 in
    List.concat_map
      (fun file ->
        if
          (not (is_media_attachment file))
          || not file.source_inline
          || file.mention_text = None
        then attachment_content ~label_all_inline ?paths file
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
            attachment_content ~label_all_inline ?paths file
          end)
      files

(** userContent: skill texts, then the prompt text, then
    attachments. *)
let user_content ?paths (message : Message.t) =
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
      @ user_attachment_content ?paths (attachments_of_files ?paths files)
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
              native = None;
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


  (* SHA-512 / SHA-384 (FIPS 180-4), for revision 6's hardened
     hash. Constants are the fractional parts of the square /
     cube roots of the first primes. *)
  let sha512_h = [| 0x6a09e667f3bcc908L; 0xbb67ae8584caa73bL; 0x3c6ef372fe94f82bL; 0xa54ff53a5f1d36f1L; 0x510e527fade682d1L; 0x9b05688c2b3e6c1fL; 0x1f83d9abfb41bd6bL; 0x5be0cd19137e2179L |]
  let sha384_h = [| 0xcbbb9d5dc1059ed8L; 0x629a292a367cd507L; 0x9159015a3070dd17L; 0x152fecd8f70e5939L; 0x67332667ffc00b31L; 0x8eb44a8768581511L; 0xdb0c2e0d64f98fa7L; 0x47b5481dbefa4fa4L |]
  let sha512_k = [| 0x428a2f98d728ae22L; 0x7137449123ef65cdL; 0xb5c0fbcfec4d3b2fL; 0xe9b5dba58189dbbcL; 0x3956c25bf348b538L; 0x59f111f1b605d019L; 0x923f82a4af194f9bL; 0xab1c5ed5da6d8118L; 0xd807aa98a3030242L; 0x12835b0145706fbeL; 0x243185be4ee4b28cL; 0x550c7dc3d5ffb4e2L; 0x72be5d74f27b896fL; 0x80deb1fe3b1696b1L; 0x9bdc06a725c71235L; 0xc19bf174cf692694L; 0xe49b69c19ef14ad2L; 0xefbe4786384f25e3L; 0x0fc19dc68b8cd5b5L; 0x240ca1cc77ac9c65L; 0x2de92c6f592b0275L; 0x4a7484aa6ea6e483L; 0x5cb0a9dcbd41fbd4L; 0x76f988da831153b5L; 0x983e5152ee66dfabL; 0xa831c66d2db43210L; 0xb00327c898fb213fL; 0xbf597fc7beef0ee4L; 0xc6e00bf33da88fc2L; 0xd5a79147930aa725L; 0x06ca6351e003826fL; 0x142929670a0e6e70L; 0x27b70a8546d22ffcL; 0x2e1b21385c26c926L; 0x4d2c6dfc5ac42aedL; 0x53380d139d95b3dfL; 0x650a73548baf63deL; 0x766a0abb3c77b2a8L; 0x81c2c92e47edaee6L; 0x92722c851482353bL; 0xa2bfe8a14cf10364L; 0xa81a664bbc423001L; 0xc24b8b70d0f89791L; 0xc76c51a30654be30L; 0xd192e819d6ef5218L; 0xd69906245565a910L; 0xf40e35855771202aL; 0x106aa07032bbd1b8L; 0x19a4c116b8d2d0c8L; 0x1e376c085141ab53L; 0x2748774cdf8eeb99L; 0x34b0bcb5e19b48a8L; 0x391c0cb3c5c95a63L; 0x4ed8aa4ae3418acbL; 0x5b9cca4f7763e373L; 0x682e6ff3d6b2b8a3L; 0x748f82ee5defb2fcL; 0x78a5636f43172f60L; 0x84c87814a1f0ab72L; 0x8cc702081a6439ecL; 0x90befffa23631e28L; 0xa4506cebde82bde9L; 0xbef9a3f7b2c67915L; 0xc67178f2e372532bL; 0xca273eceea26619cL; 0xd186b8c721c0c207L; 0xeada7dd6cde0eb1eL; 0xf57d4f7fee6ed178L; 0x06f067aa72176fbaL; 0x0a637dc5a2c898a6L; 0x113f9804bef90daeL; 0x1b710b35131c471bL; 0x28db77f523047d84L; 0x32caab7b40c72493L; 0x3c9ebe0a15c9bebcL; 0x431d67c49c100d4cL; 0x4cc5d4becb3e42b6L; 0x597f299cfc657e2aL; 0x5fcb6fab3ad6faecL; 0x6c44198c4a475817L |]

  let sha512_family initial output_len message =
    let open Int64 in
    let rotr x n = logor (shift_right_logical x n) (shift_left x (64 - n)) in
    let len = String.length message in
    let padded_len = ((len + 17 + 127) / 128) * 128 in
    let padded = Bytes.make padded_len '\000' in
    Bytes.blit_string message 0 padded 0 len;
    Bytes.set padded len '\x80';
    let bit_len = mul (of_int len) 8L in
    for i = 0 to 7 do
      Bytes.set padded (padded_len - 1 - i)
        (Char.chr (to_int (logand (shift_right_logical bit_len (8 * i)) 0xffL)))
    done;
    let h = Array.copy initial in
    let w = Array.make 80 0L in
    for block = 0 to padded_len / 128 - 1 do
      for i = 0 to 15 do
        let word = ref 0L in
        for j = 0 to 7 do
          word :=
            logor (shift_left !word 8)
              (of_int (Char.code (Bytes.get padded (block * 128 + i * 8 + j))))
        done;
        w.(i) <- !word
      done;
      for i = 16 to 79 do
        let s0 =
          logxor (rotr w.(i - 15) 1)
            (logxor (rotr w.(i - 15) 8) (shift_right_logical w.(i - 15) 7))
        in
        let s1 =
          logxor (rotr w.(i - 2) 19)
            (logxor (rotr w.(i - 2) 61) (shift_right_logical w.(i - 2) 6))
        in
        w.(i) <- add (add w.(i - 16) s0) (add w.(i - 7) s1)
      done;
      let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) in
      let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
      for i = 0 to 79 do
        let s1 = logxor (rotr !e 14) (logxor (rotr !e 18) (rotr !e 41)) in
        let ch = logxor (logand !e !f) (logand (lognot !e) !g) in
        let temp1 = add (add (add !hh s1) ch) (add sha512_k.(i) w.(i)) in
        let s0 = logxor (rotr !a 28) (logxor (rotr !a 34) (rotr !a 39)) in
        let maj = logxor (logand !a !b) (logxor (logand !a !c) (logand !b !c)) in
        let temp2 = add s0 maj in
        hh := !g;
        g := !f;
        f := !e;
        e := add !d temp1;
        d := !c;
        c := !b;
        b := !a;
        a := add temp1 temp2
      done;
      h.(0) <- add h.(0) !a;
      h.(1) <- add h.(1) !b;
      h.(2) <- add h.(2) !c;
      h.(3) <- add h.(3) !d;
      h.(4) <- add h.(4) !e;
      h.(5) <- add h.(5) !f;
      h.(6) <- add h.(6) !g;
      h.(7) <- add h.(7) !hh
    done;
    let out = Bytes.make 64 '\000' in
    for i = 0 to 7 do
      for j = 0 to 7 do
        Bytes.set out (i * 8 + j)
          (Char.chr
             (to_int (logand (shift_right_logical h.(i) (56 - 8 * j)) 0xffL)))
      done
    done;
    Bytes.sub_string out 0 output_len

  let sha512 message = sha512_family sha512_h 64 message
  let sha384 message = sha512_family sha384_h 48 message

  (* AES-128 block encryption (FIPS 197), S-box derived from the
     GF(2^8) inverse and affine transform. *)
  let aes_sbox =
    lazy
      (let gf_mul a b =
      let rec go a b acc =
        if b = 0 then acc
        else
          go
            (if a land 0x80 <> 0 then ((a lsl 1) lxor 0x11b) land 0xff
             else (a lsl 1) land 0xff)
            (b lsr 1)
            (if b land 1 <> 0 then acc lxor a else acc)
      in
      go a b 0
    in
    let gf_pow a exponent =
      let rec go base exponent acc =
        if exponent = 0 then acc
        else
          go (gf_mul base base) (exponent lsr 1)
            (if exponent land 1 <> 0 then gf_mul acc base else acc)
      in
      go a exponent 1
    in
    Array.init 256 (fun i ->
        let inverse = if i = 0 then 0 else gf_pow i 254 in
        let rotl x n = ((x lsl n) lor (x lsr (8 - n))) land 0xff in
        inverse lxor rotl inverse 1 lxor rotl inverse 2 lxor rotl inverse 3
        lxor rotl inverse 4 lxor 0x63))

  let aes128_encrypt_block key block =
    let words = Array.make 44 0 in
    let byte text i = Char.code text.[i] in
    for i = 0 to 3 do
      words.(i) <-
        (byte key (4 * i) lsl 24)
        lor (byte key (4 * i + 1) lsl 16)
        lor (byte key (4 * i + 2) lsl 8)
        lor byte key (4 * i + 3)
    done;
    let rcon = [| 1; 2; 4; 8; 16; 32; 64; 128; 27; 54 |] in
    let sub_word word =
      ((Lazy.force aes_sbox).((word lsr 24) land 0xff) lsl 24)
      lor ((Lazy.force aes_sbox).((word lsr 16) land 0xff) lsl 16)
      lor ((Lazy.force aes_sbox).((word lsr 8) land 0xff) lsl 8)
      lor (Lazy.force aes_sbox).(word land 0xff)
    in
    for i = 4 to 43 do
      let temp =
        if i mod 4 = 0 then
          let rotated =
            ((words.(i - 1) lsl 8) lor (words.(i - 1) lsr 24))
            land 0xffffffff
          in
          sub_word rotated lxor (rcon.(i / 4 - 1) lsl 24)
        else words.(i - 1)
      in
      words.(i) <- words.(i - 4) lxor temp
    done;
    let state = Array.init 16 (fun i -> byte block i) in
    let add_round_key round =
      for column = 0 to 3 do
        let word = words.(round * 4 + column) in
        for row = 0 to 3 do
          state.(column * 4 + row) <-
            state.(column * 4 + row)
            lxor ((word lsr (24 - 8 * row)) land 0xff)
        done
      done
    in
    let xtime x =
      if x land 0x80 <> 0 then ((x lsl 1) lxor 0x11b) land 0xff
      else (x lsl 1) land 0xff
    in
    add_round_key 0;
    for round = 1 to 10 do
      for i = 0 to 15 do
        state.(i) <- (Lazy.force aes_sbox).(state.(i))
      done;
      let shifted = Array.copy state in
      for row = 0 to 3 do
        for column = 0 to 3 do
          shifted.(column * 4 + row) <-
            state.(((column + row) mod 4) * 4 + row)
        done
      done;
      Array.blit shifted 0 state 0 16;
      if round < 10 then
        for column = 0 to 3 do
          let a0 = state.(column * 4) in
          let a1 = state.(column * 4 + 1) in
          let a2 = state.(column * 4 + 2) in
          let a3 = state.(column * 4 + 3) in
          state.(column * 4) <- xtime a0 lxor (xtime a1 lxor a1) lxor a2 lxor a3;
          state.(column * 4 + 1) <-
            a0 lxor xtime a1 lxor (xtime a2 lxor a2) lxor a3;
          state.(column * 4 + 2) <-
            a0 lxor a1 lxor xtime a2 lxor (xtime a3 lxor a3);
          state.(column * 4 + 3) <-
            (xtime a0 lxor a0) lxor a1 lxor a2 lxor xtime a3
        done;
      add_round_key round
    done;
    String.init 16 (fun i -> Char.chr state.(i))

  let aes128_cbc_encrypt ~key ~iv data =
    let out = Buffer.create (String.length data) in
    let previous = ref iv in
    for block = 0 to String.length data / 16 - 1 do
      let chunk =
        String.init 16 (fun i ->
            Char.chr
              (Char.code data.[block * 16 + i]
               lxor Char.code !previous.[i]))
      in
      let encrypted = aes128_encrypt_block key chunk in
      Buffer.add_string out encrypted;
      previous := encrypted
    done;
    Buffer.contents out

  (* The AES-256 password hash for the empty password: plain
     SHA-256 at revision 5, algorithm 2.B of ISO 32000-2 at 6. *)
  let hardened salt revision =
    let key = ref (Provider_bedrock.sha256_raw salt) in
    if revision = 5 then !key
    else begin
      let last = ref 0 in
      let round = ref 0 in
      while !round < 64 || !last > !round - 32 do
        let repeated =
          let buf = Buffer.create (64 * String.length !key) in
          for _ = 1 to 64 do
            Buffer.add_string buf !key
          done;
          Buffer.contents buf
        in
        let encrypted =
          aes128_cbc_encrypt ~key:(sub !key 0 16) ~iv:(sub !key 16 16)
            repeated
        in
        let sum = ref 0 in
        for i = 0 to 15 do
          sum := !sum + Char.code encrypted.[i]
        done;
        key :=
          (match !sum mod 3 with
          | 0 -> Provider_bedrock.sha256_raw encrypted
          | 1 -> sha384 encrypted
          | _ -> sha512 encrypted);
        last := Char.code encrypted.[String.length encrypted - 1];
        incr round
      done;
      sub !key 0 32
    end

  (** Whether the PDF can only be opened with a password
      (pdf.ts needsPassword). *)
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
                  if revision >= 5 then
                    hardened (sub user 32 8) revision <> sub user 0 32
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
      | Media { asset; filename; native } -> (
          match
            unsupported_media ~mime:asset.media_type ~name:filename
              ~inline:(inline_base64 asset) ~capabilities_input ~provider
              ~api
          with
          | Keep -> Media { asset; filename; native }
          | Replace_text text -> Text text
          | Repair_mime mime ->
              Media { asset = repair_asset asset mime; filename; native }))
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
