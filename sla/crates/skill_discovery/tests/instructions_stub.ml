(* Verbatim-surface stub of lib/instructions.ml: only the
   definitions lib/skill_discovery.ml touches
   (is_safe_segment, is_safe_relative_path,
   contains_directory), copied verbatim together with the
   helpers they call (decode_uri_component, has_url_scheme,
   is_win32_absolute from lib/instructions.ml, and
   Config_discovery.normalize from lib/config_discovery.ml,
   whose join is Global_paths.join). The differential oracle
   compiles this as module Instructions. *)

let normalize path =
  let absolute =
    if String.length path > 0 && path.[0] = '/' then path
    else Global_paths.join (Sys.getcwd ()) path
  in
  let parts = String.split_on_char '/' absolute in
  let rec go acc = function
    | [] -> List.rev acc
    | "" :: rest | "." :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with _ :: tail -> go tail rest | [] -> go [] rest)
    | part :: rest -> go (part :: acc) rest
  in
  "/" ^ String.concat "/" (go [] parts)

let contains_directory parent child =
  let parent = normalize parent and child = normalize child in
  child = parent
  || String.length child > String.length parent
     && String.sub child 0 (String.length parent + 1) = parent ^ "/"

let is_safe_segment value =
  value <> "" && value <> "." && value <> ".."
  && not (String.exists (fun c -> c = '/' || c = '\\' || c = '\000') value)

(* decodeURIComponent: a malformed [%] escape throws, which the
   original treats as an unsafe segment. *)
let decode_uri_component value =
  let hex c =
    match c with
    | '0' .. '9' -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' -> Some (Char.code c - Char.code 'a' + 10)
    | 'A' .. 'F' -> Some (Char.code c - Char.code 'A' + 10)
    | _ -> None
  in
  let buffer = Buffer.create (String.length value) in
  let rec go index =
    if index >= String.length value then Some (Buffer.contents buffer)
    else if value.[index] = '%' then
      if index + 2 < String.length value then
        match (hex value.[index + 1], hex value.[index + 2]) with
        | Some high, Some low ->
            Buffer.add_char buffer (Char.chr ((high * 16) + low));
            go (index + 3)
        | _ -> None
      else None
    else begin
      Buffer.add_char buffer value.[index];
      go (index + 1)
    end
  in
  go 0

(* URL.canParse: any [scheme:] prefix parses as an absolute URL, so
   [a:b] is not a relative path either. *)
let has_url_scheme value =
  match String.index_opt value ':' with
  | Some colon when colon > 0 ->
      let scheme = String.sub value 0 colon in
      let alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') in
      alpha scheme.[0]
      && String.for_all
           (fun c ->
             alpha c || (c >= '0' && c <= '9') || c = '+' || c = '-'
             || c = '.')
           scheme
  | _ -> false

(* path.win32.isAbsolute, for the spelling without a backslash
   (that one is already rejected): [C:/x]. The drive-relative [C:x]
   is not absolute, but URL.canParse claims it as a scheme anyway. *)
let is_win32_absolute value =
  String.length value >= 3
  && value.[1] = ':'
  && value.[2] = '/'
  && ((value.[0] >= 'a' && value.[0] <= 'z')
      || (value.[0] >= 'A' && value.[0] <= 'Z'))

let is_safe_relative_path value =
  value <> ""
  && not
       (String.exists
          (fun c -> c = '\\' || c = '\000' || c = '?' || c = '#')
          value)
  && not (has_url_scheme value)
  && not (is_win32_absolute value)
  && not (String.length value > 0 && value.[0] = '/')
  && List.for_all
       (fun segment ->
         match decode_uri_component segment with
         | Some decoded -> is_safe_segment decoded
         | None -> false)
       (String.split_on_char '/' value)
