(* codemode/path.ts: the `path` extension global. The original
   spreads Node's path module (13 functions + sep/delimiter) with
   posix/win32 sub-flavours, overriding resolve/relative to resolve
   from the session's working directory (sub-flavours from their
   own root). This is the pure-function port for the OCaml surface:
   Path.join ["a"; "b"], Path.relative ("a", "c"), Path.parse "x",
   Path.sep, Path.posix.join [...], Path.win32.join [...]. *)

type flavor = Posix | Win32

let sep = function Posix -> "/" | Win32 -> "\\"
let delimiter = function Posix -> ":" | Win32 -> ";"

let is_sep flavor c =
  match flavor with Posix -> c = '/' | Win32 -> c = '/' || c = '\\'

let is_drive_letter c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

(* Split off the root: returns (root, rest). Posix root is "/" or
   "". Win32 roots: "C:\\" (drive absolute), "C:" (drive relative),
   "\\\\server\\share\\" (UNC), "\\" (current-drive absolute), "". *)
let split_root flavor path =
  match flavor with
  | Posix ->
      if path <> "" && path.[0] = '/' then ("/", String.sub path 1 (String.length path - 1))
      else ("", path)
  | Win32 ->
      let len = String.length path in
      if len >= 2 && is_drive_letter path.[0] && path.[1] = ':' then
        if len >= 3 && is_sep flavor path.[2] then
          (String.sub path 0 2 ^ "\\", String.sub path 3 (len - 3))
        else (String.sub path 0 2, String.sub path 2 (len - 2))
      else if len >= 2 && is_sep flavor path.[0] && is_sep flavor path.[1] then (
        (* UNC: \\server\share\rest *)
        let rest = String.sub path 2 (len - 2) in
        match String.index_opt rest '\\' with
        | None -> (
            match String.index_opt rest '/' with
            | None -> ("\\\\" ^ rest ^ "\\", "")
            | Some i ->
                let server = String.sub rest 0 i in
                let after = String.sub rest (i + 1) (String.length rest - i - 1) in
                (match String.index_opt after '\\' with
                 | Some j ->
                     ( "\\\\" ^ server ^ "\\" ^ String.sub after 0 j ^ "\\",
                       String.sub after (j + 1) (String.length after - j - 1) )
                 | None -> ("\\\\" ^ server ^ "\\" ^ after ^ "\\", "")))
        | Some i ->
            let server = String.sub rest 0 i in
            let after = String.sub rest (i + 1) (String.length rest - i - 1) in
            let j =
              match (String.index_opt after '\\', String.index_opt after '/') with
              | Some a, Some b -> Some (min a b)
              | Some a, None -> Some a
              | None, Some b -> Some b
              | None, None -> None
            in
            (match j with
             | Some j ->
                 ( "\\\\" ^ server ^ "\\" ^ String.sub after 0 j ^ "\\",
                   String.sub after (j + 1) (String.length after - j - 1) )
             | None -> ("\\\\" ^ server ^ "\\" ^ after ^ "\\", "")))
      else if len >= 1 && is_sep flavor path.[0] then
        ("\\", String.sub path 1 (len - 1))
      else ("", path)

let segments flavor rest =
  let parts = ref [] in
  let current = Buffer.create 16 in
  String.iter
    (fun c ->
      if is_sep flavor c then (
        if Buffer.length current > 0 then
          parts := Buffer.contents current :: !parts;
        Buffer.clear current)
      else Buffer.add_char current c)
    rest;
  if Buffer.length current > 0 then parts := Buffer.contents current :: !parts;
  List.rev !parts

let root_is_absolute flavor root =
  match flavor with
  | Posix -> root = "/"
  | Win32 ->
      root = "\\"
      || (String.length root >= 3 && root.[1] = ':')
      || (String.length root >= 2 && root.[0] = '\\' && root.[1] = '\\')

let is_absolute flavor path =
  let root, _ = split_root flavor path in
  root_is_absolute flavor root

(* Node normalize: resolve . and .. segment-wise; .. past an
   absolute root is dropped, past a relative start is kept.
   Trailing separator is preserved (except it never doubles). *)
let normalize flavor path =
  if path = "" then "."
  else
    let root, rest = split_root flavor path in
    let absolute = root_is_absolute flavor root in
    let trailing =
      String.length path > 0 && is_sep flavor path.[String.length path - 1]
    in
    let stack =
      List.fold_left
        (fun stack segment ->
          match segment with
          | "." -> stack
          | ".." -> (
              match stack with
              | ".." :: _ -> ".." :: stack
              | _ :: rest -> rest
              | [] -> if absolute then [] else [ ".." ])
          | segment -> segment :: stack)
        [] (segments flavor rest)
    in
    let body = String.concat (sep flavor) (List.rev stack) in
    let joined =
      if root = "" then body
      else if body = "" then root
      else if root.[String.length root - 1] = ':' then root ^ body
      else root ^ body
    in
    let joined = if joined = "" then "." else joined in
    if
      trailing && joined <> "."
      && not (is_sep flavor joined.[String.length joined - 1])
    then joined ^ sep flavor
    else if trailing && path = "./" then "./"
    else joined

let join flavor parts =
  match List.filter (fun part -> part <> "") parts with
  | [] -> "."
  | parts -> normalize flavor (String.concat (sep flavor) parts)

(* Node resolve with [base] as the working directory (path.ts
   workingContext / sub-flavour root). Later absolute segments
   reset; a win32 drive-relative segment resolves against the
   base when the drive matches. *)
let resolve flavor ~base parts =
  let rec go acc = function
    | [] -> acc
    | part :: rest ->
        if part = "" then go acc rest
        else
          let root, _ = split_root flavor part in
          if root_is_absolute flavor root then
            (* win32 "\a" keeps the base drive *)
            let part =
              if
                flavor = Win32 && root = "\\"
                && String.length acc >= 2 && acc.[1] = ':'
              then String.sub acc 0 2 ^ part
              else part
            in
            go part rest
          else if
            flavor = Win32 && String.length root = 2 && root.[1] = ':'
          then
            (* drive-relative: same drive resolves under acc,
               another drive resolves from that drive's root *)
            if
              String.length acc >= 2
              && Char.lowercase_ascii acc.[0] = Char.lowercase_ascii root.[0]
              && acc.[1] = ':'
            then
              go
                ((if is_sep flavor acc.[String.length acc - 1] then acc
                  else acc ^ sep flavor)
                ^ String.sub part 2 (String.length part - 2))
                rest
            else go (root ^ "\\" ^ String.sub part 2 (String.length part - 2)) rest
          else
            go
              (if acc = "" || is_sep flavor acc.[String.length acc - 1] then
                 acc ^ part
               else acc ^ sep flavor ^ part)
              rest
  in
  let resolved = normalize flavor (go base parts) in
  (* resolve strips the trailing separator (except the root) *)
  let len = String.length resolved in
  if
    len > 1 && is_sep flavor resolved.[len - 1]
    && not (len = 3 && resolved.[1] = ':')
  then String.sub resolved 0 (len - 1)
  else resolved

let relative flavor ~base from to_ =
  let from = resolve flavor ~base [ from ] in
  let to_ = resolve flavor ~base [ to_ ] in
  if from = to_ then ""
  else
    let from_root, from_rest = split_root flavor from in
    let to_root, to_rest = split_root flavor to_ in
    if
      flavor = Win32
      && String.lowercase_ascii from_root <> String.lowercase_ascii to_root
    then to_
    else
      let from_parts = segments flavor from_rest in
      let to_parts = segments flavor to_rest in
      let rec common a b =
        match (a, b) with
        | x :: xs, y :: ys
          when (if flavor = Win32 then
                  String.lowercase_ascii x = String.lowercase_ascii y
                else x = y) ->
            1 + common xs ys
        | _ -> 0
      in
      let shared = common from_parts to_parts in
      let ups =
        List.init (List.length from_parts - shared) (fun _ -> "..")
      in
      let downs =
        List.filteri (fun i _ -> i >= shared) to_parts
      in
      String.concat (sep flavor) (ups @ downs)

let basename flavor ?suffix path =
  let _, rest = split_root flavor path in
  let parts = segments flavor rest in
  let base = match List.rev parts with last :: _ -> last | [] -> "" in
  match suffix with
  | Some suffix
    when suffix <> "" && suffix <> base
         && String.length base > String.length suffix
         && String.sub base
              (String.length base - String.length suffix)
              (String.length suffix)
            = suffix ->
      String.sub base 0 (String.length base - String.length suffix)
  | _ -> base

let dirname flavor path =
  let root, rest = split_root flavor path in
  let parts = segments flavor rest in
  match List.rev parts with
  | [] -> if root = "" then "." else root
  | _ :: parent_rev ->
      let parent = String.concat (sep flavor) (List.rev parent_rev) in
      if root = "" then if parent = "" then "." else parent
      else if parent = "" then root
      else if root.[String.length root - 1] = ':' then root ^ parent
      else root ^ parent

let extname flavor path =
  let base = basename flavor path in
  match String.rindex_opt base '.' with
  | None | Some 0 -> ""
  | Some i -> String.sub base i (String.length base - i)

let parse flavor path =
  let root, _ = split_root flavor path in
  let base = basename flavor path in
  let ext = extname flavor path in
  let name =
    if ext = "" then base
    else String.sub base 0 (String.length base - String.length ext)
  in
  let dir = if base = "" && root <> "" then root else dirname flavor path in
  let dir = if dir = "." && root = "" && not (String.contains path (sep flavor).[0]) then "" else dir in
  Message.Object
    [
      ("root", Message.String root);
      ("dir", Message.String dir);
      ("base", Message.String base);
      ("ext", Message.String ext);
      ("name", Message.String name);
    ]

let format flavor fields =
  let get name =
    match List.assoc_opt name fields with
    | Some (Message.String s) -> s
    | _ -> ""
  in
  let dir = get "dir" and root = get "root" in
  let base =
    let base = get "base" in
    if base <> "" then base else get "name" ^ get "ext"
  in
  if dir = "" then root ^ base
  else if base = "" then dir
  else if is_sep flavor dir.[String.length dir - 1] then dir ^ base
  else dir ^ sep flavor ^ base

let to_namespaced flavor path =
  match flavor with
  | Posix -> path
  | Win32 ->
      let resolved = resolve flavor ~base:"\\" [ path ] in
      if String.length resolved >= 2 && resolved.[1] = ':' then
        "\\\\?\\" ^ resolved
      else if
        String.length resolved >= 2
        && resolved.[0] = '\\' && resolved.[1] = '\\'
      then "\\\\?\\UNC\\" ^ String.sub resolved 2 (String.length resolved - 2)
      else resolved

(* Node matchesGlob subset: ** crosses separators, * and ? do
   not, {a,b} alternates, [..] character classes. *)
let rec matches_glob flavor path pattern =
  let sep_c = (sep flavor).[0] in
  let path = if flavor = Win32 then String.map (fun c -> if c = '/' then '\\' else c) path else path in
  let pattern = if flavor = Win32 then String.map (fun c -> if c = '/' then '\\' else c) pattern else pattern in
  let plen = String.length pattern and slen = String.length path in
  let memo = Hashtbl.create 64 in
  let rec go pi si =
    match Hashtbl.find_opt memo (pi, si) with
    | Some result -> result
    | None ->
        let result = compute pi si in
        Hashtbl.replace memo (pi, si) result;
        result
  and compute pi si =
    if pi >= plen then si >= slen
    else
      match pattern.[pi] with
      | '*' ->
          if pi + 1 < plen && pattern.[pi + 1] = '*' then
            (* ** : any run, including separators; "**/" also
               matches zero directories *)
            let rest = pi + 2 in
            let rest =
              if rest < plen && pattern.[rest] = sep_c then rest + 1 else rest
            in
            let rec try_from k =
              k <= slen && (go rest k || try_from (k + 1))
            in
            go (pi + 2) si || try_from si
          else
            let rec try_from k =
              go (pi + 1) k
              || (k < slen && path.[k] <> sep_c && try_from (k + 1))
            in
            try_from si
      | '?' -> si < slen && path.[si] <> sep_c && go (pi + 1) (si + 1)
      | '{' -> (
          match String.index_from_opt pattern pi '}' with
          | None -> si < slen && path.[si] = '{' && go (pi + 1) (si + 1)
          | Some close ->
              let inner = String.sub pattern (pi + 1) (close - pi - 1) in
              String.split_on_char ',' inner
              |> List.exists (fun alt ->
                     let alt_pattern =
                       alt ^ String.sub pattern (close + 1) (plen - close - 1)
                     in
                     (* re-run with the alternative spliced in *)
                     matches_glob flavor
                       (String.sub path si (slen - si))
                       alt_pattern))
      | '[' -> (
          let close = ref None in
          let i = ref (pi + 1) in
          if !i < plen && (pattern.[!i] = '!' || pattern.[!i] = '^') then incr i;
          if !i < plen && pattern.[!i] = ']' then incr i;
          while !i < plen && !close = None do
            if pattern.[!i] = ']' then close := Some !i else incr i
          done;
          match !close with
          | None -> si < slen && path.[si] = '[' && go (pi + 1) (si + 1)
          | Some close ->
              if si >= slen || path.[si] = sep_c then false
              else
                let negate =
                  pattern.[pi + 1] = '!' || pattern.[pi + 1] = '^'
                in
                let start = if negate then pi + 2 else pi + 1 in
                let rec in_class i =
                  if i >= close then false
                  else if
                    i + 2 < close && pattern.[i + 1] = '-'
                  then
                    (path.[si] >= pattern.[i] && path.[si] <= pattern.[i + 2])
                    || in_class (i + 3)
                  else path.[si] = pattern.[i] || in_class (i + 1)
                in
                (in_class start <> negate) && go (close + 1) (si + 1))
      | '\\' when flavor = Posix && pi + 1 < plen ->
          si < slen && path.[si] = pattern.[pi + 1] && go (pi + 2) (si + 1)
      | c -> si < slen && path.[si] = c && go (pi + 1) (si + 1)
  in
  go 0 0

let type_error name expected got =
  Error
    (Printf.sprintf "The \"%s\" argument must be of type %s, got %s" name
       expected got)

let json_type = function
  | Message.String _ -> "string"
  | Message.Int _ | Message.Float _ -> "number"
  | Message.Bool _ -> "boolean"
  | Message.Null -> "null"
  | Message.Array _ -> "array"
  | Message.Object _ -> "object"

let as_string name = function
  | Message.String s -> Ok s
  | other -> type_error name "string" (json_type other)

let as_parts name = function
  | Message.Array items ->
      let rec go index = function
        | [] -> Ok []
        | item :: rest -> (
            match as_string (Printf.sprintf "%s[%d]" name index) item with
            | Ok s -> (
                match go (index + 1) rest with
                | Ok parts -> Ok (s :: parts)
                | Error e -> Error e)
            | Error e -> Error e)
      in
      go 0 items
  | Message.String s -> Ok [ s ]
  | other -> type_error name "array of strings" (json_type other)

(* Dispatch one Path.<fn> call. [base] is the directory
   resolve/relative resolve from (session working directory for
   the top flavour, the flavour root for posix/win32). *)
let call flavor ~base fn arg =
  let ( let* ) = Result.bind in
  match fn with
  | "sep" -> Ok (Message.String (sep flavor))
  | "delimiter" -> Ok (Message.String (delimiter flavor))
  | "join" ->
      let* parts = as_parts "paths" arg in
      Ok (Message.String (join flavor parts))
  | "resolve" ->
      let* parts = as_parts "paths" arg in
      Ok (Message.String (resolve flavor ~base parts))
  | "normalize" ->
      let* path = as_string "path" arg in
      Ok (Message.String (normalize flavor path))
  | "isAbsolute" ->
      let* path = as_string "path" arg in
      Ok (Message.Bool (is_absolute flavor path))
  | "dirname" ->
      let* path = as_string "path" arg in
      Ok (Message.String (dirname flavor path))
  | "extname" ->
      let* path = as_string "path" arg in
      Ok (Message.String (extname flavor path))
  | "basename" -> (
      match arg with
      | Message.Array [ path; suffix ] ->
          let* path = as_string "path" path in
          let* suffix = as_string "suffix" suffix in
          Ok (Message.String (basename flavor ~suffix path))
      | _ ->
          let* path = as_string "path" arg in
          Ok (Message.String (basename flavor path)))
  | "relative" -> (
      match arg with
      | Message.Array [ from; to_ ] ->
          let* from = as_string "from" from in
          let* to_ = as_string "to" to_ in
          Ok (Message.String (relative flavor ~base from to_))
      | _ -> type_error "relative" "tuple (from, to)" (json_type arg))
  | "parse" ->
      let* path = as_string "path" arg in
      Ok (parse flavor path)
  | "format" -> (
      match arg with
      | Message.Object fields -> Ok (Message.String (format flavor fields))
      | other -> type_error "pathObject" "object" (json_type other))
  | "toNamespacedPath" | "_makeLong" ->
      let* path = as_string "path" arg in
      Ok (Message.String (to_namespaced flavor path))
  | "matchesGlob" -> (
      match arg with
      | Message.Array [ path; pattern ] ->
          let* path = as_string "path" path in
          let* pattern = as_string "pattern" pattern in
          Ok (Message.Bool (matches_glob flavor path pattern))
      | _ -> type_error "matchesGlob" "tuple (path, pattern)" (json_type arg))
  | other -> Error ("unbound value Path." ^ other)
