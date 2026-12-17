(* tool-output.ts: bounded tool results. Text parts join with a
   line break unless the text before already ends in one; over the
   line/byte limits the preview is cut once at whichever limit
   comes first and the full text is retained under
   <data>/tool-output/tool_<identifier> for 7 days. *)

let max_lines = 2_000
let max_bytes = 50 * 1024
let retention_days = 7
let directory_name = "tool-output"

(* Identifier.create(false, timestamp): 6 time bytes hex + 14
   random base62 chars (schema/identifier.ts). *)
let last_timestamp = ref 0
let counter = ref 0
let identifier_mutex = Mutex.create ()

let rec identifier_create ?timestamp () =
  Mutex.lock identifier_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock identifier_mutex)
    (fun () -> identifier_create_locked ?timestamp ())

and identifier_create_locked ?timestamp () =
  let timestamp =
    match timestamp with
    | Some value -> value
    | None -> int_of_float (Unix.gettimeofday () *. 1000.)
  in
  if timestamp <> !last_timestamp then begin
    last_timestamp := timestamp;
    counter := 0
  end;
  incr counter;
  let current = Int64.(add (mul (of_int timestamp) 0x1000L) (of_int !counter)) in
  let time =
    List.init 6 (fun index ->
        let byte =
          Int64.(to_int (logand (shift_right_logical current (40 - (8 * index))) 0xffL))
        in
        Printf.sprintf "%02x" byte)
    |> String.concat ""
  in
  let chars = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz" in
  let random =
    String.init 14 (fun _ -> chars.[Random.int 256 mod 62])
  in
  time ^ random

let file_name ?timestamp () = "tool_" ^ identifier_create ?timestamp ()

type content = Text of string | File of Json.t

type result = { content : content list; metadata : (string * Json.t) list }

type limits = { mutable max_lines : int; mutable max_bytes : int }

type t = {
  directory : string;
  limits : limits;
  mutable transforms : (limits -> unit) list;
  wake : unit -> unit;
}

let create ~data ?(wake = fun () -> ()) () =
  {
    directory = Filename.concat data directory_name;
    limits = { max_lines; max_bytes };
    transforms = [];
    wake;
  }

(* State.transform/reload: editors replay over the initial limits. *)
let reload t =
  t.limits.max_lines <- max_lines;
  t.limits.max_bytes <- max_bytes;
  List.iter (fun editor -> editor t.limits) t.transforms

let transform t editor =
  t.transforms <- t.transforms @ [ editor ];
  reload t

let configure ?max_lines ?max_bytes limits =
  Option.iter (fun value -> limits.max_lines <- value) max_lines;
  Option.iter (fun value -> limits.max_bytes <- value) max_bytes

(* How many lines [text] has, not counting an empty one after a
   final line break. *)
let count_lines text =
  if text = "" then 0
  else
    let count = ref 1 in
    let n = String.length text in
    for i = 0 to n - 2 do
      if text.[i] = '\n' then incr count
    done;
    !count

(* Where the line after the first [count] lines starts. *)
let after_lines text count =
  let n = String.length text in
  let rec go index line =
    if line >= count then index
    else
      match String.index_from_opt text index '\n' with
      | None -> n
      | Some next -> go (next + 1) (line + 1)
  in
  go 0 0

(* The longest start of [text] fitting [budget] UTF-8 bytes without
   splitting a character or grapheme (byteBoundary). *)
let byte_boundary text budget =
  let budget = max 0 budget in
  let n = String.length text in
  if budget >= n then n
  else
    (* Back off continuation bytes to a code point boundary. *)
    let rec boundary i =
      if i <= 0 then 0
      else if Char.code text.[i] land 0xC0 = 0x80 then boundary (i - 1)
      else i
    in
    let index = boundary budget in
    if index = 0 then 0
    else
      let before = Char.code text.[index - 1] in
      let after = Char.code text.[index] in
      if before < 0x80 && after < 0x80 then
        if before = 13 && after = 10 then index - 1 else index
      else
        (* Back off to the start of the grapheme the cut is in,
           segmenting from the start of the line with one code
           point past the cut as context. *)
        let line_start =
          match String.rindex_from_opt text (index - 1) '\n' with
          | Some i -> i + 1
          | None -> 0
        in
        let slice_end = min n (index + 2) in
        (* index+2 may split a code point; extend to its end. *)
        let rec extend i =
          if i < n && Char.code text.[i] land 0xC0 = 0x80 then extend (i + 1)
          else i
        in
        let slice =
          String.sub text line_start (extend slice_end - line_start)
        in
        let offset = index - line_start in
        let rec find pos = function
          | [] -> offset
          | grapheme :: rest ->
              let len = String.length grapheme in
              if offset < pos + len then pos else find (pos + len) rest
        in
        line_start + find 0 (Tui_util.graphemes slice)

let ensure_dir path =
  let rec go dir =
    if dir = "" || dir = "." || Sys.file_exists dir then ()
    else begin
      go (Filename.dirname dir);
      try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go path

let write_file path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let truncate t result =
  (* Only an already-truncated result is exempt: a tool-supplied
     truncated:false must not bypass the global bound. *)
  if List.assoc_opt "truncated" result.metadata = Some (Json.Bool true)
  then result
  else
    let result =
      {
        result with
        metadata =
          List.filter (fun (key, _) -> key <> "truncated") result.metadata;
      }
    in
    let text =
      List.fold_left
        (fun joined item ->
          match item with
          | File _ -> joined
          | Text text ->
              if joined = "" || joined.[String.length joined - 1] = '\n'
              then joined ^ text
              else joined ^ "\n" ^ text)
        "" result.content
    in
    let limits = t.limits in
    let total_lines = count_lines text in
    if total_lines <= limits.max_lines && String.length text <= limits.max_bytes
    then
      {
        result with
        metadata = result.metadata @ [ ("truncated", Json.Bool false) ];
      }
    else
      let end_ =
        min (after_lines text limits.max_lines)
          (byte_boundary text limits.max_bytes)
      in
      let shown =
        let stop =
          if end_ >= 2 && String.sub text (end_ - 2) 2 = "\r\n" then end_ - 2
          else if end_ >= 1 && text.[end_ - 1] = '\n' then end_ - 1
          else end_
        in
        String.sub text 0 stop
      in
      let file = Filename.concat t.directory (file_name ()) in
      let failure =
        try
          ensure_dir t.directory;
          write_file file text;
          t.wake ();
          None
        with error ->
          Some
            (match error with
            | Unix.Unix_error (code, _, _) -> Unix.error_message code
            | Sys_error message -> (
                match String.index_opt message '\n' with
                | Some i -> String.sub message 0 i
                | None -> message)
            | _ -> Printexc.to_string error)
      in
      let shown_lines = count_lines (String.sub text 0 end_) in
      let last_line_cut =
        shown_lines > 0
        && String.length shown < String.length text
        && text.[String.length shown] <> '\n'
        && not
             (String.length text - String.length shown >= 2
             && String.sub text (String.length shown) 2 = "\r\n")
      in
      let range =
        if shown_lines = 0 then "0 lines"
        else Printf.sprintf "lines 1-%d" shown_lines
      in
      let marker =
        Printf.sprintf "[showing %s of %d%s; %s]" range total_lines
          (if last_line_cut then " (last line cut)" else "")
          (match failure with
          | None -> "full output saved to " ^ file
          | Some message -> "full output could not be saved: " ^ message)
      in
      let remaining = ref (String.length shown) in
      let separator = ref false in
      let marked = ref false in
      let bounded = ref [] in
      List.iter
        (fun item ->
          match item with
          | File _ -> bounded := item :: !bounded
          | Text text ->
              if !separator && !remaining > 0 then decr remaining;
              separator := text <> "" && text.[String.length text - 1] <> '\n';
              if (not !marked) && !remaining >= String.length text then begin
                bounded := item :: !bounded;
                remaining := !remaining - String.length text
              end
              else begin
                if !remaining > 0 then
                  bounded :=
                    Text (String.sub text 0 !remaining) :: !bounded;
                if not !marked then bounded := Text marker :: !bounded;
                remaining := 0;
                marked := true
              end)
        result.content;
      if not !marked then bounded := Text marker :: !bounded;
      {
        content = List.rev !bounded;
        metadata =
          result.metadata
          @ [ ("truncated", Json.Bool true) ]
          @ (match failure with
            | None -> [ ("outputPath", Json.String file) ]
            | Some _ -> []);
      }

let save t bytes extension =
  let file = Filename.concat t.directory (file_name () ^ extension) in
  ensure_dir t.directory;
  write_file file bytes;
  t.wake ();
  file

let is_tool_output name =
  String.length name >= 17
  && String.sub name 0 5 = "tool_"
  &&
  let rec hex i =
    i >= 17
    ||
    (match name.[i] with
    | '0' .. '9' | 'a' .. 'f' -> hex (i + 1)
    | _ -> false)
  in
  hex 5

(* FileRetention.cleanup over retained outputs older than 7 days;
   returns how many retained files remain. *)
let cleanup ?(now = Unix.gettimeofday ()) t =
  let entries =
    try Sys.readdir t.directory |> Array.to_list with Sys_error _ -> []
  in
  let retained = List.filter is_tool_output entries in
  List.iter
    (fun entry ->
      let path = Filename.concat t.directory entry in
      try
        let stat = Unix.stat path in
        if now -. stat.Unix.st_mtime > float_of_int retention_days *. 86400.
        then Sys.remove path
      with Unix.Unix_error _ | Sys_error _ -> ())
    retained;
  (try Sys.readdir t.directory |> Array.to_list with Sys_error _ -> [])
  |> List.filter is_tool_output |> List.length
