(* Mirror stub for lib/image_resize.ml surface
   lib/tool_loop.ml uses: scripted by byte content
   ("BAD" decodes badly, "BIG" exceeds size limits,
   "UNAVAIL" has no resizer, anything else normalizes
   to itself with a "-norm" suffix). omitted_note
   wording is verbatim. *)

type limits = {
  auto_resize : bool;
  max_width : int;
  max_height : int;
  max_base64_bytes : int;
}

let default_limits =
  {
    auto_resize = true;
    max_width = 2_000;
    max_height = 2_000;
    max_base64_bytes = 5 * 1024 * 1024;
  }

type size_error = {
  resource : string;
  width : int;
  height : int;
  bytes : int;
  max_width : int;
  max_height : int;
  max_bytes : int;
}

type error =
  | Resizer_unavailable
  | Decode_error of string
  | Size_error of size_error

let normalize_bytes ~limits:_ ~resource ~mime bytes =
  if bytes = "BAD" then Error (Decode_error resource)
  else if bytes = "UNAVAIL" then Error Resizer_unavailable
  else if bytes = "BIG" then
    Error
      (Size_error
         {
           resource;
           width = 4000;
           height = 3000;
           bytes = 9999999;
           max_width = 2000;
           max_height = 2000;
           max_bytes = 5242880;
         })
  else Ok (mime, bytes ^ "-norm")

let omitted_note ~count = function
  | Decode_error _ ->
      Printf.sprintf "[%d image%s omitted: could not be decoded.]" count
        (if count = 1 then "" else "s")
  | Size_error _ ->
      Printf.sprintf
        "[%d image%s omitted: could not be resized below the image size \
         limit.]"
        count
        (if count = 1 then "" else "s")
  | Resizer_unavailable -> ""
