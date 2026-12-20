(* Oracle face for lib/service.ml: only the surface lib/machine.ml
   uses (endpoint, auth_headers, split_url, is_loopback), copied
   verbatim from lib/service.ml so the oracle runs the real pure
   semantics. *)

let starts_with prefix s =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

let ends_with suffix s =
  let n = String.length suffix and m = String.length s in
  m >= n && String.sub s (m - n) n = suffix

let base64_encode s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < String.length s then
           alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < String.length s then alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

type endpoint = { url : string; password : string option }

let auth_headers endpoint =
  match endpoint.password with
  | None -> []
  | Some password ->
      [ ("authorization", "Basic " ^ base64_encode ("opencode:" ^ password)) ]

let is_loopback hostname =
  let normalized =
    if ends_with "." hostname then
      String.sub hostname 0 (String.length hostname - 1)
    else hostname
  in
  normalized = "localhost"
  || ends_with ".localhost" normalized
  || normalized = "::1" || normalized = "[::1]"
  || starts_with "127." normalized

let split_url value =
  match String.index_opt value ':' with
  | Some i when starts_with "://" (String.sub value i (min 3 (String.length value - i))) ->
      let scheme = String.sub value 0 i in
      let rest = String.sub value (i + 3) (String.length value - i - 3) in
      let authority, tail =
        let rec find j =
          if j >= String.length rest then (rest, "")
          else if rest.[j] = '/' || rest.[j] = '?' || rest.[j] = '#' then
            (String.sub rest 0 j, String.sub rest j (String.length rest - j))
          else find (j + 1)
        in
        find 0
      in
      Some (scheme, authority, tail)
  | _ -> None
