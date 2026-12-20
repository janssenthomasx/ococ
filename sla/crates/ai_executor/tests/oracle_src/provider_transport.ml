(* Provider_transport surface used by ai_executor, extracted verbatim *)
let header_value name headers =
  let name = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.lowercase_ascii k = name then Some (String.trim v) else None)
    headers

(* executor.ts clampRetryAfterMs: ceil, bounded to
   [0, Number.MAX_SAFE_INTEGER]. *)
let clamp_retry_after ms =
  int_of_float (min 9007199254740991. (max 0. (ceil ms)))

let month_of_name = function
  | "Jan" -> 0
  | "Feb" -> 1
  | "Mar" -> 2
  | "Apr" -> 3
  | "May" -> 4
  | "Jun" -> 5
  | "Jul" -> 6
  | "Aug" -> 7
  | "Sep" -> 8
  | "Oct" -> 9
  | "Nov" -> 10
  | "Dec" -> 11
  | _ -> -1

(* IMF-fixdate, the only HTTP-date form providers send. *)
let parse_http_date value =
  try
    let parts = String.split_on_char ' ' value in
    match List.filter (fun p -> p <> "") parts with
    | [ _weekday; day; month; year; time; _zone ] -> (
        match String.split_on_char ':' time with
        | [ h; m; s ] ->
            let tm =
              {
                Unix.tm_sec = int_of_string s;
                tm_min = int_of_string m;
                tm_hour = int_of_string h;
                tm_mday = int_of_string day;
                tm_mon = month_of_name month;
                tm_year = int_of_string year - 1900;
                tm_wday = 0;
                tm_yday = 0;
                tm_isdst = false;
              }
            in
            if tm.tm_mon < 0 then None
            else
              (* mktime is local time; correct by the local offset. *)
              let local, _ = Unix.mktime tm in
              let utc_tm = Unix.gmtime local in
              let as_utc, _ = Unix.mktime utc_tm in
              Some (local +. (local -. as_utc))
        | _ -> None)
    | _ -> None
  with _ -> None

let retry_after_ms ?(now = Unix.gettimeofday ()) headers =
  let of_millis raw =
    match float_of_string_opt raw with
    | Some ms when Float.is_finite ms -> Some (clamp_retry_after ms)
    | _ -> None
  in
  match header_value "retry-after-ms" headers with
  | Some raw -> (
      match of_millis raw with
      | Some _ as v -> v
      | None -> (
          match header_value "retry-after" headers with
          | None -> None
          | Some value -> (
              match float_of_string_opt value with
              | Some seconds when Float.is_finite seconds ->
                  Some (clamp_retry_after (seconds *. 1000.))
              | _ -> (
                  match parse_http_date value with
                  | Some date ->
                      Some (clamp_retry_after ((date -. now) *. 1000.))
                  | None -> None))))
  | None -> (
      match header_value "retry-after" headers with
      | None -> None
      | Some value -> (
          match float_of_string_opt value with
          | Some seconds when Float.is_finite seconds ->
              Some (clamp_retry_after (seconds *. 1000.))
          | _ -> (
              match parse_http_date value with
              | Some date -> Some (clamp_retry_after ((date -. now) *. 1000.))
              | None -> None)))

(* --- retry policy (errors.ts isRetryable + model-retry.ts) --- *)
let max_body_chars = 2000

(* executor.ts requestTarget: origin + pathname, so credentials,
   query and fragment never reach the message; an unparseable URL
   falls back to stripping query/fragment. *)
let request_target url =
  let strip_query u =
    let stop =
      List.fold_left
        (fun acc c ->
          match String.index_opt u c with
          | Some i -> min acc i
          | None -> acc)
        (String.length u) [ '?'; '#' ]
    in
    String.sub u 0 stop
  in
  let scheme_end =
    let rec find i =
      if i + 3 > String.length url then None
      else if String.sub url i 3 = "://" then Some i
      else find (i + 1)
    in
    find 0
  in
  match scheme_end with
  | None -> strip_query url
  | Some i ->
      let scheme = String.lowercase_ascii (String.sub url 0 i) in
      let rest =
        String.sub url (i + 3) (String.length url - i - 3)
      in
      let authority_end =
        List.fold_left
          (fun acc c ->
            match String.index_opt rest c with
            | Some j -> min acc j
            | None -> acc)
          (String.length rest) [ '/'; '?'; '#' ]
      in
      let authority = String.sub rest 0 authority_end in
      let authority =
        match String.rindex_opt authority '@' with
        | Some at ->
            String.sub authority (at + 1)
              (String.length authority - at - 1)
        | None -> authority
      in
      if authority = "" then strip_query url
      else
        let path =
          if authority_end < String.length rest && rest.[authority_end] = '/'
          then
            strip_query
              (String.sub rest authority_end
                 (String.length rest - authority_end))
          else "/"
        in
        scheme ^ "://" ^ authority ^ path

(* JS string length/slice count UTF-16 code units. *)
let utf16_length text =
  let length = String.length text in
  let rec loop i units =
    if i >= length then units
    else
      let byte = Char.code text.[i] in
      if byte < 0x80 then loop (i + 1) (units + 1)
      else if byte < 0xe0 then loop (i + 2) (units + 1)
      else if byte < 0xf0 then loop (i + 3) (units + 1)
      else loop (i + 4) (units + 2)
  in
  loop 0 0

let utf16_slice text max_units =
  let length = String.length text in
  let rec loop i units =
    if i >= length then text
    else
      let byte = Char.code text.[i] in
      let width, cost =
        if byte < 0x80 then (1, 1)
        else if byte < 0xe0 then (2, 1)
        else if byte < 0xf0 then (3, 1)
        else (4, 2)
      in
      if units + cost > max_units then String.sub text 0 i
      else loop (i + width) (units + cost)
  in
  loop 0 0

let provider_message ?(method_ = "POST") ~url ~status body =
  let fallback = Printf.sprintf "Provider request failed with HTTP %d" status in
  let text = String.trim body in
  (* provider-error.ts providerErrorMessage: every common envelope
     layout in priority order, blank messages skipped. *)
  match Provider_error.provider_error_message text with
  | Some message -> message
  | None ->
      let lower = String.lowercase_ascii text in
      let starts prefix =
        String.length lower >= String.length prefix
        && String.sub lower 0 (String.length prefix) = prefix
      in
      if text = "" || starts "<!doctype" || starts "<html" then
        if url = "" then fallback
        else
          Printf.sprintf "%s (%s %s)" fallback method_
            (request_target url)
      else if utf16_length text > max_body_chars then
        Printf.sprintf "%s: %s…" fallback
          (utf16_slice text max_body_chars)
      else Printf.sprintf "%s: %s" fallback text
