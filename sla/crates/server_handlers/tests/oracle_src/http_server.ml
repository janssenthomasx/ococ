(* Oracle stub for Http_server: request/response records and the
   pure helpers copied from lib/http_server.ml. *)

type request = {
  method_ : string;
  path : string;
  query : (string * string) list;
  headers : (string * string) list;
  body : string;
}

type response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

type handler =
  request -> Protocol.route -> (string * string) list -> response option

let header (request : request) name =
  List.assoc_opt (String.lowercase_ascii name) request.headers

let query_param (request : request) name = List.assoc_opt name request.query

let percent_decode s =
  let buf = Buffer.create (String.length s) in
  let hex c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> -1
  in
  let rec go i =
    if i < String.length s then
      if s.[i] = '%' && i + 2 < String.length s then begin
        let hi = hex s.[i + 1] and lo = hex s.[i + 2] in
        if hi >= 0 && lo >= 0 then begin
          Buffer.add_char buf (Char.chr ((hi * 16) + lo));
          go (i + 3)
        end
        else begin
          Buffer.add_char buf s.[i];
          go (i + 1)
        end
      end
      else if s.[i] = '+' then begin
        Buffer.add_char buf ' ';
        go (i + 1)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

let trim s =
  let len = String.length s in
  let rec start i = if i < len && (s.[i] = ' ' || s.[i] = '\t') then start (i + 1) else i in
  let rec stop i =
    if i > 0 && (s.[i - 1] = ' ' || s.[i - 1] = '\t' || s.[i - 1] = '\r')
    then stop (i - 1)
    else i
  in
  let a = start 0 and b = stop len in
  if b <= a then "" else String.sub s a (b - a)

let js_number_of_string raw =
  let text = String.trim raw in
  if text = "" then Some 0.0
  else if text = "Infinity" || text = "+Infinity" then Some infinity
  else if text = "-Infinity" then Some neg_infinity
  else
    let lower = String.lowercase_ascii text in
    let radix prefix base digits =
      if
        String.length lower > 2
        && String.sub lower 0 2 = prefix
        && String.for_all
             (fun c -> String.contains digits c)
             (String.sub lower 2 (String.length lower - 2))
      then
        let digits_text =
          String.sub lower 2 (String.length lower - 2)
        in
        Some
          (String.fold_left
             (fun acc c ->
               let digit =
                 match c with
                 | '0' .. '9' -> Char.code c - Char.code '0'
                 | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
                 | _ -> 0
               in
               (acc *. float_of_int base) +. float_of_int digit)
             0.0 digits_text)
      else if String.length lower > 2 && String.sub lower 0 2 = prefix
      then None
      else (ignore base; None)
    in
    match radix "0x" 16 "0123456789abcdef" with
    | Some _ as value -> value
    | None -> (
        match radix "0b" 2 "01" with
        | Some _ as value -> value
        | None -> (
            match radix "0o" 8 "01234567" with
            | Some _ as value -> value
            | None ->
                if
                  String.contains text '_'
                  || String.contains text 'x'
                  || String.contains text 'X'
                then None
                else
                  match float_of_string_opt text with
                  | Some value when value = value -> Some value
                  | _ -> None))

let json_response ?(status = 200) value =
  {
    status;
    headers = [ ("content-type", "application/json") ];
    body = Json.to_string value;
  }

let error_response tag message =
  let status = Option.value (Protocol.error_status tag) ~default:500 in
  json_response ~status
    (Json.Object [ ("_tag", Json.String tag); ("message", Json.String message) ])
