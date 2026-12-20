(* Sqrequest stub: mode/find scripted; resolve, frame codec and
   parse_response_frame verbatim from lib/sqrequest.ml. *)
type mode = Auto | Sqrequest_only | Curl_only
type engine = Sqrequest of string | Curl

let mode_ref : mode ref = ref Auto
let find_ref : string option ref = ref None
let missing_ref = ref "sqrequest not found"

let mode () = !mode_ref
let find () = !find_ref
let missing_message () = !missing_ref

let last_engine : engine option ref = ref None

let engine_name = function
  | Sqrequest _ -> "sqrequest"
  | Curl -> "curl"

let resolve ~curl_path =
  let engine =
    if curl_path <> "curl" then Curl
    else
      match mode () with
      | Curl_only -> Curl
      | Sqrequest_only -> (
          match find () with
          | Some path -> Sqrequest path
          | None -> Sqrequest "sqrequest")
      | Auto -> (
          match find () with Some path -> Sqrequest path | None -> Curl)
  in
  last_engine := Some engine;
  (if Debug_log.enabled () then
     Debug_log.logf "transport selected=%s mode=%s curl_path=%s%s"
       (engine_name engine)
       (match mode () with
        | Auto -> "auto"
        | Sqrequest_only -> "sqrequest"
        | Curl_only -> "curl")
       curl_path
       (match engine with
        | Sqrequest path -> " sqrequest=" ^ path
        | Curl ->
            if curl_path <> "curl" then " reason=custom curl_path pins curl"
            else if mode () = Curl_only then
              " reason=OPENCODE_TRANSPORT=curl"
            else " reason=sqrequest not found, curl fallback"));
  engine

let json_escape value =
  let buf = Buffer.create (String.length value + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    value;
  Buffer.contents buf

let headers_json headers =
  headers
  |> List.filter (fun (_, value) -> value <> "")
  |> List.map (fun (name, value) ->
         Printf.sprintf "\"%s\":\"%s\"" (json_escape name)
           (json_escape value))
  |> String.concat ","

let request_frame ~id ~url ~method_ ~headers ~body =
  Printf.sprintf
    "{\"id\":%d,\"url\":\"%s\",\"method\":\"%s\",\"headers\":{%s},\
     \"body_len\":%d}\n%s"
    id (json_escape url) (json_escape method_) (headers_json headers)
    (String.length body) body

let cancel_frame ~id = Printf.sprintf "{\"id\":%d,\"cancel\":true}\n" id

type response_frame =
  | Head of { id : int; status : int; headers : (string * string) list }
  | Chunk of { id : int; len : int }
  | End of { id : int }
  | Error_frame of { id : int; message : string; code : string option }

let parse_response_frame line =
  match Json.parse line with
  | Ok (Json.Object fields) -> (
      let int_field name =
        match List.assoc_opt name fields with
        | Some (Json.Number n) -> (
            match int_of_string_opt n with Some i -> i | None -> 0)
        | _ -> 0
      in
      let string_field name =
        match List.assoc_opt name fields with
        | Some (Json.String s) -> Some s
        | _ -> None
      in
      let id = int_field "id" in
      match string_field "type" with
      | Some "head" ->
          let headers =
            match List.assoc_opt "headers" fields with
            | Some (Json.Array pairs) ->
                List.filter_map
                  (function
                    | Json.Array [ Json.String name; Json.String value ] ->
                        Some (name, value)
                    | _ -> None)
                  pairs
            | Some (Json.Object pairs) ->
                List.filter_map
                  (function
                    | name, Json.String value -> Some (name, value)
                    | _ -> None)
                  pairs
            | _ -> []
          in
          Some (Head { id; status = int_field "status"; headers })
      | Some "chunk" -> Some (Chunk { id; len = int_field "len" })
      | Some "end" -> Some (End { id })
      | Some "error" ->
          Some
            (Error_frame
               {
                 id;
                 message =
                   Option.value (string_field "message") ~default:"";
                 code = string_field "code";
               })
      | _ -> None)
  | _ -> None
