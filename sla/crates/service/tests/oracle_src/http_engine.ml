(* Scripted Http_engine stub: request pops the Host https
   queue; split_head is copied verbatim from lib/http_engine.ml. *)

type collected = { raw : string }

let request ?curl_path:_ ?stdin_text:_ ?deadline ?cap:_ ~method_ ~url ~headers ~body:_
    ~redirects:_ ~curl_argv () =
  let argv = curl_argv () in
  let deadline_in_ms =
    match deadline with
    | Some d -> Host.ms_of_float (d -. Host.gettimeofday ())
    | None -> -1
  in
  match Host.https_request method_ url headers argv deadline_in_ms with
  | Ok raw -> Ok { raw }
  | Error msg -> Error msg

let split_head raw =
  let rec find_header_end i =
    if i + 4 <= String.length raw && String.sub raw i 4 = "\r\n\r\n" then
      Some (i, 4)
    else if i + 2 <= String.length raw && String.sub raw i 2 = "\n\n" then
      Some (i, 2)
    else if i < String.length raw then find_header_end (i + 1)
    else None
  in
  let rec go raw =
    match find_header_end 0 with
    | None -> None
    | Some (index, sep) ->
        let head = String.sub raw 0 index in
        let body =
          String.sub raw (index + sep) (String.length raw - index - sep)
        in
        let lines =
          head |> String.split_on_char '\n' |> List.map String.trim
        in
        (match lines with
         | status_line :: header_lines -> (
             match String.split_on_char ' ' status_line with
             | _ :: code :: _ -> (
                 match int_of_string_opt code with
                 | Some code when code >= 100 && code < 200 -> go body
                 | Some 200
                   when String.lowercase_ascii status_line
                        |> fun s ->
                        let needle = "connection established" in
                        let rec contains i =
                          i + String.length needle <= String.length s
                          && (String.sub s i (String.length needle) = needle
                              || contains (i + 1))
                        in
                        contains 0 ->
                     go body
                 | Some code ->
                     let headers =
                       List.filter_map
                         (fun line ->
                           match String.index_opt line ':' with
                           | Some i ->
                               Some
                                 ( String.lowercase_ascii
                                     (String.trim (String.sub line 0 i)),
                                   String.trim
                                     (String.sub line (i + 1)
                                        (String.length line - i - 1)) )
                           | None -> None)
                         header_lines
                     in
                     Some (code, headers, body)
                 | None -> None)
             | _ -> None)
         | [] -> None)
  in
  go raw
