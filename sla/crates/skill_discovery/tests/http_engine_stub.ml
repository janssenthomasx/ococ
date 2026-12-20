(* Verbatim-surface stub of lib/http_engine.ml: only the
   definitions lib/skill_discovery.ml touches. exit_code and
   split_head are copied verbatim; request is scripted by the
   oracle (per-URL outcome sequences), recording every call
   (method, url, headers, body, redirects, and the curl argv
   built for the fixed config path "CFG"). The collected
   record carries the fields skill_discovery reads (raw,
   status); engine is a placeholder int. The differential
   oracle compiles this as module Http_engine. *)

type collected = {
  raw : string;
  stderr : string;
  status : Unix.process_status;
  timed_out : bool;
  too_large : bool;
  engine : int;
}

type call = {
  method_ : string;
  url : string;
  headers : (string * string) list;
  body : string option;
  redirects : int;
  argv : string list;
}

let script : (string * (collected, string) result list ref) list ref = ref []
let calls : (call * (collected, string) result) list ref = ref []

let reset () =
  script := [];
  calls := []

let set_script entries =
  script :=
    List.map (fun (url, outcomes) -> (url, ref outcomes)) entries

let request ?curl_path ?stdin_text ?deadline ?cap ~method_ ~url ~headers
    ~body ~redirects ~curl_argv () =
  ignore (curl_path, stdin_text, deadline, cap);
  let outcome =
    match List.assoc_opt url !script with
    | Some queue -> (
        match !queue with
        | [] -> Error ("unscripted url: " ^ url)
        | outcome :: rest ->
            queue := rest;
            outcome)
    | None -> Error ("unscripted url: " ^ url)
  in
  calls :=
    !calls
    @ [ ( { method_; url; headers; body; redirects; argv = curl_argv "CFG" },
          outcome ) ];
  outcome

let exit_code status =
  match status with
  | Unix.WEXITED code -> code
  | Unix.WSIGNALED signal -> 128 + signal
  | Unix.WSTOPPED signal -> 128 + signal

(* Split a curl -i shaped response into (status, headers, body),
   skipping interim 1xx and proxy CONNECT header blocks. For
   callers that only need status/body; sites with their own
   header semantics keep their parsers. *)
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

