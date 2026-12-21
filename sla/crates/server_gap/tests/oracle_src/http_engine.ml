(* Face: Http_engine scripted transport. *)
type collected = { raw : string; stderr : string; status : Unix.process_status; timed_out : bool; too_large : bool; engine : Sqrequest.engine }
let scripted : (string, collected) Hashtbl.t = Hashtbl.create 16
let set_scripted url collected = Hashtbl.replace scripted url collected
let request ?curl_path:_ ?stdin_text:_ ?deadline:_ ?cap:_ ~method_:_ ~url ~headers:_ ~body:_ ~redirects:_ ~curl_argv:_ () =
  match Hashtbl.find_opt scripted url with
  | Some collected -> Ok collected
  | None -> Error "network disabled in scripted face"
let exit_code status =
  match status with
  | Unix.WEXITED code -> code
  | Unix.WSIGNALED signal -> 128 + signal
  | Unix.WSTOPPED signal -> 128 + signal
let split_head raw =
  let find_sub needle =
    let n = String.length raw and m = String.length needle in
    let rec go i = if i + m > n then None else if String.sub raw i m = needle then Some i else go (i + 1) in go 0 in
  let header_end, sep_len =
    match find_sub "\r\n\r\n" with Some i -> (Some i, 4) | None -> (match find_sub "\n\n" with Some i -> (Some i, 2) | None -> (None, 0)) in
  match header_end with
  | None -> None
  | Some e ->
      let head = String.sub raw 0 e in
      let body = String.sub raw (e + sep_len) (String.length raw - e - sep_len) in
      let lines = String.split_on_char '\n' head |> List.map String.trim in
      (match lines with
       | first :: rest ->
           let parts = String.split_on_char ' ' first in
           let status = match parts with _ :: code :: _ -> Option.value (int_of_string_opt code) ~default:0 | _ -> 0 in
           let headers = List.filter_map (fun line -> match String.index_opt line ':' with Some i -> Some (String.lowercase_ascii (String.trim (String.sub line 0 i)), String.trim (String.sub line (i + 1) (String.length line - i - 1))) | None -> None) rest in
           Some (status, headers, body)
       | [] -> None)
