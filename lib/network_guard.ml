(* Test harness network guard (core/test/lib/effect.ts
   refuseNetwork): non-loopback requests are refused with a
   recorded violation; loopback passes to the real fetch. *)

let loopback_hosts = [ "localhost"; "127.0.0.1"; "::1" ]

let hostname_of_url url =
  let strip_scheme =
    match String.index_opt url ':' with
    | Some i
      when i + 2 < String.length url
           && String.sub url (i + 1) 2 = "//" ->
        String.sub url (i + 3) (String.length url - i - 3)
    | _ -> url
  in
  let authority =
    match String.index_opt strip_scheme '/' with
    | Some i -> String.sub strip_scheme 0 i
    | None -> strip_scheme
  in
  let authority =
    match String.rindex_opt authority '@' with
    | Some i ->
        String.sub authority (i + 1) (String.length authority - i - 1)
    | None -> authority
  in
  if String.length authority > 0 && authority.[0] = '[' then
    match String.index_opt authority ']' with
    | Some i -> String.sub authority 1 (i - 1)
    | None -> authority
  else
    match String.index_opt authority ':' with
    | Some i -> String.sub authority 0 i
    | None -> authority

let is_loopback_url url = List.mem (hostname_of_url url) loopback_hosts

(* [fetch] is the real transport; refused requests never reach it
   and append their violation message. *)
let refuse_network ~violations ~fetch ~method_ url =
  if is_loopback_url url then fetch ~method_ url
  else begin
    let message =
      Printf.sprintf
        "test attempted network request: %s %s \xe2\x80\x94 provide an \
         explicit HttpClient or disable the fetch"
        method_ url
    in
    violations := !violations @ [ message ];
    Error message
  end
