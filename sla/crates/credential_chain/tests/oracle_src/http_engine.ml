(* Scripted stub of lib/http_engine.ml's request seam: the
   differential oracle records the exact request shape
   (method/url/headers/body/redirects/curl argv) and pops
   scripted collected responses. Only the surface
   credential_chain.ml uses is modeled. *)

type collected = {
  raw : string;
  stderr : string;
  status : Unix.process_status;
  timed_out : bool;
  too_large : bool;
  engine : string;
}

let queue : (collected, string) result list ref = ref []
let log : string list ref = ref []

let reset () =
  queue := [];
  log := []

let push item = queue := !queue @ [ item ]

(* Canonical escaping, mirrored in credential_chain.sla
   (cc_esc) and both harnesses. *)
let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code < 32 || code > 126 || c = '|' || c = ';' || c = '['
              || c = ']' || c = '='
      then Printf.bprintf buf "\\x%02x" code
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let request ?curl_path ?stdin_text ?deadline ?cap ~method_ ~url ~headers
    ~body ~redirects ~curl_argv () =
  ignore curl_path;
  ignore stdin_text;
  ignore deadline;
  ignore cap;
  let argv = curl_argv "CONFIG" in
  let headers_text =
    "["
    ^ String.concat ";"
        (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) headers)
    ^ "]"
  in
  let body_text = match body with Some b -> esc b | None -> "-" in
  let curl_text =
    "[" ^ String.concat ";" (List.map esc argv) ^ "]"
  in
  log :=
    !log
    @ [
        Printf.sprintf
          "http meth=%s url=%s headers=%s body=%s redirects=%d curl=%s"
          (esc method_) (esc url) headers_text body_text redirects
          curl_text;
      ];
  match !queue with
  | [] -> Error ""
  | item :: rest ->
      queue := rest;
      item
