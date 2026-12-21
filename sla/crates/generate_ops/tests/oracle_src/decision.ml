(* Decision face: types verbatim from lib/decision.ml;
   generate is scripted -- it logs the model/parts/questions
   it was handed, drives the caller's send closure through
   the scripted (url, body) calls, then answers the scripted
   result. The protocol body shaping itself is the decision
   crate's surface, not generate_ops'. *)
type error = { tag : string; message : string }
let invalid_request message = { tag = "InvalidRequest"; message }
let invalid_output message = { tag = "InvalidOutput"; message }
type media = {
  kind : string;
  media_type : string;
  base64 : string option;
  url : string option;
  ref_provider : string option;
  ref_id : string option;
}
type part =
  | Text of string
  | Json_part of Json.t
  | Media_part of { media : media; filename : string option }
type model = {
  provider : string;
  api : string;
  model_id : string;
  base_url : string;
  metadata_key : string;
  media_input : string option;
}
type response = {
  answers : Json.t list;
  usage : Json.t option;
  native : Json.t option;
}
type script = {
  calls : (string * Json.t) list;
  result : (response, error) result;
}
let queue : script list ref = ref []
let render_part = function
  | Text text -> "text:" ^ Host_log.escape text
  | Json_part json -> "json:" ^ Json.to_string json
  | Media_part { media; filename } ->
      Printf.sprintf "media:%s:%s:b64=%s:url=%s:file=%s" media.kind
        media.media_type (Host_log.opt media.base64) (Host_log.opt media.url)
        (Host_log.opt filename)
let generate ~send model ~native ~http_body ~query parts questions =
  Host_log.add
    (Printf.sprintf
       "decision generate provider=%s api=%s model=%s base=%s meta=%s media_input=%s native=%s http_body=%s query=[%s] parts=[%s] questions=%s"
       model.provider model.api model.model_id model.base_url
       model.metadata_key (Host_log.opt model.media_input)
       (match native with None -> "-" | Some j -> Json.to_string j)
       (match http_body with None -> "-" | Some j -> Json.to_string j)
       (Host_log.pairs query)
       (String.concat ";" (List.map render_part parts))
       (Json.to_string (Json.Array questions)));
  match !queue with
  | [] -> Error (invalid_request "decision not scripted")
  | script :: rest ->
      queue := rest;
      List.iter
        (fun (url, body) ->
          match send url body with
          | Ok json ->
              Host_log.add ("decision send ok " ^ Json.to_string json)
          | Error e ->
              Host_log.add
                (Printf.sprintf "decision send err tag=%s message=%s" e.tag
                   e.message))
        script.calls;
      script.result
