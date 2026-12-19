(* par99 serve long tail, differential vs original v2.5.1
   (fresh HOME, dual serve):
   - path normalization: percent-encoded first segment is not
     an API path, %3F/%23 stay encoded, fragment dropped,
     dot-segment resolution decides web-vs-API;
   - schema wording: Provider.ID, ses/msg_ prefix brands;
   - Info.model variant:"default" is original behavior too
     (verified live, no change). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par99: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let request path =
  {
    Http_server.method_ = "GET";
    path;
    query = [];
    headers = [];
    body = "";
  }

let () =
  (* percent_decode_path *)
  check "encoded api first segment stays raw"
    (Http_server.percent_decode_path "/%61pi/info" = "/%61pi/info");
  check "encoded api alone stays raw"
    (Http_server.percent_decode_path "/%61pi" = "/%61pi");
  check "double slash encoded api decodes"
    (Http_server.percent_decode_path "//%61pi/info" = "//api/info");
  check "later segment decodes"
    (Http_server.percent_decode_path "/api/%69nfo" = "/api/info");
  check "%3F stays encoded"
    (Http_server.percent_decode_path "/api/info%3Fx=1" = "/api/info%3Fx=1");
  check "%23 stays encoded"
    (Http_server.percent_decode_path "/api/info%23x" = "/api/info%23x");
  check "%2F stays encoded"
    (Http_server.percent_decode_path "/api/info%2F" = "/api/info%2F");
  (* split_target fragment *)
  check "fragment dropped"
    (fst (Http_server.split_target "/api/info#frag") = "/api/info");
  check "fragment after query dropped"
    (Http_server.split_target "/api/info?x=1#frag"
     = ("/api/info", [ ("x", "1") ]));
  (* web-vs-API dot-segment decision: None = API (plain 404),
     Some = web shell *)
  check "/./api/info is API"
    (Http_server.web_ui_response (request "/./api/info") = None);
  check "/x/../api/info is API"
    (Http_server.web_ui_response (request "/x/../api/info") = None);
  check "/api/../info is web"
    (Http_server.web_ui_response (request "/api/../info") <> None);
  check "/%61pi/info is web"
    (Http_server.web_ui_response
       (request (Http_server.percent_decode_path "/%61pi/info"))
     <> None);
  check "/api/info is API"
    (Http_server.web_ui_response (request "/api/info") = None);
  (* schema wording via pv_validate *)
  let payload_request body =
    {
      Http_server.method_ = "POST";
      path = "/api/session";
      query = [];
      headers = [ ("content-type", "application/json") ];
      body;
    }
  in
  let body_of = function
    | Some response -> response.Http_server.body
    | None -> ""
  in
  check "providerID wording"
    (contains
       (body_of
          (Server_handlers.pv_validate "session.create"
             (payload_request
                {|{"model":{"providerID":123,"id":"x"}}|})))
       "Expected Provider.ID");
  check "id ses prefix"
    (contains
       (body_of
          (Server_handlers.pv_validate "session.create"
             (payload_request {|{"id":"bad"}|})))
       {|Expected a string starting with \"ses\"|});
  check "parentID ses prefix"
    (contains
       (body_of
          (Server_handlers.pv_validate "session.create"
             (payload_request {|{"parentID":"bad"}|})))
       {|at [\"parentID\"]|});
  check "ses_ alone passes"
    (Server_handlers.pv_validate "session.create"
       (payload_request {|{"id":"ses_"}|})
     = None);
  check "fork before msg_ prefix"
    (contains
       (body_of
          (Server_handlers.pv_validate "session.fork"
             (payload_request {|{"before":"bad"}|})))
       {|Expected a string starting with \"msg_\"|});
  check "prompt id msg_ prefix"
    (contains
       (body_of
          (Server_handlers.pv_validate "session.prompt"
             (payload_request {|{"id":"bad","text":"hi"}|})))
       {|Expected a string starting with \"msg_\"|});
  print_endline "par99 ok"
