(* Batch23 cli9: payload field wording, plugin inventory env
   merge, error status/retryAfterMs passthrough. *)

open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %S got %S" name expected actual)

let () =
  (* error normalization keeps status/retryAfterMs *)
  let e =
    Message.normalize_error
      { Message.type_ = "rate-limit"; message = "slow down";
        status = Some 429; retryAfterMs = Some 7000 }
  in
  assert_eq "normalize type" "provider.rate-limit" e.Message.type_;
  assert (e.Message.status = Some 429);
  assert (e.Message.retryAfterMs = Some 7000);
  let e2 =
    Message.normalize_error
      { Message.type_ = "provider.auth"; message = "no";
        status = Some 401; retryAfterMs = None }
  in
  assert_eq "normalize passthrough" "provider.auth" e2.Message.type_;
  assert (e2.Message.retryAfterMs = None);
  (* Retry-After parsing: retry-after-ms wins, seconds, clamp *)
  let ra headers = Provider_transport.retry_after_ms headers in
  assert (ra [ ("retry-after", "7") ] = Some 7000);
  assert (ra [ ("retry-after-ms", "250"); ("retry-after", "7") ] = Some 250);
  assert (ra [ ("retry-after", "999999") ] <> None);
  assert (ra [] = None);
  (* payload wording via handler dispatch *)
  let ctx = Server_handlers.make_context (Session_store.create_store ()) in
  let req meth path body : Http_server.request =
    { Http_server.method_ = meth; path; query = []; headers = []; body }
  in
  let body_of resp = resp.Http_server.body in
  let contains hay needle =
    let n = String.length hay and m = String.length needle in
    let rec go i = i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
    go 0
  in
  (match Protocol.match_route ~method_:"POST" ~path:"/api/session" with
   | None -> failwith "session route missing"
   | Some (route, params) ->
       let resp =
         Server_handlers.handler ctx
           (req "POST" "/api/session" {|{"title":1}|}) route params
       in
       let body = body_of (Option.get resp) in
       if not (contains body "Expected string | null") then
         failwith ("payload title wording: " ^ body);
       if not (contains body {|at [\"title\"]|}) then
         failwith ("payload title path: " ^ body));
  print_endline "test_cli9 ok"
