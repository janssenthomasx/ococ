(* Per-request transport fields (opencode packages/ai
   test/request-transport.test.ts and the http option merging in
   src/route/client.ts, read as text only): a call that brings its
   own fetch sends through it, never the client's HTTP client; call
   headers win over provider headers; call query lands on the URL. *)

type fetch_choice = Call_fetch | Client_fetch

let choose_fetch ~call_fetch =
  if call_fetch then Call_fetch else Client_fetch

(* Headers merge per key, later (call) wins; key comparison is
   case-insensitive like HTTP, the winning spelling is kept. *)
let merge_headers base overlay =
  let lower = String.lowercase_ascii in
  let kept =
    List.filter
      (fun (key, _) ->
        not (List.exists (fun (k, _) -> lower k = lower key) overlay))
      base
  in
  kept @ overlay

let header headers name =
  let lower = String.lowercase_ascii in
  List.find_map
    (fun (key, value) -> if lower key = lower name then Some value else None)
    headers

(* Endpoint render with call query (route/endpoint.ts applyQuery). *)
let render_url ~base_url ~path ~query =
  Ai_core.endpoint_render ~base_url ~path ~query ()
