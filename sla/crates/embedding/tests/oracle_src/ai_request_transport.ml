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

let render_url_opt ?base_url ~path ?(query = []) () =
  Ai_core.endpoint_render ?base_url ~path ~query ()

(* Api.with (api-media.test.ts): chained with calls merge query and
   headers per key (later wins), an explicit undefined field is
   ignored, and an effect/thunk base URL is read when the request
   is sent. The API's own query/headers sit under the model's. *)
type api_config = {
  base_url : (unit -> string) option;
  query : (string * string list) list;
  headers : (string * string) list;
  max_values : (string -> int option) option;
}

let empty_api = { base_url = None; query = []; headers = []; max_values = None }

let merge_query base overlay =
  List.filter (fun (key, _) -> not (List.mem_assoc key overlay)) base
  @ overlay

let api_with api ?base_url ?query ?headers ?max_values () =
  {
    base_url = (match base_url with Some _ as value -> value | None -> api.base_url);
    query =
      (match query with
       | Some query -> merge_query api.query query
       | None -> api.query);
    headers =
      (match headers with
       | Some headers -> merge_headers api.headers headers
       | None -> api.headers);
    max_values =
      (match max_values with
       | Some _ as value -> value
       | None -> api.max_values);
  }

(* Resolve at send time: base URL thunk, API query under call
   query, API headers under model/call headers. *)
let resolve_api api ~path ?(query = []) ?(headers = []) () =
  let base_url = Option.map (fun thunk -> thunk ()) api.base_url in
  ( render_url_opt ?base_url ~path ~query:(merge_query api.query query) (),
    merge_headers api.headers headers )

(* Embedding maxValues: a fixed cap or picked by model ID; values
   split into request chunks of at most the cap. *)
let embedding_chunks ~max_values ~model_id values =
  let cap =
    match max_values with
    | Some pick -> pick model_id
    | None -> None
  in
  match cap with
  | None -> [ values ]
  | Some cap when cap <= 0 -> [ values ]
  | Some cap ->
      let rec go acc rest =
        match rest with
        | [] -> List.rev acc
        | _ ->
            let rec take n xs =
              if n = 0 then ([], xs)
              else
                match xs with
                | [] -> ([], [])
                | x :: tl ->
                    let taken, remaining = take (n - 1) tl in
                    (x :: taken, remaining)
            in
            let chunk, remaining = take cap rest in
            go (chunk :: acc) remaining
      in
      go [] values
