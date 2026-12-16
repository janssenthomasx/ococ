(* UsageLimits (core/src/usage-limits.ts): the OpenCode Console
   workspace's Go allowance and member budgets for a location
   signed in to Console. Budgets come from the Console API, Go
   from the inference API sharing the Console origin; either
   refusing with 403 means nothing to show for that half, any
   other failure is Unavailable. The first read reporting Go asks
   the provider plugin to reload, at most once a minute per
   workspace. Connection resolution, HTTP, refresh requests and
   the clock are injected; the 15 second overall timeout belongs
   to the transport. *)

type meter = { percent : float; limited : bool; resets_at : int }

type go = { rolling : meter; weekly : meter; monthly : meter }

type budget_model = {
  provider_id : string;
  model_id : string;
  name : string;
  spent : float option;
}

type budget = {
  id : string;
  limit : float;
  spent : float;
  scope : string; (* "each" | "combined" *)
  per : string; (* "set" | "model" *)
  coverage : string; (* "all" | "models" *)
  models : budget_model list;
  vendors : string list;
  input_price_at_least : float option;
  picked : bool;
  shared : bool;
  resets_at : int;
}

type info = {
  workspace_id : string;
  workspace_name : string option;
  usage_url : string;
  go : go option;
  budgets : budget list;
}

type unavailable = { tag : string; message : string }

let unavailable message =
  { tag = "UsageLimits.UnavailableError"; message }

(* GET returning (status, body); Error is the transport failure. *)
type http = {
  get :
    url:string ->
    headers:(string * string) list ->
    (int * string, string) result;
}

type service = {
  (* The active OpenCode Console credential, if signed in. An
     Error is a resolution failure, reported as Unavailable. *)
  credential : unit -> (Credential.value option, string) result;
  http : http;
  refresh : string -> unit;
  now_ms : unit -> int;
  announced : (string, int) Hashtbl.t;
}

let make_service ~credential ~http ~refresh ~now_ms =
  { credential; http; refresh; now_ms; announced = Hashtbl.create 4 }

let metadata_of = function
  | Credential.Key { metadata; _ }
  | Credential.OAuth { metadata; _ }
  | Credential.External { metadata; _ } ->
      Option.value metadata ~default:[]

let access_of = function
  | Credential.Key { key; _ } -> key
  | Credential.OAuth { access; _ } -> access
  | Credential.External _ -> ""

let origin_of url =
  match String.index_opt url '/' with
  | None -> url
  | Some first -> (
      let rest = String.sub url (first + 1) (String.length url - first - 1) in
      if String.length rest > 0 && rest.[0] = '/' then
        let authority_start = first + 2 in
        match String.index_from_opt url authority_start '/' with
        | Some slash -> String.sub url 0 slash
        | None -> url
      else url)

let finite_field fields name =
  match List.assoc_opt name fields with
  | Some value -> (
      match Json.as_float value with
      | Some number when Float.is_finite number -> Some number
      | _ -> None)
  | None -> None

let string_field fields name =
  Option.bind (List.assoc_opt name fields) Json.as_string

let bool_field fields name =
  Option.bind (List.assoc_opt name fields) Json.as_bool

let date_field fields name =
  Option.bind (string_field fields name) Identity.parse_iso8601_ms

let literal_field fields name allowed =
  match string_field fields name with
  | Some value when List.mem value allowed -> Some value
  | _ -> None

let budget_of_json = function
  | Json.Object fields ->
      let models =
        match List.assoc_opt "models" fields with
        | Some (Json.Array items) ->
            List.fold_right
              (fun item acc ->
                match (item, acc) with
                | Json.Object model, Some rest -> (
                    match
                      ( string_field model "providerID",
                        string_field model "modelID",
                        string_field model "name" )
                    with
                    | Some provider_id, Some model_id, Some name ->
                        Some
                          ({
                             provider_id;
                             model_id;
                             name;
                             spent = finite_field model "spentDollars";
                           }
                          :: rest)
                    | _ -> None)
                | _ -> None)
              items (Some [])
        | _ -> None
      in
      let vendors =
        match List.assoc_opt "vendors" fields with
        | Some (Json.Array items) ->
            List.fold_right
              (fun item acc ->
                match (item, acc) with
                | Json.Object vendor, Some rest -> (
                    match string_field vendor "name" with
                    | Some name -> Some (name :: rest)
                    | None -> None)
                | _ -> None)
              items (Some [])
        | _ -> None
      in
      (match
         ( string_field fields "ruleID",
           finite_field fields "limitDollars",
           finite_field fields "spentDollars",
           literal_field fields "scope" [ "each"; "combined" ],
           literal_field fields "per" [ "set"; "model" ],
           literal_field fields "coverage" [ "all"; "models" ],
           models,
           vendors,
           bool_field fields "picked",
           bool_field fields "shared",
           date_field fields "resetsAt" )
       with
      | ( Some id,
          Some limit,
          Some spent,
          Some scope,
          Some per,
          Some coverage,
          Some models,
          Some vendors,
          Some picked,
          Some shared,
          Some resets_at ) ->
          Some
            {
              id;
              limit;
              spent;
              scope;
              per;
              coverage;
              models;
              vendors;
              input_price_at_least = finite_field fields "inputPriceAtLeast";
              picked;
              shared;
              resets_at;
            }
      | _ -> None)
  | _ -> None

let meter_of_json = function
  | Json.Object fields -> (
      match
        ( literal_field fields "status" [ "ok"; "rate-limited" ],
          finite_field fields "percent",
          date_field fields "resetsAt" )
      with
      | Some status, Some percent, Some resets_at ->
          Some { percent; limited = status = "rate-limited"; resets_at }
      | _ -> None)
  | _ -> None

(* Console refuses budgets to a service account's key with 403,
   and it has no budgets. *)
let read_budgets service ~server ~credential =
  let url = server ^ "/api/policies/current-budgets" in
  let headers =
    ("accept", "application/json")
    :: Connect.console_headers ~access:(access_of credential)
         ~metadata:(metadata_of credential)
  in
  match service.http.get ~url ~headers with
  | Error cause ->
      Error
        (unavailable
           (Printf.sprintf "OpenCode Console budgets are unavailable: %s"
              cause))
  | Ok (403, _) -> Ok []
  | Ok (status, _) when status < 200 || status >= 300 ->
      Error
        (unavailable
           (Printf.sprintf
              "OpenCode Console budgets are unavailable: status %d" status))
  | Ok (_, body) -> (
      match Json.parse body with
      | Ok (Json.Array items) -> (
          let budgets =
            List.fold_right
              (fun item acc ->
                match (budget_of_json item, acc) with
                | Some budget, Some rest -> Some (budget :: rest)
                | _ -> None)
              items (Some [])
          in
          match budgets with
          | Some budgets -> Ok budgets
          | None ->
              Error
                (unavailable
                   "OpenCode Console budgets are unavailable: invalid \
                    response"))
      | _ ->
          Error
            (unavailable
               "OpenCode Console budgets are unavailable: invalid response"))

(* Go refuses (403) a workspace the member doesn't subscribe to
   Go in, which has no allowance to show. *)
let read_go service ~server ~credential ~workspace_id =
  let url = origin_of server ^ "/zen/go/v1/usage" in
  let headers =
    [
      ("accept", "application/json");
      ("authorization", "Bearer " ^ access_of credential);
      ("x-opencode-org-id", workspace_id);
    ]
  in
  match service.http.get ~url ~headers with
  | Error cause ->
      Error
        (unavailable
           (Printf.sprintf "OpenCode Go usage is unavailable: %s" cause))
  | Ok (403, _) -> Ok None
  | Ok (status, _) when status < 200 || status >= 300 ->
      Error
        (unavailable
           (Printf.sprintf "OpenCode Go usage is unavailable: status %d"
              status))
  | Ok (_, body) -> (
      let parsed =
        match Json.parse body with
        | Ok value -> (
            match Json.find "usage" value with
            | Some usage -> (
                match
                  ( Option.bind (Json.find "rolling" usage) meter_of_json,
                    Option.bind (Json.find "weekly" usage) meter_of_json,
                    Option.bind (Json.find "monthly" usage) meter_of_json )
                with
                | Some rolling, Some weekly, Some monthly ->
                    Some { rolling; weekly; monthly }
                | _ -> None)
            | None -> None)
        | Error _ -> None
      in
      match parsed with
      | Some go -> Ok (Some go)
      | None ->
          Error
            (unavailable
               "OpenCode Go usage is unavailable: invalid response"))

(* A Console config fetched before the workspace subscribed to Go
   still lacks its provider, so the first read that reports Go
   asks the provider plugin to reload, once a minute per
   workspace. *)
let announce service workspace_id =
  let now = service.now_ms () in
  match Hashtbl.find_opt service.announced workspace_id with
  | Some last when now - last < 60_000 -> ()
  | _ ->
      Hashtbl.replace service.announced workspace_id now;
      service.refresh "opencode"

let get service =
  match service.credential () with
  | Error message -> Error (unavailable message)
  | Ok None -> Ok None
  | Ok (Some (Credential.External _)) -> Ok None
  | Ok (Some credential) -> (
      let metadata = metadata_of credential in
      match List.assoc_opt "orgID" metadata with
      | Some (Json.String workspace_id) -> (
          let server = Connect.console_server metadata in
          match read_budgets service ~server ~credential with
          | Error _ as error -> error
          | Ok budgets -> (
              match read_go service ~server ~credential ~workspace_id with
              | Error _ as error -> error
              | Ok go ->
                  if go <> None then announce service workspace_id;
                  Ok
                    (Some
                       {
                         workspace_id;
                         workspace_name =
                           (match List.assoc_opt "orgName" metadata with
                           | Some (Json.String name) -> Some name
                           | _ -> None);
                         usage_url =
                           Printf.sprintf "%s/%s/activity/overview" server
                             workspace_id;
                         go;
                         budgets;
                       })))
      | _ -> Ok None)
