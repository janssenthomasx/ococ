(* opencode free-model path, mirroring opencode:

   - provider definition and signed-out behaviour:
     packages/core/src/plugin/provider/opencode.ts (plugin id
     opencode.provider.opencode; integration "opencode" named
     OpenCode; OAuth device method labelled "OpenCode account" and
     key method labelled "API key (service account)"; without a key
     and without OPENCODE_DISABLE_FREE_MODELS the provider activation
     becomes "enabled" with settings.apiKey = "public", and paid
     opencode models are disabled)
   - free recognition: packages/tui/src/component/model-options.tsx
     isFreeModel (cost non-empty and every input price is 0); the
     core transforms use the complementary paid test (some input
     price > 0), so a model with no cost rows counts as free there
   - disable switch and preferred free order:
     packages/core/src/model.ts (OPENCODE_DISABLE_FREE_MODELS removes
     free models of opencode and opencode-go; PREFERRED_FREE keeps
     big-pickle, deepseek-v4.1-flash-free and
     muse-spark-1.3-contributor-free ahead of newer free launches
     when only free opencode models are available)
   - catalog source/fetch/cache: packages/core/src/models-dev.ts
     (default source https://models.opencode.ai, catalogPath, 5
     minute TTL, ETag revalidation only when a digest backs the
     cache, 304/identical body only refreshes metadata, empty
     catalog ignored, populate precedence file > pending > cache >
     bundled snapshot > fetch)
   - provider identity in the catalog snapshot:
     packages/core/src/models-dev/snapshot.txt entry "opencode"
     (name OpenCode, env OPENCODE_API_KEY, doc
     https://opencode.ai/v2/docs/console/models/)

   No network access here: fetch is modelled as request/response
   values for the caller (or a mock) to transport. *)

let provider_id = "opencode"
let go_provider_id = "opencode-go"
let provider_name = "OpenCode"
let provider_doc = "https://opencode.ai/v2/docs/console/models/"
let environment = [ "OPENCODE_API_KEY" ]
let plugin_id = "opencode.provider.opencode"
let models_dev_plugin_id = "opencode.models.dev"
let public_api_key = "public"
let disable_env_name = "OPENCODE_DISABLE_FREE_MODELS"

type auth_method = { id : string option; type_ : string; label : string }

let auth_methods =
  [
    { id = Some "device"; type_ = "oauth"; label = "OpenCode account" };
    { id = None; type_ = "key"; label = "API key (service account)" };
  ]

type provider_definition = {
  id : string;
  name : string;
  doc : string;
  environment : string list;
  plugin_id : string;
  auth_methods : auth_method list;
}

let provider_definition =
  {
    id = provider_id;
    name = provider_name;
    doc = provider_doc;
    environment;
    plugin_id;
    auth_methods;
  }

let preferred_free = Models_catalog.preferred_free

(* ["1", "true"].includes(env?.toLowerCase() ?? "") in both
   plugin/provider/opencode.ts and model.ts. *)
let disable_free_of_value = function
  | Some value ->
      let value = String.lowercase_ascii value in
      value = "1" || value = "true"
  | None -> false

let disable_free ~getenv = disable_free_of_value (getenv disable_env_name)

(* TUI isFreeModel: a cost list must exist and every input is 0.
   Output/cache prices do not matter. *)
let is_free_model (model : Models_catalog.model_info) =
  model.cost <> []
  && List.for_all (fun (cost : Models_catalog.cost) -> cost.input = 0.) model.cost

(* Core paid test: model.cost.some((cost) => cost.input > 0). *)
let has_paid_input (model : Models_catalog.model_info) =
  List.exists (fun (cost : Models_catalog.cost) -> cost.input > 0.) model.cost

let is_opencode_model (model : Models_catalog.model_info) =
  model.provider_id = provider_id

let opencode_snapshot catalog =
  List.find_opt
    (fun (snapshot : Models_catalog.snapshot) ->
      snapshot.provider.id = provider_id)
    catalog

let settings_api_key (snapshot : Models_catalog.snapshot) =
  match snapshot.provider.settings with
  | Some settings -> (
      match Json.find "apiKey" settings with
      | Some (Json.String key) -> Some key
      | _ -> None)
  | None -> None

let env_key ~getenv =
  match getenv "OPENCODE_API_KEY" with
  | Some key when key <> "" -> Some key
  | _ -> None

(* Provider transform hasKey: env key, an active connection, or any
   settings.apiKey (including the "public" placeholder it installs). *)
let provider_has_key ~getenv ~connected snapshot =
  env_key ~getenv <> None || connected
  || (match settings_api_key snapshot with
      | Some key -> key <> ""
      | None -> false)

(* Model transform hasKey: same, except the "public" placeholder does
   not count, so paid models stay disabled while signed out. *)
let model_has_key ~getenv ~connected snapshot =
  env_key ~getenv <> None || connected
  || (match settings_api_key snapshot with
      | Some key -> key <> "" && key <> public_api_key
      | None -> false)

type access = Has_key | Signed_out_free | Free_disabled

let access ~getenv ~connected catalog =
  match opencode_snapshot catalog with
  | None -> if disable_free ~getenv then Free_disabled else Signed_out_free
  | Some snapshot ->
      if model_has_key ~getenv ~connected snapshot then Has_key
      else if disable_free ~getenv then Free_disabled
      else Signed_out_free

let with_public_api_key settings =
  match settings with
  | Some (Json.Object fields) ->
      if List.mem_assoc "apiKey" fields then
        Some
          (Json.Object
             (List.map
                (fun (key, value) ->
                  if key = "apiKey" then (key, Json.String public_api_key)
                  else (key, value))
                fields))
      else
        Some (Json.Object (fields @ [ ("apiKey", Json.String public_api_key) ]))
  | _ -> Some (Json.Object [ ("apiKey", Json.String public_api_key) ])

let map_opencode_snapshot catalog update =
  List.map
    (fun (snapshot : Models_catalog.snapshot) ->
      if snapshot.provider.id = provider_id then update snapshot else snapshot)
    catalog

(* Provider transform: signed out and free models not disabled, the
   opencode provider is enabled with the public placeholder key, so
   no credential or env key is needed for the free models. *)
let apply_provider ~getenv ~connected catalog =
  match opencode_snapshot catalog with
  | None -> catalog
  | Some snapshot ->
      if provider_has_key ~getenv ~connected snapshot || disable_free ~getenv
      then catalog
      else
        map_opencode_snapshot catalog (fun snapshot ->
            {
              snapshot with
              provider =
                {
                  snapshot.provider with
                  activation = Models_catalog.Enabled;
                  settings = with_public_api_key snapshot.provider.settings;
                };
            })

(* Model transform: without a real key, paid opencode models are
   disabled; free models (including no-cost-row models) stay. *)
let apply_models ~getenv ~connected catalog =
  match opencode_snapshot catalog with
  | None -> catalog
  | Some snapshot ->
      if model_has_key ~getenv ~connected snapshot then catalog
      else
        map_opencode_snapshot catalog (fun snapshot ->
            {
              snapshot with
              models =
                List.map
                  (fun (model : Models_catalog.model_info) ->
                    if has_paid_input model then { model with enabled = false }
                    else model)
                  snapshot.models;
            })

(* Model service with OPENCODE_DISABLE_FREE_MODELS: free models of
   opencode and opencode-go are removed outright. *)
let apply_disable_free ~getenv catalog =
  if not (disable_free ~getenv) then catalog
  else
    List.map
      (fun (snapshot : Models_catalog.snapshot) ->
        if
          snapshot.provider.id = provider_id
          || snapshot.provider.id = go_provider_id
        then
          {
            snapshot with
            models =
              List.filter
                (fun (model : Models_catalog.model_info) ->
                  has_paid_input model)
                snapshot.models;
          }
        else snapshot)
      catalog

(* The signed-out path end to end, in registration order: provider
   transform, model transform, then the disable-free removal. *)
let prepare ~getenv ~connected catalog =
  catalog
  |> apply_provider ~getenv ~connected
  |> apply_models ~getenv ~connected
  |> apply_disable_free ~getenv

let connected_ids ~connected extra =
  if connected && not (List.mem provider_id extra) then provider_id :: extra
  else extra

(* Catalog restricted to providers usable with the given credentials,
   after the free-model transforms. Signed out this is exactly the
   enabled opencode provider carrying the public placeholder key. *)
let available_catalog ~getenv ~connected ~connected_ids:extra catalog =
  Models_catalog.available_catalog ~getenv
    ~connected_ids:(connected_ids ~connected extra)
    (prepare ~getenv ~connected catalog)

(* Free opencode chat models a signed-out client can pick, in server
   order (preferred free first when only free models are available,
   otherwise newest release first). Deprecated models are already
   dropped by Models_catalog.prepare upstream; filter again so a raw
   catalog behaves the same. *)
let available_free_models ~getenv ~connected ~connected_ids:extra catalog =
  available_catalog ~getenv ~connected ~connected_ids:extra catalog
  |> Models_catalog.available_models
  |> List.filter (fun (model : Models_catalog.model_info) ->
         is_opencode_model model && is_free_model model
         && model.status <> "deprecated")

(* Default selection over the usable catalog: configured default,
   then most recent session model, then first available text model.
   Signed out, paid selections are disabled and the preferred free
   model wins. *)
let default_model ~getenv ~connected ~connected_ids:extra ~configured ~recent
    catalog =
  Models_catalog.default_model
    (available_catalog ~getenv ~connected ~connected_ids:extra catalog)
    ~configured ~recent

(* --- catalog fetch / cache shape (mock transport) --- *)

let default_source = Models_catalog.default_source
let catalog_path = Models_catalog.catalog_path
let cache_ttl_ms = Models_catalog.cache_ttl_ms
let cache_key = Models_catalog.cache_key
let cache_meta_key = Models_catalog.cache_meta_key

let catalog_url ?(source = default_source) () = source ^ catalog_path

(* A custom mirror may only serve the v1 catalog; the original falls
   back to /api.json on a 404 from a non-default source. *)
let fallback_url ?(source = default_source) () =
  if source = default_source then None else Some (source ^ "/api.json")

type fetch_request = {
  url : string;
  headers : (string * string) list;
}

let fetch_request ?(source = default_source) ~user_agent ?etag () =
  {
    url = catalog_url ~source ();
    headers =
      [ ("User-Agent", user_agent) ]
      @ (match etag with
         | Some etag -> [ ("If-None-Match", etag) ]
         | None -> []);
  }

type fetch_response = {
  status : int;
  etag : string option;
  body : string;
}

(* SHA-256 of the response body, as Hash.sha256 in models-dev.ts
   bodyDigest. Implemented here so the digest in cache metadata is
   byte-identical to the original. *)
let body_digest text =
  let k =
    [|
      0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl;
      0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l; 0xd807aa98l; 0x12835b01l;
      0x243185bel; 0x550c7dc3l; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l;
      0xc19bf174l; 0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl;
      0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal; 0x983e5152l;
      0xa831c66dl; 0xb00327c8l; 0xbf597fc7l; 0xc6e00bf3l; 0xd5a79147l;
      0x06ca6351l; 0x14292967l; 0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl;
      0x53380d13l; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
      0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l; 0xd192e819l;
      0xd6990624l; 0xf40e3585l; 0x106aa070l; 0x19a4c116l; 0x1e376c08l;
      0x2748774cl; 0x34b0bcb5l; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl;
      0x682e6ff3l; 0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l;
      0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l;
    |]
  in
  let h =
    [|
      0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al; 0x510e527fl;
      0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l;
    |]
  in
  let rotr x n =
    Int32.logor (Int32.shift_right_logical x n) (Int32.shift_left x (32 - n))
  in
  let length = String.length text in
  let padded_length = ((length + 9 + 63) / 64) * 64 in
  let padded = Bytes.make padded_length '\000' in
  Bytes.blit_string text 0 padded 0 length;
  Bytes.set padded length '\128';
  let bit_length = Int64.mul (Int64.of_int length) 8L in
  for i = 0 to 7 do
    Bytes.set padded
      (padded_length - 1 - i)
      (Char.chr
         (Int64.to_int
            (Int64.logand
               (Int64.shift_right_logical bit_length (8 * i))
               0xffL)))
  done;
  let w = Array.make 64 0l in
  for block = 0 to padded_length / 64 - 1 do
    for i = 0 to 15 do
      let offset = block * 64 + i * 4 in
      w.(i) <-
        List.fold_left
          (fun acc j ->
            Int32.logor (Int32.shift_left acc 8)
              (Int32.of_int (Char.code (Bytes.get padded (offset + j)))))
          0l [ 0; 1; 2; 3 ]
    done;
    for i = 16 to 63 do
      let s0 =
        Int32.logxor (rotr w.(i - 15) 7)
          (Int32.logxor (rotr w.(i - 15) 18)
             (Int32.shift_right_logical w.(i - 15) 3))
      in
      let s1 =
        Int32.logxor (rotr w.(i - 2) 17)
          (Int32.logxor (rotr w.(i - 2) 19)
             (Int32.shift_right_logical w.(i - 2) 10))
      in
      w.(i) <-
        Int32.add
          (Int32.add w.(i - 16) s0)
          (Int32.add w.(i - 7) s1)
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) in
    let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for i = 0 to 63 do
      let s1 =
        Int32.logxor (rotr !e 6) (Int32.logxor (rotr !e 11) (rotr !e 25))
      in
      let ch =
        Int32.logxor (Int32.logand !e !f)
          (Int32.logand (Int32.lognot !e) !g)
      in
      let temp1 =
        Int32.add !hh
          (Int32.add s1 (Int32.add ch (Int32.add k.(i) w.(i))))
      in
      let s0 =
        Int32.logxor (rotr !a 2) (Int32.logxor (rotr !a 13) (rotr !a 22))
      in
      let maj =
        Int32.logxor (Int32.logand !a !b)
          (Int32.logxor (Int32.logand !a !c) (Int32.logand !b !c))
      in
      let temp2 = Int32.add s0 maj in
      hh := !g;
      g := !f;
      f := !e;
      e := Int32.add !d temp1;
      d := !c;
      c := !b;
      b := !a;
      a := Int32.add temp1 temp2
    done;
    h.(0) <- Int32.add h.(0) !a;
    h.(1) <- Int32.add h.(1) !b;
    h.(2) <- Int32.add h.(2) !c;
    h.(3) <- Int32.add h.(3) !d;
    h.(4) <- Int32.add h.(4) !e;
    h.(5) <- Int32.add h.(5) !f;
    h.(6) <- Int32.add h.(6) !g;
    h.(7) <- Int32.add h.(7) !hh
  done;
  Array.to_list h
  |> List.map (fun word -> Printf.sprintf "%08lx" word)
  |> String.concat ""

type fetch_outcome =
  | Not_modified
  | Updated of {
      catalog : Models_catalog.catalog;
      date_costs : Models_catalog.date_cost list;
      etag : string option;
      digest : string;
    }
  | Empty_catalog

(* fetchApi + refresh decode: 304 is Not_modified, non-2xx is an
   error, an empty catalog object is ignored by refresh. *)
let decode_fetch_response (response : fetch_response) =
  if response.status = 304 then Ok Not_modified
  else if response.status < 200 || response.status >= 300 then
    Error (Printf.sprintf "models.dev fetch failed with status %d" response.status)
  else
    match Json.parse response.body with
    | Error error -> Error (Json.error_to_string error)
    | Ok (Json.Object []) -> Ok Empty_catalog
    | Ok value ->
        let catalog, date_costs =
          Models_catalog.decode_catalog_for_compile value
        in
        Ok
          (Updated
             {
               catalog;
               date_costs;
               etag = response.etag;
               digest = body_digest response.body;
             })

(* refresh(): skip while the stored metadata is for this app version
   and younger than the 5 minute TTL, unless forced. *)
let should_refresh ~now_ms ~force ~app_version
    (stored : Models_catalog.cache_meta option) =
  if force then true
  else
    match stored with
    | Some meta when meta.version = Some app_version ->
        now_ms -. meta.updated_at >= float_of_int cache_ttl_ms
    | _ -> true

(* Only revalidate with ETag when a digest backs the cached body, so
   a 304 cannot preserve an empty cache; forced refresh never does. *)
let revalidate_etag ~force (stored : Models_catalog.cache_meta option) =
  if force then None
  else
    match stored with
    | Some meta when meta.digest <> None -> meta.etag
    | _ -> None

type refresh_result = {
  catalog : Models_catalog.catalog option;
  entry : Models_catalog.cache_entry option;
  refreshed : bool;
}

(* refresh() outcome handling: 304 or a byte-identical body only
   updates metadata (no Refreshed event); an empty catalog is ignored
   and the stored entry kept; a changed catalog is written to cache
   and reported refreshed. *)
let apply_refresh ~now_ms ~app_version
    ~(stored : Models_catalog.cache_entry option) outcome =
  let stored_catalog =
    Option.bind stored Models_catalog.catalog_of_cache_entry
  in
  match outcome with
  | Empty_catalog -> { catalog = stored_catalog; entry = stored; refreshed = false }
  | Not_modified -> (
      match stored with
      | Some entry ->
          let entry =
            { entry with meta = { entry.meta with updated_at = now_ms } }
          in
          { catalog = stored_catalog; entry = Some entry; refreshed = false }
      | None -> { catalog = None; entry = None; refreshed = false })
  | Updated { catalog; date_costs; etag; digest } -> (
      match stored with
      | Some entry when entry.meta.digest = Some digest ->
          let entry =
            {
              entry with
              meta =
                {
                  entry.meta with
                  updated_at = now_ms;
                  etag =
                    (match etag with Some _ -> etag | None -> entry.meta.etag);
                };
            }
          in
          { catalog = stored_catalog; entry = Some entry; refreshed = false }
      | _ ->
          let entry =
            Models_catalog.make_cache_entry ~date_costs ~updated_at:now_ms
              ~version:app_version ~digest:(Some digest) ~etag catalog
          in
          {
            catalog =
              Some (Models_catalog.apply_date_costs catalog date_costs);
            entry = Some entry;
            refreshed = true;
          })

type populate_source =
  | File_catalog
  | Pending_refresh
  | Cache
  | Bundled_snapshot
  | Fetch
  | Empty

(* populate() precedence: explicit file, pending refresh, KV cache,
   bundled snapshot, then fetch (empty when fetch is disabled). *)
let choose_populate ~file ~pending ~cache ~bundled ~fetch_enabled =
  if file then File_catalog
  else if pending then Pending_refresh
  else if cache then Cache
  else if bundled then Bundled_snapshot
  else if fetch_enabled then Fetch
  else Empty
