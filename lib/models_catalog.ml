(* Models catalog, mirroring opencode:
   - source shape and normalization: packages/core/src/models-dev.ts
     (SourceProvider/SourceModel, TYPES, route choice, cost/limit/
     modality handling, openai-codex/openai-chatgpt never become
     providers, cache entry shape and cache key)
   - v1 catalogs: packages/core/src/models-dev/v1.ts (a provider with
     an [npm] field is v1 and is converted before decoding)
   - plugin preparation: packages/core/src/plugin/models-dev.ts
     (deprecated aliases/models and Bedrock profile-only models are
     filtered, chat models must support text)
   - config overlay: packages/core/src/config/plugin/provider.ts
     (canonical copy, activation enabled, provider/model overlays,
     configured default model) with schema in
     packages/schema/src/config/provider.ts
   - availability: packages/core/src/provider.ts (activation plus
     integration connections; env names count when non-empty) and
     packages/core/src/plugin/provider/configured.ts
     (settings.apiKey non-empty)
   - default/small/resolve: packages/core/src/model.ts
   No network access here: fetching models.dev is the caller's job. *)

type activation = Auto | Enabled | Disabled

type cost = {
  tier_size : int option;
  input : float;
  output : float;
  cache_read : float;
  cache_write : float;
}

type capabilities = {
  tools : bool;
  input : string list;
  output : string list;
  temperature : bool option;
  (* capabilities.reasoning.updates: catalog api.capabilities.
     effort_updates (only a tested true turns it on) or config
     compatibility.supportsEffortUpdates, which may also turn it
     off. None keeps the protocol's model-id detection. *)
  reasoning_updates : bool option;
  (* capabilities.reasoning.blockBinding: config compatibility
     supportsThinkingBlockBinding. None keeps Claude >= 5.1
     model-id detection (claude-model.ts). *)
  reasoning_block_binding : bool option;
  (* capabilities.tools.async: catalog tools.async or config
     compatibility.supportsAsyncTools. None keeps model-id
     detection (gpt-6). *)
  tools_async : bool option;
  (* capabilities.tools.freeform: catalog api.capabilities.tools.
     freeform formats (models-dev.ts route freeform, known formats
     only), or config capabilities.freeform. None/empty: freeform
     tools go out as JSON tools. *)
  tools_freeform : string list option;
  (* capabilities.tools.updates: bundled ai catalog
     (providers/catalog/{anthropic,openai,opencode}.json) kinds
     add/remove/replace; core models.dev does not read it. *)
  tools_updates : string list;
  (* capabilities.systemUpdates: models.dev
     api.capabilities.system_updates === true, or config
     compatibility.supportsSystemUpdates (may turn off). None
     keeps protocol model-id detection. *)
  system_updates : bool option;
}

type variant = {
  id : string;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
}

type model_info = {
  id : string;
  model_id : string;
  provider_id : string;
  canonical : string option;
  type_ : string;
  family : string option;
  name : string;
  package : string option;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
  capabilities : capabilities;
  variants : variant list;
  released : float;
  cost : cost list;
  status : string;
  enabled : bool;
  (* experimental.speed (schema/model.ts Speed): base model id, speed
     name, faster flag. *)
  speed : (string * string * bool) option;
  (* experimental.promotion (schema/model.ts Promotion): factor and
     the UTC day it runs until. *)
  promotion : (float * string) option;
  limit_context : int;
  limit_input : int option;
  limit_output : int;
}

type provider_info = {
  id : string;
  canonical : string option;
  integration_id : string option;
  name : string;
  activation : activation;
  package : string;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
  identity : string option;
}

type snapshot = {
  provider : provider_info;
  models : model_info list;
  environment : string list;
}

type catalog = snapshot list

let default_source = "https://models.opencode.ai"

let model_types =
  [
    "chat";
    "decision";
    "image";
    "video";
    "realtime";
    "embedding";
    "transcription";
    "speech";
  ]

let catalog_path =
  "/experimental/v2.0/api.json?type=" ^ String.concat "," model_types
  ^ "&include=openai-codex,openai-chatgpt"

let cache_ttl_ms = 5 * 60 * 1000

(* models-dev.ts cacheKey: the default source has a fixed key; other
   sources append Hash.fast(source) (SHA-1 hex, util/hash.ts). *)
let cache_key source =
  if source = default_source then "models-dev:v8:catalog"
  else "models-dev:v8:catalog:" ^ Service.sha1_hex source

let cache_meta_key source = cache_key source ^ ":meta"

let empty_provider id =
  {
    id;
    canonical = None;
    integration_id = None;
    name = id;
    activation = Auto;
    package = "";
    settings = None;
    headers = None;
    body = None;
    identity = None;
  }

(* Model.Info.default in packages/schema/src/model.ts. *)
let empty_model provider_id id =
  {
    id;
    model_id = id;
    provider_id;
    canonical = None;
    type_ = "chat";
    family = None;
    name = id;
    package = None;
    settings = None;
    headers = None;
    body = None;
    capabilities =
      { tools = true; input = [ "text"; "image" ]; output = [ "text" ]; temperature = None; reasoning_updates = None; reasoning_block_binding = None; tools_async = None; tools_freeform = None; tools_updates = []; system_updates = None };
    variants = [];
    released = 0.;
    cost = [];
    status = "active";
    enabled = true;
    speed = None;
    promotion = None;
    limit_context = 200_000;
    limit_input = None;
    limit_output = 32_000;
  }

let supports_text (model : model_info) =
  let has_text items =
    items = []
    || List.exists
         (fun item ->
           String.length item >= 4 && String.sub item 0 4 = "text")
         items
  in
  has_text model.capabilities.input && has_text model.capabilities.output

(* --- JSON helpers --- *)

let field name value = Json.find name value
let field_string name value = Option.bind (field name value) Json.as_string
let field_bool name value = Option.bind (field name value) Json.as_bool
let field_float name value = Option.bind (field name value) Json.as_float
let field_int name value = Option.bind (field name value) Json.as_int

let field_string_list name value =
  match field name value with
  | Some (Json.Array items) ->
      let strings = List.filter_map Json.as_string items in
      if List.length strings = List.length items then Some strings else None
  | _ -> None

let headers_of_json = function
  | Json.Object fields ->
      Some
        (List.filter_map
           (fun (key, value) ->
             Option.map (fun text -> (key, text)) (Json.as_string value))
           fields)
  | _ -> None

let json_number value =
  if Float.is_integer value && abs_float value < 9.007199254740992e15 then
    Json.Number (string_of_int (int_of_float value))
  else Json.Number (Printf.sprintf "%.15g" value)

let opt_field name encode = function
  | None -> []
  | Some value -> [ (name, encode value) ]

(* Provider.mergeOverlay: records merge recursively, overlay wins. *)
let rec merge_json base overlay =
  match (base, overlay) with
  | Json.Object left, Json.Object right ->
      let merged =
        List.fold_left
          (fun acc (key, value) ->
            match List.assoc_opt key acc with
            | Some existing ->
                List.map
                  (fun (k, v) ->
                    if k = key then (k, merge_json existing value)
                    else (k, v))
                  acc
            | None -> acc @ [ (key, value) ])
          left right
      in
      Json.Object merged
  | _, value -> value

let merge_overlay base overlay =
  match (base, overlay) with
  | None, value | value, None -> value
  | Some left, Some right -> Some (merge_json left right)

(* compatibility.supportsPromptCacheKey (model-compatibility.ts,
   model-resolver.ts capabilities()): carried in settings under its
   own name so provider < model < variant precedence follows the
   settings merge in the runner; model_to_json/provider_to_json
   move it back to compatibility and keep it out of settings. *)
let with_prompt_cache_compatibility settings compatibility =
  let settings =
    match Option.bind compatibility (field_bool "supportsPromptCacheKey") with
    | Some value ->
        merge_overlay settings
          (Some (Json.Object [ ("supportsPromptCacheKey", Json.Bool value) ]))
    | None -> settings
  in
  (* compatibility string fields ride in settings like
     supportsPromptCacheKey; to_json moves them back. *)
  List.fold_left
    (fun settings name ->
      match Option.bind compatibility (field_string name) with
      | Some value ->
          merge_overlay settings
            (Some (Json.Object [ (name, Json.String value) ]))
      | None -> settings)
    settings [ "reasoningField"; "maxTokensField"; "mediaInput" ]

let prompt_cache_compatibility settings =
  Option.bind settings (field_bool "supportsPromptCacheKey")

let without_prompt_cache_compatibility = function
  | Some (Json.Object fields) -> (
      match
        List.filter
          (fun (name, _) ->
            not
              (List.mem name
                 [ "supportsPromptCacheKey"; "reasoningField";
                   "maxTokensField"; "mediaInput" ]))
          fields
      with
      | [] -> None
      | fields -> Some (Json.Object fields))
  | other -> other

(* Settings encode order: apiKey first, remaining keys in merge
   order (provider last when snapshot_model appends it). *)
let order_settings = function
  | Some (Json.Object fields) ->
      let api_key, rest =
        List.partition (fun (name, _) -> name = "apiKey") fields
      in
      Some (Json.Object (api_key @ rest))
  | other -> other

(* Provider.mergeHeaders: case-insensitive keys, overlay wins. *)
let merge_headers base overlay =
  match (base, overlay) with
  | None, value | value, None -> value
  | Some left, Some right ->
      Some
        (List.fold_left
           (fun acc (key, value) ->
             let lower = String.lowercase_ascii key in
             if
               List.exists
                 (fun (other, _) -> String.lowercase_ascii other = lower)
                 acc
             then
               List.map
                 (fun (other, old) ->
                   if String.lowercase_ascii other = lower then (key, value)
                   else (other, old))
                 acc
             else acc @ [ (key, value) ])
           left right)

(* --- models.dev source decoding --- *)

let modality value =
  if value = "application/pdf" then "pdf"
  else
    match String.index_opt value '/' with
    | Some index ->
        let kind = String.sub value 0 index in
        if List.mem kind [ "text"; "image"; "audio"; "video" ] then kind
        else value
    | None -> value

let modalities values =
  List.fold_left
    (fun acc value ->
      let kind = modality value in
      if List.mem kind acc then acc else acc @ [ kind ])
    [] values

(* Date.parse of a YYYY-MM-DD release date, as epoch milliseconds. *)
let released_ms date =
  let parts = String.split_on_char '-' date in
  match parts with
  | [ year; month; day ] -> (
      match
        ( int_of_string_opt year,
          int_of_string_opt month,
          int_of_string_opt day )
      with
      | Some y, Some m, Some d ->
          (* Howard Hinnant's days_from_civil. *)
          let y = if m <= 2 then y - 1 else y in
          let era = (if y >= 0 then y else y - 399) / 400 in
          let yoe = y - era * 400 in
          let mp = if m > 2 then m - 3 else m + 9 in
          let doy = ((153 * mp + 2) / 5) + d - 1 in
          let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
          let days = (era * 146097) + doe - 719468 in
          float_of_int days *. 86_400_000.
      | _ -> 0.)
  | _ -> 0.

let zero_cost =
  { tier_size = None; input = 0.; output = 0.; cache_read = 0.; cache_write = 0. }

let cache_write_price cache =
  let first = function
    | Some (Json.Number _ as value) -> Json.as_float value
    | Some (Json.Object ((_, value) :: _)) -> Json.as_float value
    | _ -> None
  in
  match first (field "write" cache) with
  | Some _ as value -> value
  | None ->
      Option.bind (field "explicit" cache) (fun explicit ->
          first (field "write" explicit))

(* Only per-token text prices are kept; anything else prices as
   free. Context overrides become tiers, merging field by field;
   other conditions (service tier, time of day) are left out here. *)
let decode_cost value =
  let text = Option.bind value (field "text") in
  let input = Option.bind text (field "input") in
  let output = Option.bind text (field "output") in
  let per_token entry =
    match field_string "unit" entry with
    | None | Some "token" -> true
    | Some _ -> false
  in
  match (input, output) with
  | Some input, Some output
    when per_token input && per_token output
         && field_float "price" input <> None
         && field_float "price" output <> None ->
      let cache = field "cache" input in
      let base =
        {
          tier_size = None;
          input = Option.value (field_float "price" input) ~default:0.;
          output = Option.value (field_float "price" output) ~default:0.;
          cache_read =
            Option.value
              (Option.bind cache (field_float "read"))
              ~default:0.;
          cache_write =
            Option.value
              (Option.bind cache cache_write_price)
              ~default:0.;
        }
      in
      let tier_size_of when_ =
        match when_ with
        | [ ("context", context) ] ->
            let size =
              match field_float "gt" context with
              | Some _ as size -> size
              | None -> field_float "gte" context
            in
            Option.map int_of_float size
        | _ -> None
      in
      let tiers = ref [] in
      let tier_entry size =
        match List.assoc_opt size !tiers with
        | Some entry -> entry
        | None ->
            let entry = { base with tier_size = Some size } in
            tiers := !tiers @ [ (size, entry) ];
            entry
      in
      let apply (entry : cost) override =
        let cache = field "cache" override in
        {
          entry with
          input =
            Option.value (field_float "price" override) ~default:entry.input;
          cache_read =
            Option.value
              (Option.bind cache (field_float "read"))
              ~default:entry.cache_read;
          cache_write =
            Option.value
              (Option.bind cache cache_write_price)
              ~default:entry.cache_write;
        }
      in
      let overrides entry =
        match field "overrides" entry with
        | Some (Json.Array items) -> items
        | _ -> []
      in
      List.iter
        (fun override ->
          match field "when" override with
          | Some (Json.Object when_) -> (
              match tier_size_of when_ with
              | Some size ->
                  let entry = apply (tier_entry size) override in
                  tiers :=
                    List.map
                      (fun (key, value) ->
                        if key = size then (key, entry) else (key, value))
                      !tiers
              | None -> ())
          | _ -> ())
        (overrides input);
      List.iter
        (fun override ->
          match field "when" override with
          | Some (Json.Object when_) -> (
              match tier_size_of when_ with
              | Some size ->
                  let entry =
                    {
                      (tier_entry size) with
                      output =
                        Option.value (field_float "price" override)
                          ~default:(tier_entry size).output;
                    }
                  in
                  tiers :=
                    List.map
                      (fun (key, value) ->
                        if key = size then (key, entry) else (key, value))
                      !tiers
              | None -> ())
          | _ -> ())
        (overrides output);
      base :: List.map snd !tiers
  | _ -> [ zero_cost ]

(* --- date-scoped costs (models-dev.ts DateCost / CompiledSnapshot) --- *)

type date_range = {
  lt : string option;
  lte : string option;
  gt : string option;
  gte : string option;
}

type date_case = {
  date : date_range option;
  case_cost : cost list;
  case_promotion : (float * string) option;
}

type date_cost = {
  provider_id : string;
  model_id : string;
  cases : date_case list;
}

(* CompiledSnapshot: [base] is base64-encoded gzipped JSON of the
   normalized snapshots (gzip lives in Catalog_fetch), [date_costs]
   carries the date-scoped cases the placeholder costs in [base]
   stand in for. *)
type compiled_snapshot = { base : string; date_costs : date_cost list }

let utc_day_of_ms ms =
  let tm = Unix.gmtime (ms /. 1000.) in
  Printf.sprintf "%04d-%02d-%02d" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday

let utc_day () = utc_day_of_ms (Unix.gettimeofday () *. 1000.)

(* matchesDate: ISO days compare as strings. *)
let matches_date (date : date_range) today =
  (match date.lt with None -> true | Some lt -> today < lt)
  && (match date.lte with None -> true | Some lte -> today <= lte)
  && (match date.gt with None -> true | Some gt -> today > gt)
  && (match date.gte with None -> true | Some gte -> today >= gte)

(* nextDay: an unvalidated day string, or one past the last Date,
   has none. *)
let next_day day =
  let ms = released_ms day in
  if ms = 0. && day <> "1970-01-01" then None
  else
    let next = ms +. 86_400_000. in
    if next > 8.64e15 then None else Some (utc_day_of_ms next)

let date_range_of_json value =
  match value with
  | Json.Object _ ->
      let field_opt name =
        match field name value with
        | None -> Some None
        | Some (Json.String text) -> Some (Some text)
        | Some _ -> None
      in
      (match
         (field_opt "lt", field_opt "lte", field_opt "gt", field_opt "gte")
       with
       | Some lt, Some lte, Some gt, Some gte -> Some { lt; lte; gt; gte }
       | _ -> None)
  | _ -> None

let date_range_to_json (date : date_range) =
  Json.Object
    (opt_field "lt" (fun s -> Json.String s) date.lt
     @ opt_field "lte" (fun s -> Json.String s) date.lte
     @ opt_field "gt" (fun s -> Json.String s) date.gt
     @ opt_field "gte" (fun s -> Json.String s) date.gte)

(* A number scales every price below it; an object scales only the
   prices it names. Prices an object factor doesn't name keep 1; a
   cache-write factor keyed by TTL keeps the first one. *)
let rec factor_at factor path =
  match (factor, path) with
  | Json.Number _, _ ->
      Option.value (Json.as_float factor) ~default:1.
  | Json.Object fields, key :: rest -> (
      match List.assoc_opt key fields with
      | Some node -> factor_at node rest
      | None -> 1.)
  | Json.Object ((_, first) :: _), [] ->
      Option.value (Json.as_float first) ~default:1.
  | _ -> 1.

let valid_factor factor =
  let rec check = function
    | Json.Number _ as value -> Json.as_float value <> None
    | Json.Object fields -> List.for_all (fun (_, v) -> check v) fields
    | _ -> false
  in
  check factor

(* scaleModeCost: only the default entry scales, rounded to 1e10;
   context tiers are kept as they are. *)
let scale_mode_cost (base : cost list) factor =
  match base with
  | [] -> base
  | (default : cost) :: tiers ->
      let scale price path =
        Float.round (price *. factor_at factor path *. 1e10) /. 1e10
      in
      {
        tier_size = None;
        input = scale default.input [ "text"; "input"; "price" ];
        output = scale default.output [ "text"; "output"; "price" ];
        cache_read =
          scale default.cache_read [ "text"; "input"; "cache"; "read" ];
        cache_write =
          scale default.cache_write [ "text"; "input"; "cache"; "write" ];
      }
      :: tiers

(* withPromotions: a price for a while below the price on the day it
   ends is a promotion against that price, until that day. *)
let with_promotions (cases : date_case list) =
  let price (item : date_case option) =
    Option.bind item (fun item ->
        match item.case_cost with
        | first :: _ -> Some first.input
        | [] -> None)
  in
  List.map
    (fun (item : date_case) ->
      let until =
        match item.date with
        | None -> None
        | Some date -> (
            match date.lt with
            | Some _ as lt -> lt
            | None -> Option.bind date.lte next_day)
      in
      let now = price (Some item) in
      let after =
        Option.bind until (fun until ->
            price
              (List.find_opt
                 (fun (other : date_case) ->
                   match other.date with
                   | None -> true
                   | Some date -> matches_date date until)
                 cases))
      in
      match (until, now, after) with
      | Some until, Some now, Some after when after <> 0. && now < after ->
          {
            item with
            case_promotion =
              Some (Float.round (now /. after *. 100.) /. 100., until);
          }
      | _ -> item)
    cases

type multiplier = { when_ : (string * Json.t) list; factor : Json.t }

let multipliers_of_cost value =
  match Option.bind value (field "multipliers") with
  | Some (Json.Array entries) ->
      List.filter_map
        (fun entry ->
          match (field "when" entry, field "factor" entry) with
          | Some (Json.Object when_), Some factor when valid_factor factor ->
              Some { when_; factor }
          | _ -> None)
        entries
  | _ -> []

(* basePromotion: a model's own dated multiplier. Its price stays
   the base price; the promotion says what models.dev charges
   against it, and until when. When collecting date costs (compiled
   snapshot / cache), the cases are recorded and no promotion is
   baked in; the runtime applies them for the current UTC day. *)
let base_promotion ~collect ~today ~provider_id ~model_id ~source_cost
    (base : cost list) =
  let cases =
    List.filter_map
      (fun multiplier ->
        match multiplier.when_ with
        | [ ("date", date_json) ] ->
            Option.map
              (fun date ->
                {
                  date = Some date;
                  case_cost = scale_mode_cost base multiplier.factor;
                  case_promotion = None;
                })
              (date_range_of_json date_json)
        | _ -> None)
      (multipliers_of_cost source_cost)
  in
  if cases = [] then (None, None)
  else
    let priced =
      with_promotions
        (cases @ [ { date = None; case_cost = base; case_promotion = None } ])
      |> List.map (fun item -> { item with case_cost = base })
    in
    if collect then
      (None, Some { provider_id; model_id; cases = priced })
    else
      let matched =
        List.find_opt
          (fun (item : date_case) ->
            match item.date with
            | None -> true
            | Some date -> matches_date date today)
          priced
      in
      (Option.bind matched (fun item -> item.case_promotion), None)

(* tierPrices: a tier's listed override prices (service tier, plus
   context size for a context tier) over the base entry. *)
let tier_prices ~source_cost (base : cost) tier =
  let text_input =
    Option.bind (Option.bind source_cost (field "text")) (field "input")
  in
  let text_output =
    Option.bind (Option.bind source_cost (field "text")) (field "output")
  in
  let per_token entry =
    match Option.bind entry (field_string "unit") with
    | None | Some "token" -> true
    | Some _ -> false
  in
  if
    not
      (per_token text_input && per_token text_output
      && Option.bind text_input (field_float "price") <> None
      && Option.bind text_output (field_float "price") <> None)
  then base
  else
    let matches when_ =
      let context_size =
        match List.assoc_opt "context" when_ with
        | Some context ->
            (match field_float "gt" context with
             | Some _ as size -> size
             | None -> field_float "gte" context)
        | None -> None
      in
      let service_tier =
        match List.assoc_opt "service_tier" when_ with
        | Some value -> field_string "equals" value
        | None -> None
      in
      List.length when_ = (if base.tier_size = None then 1 else 2)
      && service_tier = Some tier
      &&
      match base.tier_size with
      | None -> true
      | Some size -> context_size = Some (float_of_int size)
    in
    let find_override entry =
      match Option.bind entry (field "overrides") with
      | Some (Json.Array overrides) ->
          List.find_opt
            (fun override ->
              match field "when" override with
              | Some (Json.Object when_) -> matches when_
              | _ -> false)
            overrides
      | _ -> None
    in
    let input = find_override text_input in
    let output = find_override text_output in
    let cache = Option.bind input (field "cache") in
    {
      base with
      input =
        Option.value
          (Option.bind input (field_float "price"))
          ~default:base.input;
      output =
        Option.value
          (Option.bind output (field_float "price"))
          ~default:base.output;
      cache_read =
        Option.value
          (Option.bind cache (field_float "read"))
          ~default:base.cache_read;
      cache_write =
        Option.value
          (Option.bind cache cache_write_price)
          ~default:base.cache_write;
    }

(* modeCost: a mode without its own cost takes the base prices
   scaled by its service tier's multiplier (the mode name by
   default), or else the tier's own prices. A dated multiplier is
   recorded as a date cost when collecting, with the fallback as
   the deterministic placeholder. *)
let mode_cost ~collect ~today ~provider_id ~model_id ~source_cost
    ~(base : cost list) ~name ~service_tier ~mode_cost_json =
  match mode_cost_json with
  | Some _ ->
      ( (match decode_cost mode_cost_json with
         | first :: _ -> first :: List.tl base
         | [] -> base),
        None,
        None )
  | None -> (
      match base with
      | [] -> (base, None, None)
      | _ ->
          let tier = Option.value service_tier ~default:name in
          let rec collect_cases dated acc = function
            | [] -> (dated, List.rev acc)
            | multiplier :: rest ->
                if
                  not
                    (List.for_all
                       (fun (key, _) -> key = "service_tier" || key = "date")
                       multiplier.when_)
                then collect_cases dated acc rest
                else
                  let equals =
                    match List.assoc_opt "service_tier" multiplier.when_ with
                    | Some value -> field_string "equals" value
                    | None -> None
                  in
                  if equals <> Some tier then collect_cases dated acc rest
                  else
                    match List.assoc_opt "date" multiplier.when_ with
                    | None ->
                        ( dated,
                          List.rev
                            ({
                               date = None;
                               case_cost =
                                 scale_mode_cost base multiplier.factor;
                               case_promotion = None;
                             }
                            :: acc) )
                    | Some date_json -> (
                        match date_range_of_json date_json with
                        | None -> collect_cases dated acc rest
                        | Some date ->
                            collect_cases true
                              ({
                                 date = Some date;
                                 case_cost =
                                   scale_mode_cost base multiplier.factor;
                                 case_promotion = None;
                               }
                              :: acc)
                              rest)
          in
          let dated, cases =
            collect_cases false [] (multipliers_of_cost source_cost)
          in
          let last = match List.rev cases with [] -> None | x :: _ -> Some x in
          let fallback =
            match last with
            | Some { date = None; case_cost; _ } -> case_cost
            | _ -> List.map (fun entry -> tier_prices ~source_cost entry tier) base
          in
          let cases =
            match last with
            | Some { date = None; _ } -> cases
            | _ ->
                cases
                @ [ { date = None; case_cost = fallback; case_promotion = None } ]
          in
          let priced = with_promotions cases in
          if dated && collect then
            ( fallback,
              None,
              Some { provider_id; model_id; cases = priced } )
          else
            let now =
              List.find_opt
                (fun (item : date_case) ->
                  match item.date with
                  | None -> true
                  | Some date -> matches_date date today)
                priced
            in
            ( (match now with
               | Some item -> item.case_cost
               | None -> fallback),
              Option.bind now (fun item -> item.case_promotion),
              None ))

(* Bundled ai catalog tool-update kinds by provider/model
   (packages/ai/src/providers/catalog/*.json). Only these
   provider routes carry them; other hosts of the same protocol
   fold tool changes. *)
let bundled_tool_updates provider_id model_id =
  let all = [ "add"; "remove"; "replace" ] in
  let anthropic_models =
    [
      "claude-fable-5"; "claude-fable-5-1"; "claude-fable-5-2";
      "claude-haiku-5-5"; "claude-opus-4-8"; "claude-opus-5";
      "claude-opus-5-5"; "claude-sonnet-5-5";
    ]
  in
  let openai_models =
    [
      "gpt-5.6"; "gpt-5.6-cyber"; "gpt-5.6-luna"; "gpt-5.6-sol";
      "gpt-5.6-terra"; "gpt-6-astra"; "gpt-6-astra-healthcare";
      "gpt-6-cyber"; "gpt-6-luna"; "gpt-6-sol"; "gpt-6.1-sol";
      "gpt-6.1-sol-healthcare"; "gpt-6.1-terra"; "gpt-6.2-astra";
      "gpt-6.2-astra-healthcare"; "gpt-6.2-sol";
      "gpt-6.2-sol-healthcare"; "gpt-6.3-astra";
      "gpt-6.3-astra-healthcare"; "gpt-daybreak-blue-latest";
      "gpt-daybreak-red-latest";
    ]
  in
  match provider_id with
  | "anthropic" when List.mem model_id anthropic_models -> all
  | "openai" when List.mem model_id openai_models -> all
  | "opencode" ->
      if model_id = "kimi-k3" then [ "add" ]
      else if
        List.mem model_id anthropic_models
        || List.mem model_id
             [
               "gpt-5.6-luna"; "gpt-5.6-sol"; "gpt-5.6-terra";
               "gpt-6-astra"; "gpt-6-luna"; "gpt-6-sol"; "gpt-6.1-sol";
               "gpt-6.2-astra"; "gpt-6.2-sol"; "gpt-6.3-astra";
               "gemini-4-argon"; "gemini-4-carbon";
               "gemini-4-hydrogen"; "gemini-4-neon";
             ]
      then all
      else []
  | _ -> []

type route = {
  package : string option;
  base_url : string option;
  effort_updates : bool option;
  system_updates : bool option;
  (* models-dev.ts route freeform: api.capabilities.tools.freeform
     filtered to known formats. *)
  freeform : string list option;
  (* models-dev.ts route compatibility: api.compatibility
     reasoning_field / max_tokens_field / media_input. *)
  compatibility : Json.t option;
}

let known_freeform_formats formats =
  List.filter (fun f -> List.mem f [ "text"; "lark"; "regex" ]) formats

let ends_with suffix value =
  let len = String.length value and slen = String.length suffix in
  len >= slen && String.sub value (len - slen) slen = suffix

(* route() in models-dev.ts. loadable(): a newer catalog may name
   @opencode/ai entrypoints this build does not ship; those count as
   no package. The unknown-name set the original collects for its
   warning is not surfaced here. *)
let decode_route ~provider_id ~model_id ~type_ ~recommended model =
  match field "api" model with
  | Some (Json.Object apis) ->
      let entries =
        List.filter_map
          (fun (protocol, entry) ->
            match entry with
            | Json.Object _ -> Some (protocol, entry)
            | _ -> None)
          apis
      in
      let sdk entry name =
        Option.bind (field "sdk" entry) (field_string name)
      in
      let loadable entry =
        match sdk entry "opencodeai" with
        | None -> None
        | Some name ->
            let normalized =
              if
                String.length name >= 16
                && String.sub name 0 16 = "@opencode-ai/ai/"
              then "@opencode/" ^ String.sub name 13 (String.length name - 13)
              else name
            in
            if
              String.length normalized >= 13
              && String.sub normalized 0 13 = "@opencode/ai/"
              && not (Provider_packages.mem_all normalized)
            then None
            else Some name
      in
      (* models-dev.ts route package: opencodeai ?? (aisdk &&
         (AISDKNative.native(aisdk, {providerID, modelID, shape})
         ?? aisdk(aisdk))). *)
      let package_of protocol entry =
        match loadable entry with
        | Some _ as value -> value
        | None ->
            Option.map
              (fun name ->
                let npm =
                  if String.length name >= 7 && String.sub name 0 7 = "aisdk:"
                  then String.sub name 7 (String.length name - 7)
                  else name
                in
                let shape =
                  match protocol with
                  | "responses" -> Some Aisdk_native.Responses
                  | "chat-completions" -> Some Aisdk_native.Completions
                  | _ -> None
                in
                match
                  Aisdk_native.native
                    {
                      Aisdk_native.provider_id;
                      canonical = None;
                      model_id = Some model_id;
                      shape;
                    }
                    npm
                with
                | Some native -> native
                | None -> "aisdk:" ^ npm)
              (sdk entry "aisdk")
      in
      let base_url entry =
        match field_string "base_url" entry with
        | Some "" | None -> None
        | Some _ as value -> value
      in
      if type_ = "realtime" then
        (* models-dev.ts voices: the first api key is the voice api
           (live / realtime / bidi-generate-content); keep it in
           package so voice offered() can match engines. *)
        match entries with
        | (protocol, entry) :: _ ->
            Some { package = Some protocol; base_url = base_url entry; effort_updates = None; system_updates = None; freeform = None; compatibility = None }
        | [] -> None
      else
        let suffix = if type_ = "speech" then "/speech" else "/" ^ type_ ^ "s" in
        let eligible (protocol, entry) =
          if type_ = "chat" then package_of protocol entry <> None
          else
            match loadable entry with
            | Some name -> ends_with suffix name
            | None -> false
        in
        let preferred =
          if provider_id = "google-vertex" then None
          else
            match recommended with
            | Some protocol ->
                List.find_opt
                  (fun entry -> fst entry = protocol && eligible entry)
                  entries
            | None -> None
        in
        let chosen =
          match preferred with
          | Some _ as value -> value
          | None -> List.find_opt eligible entries
        in
        Option.map
          (fun (protocol, entry) ->
            {
              package = package_of protocol entry;
              base_url = base_url entry;
              (* models-dev.ts: only api.capabilities.effort_updates
                 === true sets supportsEffortUpdates; unset/false
                 keeps protocol model-id detection. *)
              effort_updates =
                (match
                   Option.bind (field "capabilities" entry)
                     (field_bool "effort_updates")
                 with
                 | Some true -> Some true
                 | _ -> None);
              system_updates =
                (match
                   Option.bind (field "capabilities" entry)
                     (field_bool "system_updates")
                 with
                 | Some true -> Some true
                 | _ -> None);
              freeform =
                Option.map known_freeform_formats
                  (Option.bind
                     (Option.bind (field "capabilities" entry)
                        (field "tools"))
                     (field_string_list "freeform"));
              compatibility =
                (let compat = field "compatibility" entry in
                 let fields =
                   (match Option.bind compat (field_string "reasoning_field") with
                    | Some value -> [ ("reasoningField", Json.String value) ]
                    | None -> [])
                   @ (match
                        Option.bind compat (field_string "max_tokens_field")
                      with
                      | Some ("max_completion_tokens" | "max_tokens" as value) ->
                          [ ("maxTokensField", Json.String value) ]
                      | _ -> [])
                   @ (match Option.bind compat (field_string "media_input") with
                      | Some ("assets" | "state" | "root" as value) ->
                          [ ("mediaInput", Json.String value) ]
                      | _ -> [])
                 in
                 if fields = [] then None else Some (Json.Object fields));
            })
          chosen
  | _ -> None

let decode_source_model ~collect ~today ~provider_id value =
  match
    ( field_string "id" value,
      field_string "type" value,
      field_string "name" value,
      field_string "release_date" value,
      field "modalities" value,
      field "capabilities" value,
      field "api" value )
  with
  | Some id, Some type_, Some name, Some release_date, Some modalities_json,
    Some capabilities_json, Some (Json.Object _) ->
      if not (List.mem type_ model_types) then None
      else
        let input = field_string_list "input" modalities_json in
        let output = field_string_list "output" modalities_json in
        let tools =
          Option.bind (field "tools" capabilities_json) (field_bool "supported")
        in
        let reasoning = field "reasoning" capabilities_json in
        (match (input, output, tools, reasoning) with
         | Some input, Some output, Some tools, Some reasoning ->
             let recommended =
               match field "recommended_api" value with
               | Some (Json.String protocol) -> Some protocol
               | _ -> None
             in
             Option.map
               (fun route ->
                 let limit = field "limit" value in
                 (* models-dev.ts: variants are spelled for the
                    route's package from the reasoning support. *)
                 let variants =
                   Variant.resolve
                     ~supports:(Variant.supports reasoning)
                     {
                       Variant.provider_id;
                       id;
                       model_id = Some id;
                       package = route.package;
                       limit_output =
                         Option.value
                           (Option.bind limit (field_int "output"))
                           ~default:0;
                     }
                   |> List.map (fun (v : Variant.variant) ->
                          ({
                             id = v.id;
                             settings = v.settings;
                             headers = None;
                             body = v.body;
                           }
                            : variant))
                 in
                 let status =
                   match field_string "status" value with
                   | Some ("alpha" | "beta" | "deprecated" as status) -> status
                   | _ -> "active"
                 in
                 let base_cost = decode_cost (field "cost" value) in
                 let promotion, date_cost =
                   base_promotion ~collect ~today ~provider_id ~model_id:id
                     ~source_cost:(field "cost" value) base_cost
                 in
                 ( route,
                   {
                     id;
                     model_id = id;
                     provider_id;
                     canonical = None;
                     type_;
                     family = field_string "family" value;
                     name;
                     package = route.package;
                     settings =
                       with_prompt_cache_compatibility
                         (Option.map
                            (fun url ->
                              Json.Object [ ("baseURL", Json.String url) ])
                            route.base_url)
                         route.compatibility;
                     headers = None;
                     body = None;
                     capabilities =
                       {
                         tools;
                         input = modalities input;
                         output = modalities output;
                         temperature =
                           field_bool "temperature" capabilities_json;
                         reasoning_updates = route.effort_updates;
                         reasoning_block_binding = None;
                         tools_async =
                           Option.bind (field "tools" capabilities_json)
                             (field_bool "async");
                         tools_freeform = route.freeform;
                         tools_updates =
                           bundled_tool_updates provider_id id;
                         system_updates = route.system_updates;
                       };
                     variants;
                     released = released_ms release_date;
                     cost = base_cost;
                     promotion;
                     status;
                     enabled = true;
                     speed =
                       (match
                          Option.bind (field "experimental" value)
                            (field "speed")
                        with
                        | Some speed -> (
                            match
                              ( field_string "base" speed,
                                field_string "id" speed,
                                field_bool "faster" speed )
                            with
                            | Some base, Some speed_id, Some faster ->
                                Some (base, speed_id, faster)
                            | _ -> None)
                        | None -> None);
                     limit_context =
                       Option.value
                         (Option.bind limit (field_int "context"))
                         ~default:0;
                     limit_input = Option.bind limit (field_int "input");
                     limit_output =
                       Option.value
                         (Option.bind limit (field_int "output"))
                         ~default:0;
                   },
                   date_cost ))
               (decode_route ~provider_id ~model_id:id ~type_ ~recommended value)
         | _ -> None)
  | _ -> None

let most_common values =
  let counts =
    List.fold_left
      (fun acc value ->
        match List.assoc_opt value acc with
        | Some count -> (value, count + 1) :: List.remove_assoc value acc
        | None -> (value, 1) :: acc)
      [] values
  in
  match
    List.fold_left
      (fun best (value, count) ->
        match best with
        | Some (_, best_count) when best_count >= count -> best
        | _ -> Some (value, count))
      None counts
  with
  | Some (value, _) -> Some value
  | None -> None

let decode_source_provider ~collect ~today value =
  match
    ( field_string "id" value,
      field_string "name" value,
      field_string_list "env" value,
      field "models" value )
  with
  | Some id, Some name, Some environment, Some (Json.Object models) ->
      if id = "openai-codex" || id = "openai-chatgpt" then None
      else
        let decoded =
          List.filter_map
            (fun (_, model) ->
              decode_source_model ~collect ~today ~provider_id:id model)
            models
        in
        let sources = List.map (fun (route, model, _) -> (route, model)) decoded in
        let date_costs = List.filter_map (fun (_, _, dc) -> dc) decoded in
        if sources = [] then None
        else
          let packaged =
            List.filter_map (fun (route, _) -> route.package) sources
          in
          (match most_common packaged with
           | None -> None
           | Some package ->
               let urls =
                 List.filter_map
                   (fun (route, _) ->
                     Option.map (fun _ -> route.base_url) route.package)
                   sources
               in
               let base_url =
                 if List.for_all (fun url -> url <> None) urls then
                   most_common (List.filter_map Fun.id urls)
                 else None
               in
               let models =
                 List.map
                   (fun (route, (model : model_info)) ->
                     (* models-dev.ts modelInfo: per-model settings
                        are the differing baseURL plus, only for the
                        compatible packages, the real host id so
                        requests and saved provider state carry it.
                        Other packages (openai/responses,
                        openai-compatible/responses, ...) get no
                        provider setting. *)
                     let settings =
                       with_prompt_cache_compatibility
                         (let fields =
                            match (route.base_url, base_url) with
                            | Some url, Some provider_url
                              when url = provider_url ->
                                []
                            | Some url, _ -> [ ("baseURL", Json.String url) ]
                            | None, _ -> []
                          in
                          let fields =
                            match route.package with
                            | Some package
                              when package
                                   = "@opencode/ai/providers/openai-compatible"
                                   || package
                                      = "@opencode/ai/providers/anthropic-compatible"
                              ->
                                fields @ [ ("provider", Json.String id) ]
                            | _ -> fields
                          in
                          match fields with
                          | [] -> None
                          | fields -> Some (Json.Object fields))
                         route.compatibility
                     in
                     {
                       model with
                       package =
                         (if route.package = Some package then None
                          else route.package);
                       settings;
                     })
                   sources
               in
               Some
                 ( {
                   provider =
                     {
                       (empty_provider id) with
                       name;
                       activation = Auto;
                       package;
                       settings =
                         Option.map
                           (fun url ->
                             Json.Object [ ("baseURL", Json.String url) ])
                           base_url;
                     };
                   models;
                   environment;
                 },
                   date_costs ))
  | _ -> None

(* --- v1 conversion (models-dev/v1.ts, simplified) --- *)

let is_v1_provider value = field_string "npm" value <> None

let convert_v1_provider value =
  match
    ( field_string "id" value,
      field_string "name" value,
      field_string_list "env" value,
      field_string "npm" value,
      field "models" value )
  with
  | Some id, Some name, Some environment, Some npm, Some (Json.Object models) ->
      let provider_api = field_string "api" value in
      let convert (key, model) =
        match
          ( field_string "id" model,
            field_string "name" model,
            field_string "release_date" model )
        with
        | Some model_id, Some model_name, Some release_date ->
            let model_provider = field "provider" model in
            let package =
              Option.value
                (Option.bind model_provider (field_string "npm"))
                ~default:npm
            in
            let api_url =
              match Option.bind model_provider (field_string "api") with
              | Some _ as url -> url
              | None -> provider_api
            in
            let modalities_json = field "modalities" model in
            let input =
              Option.value
                (Option.bind modalities_json (field_string_list "input"))
                ~default:[ "text" ]
            in
            let output =
              Option.value
                (Option.bind modalities_json (field_string_list "output"))
                ~default:[ "text" ]
            in
            let cost =
              match field "cost" model with
              | Some cost ->
                  let cache =
                    Json.Object
                      (opt_field "read" json_number
                         (field_float "cache_read" cost)
                       @ opt_field "write" json_number
                           (field_float "cache_write" cost))
                  in
                  let input =
                    Json.Object
                      (opt_field "price" json_number
                         (field_float "input" cost)
                       @ [ ("cache", cache) ])
                  in
                  let output =
                    Json.Object
                      (opt_field "price" json_number
                         (field_float "output" cost))
                  in
                  Json.Object
                    [
                      ( "text",
                        Json.Object [ ("input", input); ("output", output) ]
                      );
                    ]
              | None -> Json.Null
            in
            let converted =
              Json.Object
                ([
                   ("id", Json.String model_id);
                   ( "type",
                     Json.String
                       (Option.value (field_string "type" model)
                          ~default:"chat") );
                   ("name", Json.String model_name);
                   ("release_date", Json.String release_date);
                   ( "modalities",
                     Json.Object
                       [
                         ( "input",
                           Json.Array (List.map (fun s -> Json.String s) input)
                         );
                         ( "output",
                           Json.Array
                             (List.map (fun s -> Json.String s) output) );
                       ] );
                   ( "capabilities",
                     Json.Object
                       ([
                         ( "tools",
                           Json.Object
                             [
                               ( "supported",
                                 Json.Bool
                                   (Option.value
                                      (field_bool "tool_call" model)
                                      ~default:true) );
                             ] );
                         ( "reasoning",
                           Json.Object
                             [
                               ( "supported",
                                 Json.Bool
                                   (Option.value
                                      (field_bool "reasoning" model)
                                      ~default:false) );
                             ] );
                        ]
                        @ opt_field "temperature"
                            (fun value -> Json.Bool value)
                            (field_bool "temperature" model)) );
                   ( "api",
                     Json.Object
                       [
                         ( "chat-completions",
                           Json.Object
                             (opt_field "base_url"
                                (fun url -> Json.String url)
                                api_url
                              @ [
                                  ( "sdk",
                                    Json.Object
                                      [ ("aisdk", Json.String package) ] );
                                ]) );
                       ] );
                 ]
                 @ opt_field "family" (fun s -> Json.String s)
                     (field_string "family" model)
                 @ opt_field "status" (fun s -> Json.String s)
                     (field_string "status" model)
                 @ opt_field "limit" Fun.id (field "limit" model)
                 @ (if cost = Json.Null then [] else [ ("cost", cost) ]))
            in
            Some (key, converted)
        | _ -> None
      in
      Some
        (Json.Object
           [
             ("id", Json.String id);
             ("name", Json.String name);
             ( "env",
               Json.Array (List.map (fun s -> Json.String s) environment) );
             ("models", Json.Object (List.filter_map convert models));
           ])
  | _ -> None

(* decodeSnapshot: a catalog object keyed by provider id. Providers or
   models that do not decode are skipped, never failing the catalog. *)
let decode_catalog_collect ~collect ~today = function
  | Json.Object providers ->
      let decoded =
        List.filter_map
          (fun (_, value) ->
            let value =
              if is_v1_provider value then
                Option.value (convert_v1_provider value) ~default:Json.Null
              else value
            in
            decode_source_provider ~collect ~today value)
          providers
      in
      ( List.map fst decoded,
        List.concat_map snd decoded )
  | _ -> ([], [])

(* decodeSnapshot: normalize without collecting date costs, so
   promotions resolve for [today] (the current UTC day). *)
let decode_catalog ?(today = utc_day ()) value =
  fst (decode_catalog_collect ~collect:false ~today value)

(* decodeSnapshotForCompile: normalize collecting date costs; the
   snapshots carry deterministic placeholder costs/promotions and
   the runtime applies the cases for the current UTC day. *)
let decode_catalog_for_compile ?(today = utc_day ()) value =
  decode_catalog_collect ~collect:true ~today value

(* --- sharded catalog decode (memory red line) ---
   The bundled catalog is 11MB of JSON; parsing it into one Json
   tree before decoding peaked at ~96MB RSS (tree + decoded
   catalog + heap slack), most of it garbage the moment decode
   finished. Instead scan the top-level object for provider value
   spans (string/comment aware, no allocation beyond the span
   list) and parse+decode one provider at a time: the largest
   provider is ~0.8MB of JSON, so peak tracks the live catalog
   plus one small tree. Any scan/parse anomaly falls back to the
   whole-tree parse, preserving errors and JSONC behavior. *)

exception Scan_fail

let scan_spans text ~kind =
  let len = String.length text in
  let pos = ref 0 in
  let peek () = if !pos < len then text.[!pos] else '\000' in
  let rec skip_ws () =
    if !pos < len then
      match text.[!pos] with
      | ' ' | '\t' | '\n' | '\r' ->
          incr pos;
          skip_ws ()
      | '/' when !pos + 1 < len && text.[!pos + 1] = '/' ->
          while !pos < len && text.[!pos] <> '\n' do
            incr pos
          done;
          skip_ws ()
      | '/' when !pos + 1 < len && text.[!pos + 1] = '*' ->
          pos := !pos + 2;
          let rec close () =
            if !pos + 1 >= len then raise Scan_fail
            else if text.[!pos] = '*' && text.[!pos + 1] = '/' then
              pos := !pos + 2
            else begin
              incr pos;
              close ()
            end
          in
          close ();
          skip_ws ()
      | _ -> ()
  in
  let skip_string () =
    (* pos at opening quote *)
    incr pos;
    let rec loop () =
      if !pos >= len then raise Scan_fail
      else
        match text.[!pos] with
        | '"' -> incr pos
        | '\\' -> pos := !pos + 2; loop ()
        | _ -> incr pos; loop ()
    in
    loop ()
  in
  let rec skip_value () =
    skip_ws ();
    match peek () with
    | '"' -> skip_string ()
    | '{' | '[' as open_char ->
        let close_char = if open_char = '{' then '}' else ']' in
        incr pos;
        skip_ws ();
        if peek () = close_char then incr pos
        else begin
          let rec elements () =
            if open_char = '{' then begin
              skip_ws ();
              if peek () <> '"' then raise Scan_fail;
              skip_string ();
              skip_ws ();
              if peek () <> ':' then raise Scan_fail;
              incr pos
            end;
            skip_value ();
            skip_ws ();
            match peek () with
            | ',' ->
                incr pos;
                skip_ws ();
                if peek () = close_char then incr pos else elements ()
            | c when c = close_char -> incr pos
            | _ -> raise Scan_fail
          in
          elements ()
        end
    | '\000' -> raise Scan_fail
    | _ ->
        (* number / true / false / null: up to a delimiter *)
        while
          !pos < len
          &&
          match text.[!pos] with
          | ',' | '}' | ']' | ' ' | '\t' | '\n' | '\r' -> false
          | _ -> true
        do
          incr pos
        done
  in
  try
    skip_ws ();
    let open_char, close_char =
      match kind with `Object -> ('{', '}') | `Array -> ('[', ']')
    in
    if peek () <> open_char then raise Scan_fail;
    incr pos;
    skip_ws ();
    let spans = ref [] in
    if peek () = close_char then incr pos
    else begin
      let rec elements () =
        if kind = `Object then begin
          skip_ws ();
          if peek () <> '"' then raise Scan_fail;
          skip_string ();
          skip_ws ();
          if peek () <> ':' then raise Scan_fail;
          incr pos
        end;
        skip_ws ();
        let start = !pos in
        skip_value ();
        spans := (start, !pos) :: !spans;
        skip_ws ();
        match peek () with
        | ',' ->
            incr pos;
            skip_ws ();
            if peek () = close_char then incr pos else elements ()
        | c when c = close_char -> incr pos
        | _ -> raise Scan_fail
      in
      elements ()
    end;
    skip_ws ();
    if !pos <> len then raise Scan_fail;
    Some (List.rev !spans)
  with Scan_fail -> None

let decode_catalog_text_collect ?(today = utc_day ()) ~collect text =
  let whole () =
    match Json.parse text with
    | Ok (Json.Object providers as value) ->
        let catalog, date_costs =
          decode_catalog_collect ~collect ~today value
        in
        Ok (catalog, date_costs, List.length providers)
    | Ok _ -> Ok ([], [], -1)
    | Error error -> Error error
  in
  match scan_spans text ~kind:`Object with
  | None -> whole ()
  | Some spans ->
      (* Decode provider by provider so each Json tree is garbage
         before the next one is parsed. A minor collection after
         large providers keeps their trees out of the major heap. *)
      let rec loop catalog date_costs = function
        | [] -> Some (List.rev catalog, List.concat (List.rev date_costs))
        | (start, stop) :: rest -> (
            match Json.parse (String.sub text start (stop - start)) with
            | Error _ -> None
            | Ok value ->
                let value =
                  if is_v1_provider value then
                    Option.value (convert_v1_provider value)
                      ~default:Json.Null
                  else value
                in
                let decoded = decode_source_provider ~collect ~today value in
                if stop - start > 262144 then Gc.minor ();
                match decoded with
                | Some (snapshot, costs) ->
                    loop (snapshot :: catalog) (costs :: date_costs) rest
                | None -> loop catalog date_costs rest)
      in
      (match loop [] [] spans with
       | Some (catalog, date_costs) ->
           Ok (catalog, date_costs, List.length spans)
       | None -> whole ())

let decode_catalog_text text =
  match decode_catalog_text_collect ~collect:false text with
  (* runtime catalogs stay resident: share repeated substructure
     (Hashcons_obj; ~12.7 -> ~2.9 MB for the bundled snapshot) *)
  | Ok (catalog, _, _) -> Ok (Hashcons_obj.share catalog)
  | Error error -> Error error

(* --- streamed catalog decode (--mem 64 and below) ---
   [decode_catalog_text] still needs the whole 11 MB JSON text
   resident, and shares only after the ~12.7 MB unshared catalog
   exists: a ~34 MB heap high-water mark on a cold start, which by
   itself breaks a 64 MB budget. Reading the members of the top
   level object/array straight from a channel (gzip's stdout, a
   cache file) and sharing each provider as it is decoded keeps
   only one provider's text and tree plus the shared catalog live.
   [None] on anything unusual (comments, truncation, a member that
   does not parse); callers then fall back to the text path. *)
exception Stream_fail

(* --mem 32 and below (set by Cli before the catalog loads): keep
   only providers the user can actually use -- configured,
   connected, or with an environment key set -- instead of all
   ~330. Applied as each provider is decoded, so the dropped ones
   are never resident. The decoded-catalog cache is not written
   while a filter is set (it must stay complete for other tiers). *)
let snapshot_filter : (snapshot -> bool) option ref = ref None

let keep_snapshot s =
  match !snapshot_filter with None -> true | Some f -> f s

let stream_members ic ~kind ~(want : string option -> bool)
    (f : string option -> string -> unit) =
  let chunk = 65536 in
  let buf = Bytes.create chunk in
  let len = ref 0 and pos = ref 0 and eof = ref false in
  let acc = Buffer.create chunk in
  let capturing = ref false in
  let peek () =
    if !pos >= !len && not !eof then begin
      len := input ic buf 0 chunk;
      pos := 0;
      if !len = 0 then eof := true
    end;
    if !eof then '\000' else Bytes.unsafe_get buf !pos
  in
  let next () =
    let c = peek () in
    if !eof then raise Stream_fail;
    incr pos;
    if !capturing then Buffer.add_char acc c;
    c
  in
  let rec skip_ws () =
    match peek () with
    | ' ' | '\t' | '\n' | '\r' -> ignore (next ()); skip_ws ()
    | '/' -> raise Stream_fail
    | _ -> ()
  in
  let rec string_body () =
    match next () with
    | '"' -> ()
    | '\\' -> ignore (next ()); string_body ()
    | _ -> string_body ()
  in
  let skip_value () =
    skip_ws ();
    match peek () with
    | '"' -> ignore (next ()); string_body ()
    | '{' | '[' ->
        ignore (next ());
        let depth = ref 1 in
        while !depth > 0 do
          match next () with
          | '"' -> string_body ()
          | '{' | '[' -> incr depth
          | '}' | ']' -> decr depth
          | _ -> ()
        done
    | '\000' -> raise Stream_fail
    | _ ->
        while
          match peek () with
          | ',' | '}' | ']' | ' ' | '\t' | '\n' | '\r' | '\000' -> false
          | _ -> true
        do
          ignore (next ())
        done
  in
  let key_buf = Buffer.create 64 in
  let read_key () =
    if peek () <> '"' then raise Stream_fail;
    ignore (next ());
    Buffer.clear key_buf;
    let rec loop () =
      match next () with
      | '"' -> ()
      | '\\' -> raise Stream_fail
      | c -> Buffer.add_char key_buf c; loop ()
    in
    loop ();
    Buffer.contents key_buf
  in
  let open_char, close_char =
    match kind with `Object -> ('{', '}') | `Array -> ('[', ']')
  in
  try
    skip_ws ();
    if next () <> open_char then raise Stream_fail;
    skip_ws ();
    if peek () = close_char then ignore (next ())
    else begin
      let continue = ref true in
      while !continue do
        let key =
          if kind = `Object then begin
            skip_ws ();
            let k = read_key () in
            skip_ws ();
            if next () <> ':' then raise Stream_fail;
            Some k
          end
          else None
        in
        skip_ws ();
        let keep = want key in
        Buffer.clear acc;
        capturing := keep;
        skip_value ();
        capturing := false;
        if keep then f key (Buffer.contents acc);
        skip_ws ();
        match next () with
        | ',' -> ()
        | c when c = close_char -> continue := false
        | _ -> raise Stream_fail
      done
    end;
    skip_ws ();
    if not (peek () = '\000' && !eof) then raise Stream_fail;
    true
  with Stream_fail | Failure _ | Invalid_argument _ -> false

(* the provider-keyed models.dev object (bundled snapshot, fetched
   body), decoded and shared provider by provider. [keep] filters
   providers by id before they are parsed. *)
let decode_catalog_channel ?(today = utc_day ()) ?(keep = fun _ -> true) ic =
  let share = Hashcons_obj.sharer () in
  let acc = ref [] in
  let ok =
    stream_members ic ~kind:`Object
      ~want:(function Some id -> keep id | None -> true)
      (fun _ text ->
        match Json.parse text with
        | Error _ -> raise Stream_fail
        | Ok value ->
            let value =
              if is_v1_provider value then
                Option.value (convert_v1_provider value) ~default:Json.Null
              else value
            in
            (match decode_source_provider ~collect:false ~today value with
             | Some (snapshot, _) when keep_snapshot snapshot ->
                 acc := Hashcons_obj.share_with share snapshot :: !acc
             | Some _ -> ()
             | None -> ());
            if String.length text > 262144 then Gc.minor ();
            Thread.yield ())
  in
  if ok then Some (List.rev !acc) else None

(* plugin/models-dev.ts snapshots(): deprecated aliases and models,
   non-text chat models, and Bedrock profile-only models are dropped. *)
let bedrock_profile_only_ids =
  [
    "amazon.nova-2-lite-v1:0";
    "anthropic.claude-fable-5";
    "anthropic.claude-fable-5-1";
    "anthropic.claude-haiku-4-5-20251001-v1:0";
    "anthropic.claude-haiku-5-5";
    "anthropic.claude-opus-4-1-20250805-v1:0";
    "anthropic.claude-opus-4-5-20251101-v1:0";
    "anthropic.claude-opus-4-7";
    "anthropic.claude-opus-4-8";
    "anthropic.claude-opus-5";
    "anthropic.claude-sonnet-4-5-20250929-v1:0";
    "anthropic.claude-sonnet-5";
    "anthropic.claude-sonnet-5-5";
    "deepseek.r1-v1:0";
    "meta.llama4-maverick-17b-instruct-v1:0";
    "meta.llama4-scout-17b-instruct-v1:0";
    "mistral.pixtral-large-2502-v1:0";
    "writer.palmyra-x4-v1:0";
    "writer.palmyra-x5-v1:0";
  ]

let prepare catalog =
  catalog
  |> List.filter (fun snapshot ->
         snapshot.provider.id <> "azure-cognitive-services"
         && snapshot.provider.id <> "google-vertex-anthropic")
  |> List.map (fun snapshot ->
         {
           snapshot with
           models =
             List.filter
               (fun (model : model_info) ->
                 model.status <> "deprecated"
                 && (model.type_ <> "chat" || supports_text model)
                 && not
                      (snapshot.provider.id = "amazon-bedrock"
                      && List.mem model.model_id bedrock_profile_only_ids))
               snapshot.models;
         })

(* --- config overlay --- *)

let overlay_cost value =
  let one entry =
    match (field_float "input" entry, field_float "output" entry) with
    | Some input, Some output ->
        let cache = field "cache" entry in
        Some
          {
            tier_size =
              Option.bind (field "tier" entry) (field_int "size");
            input;
            output;
            cache_read =
              Option.value (Option.bind cache (field_float "read")) ~default:0.;
            cache_write =
              Option.value
                (Option.bind cache (field_float "write"))
                ~default:0.;
          }
    | _ -> None
  in
  match value with
  | Json.Array entries -> List.filter_map one entries
  | entry -> Option.to_list (one entry)

let overlay_model ?provider_package provider_id id base (config : Json.t) =
  let model = Option.value base ~default:(empty_model provider_id id) in
  let capabilities =
    match field "capabilities" config with
    | Some caps ->
        {
          tools =
            Option.value (field_bool "tools" caps)
              ~default:model.capabilities.tools;
          input =
            Option.value (field_string_list "input" caps)
              ~default:model.capabilities.input;
          output =
            Option.value (field_string_list "output" caps)
              ~default:model.capabilities.output;
          temperature =
            (match field_bool "temperature" caps with
             | Some _ as value -> value
             | None -> model.capabilities.temperature);
          reasoning_updates = model.capabilities.reasoning_updates;
          reasoning_block_binding = model.capabilities.reasoning_block_binding;
          tools_async = model.capabilities.tools_async;
          tools_freeform =
            (match field_string_list "freeform" caps with
             | Some formats -> Some (known_freeform_formats formats)
             | None -> model.capabilities.tools_freeform);
          tools_updates = model.capabilities.tools_updates;
          system_updates = model.capabilities.system_updates;
        }
    | None -> model.capabilities
  in
  (* model-resolver.ts capabilities(): config compatibility
     supportsEffortUpdates becomes capabilities.reasoning.updates. *)
  let capabilities =
    match
      Option.bind (field "compatibility" config)
        (field_bool "supportsEffortUpdates")
    with
    | Some _ as updates -> { capabilities with reasoning_updates = updates }
    | None -> capabilities
  in
  let capabilities =
    match
      Option.bind (field "compatibility" config)
        (field_bool "supportsAsyncTools")
    with
    | Some _ as async_ -> { capabilities with tools_async = async_ }
    | None -> capabilities
  in
  let capabilities =
    match
      Option.bind (field "compatibility" config)
        (field_bool "supportsThinkingBlockBinding")
    with
    | Some _ as binding ->
        { capabilities with reasoning_block_binding = binding }
    | None -> capabilities
  in
  let capabilities =
    match
      Option.bind (field "compatibility" config)
        (field_bool "supportsSystemUpdates")
    with
    | Some _ as updates -> { capabilities with system_updates = updates }
    | None -> capabilities
  in
  let limit = field "limit" config in
  (* config/plugin/provider.ts: configured reasoning replaces the
     base variants (spelled for the final package); configured
     variants still overlay them, in place. *)
  let base_variants : variant list =
    match Option.bind (field "capabilities" config) (field "reasoning") with
    | Some reasoning ->
        Variant.resolve
          ~supports:(Variant.supports reasoning)
          {
            Variant.provider_id;
            id;
            model_id =
              Some
                (Option.value (field_string "modelID" config)
                   ~default:model.model_id);
            package =
              (match field_string "package" config with
               | Some _ as value -> value
               | None -> (
                   match model.package with
                   | Some _ as value -> value
                   | None -> provider_package));
            limit_output =
              Option.value
                (Option.bind limit (field_int "output"))
                ~default:model.limit_output;
          }
        |> List.map (fun (v : Variant.variant) ->
               ({ id = v.id; settings = v.settings; headers = None; body = v.body }
                 : variant))
    | None ->
        (* provider.ts late transform: a custom model (no catalog
           base, no variants) or a repackaged base respells the
           default effort variants for the final package, so
           ctrl+t cycles low/medium/high even with no configured
           variants/reasoning. Configured variants alone do not
           trigger the respell. *)
        let final_package =
          match field_string "package" config with
          | Some _ as value -> value
          | None -> (
              match model.package with
              | Some _ as value -> value
              | None -> provider_package)
        in
        let respell =
          field "variants" config = None
          && ((base = None && model.variants = [])
             || match base with
                | Some base_model ->
                    base_model.variants <> []
                    && final_package <> base_model.package
                | None -> false)
        in
        if not respell then model.variants
        else
          Variant.resolve
            {
              Variant.provider_id;
              id;
              model_id =
                Some
                  (Option.value (field_string "modelID" config)
                     ~default:model.model_id);
              package = final_package;
              limit_output =
                Option.value
                  (Option.bind limit (field_int "output"))
                  ~default:model.limit_output;
            }
          |> List.map (fun (v : Variant.variant) ->
                 ({ id = v.id; settings = v.settings; headers = None; body = v.body }
                   : variant))
  in
  let variants : variant list =
    match field "variants" config with
    | Some (Json.Object fields) ->
        (* legacy config variants: {<id>: {<settings>}} *)
        let entries =
          List.map
            (fun (variant_id, value) ->
              match value with
              | Json.Object entry
                when List.mem_assoc "settings" entry
                     || List.mem_assoc "headers" entry
                     || List.mem_assoc "body" entry ->
                  Json.Object (("id", Json.String variant_id) :: entry)
              | _ ->
                  Json.Object
                    [
                      ("id", Json.String variant_id);
                      ("settings", value);
                    ])
            fields
        in
        List.fold_left
          (fun (acc : variant list) entry ->
            match field_string "id" entry with
            | None -> acc
            | Some variant_id ->
                if
                  List.exists
                    (fun (variant : variant) -> variant.id = variant_id)
                    acc
                then acc
                else
                  acc
                  @ [
                      ({
                         id = variant_id;
                         settings = field "settings" entry;
                         headers =
                           Option.bind (field "headers" entry)
                             headers_of_json;
                         body = field "body" entry;
                       }
                        : variant);
                    ])
          base_variants entries
    | Some (Json.Array entries) ->
        List.fold_left
          (fun (acc : variant list) entry ->
            match field_string "id" entry with
            | None -> acc
            | Some variant_id ->
                let existing =
                  List.find_opt (fun (variant : variant) -> variant.id = variant_id) acc
                in
                let base_variant =
                  Option.value existing
                    ~default:
                      ({ id = variant_id; settings = None; headers = None; body = None } : variant)
                in
                let updated =
                  {
                    base_variant with
                    settings =
                      merge_overlay base_variant.settings
                        (field "settings" entry);
                    headers =
                      merge_headers base_variant.headers
                        (Option.bind (field "headers" entry) headers_of_json);
                    body =
                      merge_overlay base_variant.body (field "body" entry);
                  }
                in
                if existing = None then acc @ [ updated ]
                else
                  List.map
                    (fun (variant : variant) ->
                      if variant.id = variant_id then updated else variant)
                    acc)
          base_variants entries
    | _ -> base_variants
  in
  {
    model with
    id;
    provider_id;
    model_id =
      Option.value (field_string "modelID" config) ~default:model.model_id;
    type_ = Option.value (field_string "type" config) ~default:model.type_;
    family =
      (match field_string "family" config with
       | Some _ as value -> value
       | None -> model.family);
    name =
      (match field_string "name" config with
       | Some name when name <> "" -> name
       | _ -> model.name);
    package =
      (match field_string "package" config with
       | Some _ as value -> value
       | None -> model.package);
    settings =
      with_prompt_cache_compatibility
        (merge_overlay model.settings (field "settings" config))
        (field "compatibility" config);
    headers =
      merge_headers model.headers
        (Option.bind (field "headers" config) headers_of_json);
    body =
      merge_overlay
        (merge_overlay model.body (field "body" config))
        (match field "realtime" config with
         | Some realtime -> Some (Json.Object [ ("realtime", realtime) ])
         | None -> None);
    capabilities;
    variants;
    released =
      (match field_string "releaseDate" config with
       | Some date -> released_ms (if String.length date = 7 then date ^ "-01" else date)
       | None -> model.released);
    cost =
      (match field "cost" config with
       | Some value -> overlay_cost value
       | None -> model.cost);
    enabled =
      (match field_bool "disabled" config with
       | Some disabled -> not disabled
       | None -> model.enabled);
    limit_context =
      Option.value
        (Option.bind limit (field_int "context"))
        ~default:model.limit_context;
    limit_input =
      (match Option.bind limit (field_int "input") with
       | Some _ as value -> value
       | None -> model.limit_input);
    limit_output =
      Option.value
        (Option.bind limit (field_int "output"))
        ~default:model.limit_output;
  }

let remove_base_url settings =
  match settings with
  | Some (Json.Object fields) ->
      let fields = List.remove_assoc "baseURL" fields in
      if fields = [] then None else Some (Json.Object fields)
  | value -> value

(* AISDKNative.rewrite call sites (provider.ts provider update +
   provider.models.update, model.ts model editor update): a legacy
   AI SDK specifier is replaced by its native package and its
   settings/headers/body/variants translated; builtins are
   Provider.builtinPackages. *)
let rewrite_provider (provider : provider_info) =
  if provider.package = "" then provider
  else
    let target =
      Aisdk_native.rewrite
        {
          Aisdk_native.package = Some provider.package;
          settings = provider.settings;
          headers = provider.headers;
          body = provider.body;
          variants = None;
        }
        {
          Aisdk_native.context =
            {
              provider_id = provider.id;
              canonical = provider.canonical;
              model_id = None;
              shape = None;
            };
          specifier = Some provider.package;
          builtins = Provider_packages.all;
        }
    in
    {
      provider with
      package = Option.value target.package ~default:provider.package;
      settings = target.settings;
      headers = target.headers;
      body = target.body;
    }

let rewrite_model ~provider_package ~provider_canonical
    (model : model_info) =
  let specifier =
    match model.package with
    | Some _ as value -> value
    | None -> if provider_package = "" then None else Some provider_package
  in
  match specifier with
  | None -> model
  | Some specifier ->
      let target =
        Aisdk_native.rewrite
          {
            Aisdk_native.package = model.package;
            settings = model.settings;
            headers = model.headers;
            body = model.body;
            variants =
              Some
                (List.map
                   (fun (variant : variant) ->
                     ({
                        Aisdk_native.id = variant.id;
                        settings = variant.settings;
                        headers = variant.headers;
                        body = variant.body;
                      }
                       : Aisdk_native.variant))
                   model.variants);
          }
          {
            Aisdk_native.context =
              {
                provider_id = model.provider_id;
                canonical =
                  (match model.canonical with
                   | Some _ as value -> value
                   | None -> provider_canonical);
                model_id = Some model.model_id;
                shape = None;
              };
            specifier = Some specifier;
            builtins = Provider_packages.all;
          }
      in
      {
        model with
        package = target.package;
        settings = target.settings;
        headers = target.headers;
        body = target.body;
        variants =
          (match target.variants with
           | Some variants ->
               List.map
                 (fun (variant : Aisdk_native.variant) ->
                   ({
                      id = variant.id;
                      settings = variant.settings;
                      headers = variant.headers;
                      body = variant.body;
                    }
                     : variant))
                 variants
           | None -> model.variants);
      }

(* Applies Config providers/models onto the catalog and returns the
   configured default model reference, if any. A configured provider
   is activation enabled; canonical copies the source provider and
   its models before overlaying. *)
let apply_config catalog (config : Config.t) =
  let configured = Option.value config.providers ~default:[] in
  let find_snapshot id =
    List.find_opt (fun snapshot -> snapshot.provider.id = id) catalog
  in
  let result =
    List.fold_left
      (fun acc (provider_id, (item : Config.provider)) ->
        let current =
          List.find_opt (fun snapshot -> snapshot.provider.id = provider_id) acc
        in
        let source_id =
          Option.value item.canonical
            ~default:
              (match current with
               | Some snapshot ->
                   Option.value snapshot.provider.canonical
                     ~default:provider_id
               | None -> provider_id)
        in
        let source = find_snapshot source_id in
        let changed =
          match (item.canonical, current) with
          | Some canonical, Some snapshot ->
              Some canonical <> snapshot.provider.canonical
          | Some _, None -> true
          | None, _ -> false
        in
        let base_provider, base_models, environment =
          match (changed, source, current) with
          | true, Some source, _ ->
              ( { source.provider with id = provider_id },
                source.models,
                source.environment )
          | _, _, Some current ->
              (current.provider, current.models, current.environment)
          | _, Some source, None when source_id = provider_id ->
              (source.provider, source.models, source.environment)
          | _ -> (empty_provider provider_id, [], [])
        in
        let provider =
          {
            base_provider with
            id = provider_id;
            activation = Enabled;
            canonical =
              (match item.canonical with
               | Some _ as value -> value
               | None -> base_provider.canonical);
            name =
              (match item.name with
               | Some name when name <> "" -> name
               | _ -> base_provider.name);
            package = Option.value item.package ~default:base_provider.package;
            settings =
              with_prompt_cache_compatibility
                (merge_overlay base_provider.settings item.settings)
                item.compatibility;
            headers = merge_headers base_provider.headers item.headers;
            body = merge_overlay base_provider.body item.body;
            identity =
              (match item.identity with
               | Some _ as value -> value
               | None -> base_provider.identity);
          }
        in
        let provider = rewrite_provider provider in
        let environment =
          match item.env with Some env -> env | None -> environment
        in
        let provider_base_url =
          Option.bind item.settings (field_string "baseURL")
        in
        let provider_updates =
          Option.bind item.compatibility
            (field_bool "supportsEffortUpdates")
        in
        let provider_binding =
          Option.bind item.compatibility
            (field_bool "supportsThinkingBlockBinding")
        in
        let models =
          List.map
            (fun (model : model_info) ->
              let model = { model with provider_id } in
              let model =
                match provider_updates with
                | Some _ as updates ->
                    {
                      model with
                      capabilities =
                        { model.capabilities with reasoning_updates = updates };
                    }
                | None -> model
              in
              let model =
                match provider_binding with
                | Some _ as binding ->
                    {
                      model with
                      capabilities =
                        {
                          model.capabilities with
                          reasoning_block_binding = binding;
                        };
                    }
                | None -> model
              in
              if provider_base_url <> None then
                { model with settings = remove_base_url model.settings }
              else model)
            base_models
        in
        let models =
          List.fold_left
            (fun acc (model_id, model_config) ->
              let base =
                let wanted =
                  Option.value (field_string "modelID" model_config)
                    ~default:model_id
                in
                match
                  List.find_opt (fun (model : model_info) -> model.id = wanted) acc
                with
                | Some _ as found -> found
                | None ->
                    (match source with
                     | Some source ->
                         List.find_opt
                           (fun (model : model_info) -> model.id = wanted || model.id = model_id)
                           source.models
                     | None -> None)
              in
              let updated =
                overlay_model ~provider_package:provider.package provider_id
                  model_id base model_config
                |> rewrite_model ~provider_package:provider.package
                     ~provider_canonical:provider.canonical
              in
              List.filter (fun (model : model_info) -> model.id <> model_id) acc @ [ updated ])
            models
            (Option.value item.models ~default:[])
        in
        let snapshot = { provider; models; environment } in
        if List.exists (fun s -> s.provider.id = provider_id) acc then
          List.map
            (fun s -> if s.provider.id = provider_id then snapshot else s)
            acc
        else acc @ [ snapshot ])
      catalog configured
  in
  (result, config.model)

(* --- availability --- *)

let configured_api_key (provider : provider_info) =
  match Option.bind provider.settings (field_string "apiKey") with
  | Some key when key <> "" -> Some key
  | _ -> None

(* Provider.snapshot availability: disabled never, enabled always,
   auto needs a connection. A connection is a stored credential
   (connected_ids), a non-empty env value, or settings.apiKey. *)
let provider_available ~getenv ~connected_ids (snapshot : snapshot) =
  match snapshot.provider.activation with
  | Disabled -> false
  | Enabled -> true
  | Auto ->
      List.mem snapshot.provider.id connected_ids
      || (match snapshot.provider.integration_id with
          | Some integration_id -> List.mem integration_id connected_ids
          | None -> false)
      || configured_api_key snapshot.provider <> None
      || Provider_env.lookup ~getenv
           (Provider_env.credential_env_names snapshot.provider.id
              snapshot.environment)
         <> None

let available_catalog ~getenv ~connected_ids catalog =
  List.filter (provider_available ~getenv ~connected_ids) catalog

let all_models catalog =
  List.concat_map (fun snapshot -> snapshot.models) catalog

let find_model catalog provider_id model_id =
  List.find_opt
    (fun (model : model_info) -> model.provider_id = provider_id && model.id = model_id)
    (all_models catalog)

let preferred_free =
  [ "big-pickle"; "deepseek-v4.1-flash-free"; "muse-spark-1.3-contributor-free" ]

let prefer_free models =
  let free_only =
    models <> []
    && List.for_all
         (fun (model : model_info) ->
           model.provider_id = "opencode"
           && not (List.exists (fun (cost : cost) -> cost.input > 0.) model.cost))
         models
  in
  if not free_only then models
  else
    let picks =
      List.filter_map
        (fun id -> List.find_opt (fun (model : model_info) -> model.id = id) models)
        preferred_free
    in
    picks
    @ List.filter (fun (model : model_info) -> not (List.mem model picks)) models

(* Provider.Settings keys (schema/provider.ts) and the settings a
   model inherits (schema/model.ts picks compaction/cache/encoding).
   nativeSettings drops every key OpenCode reads itself;
   modelSettings drops provider-only keys (core/provider.ts). *)
let provider_settings_keys =
  [
    "timeout";
    "headerTimeout";
    "chunkTimeout";
    "compaction";
    "cache";
    "transport";
    "encoding";
    "tls";
  ]

let model_settings_keys = [ "compaction"; "cache"; "encoding" ]

let omit_settings keys = function
  | Some (Json.Object fields) ->
      Some
        (Json.Object
           (List.filter (fun (name, _) -> not (List.mem name keys)) fields))
  | other -> other

let native_settings settings = omit_settings provider_settings_keys settings

let model_settings settings =
  omit_settings
    (List.filter
       (fun key -> not (List.mem key model_settings_keys))
       provider_settings_keys)
    settings

(* Provider.timeouts (core/provider.ts): invalid values dropped,
   header default 300s (600s for gemini/deepseek families), chunk
   default 900s, total timeout has no default. False disables. *)
let timeout_value settings name =
  match Option.bind settings (field name) with
  | Some (Json.Bool false) -> Some None
  | Some value -> (
      (* HttpTimeout: a positive finite number of ms (fractions
         allowed) or false; 0/negative/invalid drops to default. *)
      match Json.as_float value with
      | Some ms when ms > 0. && Float.is_finite ms ->
          Some (Some (max 1 (int_of_float ms)))
      | _ -> None)
  | None -> None

let provider_timeouts settings family =
  let long_header =
    match family with
    | Some family ->
        let starts prefix =
          String.length family >= String.length prefix
          && String.sub family 0 (String.length prefix) = prefix
        in
        starts "gemini" || starts "deepseek"
    | None -> false
  in
  ( Option.value (timeout_value settings "timeout") ~default:None,
    Option.value (timeout_value settings "headerTimeout")
      ~default:(Some (if long_header then 600_000 else 300_000)),
    Option.value (timeout_value settings "chunkTimeout")
      ~default:(Some 900_000) )

(* A model's speeds are offered only while the base model is enabled
   in the same provider (core/model.ts). *)
let speed_offered catalog (model : model_info) =
  match model.speed with
  | None -> true
  | Some (base, _, _) -> (
      match find_model catalog model.provider_id base with
      | Some base_model -> base_model.enabled
      | None -> false)

(* Model.available: enabled chat models, newest release first. *)
let available_models catalog =
  all_models catalog
  |> List.filter (fun (model : model_info) ->
         model.enabled && model.type_ = "chat" && speed_offered catalog model)
  |> List.sort (fun (left : model_info) (right : model_info) -> compare right.released left.released)
  |> prefer_free

let available_of_types catalog types =
  if types = [] then available_models catalog
  else
    List.concat_map
      (fun type_ ->
        if type_ = "chat" then available_models catalog
        else
          all_models catalog
          |> List.filter (fun (model : model_info) -> model.enabled && model.type_ = type_)
          |> List.sort (fun (left : model_info) (right : model_info) -> compare right.released left.released))
      types

(* Model.default: configured default, then the most recent session's
   model, then the first available text model. Only enabled models
   count for the first two. *)
let default_model catalog ~configured ~recent =
  let enabled provider_id model_id =
    match find_model catalog provider_id model_id with
    | Some model when model.enabled && model.type_ = "chat" -> Some model
    | _ -> None
  in
  let from_configured =
    Option.bind configured (fun (ref : Model_ref.t) ->
        enabled ref.provider_id ref.model_id)
  in
  let from_recent =
    Option.bind recent (fun (provider_id, model_id) ->
        enabled provider_id model_id)
  in
  match from_configured with
  | Some _ as model -> model
  | None -> (
      match from_recent with
      | Some _ as model -> model
      | None -> List.find_opt supports_text (available_models catalog))

(* Model.small: first active text model of the preferred families. *)
let small_model catalog provider_id =
  let models =
    List.filter
      (fun (model : model_info) ->
        model.provider_id = provider_id && model.status = "active"
        && List.exists
             (fun item ->
               String.length item >= 4 && String.sub item 0 4 = "text")
             model.capabilities.input
        && List.exists
             (fun item ->
               String.length item >= 4 && String.sub item 0 4 = "text")
             model.capabilities.output)
      (available_models catalog)
  in
  List.find_map
    (fun family ->
      List.find_opt (fun (model : model_info) -> model.family = Some family) models)
    [ "gpt-luna"; "gemini-flash-lite"; "gemini-flash"; "claude-haiku" ]

(* Model.resolveRef error wording. *)
let resolve_ref catalog input =
  match Model_ref.parse input with
  | Error _ ->
      Error
        (Printf.sprintf
           "Invalid model %S. Use \"providerID/modelID\" or \
            \"providerID/modelID#variant\"."
           input)
  | Ok ref -> (
      let model =
        List.find_opt
          (fun (model : model_info) ->
            model.provider_id = ref.provider_id && model.id = ref.model_id)
          (available_models catalog)
      in
      match model with
      | None ->
          let other =
            List.find_opt
              (fun (model : model_info) ->
                model.provider_id = ref.provider_id
                && model.id = ref.model_id)
              (available_of_types catalog [ "image"; "video"; "decision" ])
          in
          Error
            (match other with
             | Some other ->
                 Printf.sprintf
                   "Model \"%s/%s\" is %s model; subagents need a chat \
                    model. Use the models tool to find one."
                   ref.provider_id ref.model_id
                   (if other.type_ = "image" then "an image"
                    else if other.type_ = "video" then "a video"
                    else "a decision")
             | None ->
                 Printf.sprintf
                   "Model \"%s/%s\" is not available. Use the models tool \
                    to see what is available."
                   ref.provider_id ref.model_id)
      | Some model -> (
          match ref.variant with
          | None -> Ok ref
          | Some variant ->
              if List.exists (fun (v : variant) -> v.id = variant) model.variants then
                Ok ref
              else if model.variants = [] then
                Error
                  (Printf.sprintf
                     "Model \"%s/%s\" has no variants. Omit the variant."
                     ref.provider_id ref.model_id)
              else
                Error
                  (Printf.sprintf
                     "Variant \"%s\" is not available for \"%s/%s\". \
                      Available: %s."
                     variant ref.provider_id ref.model_id
                     (String.concat ", "
                        (List.map (fun (v : variant) -> v.id) model.variants)))))

(* --- snapshot / cache JSON shape --- *)

let activation_to_string = function
  | Auto -> "auto"
  | Enabled -> "enabled"
  | Disabled -> "disabled"

let activation_of_string = function
  | "enabled" -> Enabled
  | "disabled" -> Disabled
  | _ -> Auto

let headers_to_json headers =
  Json.Object (List.map (fun (key, value) -> (key, Json.String value)) headers)

let cost_to_json cost =
  Json.Object
    (opt_field "tier"
       (fun size ->
         Json.Object
           [ ("type", Json.String "context"); ("size", json_number (float_of_int size)) ])
       cost.tier_size
     @ [
         ("input", json_number cost.input);
         ("output", json_number cost.output);
         ( "cache",
           Json.Object
             [
               ("read", json_number cost.cache_read);
               ("write", json_number cost.cache_write);
             ] );
       ])

let variant_to_json (variant : variant) =
  Json.Object
    ([ ("id", Json.String variant.id) ]
     @ opt_field "settings" Fun.id variant.settings
     @ opt_field "headers" headers_to_json variant.headers
     @ opt_field "body" Fun.id variant.body)

(* Model.Info encode order (schema/model.ts): id, modelID,
   providerID, canonical?, type?, family?, name, compatibility?,
   package?, realtime?, settings?, headers?, body?, capabilities,
   variants, experimental?, time, cost, status, enabled, limit. *)
let model_to_json (model : model_info) =
  let compatibility =
    (match Option.bind model.settings (field_string "reasoningField") with
     | Some value -> [ ("reasoningField", Json.String value) ]
     | None -> [])
    @ (match Option.bind model.settings (field_string "maxTokensField") with
       | Some value -> [ ("maxTokensField", Json.String value) ]
       | None -> [])
    @ (match model.capabilities.reasoning_updates with
     | Some updates -> [ ("supportsEffortUpdates", Json.Bool updates) ]
     | None -> [])
    @ (match model.capabilities.reasoning_block_binding with
       | Some binding ->
           [ ("supportsThinkingBlockBinding", Json.Bool binding) ]
       | None -> [])
    @ (match prompt_cache_compatibility model.settings with
       | Some value -> [ ("supportsPromptCacheKey", Json.Bool value) ]
       | None -> [])
    @ (match model.capabilities.system_updates with
       | Some updates -> [ ("supportsSystemUpdates", Json.Bool updates) ]
       | None -> [])
    @ (match Option.bind model.settings (field_string "mediaInput") with
       | Some value -> [ ("mediaInput", Json.String value) ]
       | None -> [])
  in
  let experimental =
    (match model.speed with
     | Some (base, speed_id, faster) ->
         [
           ( "speed",
             Json.Object
               [
                 ("base", Json.String base);
                 ("id", Json.String speed_id);
                 ("faster", Json.Bool faster);
               ] );
         ]
     | None -> [])
    @ (match model.promotion with
       | Some (factor, until) ->
           [
             ( "promotion",
               Json.Object
                 [
                   ("factor", json_number factor);
                   ("until", Json.String until);
                 ] );
           ]
       | None -> [])
  in
  Json.Object
    ([
       ("id", Json.String model.id);
       ("modelID", Json.String model.model_id);
       ("providerID", Json.String model.provider_id);
     ]
     @ opt_field "canonical" (fun s -> Json.String s) model.canonical
     @ [ ("type", Json.String model.type_) ]
     @ opt_field "family" (fun s -> Json.String s)
         (match model.family with Some "" -> None | other -> other)
     @ [ ("name", Json.String model.name) ]
     @ (if compatibility = [] then []
        else [ ("compatibility", Json.Object compatibility) ])
     @ opt_field "package" (fun s -> Json.String s) model.package
     @ opt_field "settings" Fun.id
         (order_settings
            (without_prompt_cache_compatibility model.settings))
     @ opt_field "headers" headers_to_json model.headers
     @ opt_field "body" Fun.id model.body
     @ [
         ( "capabilities",
           Json.Object
             ([
                ("tools", Json.Bool model.capabilities.tools);
              ]
              @ opt_field "freeform"
                  (fun formats ->
                    Json.Array (List.map (fun f -> Json.String f) formats))
                  model.capabilities.tools_freeform
              @ [
                  ( "input",
                    Json.Array
                      (List.map
                         (fun s -> Json.String s)
                         model.capabilities.input) );
                  ( "output",
                    Json.Array
                      (List.map
                         (fun s -> Json.String s)
                         model.capabilities.output) );
                ]
              @ opt_field "temperature"
                  (fun value -> Json.Bool value)
                  model.capabilities.temperature) );
         ("variants", Json.Array (List.map variant_to_json model.variants));
       ]
     @ (if experimental = [] then []
        else [ ("experimental", Json.Object experimental) ])
     @ [
         ("time", Json.Object [ ("released", json_number model.released) ]);
         ("cost", Json.Array (List.map cost_to_json model.cost));
         ("status", Json.String model.status);
         ("enabled", Json.Bool model.enabled);
         ( "limit",
           Json.Object
             ([ ("context", json_number (float_of_int model.limit_context)) ]
              @ opt_field "input"
                  (fun value -> json_number (float_of_int value))
                  model.limit_input
              @ [ ("output", json_number (float_of_int model.limit_output)) ])
         );
       ])

(* Model.snapshot merge (core/model.ts): canonical/package/settings/
   headers/body inherit from the provider. *)
let snapshot_model (provider : provider_info) (model : model_info) =
  {
    model with
    canonical =
      (match provider.canonical with
       | Some _ as canonical -> canonical
       | None -> model.canonical);
    package =
      (match model.package with
       | Some _ as package -> package
       | None ->
           if provider.package = "" then None else Some provider.package);
    (* core/model.ts snapshot merge adds no provider setting; the
       compatible-package host id is stamped at catalog decode
       (models-dev.ts modelInfo) and by the local/gateway discovery
       plugins on their provider settings. *)
    settings =
      merge_overlay (model_settings provider.settings)
        (model_settings model.settings);
    headers = merge_headers provider.headers model.headers;
    body = merge_overlay provider.body model.body;
  }

let snapshot_model_json provider model =
  model_to_json (snapshot_model provider model)

(* Provider.Info encode order (schema/provider.ts): id, canonical?,
   integrationID?, name, activation, package, compatibility?,
   settings?, headers?, body?, experimental?{identity?}. *)
let provider_to_json (provider : provider_info) =
  Json.Object
    ([ ("id", Json.String provider.id) ]
     @ opt_field "canonical" (fun s -> Json.String s) provider.canonical
     @ [
         ( "integrationID",
           Json.String
             (Option.value provider.integration_id ~default:provider.id) );
       ]
     @ [
         ("name", Json.String provider.name);
         ( "activation",
           Json.String (activation_to_string provider.activation) );
         ("package", Json.String provider.package);
       ]
     @ (match prompt_cache_compatibility provider.settings with
        | Some value ->
            [
              ( "compatibility",
                Json.Object [ ("supportsPromptCacheKey", Json.Bool value) ] );
            ]
        | None -> [])
     @ opt_field "settings" Fun.id
         (order_settings
            (without_prompt_cache_compatibility provider.settings))
     @ opt_field "headers" headers_to_json provider.headers
     @ opt_field "body" Fun.id provider.body
     @ opt_field "experimental"
         (fun identity ->
           Json.Object [ ("identity", Json.String identity) ])
         provider.identity)

let snapshot_to_json (snapshot : snapshot) =
  Json.Object
    [
      ("info", provider_to_json snapshot.provider);
      ("models", Json.Array (List.map model_to_json snapshot.models));
      ( "environment",
        Json.Array (List.map (fun s -> Json.String s) snapshot.environment) );
    ]

(* Background model discovery (plugin/provider/local.ts +
   discovery.ts): discovery runs off the startup path and repeats
   every 30 seconds; the models it finds are an overlay of provider
   snapshots replaced/added over the current catalog when a poll
   lands. [discovery_overlay] is the snapshots a discovery pass
   changed or added relative to its base; [apply_discovery_overlay]
   folds them over a (possibly newer) catalog. *)
(* Serialized-form inequality, with cheap short-circuits first:
   discovery stages pass unchanged snapshots through physically,
   and a structurally equal copy serializes identically, so the
   JSON comparison (the semantic arbiter -- it also decides
   NaN-cost snapshots, where structural [<>] always differs)
   only runs for snapshots that actually changed. Serializing
   the whole catalog twice per 30s poll allocated tens of MB
   under the runtime lock and stalled the UI (stutter R2).
   The serialized fields themselves are unchanged. *)
let snapshot_changed (other : snapshot) (snap : snapshot) : bool =
  other != snap
  && (try other <> snap with Invalid_argument _ -> true)
  && Json.to_string (snapshot_to_json other)
     <> Json.to_string (snapshot_to_json snap)

(* Order-sensitive overlay comparison for the poll's changed
   check, same short-circuit discipline as [snapshot_changed]. *)
let discovery_changed (overlay : snapshot list)
    (previous : snapshot list) : bool =
  overlay != previous
  && (try overlay <> previous with Invalid_argument _ -> true)
  && List.map (fun snap -> Json.to_string (snapshot_to_json snap)) overlay
     <> List.map
          (fun snap -> Json.to_string (snapshot_to_json snap))
          previous

let discovery_overlay ~(base : snapshot list) (result : snapshot list) :
    snapshot list =
  let base_by_id = Hashtbl.create (max 16 (List.length base)) in
  List.iter
    (fun (snap : snapshot) ->
      if not (Hashtbl.mem base_by_id snap.provider.id) then
        Hashtbl.replace base_by_id snap.provider.id snap)
    base;
  List.filter
    (fun (snap : snapshot) ->
      match Hashtbl.find_opt base_by_id snap.provider.id with
      | None -> true
      | Some other -> snapshot_changed other snap)
    result

(* One poll's overlay merge (local.ts refresh/attempt +
   ProviderRefresh.start): a provider whose discovery failed
   ([failed] ids) keeps its previous overlay snapshot instead of
   flickering to the catalog fallback the failed pass produced;
   with no previous snapshot the fallback stands. A provider
   absent from the new overlay for any other reason — a
   successful empty list, sign-out, a removed configuration —
   clears its overlay entry, so the catalog snapshot shows
   again. *)
let merge_discovery_overlay ~(previous : snapshot list)
    ~(failed : string list) (overlay : snapshot list) : snapshot list =
  let previous_of id =
    List.find_opt
      (fun (snap : snapshot) -> snap.provider.id = id)
      previous
  in
  let kept =
    List.filter_map
      (fun (snap : snapshot) ->
        if List.mem snap.provider.id failed then
          match previous_of snap.provider.id with
          | Some _ as previous -> previous
          | None -> Some snap
        else Some snap)
      overlay
  in
  let retained =
    List.filter
      (fun (snap : snapshot) ->
        List.mem snap.provider.id failed
        && not
             (List.exists
                (fun (other : snapshot) ->
                  other.provider.id = snap.provider.id)
                overlay))
      previous
  in
  kept @ retained

let apply_discovery_overlay (catalog : snapshot list)
    (overlay : snapshot list) : snapshot list =
  List.fold_left
    (fun catalog (updated : snapshot) ->
      if
        List.exists
          (fun (snap : snapshot) -> snap.provider.id = updated.provider.id)
          catalog
      then
        List.map
          (fun (snap : snapshot) ->
            if snap.provider.id = updated.provider.id then updated else snap)
          catalog
      else catalog @ [ updated ])
    catalog overlay

let catalog_to_json catalog = Json.Array (List.map snapshot_to_json catalog)

(* [Json.to_string (catalog_to_json catalog)], byte for byte, built
   one snapshot at a time: the whole-catalog Json tree was the
   largest transient of a catalog refresh's cache write (tens of
   MB on top of the decoded catalog and the response body). *)
let catalog_to_json_string catalog =
  let buf = Buffer.create (1 lsl 20) in
  Buffer.add_char buf '[';
  List.iteri
    (fun i snapshot ->
      if i > 0 then Buffer.add_char buf ',';
      Json.to_buffer buf (snapshot_to_json snapshot))
    catalog;
  Buffer.add_char buf ']';
  Buffer.contents buf

(* Same bytes, streamed to a channel: no whole-catalog string. *)
let output_catalog_json channel catalog =
  let buf = Buffer.create 65536 in
  output_char channel '[';
  List.iteri
    (fun i snapshot ->
      if i > 0 then output_char channel ',';
      Buffer.clear buf;
      Json.to_buffer buf (snapshot_to_json snapshot);
      Buffer.output_buffer channel buf)
    catalog;
  output_char channel ']'

let cost_of_json value =
  match (field_float "input" value, field_float "output" value) with
  | Some input, Some output ->
      let cache = field "cache" value in
      Some
        {
          tier_size = Option.bind (field "tier" value) (field_int "size");
          input;
          output;
          cache_read =
            Option.value (Option.bind cache (field_float "read")) ~default:0.;
          cache_write =
            Option.value (Option.bind cache (field_float "write")) ~default:0.;
        }
  | _ -> None

let variant_of_json value =
  Option.map
    (fun id ->
      ({
         id;
         settings = field "settings" value;
         headers = Option.bind (field "headers" value) headers_of_json;
         body = field "body" value;
       }
        : variant))
    (field_string "id" value)

let model_of_json value =
  match
    ( field_string "id" value,
      field_string "providerID" value,
      field_string "name" value )
  with
  | Some id, Some provider_id, Some name ->
      let capabilities = field "capabilities" value in
      let limit = field "limit" value in
      Some
        {
          id;
          model_id =
            Option.value (field_string "modelID" value) ~default:id;
          provider_id;
          canonical = field_string "canonical" value;
          type_ = Option.value (field_string "type" value) ~default:"chat";
          family = field_string "family" value;
          name;
          package = field_string "package" value;
          settings =
            with_prompt_cache_compatibility (field "settings" value)
              (field "compatibility" value);
          headers = Option.bind (field "headers" value) headers_of_json;
          body = field "body" value;
          capabilities =
            {
              tools =
                Option.value
                  (Option.bind capabilities (field_bool "tools"))
                  ~default:true;
              input =
                Option.value
                  (Option.bind capabilities (field_string_list "input"))
                  ~default:[ "text"; "image" ];
              output =
                Option.value
                  (Option.bind capabilities (field_string_list "output"))
                  ~default:[ "text" ];
              temperature =
                Option.bind capabilities (field_bool "temperature");
              reasoning_updates =
                Option.bind (field "compatibility" value)
                  (field_bool "supportsEffortUpdates");
              reasoning_block_binding =
                Option.bind (field "compatibility" value)
                  (field_bool "supportsThinkingBlockBinding");
              tools_async =
                Option.bind (field "compatibility" value)
                  (field_bool "supportsAsyncTools");
              tools_freeform =
                Option.map known_freeform_formats
                  (Option.bind capabilities
                     (field_string_list "freeform"));
              tools_updates =
                bundled_tool_updates provider_id id;
              system_updates =
                Option.bind (field "compatibility" value)
                  (field_bool "supportsSystemUpdates");
            };
          variants =
            (match field "variants" value with
             | Some (Json.Array entries) -> List.filter_map variant_of_json entries
             | _ -> []);
          released =
            Option.value
              (Option.bind (field "time" value) (field_float "released"))
              ~default:0.;
          cost =
            (match field "cost" value with
             | Some (Json.Array entries) -> List.filter_map cost_of_json entries
             | _ -> []);
          status =
            Option.value (field_string "status" value) ~default:"active";
          enabled = Option.value (field_bool "enabled" value) ~default:true;
          speed =
            (match Option.bind (field "experimental" value) (field "speed") with
             | Some speed -> (
                 match
                   ( field_string "base" speed,
                     field_string "id" speed,
                     field_bool "faster" speed )
                 with
                 | Some base, Some speed_id, Some faster ->
                     Some (base, speed_id, faster)
                 | _ -> None)
             | None -> None);
          promotion =
            (match
               Option.bind (field "experimental" value) (field "promotion")
             with
             | Some promotion -> (
                 match
                   (field_float "factor" promotion, field_string "until" promotion)
                 with
                 | Some factor, Some until -> Some (factor, until)
                 | _ -> None)
             | None -> None);
          limit_context =
            Option.value (Option.bind limit (field_int "context")) ~default:0;
          limit_input = Option.bind limit (field_int "input");
          limit_output =
            Option.value (Option.bind limit (field_int "output")) ~default:0;
        }
  | _ -> None

let provider_of_json value =
  match (field_string "id" value, field_string "name" value) with
  | Some id, Some name ->
      Some
        {
          id;
          canonical = field_string "canonical" value;
          integration_id = field_string "integrationID" value;
          name;
          activation =
            activation_of_string
              (Option.value (field_string "activation" value) ~default:"auto");
          package = Option.value (field_string "package" value) ~default:"";
          settings =
            with_prompt_cache_compatibility (field "settings" value)
              (field "compatibility" value);
          headers = Option.bind (field "headers" value) headers_of_json;
          body = field "body" value;
          identity = field_string "identity" value;
        }
  | _ -> None

let snapshot_of_json value =
  match
    ( Option.bind (field "info" value) provider_of_json,
      field "models" value )
  with
  | Some provider, Some (Json.Array models) ->
      Some
        {
          provider;
          models = List.filter_map model_of_json models;
          environment =
            Option.value (field_string_list "environment" value) ~default:[];
        }
  | _ -> None

let catalog_of_json = function
  | Json.Array snapshots -> List.filter_map snapshot_of_json snapshots
  | _ -> []

(* Sharded form of catalog_of_json over the snapshot-array text
   (KV cache base): parse+decode one snapshot at a time, and
   validate exactly like Catalog_fetch.is_snapshot_array did on
   the whole tree (info.id string + models array per element).
   [None] when the text is not such an array. *)
let catalog_of_json_text text =
  let valid = function
    | Json.Object _ as item ->
        (match Json.find "info" item with
         | Some (Json.Object _ as info) ->
             Option.is_some
               (Option.bind (Json.find "id" info) Json.as_string)
         | _ -> false)
        && (match Json.find "models" item with
            | Some (Json.Array _) -> true
            | _ -> false)
    | _ -> false
  in
  match scan_spans text ~kind:`Array with
  | None -> None
  | Some spans ->
      let rec loop acc = function
        | [] -> Some (List.rev acc)
        | (start, stop) :: rest -> (
            match Json.parse (String.sub text start (stop - start)) with
            | Ok value when valid value ->
                (* cold-start decode runs on the startup thread
                   beside the TUI loop; yield per provider so a
                   keystroke typed during catalog load echoes
                   instead of queueing behind ~1s of parse *)
                Thread.yield ();
                let snapshot = snapshot_of_json value in
                if stop - start > 262144 then Gc.minor ();
                (match snapshot with
                 | Some snapshot -> loop (snapshot :: acc) rest
                 | None -> loop acc rest)
            | _ -> None)
      in
      loop [] spans

(* [catalog_of_json_text] read from a channel (gunzipped cache
   base), each snapshot shared as decoded; see [stream_members]. *)
let catalog_of_json_channel ic =
  let share = Hashcons_obj.sharer () in
  let acc = ref [] in
  let valid = function
    | Json.Object _ as item ->
        (match Json.find "info" item with
         | Some (Json.Object _ as info) ->
             Option.is_some (Option.bind (Json.find "id" info) Json.as_string)
         | _ -> false)
        && (match Json.find "models" item with
            | Some (Json.Array _) -> true
            | _ -> false)
    | _ -> false
  in
  let ok =
    stream_members ic ~kind:`Array ~want:(fun _ -> true) (fun _ text ->
        match Json.parse text with
        | Ok value when valid value ->
            Thread.yield ();
            (match snapshot_of_json value with
             | Some snapshot when keep_snapshot snapshot ->
                 acc := Hashcons_obj.share_with share snapshot :: !acc
             | Some _ -> ()
             | None -> ());
            if String.length text > 262144 then Gc.minor ()
        | _ -> raise Stream_fail)
  in
  if ok then Some (List.rev !acc) else None

(* --- applying date costs / compiled snapshots --- *)

(* applyDateCosts: the first case matching [today] (or undated)
   replaces the model's cost and promotion, in both the models and
   speeds lists in the original; this replica's snapshot carries
   one list. *)
let apply_date_costs ?(today = utc_day ()) (catalog : catalog)
    (overrides : date_cost list) =
  if overrides = [] then catalog
  else
    let matched =
      List.filter_map
        (fun (override : date_cost) ->
          Option.map
            (fun case -> (override.provider_id, override.model_id, case))
            (List.find_opt
               (fun (case : date_case) ->
                 match case.date with
                 | None -> true
                 | Some date -> matches_date date today)
               override.cases))
        overrides
    in
    (* Index once: scanning every override for every model was
       ~10k polymorphic-compare lookups per catalog decode.
       First matching override wins, as with List.find_opt. *)
    let by_model = Hashtbl.create (max 16 (List.length matched * 2)) in
    let providers = Hashtbl.create 16 in
    List.iter
      (fun (provider_id, model_id, case) ->
        Hashtbl.replace providers provider_id ();
        if not (Hashtbl.mem by_model (provider_id, model_id)) then
          Hashtbl.replace by_model (provider_id, model_id) case)
      matched;
    List.map
      (fun (snapshot : snapshot) ->
        if not (Hashtbl.mem providers snapshot.provider.id) then snapshot
        else
          {
            snapshot with
            models =
              List.map
                (fun (model : model_info) ->
                  match
                    Hashtbl.find_opt by_model
                      (snapshot.provider.id, model.id)
                  with
                  | Some case ->
                      {
                        model with
                        cost = case.case_cost;
                        promotion = case.case_promotion;
                      }
                  | None -> model)
                snapshot.models;
          })
      catalog

(* view: without [promotions], no model says it is on offer. *)
let view ?(promotions = false) (catalog : catalog) =
  if promotions then catalog
  else
    List.map
      (fun (snapshot : snapshot) ->
        {
          snapshot with
          models =
            List.map
              (fun (model : model_info) ->
                if model.promotion = None then model
                else { model with promotion = None })
              snapshot.models;
        })
      catalog

let promotion_to_json (factor, until) =
  Json.Object
    [ ("factor", json_number factor); ("until", Json.String until) ]

let promotion_of_json value =
  match (field_float "factor" value, field_string "until" value) with
  | Some factor, Some until -> Some (factor, until)
  | _ -> None

let date_case_to_json (case : date_case) =
  Json.Object
    (opt_field "date" date_range_to_json case.date
     @ [ ("cost", Json.Array (List.map cost_to_json case.case_cost)) ]
     @ opt_field "promotion" promotion_to_json case.case_promotion)

let date_case_of_json value =
  match field "cost" value with
  | Some (Json.Array entries) ->
      let costs = List.filter_map cost_of_json entries in
      if List.length costs <> List.length entries then None
      else
        let date =
          match field "date" value with
          | None -> Some None
          | Some date -> Option.map Option.some (date_range_of_json date)
        in
        let promotion =
          match field "promotion" value with
          | None -> Some None
          | Some promotion ->
              Option.map Option.some (promotion_of_json promotion)
        in
        (match (date, promotion) with
         | Some date, Some case_promotion ->
             Some { date; case_cost = costs; case_promotion }
         | _ -> None)
  | _ -> None

let date_cost_to_json (override : date_cost) =
  Json.Object
    [
      ("providerID", Json.String override.provider_id);
      ("modelID", Json.String override.model_id);
      ("cases", Json.Array (List.map date_case_to_json override.cases));
    ]

let date_cost_of_json value =
  match
    ( field_string "providerID" value,
      field_string "modelID" value,
      field "cases" value )
  with
  | Some provider_id, Some model_id, Some (Json.Array entries) ->
      let cases = List.filter_map date_case_of_json entries in
      if List.length cases <> List.length entries then None
      else Some { provider_id; model_id; cases }
  | _ -> None

let date_costs_to_json overrides =
  Json.Array (List.map date_cost_to_json overrides)

let date_costs_of_json = function
  | Json.Array entries ->
      let overrides = List.filter_map date_cost_of_json entries in
      if List.length overrides = List.length entries then Some overrides
      else None
  | _ -> None

let compiled_snapshot_to_json (compiled : compiled_snapshot) =
  Json.Object
    [
      ("base", Json.String compiled.base);
      ("dateCosts", date_costs_to_json compiled.date_costs);
    ]

let compiled_snapshot_of_json value =
  match (field_string "base" value, field "dateCosts" value) with
  | Some base, Some date_costs ->
      Option.map
        (fun date_costs -> { base; date_costs })
        (date_costs_of_json date_costs)
  | _ -> None

(* Cache entry shape from models-dev.ts: CacheMeta plus the compiled
   snapshot. [base] is base64 gzipped JSON in the original KV store;
   here it is the plain JSON text of the snapshot array, and
   [date_costs] is kept verbatim. *)
type cache_meta = {
  updated_at : float;
  digest : string option;
  etag : string option;
  version : string option;
}

type cache_entry = {
  meta : cache_meta;
  version : string;
  base : string;
  date_costs : Json.t;
}

let cache_meta_to_json meta =
  Json.Object
    ([ ("updatedAt", json_number meta.updated_at) ]
     @ opt_field "digest" (fun s -> Json.String s) meta.digest
     @ opt_field "etag" (fun s -> Json.String s) meta.etag
     @ opt_field "version" (fun s -> Json.String s) meta.version)

let cache_meta_of_json value =
  Option.map
    (fun updated_at ->
      {
        updated_at;
        digest = field_string "digest" value;
        etag = field_string "etag" value;
        version = field_string "version" value;
      })
    (field_float "updatedAt" value)

let cache_entry_to_json entry =
  Json.Object
    ([
       ("updatedAt", json_number entry.meta.updated_at);
       ("version", Json.String entry.version);
       ("base", Json.String entry.base);
       ("dateCosts", entry.date_costs);
     ]
     @ opt_field "digest" (fun s -> Json.String s) entry.meta.digest
     @ opt_field "etag" (fun s -> Json.String s) entry.meta.etag)

let cache_entry_of_json value =
  match
    ( cache_meta_of_json value,
      field_string "version" value,
      field_string "base" value,
      field "dateCosts" value )
  with
  | Some meta, Some version, Some base, Some (Json.Array _ as date_costs) ->
      Some { meta = { meta with version = Some version }; version; base; date_costs }
  | _ -> None

let make_cache_entry ?(date_costs = []) ~updated_at ~version ~digest ~etag
    catalog =
  {
    meta = { updated_at; digest; etag; version = Some version };
    version;
    base = Json.to_string (catalog_to_json catalog);
    date_costs = date_costs_to_json date_costs;
  }

let catalog_of_cache_entry ?(today = utc_day ()) entry =
  match Json.parse entry.base with
  | Ok value ->
      let catalog = catalog_of_json value in
      (match date_costs_of_json entry.date_costs with
       | Some overrides -> Some (apply_date_costs ~today catalog overrides)
       | None -> Some catalog)
  | Error _ -> None

(* A cache entry for another app version is evicted, never read. *)
let cache_usable ~app_version entry = entry.version = app_version

let cache_fresh ~now_ms meta =
  now_ms -. meta.updated_at < float_of_int cache_ttl_ms

let write_cache_file path entry =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () ->
      output_string channel (Json.to_string (cache_entry_to_json entry)))

let read_cache_file path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () ->
        let text = really_input_string channel (in_channel_length channel) in
        match Json.parse text with
        | Ok value -> cache_entry_of_json value
        | Error _ -> None)
  with Sys_error _ -> None
