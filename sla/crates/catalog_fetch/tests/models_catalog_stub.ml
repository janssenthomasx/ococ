(* Test stub for Models_catalog: the exact surface Free_models uses,
   extracted verbatim from lib/models_catalog.ml (types, source decode,
   availability, cache entries, JSON encode/decode, date costs).
   Omitted: config overlay (apply_config), snapshot merge, discovery
   overlay, small/resolve, timeouts -- none reachable from
   free_models.ml. Service.sha1_hex comes from tests/service_stub.ml
   (copied from lib/service.ml); Variant/Provider_packages/
   Aisdk_native/Provider_env/Model_ref are the real modules. *)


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
  | Ok (catalog, _, _) -> Ok catalog
  | Error error -> Error error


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


let catalog_to_json catalog = Json.Array (List.map snapshot_to_json catalog)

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

(* catalog_of_json_text: verbatim from lib/models_catalog.ml
   (catalog_fetch closure; free_models did not reach it). *)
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
