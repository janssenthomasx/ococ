(* Subscription model discovery, mirroring:
   - github-copilot/models.ts (load/loadTiers/derive/autoModel)
   - digitalocean.ts (routers)
   - litellm.ts (fetchModels/group)
   - google-ai-plan.ts (fixed release models over the google catalog)
   - gitlab.ts (workflow models transform; the SDK owns discovery)
   Pure decoders/transforms; HTTP wiring lives in cli.ml. *)

let field name json = Json.find name json
let fstring name json = Option.bind (field name json) Json.as_string
let fbool name json = Option.bind (field name json) Json.as_bool
let ffloat name json = Option.bind (field name json) Json.as_float
let farray name json =
  match field name json with Some (Json.Array items) -> items | _ -> []

let merge_settings existing fields =
  let base = match existing with Some (Json.Object f) -> f | _ -> [] in
  Json.Object
    (List.filter (fun (k, _) -> not (List.mem_assoc k fields)) base @ fields)

(* ---------- Copilot ---------- *)

module Copilot = struct
  let api_version = "2026-08-01"
  let user_api_version = "2025-04-01"
  let standard_tiers = [ "efficiency"; "balance"; "intelligence" ]
  let auto_id = "auto"

  type remote = {
    id : string;
    name : string;
    version : string;
    picker : bool;
    fallback : bool;
    auto : bool;
    auto_discount : float option;
    endpoints : string list;
    family : string;
    context : int option;
    prompt : int;
    output : int;
    tools : bool;
    vision : bool;
    media : string list;
    efforts : string list;
    adaptive : bool;
    max_budget : int option;
    price_input : float;
    price_output : float;
    price_cache : float;
  }

  let decode_remote json =
    let caps = field "capabilities" json in
    let limits = Option.bind caps (field "limits") in
    let supports = Option.bind caps (field "supports") in
    let policy_disabled =
      match Option.bind (field "policy" json) (fstring "state") with
      | Some "disabled" -> true
      | _ -> false
    in
    match
      ( fbool "model_picker_enabled" json,
        fstring "id" json,
        fstring "name" json,
        fstring "version" json,
        Option.bind caps (fstring "family"),
        Option.bind limits (ffloat "max_output_tokens"),
        Option.bind limits (ffloat "max_prompt_tokens"),
        Option.bind supports (fbool "tool_calls") )
    with
    | Some picker, Some id, Some name, Some version, Some family, Some output,
      Some prompt, Some tools
      when not policy_disabled ->
        let billing = field "billing" json in
        let prices = Option.bind billing (field "token_prices") in
        let default = Option.bind prices (field "default") in
        let batch =
          Option.bind prices (ffloat "batch_size") |> Option.value ~default:0.
        in
        let per_million = if batch > 0. then 10_000. /. batch else 0. in
        let price name =
          Option.bind default (ffloat name) |> Option.value ~default:0.
          |> fun v -> v *. per_million
        in
        let vision_limits = Option.bind limits (field "vision") in
        Some
          {
            id;
            name;
            version;
            picker;
            fallback = fbool "is_chat_fallback" json = Some true;
            auto = fbool "auto" json = Some true;
            auto_discount = Option.bind billing (ffloat "auto_discount");
            endpoints =
              farray "supported_endpoints" json
              |> List.filter_map Json.as_string;
            family;
            context =
              Option.map int_of_float
                (Option.bind limits (ffloat "max_context_window_tokens"));
            prompt = int_of_float prompt;
            output = int_of_float output;
            tools;
            vision = Option.bind supports (fbool "vision") = Some true;
            media =
              (match vision_limits with
               | Some v ->
                   farray "supported_media_types" v
                   |> List.filter_map Json.as_string
               | None -> []);
            efforts =
              (match supports with
               | Some s ->
                   farray "reasoning_effort" s |> List.filter_map Json.as_string
               | None -> []);
            adaptive =
              Option.bind supports (fbool "adaptive_thinking") = Some true;
            max_budget =
              Option.map int_of_float
                (Option.bind supports (ffloat "max_thinking_budget"));
            price_input = price "input_price";
            price_output = price "output_price";
            price_cache =
              (match Option.bind default (ffloat "cache_read_price") with
               | Some _ -> price "cache_read_price"
               | None -> price "cache_price");
          }
    | _ -> None

  let decode_models json = farray "data" json |> List.filter_map decode_remote

  let decode_tiers json =
    match field "auto" json with
    | None -> []
    | Some auto ->
        farray "tiers" auto
        |> List.filter_map (fun tier ->
               match (fstring "id" tier, fstring "type" tier) with
               | Some id, Some "auto"
                 when Option.bind (field "status" tier) (fbool "enabled")
                      = Some true ->
                   Some id
               | _ -> None)

  type endpoint = Messages | Responses | Chat

  let fallback_endpoint id =
    let gpt_major =
      if String.length id > 4 && String.sub id 0 4 = "gpt-" then
        let rest = String.sub id 4 (String.length id - 4) in
        let digits = ref 0 in
        while
          !digits < String.length rest
          && rest.[!digits] >= '0' && rest.[!digits] <= '9'
        do
          incr digits
        done;
        if !digits = 0 then None
        else int_of_string_opt (String.sub rest 0 !digits)
      else None
    in
    match gpt_major with
    | Some major
      when major >= 5
           && not
                (String.length id >= 10 && String.sub id 0 10 = "gpt-5-mini") ->
        Responses
    | _ ->
        if
          (String.length id >= 5 && String.sub id 0 5 = "grok-")
          || (String.length id >= 9 && String.sub id 0 9 = "mai-code-")
        then Responses
        else Chat

  let endpoint_of remote =
    if List.mem "/v1/messages" remote.endpoints then Messages
    else if List.mem "/responses" remote.endpoints then Responses
    else if List.mem "/chat/completions" remote.endpoints then Chat
    else fallback_endpoint remote.id

  let route endpoint root =
    match endpoint with
    | Messages -> ("@opencode/ai/providers/anthropic", root ^ "/v1")
    | Responses ->
        ("@opencode/ai/providers/openai-compatible-responses", root)
    | Chat -> ("@opencode/ai/providers/openai-compatible", root)

  let variants remote endpoint : Models_catalog.variant list =
    let make id settings =
      { Models_catalog.id; settings = Some settings; headers = None; body = None }
    in
    if endpoint <> Messages && remote.efforts <> [] then
      List.map
        (fun effort ->
          make effort
            (Json.Object
               [
                 ("reasoningEffort", Json.String effort);
                 ("reasoningSummary", Json.String "auto");
                 ( "include",
                   Json.Array [ Json.String "reasoning.encrypted_content" ] );
               ]))
        remote.efforts
    else if remote.efforts <> [] && remote.adaptive then
      List.map
        (fun effort ->
          make effort
            (Json.Object
               [
                 ( "thinking",
                   Json.Object
                     [
                       ("type", Json.String "adaptive");
                       ("display", Json.String "summarized");
                     ] );
                 ("effort", Json.String effort);
               ]))
        remote.efforts
    else
      match remote.max_budget with
      | None -> []
      | Some max ->
          let budget tokens =
            if endpoint = Messages then
              Json.Object
                [
                  ( "thinking",
                    Json.Object
                      [
                        ("type", Json.String "enabled");
                        ("budgetTokens", Json.Number (string_of_int tokens));
                      ] );
                ]
            else Json.Object []
          in
          [ make "max" (budget (max - 1)); make "high" (budget (max / 2)) ]

  let build ~root ~id remote previous =
    let endpoint = endpoint_of remote in
    let package, base_url = route endpoint root in
    let image =
      remote.vision
      || List.exists
           (fun m -> String.length m >= 6 && String.sub m 0 6 = "image/")
           remote.media
    in
    let pdf =
      endpoint <> Chat && remote.vision
      && List.mem "application/pdf" remote.media
    in
    let base = Models_catalog.empty_model "github-copilot" id in
    {
      base with
      Models_catalog.model_id = remote.id;
      family =
        (match previous with
         | Some (p : Models_catalog.model_info) -> p.family
         | None -> Some remote.family);
      name =
        (match previous with
         | Some p -> p.name
         | None -> remote.name);
      package = Some package;
      settings =
        Some
          (merge_settings
             (Option.bind previous (fun p -> p.Models_catalog.settings))
             [ ("baseURL", Json.String base_url) ]);
      headers = Option.bind previous (fun p -> p.Models_catalog.headers);
      body = Option.bind previous (fun p -> p.Models_catalog.body);
      capabilities =
        {
          base.capabilities with
          tools = remote.tools;
          input =
            "text" :: (if image then [ "image" ] else [])
            @ (if pdf then [ "pdf" ] else []);
          output = [ "text" ];
        };
      variants = variants remote endpoint;
      released =
        (match previous with
         | Some p when p.released <> 0. -> p.released
         | _ -> 0.);
      cost =
        [
          {
            Models_catalog.tier_size = None;
            input = remote.price_input;
            output = remote.price_output;
            cache_read = remote.price_cache;
            cache_write = 0.;
          };
        ];
      enabled = remote.picker;
      limit_context = Option.value remote.context ~default:remote.prompt;
      limit_input = Some remote.prompt;
      limit_output = remote.output;
    }

  let auto_model ~root remotes tiers =
    let pool =
      List.filter (fun r -> r.auto || r.auto_discount <> None) remotes
    in
    match pool with
    | [] -> None
    | _ ->
        let package, base_url = route Chat root in
        let min_of f = List.fold_left (fun acc r -> min acc (f r)) max_int pool in
        let base = Models_catalog.empty_model "github-copilot" auto_id in
        Some
          {
            base with
            Models_catalog.name = "Auto";
            package = Some package;
            settings =
              Some (Json.Object [ ("baseURL", Json.String base_url) ]);
            variants =
              List.map
                (fun id ->
                  {
                    Models_catalog.id;
                    settings = None;
                    headers = None;
                    body = None;
                  })
                tiers;
            capabilities =
              {
                base.capabilities with
                tools = true;
                input = [ "text"; "image" ];
                output = [ "text" ];
              };
            limit_context =
              min_of (fun r -> Option.value r.context ~default:r.prompt);
            limit_input = Some (min_of (fun r -> r.prompt));
            limit_output = min_of (fun r -> r.output);
          }

  (* derive: catalog aliases survive only when their modelID is live. *)
  let derive ~root remotes existing tiers =
    let by_id id = List.find_opt (fun r -> r.id = id) remotes in
    let kept =
      existing
      |> List.filter_map (fun (model : Models_catalog.model_info) ->
             match by_id model.model_id with
             | None -> None
             | Some remote -> Some (build ~root ~id:model.id remote (Some model)))
    in
    let added =
      remotes
      |> List.filter (fun r ->
             not
               (List.exists
                  (fun (m : Models_catalog.model_info) -> m.id = r.id)
                  kept))
      |> List.map (fun r -> build ~root ~id:r.id r None)
    in
    kept @ added
    @ (match auto_model ~root remotes tiers with
       | Some auto -> [ auto ]
       | None -> [])

  (* Without a live list, route catalog models by package. *)
  let route_catalog ~root (model : Models_catalog.model_info) =
    let endpoint =
      match model.package with
      | Some "@opencode/ai/providers/anthropic" -> Messages
      | Some "@opencode/ai/providers/openai" -> Responses
      | _ -> fallback_endpoint model.model_id
    in
    let package, base_url = route endpoint root in
    {
      model with
      Models_catalog.package = Some package;
      settings =
        Some (merge_settings model.settings [ ("baseURL", Json.String base_url) ]);
      capabilities =
        (if endpoint = Chat then
           {
             model.capabilities with
             input =
               List.filter (fun i -> i <> "pdf") model.capabilities.input;
           }
         else model.capabilities);
      enabled = if model.id = "gpt-5-chat-latest" then false else model.enabled;
    }
end

(* ---------- DigitalOcean routers ---------- *)

let digitalocean_models json =
  farray "model_routers" json
  |> List.filter_map (fstring "name")
  |> List.filter (fun name -> name <> "")
  |> List.sort String.compare
  |> List.map (fun name ->
         let base =
           Models_catalog.empty_model "digitalocean" ("router:" ^ name)
         in
         {
           base with
           Models_catalog.name;
           family = Some "digitalocean-inference-routers";
           capabilities =
             {
               base.capabilities with
               tools = true;
               input = [ "text" ];
               output = [ "text" ];
             };
           limit_context = 128_000;
           limit_output = 8_192;
         })

(* ---------- LiteLLM ---------- *)

module Litellm = struct
  type discovered = {
    id : string;
    listed : bool;
    claude : bool;
    context : int option;
    output : int option;
    tools : bool;
    vision : bool;
    pdf : bool;
    reasoning : bool;
    cost : Models_catalog.cost option;
  }

  let chat_mode = function
    | None -> true
    | Some mode -> mode = "chat" || mode = "responses"

  let least values =
    List.fold_left
      (fun acc -> function
        | Some v -> (
            match acc with None -> Some v | Some a -> Some (min a v))
        | None -> acc)
      None values

  let price per_token = per_token *. 1_000_000.

  let group ~listed deployments =
    let names =
      deployments
      |> List.filter_map (fstring "model_name")
      |> List.filter (fun n -> n <> "")
      |> List.sort_uniq String.compare
    in
    names
    |> List.filter_map (fun id ->
           let items =
             List.filter (fun d -> fstring "model_name" d = Some id) deployments
           in
           let infos =
             List.map
               (fun d ->
                 match field "model_info" d with
                 | Some (Json.Object _ as info) -> info
                 | _ -> Json.Object [])
               items
           in
           if
             not
               (List.for_all
                  (fun info -> chat_mode (fstring "mode" info))
                  infos)
           then None
           else
             let all name =
               List.for_all (fun info -> fbool name info = Some true) infos
             in
             let count name =
               least
                 (List.map
                    (fun info ->
                      Option.map int_of_float (ffloat name info))
                    infos)
             in
             let first = match infos with i :: _ -> i | [] -> Json.Object [] in
             let cost =
               match
                 (ffloat "input_cost_per_token" first,
                  ffloat "output_cost_per_token" first)
               with
               | Some input, Some output ->
                   let cache name =
                     price
                       (Option.value (ffloat name first) ~default:input)
                   in
                   Some
                     {
                       Models_catalog.tier_size = None;
                       input = price input;
                       output = price output;
                       cache_read = cache "cache_read_input_token_cost";
                       cache_write = cache "cache_creation_input_token_cost";
                     }
               | _ -> None
             in
             let litellm_model =
               match items with
               | item :: _ ->
                   Option.bind (field "litellm_params" item) (fstring "model")
                   |> Option.value ~default:id
               | [] -> id
             in
             Some
               {
                 id;
                 listed;
                 claude =
                   (let lower = String.lowercase_ascii litellm_model in
                    let rec contains i =
                      i + 6 <= String.length lower
                      && (String.sub lower i 6 = "claude" || contains (i + 1))
                    in
                    contains 0);
                 context = count "max_input_tokens";
                 output = count "max_output_tokens";
                 tools = all "supports_function_calling";
                 vision = all "supports_vision";
                 pdf = all "supports_pdf_input";
                 reasoning = all "supports_reasoning";
                 cost;
               })

  let decode_info json = group ~listed:false (farray "data" json)

  let decode_listed json =
    farray "data" json
    |> List.filter_map (fun item ->
           match fstring "id" item with
           | Some id when id <> "" ->
               Some
                 (Json.Object
                    [
                      ("model_name", Json.String id);
                      ( "model_info",
                        Json.Object
                          (List.filter_map
                             (fun name ->
                               Option.map
                                 (fun v -> (name, v))
                                 (field name item))
                             [ "mode"; "max_input_tokens"; "max_output_tokens" ])
                      );
                    ])
           | _ -> None)
    |> group ~listed:true

  let apply ~configured (existing : Models_catalog.model_info list) discovered =
    List.map
      (fun item ->
        let base =
          match
            List.find_opt
              (fun (m : Models_catalog.model_info) -> m.id = item.id)
              existing
          with
          | Some model -> model
          | None -> Models_catalog.empty_model "litellm" item.id
        in
        {
          base with
          Models_catalog.model_id = item.id;
          name = item.id;
          capabilities =
            (if (not item.listed) || not (List.mem item.id configured) then
               {
                 base.capabilities with
                 tools = item.tools;
                 input =
                   "text" :: (if item.vision then [ "image" ] else [])
                   @ (if item.pdf then [ "pdf" ] else []);
                 output = [ "text" ];
               }
             else base.capabilities);
          limit_context =
            Option.value item.context ~default:base.limit_context;
          limit_output = Option.value item.output ~default:base.limit_output;
          cost = (match item.cost with Some c -> [ c ] | None -> base.cost);
        })
      discovered
end

(* ---------- Google AI plan ---------- *)

let google_plan_models =
  [
    ("gemini-4-hydrogen", "Gemini 4 Hydrogen");
    ("gemini-4-neon", "Gemini 4 Neon");
    ("gemini-4-carbon", "Gemini 4 Carbon");
    ("gemini-3.5-flash-lite", "Gemini 3.5 Flash-Lite");
    ("gemini-flash-lite-latest", "Gemini Flash-Lite Latest");
  ]

let google_plan_snapshot (google : Models_catalog.snapshot) =
  let models =
    google_plan_models
    |> List.filter_map (fun (id, display) ->
           match
             List.find_opt
               (fun (m : Models_catalog.model_info) -> m.id = id)
               google.models
           with
           | None -> None
           | Some model ->
               Some
                 {
                   model with
                   Models_catalog.provider_id = "google-ai-plan";
                   name = display;
                   package = Some "@opencode/ai/providers/google/interactions";
                   settings =
                     Some
                       (merge_settings model.settings
                          [ ("thinkingSummaries", Json.String "auto") ]);
                   cost = [];
                 })
  in
  {
    Models_catalog.provider =
      {
        (Models_catalog.empty_provider "google-ai-plan") with
        name = "Google AI Ultra plan";
        integration_id = Some "google-ai-plan";
        package = "@opencode/ai/providers/google/interactions";
        settings =
          Some
            (Json.Object
               [
                 ( "baseURL",
                   Json.String
                     "https://generativelanguage.googleapis.com/v1beta" );
                 ("headerTimeout", Json.Number "3600000");
                 ("chunkTimeout", Json.Number "3600000");
               ]);
      };
    models;
    environment = [];
  }

(* ---------- GitLab workflow models ---------- *)

type gitlab_model = { id : string; name : string; ref : string; context : int; output : int }

let gitlab_apply existing discovered =
  let added =
    discovered
    |> List.filter (fun (item : gitlab_model) ->
           not
             (List.exists
                (fun (m : Models_catalog.model_info) -> m.id = item.id)
                existing))
    |> List.map (fun item ->
           let base = Models_catalog.empty_model "gitlab" item.id in
           {
             base with
             Models_catalog.name = "Agent Platform (" ^ item.name ^ ")";
             package = Some "gitlab-ai-provider";
             settings =
               Some (Json.Object [ ("workflowRef", Json.String item.ref) ]);
             capabilities =
               {
                 base.capabilities with
                 tools = true;
                 input = [ "text"; "image"; "pdf" ];
                 output = [ "text" ];
               };
             limit_context = item.context;
             limit_output = item.output;
           })
  in
  existing @ added

(* ---------- Copilot Auto routing (github-copilot.ts route/resolve) ---------- *)

module Copilot_auto = struct
  type session_route = {
    model : string;
    account : string;
    tier : string option;
    token : string option;
    until_ms : float;
    reroute : bool;
  }

  (* POST {base}/auto body: prompt, has_image only when a file is an
     image, tier only when set. *)
  let request_body ~prompt ~has_image ~tier =
    Json.Object
      ([ ("prompt", Json.String prompt) ]
       @ (if has_image then [ ("has_image", Json.Bool true) ] else [])
       @ (match tier with
          | Some tier -> [ ("tier", Json.String tier) ]
          | None -> []))

  type picked = { session_token : string; expires_at_s : float; model : string }

  let decode_picked json =
    match
      ( fstring "session_token" json,
        ffloat "expires_at" json,
        Option.bind (field "selected_model" json) (fstring "id") )
    with
    | Some session_token, Some expires_at_s, Some model ->
        Some { session_token; expires_at_s; model }
    | _ -> None

  (* route(): a usable pick wins; else keep the previous route while
     its token is valid; a tiered request dies rather than silently
     downgrading; untiered falls back to is_chat_fallback, then the
     first auto-discount model, retrying routing in 5 minutes. *)
  let decide ~now_ms ~account ~tier ~previous ~picked ~available ~remotes =
    match picked with
    | Some pick when List.mem pick.model available ->
        Ok
          {
            model = pick.model;
            account;
            tier;
            token = Some pick.session_token;
            until_ms = (pick.expires_at_s *. 1000.) -. 300_000.;
            reroute = false;
          }
    | _ -> (
        match previous with
        | Some route -> Ok route
        | None -> (
            match tier with
            | Some tier ->
                Error
                  (match picked with
                   | Some _ ->
                       Printf.sprintf
                         "Copilot Auto tier '%s' selected an unavailable model"
                         tier
                   | None ->
                       Printf.sprintf "Copilot Auto could not select tier '%s'"
                         tier)
            | None -> (
                let fallback =
                  match
                    List.find_opt
                      (fun (r : Copilot.remote) -> r.fallback)
                      remotes
                  with
                  | Some _ as found -> found
                  | None ->
                      List.find_opt
                        (fun (r : Copilot.remote) -> r.auto_discount <> None)
                        remotes
                in
                match fallback with
                | None -> Error "Copilot Auto could not select a model"
                | Some remote ->
                    Ok
                      {
                        model = remote.id;
                        account;
                        tier = None;
                        token = None;
                        until_ms = now_ms +. 300_000.;
                        reroute = false;
                      })))

  (* experimental.model.resolve: titles never route; an unknown tier
     dies only when the account tier list is known. *)
  let tier_error ~tier ~known_tiers =
    match (tier, known_tiers) with
    | Some tier, Some tiers when not (List.mem tier tiers) ->
        Some
          (Printf.sprintf
             "Copilot Auto tier '%s' is not enabled for this account" tier)
    | _ -> None

  let usable ~now_ms ~account ~tier route =
    if route.until_ms > now_ms && route.account = account && route.tier = tier
    then Some route
    else None

  (* Per-session route cache; expired entries are swept on write,
     compaction marks reroute (the compaction request itself still
     carries the current pick's token). *)
  let routes : (string, session_route) Hashtbl.t = Hashtbl.create 16
  let routes_mutex = Mutex.create ()

  let get session_id =
    Mutex.lock routes_mutex;
    let route = Hashtbl.find_opt routes session_id in
    Mutex.unlock routes_mutex;
    route

  let put ~now_ms session_id route =
    Mutex.lock routes_mutex;
    let expired =
      Hashtbl.fold
        (fun id route acc -> if route.until_ms <= now_ms then id :: acc else acc)
        routes []
    in
    List.iter (Hashtbl.remove routes) expired;
    Hashtbl.replace routes session_id route;
    Mutex.unlock routes_mutex

  let mark_reroute session_id =
    Mutex.lock routes_mutex;
    (match Hashtbl.find_opt routes session_id with
     | Some route ->
         Hashtbl.replace routes session_id { route with reroute = true }
     | None -> ());
    Mutex.unlock routes_mutex

  (* model.request hook: the session token rides only on requests
     for the picked model. *)
  let session_token_header session_id model_id =
    match get session_id with
    | Some { token = Some token; model; _ } when model = model_id ->
        Some ("Copilot-Session-Token", token)
    | _ -> None
end

(* ---------- Google AI plan quota (google-ai-plan.ts http hooks) ---------- *)

module Google_quota = struct
  let plan = "Google AI Ultra"
  let name = plan ^ " plan"
  let guide_url = "https://ai.dev/connect"
  let plans_url = "https://ai.dev/ultra"
  let burst = "Google is limiting requests right now. Retrying shortly."

  let unavailable =
    "This model or feature isn't available on the " ^ name
    ^ ". Switch to another Gemini model or use a Gemini API key."

  (* http.request: /interactions -> /interactions:createPerUserQuota,
     x-goog-api-key becomes a bearer token, plain harness UA. *)
  let rewrite_url url =
    let suffix = "/interactions" in
    let n = String.length url and m = String.length suffix in
    if n >= m && String.sub url (n - m) m = suffix then
      String.sub url 0 (n - m) ^ "/interactions:createPerUserQuota"
    else url

  let user_agent version =
    let semver =
      let parts = String.split_on_char '.' version in
      match parts with
      | a :: b :: c :: _ ->
          let digits s =
            s <> ""
            && String.for_all (fun ch -> ch >= '0' && ch <= '9') s
          in
          digits a && digits b
          && digits
               (let rec take i =
                  if i < String.length c && c.[i] >= '0' && c.[i] <= '9'
                  then take (i + 1)
                  else String.sub c 0 i
                in
                take 0)
      | _ -> false
    in
    "opencode/" ^ if semver then version else "0.0.0"

  let contains_ci haystack needle =
    let haystack = String.lowercase_ascii haystack in
    let needle = String.lowercase_ascii needle in
    let n = String.length haystack and m = String.length needle in
    let rec go i = i + m <= n && (String.sub haystack i m = needle || go (i + 1)) in
    m = 0 || go 0

  let retry_in text =
    (* "19104s" (RetryInfo) or "Please retry in 5h18m24s". *)
    let lower = String.lowercase_ascii (String.trim text) in
    let start =
      let marker = "retry in " in
      let n = String.length lower and m = String.length marker in
      let rec find i =
        if i + m > n then None
        else if String.sub lower i m = marker then Some (i + m)
        else find (i + 1)
      in
      match find 0 with Some i -> i | None -> 0
    in
    let total = ref 0. and i = ref start and ok = ref false in
    while !i < String.length lower do
      let j = ref !i in
      while
        !j < String.length lower
        && ((lower.[!j] >= '0' && lower.[!j] <= '9') || lower.[!j] = '.')
      do
        incr j
      done;
      if !j > !i && !j < String.length lower then begin
        let unit =
          match lower.[!j] with
          | 'h' -> Some 3600.
          | 'm' -> Some 60.
          | 's' -> Some 1.
          | _ -> None
        in
        match (unit, float_of_string_opt (String.sub lower !i (!j - !i))) with
        | Some unit, Some value ->
            total := !total +. (value *. unit);
            ok := true;
            i := !j + 1
        | _ -> i := String.length lower
      end
      else i := String.length lower
    done;
    if !ok then !total else 0.

  let duration seconds =
    let total = max 1 (int_of_float (Float.round (seconds /. 60.))) in
    if total >= 1440 then
      Printf.sprintf "%dd %dh" (total / 1440) (total mod 1440 / 60)
    else if total >= 60 then Printf.sprintf "%dh %dm" (total / 60) (total mod 60)
    else Printf.sprintf "%dm" total

  type violation = { quota_id : string option; quota_value : string option }

  let allowance_id = function
    | None -> false
    | Some id ->
        List.exists (contains_ci id) [ "Month"; "Per30Days"; "Week"; "PerDay" ]

  (* describeLimit: Google's three 429s. *)
  let describe_limit ~message ~violations ~wait =
    let allowance =
      contains_ci message "reached your monthly"
      || contains_ci message "reached today's"
    in
    let sanitized_zero =
      contains_ci message "rate limit exceeded"
      && contains_ci message "(limit: 0 "
    in
    let sanitized =
      contains_ci message "rate limit exceeded"
      && (contains_ci message "per month)" || contains_ci message "per day)")
    in
    let violation =
      match List.find_opt (fun v -> allowance_id v.quota_id) violations with
      | Some _ as found -> found
      | None -> ( match violations with v :: _ -> Some v | [] -> None)
    in
    let upgrade_only =
      contains_ci message "please upgrade your tier"
      && not (contains_ci message "please retry in")
      && wait <= 0.
    in
    if
      sanitized_zero
      || ((not allowance)
          && ((match violation with
               | Some { quota_value = Some "0"; _ } -> true
               | _ -> false)
              || upgrade_only))
    then unavailable
    else if
      (not allowance) && (not sanitized)
      && not (allowance_id (Option.bind violation (fun v -> v.quota_id)))
      && wait < 300.
    then burst
    else
      let reset =
        if wait >= 300. then " It resets in " ^ duration wait ^ "." else ""
      in
      "You've reached your monthly " ^ plan
      ^ " allowance in third-party apps." ^ reset
      ^ " Switch to a Gemini API key (https://aistudio.google.com/apikey) or \
         wait for it to reset. Learn more: " ^ guide_url

  let describe ~status ~message ~body =
    if status = 400 then
      if
        contains_ci message "not supported for per-user quota"
        || contains_ci message "isn't supported for this request"
        || contains_ci message "aren't supported for this request"
      then Some unavailable
      else if
        contains_ci message "location is not supported"
        || contains_ci message "not available in your current location"
      then
        Some
          "Gemini API access isn't available in your region. See \
           https://ai.google.dev/gemini-api/docs/available-regions."
      else None
    else if
      List.exists (contains_ci body)
        [ "scope"; "SERVICE_DISABLED"; "serviceusage";
          "oauth client is not authorized" ]
    then None
    else
      Some
        ("Your Google account doesn't have an eligible " ^ name ^ ". Upgrade to "
       ^ plan ^ " at " ^ plans_url ^ " or use a Gemini API key.")

  (* http.response hook: 400/402/403/429 with a Google error body are
     rewritten; burst keeps 429 + Retry-After (default 15s), the rest
     become 402 quota errors shown once. Returns (status, message,
     retry_after_s option). *)
  let rewrite_error ~status ~body ~retry_after_header =
    if not (List.mem status [ 400; 402; 403; 429 ]) then None
    else
      match Json.parse body with
      | Error _ -> None
      | Ok json -> (
          match field "error" json with
          | None -> None
          | Some (Json.String message) ->
              let wait =
                match retry_after_header with
                | Some seconds -> seconds
                | None -> retry_in message
              in
              let copy =
                if status = 429 then
                  Some (describe_limit ~message ~violations:[] ~wait)
                else describe ~status ~message ~body
              in
              Option.map
                (fun copy ->
                  if copy = burst then
                    (429, copy, Some (max wait 15. |> ceil))
                  else (402, copy, None))
                copy
          | Some error ->
              let message =
                Option.value (fstring "message" error) ~default:""
              in
              let details = farray "details" error in
              let violations =
                details
                |> List.filter (fun detail ->
                       match fstring "@type" detail with
                       | Some type_ ->
                           let suffix = "google.rpc.QuotaFailure" in
                           String.length type_ >= String.length suffix
                           && String.sub type_
                                (String.length type_ - String.length suffix)
                                (String.length suffix)
                              = suffix
                       | None -> false)
                |> List.concat_map (fun detail ->
                       farray "violations" detail
                       |> List.map (fun violation ->
                              {
                                quota_id = fstring "quotaId" violation;
                                quota_value =
                                  (match field "quotaValue" violation with
                                   | Some (Json.String value) -> Some value
                                   | Some (Json.Number value) -> Some value
                                   | _ -> None);
                              }))
              in
              let retry_delay =
                details
                |> List.find_map (fun detail ->
                       match fstring "@type" detail with
                       | Some type_
                         when contains_ci type_ "google.rpc.RetryInfo" ->
                           fstring "retryDelay" detail
                       | _ -> None)
                |> Option.value ~default:""
              in
              let wait =
                match retry_after_header with
                | Some seconds when seconds > 0. -> seconds
                | _ ->
                    let from_info = retry_in retry_delay in
                    if from_info > 0. then from_info else retry_in message
              in
              let copy =
                if status = 429 then
                  Some (describe_limit ~message ~violations ~wait)
                else describe ~status ~message ~body
              in
              Option.map
                (fun copy ->
                  if copy = burst then
                    (429, copy, Some (ceil (if wait > 0. then wait else 15.)))
                  else (402, copy, None))
                copy)
end

(* ---------- GitLab workflow discovery (gitlab.ts + SDK) ---------- *)

module Gitlab_discovery = struct
  (* Only stored logins drive discovery; ambient GITLAB_TOKEN and
     configured apiKey are not probed. OAuth pins its instance. *)
  let instance_url ~credential_instance ~provider_instance ~env_instance =
    match credential_instance with
    | Some url when url <> "" -> url
    | _ -> (
        match provider_instance with
        | Some url when url <> "" -> url
        | _ -> (
            match env_instance with
            | Some url when url <> "" -> url
            | _ -> "https://gitlab.com"))

  let headers = function
    | `Oauth access -> [ ("Authorization", "Bearer " ^ access) ]
    | `Key key -> [ ("PRIVATE-TOKEN", key) ]

  (* aiChatAvailableModels (GitLab 18.4+): selectable + default +
     pinned models for a root namespace. *)
  let query =
    "query($rootNamespaceId: ID!) { aiChatAvailableModels(rootNamespaceId: \
     $rootNamespaceId) { defaultModel { name ref } selectableModels { name \
     ref } pinnedModel { name ref } } }"

  let slug_of_ref ref =
    (* duo-workflow-<ref with _ and / as ->, lowercased *)
    let buffer = Buffer.create (String.length ref) in
    String.iter
      (fun ch ->
        Buffer.add_char buffer
          (match ch with
           | '_' | '/' | '.' -> '-'
           | ch -> Char.lowercase_ascii ch))
      ref;
    Buffer.contents buffer

  let decode json =
    let data = Option.value (field "data" json) ~default:Json.Null in
    let available = field "aiChatAvailableModels" data in
    match available with
    | None -> []
    | Some available ->
        let model json =
          match (fstring "name" json, fstring "ref" json) with
          | Some name, Some ref when ref <> "" ->
              Some
                {
                  id = "duo-workflow-" ^ slug_of_ref ref;
                  name;
                  ref;
                  context = 200_000;
                  output = 64_000;
                }
          | _ -> None
        in
        let selectable =
          farray "selectableModels" available |> List.filter_map model
        in
        let pinned =
          Option.bind (field "pinnedModel" available) model
        in
        let default =
          Option.bind (field "defaultModel" available) model
        in
        (* The canonical duo-workflow-default entry points at the
           effective (pinned > default) ref. *)
        let effective =
          match (pinned, default) with
          | Some model, _ -> Some model
          | None, found -> found
        in
        let default_entry =
          match effective with
          | Some model ->
              [
                {
                  id = "duo-workflow-default";
                  name = "Default";
                  ref = model.ref;
                  context = 200_000;
                  output = 64_000;
                };
              ]
          | None -> []
        in
        selectable @ default_entry
end
