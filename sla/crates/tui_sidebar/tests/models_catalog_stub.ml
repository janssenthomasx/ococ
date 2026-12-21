type activation = Auto | Enabled | Disabled
type cost = { tier_size : int option; input : float; output : float; cache_read : float; cache_write : float }
type capabilities = { tools : bool; input : string list; output : string list; temperature : bool option; reasoning_updates : bool option; reasoning_block_binding : bool option; tools_async : bool option; tools_freeform : string list option; tools_updates : string list; system_updates : bool option }
type variant = { id : string; settings : Json.t option; headers : (string * string) list option; body : Json.t option }
type model_info = { id : string; model_id : string; provider_id : string; canonical : string option; type_ : string; family : string option; name : string; package : string option; settings : Json.t option; headers : (string * string) list option; body : Json.t option; capabilities : capabilities; variants : variant list; released : float; cost : cost list; status : string; enabled : bool; speed : (string * string * bool) option; promotion : (float * string) option; limit_context : int; limit_input : int option; limit_output : int }
type provider_info = { id : string; canonical : string option; integration_id : string option; name : string; activation : activation; package : string; settings : Json.t option; headers : (string * string) list option; body : Json.t option; identity : string option }
type snapshot = { provider : provider_info; models : model_info list; environment : string list }
type catalog = snapshot list
let rec merge_json left right = match (left, right) with
  | Json.Object lf, Json.Object rf ->
      Json.Object (List.fold_left (fun acc (k,v) -> match List.assoc_opt k acc with Some old -> List.map (fun (k2,v2) -> if k2=k then (k, merge_json old v) else (k2,v2)) acc | None -> acc @ [(k,v)]) lf rf)
  | _, v -> v
let merge_overlay base overlay = match (base, overlay) with None, v | v, None -> v | Some l, Some r -> Some (merge_json l r)
let merge_headers base overlay = match (base, overlay) with
  | None, v | v, None -> v
  | Some left, Some right -> Some (List.fold_left (fun acc (key,value) -> let lower=String.lowercase_ascii key in if List.exists (fun (o,_) -> String.lowercase_ascii o=lower) acc then List.map (fun (o,old) -> if String.lowercase_ascii o=lower then (key,value) else (o,old)) acc else acc @ [(key,value)]) left right)
let supports_text (m:model_info) = let has items = items=[] || List.exists (fun i -> String.length i>=4 && String.sub i 0 4="text") items in has m.capabilities.input && has m.capabilities.output
let provider_available ~getenv ~connected_ids (s:snapshot) = match s.provider.activation with Disabled -> false | Enabled -> true | Auto -> List.mem s.provider.id connected_ids || List.exists (fun name -> match getenv name with Some v -> v<>"" | None -> false) s.environment
let available_catalog ~getenv ~connected_ids catalog = List.filter (provider_available ~getenv ~connected_ids) catalog
let default_model catalog ~configured ~recent =
  let all = List.concat_map (fun s -> s.models) catalog in
  let find pid mid = List.find_opt (fun (m:model_info) -> m.provider_id=pid && m.id=mid && m.enabled && m.type_="chat") all in
  match Option.bind configured (fun (r:Model_ref.t) -> find r.provider_id r.model_id) with
  | Some _ as m -> m
  | None -> (match Option.bind recent (fun (p,m) -> find p m) with Some _ as m -> m | None -> List.find_opt (fun m -> m.enabled && m.type_="chat" && supports_text m) all)
let with_prompt_cache_compatibility settings compatibility =
  let merge name settings = match Option.bind compatibility (fun c -> Option.bind (Json.find name c) Json.as_bool) with Some v -> merge_overlay settings (Some (Json.Object [(name, Json.Bool v)])) | None -> settings in
  merge "supportsPromptCacheKey" settings
