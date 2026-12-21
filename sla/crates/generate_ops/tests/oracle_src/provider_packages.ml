(* Mirrors core/src/provider-packages.ts + provider-packages.generated.ts
   of opencode: bundled @opencode/ai provider entrypoints and their
   provider/api/auth metadata. Table transcribed from the generated
   original; load thunks are not modeled (no dynamic import). *)

type auth_kind = Api_key | Auth_token | Access_token | Sigv4

type spec = { provider : string; api : string; auth : auth_kind }

let auth_of_string = function
  | "auth-token" -> Auth_token
  | "access-token" -> Access_token
  | "sigv4" -> Sigv4
  | _ -> Api_key

let table : (string * spec) list =
  [
    ("@opencode/ai/providers/alibaba", { provider = "alibaba"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/alibaba/chat", { provider = "alibaba"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/alibaba/embeddings", { provider = "alibaba"; api = "openai-embeddings"; auth = Api_key });
    ("@opencode/ai/providers/alibaba/images", { provider = "alibaba"; api = "alibaba-images"; auth = Api_key });
    ("@opencode/ai/providers/alibaba/messages", { provider = "alibaba"; api = "messages"; auth = Api_key });
    ("@opencode/ai/providers/alibaba/responses", { provider = "alibaba"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/amazon-bedrock", { provider = "amazon-bedrock"; api = "converse"; auth = Sigv4 });
    ("@opencode/ai/providers/amazon-bedrock/mantle", { provider = "amazon-bedrock"; api = "responses"; auth = Sigv4 });
    ("@opencode/ai/providers/amazon-bedrock/mantle/chat", { provider = "amazon-bedrock"; api = "chat-completions"; auth = Sigv4 });
    ("@opencode/ai/providers/amazon-bedrock/mantle/messages", { provider = "amazon-bedrock"; api = "messages"; auth = Sigv4 });
    ("@opencode/ai/providers/amazon-bedrock/mantle/responses", { provider = "amazon-bedrock"; api = "responses"; auth = Sigv4 });
    ("@opencode/ai/providers/anthropic", { provider = "anthropic"; api = "messages"; auth = Auth_token });
    ("@opencode/ai/providers/anthropic-compatible", { provider = "anthropic-compatible"; api = "messages"; auth = Auth_token });
    ("@opencode/ai/providers/azure", { provider = "azure"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/azure/chat", { provider = "azure"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/azure/embeddings", { provider = "azure"; api = "openai-embeddings"; auth = Api_key });
    ("@opencode/ai/providers/azure/images", { provider = "azure"; api = "openai-images"; auth = Api_key });
    ("@opencode/ai/providers/azure/messages", { provider = "azure"; api = "messages"; auth = Api_key });
    ("@opencode/ai/providers/azure/responses", { provider = "azure"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/baseten", { provider = "baseten"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/baseten/decisions", { provider = "baseten"; api = "baseten-system-one"; auth = Api_key });
    ("@opencode/ai/providers/byteplus/videos", { provider = "byteplus"; api = "seedance-video"; auth = Api_key });
    ("@opencode/ai/providers/cerebras", { provider = "cerebras"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/cloudflare-ai-gateway", { provider = "cloudflare-ai-gateway"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/cloudflare-ai-gateway/decisions", { provider = "cloudflare-ai-gateway"; api = "cloudflare-run-decisions"; auth = Api_key });
    ("@opencode/ai/providers/cloudflare-workers-ai", { provider = "cloudflare-workers-ai"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/cloudflare-workers-ai/decisions", { provider = "cloudflare-workers-ai"; api = "cloudflare-run-decisions"; auth = Api_key });
    ("@opencode/ai/providers/cloudflare-workers-ai/images", { provider = "cloudflare-workers-ai"; api = "cloudflare-workers-ai-images"; auth = Api_key });
    ("@opencode/ai/providers/cohere", { provider = "cohere"; api = "cohere-chat"; auth = Api_key });
    ("@opencode/ai/providers/cohere/chat", { provider = "cohere"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/cohere/embeddings", { provider = "cohere"; api = "openai-embeddings"; auth = Api_key });
    ("@opencode/ai/providers/deepgram/transcriptions", { provider = "deepgram"; api = "deepgram-transcription"; auth = Api_key });
    ("@opencode/ai/providers/deepinfra", { provider = "deepinfra"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/deepinfra/embeddings", { provider = "deepinfra"; api = "openai-embeddings"; auth = Api_key });
    ("@opencode/ai/providers/deepinfra/images", { provider = "deepinfra"; api = "openai-images"; auth = Api_key });
    ("@opencode/ai/providers/deepseek", { provider = "deepseek"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/digitalocean", { provider = "digitalocean"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/digitalocean/decisions", { provider = "digitalocean"; api = "system-one"; auth = Api_key });
    ("@opencode/ai/providers/digitalocean/embeddings", { provider = "digitalocean"; api = "openai-embeddings"; auth = Api_key });
    ("@opencode/ai/providers/digitalocean/images", { provider = "digitalocean"; api = "openai-images"; auth = Api_key });
    ("@opencode/ai/providers/digitalocean/responses", { provider = "digitalocean"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/fireworks", { provider = "fireworks"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/fireworks/embeddings", { provider = "fireworks"; api = "openai-embeddings"; auth = Api_key });
    ("@opencode/ai/providers/google", { provider = "google"; api = "generate-content"; auth = Api_key });
    ("@opencode/ai/providers/google-vertex", { provider = "google-vertex"; api = "generate-content"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex-messages", { provider = "google-vertex"; api = "messages"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/chat", { provider = "google-vertex"; api = "chat-completions"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/embeddings", { provider = "google-vertex"; api = "google-vertex-predict-embeddings"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/gemini", { provider = "google-vertex"; api = "generate-content"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/images", { provider = "google-vertex"; api = "google-images"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/interactions", { provider = "google-vertex"; api = "interactions"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/interactions-images", { provider = "google-vertex"; api = "interactions-images"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/messages", { provider = "google-vertex"; api = "messages"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/mistral", { provider = "google-vertex"; api = "mistral-chat"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/responses", { provider = "google-vertex"; api = "responses"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/speech", { provider = "google-vertex"; api = "google-speech"; auth = Access_token });
    ("@opencode/ai/providers/google-vertex/transcriptions", { provider = "google-vertex"; api = "google-transcription"; auth = Access_token });
    ("@opencode/ai/providers/google/decisions", { provider = "google"; api = "google-decisions"; auth = Api_key });
    ("@opencode/ai/providers/google/embeddings", { provider = "google"; api = "google-embed-content"; auth = Api_key });
    ("@opencode/ai/providers/google/images", { provider = "google"; api = "google-images"; auth = Api_key });
    ("@opencode/ai/providers/google/interactions", { provider = "google"; api = "interactions"; auth = Api_key });
    ("@opencode/ai/providers/google/interactions-images", { provider = "google"; api = "interactions-images"; auth = Api_key });
    ("@opencode/ai/providers/google/speech", { provider = "google"; api = "google-speech"; auth = Api_key });
    ("@opencode/ai/providers/google/transcriptions", { provider = "google"; api = "google-transcription"; auth = Api_key });
    ("@opencode/ai/providers/google/videos", { provider = "google"; api = "google-interactions-video"; auth = Api_key });
    ("@opencode/ai/providers/groq", { provider = "groq"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/meta", { provider = "meta"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/meta/chat", { provider = "meta"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/meta/images", { provider = "meta"; api = "meta-images"; auth = Api_key });
    ("@opencode/ai/providers/meta/messages", { provider = "meta"; api = "messages"; auth = Api_key });
    ("@opencode/ai/providers/meta/responses", { provider = "meta"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/minimax", { provider = "minimax"; api = "messages"; auth = Api_key });
    ("@opencode/ai/providers/minimax/chat", { provider = "minimax"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/minimax/images", { provider = "minimax"; api = "minimax-images"; auth = Api_key });
    ("@opencode/ai/providers/minimax/messages", { provider = "minimax"; api = "messages"; auth = Api_key });
    ("@opencode/ai/providers/minimax/responses", { provider = "minimax"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/minimax/videos", { provider = "minimax"; api = "minimax-video"; auth = Api_key });
    ("@opencode/ai/providers/mistral", { provider = "mistral"; api = "mistral-chat"; auth = Api_key });
    ("@opencode/ai/providers/moonshot", { provider = "moonshotai"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/moonshot/chat", { provider = "moonshotai"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/moonshot/messages", { provider = "moonshotai"; api = "messages"; auth = Api_key });
    ("@opencode/ai/providers/moonshot/responses", { provider = "moonshotai"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/openai", { provider = "openai"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/openai-compatible", { provider = "openai-compatible"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/openai-compatible/decisions", { provider = "openai-compatible"; api = "system-one"; auth = Api_key });
    ("@opencode/ai/providers/openai-compatible/embeddings", { provider = "openai-compatible"; api = "openai-embeddings"; auth = Api_key });
    ("@opencode/ai/providers/openai-compatible/images", { provider = "openai-compatible"; api = "openai-images"; auth = Api_key });
    ("@opencode/ai/providers/openai-compatible/responses", { provider = "openai-compatible"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/openai-compatible/speech", { provider = "openai-compatible"; api = "openai-speech"; auth = Api_key });
    ("@opencode/ai/providers/openai-compatible/transcriptions", { provider = "openai-compatible"; api = "openai-transcription"; auth = Api_key });
    ("@opencode/ai/providers/openai/chat", { provider = "openai"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/openai/decisions", { provider = "openai"; api = "openai-decisions"; auth = Api_key });
    ("@opencode/ai/providers/openai/embeddings", { provider = "openai"; api = "openai-embeddings"; auth = Api_key });
    ("@opencode/ai/providers/openai/images", { provider = "openai"; api = "openai-images"; auth = Api_key });
    ("@opencode/ai/providers/openai/responses", { provider = "openai"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/openai/speech", { provider = "openai"; api = "openai-speech"; auth = Api_key });
    ("@opencode/ai/providers/openai/transcriptions", { provider = "openai"; api = "openai-transcription"; auth = Api_key });
    ("@opencode/ai/providers/opencode", { provider = "opencode"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/opencode/decisions", { provider = "opencode"; api = "system-one"; auth = Api_key });
    ("@opencode/ai/providers/opencode/speech", { provider = "opencode"; api = "openai-speech"; auth = Api_key });
    ("@opencode/ai/providers/opencode/transcriptions", { provider = "opencode"; api = "openai-transcription"; auth = Api_key });
    ("@opencode/ai/providers/openrouter", { provider = "openrouter"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/openrouter/decisions", { provider = "openrouter"; api = "system-one"; auth = Api_key });
    ("@opencode/ai/providers/openrouter/embeddings", { provider = "openrouter"; api = "openai-embeddings"; auth = Api_key });
    ("@opencode/ai/providers/openrouter/images", { provider = "openrouter"; api = "openai-images"; auth = Api_key });
    ("@opencode/ai/providers/openrouter/responses", { provider = "openrouter"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/openrouter/videos", { provider = "openrouter"; api = "openrouter-video"; auth = Api_key });
    ("@opencode/ai/providers/togetherai", { provider = "togetherai"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/typesafe-ai/decisions", { provider = "typesafe-ai"; api = "system-one"; auth = Api_key });
    ("@opencode/ai/providers/venice", { provider = "venice"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/venice/responses", { provider = "venice"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/vercel-ai-gateway", { provider = "vercel-ai-gateway"; api = "messages"; auth = Api_key });
    ("@opencode/ai/providers/vercel-ai-gateway/chat", { provider = "vercel-ai-gateway"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/vercel-ai-gateway/decisions", { provider = "vercel-ai-gateway"; api = "openai-decisions"; auth = Api_key });
    ("@opencode/ai/providers/vercel-ai-gateway/embeddings", { provider = "vercel-ai-gateway"; api = "openai-embeddings"; auth = Api_key });
    ("@opencode/ai/providers/vercel-ai-gateway/images", { provider = "vercel-ai-gateway"; api = "openai-images"; auth = Api_key });
    ("@opencode/ai/providers/vercel-ai-gateway/messages", { provider = "vercel-ai-gateway"; api = "messages"; auth = Api_key });
    ("@opencode/ai/providers/vercel-ai-gateway/responses", { provider = "vercel-ai-gateway"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/volcengine/videos", { provider = "volcengine"; api = "seedance-video"; auth = Api_key });
    ("@opencode/ai/providers/xai", { provider = "xai"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/xai/images", { provider = "xai"; api = "xai-images"; auth = Api_key });
    ("@opencode/ai/providers/xai/speech", { provider = "xai"; api = "xai-speech"; auth = Api_key });
    ("@opencode/ai/providers/xai/videos", { provider = "xai"; api = "xai-video"; auth = Api_key });
    ("@opencode/ai/providers/zai", { provider = "zai"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/zai-coding-plan", { provider = "zai-coding-plan"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/zai-coding-plan/chat", { provider = "zai-coding-plan"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/zai-coding-plan/messages", { provider = "zai-coding-plan"; api = "messages"; auth = Api_key });
    ("@opencode/ai/providers/zai-coding-plan/responses", { provider = "zai-coding-plan"; api = "responses"; auth = Api_key });
    ("@opencode/ai/providers/zai/chat", { provider = "zai"; api = "chat-completions"; auth = Api_key });
    ("@opencode/ai/providers/zai/images", { provider = "zai"; api = "zai-images"; auth = Api_key });
  ]

(* Legacy paths removed from @opencode/ai that configs may still name. *)
let aliases =
  [
    ( "@opencode/ai/providers/openai-compatible-responses",
      "@opencode/ai/providers/openai-compatible/responses" );
  ]

let all = List.map fst table @ List.map fst aliases

let table_index =
  let index = Hashtbl.create (List.length table * 2) in
  List.iter
    (fun (name, spec) ->
      if not (Hashtbl.mem index name) then Hashtbl.replace index name spec)
    table;
  index

let alias_index =
  let index = Hashtbl.create (List.length aliases * 2) in
  List.iter (fun (name, target) -> Hashtbl.replace index name target) aliases;
  index

let mem_all name =
  Hashtbl.mem table_index name || Hashtbl.mem alias_index name

let get specifier =
  let key =
    match Hashtbl.find_opt alias_index specifier with
    | Some replacement -> replacement
    | None -> specifier
  in
  Hashtbl.find_opt table_index key

(* AISDKNative.packageName: old scope maps onto the bundled scope. *)
let package_name specifier =
  let old_prefix = "@opencode-ai/ai/" in
  if String.starts_with ~prefix:old_prefix specifier then
    Some
      ("@opencode/ai/"
      ^ String.sub specifier (String.length old_prefix)
          (String.length specifier - String.length old_prefix))
  else if String.starts_with ~prefix:"@opencode/ai/" specifier then
    Some specifier
  else None

let loadable specifier =
  match package_name specifier with
  | Some name -> get name <> None
  | None -> false

(* Explicit keyless allowlist (provider-packages.ts): only these
   exact entrypoints plus every openai/azure subpath may run
   keyless, gated by derived api-key/auth-token auth. *)
let keyless_allowlist =
  [
    "@opencode/ai/providers/anthropic";
    "@opencode/ai/providers/anthropic-compatible";
    "@opencode/ai/providers/baseten";
    "@opencode/ai/providers/cerebras";
    "@opencode/ai/providers/cloudflare-ai-gateway";
    "@opencode/ai/providers/cloudflare-workers-ai";
    "@opencode/ai/providers/deepinfra";
    "@opencode/ai/providers/deepseek";
    "@opencode/ai/providers/fireworks";
    "@opencode/ai/providers/google";
    "@opencode/ai/providers/google/interactions";
    "@opencode/ai/providers/groq";
    "@opencode/ai/providers/mistral";
    "@opencode/ai/providers/openai-compatible";
    "@opencode/ai/providers/openai-compatible/decisions";
    "@opencode/ai/providers/openai-compatible/transcriptions";
    "@opencode/ai/providers/openrouter";
    "@opencode/ai/providers/togetherai";
    "@opencode/ai/providers/vercel-ai-gateway";
    "@opencode/ai/providers/xai";
  ]

let uses_api_key_auth specifier =
  match Option.bind specifier package_name with
  | None -> false
  | Some name -> (
      match get name with
      | None -> false
      | Some spec ->
          (spec.auth = Api_key || spec.auth = Auth_token)
          && (spec.provider = "openai" || spec.provider = "azure"
             || List.mem name keyless_allowlist))

let oauth_token_key specifier =
  if specifier = "@opencode/ai/providers/google-vertex-messages" then
    "apiKey"
  else
    match get specifier with
    | Some { auth = Auth_token; _ } -> "authToken"
    | Some { auth = Access_token; _ } -> "accessToken"
    | _ -> "apiKey"
