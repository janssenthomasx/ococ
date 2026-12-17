(* plugin/verbosity.ts (opencode.prompt.verbosity): known OpenAI
   Responses models default textVerbosity to "low" on the session
   context/compaction/generate/title hooks, unless the request
   options, the model settings, or the selected variant settings
   already carry textVerbosity (including an explicit null). *)

let direct_packages =
  [
    "@opencode/ai/providers/openai";
    "@opencode/ai/providers/openai/responses";
    "@opencode/ai/providers/azure";
    "@opencode/ai/providers/azure/responses";
  ]

let gateway_packages =
  [
    "@opencode/ai/providers/cloudflare-ai-gateway";
    "@opencode/ai/providers/vercel-ai-gateway";
    (* Provider.aisdk("@ai-sdk/gateway") *)
    "aisdk:@ai-sdk/gateway";
  ]

let starts_with prefix text =
  String.length text >= String.length prefix
  && String.sub text 0 (String.length prefix) = prefix

let contains needle text =
  let nlen = String.length needle and len = String.length text in
  let rec go i =
    i + nlen <= len && (String.sub text i nlen = needle || go (i + 1))
  in
  go 0

(* openAIModelID: only direct Responses packages, Bedrock Mantle
   openai.* ids, and gateway openai/* ids name an OpenAI model. *)
let openai_model_id ~package ~model_id =
  let id = String.lowercase_ascii model_id in
  if List.mem package direct_packages then Some id
  else if
    package = "@opencode/ai/providers/amazon-bedrock/mantle/responses"
    && starts_with "openai." id
  then Some (String.sub id 7 (String.length id - 7))
  else if List.mem package gateway_packages && starts_with "openai/" id then
    Some (String.sub id 7 (String.length id - 7))
  else None

let is_digit c = c >= '0' && c <= '9'

(* supportsVerbosity: gpt-6 always; -chat/-image never; gpt-5.1-5.6
   minors and bare/mini/nano gpt-5, at a [/ .] boundary or the
   start, followed by [.:-] or the end. Newer minors stay unset. *)
let supports_verbosity id =
  if contains "gpt-6" id then true
  else if contains "-chat" id || contains "-image" id then false
  else
    let len = String.length id in
    let boundary_before i =
      i = 0 || id.[i - 1] = '/' || id.[i - 1] = '.'
    in
    let boundary_after i =
      i >= len || id.[i] = '.' || id.[i] = ':' || id.[i] = '-'
    in
    let rec scan i =
      if i + 5 > len then false
      else if String.sub id i 5 = "gpt-5" && boundary_before i then
        let rest = i + 5 in
        if
          rest + 2 <= len
          && id.[rest] = '.'
          && id.[rest + 1] >= '1'
          && id.[rest + 1] <= '6'
          && boundary_after (rest + 2)
        then true
        else if boundary_after rest && rest >= len then true
        else if
          rest + 5 <= len
          && (String.sub id rest 5 = "-mini" || String.sub id rest 5 = "-nano")
          && boundary_after (rest + 5)
        then true
        else scan (i + 1)
      else scan (i + 1)
    in
    scan 0

let has_text_verbosity = function
  | None -> false
  | Some json -> Json.find "textVerbosity" json <> None

(* The hook decision: [Some "low"] when the default applies.
   [options] is the request options (event.options), [settings] the
   merged model settings, [variant_settings] the selected variant's. *)
let default ~package ~model_id ~options ~settings ~variant_settings =
  if has_text_verbosity options then None
  else
    match openai_model_id ~package ~model_id with
    | None -> None
    | Some id ->
        if not (supports_verbosity id) then None
        else if has_text_verbosity settings then None
        else if has_text_verbosity variant_settings then None
        else Some "low"
