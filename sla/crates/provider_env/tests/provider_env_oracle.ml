(* Oracle for provider_env: lib/provider_env.ml (+ model_ref.ml).
   Runner sets OCOC_PE1=val, OCOC_PE2= (empty), OCOC_PE3 unset. *)
let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let names_canon names = "[" ^ String.concat ";" (List.map esc names) ^ "]"
let opt_names_canon = function Some n -> names_canon n | None -> "-"

let hit_canon = function
  | Some (name, value) -> "(" ^ esc name ^ "," ^ esc value ^ ")"
  | None -> "-"

let known_case id =
  Printf.printf "known(%s)=%s\n" (esc id)
    (opt_names_canon (Provider_env.known_env_names id))

let env_names_case configured id tag =
  Printf.printf "env_names[%s](%s)=%s\n" tag (esc id)
    (names_canon (Provider_env.env_names ?configured id))

let cred_case id catalog tag =
  Printf.printf "cred[%s](%s)=%s\n" tag (esc id)
    (names_canon (Provider_env.credential_env_names id catalog))

let lookup_case env names tag =
  Printf.printf "lookup[%s]=%s\n" tag
    (hit_canon
       (Provider_env.lookup
          ~getenv:(fun n -> List.assoc_opt n env)
          names))

let present_case env names tag =
  Printf.printf "present[%s]=%s\n" tag
    (names_canon
       (Provider_env.present_names
          ~getenv:(fun n -> List.assoc_opt n env)
          names))

let lookup_sys_case names tag =
  Printf.printf "lookup_sys[%s]=%s\n" tag
    (hit_canon (Provider_env.lookup ~getenv:Sys.getenv_opt names))

let present_sys_case names tag =
  Printf.printf "present_sys[%s]=%s\n" tag
    (names_canon (Provider_env.present_names ~getenv:Sys.getenv_opt names))

let ref_canon (r : Model_ref.t) =
  "(" ^ esc r.Model_ref.provider_id ^ "," ^ esc r.Model_ref.model_id ^ ","
  ^ (match r.Model_ref.variant with Some v -> esc v | None -> "-")
  ^ ")"

let configured_model_case text tag =
  Printf.printf "configured_model[%s]=%s\n" tag
    (match Provider_env.configured_model text with
     | Ok (Some r) -> "Ok" ^ ref_canon r
     | Ok None -> "Ok-"
     | Error message -> "Err<" ^ esc message ^ ">")

let () =
  Printf.printf "field_model=%s\n" (esc Provider_env.config_model_field);
  Printf.printf "field_providers=%s\n" (esc Provider_env.config_providers_field);
  Printf.printf "field_env=%s\n" (esc Provider_env.provider_env_field);
  Printf.printf "field_apikey=%s\n"
    (esc Provider_env.provider_settings_api_key_field);
  List.iter known_case
    [
      "opencode";
      "anthropic";
      "openai";
      "google";
      "google-vertex";
      "github-copilot";
      "azure";
      "amazon-bedrock";
      "cloudflare-ai-gateway";
      "alibaba";
      "openrouter";
      "groq";
      "mistral";
      "xai";
      "meta";
      "deepseek";
      "bifrost";
      "kong";
      "litellm";
      "portkey";
      "databricks";
      "neon";
      "cloudflare-workers-ai";
      "snowflake-cortex";
      "OpenAI";
      "";
      "unknown-provider";
    ];
  env_names_case (Some [ "X_KEY"; "Y_KEY" ]) "openai" "cfg2";
  env_names_case (Some []) "openai" "cfg0";
  env_names_case None "openai" "none-known";
  env_names_case None "unknown-provider" "none-unknown";
  cred_case "openai" [ "CAT_A"; "CAT_B" ] "known";
  cred_case "unknown-provider" [ "CAT_A"; "CAT_B" ] "unknown";
  cred_case "unknown-provider" [] "unknown-empty";
  let env = [ ("A", ""); ("B", "bee"); ("C", "cee") ] in
  lookup_case env [ "A"; "B" ] "skip-empty";
  lookup_case env [ "A" ] "only-empty";
  lookup_case env [ "C"; "B" ] "first-wins";
  lookup_case env [] "no-names";
  lookup_case env [ "MISSING" ] "missing";
  present_case env [ "A"; "B"; "C"; "MISSING" ] "mixed";
  present_case env [] "none";
  lookup_sys_case [ "OCOC_PE2"; "OCOC_PE1" ] "skip-empty";
  lookup_sys_case [ "OCOC_PE2" ] "only-empty";
  lookup_sys_case [ "OCOC_PE3" ] "unset";
  present_sys_case [ "OCOC_PE1"; "OCOC_PE2"; "OCOC_PE3" ] "mixed";
  configured_model_case None "absent";
  configured_model_case (Some "openai/gpt-5") "plain";
  configured_model_case (Some "openai/gpt-5#fast") "variant";
  configured_model_case (Some "noslash") "invalid-noslash";
  configured_model_case (Some "/x") "invalid-empty-provider";
  configured_model_case (Some "a/") "invalid-empty-model";
  configured_model_case (Some "a/b#") "invalid-empty-variant";
  configured_model_case (Some "a#b/c") "invalid-hash-provider"
