open Ocaml_opencode_lib

let () =
  (* 130 bundled entrypoints, 35 providers: exact match with
     provider-packages.generated.ts (machine-diffed 2026-12-18). *)
  assert (List.length Provider_packages.table = 130);
  let providers =
    List.sort_uniq String.compare
      (List.map (fun (_, spec) -> spec.Provider_packages.provider)
         Provider_packages.table)
  in
  assert (List.length providers = 35);
  List.iter
    (fun id -> assert (List.mem id providers))
    [
      "alibaba"; "amazon-bedrock"; "anthropic"; "azure"; "cerebras";
      "cloudflare-ai-gateway"; "cohere"; "deepseek"; "digitalocean";
      "fireworks"; "google"; "google-vertex"; "groq"; "meta";
      "minimax"; "mistral"; "moonshotai"; "openai"; "opencode";
      "openrouter"; "togetherai"; "venice"; "vercel-ai-gateway";
      "volcengine"; "xai"; "zai"; "zai-coding-plan";
    ];
  (* auth kinds: bedrock sigv4, vertex access-token, anthropic
     auth-token *)
  let auth_of name =
    (List.assoc name Provider_packages.table).Provider_packages.auth
  in
  assert (auth_of "@opencode/ai/providers/amazon-bedrock" = Provider_packages.Sigv4);
  assert (auth_of "@opencode/ai/providers/google-vertex" = Provider_packages.Access_token);
  assert (auth_of "@opencode/ai/providers/anthropic" = Provider_packages.Auth_token);
  print_endline "test_par15 ok"
