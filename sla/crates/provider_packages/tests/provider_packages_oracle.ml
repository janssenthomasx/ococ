(* Differential oracle for provider_packages: runs the original
   lib/provider_packages.ml over the same probes as the harness. *)

let auth_str = function
  | Provider_packages.Api_key -> "api-key"
  | Provider_packages.Auth_token -> "auth-token"
  | Provider_packages.Access_token -> "access-token"
  | Provider_packages.Sigv4 -> "sigv4"

let spec_str = function
  | Some spec ->
      Printf.sprintf "some:%s/%s/%s" spec.Provider_packages.provider
        spec.Provider_packages.api (auth_str spec.Provider_packages.auth)
  | None -> "none"

let opt_str = function Some s -> "some:" ^ s | None -> "none"

let probe name =
  Printf.printf "probe %s get=%s mem=%b pkg=%s load=%b key=%s uses=%b\n" name
    (spec_str (Provider_packages.get name))
    (Provider_packages.mem_all name)
    (opt_str (Provider_packages.package_name name))
    (Provider_packages.loadable name)
    (Provider_packages.oauth_token_key name)
    (Provider_packages.uses_api_key_auth (Some name))

let () =
  Printf.printf "table_len %d\n" (List.length Provider_packages.table);
  List.iter
    (fun (name, spec) ->
      Printf.printf "entry %s %s %s %s\n" name spec.Provider_packages.provider
        spec.Provider_packages.api (auth_str spec.Provider_packages.auth))
    Provider_packages.table;
  Printf.printf "all_len %d\n" (List.length Provider_packages.all);
  List.iter probe Provider_packages.all;
  List.iter probe
    [
      "@opencode/ai/providers/openai-compatible-responses";
      "@opencode-ai/ai/providers/openai";
      "@opencode-ai/ai/providers/openai-compatible-responses";
      "@opencode/ai/providers/nope";
      "@opencode/ai/";
      "@opencode-ai/ai/";
      "openai";
      "";
      "@opencode/ai/providers/google-vertex-messages";
      "@opencode-ai/ai/providers/google-vertex-messages";
    ];
  Printf.printf "uses_none %b\n" (Provider_packages.uses_api_key_auth None);
  List.iter
    (fun s ->
      Printf.printf "auth_of %s %s\n" s
        (auth_str (Provider_packages.auth_of_string s)))
    [ "auth-token"; "access-token"; "sigv4"; "api-key"; ""; "AUTH-TOKEN"; "sigv4x" ]
