open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_cli5: " ^ name)

let provider ?(activation = Models_catalog.Enabled) ?headers ~id ~package
    ?base_url () : Models_catalog.provider_info =
  {
    id;
    canonical = None;
    integration_id = None;
    name = id;
    activation;
    package;
    settings =
      Option.map
        (fun url -> Json.Object [ ("baseURL", Json.String url) ])
        base_url;
    headers;
    body = None;
    identity = None;
  }

(* attribution wiring: rules stamp matching providers only *)
let () =
  let open Provider_plugins.Attribution in
  let nvidia_p =
    provider ~id:"nvidia" ~package:openai_compatible
      ~base_url:"https://integrate.api.nvidia.com/v1"
      ~headers:[ ("X-BILLING-INVOKE-ORIGIN", "mine") ] ()
  in
  let other =
    provider ~id:"other" ~package:openai_compatible
      ~base_url:"https://example.com/v1" ()
  in
  let stamped = apply nvidia [ nvidia_p; other ] in
  (match stamped with
   | [ first; second ] ->
       check "nvidia referer stamped"
         (List.assoc_opt "HTTP-Referer" (Option.value first.headers ~default:[])
          = Some "https://opencode.ai/");
       check "nvidia userWins billing kept"
         (List.assoc_opt "X-BILLING-INVOKE-ORIGIN"
            (Option.value first.headers ~default:[])
          = Some "mine");
       check "other untouched" (second.headers = None)
   | _ -> check "shape" false);
  (* llmgateway configuredOnly + activeOnly *)
  let llm =
    provider ~id:"llmgateway" ~package:openai_compatible
      ~base_url:"https://api.llmgateway.io/v1" ()
  in
  check "llm unconfigured unstamped"
    ((List.hd (apply ~configured:[] llmgateway [ llm ])).headers = None);
  check "llm configured stamped"
    (List.assoc_opt "X-Source"
       (Option.value
          (List.hd (apply ~configured:[ "llmgateway" ] llmgateway [ llm ]))
            .headers ~default:[])
     = Some "opencode");
  let llm_off =
    provider ~activation:Models_catalog.Disabled ~id:"llmgateway"
      ~package:openai_compatible ~base_url:"https://api.llmgateway.io/v1" ()
  in
  check "llm disabled unstamped"
    ((List.hd (apply ~configured:[ "llmgateway" ] llmgateway [ llm_off ]))
       .headers
     = None);
  (* cerebras package match without baseURL *)
  let cer = provider ~id:"cerebras" ~package:"@opencode/ai/providers/cerebras" () in
  check "cerebras stamped"
    (List.assoc_opt "X-Cerebras-3rd-Party-Integration"
       (Option.value (List.hd (apply cerebras [ cer ])).headers ~default:[])
     = Some "opencode")

(* config watch inputs: plan targets cover config files *)
let () =
  let project =
    Config_discovery.normalize
      (Filename.concat (Sys.getcwd ()) "cli5-watch-project")
  in
  let sources : Config_discovery.sources =
    {
      system = None;
      global = None;
      explicit = None;
      direct = [ Filename.concat project "opencode.json" ];
      project = [];
      claude = [];
      agents = [];
    }
  in
  let is_input = Config_watch.inputs sources [] in
  check "watch input config" (is_input (Filename.concat project "opencode.json"));
  check "watch input other" (not (is_input (Filename.concat project "main.ml")));
  check "watch plan nonempty" (Config_watch.plan sources <> [])

let () = print_endline "test_cli5 ok"
