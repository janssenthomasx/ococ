open Ocaml_opencode_lib

let () =
  (* provider/model *)
  (match Model_ref.parse "anthropic/claude-sonnet-4-5" with
   | Ok ref ->
       assert (ref.Model_ref.provider_id = "anthropic");
       assert (ref.Model_ref.model_id = "claude-sonnet-4-5");
       assert (ref.Model_ref.variant = None);
       assert (Model_ref.to_string ref = "anthropic/claude-sonnet-4-5")
   | Error message -> failwith message);
  (* provider/model#variant, model id may contain slashes *)
  (match Model_ref.parse "openrouter/anthropic/claude-sonnet-4.5#high" with
   | Ok ref ->
       assert (ref.Model_ref.provider_id = "openrouter");
       assert (ref.Model_ref.model_id = "anthropic/claude-sonnet-4.5");
       assert (ref.Model_ref.variant = Some "high");
       assert (
         Model_ref.to_string ref = "openrouter/anthropic/claude-sonnet-4.5#high")
   | Error message -> failwith message);
  (* Invalid references keep the original error message. *)
  List.iter
    (fun input ->
      match Model_ref.parse input with
      | Ok _ -> failwith ("expected invalid: " ^ input)
      | Error message ->
          assert (message = "Invalid model reference: " ^ input))
    [ ""; "model"; "/model"; "provider/"; "provider/model#"; "provider/model#a#b"; "pro#vider/model" ];
  (* Provider env names mirror the original lists. *)
  assert (Provider_env.env_names "anthropic" = [ "ANTHROPIC_API_KEY" ]);
  assert (Provider_env.env_names "openai" = [ "OPENAI_API_KEY" ]);
  assert (
    Provider_env.env_names "google"
    = [ "GOOGLE_API_KEY"; "GOOGLE_GENERATIVE_AI_API_KEY"; "GEMINI_API_KEY" ]);
  assert (Provider_env.env_names "no-such-provider" = []);
  (* Configured providers.<id>.env replaces the built-in list. *)
  assert (
    Provider_env.env_names ~configured:[ "MY_KEY" ] "anthropic" = [ "MY_KEY" ]);
  (* First non-empty value wins, empty counts as unset. *)
  let getenv = function
    | "GOOGLE_API_KEY" -> Some ""
    | "GEMINI_API_KEY" -> Some "present"
    | _ -> None
  in
  assert (
    Provider_env.lookup ~getenv (Provider_env.env_names "google")
    = Some ("GEMINI_API_KEY", "present"));
  assert (
    Provider_env.present_names ~getenv (Provider_env.env_names "google")
    = [ "GEMINI_API_KEY" ]);
  (* Config model is optional, no invented default. *)
  assert (Provider_env.configured_model None = Ok None);
  (match Provider_env.configured_model (Some "opencode/gpt-5-nano") with
   | Ok (Some ref) -> assert (ref.Model_ref.provider_id = "opencode")
   | _ -> assert false);
  print_endline "test_model_ref ok"
