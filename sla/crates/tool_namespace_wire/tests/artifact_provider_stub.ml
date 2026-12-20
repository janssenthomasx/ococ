(* Stub: lib/artifact_provider.ml registry surface
   tool_namespace_wire uses. Types, get/default_provider/prompts
   and render_create_description mirror the real module;
   provider behavior functions are supplied by the oracle as
   scripted closures that log their inputs. *)

type publish_input = {
  id : string;
  title : string;
  entry : string;
  visibility : string;
  destination : string;
  manifest : Json.t;
  assets : (string * string) list;
  server_files : (string * string) list;
  receipt : Json.t option;
  session_id : string option;
}

type target = { id : string; title : string; receipt : Json.t option }
type published = { url : string option; receipt : Json.t option }

type provider = {
  id : string;
  name : string;
  capabilities : string list;
  audiences : string list;
  default_audience : string;
  prompt : string;
  destination : target -> (string, string) result;
  create : publish_input -> (published, string) result;
  update : string -> publish_input -> (published, string) result;
  read : string -> Json.t option -> ((string * string) list, string) result;
  delete : string -> Json.t option -> (unit, string) result;
}

type registry = {
  mutable providers : provider list;
  mutable default_id : string option;
}

let create_registry () = { providers = []; default_id = None }

let active : registry ref = ref (create_registry ())

let get registry id =
  List.find_opt (fun provider -> provider.id = id) registry.providers

let default_provider registry =
  match registry.default_id with
  | Some id -> (
      match get registry id with
      | Some _ as provider -> provider
      | None -> List.nth_opt registry.providers 0)
  | None -> List.nth_opt registry.providers 0

let prompts registry =
  match default_provider registry with
  | None -> None
  | Some default ->
      Some
        ( default,
          List.filter
            (fun provider -> provider.id <> default.id)
            registry.providers )

let render_create_description registry =
  match prompts registry with
  | None -> None
  | Some (default, others) ->
      let describe provider =
        Printf.sprintf "%s [%s; %s]" provider.id
          (String.concat ", " provider.capabilities)
          (String.concat ", " provider.audiences)
      in
      let lines =
        [
          "Publish a new artifact to the default artifact provider or a named override.";
          Printf.sprintf "Default provider (%s): %s" (describe default)
            default.prompt;
        ]
        @ (if others = [] then []
           else
             [
               Printf.sprintf
                 "Other active providers (pass provider to override): %s."
                 (String.concat ", " (List.map describe others));
             ])
        @ [
            "Without artifact.json, every file is served as is. With it, only the assets folder is public: {\"assets\": \"dist\", \"spa\": true, \"server\": \"server.js\", \"bindings\": [{\"name\": \"DB\", \"kind\": \"sqlite\" | \"kv\" | \"blob\", \"migrations\": [\"migrations\"]}], \"crons\": [{\"schedule\": \"0 * * * *\", \"path\": \"/tasks/hourly\"}]}. Every key is optional, but name assets, server, or both, and keep them, migrations and artifact.json apart. A provider refuses what its capabilities lack.";
          ]
      in
      Some (String.concat "\n" lines)

let local_prompt =
  "Artifacts are served as HTML by this OpenCode server under a path of its own, so link assets relatively (./app.js, Vite's base: './'). Only people who can reach this server can open them."
