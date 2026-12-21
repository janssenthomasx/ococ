(* Face: Artifact_provider scripted registry. *)
type target = { id : string; title : string; receipt : Json.t option }
type published = { url : string option; receipt : Json.t option }
type publish_input = { id : string; title : string; entry : string; visibility : string; destination : string; manifest : Json.t; assets : (string * string) list; server_files : (string * string) list; receipt : Json.t option; session_id : string option }
type provider = { id : string; name : string; capabilities : string list; audiences : string list; default_audience : string; prompt : string; destination : target -> (string, string) result; create : publish_input -> (published, string) result; update : string -> publish_input -> (published, string) result; read : string -> Json.t option -> ((string * string) list, string) result; delete : string -> Json.t option -> (unit, string) result }
type registry = { mutable providers : provider list; mutable default_id : string option }
let create_registry () = { providers = []; default_id = None }
let active : registry ref = ref (create_registry ())
let register registry provider = registry.providers <- registry.providers @ [ provider ]
let remove registry id = registry.providers <- List.filter (fun p -> p.id <> id) registry.providers
let providers registry = registry.providers
let default_provider registry =
  match registry.default_id with
  | Some id -> List.find_opt (fun p -> p.id = id) registry.providers
  | None -> (match registry.providers with p :: _ -> Some p | [] -> None)
let local_prompt = "Publish a local artifact."
