type input = { id : string }
type receipt = { url : string option; receipt : string option }
type provider = { id : string; name : string; capabilities : string list; audiences : string list; default_audience : string; prompt : string; destination : string -> (string, string) result; create : input -> (receipt, string) result; update : string -> input -> (receipt, string) result; read : string -> string -> (string, string) result; delete : string -> string -> (unit, string) result }
type registry = { mutable providers : provider list; mutable default_id : string option }
let create_registry () = { providers=[]; default_id=None }
let add registry provider = registry.providers <- provider :: registry.providers
let active = ref (create_registry ())
let set_default registry id = registry.default_id <- Some id
let local_prompt = ""
let console_provider_id = "console"
let console_provider ~transport:_ ~credential:_ ~storage_get:_ ~storage_set:_ ~storage_remove:_ ~wakes:_ = { id="console"; name="Console"; capabilities=[]; audiences=[]; default_audience=""; prompt=""; destination=(fun _ -> Ok ""); create=(fun _ -> Ok {url=None;receipt=None}); update=(fun _ _ -> Ok {url=None;receipt=None}); read=(fun _ _ -> Error ""); delete=(fun _ _ -> Ok ()) }
