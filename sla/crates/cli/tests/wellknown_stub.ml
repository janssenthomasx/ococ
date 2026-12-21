type http = { get : url:string -> headers:(string * string) list -> (int * string, string) result }
type kv = { get : string -> Json.t option; set : string -> Json.t -> unit; remove : string -> unit }
type service = { id : string }
type auth = { command : string list; env : string }
type manifest = { auth : auth option }
type entry = { origin : string; integration_id : string; manifest : manifest }
let make_service ~http:_ ~kv:_ ~publish:_ = { id = "" }
let resolve_service _service _entry _variables = Ok []
let entries _service = []
let origins _service = []
let refresh _service = true
let cached _service _origin = []
let clear_cached _service _origin = ()
let add _service _origin = Ok { origin=""; integration_id=""; manifest={auth=None} }
let get _service _origin = None
let hostname_of_origin origin = origin
let snapshot _service = []
let env _service = []
