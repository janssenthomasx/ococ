type t = { id : string; registry : Plugin_transform.registry }
let make () = { id = ""; registry = Plugin_transform.empty_registry }
let shutdown _t = ()
let infos _t = []

let trigger _t ~domain:_ ~name:_ event = Ok event
let has_hook_point _t ~domain:_ ~name:_ = false
let host_for_rpc _t ~rpc_id:_ : Plugin_js.host option = None
let artifact_providers _t = []
let artifact_default _t = None
let codemode_hooks _t ~session_id:_ = Codemode_exec.no_hooks
let on_artifact_reload _callback = ()
