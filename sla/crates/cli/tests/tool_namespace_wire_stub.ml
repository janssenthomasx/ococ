let gates_of ~machines ~automations ~artifacts ~session_search : Tool_namespace.gates = { machines; automations; artifacts; session_search }
let artifact_create_description () = "artifact"
let artifact_providers = ref (Artifact_provider.create_registry ())
let artifact_record_db : Sqlite_store.t option ref = ref None
let depth_limit = ref 1
let search_db : Sqlite_store.t option ref = ref None
let on_title_changed : (session_id:string -> title:string -> unit) option ref = ref None
let local_environment = ref (true, true)
let skill_virtual : (string -> bool) ref = ref (fun _ -> false)
type env = {
  session_id : string;
  store : Session_store.t;
  deep : Session_deep.state;
  agents : Agent.registry;
  catalog : Models_catalog.catalog;
  project_id : string;
  directory : string;
  home : string;
  gates : Tool_namespace.gates;
  persist : Session.t -> unit;
  deliver_prompt : session_id:string -> text:string -> delivery:string -> origin:string -> unit;
  interrupt_session : string -> unit;
  worktree : unit -> Worktree.service * Worktree.project;
  server_state : Server_gap.state;
  mcp : unit -> Mcp_wiring.t;
}
let handler _env _path _input = Ok ("", None, None)
