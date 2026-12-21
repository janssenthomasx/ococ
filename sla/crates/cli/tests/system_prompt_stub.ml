type catalog_entry = { path : string; description : string; signature : string; pinned : bool; namespace_description : string list }
let apply_optimize base ~model_id ?name:_ ?family:_ tools = base ^ "\n[optimize " ^ model_id ^ " tools=" ^ String.concat "," tools ^ "]"
let identity ~name ~provider_id ~model_id = "# Your Model\n- Name: " ^ name ^ "\n- Provider ID: " ^ provider_id ^ "\n- Model ID: " ^ model_id
let worktree_hint = "worktree hint"
let skills_guidance = "skills guidance"
let codemode_catalog entries = "# Code Mode\n" ^ String.concat "\n" (List.map (fun e -> e.path ^ " " ^ e.signature) entries)
let builtin_instructions ~directory:_ ~project_directory:_ ~git:_ ~tmp:_ = []
let is_git_directory _directory = false
let make _names = ""
let project_directory directory = directory
