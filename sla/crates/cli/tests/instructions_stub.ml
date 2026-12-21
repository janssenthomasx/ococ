type observed = Observed_value of Json.t | Observed_unavailable | Observed_removed
type source = { source_key : string; observed : observed }
type admission = { delta : (string * [ `Hash of string | `Removed ]) list; blobs : (string * Json.t) list }
let read_sources sources = List.map (fun s -> (s.source_key, s.observed)) sources
let instruction_hash value =
  let text = Json.to_string value in let h = ref 5381 in String.iter (fun c -> h := (!h * 33 + Char.code c) land 0x3fffffff) text; Printf.sprintf "%08x" !h
let diff_sources observed previous =
  let delta = ref [] and blobs = ref [] in
  List.iter (fun (key, value) -> match value with
    | Observed_unavailable -> ()
    | Observed_removed -> (match previous with Some stored when List.mem_assoc key stored -> delta := (key, `Removed) :: !delta | _ -> ())
    | Observed_value v -> let hash = instruction_hash v in
        let unchanged = match previous with Some stored -> List.assoc_opt key stored = Some hash | None -> false in
        if not unchanged then (delta := (key, `Hash hash) :: !delta; blobs := (hash, v) :: !blobs)) observed;
  { delta = List.rev !delta; blobs = List.rev !blobs }
let render_update_sources _sources _previous delta =
  if delta=[] then "" else "Code Mode catalog updated. This catalog replaces the previous one:\n\ncatalog-delta"
type skill = { id : string; name : string; description : string option; autoinvoke : bool option; path : string; content : string; files : (string * string) list; origin_server : string option }
let register_origin_version _id _version = ()
let prepare skill = ("", skill.content)
let instructions_text skill = skill.content
let resolve_sources ~config_directories:_ ~configured:_ ~home:_ ~location:_ = []
let compatibility_directories ~claude:_ ~agents:_ = []
let load_skill_directory _dir = []
let merge_skills lists = List.concat lists
let load_skills ~pull:_ _sources = []
let available _policy skills = skills
let filenames ~claude:_ = []
type file = { path : string; content : string }
let discover _options = []
let discover_after_read ~cwd:_ ~location:_ ~target:_ ~is_directory:_ ~external_:_ ~names:_ ~already_injected:_ = []
type options = { claude : bool }
let default_options = { claude = false }
let load ~paths:_ ~start:_ ~root:_ ~options:_ ~configured:_ () = Ok []
let reference_summaries _service = []
let render _skills = ""
let render_guidance _skills = ""
let render_mcp_summaries _skills = ""
let render_reference_summaries _summaries = ""
