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
