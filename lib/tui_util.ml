(* Pure TUI/CLI decision helpers mirroring opencode:
   packages/tui/src/util/{path-format,locale,filetype,marquee,
   connected-provider,model,session,diff,permission,error-details,
   collapse-tool-output,presentation}.ts,
   packages/tui/src/prompt/{parse,traits}.ts and
   packages/tui/src/routes/session/permission.ts.
   Ported unit tests live in test/test_ut_tui.ml. *)

let starts_with prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with suffix s =
  String.length s >= String.length suffix
  && String.sub s (String.length s - String.length suffix)
       (String.length suffix)
     = suffix

let contains_sub haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let replace_all ~pattern ~with_ s =
  if pattern = "" then s
  else
    let buf = Buffer.create (String.length s) in
    let rec go i =
      if i >= String.length s then ()
      else if
        i + String.length pattern <= String.length s
        && String.sub s i (String.length pattern) = pattern
      then begin
        Buffer.add_string buf with_;
        go (i + String.length pattern)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    in
    go 0;
    Buffer.contents buf

(* --- UTF-8 codepoints, grapheme approximation, terminal width ---
   Graphemes: base codepoint plus combining marks / variation
   selectors / skin tones, ZWJ sequences joined. Width: East Asian
   wide ranges and emoji count 2, combining/ZWJ count 0. *)

let decode s i =
  let c = Char.code s.[i] in
  if c < 0x80 then (c, 1)
  else if c < 0xE0 && i + 1 < String.length s then
    (((c land 0x1F) lsl 6) lor (Char.code s.[i + 1] land 0x3F), 2)
  else if c < 0xF0 && i + 2 < String.length s then
    ( ((c land 0x0F) lsl 12)
      lor ((Char.code s.[i + 1] land 0x3F) lsl 6)
      lor (Char.code s.[i + 2] land 0x3F),
      3 )
  else if i + 3 < String.length s then
    ( ((c land 0x07) lsl 18)
      lor ((Char.code s.[i + 1] land 0x3F) lsl 12)
      lor ((Char.code s.[i + 2] land 0x3F) lsl 6)
      lor (Char.code s.[i + 3] land 0x3F),
      4 )
  else (c, 1)

let codepoints s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let cp, step = decode s i in
      go (i + step) ((cp, String.sub s i step) :: acc)
  in
  go 0 []

let is_extend cp =
  (cp >= 0x300 && cp <= 0x36F)
  || (cp >= 0x1AB0 && cp <= 0x1AFF)
  || (cp >= 0x1DC0 && cp <= 0x1DFF)
  || (cp >= 0x20D0 && cp <= 0x20FF)
  || (cp >= 0xFE00 && cp <= 0xFE0F)
  || (cp >= 0xFE20 && cp <= 0xFE2F)
  || (cp >= 0x1F3FB && cp <= 0x1F3FF)
  || cp = 0x200D

let graphemes s =
  let rec go cps current acc =
    match cps with
    | [] ->
        List.rev (if current = "" then acc else current :: acc)
    | (cp, text) :: rest ->
        if current = "" then go rest text acc
        else if is_extend cp then go rest (current ^ text) acc
        else if ends_with "\u{200D}" current then
          go rest (current ^ text) acc
        else go rest text (current :: acc)
  in
  go (codepoints s) "" []

let cp_width cp =
  if cp = 0 || cp = 0x200D || is_extend cp then 0
  else if
    (cp >= 0x1100 && cp <= 0x115F)
    || (cp >= 0x2E80 && cp <= 0xA4CF)
    || (cp >= 0xAC00 && cp <= 0xD7A3)
    || (cp >= 0xF900 && cp <= 0xFAFF)
    || (cp >= 0xFE30 && cp <= 0xFE6F)
    || (cp >= 0xFF00 && cp <= 0xFF60)
    || (cp >= 0xFFE0 && cp <= 0xFFE6)
    || (cp >= 0x1F300 && cp <= 0x1FAFF)
    || (cp >= 0x20000 && cp <= 0x3FFFD)
  then 2
  else 1

let string_width s =
  List.fold_left
    (fun acc g ->
      (* a ZWJ sequence renders as one wide glyph *)
      if contains_sub g "\u{200D}" then acc + 2
      else
        acc
        + List.fold_left (fun a (cp, _) -> a + cp_width cp) 0
            (codepoints g))
    0 (graphemes s)

(* --- util/locale.ts --- *)

let titlecase s =
  let buf = Buffer.create (String.length s) in
  let word = ref false in
  String.iter
    (fun c ->
      let is_word =
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '_'
      in
      Buffer.add_char buf
        (if is_word && not !word then Char.uppercase_ascii c else c);
      word := is_word)
    s;
  Buffer.contents buf

let locale_number num =
  if num >= 999950. then Printf.sprintf "%.1fM" (num /. 1000000.)
  else if num >= 1000. then Printf.sprintf "%.1fK" (num /. 1000.)
  else if Float.is_integer num then string_of_int (int_of_float num)
  else string_of_float num

let take_width s width =
  if width <= 0 then ""
  else if string_width s <= width then s
  else
    let rec go gs used acc =
      match gs with
      | [] -> String.concat "" (List.rev acc)
      | g :: rest ->
          let next = string_width g in
          if used + next > width then String.concat "" (List.rev acc)
          else go rest (used + next) (g :: acc)
    in
    go (graphemes s) 0 []

let truncate_width s width =
  if width <= 0 then ""
  else if string_width s <= width then s
  else if width = 1 then "…"
  else take_width s (width - 1) ^ "…"

(* JS string length/slice are UTF-16 units; codepoints match for the
   BMP text this is used on. *)
let truncate_middle s max_length =
  let chars = graphemes s in
  let len = List.length chars in
  if max_length <= 0 then ""
  else if len <= max_length then s
  else
    let keep_start = (max_length - 1 + 1) / 2 in
    let keep_end = (max_length - 1) / 2 in
    let take n = List.filteri (fun i _ -> i < n) chars in
    if keep_end <= 0 then String.concat "" (take keep_start) ^ "…"
    else
      String.concat "" (take keep_start)
      ^ "…"
      ^ String.concat ""
          (List.filteri (fun i _ -> i >= len - keep_end) chars)

(* --- util/path-format.ts --- *)

let windows_path s =
  (String.length s >= 3
   && ((s.[0] >= 'A' && s.[0] <= 'Z') || (s.[0] >= 'a' && s.[0] <= 'z'))
   && s.[1] = ':' && (s.[2] = '\\' || s.[2] = '/'))
  || starts_with "\\\\" s

(* Split on [sep], resolving "." and ".." lexically (path.resolve /
   path.relative semantics for the shapes the tests exercise). *)
let normalize_segments ~windows segments =
  let rec go acc = function
    | [] -> List.rev acc
    | ("" | ".") :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with
        | _ :: tail -> go tail rest
        | [] -> go [] rest)
    | seg :: rest -> go (seg :: acc) rest
  in
  let _ = windows in
  go [] segments

let split_path ~windows s =
  let sep = if windows then '\\' else '/' in
  let s = if windows then replace_all ~pattern:"/" ~with_:"\\" s else s in
  String.split_on_char sep s

let join_path ~windows segments =
  String.concat (if windows then "\\" else "/") segments

(* Absolute form: root prefix + normalized segments. *)
let absolute_parts ~windows s =
  if windows then
    let drive =
      if String.length s >= 2 && s.[1] = ':' then String.sub s 0 2 else ""
    in
    let rest =
      if drive = "" then s
      else String.sub s 2 (String.length s - 2)
    in
    (drive, normalize_segments ~windows (split_path ~windows rest))
  else ("", normalize_segments ~windows (split_path ~windows s))

let is_absolute ~windows s =
  if windows then windows_path s || starts_with "\\" s
  else starts_with "/" s

let resolve_path ~windows ~base input =
  if is_absolute ~windows input then absolute_parts ~windows input
  else
    let root, base_segments = absolute_parts ~windows base in
    ( root,
      normalize_segments ~windows
        (base_segments @ split_path ~windows input) )

let relative_segments from_segments to_segments =
  let rec common a b =
    match (a, b) with
    | x :: xs, y :: ys when x = y -> common xs ys
    | _ -> (a, b)
  in
  let from_rest, to_rest = common from_segments to_segments in
  List.map (fun _ -> "..") from_rest @ to_rest

let abbreviate_home ~home input =
  if home = "" then input
  else
    let windows = windows_path home in
    let home_root, home_segments = absolute_parts ~windows home in
    let input_root, input_segments = absolute_parts ~windows input in
    if home_root <> input_root then input
    else
      let relative = relative_segments home_segments input_segments in
      match relative with
      | [] -> "~"
      | ".." :: _ -> input
      | _ -> "~/" ^ String.concat "/" relative

let format_path ?home ?(forward_slashes = false) ~base input =
  match input with
  | None | Some "" -> ""
  | Some input ->
      let windows = windows_path base in
      if (not windows) && windows_path input then
        if forward_slashes then replace_all ~pattern:"\\" ~with_:"/" input
        else input
      else
        let root, absolute = resolve_path ~windows ~base input in
        let _, base_segments = absolute_parts ~windows base in
        let relative = relative_segments base_segments absolute in
        let absolute_string =
          if windows then root ^ "\\" ^ join_path ~windows absolute
          else "/" ^ join_path ~windows absolute
        in
        let formatted =
          match relative with
          | [] -> "."
          | ".." :: _ -> (
              match home with
              | Some home -> abbreviate_home ~home absolute_string
              | None -> absolute_string)
          | _ -> join_path ~windows relative
        in
        if forward_slashes then
          replace_all ~pattern:"\\" ~with_:"/" formatted
        else formatted

(* --- util/filetype.ts (extension table transcribed) --- *)

let language_extensions =
  [
    (".abap", "abap"); (".bat", "bat"); (".bib", "bibtex");
    (".bibtex", "bibtex"); (".clj", "clojure"); (".cljs", "clojure");
    (".cljc", "clojure"); (".edn", "clojure");
    (".coffee", "coffeescript"); (".c", "c"); (".cpp", "cpp");
    (".cxx", "cpp"); (".cc", "cpp"); (".c++", "cpp"); (".cppm", "cpp");
    (".ccm", "cpp"); (".cxxm", "cpp"); (".c++m", "cpp");
    (".ixx", "cpp"); (".cs", "csharp"); (".csx", "csharp");
    (".css", "css"); (".d", "d"); (".pas", "pascal");
    (".pascal", "pascal"); (".diff", "diff"); (".patch", "diff");
    (".dart", "dart"); (".dockerfile", "dockerfile");
    (".ex", "elixir"); (".exs", "elixir"); (".erl", "erlang");
    (".ets", "typescript"); (".hrl", "erlang"); (".fs", "fsharp");
    (".fsi", "fsharp"); (".fsx", "fsharp"); (".fsscript", "fsharp");
    (".gitcommit", "git-commit"); (".gitrebase", "git-rebase");
    (".go", "go"); (".groovy", "groovy"); (".gleam", "gleam");
    (".hbs", "handlebars"); (".handlebars", "handlebars");
    (".hs", "haskell"); (".lhs", "haskell"); (".html", "html");
    (".htm", "html"); (".ini", "ini"); (".java", "java");
    (".jl", "julia"); (".js", "javascript"); (".kt", "kotlin");
    (".kts", "kotlin"); (".jsx", "javascriptreact"); (".json", "json");
    (".tex", "latex"); (".latex", "latex"); (".less", "less");
    (".lua", "lua"); (".makefile", "makefile");
    ("makefile", "makefile"); (".md", "markdown");
    (".markdown", "markdown"); (".m", "objective-c");
    (".mm", "objective-cpp"); (".pl", "perl"); (".pm", "perl");
    (".pm6", "perl6"); (".php", "php"); (".ps1", "powershell");
    (".psm1", "powershell"); (".pug", "jade"); (".jade", "jade");
    (".py", "python"); (".r", "r"); (".cshtml", "razor");
    (".razor", "razor"); (".rb", "ruby"); (".rake", "ruby");
    (".gemspec", "ruby"); (".ru", "ruby"); (".erb", "erb");
    (".html.erb", "erb"); (".js.erb", "erb"); (".css.erb", "erb");
    (".json.erb", "erb"); (".rs", "rust"); (".scss", "scss");
    (".sass", "sass"); (".scala", "scala"); (".shader", "shaderlab");
    (".sh", "bash"); (".bash", "bash"); (".zsh", "bash");
    (".ksh", "bash"); (".sql", "sql"); (".svelte", "svelte");
    (".swift", "swift"); (".ts", "typescript");
    (".tsx", "typescriptreact"); (".mts", "typescript");
    (".cts", "typescript"); (".mtsx", "typescriptreact");
    (".ctsx", "typescriptreact"); (".xml", "xml"); (".xsl", "xsl");
    (".yaml", "yaml"); (".yml", "yaml"); (".mjs", "javascript");
    (".cjs", "javascript"); (".vue", "vue"); (".zig", "zig");
    (".zon", "zig"); (".astro", "astro"); (".ml", "ocaml");
    (".mli", "ocaml"); (".tf", "terraform");
    (".tfvars", "terraform-vars"); (".hcl", "hcl"); (".nix", "nix");
    (".typ", "typst"); (".typc", "typst");
  ]

let filetype = function
  | None | Some "" -> Some "none"
  | Some input ->
      let base =
        match String.rindex_opt input '/' with
        | Some i -> String.sub input (i + 1) (String.length input - i - 1)
        | None -> input
      in
      (* path.extname: last dot, not at position 0 *)
      let ext =
        match String.rindex_opt base '.' with
        | Some i when i > 0 ->
            String.sub base i (String.length base - i)
        | _ -> base
      in
      (match List.assoc_opt ext language_extensions with
       | Some ("typescriptreact" | "javascriptreact" | "javascript") ->
           Some "typescript"
       | other -> other)

(* --- util/marquee.ts --- *)

let marquee_gap = " · "
let marquee_cycle_width value = string_width (value ^ marquee_gap)
let marquee_overflows value width = string_width value > width

type marquee_part = { value : string; separator : bool }

let marquee_text_parts value width offset =
  if width <= 0 then []
  else if string_width value <= width || offset <= 0 then
    List.map
      (fun value -> { value; separator = false })
      (graphemes (take_width value width))
  else
    let loop =
      List.map (fun value -> { value; separator = false }) (graphemes value)
      @ List.map
          (fun value -> { value; separator = value = "·" })
          (graphemes marquee_gap)
    in
    let cursor = offset mod marquee_cycle_width value in
    let parts = loop @ loop in
    let start =
      let rec go index width = function
        | [] -> index
        | part :: rest ->
            if width >= cursor then index
            else go (index + 1) (width + string_width part.value) rest
      in
      go 0 0 parts
    in
    let rec visible count used = function
      | [] -> count
      | part :: rest ->
          let next = string_width part.value in
          if used + next > width then count
          else visible (count + 1) (used + next) rest
    in
    let rest = List.filteri (fun i _ -> i >= start) parts in
    let count = visible 0 0 rest in
    List.filteri (fun i _ -> i < count) rest

let marquee_text value width offset =
  String.concat ""
    (List.map (fun part -> part.value) (marquee_text_parts value width offset))

(* --- util/connected-provider.ts --- *)

let has_connected_provider ~integration_connection_counts ~provider_ids
    ~models =
  List.exists (fun count -> count > 0) integration_connection_counts
  || List.exists
       (fun (provider_id, status) ->
         provider_id <> "opencode" && status <> Some "deprecated"
         && List.mem provider_id provider_ids)
       models

(* --- util/model.ts --- *)

type model_ref = {
  provider_id : string;
  model_id : string;
  variant : string option;
}

let parse_model value =
  match String.split_on_char '/' value with
  | [] -> { provider_id = ""; model_id = ""; variant = None }
  | provider_id :: rest ->
      { provider_id; model_id = String.concat "/" rest; variant = None }

let format_model_ref model =
  String.concat "/"
    (model.provider_id :: model.model_id
    :: (match model.variant with Some v -> [ v ] | None -> []))

let switch_label ?models ?previous model =
  match previous with
  | Some prev
    when prev.provider_id = model.provider_id
         && prev.model_id = model.model_id ->
      "Switched variant to " ^ Option.value model.variant ~default:"default"
  | _ -> (
      let display =
        match models with
        | None -> None
        | Some models ->
            List.find_map
              (fun (provider_id, id, name) ->
                if provider_id = model.provider_id && id = model.model_id
                then Some name
                else None)
              models
      in
      match display with
      | None -> "Switched model to " ^ format_model_ref model
      | Some name ->
          let variant =
            match model.variant with
            | Some v when v <> "default" -> " (" ^ v ^ ")"
            | _ -> ""
          in
          "Switched model to " ^ name ^ variant)

(* --- util/session.ts --- *)

type session_node = { id : string; parent_id : string option }

let session_family sessions session_id =
  let by_id id = List.find_opt (fun s -> s.id = id) sessions in
  match by_id session_id with
  | None -> []
  | Some current ->
      let children parent_id =
        List.filter (fun s -> s.parent_id = Some parent_id) sessions
      in
      let rec root session =
        match session.parent_id with
        | Some parent -> (
            match by_id parent with
            | Some parent -> root parent
            | None -> session)
        | None -> session
      in
      let rec walk parent_id ancestors =
        let group = children parent_id in
        let total = List.length group in
        List.concat
          (List.mapi
             (fun index session ->
               let last = index = total - 1 in
               let prefix =
                 match ancestors with
                 | [] -> ""
                 | _ :: rest ->
                     String.concat ""
                       (List.map
                          (fun ancestor -> if ancestor then "   " else "│  ")
                          rest)
                     ^ if last then "└─ " else "├─ "
               in
               (session, prefix) :: walk session.id (ancestors @ [ last ]))
             group)
      in
      walk (root current).id []

type job = {
  kind : string;
  job_id : string;
  session_id : string;
  child_session_id : string option;
  title : string option;
}

let owned_jobs jobs session_id parent_id =
  List.filter
    (fun job ->
      let start =
        if job.kind = "subagent" then job.child_session_id
        else Some job.session_id
      in
      let rec go seen current =
        match current with
        | None -> false
        | Some current ->
            if current = session_id then true
            else if List.mem current seen then false
            else
              let next =
                match parent_id current with
                | Some _ as parent -> parent
                | None ->
                    if
                      job.kind = "subagent"
                      && Some current = job.child_session_id
                    then Some job.session_id
                    else None
              in
              go (current :: seen) next
      in
      go [] start)
    jobs

(* [codes] are the completed execute-tool code inputs whose metadata
   jobID matches, in message order (scriptLabel takes the last). *)
let script_label codes job =
  let line =
    match List.rev codes with
    | [] -> None
    | code :: _ ->
        String.split_on_char '\n' code
        |> List.map String.trim
        |> List.find_opt (fun item -> item <> "")
  in
  match line with
  | Some line -> line
  | None -> Option.value job.title ~default:"Script"

let format_context_usage tokens percent =
  let value = locale_number (float_of_int tokens) in
  match percent with
  | None -> value
  | Some percent -> Printf.sprintf "%s (%d%%)" value percent

(* --- util/diff.ts splitAddedPatch --- *)

type added_patch_chunk = {
  patch : string;
  lines : string list;
  rows : int;
}

let split_added_patch patch size =
  (* find "@@ -0,0 +1,N @@" header line *)
  let lines_all = String.split_on_char '\n' patch in
  let rec find_header index = function
    | [] -> None
    | line :: rest ->
        if starts_with "@@ -0,0 +1," line then
          let after = String.sub line 11 (String.length line - 11) in
          match String.index_opt after ' ' with
          | Some i -> (
              match int_of_string_opt (String.sub after 0 i) with
              | Some count -> Some (index, count)
              | None -> find_header (index + 1) rest)
          | None -> find_header (index + 1) rest
        else find_header (index + 1) rest
  in
  match find_header 0 lines_all with
  | None -> None
  | Some (header_index, count) ->
      let body =
        List.filteri (fun i _ -> i > header_index) lines_all
      in
      let body =
        match List.rev body with
        | "" :: rest -> List.rev rest
        | _ -> body
      in
      let marker, body =
        match List.rev body with
        | last :: rest when starts_with "\\ No newline at end of file" last
          ->
            (Some last, List.rev rest)
        | _ -> (None, body)
      in
      if
        List.length body <> count
        || List.exists (fun line -> not (starts_with "+" line)) body
      then None
      else
        let prefix_lines =
          List.filteri (fun i _ -> i < header_index) lines_all
        in
        let prefix =
          match prefix_lines with
          | [] -> ""
          | _ -> String.concat "\n" prefix_lines ^ "\n"
        in
        let chunks = (count + size - 1) / size in
        Some
          (List.init chunks (fun index ->
               let start = index * size in
               let slice =
                 List.filteri
                   (fun i _ -> i >= start && i < start + size)
                   body
               in
               {
                 patch =
                   prefix
                   ^ Printf.sprintf "@@ -0,0 +%d,%d @@\n" (start + 1)
                       (List.length slice)
                   ^ String.concat "\n" slice
                   ^
                   (match marker with
                    | Some marker when start + size >= count ->
                        "\n" ^ marker
                    | _ -> "");
                 lines = slice;
                 rows = List.length slice;
               }))

(* --- util/permission.ts (presentation subset) --- *)

type permission_presentation = {
  icon : string;
  title : string;
  lines : string list;
}

let wildcard_directory value =
  match String.index_opt value '*' with
  | None -> value
  | Some wildcard ->
      let prefix = String.sub value 0 wildcard in
      let all_slashes =
        prefix <> ""
        && String.for_all (fun c -> c = '\\' || c = '/') prefix
      in
      let drive_root =
        String.length prefix = 3
        && prefix.[1] = ':'
        && (prefix.[2] = '\\' || prefix.[2] = '/')
      in
      if all_slashes || drive_root then prefix
      else
        let len = ref (String.length prefix) in
        while
          !len > 0 && (prefix.[!len - 1] = '\\' || prefix.[!len - 1] = '/')
        do
          decr len
        done;
        String.sub prefix 0 !len

let permission_presentation ~action ~resources ~metadata =
  let meta key = Option.value (List.assoc_opt key metadata) ~default:"" in
  match action with
  | "external_directory" ->
      let raw =
        match (meta "parentDir", meta "filepath", resources) with
        | "", "", first :: _ -> first
        | "", filepath, _ when filepath <> "" -> filepath
        | parent_dir, _, _ -> parent_dir
      in
      {
        icon = "←";
        title = "Access external directory " ^ wildcard_directory raw;
        lines = List.map (fun item -> "- " ^ item) resources;
      }
  | "webfetch" ->
      let url = meta "url" in
      {
        icon = "%";
        title = "WebFetch " ^ url;
        lines = (if url = "" then [] else [ "URL: " ^ url ]);
      }
  | "websearch" ->
      let query = meta "query" in
      {
        icon = "◈";
        title =
          (if query = "" then "Web Search"
           else "Web Search \"" ^ query ^ "\"");
        lines = (if query = "" then [] else [ "Query: " ^ query ]);
      }
  | "artifact_publish" ->
      {
        icon = "↑";
        title =
          Printf.sprintf "Publish \"%s\" to %s (%s)" (meta "title")
            (meta "destination") (meta "visibility");
        lines = [];
      }
  | "doom_loop" ->
      {
        icon = "⟳";
        title = "Continue after repeated failures";
        lines = [ "This keeps the session running despite repeated failures." ];
      }
  | "shell" ->
      {
        icon = "#";
        title = "Shell command";
        lines = List.map (fun item -> "- " ^ item) resources;
      }
  | _ ->
      {
        icon = "⚙";
        title = "Call tool " ^ action;
        lines = [ "Tool: " ^ action ];
      }

let permission_always_lines ~action ~save =
  match save with
  | [ "*" ] ->
      [ Printf.sprintf "This will always allow %s for this project." action ]
  | _ ->
      "This will always allow the following patterns for this project."
      :: List.map (fun item -> "- " ^ item) save

let permission_option_label = function
  | "once" -> "Allow once"
  | "always" -> "Always allow"
  | "reject" -> "Reject"
  | "confirm" -> "Confirm"
  | _ -> "Cancel"

(* routes/session/permission.ts permissionSemanticLabel *)
let permission_semantic_label action title =
  "Permission required: "
  ^ (match title with Some title when title <> "" -> title | _ -> action)

(* --- util/error-details.ts --- *)

let error_details ~title ~error ?context ?diagnostic_ref () =
  let text =
    String.concat "\n"
      ([ title ]
      @ (match context with Some context -> [ context ] | None -> [])
      @ [ "Error: " ^ error ]
      @ (match diagnostic_ref with
         | Some ref_ -> [ "Reference: " ^ ref_ ]
         | None -> []))
  in
  let prompt =
    String.concat "\n\n"
      ([
         "Investigate why this OpenCode component failed in the current \
          project.";
         text;
       ]
      @ (match diagnostic_ref with
         | Some ref_ ->
             [
               Printf.sprintf
                 "Find the server log entry matching reference %s and \
                  inspect its original cause. If the server logs are not \
                  accessible from this session, say so and ask for the \
                  matching log entry; do not infer the cause from the \
                  reference alone."
                 ref_;
             ]
         | None -> [])
      @ [
          "Inspect the relevant project and global OpenCode \
           configuration, startup or loading behavior, required \
           environment variables or credentials, dependencies, and logs. \
           Identify the root cause and recommend a fix. Do not expose \
           credentials.";
        ])
  in
  (text, prompt)

(* --- util/presentation.ts epilogue rows (wordmark omitted) --- *)

let epilogue_rows ?session ?updated_version () =
  match (session, updated_version) with
  | None, None -> None
  | _ ->
      let update =
        match updated_version with
        | Some version -> [ "  Run opencode to use " ^ version ]
        | None -> []
      in
      let session_rows =
        match session with
        | Some (title, session_id) ->
            [
              "  Session   " ^ title;
              "  Continue  opencode -s " ^ session_id;
            ]
        | None -> []
      in
      Some (update @ session_rows)

(* --- util/collapse-tool-output.ts collapseToolOutput --- *)

let collapse_tool_output output max_lines max_chars =
  let lines = String.split_on_char '\n' output in
  let char_count = List.length (codepoints output) in
  if List.length lines <= max_lines && char_count <= max_chars then
    (output, false)
  else
    let visible = List.filteri (fun i _ -> i < max_lines) lines in
    let visible =
      if List.length lines > max_lines && visible <> [] then
        List.mapi
          (fun i line ->
            if i = List.length visible - 1 then line ^ "…" else line)
          visible
      else visible
    in
    let preview = String.concat "\n" visible in
    let preview_chars = codepoints preview in
    if List.length preview_chars > max_chars then
      ( String.concat ""
          (List.filteri
             (fun i _ -> i < max 0 (max_chars - 1))
             (List.map snd preview_chars))
        ^ "…",
        true )
    else (preview, true)

(* --- prompt/parse.ts --- *)

type file_line_range = {
  base : string;
  line_range : (int * int option) option;
}

let parse_file_line_range input =
  match String.rindex_opt input '#' with
  | None -> { base = input; line_range = None }
  | Some hash when hash <= 0 -> { base = input; line_range = None }
  | Some hash ->
      let tail =
        String.sub input (hash + 1) (String.length input - hash - 1)
      in
      let digits s =
        s <> ""
        && String.for_all (fun c -> c >= '0' && c <= '9') s
      in
      let parsed =
        match String.split_on_char '-' tail with
        | [ start ] when digits start ->
            let start = int_of_string start in
            Some (start, Some start)
        | [ start; "" ] when digits start ->
            Some (int_of_string start, None)
        | [ start; end_ ] when digits start && digits end_ ->
            let start = int_of_string start in
            let end_ = int_of_string end_ in
            Some (start, if end_ >= start then Some end_ else None)
        | _ -> None
      in
      (match parsed with
       | None -> { base = input; line_range = None }
       | Some range ->
           {
             base = String.sub input 0 hash;
             line_range = Some range;
           })

let strip_file_line_range input = (parse_file_line_range input).base

(* Default separator is space/tab/newline; [any_whitespace] widens it
   to all \s (the frontend-specific separator argument). *)
let parse_slash_head ?(any_whitespace = false) text =
  if not (starts_with "/" text) then None
  else
    let is_sep c =
      c = ' ' || c = '\t' || c = '\n'
      || (any_whitespace && (c = '\r' || c = '\x0B' || c = '\x0C'))
    in
    let rec find i =
      if i >= String.length text then None
      else if is_sep text.[i] then Some i
      else find (i + 1)
    in
    match find 1 with
    | None ->
        Some
          ( String.sub text 1 (String.length text - 1),
            "",
            String.length text )
    | Some split ->
        Some
          ( String.sub text 1 (split - 1),
            String.sub text (split + 1) (String.length text - split - 1),
            split )

(* --- prompt/traits.ts --- *)

let prompt_traits ~mode ~autocomplete_visible =
  let capture =
    if mode = "normal" then
      Some
        (if autocomplete_visible then
           [ "escape"; "navigate"; "submit"; "tab" ]
         else [ "tab" ])
    else None
  in
  let status = if mode = "shell" then Some "SHELL" else None in
  (capture, status)
