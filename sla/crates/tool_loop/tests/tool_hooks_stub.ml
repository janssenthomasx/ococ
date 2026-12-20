(* Mirror stub for lib/tool_hooks.ml: Skill
   execute_typed (real failure typing), Cancel
   execute (verbatim), Env_secret helpers (verbatim
   valid_name/scopes/permission_request) and a
   scripted redactor (sequential needle replacement). *)

type permission_request = {
  action : string;
  resources : string list;
  save : string list option;
}

module Skill = struct
  let name = "skill"
  let id = "opencode.tool.skill"
  let description = "Load a skill (stub)."

  type input = { id : string }

  type output = { directory : string; content : string }

  type result = { output : output; content : string; metadata : Json.t }

  let unable_to_load id = "Unable to load skill " ^ id

  let trim = String.trim

  let to_model_output ~name ~content ~directory files =
    String.concat "\n"
      ([
         Printf.sprintf "<skill_content name=\"%s\">" name;
         "# Skill: " ^ name;
         "";
         trim content;
         "";
         "Base directory for this skill: " ^ directory;
         "Relative paths in this skill (e.g., scripts/, reference/) are \
          relative to this base directory.";
         "Note: file list is sampled.";
         "";
         "<skill_files>";
       ]
      @ List.map (fun file -> "<file>" ^ file ^ "</file>") files
      @ [ "</skill_files>"; "</skill_content>" ])

  let starts_with s prefix =
    String.length s >= String.length prefix
    && String.sub s 0 (String.length prefix) = prefix

  let execute_typed ~authorize ~resolve input =
    match resolve input.id with
    | Error _ ->
        Error
          { Tool_task.message = unable_to_load input.id; type_ = "unknown" }
    | Ok None -> Error (Tool_task.failure (unable_to_load input.id))
    | Ok (Some skill) ->
        if
          not
            (authorize
               {
                 action = name;
                 resources = [ skill.Instructions.id ];
                 save = Some [ skill.Instructions.id ];
               })
        then
          Error
            {
              Tool_task.message = unable_to_load input.id;
              type_ = "permission.rejected";
            }
        else
          let directory =
            if starts_with skill.Instructions.path "skill://" then
              "skill://" ^ skill.Instructions.id
            else Filename.dirname skill.Instructions.path
          in
          let files =
            if starts_with skill.Instructions.path "skill://" then
              skill.Instructions.files |> List.map fst
              |> List.filter (fun file -> file <> "SKILL.md")
              |> List.sort String.compare
              |> List.filteri (fun index _ -> index < 10)
              |> List.map (fun file -> "skill://" ^ skill.Instructions.id ^ "/" ^ file)
            else
              skill.Instructions.files |> List.map fst
              |> List.sort String.compare
              |> List.filteri (fun index _ -> index < 10)
              |> List.map (fun file -> directory ^ "/" ^ file)
          in
          let content =
            to_model_output ~name:skill.Instructions.name
              ~content:skill.Instructions.content ~directory files
          in
          Ok
            {
              output = { directory; content };
              content;
              metadata =
                Json.Object
                  [
                    ("name", Json.String skill.Instructions.name);
                    ("directory", Json.String directory);
                  ];
            }
end

module Wait = struct
  let name = "wait"
  let id = "opencode.tool.wait"
  let description = "Wait for background work (stub)."
end

module Cancel = struct
  let name = "cancel"
  let id = "opencode.tool.cancel"
  let description = "Cancel background work (stub)."

  type outcome = Cancelled | Finished | Missing

  let line outcome id =
    match outcome with
    | Cancelled -> "Cancelled " ^ id ^ "."
    | Finished -> id ^ " had already finished."
    | Missing -> "No running background work with id " ^ id ^ "."

  let execute ~outcome ids =
    let seen = ref [] in
    ids
    |> List.filter (fun id ->
           if List.mem id !seen then false
           else begin
             seen := id :: !seen;
             true
           end)
    |> List.map (fun id -> line (outcome id) id)
    |> String.concat "\n"
end

module Env_secret = struct
  let name = "request_secret"
  let id = "opencode.tool.env-secret"
  let description = "Request an environment secret (stub)."

  let valid_name value =
    let length = String.length value in
    length >= 1 && length <= 128
    &&
    let first = value.[0] in
    (first = '_' || (first >= 'A' && first <= 'Z'))
    && String.for_all
         (fun c ->
           c = '_' || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9'))
         value

  type scope = Project | Global

  let scope_to_string = function Project -> "project" | Global -> "global"

  let scope_of_string = function
    | "project" -> Some Project
    | "global" -> Some Global
    | _ -> None

  type input = { name : string; reason : string option; scope : scope option }

  type output = { name : string; status : string; scope : scope }

  type result = { output : output; content : string; metadata : Json.t }

  let permission_request (input : input) =
    { action = name; resources = [ input.name ]; save = Some [ "*" ] }

  let form_tool : (string * string) option ref = ref None

  let last_error_metadata : Json.t option ref = ref None

  type redactor = {
    active : bool;
    max_needle_length : int;
    text : string -> string;
    value : Json.t -> Json.t;
  }

  let replace_all text needle replacement =
    if needle = "" then text
    else
      let n = String.length text and m = String.length needle in
      let buffer = Buffer.create n in
      let rec go i =
        if i + m <= n && String.sub text i m = needle then begin
          Buffer.add_string buffer replacement;
          go (i + m)
        end
        else if i < n then begin
          Buffer.add_char buffer text.[i];
          go (i + 1)
        end
      in
      go 0;
      Buffer.contents buffer

  let make_redactor needles =
    let text value =
      List.fold_left
        (fun acc (name, needle) ->
          replace_all acc needle ("[REDACTED:" ^ name ^ "]"))
        value needles
    in
    let rec value = function
      | Json.String s -> Json.String (text s)
      | Json.Array items -> Json.Array (List.map value items)
      | Json.Object fields ->
          Json.Object (List.map (fun (k, v) -> (k, value v)) fields)
      | other -> other
    in
    {
      active = needles <> [];
      max_needle_length =
        List.fold_left
          (fun acc (_, needle) -> max acc (String.length needle))
          0 needles;
      text;
      value;
    }
end
