(* Tool model policy aligned with opencode
   packages/core/src/tool/model-policy.ts (modelTools). *)

type model = { id : string; model_id : string }
type result = { hidden : string list; direct : string list }

let full_codemode_hidden = [ "glob"; "grep"; "webfetch" ]

let contains haystack needle =
  let hl = String.length haystack and nl = String.length needle in
  let rec go i =
    i + nl <= hl && (String.sub haystack i nl = needle || go (i + 1))
  in
  nl = 0 || go 0

let uses_patch model =
  let id = String.lowercase_ascii model.id in
  let model_id = String.lowercase_ascii model.model_id in
  (contains id "gpt-" || contains model_id "gpt-")
  && (not (contains id "oss"))
  && (not (contains model_id "oss"))
  && (not (contains id "gpt-4"))
  && not (contains model_id "gpt-4")

let model_tools ?model ~websearch ~full_codemode () =
  let hidden = ref [] in
  let add name =
    if not (List.mem name !hidden) then hidden := !hidden @ [ name ]
  in
  if not websearch then add "websearch";
  (* Code Mode programs search and fetch through shell and their
     [fetch] global, so these tools only add noise. *)
  if full_codemode then List.iter add full_codemode_hidden;
  (* GPT-5+ edits with patch; every other model edits with edit
     and write. *)
  (match model with
  | None -> ()
  | Some model ->
      List.iter add (if uses_patch model then [ "edit"; "write" ] else [ "patch" ]));
  { hidden = !hidden; direct = [] }
