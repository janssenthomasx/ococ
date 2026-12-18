open Ocaml_opencode_lib

let contains text needle =
  let n = String.length text and m = String.length needle in
  let rec go i = i + m <= n && (String.sub text i m = needle || go (i + 1)) in
  m = 0 || go 0

let rec render = function
  | Message.Null -> "null"
  | Message.Bool b -> string_of_bool b
  | Message.Int i -> string_of_int i
  | Message.Float f -> string_of_float f
  | Message.String s -> s
  | Message.Array items -> String.concat " " (List.map render items)
  | Message.Object fields ->
      String.concat " "
        (List.map (fun (k, v) -> k ^ " " ^ render v) fields)

let () =
  (* tool_wire: question description is the original wording, and
     multiple carries its schema description *)
  let question =
    List.find (fun (name, _, _) -> name = "question") Tool_wire.overrides
  in
  let _, description, schema = question in
  assert (contains description "genuinely need a decision or clarification");
  assert (contains description "Only ask when the answer cannot be resolved");
  assert (contains (render schema) "Allow selecting multiple choices");
  (* tool_wire: shell timeout description names default and cap *)
  let shell =
    List.find (fun (name, _, _) -> name = "shell") Tool_wire.overrides
  in
  let _, _, schema = shell in
  let text = render schema in
  assert (contains text "foreground wait defaults to 120000");
  assert (contains text "capped at 600000 (10 minutes)");
  assert (contains text "With background: true, an explicit timeout stops");
  (* tool_schemas: field descriptions match the original Input
     schemas, including glob hidden and grep literal *)
  let schema_text name =
    render (List.assoc name Runner_provider.tool_schemas)
  in
  assert (contains (schema_text "read") "defaults to and capped at 2000");
  assert (contains (schema_text "glob") "hidden");
  assert
    (contains (schema_text "glob")
       "Include hidden files and directories (default: false).");
  assert (contains (schema_text "grep") "literal");
  assert (contains (schema_text "grep") "alternation");
  assert
    (contains (schema_text "edit")
       "Text to replace oldString with (must differ from oldString)");
  assert (contains (schema_text "write") "Path to the file to write to");
  assert (contains (schema_text "shell") "Shell command string to execute");
  assert (contains (schema_text "shell") "DO NOT poll for completion.");
  assert
    (contains (schema_text "opencode_worktree_create") "Worktree name.");
  print_endline "test_par28 ok"
