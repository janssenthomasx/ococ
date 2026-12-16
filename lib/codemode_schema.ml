(* JSON Schema -> TypeScript rendering for Code Mode tool
   signatures, aligned with
   packages/codemode/src/codemode/tool-schema.ts (renderSchema,
   jsonSchemaToTypeScript, inputProperties, stringParameter,
   isEmptyInput for raw JSON Schema inputs). Effect-schema inputs
   reach this layer already encoded as JSON Schema documents. *)

let contains text needle =
  let rec go i =
    i + String.length needle <= String.length text
    && (String.sub text i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let ends_with text suffix =
  String.length text >= String.length suffix
  && String.sub text (String.length text - String.length suffix)
       (String.length suffix)
     = suffix

let identifier_segment name =
  let len = String.length name in
  len > 0
  &&
  (let c = name.[0] in
   (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c = '_' || c = '$')
  &&
  let rec go i =
    i >= len
    ||
    let c = name.[i] in
    ((c >= 'A' && c <= 'Z')
    || (c >= 'a' && c <= 'z')
    || (c >= '0' && c <= '9')
    || c = '_' || c = '$')
    && go (i + 1)
  in
  go 1

let render_key name =
  if identifier_segment name then name
  else Codemode.json_compact (Message.String name)

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name schema =
  match field name schema with Some (Message.String s) -> Some s | _ -> None

let render_literal value = Codemode.json_compact value

(* #/$defs/<name> and #/definitions/<name>, URI-fragment decoded *)
let definition_name ref_ =
  let unescape token =
    let buf = Buffer.create (String.length token) in
    let rec go i =
      if i < String.length token then
        if token.[i] = '~' && i + 1 < String.length token then (
          Buffer.add_char buf
            (match token.[i + 1] with '0' -> '~' | '1' -> '/' | c -> c);
          go (i + 2))
        else (
          Buffer.add_char buf token.[i];
          go (i + 1))
    in
    go 0;
    Buffer.contents buf
  in
  match String.split_on_char '/' ref_ with
  | [ "#"; ("$defs" | "definitions"); name ] -> Some (unescape name)
  | _ -> None

let effect_number_sentinel schema =
  string_field "type" schema = Some "string"
  &&
  match field "enum" schema with
  | Some (Message.Array (_ :: _ as values)) ->
      List.for_all
        (function
          | Message.String ("NaN" | "Infinity" | "-Infinity") -> true
          | _ -> false)
        values
  | _ -> false

let annotation_keywords =
  [ "title"; "description"; "default"; "examples"; "readOnly"; "writeOnly" ]

let is_effect_empty_struct schema =
  (match field "not" schema with
  | Some (Message.Object [ ("type", Message.String "null") ]) -> true
  | _ -> false)
  &&
  match schema with
  | Message.Object fields ->
      List.for_all
        (fun (key, _) -> key = "not" || List.mem key annotation_keywords)
        fields
  | _ -> false

let intersection members =
  match List.filter (fun member -> member <> "unknown") members with
  | [] -> "unknown"
  | [ only ] -> only
  | concrete ->
      concrete
      |> List.map (fun member ->
             if contains member " | " then "(" ^ member ^ ")"
             else member)
      |> String.concat " & "

let max_render_depth = 8

type context = { definitions : (string * Message.json) list; pretty : bool }

let definitions_of schema =
  let collect name =
    match field name schema with
    | Some (Message.Object fields) -> fields
    | _ -> []
  in
  collect "definitions" @ collect "$defs"

let has_unresolved_ref schema definitions =
  let clean = ref [] in
  let cycles = ref 0 in
  let rec visit schema seen visited =
    if List.exists (fun other -> other == schema) visited then (
      incr cycles;
      false)
    else if List.exists (fun other -> other == schema) !clean then false
    else
      let before = !cycles in
      let visited = schema :: visited in
      let ref_unresolved =
        match string_field "$ref" schema with
        | None -> false
        | Some ref_ -> (
            match definition_name ref_ with
            | Some name when List.mem_assoc name definitions
                             && not (List.mem name seen) ->
                visit (List.assoc name definitions) (name :: seen) visited
            | _ -> true)
      in
      if ref_unresolved then true
      else
        let children =
          let list name =
            match field name schema with
            | Some (Message.Array items) -> items
            | _ -> []
          in
          list "anyOf" @ list "oneOf" @ list "allOf"
          @ (match field "properties" schema with
            | Some (Message.Object fields) -> List.map snd fields
            | _ -> [])
          @ (match field "items" schema with Some item -> [ item ] | None -> [])
          @
          match field "additionalProperties" schema with
          | Some (Message.Object _ as item) -> [ item ]
          | _ -> []
        in
        let unresolved =
          List.exists (fun item -> visit item seen visited) children
        in
        if (not unresolved) && !cycles = before then clean := schema :: !clean;
        unresolved
  in
  visit schema [] []

let number_text = function
  | Message.Int n -> Some (string_of_int n)
  | Message.Float f ->
      Some
        (if f = Float.round f && Float.abs f < 1e15 then
           Printf.sprintf "%.0f" f
         else Printf.sprintf "%g" f)
  | _ -> None

let doc_tags schema =
  let tags = ref [] in
  let push tag = tags := !tags @ [ tag ] in
  if field "deprecated" schema = Some (Message.Bool true) then
    push "@deprecated";
  (match field "default" schema with
  | Some value -> push ("@default " ^ render_literal value)
  | None -> ());
  (match string_field "format" schema with
  | Some format -> push ("@format " ^ format)
  | None -> ());
  let integer = string_field "type" schema = Some "integer" in
  if integer then push "@integer";
  let number_tag name label skip =
    match field name schema with
    | Some value -> (
        match number_text value with
        | Some text when not (skip value) -> push (label ^ " " ^ text)
        | _ -> ())
    | None -> ()
  in
  let is_min_safe = function
    | Message.Int n -> integer && n = -9007199254740991
    | Message.Float f -> integer && f = -9007199254740991.
    | _ -> false
  in
  let is_max_safe = function
    | Message.Int n -> integer && n = 9007199254740991
    | Message.Float f -> integer && f = 9007199254740991.
    | _ -> false
  in
  number_tag "minimum" "@minimum" is_min_safe;
  number_tag "maximum" "@maximum" is_max_safe;
  number_tag "exclusiveMinimum" "@exclusiveMinimum" (fun _ -> false);
  number_tag "exclusiveMaximum" "@exclusiveMaximum" (fun _ -> false);
  number_tag "multipleOf" "@multipleOf" (fun _ -> false);
  number_tag "minLength" "@minLength" (fun _ -> false);
  number_tag "maxLength" "@maxLength" (fun _ -> false);
  (match string_field "pattern" schema with
  | Some pattern -> push ("@pattern " ^ pattern)
  | None -> ());
  number_tag "minItems" "@minItems" (fun _ -> false);
  number_tag "maxItems" "@maxItems" (fun _ -> false);
  if field "uniqueItems" schema = Some (Message.Bool true) then
    push "@uniqueItems true";
  !tags

let trim_end text =
  let rec go i =
    if i > 0 && (text.[i - 1] = ' ' || text.[i - 1] = '\t' || text.[i - 1] = '\r')
    then go (i - 1)
    else i
  in
  String.sub text 0 (go (String.length text))

let is_blank text = Codemode.trim text = ""

let doc_lines schema width =
  let summary = String.concat " " (doc_tags schema) in
  let lines =
    (match string_field "description" schema with
    | Some description -> String.split_on_char '\n' description
    | None -> [])
    |> List.map trim_end
  in
  let rec drop_blank = function
    | line :: rest when is_blank line -> drop_blank rest
    | lines -> lines
  in
  let lines = drop_blank lines |> List.rev |> drop_blank |> List.rev in
  let inline =
    match lines with
    | [ line ] ->
        line ^ (if ends_with line "." then "" else ".") ^ " " ^ summary
    | _ -> summary
  in
  if
    summary <> "" && List.length lines = 1
    && not (contains summary "\n")
    && width + String.length inline + 7 <= 120
  then [ inline ]
  else lines @ if summary = "" then [] else String.split_on_char '\n' summary

let replace_all text from into =
  let buf = Buffer.create (String.length text) in
  let rec go i =
    if i >= String.length text then ()
    else if
      i + String.length from <= String.length text
      && String.sub text i (String.length from) = from
    then (
      Buffer.add_string buf into;
      go (i + String.length from))
    else (
      Buffer.add_char buf text.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents buf

let jsdoc schema pad =
  let content = ref (doc_lines schema (String.length pad)) in
  let types =
    match field "type" schema with
    | Some (Message.String type_) -> [ type_ ]
    | Some (Message.Array items) ->
        List.filter_map
          (function Message.String type_ -> Some type_ | _ -> None)
          items
    | _ -> []
  in
  let append label child =
    doc_lines child (String.length pad + String.length label + 2)
    |> List.iteri (fun index line ->
           content :=
             !content
             @ [
                 (if index = 0 then label ^ ": " ^ line
                  else if line = "" then ""
                  else "  " ^ line);
               ])
  in
  if List.mem "array" types then
    (match field "items" schema with
    | Some items -> append "Each item" items
    | None -> ());
  (if
    (List.mem "object" types || field "properties" schema <> None)
    &&
    match field "additionalProperties" schema with
    | Some (Message.Object _) -> true
    | _ -> false
  then
    let label =
      match field "properties" schema with
      | Some (Message.Object (_ :: _)) -> "Each additional value"
      | _ -> "Each value"
    in
    append label (Option.get (field "additionalProperties" schema)));
  match !content with
  | [] -> ""
  | lines ->
      let escaped = List.map (fun line -> replace_all line "*/" "* /") lines in
      (match escaped with
      | [ only ] when String.length pad + String.length only + 7 <= 120 ->
          pad ^ "/** " ^ only ^ " */\n"
      | _ ->
          let body =
            escaped
            |> List.map (fun line ->
                   pad ^ " *" ^ if line = "" then "" else " " ^ line)
            |> String.concat "\n"
          in
          pad ^ "/**\n" ^ body ^ "\n" ^ pad ^ " */\n")

let without schema keys =
  match schema with
  | Message.Object fields ->
      Message.Object
        (List.filter (fun (key, _) -> not (List.mem key keys)) fields)
  | other -> other

let rec render schema ctx depth seen =
  if depth > max_render_depth then "unknown"
  else
    let nested =
      match definitions_of schema with
      | [] -> ctx
      | definitions -> { ctx with definitions = ctx.definitions @ definitions }
    in
    match string_field "$ref" schema with
    | Some ref_ -> (
        match definition_name ref_ with
        | Some name
          when List.mem_assoc name nested.definitions
               && not (List.mem name seen) ->
            intersection
              [
                render (List.assoc name nested.definitions) nested depth
                  (name :: seen);
                render (without schema [ "$ref" ]) nested (depth + 1) seen;
              ]
        | _ -> "unknown")
    | None -> (
        match field "const" schema with
        | Some value -> render_literal value
        | None -> (
            match field "enum" schema with
            | Some (Message.Array values) ->
                values |> List.map render_literal |> String.concat " | "
            | _ -> render_rest schema nested depth seen))

and render_rest schema ctx depth seen =
  let listed =
    match field "anyOf" schema with
    | Some (Message.Array items) -> Some items
    | _ -> (
        match field "oneOf" schema with
        | Some (Message.Array items) -> Some items
        | _ -> None)
  in
  match listed with
  | Some items ->
      let alternatives =
        if
          List.exists
            (fun item -> string_field "type" item = Some "number")
            items
        then List.filter (fun item -> not (effect_number_sentinel item)) items
        else items
      in
      if
        alternatives <> []
        && List.for_all
             (fun item -> string_field "type" item = Some "number")
             alternatives
      then "number"
      else if
        match alternatives with
        | [ first; second ] ->
            string_field "type" first = Some "object"
            && field "properties" first = None
            && string_field "type" second = Some "array"
            && field "items" second = None
        | _ -> false
      then "{}"
      else
        let members =
          List.map (fun item -> render item ctx (depth + 1) seen) alternatives
        in
        if List.mem "unknown" members then "unknown"
        else
          intersection
            [
              String.concat " | " members;
              render (without schema [ "anyOf"; "oneOf" ]) ctx (depth + 1)
                seen;
            ]
  | None -> (
      match field "allOf" schema with
      | Some (Message.Array items) ->
          if
            List.exists
              (fun item -> has_unresolved_ref item ctx.definitions)
              items
          then "unknown"
          else
            intersection
              (render (without schema [ "allOf" ]) ctx (depth + 1) seen
              :: List.map (fun item -> render item ctx (depth + 1) seen) items)
      | _ -> render_typed schema ctx depth seen)

and render_typed schema ctx depth seen =
  match field "type" schema with
  | Some (Message.Array types) ->
      types
      |> List.filter_map (function
           | Message.String type_ ->
               Some
                 (render
                    (Message.Object
                       (("type", Message.String type_)
                       ::
                       (match schema with
                       | Message.Object fields ->
                           List.filter (fun (key, _) -> key <> "type") fields
                       | _ -> [])))
                    ctx (depth + 1) seen)
           | _ -> None)
      |> String.concat " | "
  | _ -> (
      match string_field "type" schema with
      | Some "string" -> "string"
      | Some ("number" | "integer") -> "number"
      | Some "boolean" -> "boolean"
      | Some "null" -> "null"
      | Some "array" ->
          "Array<"
          ^ render
              (Option.value (field "items" schema) ~default:(Message.Object []))
              ctx (depth + 1) seen
          ^ ">"
      | Some "object" -> render_object schema ctx depth seen
      | _ ->
          if field "properties" schema <> None then
            render_object schema ctx depth seen
          else if is_effect_empty_struct schema then "{}"
          else "unknown")

and render_object schema ctx depth seen =
  let required =
    match field "required" schema with
    | Some (Message.Array items) ->
        List.filter_map
          (function Message.String name -> Some name | _ -> None)
          items
    | _ -> []
  in
  let properties =
    match field "properties" schema with
    | Some (Message.Object fields) -> fields
    | _ -> []
  in
  let index_type =
    match field "additionalProperties" schema with
    | Some (Message.Object _ as additional) ->
        Some (render additional ctx (depth + 1) seen)
    | _ -> None
  in
  let field_text (name, value) =
    render_key name
    ^ (if List.mem name required then "" else "?")
    ^ ": "
    ^ render value ctx (depth + 1) seen
  in
  if not ctx.pretty then
    let fields =
      List.map field_text properties
      @ (match index_type with
        | Some index -> [ "[key: string]: " ^ index ]
        | None -> [])
    in
    if fields = [] then "{}" else "{ " ^ String.concat "; " fields ^ " }"
  else if properties = [] && index_type = None then "{}"
  else
    let pad = String.concat "" (List.init (depth + 1) (fun _ -> "  ")) in
    let lines =
      List.map
        (fun ((_, value) as entry) ->
          jsdoc value pad ^ pad ^ field_text entry ^ ",")
        properties
      @ (match index_type with
        | Some index -> [ pad ^ "[key: string]: " ^ index ^ "," ]
        | None -> [])
    in
    "{\n" ^ String.concat "\n" lines ^ "\n"
    ^ String.concat "" (List.init depth (fun _ -> "  "))
    ^ "}"

let to_typescript ?(pretty = false) schema =
  render schema { definitions = []; pretty } 0 []

type input_property = {
  name : string;
  description : string option;
  required : bool;
}

(* inputDocument: a root $ref resolves into its definition *)
let input_document schema =
  let definitions = definitions_of schema in
  match string_field "$ref" schema with
  | None -> Some (schema, definitions)
  | Some ref_ -> (
      match definition_name ref_ with
      | Some name -> (
          match List.assoc_opt name definitions with
          | Some resolved -> Some (resolved, definitions)
          | None -> None)
      | None -> None)

let input_properties schema =
  match input_document schema with
  | None -> []
  | Some (schema, _) ->
      let required =
        match field "required" schema with
        | Some (Message.Array items) ->
            List.filter_map
              (function Message.String name -> Some name | _ -> None)
              items
        | _ -> []
      in
      (match field "properties" schema with
      | Some (Message.Object fields) ->
          List.map
            (fun (name, value) ->
              {
                name;
                description = string_field "description" value;
                required = List.mem name required;
              })
            fields
      | _ -> [])

let is_empty_input schema = to_typescript schema = "{}"

(* A freeform tool whose input is one required string field takes
   that string directly: tools.patch(patchText: string). *)
let string_parameter ~freeform schema =
  if not freeform then None
  else
    match input_document schema with
    | None -> None
    | Some (document, definitions) -> (
        match field "properties" document with
        | Some (Message.Object [ (name, field_schema) ]) ->
            let required =
              match field "required" document with
              | Some (Message.Array items) ->
                  List.mem (Message.String name) items
              | _ -> false
            in
            if string_field "type" field_schema <> Some "string" || not required
            then None
            else
              let label = if identifier_segment name then name else "input" in
              let type_ =
                render field_schema { definitions; pretty = false } 0 []
              in
              let doc = jsdoc field_schema "" in
              let doc =
                if ends_with doc "\n" then
                  String.sub doc 0 (String.length doc - 1) ^ " "
                else doc
              in
              Some (name, "(" ^ doc ^ label ^ ": " ^ type_ ^ ")")
        | _ -> None)

(* describeTool signature: expression + parameter + Promise<output> *)
let signature ~path ~freeform ~input ~output =
  let parameter =
    match string_parameter ~freeform input with
    | Some (_, signature) -> signature
    | None ->
        if is_empty_input input then "()"
        else "(" ^ to_typescript ~pretty:true input ^ ")"
  in
  let output =
    match output with
    | None -> "void"
    | Some schema -> to_typescript ~pretty:true schema
  in
  Codemode.tool_expression path ^ parameter ^ ": Promise<" ^ output ^ ">"
