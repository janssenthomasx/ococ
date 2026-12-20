(* OpenAI freeform tools (opencode packages/ai
   src/protocols/openai-freeform.ts + schema/tools.ts freeformField,
   read as text only): freeform tools as OpenAI custom tools, shared
   by Responses and Chat Completions. Calls keep the normal
   { field: raw } input everywhere else; only the wire carries raw
   text. Other parameters ride a first line as a JSON object,
   // @options: {"timeout": 5000}, then the field's text. *)

type format =
  | Text of string option (* field *)
  | Lark of { grammar : string; field : string option }
  | Regex of { pattern : string; field : string option }

let format_type = function Text _ -> "text" | Lark _ -> "lark" | Regex _ -> "regex"

let format_field = function
  | Text field -> field
  | Lark { field; _ } -> field
  | Regex { field; _ } -> field

(* Freeform declaration as written by a plugin/MCP tool
   (schema/tools.ts Freeform): {type:"text"|"lark"|"regex",
   grammar?, pattern?, field?}. Unknown shapes declare nothing. *)
let format_of_json = function
  | Json.Object _ as json -> (
      let field =
        match Json.find "field" json with
        | Some (Json.String field) -> Some field
        | _ -> None
      in
      match Json.find "type" json with
      | Some (Json.String "text") -> Some (Text field)
      | Some (Json.String "lark") -> (
          match Json.find "grammar" json with
          | Some (Json.String grammar) -> Some (Lark { grammar; field })
          | _ -> None)
      | Some (Json.String "regex") -> (
          match Json.find "pattern" json with
          | Some (Json.String pattern) -> Some (Regex { pattern; field })
          | _ -> None)
      | _ -> None)
  | _ -> None

type tool = {
  name : string;
  description : string;
  input_schema : Json.t;
  freeform : format option;
  native : bool;
}

type option_field = { name : string; schema : Json.t; required : bool }

type options = {
  fields : option_field list;
  description : string;
  grammar : string option;
}

type custom = { field : string; format : format; options : options option }

let prefix = "// @options:"

let encode = Json.to_string

let properties schema =
  match Json.find "properties" schema with
  | Some (Json.Object fields) -> fields
  | _ -> []

let required_names schema =
  match Json.find "required" schema with
  | Some (Json.Array items) ->
      List.filter_map (function Json.String s -> Some s | _ -> None) items
  | _ -> []

(* ToolDefinition.freeformField: the parameter a freeform call
   fills, when it is a required string: the one the format's field
   names, otherwise the input schema's only property. *)
let freeform_field schema freeform =
  let props = properties schema in
  let named = Option.bind freeform format_field in
  if named = None && List.length props <> 1 then None
  else
    match
      List.find_opt
        (fun (name, _) -> Option.value named ~default:name = name)
        props
    with
    | Some (name, (Json.Object _ as property))
      when Json.find "type" property = Some (Json.String "string")
           && List.mem name (required_names schema) ->
        Some name
    | _ -> None

let schema_number schema key =
  match Json.find key schema with
  | Some (Json.Number raw) -> float_of_string_opt raw
  | _ -> None

let minimum schema =
  let plain = Option.value (schema_number schema "minimum") ~default:neg_infinity in
  let exclusive =
    match schema_number schema "exclusiveMinimum" with
    | Some value -> value +. 1.
    | None -> neg_infinity
  in
  max plain exclusive

let lark_string text = encode (Json.String text)

let value_rule schema =
  match Json.find "enum" schema with
  | Some (Json.Array []) -> None
  | Some (Json.Array items) ->
      Some
        ("("
        ^ String.concat " | " (List.map (fun item -> lark_string (encode item)) items)
        ^ ")")
  | _ -> (
      match Json.find "type" schema with
      | Some (Json.String "boolean") -> Some "(\"true\" | \"false\")"
      | Some (Json.String "number") ->
          Some "/-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?/"
      | Some (Json.String "string") ->
          Some "/\"(?:[^\"\\\\\\x00-\\x1f]|\\\\[\"\\\\\\/bfnrt]|\\\\u[0-9a-fA-F]{4})*\"/"
      | Some (Json.String "integer") ->
          let lowest = minimum schema in
          if lowest >= 1. then Some "/[1-9][0-9]*/"
          else if lowest >= 0. then Some "/0|[1-9][0-9]*/"
          else Some "/-?(?:0|[1-9][0-9]*)/"
      | _ -> None)

let sample schema =
  match Json.find "enum" schema with
  | Some (Json.Array (first :: _)) -> first
  | _ -> (
      match Json.find "type" schema with
      | Some (Json.String "boolean") -> Json.Bool true
      | Some (Json.String "string") -> Json.String "..."
      | _ ->
          let value = max 1. (minimum schema) in
          if Float.is_integer value then Json.Number (string_of_int (int_of_float value))
          else Json.Number (Printf.sprintf "%g" value))

let describe field fields =
  let required = List.filter (fun item -> item.required) fields in
  let example =
    if required <> [] then required
    else
      [
        (match
           List.find_opt
             (fun item -> Json.find "type" item.schema = Some (Json.String "boolean"))
             fields
         with
        | Some item -> item
        | None -> List.hd fields);
      ]
  in
  String.concat "\n"
    ([
       (if required = [] then
          Printf.sprintf
            "To set the parameters below, start with a `%s` line holding a JSON object of them, then write `%s` from the next line. Leave the line out to use the defaults."
            prefix field
        else
          Printf.sprintf
            "Start with a `%s` line holding a JSON object of the parameters below, then write `%s` from the next line."
            prefix field);
     ]
    @ List.map
        (fun item ->
          let kind =
            match Json.find "enum" item.schema with
            | Some (Json.Array values) ->
                "one of " ^ String.concat ", " (List.map encode values)
            | _ -> (
                match Json.find "type" item.schema with
                | Some (Json.String t) -> t
                | Some other -> encode other
                | None -> "undefined")
          in
          Printf.sprintf "- `%s` (%s%s)%s" item.name kind
            (if item.required then ", required" else "")
            (match Json.find "description" item.schema with
            | Some (Json.String text) -> ": " ^ text
            | _ -> ""))
        fields
    @ [
        "For example:";
        Printf.sprintf "%s {%s}" prefix
          (String.concat ", "
             (List.map
                (fun item ->
                  encode (Json.String item.name) ^ ": " ^ encode (sample item.schema))
                example));
        Printf.sprintf "<%s>" field;
      ])

let escape_regex char =
  if String.contains "\\^$.*+?()[]{}|/" char then "\\" ^ String.make 1 char
  else String.make 1 char

let escape_class char =
  if String.contains "\\]^-/" char then "\\" ^ String.make 1 char
  else String.make 1 char

(* A regex for text that does not start with [prefix]: it differs
   from the prefix at some character, or is a shorter prefix of it. *)
let not_starting_with text =
  let chars = List.init (String.length text) (String.get text) in
  let head count =
    String.concat "" (List.map escape_regex (List.filteri (fun i _ -> i < count) chars))
  in
  let differs =
    List.mapi (fun index char -> head index ^ "[^" ^ escape_class char ^ "]") chars
  in
  let shorter = List.mapi (fun index _ -> head (index + 1)) (List.tl chars) in
  String.concat "|" (("(?:"
                      ^ String.concat "|" differs
                      ^ ")[\\s\\S]*")
                     :: shorter)

let line_grammar fields rules format =
  let body = match format with Text _ -> "ff_body" | _ -> "fb_start" in
  let plain = match format with Text _ -> "ff_plain" | _ -> body in
  let any_required = List.exists (fun item -> item.required) fields in
  String.concat "\n"
    ([
       Printf.sprintf "start: ff_line %s%s" body
         (if any_required then "" else " | " ^ plain);
       Printf.sprintf "ff_line: %s \" \"* \"{\" \" \"* ff_pair (\" \"* \",\" \" \"* ff_pair)* \" \"* \"}\" \"\\n\""
         (lark_string prefix);
       "ff_pair: "
       ^ String.concat " | "
           (List.map2
              (fun item rule ->
                lark_string (encode (Json.String item.name))
                ^ " \" \"* \":\" \" \"* " ^ rule)
              fields rules);
     ]
    @
    match format with
    | Text _ ->
        [ "ff_body: /[\\s\\S]+/"; "ff_plain: /" ^ not_starting_with prefix ^ "/" ]
    | Regex { pattern; _ } ->
        (* pattern.replace(/\\?\//g, "\\/") *)
        let buf = Buffer.create (String.length pattern + 8) in
        let i = ref 0 in
        while !i < String.length pattern do
          if pattern.[!i] = '\\' && !i + 1 < String.length pattern && pattern.[!i + 1] = '/'
          then (
            Buffer.add_string buf "\\/";
            i := !i + 2)
          else if pattern.[!i] = '/' then (
            Buffer.add_string buf "\\/";
            incr i)
          else (
            Buffer.add_char buf pattern.[!i];
            incr i)
        done;
        [ "fb_start: /" ^ Buffer.contents buf ^ "/" ]
    | Lark { grammar; _ } ->
        (* rename the grammar's start rule to fb_start, first match *)
        let lines = String.split_on_char '\n' grammar in
        let renamed = ref false in
        let lines =
          List.map
            (fun line ->
              if !renamed then line
              else
                let n = String.length line in
                let i = ref 0 in
                while !i < n && (line.[!i] = ' ' || line.[!i] = '\t') do
                  incr i
                done;
                if
                  !i + 5 <= n
                  && String.sub line !i 5 = "start"
                  &&
                  let j = ref (!i + 5) in
                  while !j < n && (line.[!j] = ' ' || line.[!j] = '\t') do
                    incr j
                  done;
                  !j < n && line.[!j] = ':'
                then (
                  renamed := true;
                  String.sub line 0 !i ^ "fb_start"
                  ^ String.sub line (!i + 5) (n - !i - 5))
                else line)
            lines
        in
        [ String.concat "\n" lines ])

(* How a tool goes out: a custom tool when it declares freeform in
   a format the model accepts (none when unset), with its required
   string parameter. Other parameters need a grammar for their
   values, and a raw text body when the model can't take Lark;
   otherwise the tool stays a JSON tool. *)
let resolve (tool : tool) formats =
  match tool.freeform with
  | None -> None
  | Some format ->
      if tool.native then None
      else
        match freeform_field tool.input_schema tool.freeform with
        | None -> None
        | Some field ->
            if not (List.mem (format_type format) formats) then None
            else
              let lark = List.mem "lark" formats in
              let required = required_names tool.input_schema in
              let fields =
                properties tool.input_schema
                |> List.filter (fun (name, _) -> name <> field)
                |> List.map (fun (name, schema) ->
                       {
                         name;
                         schema =
                           (match schema with Json.Object _ -> schema | _ -> Json.Object []);
                         required = List.mem name required;
                       })
              in
              if fields = [] then Some { field; format; options = None }
              else
                let rules = List.filter_map (fun item -> value_rule item.schema) fields in
                if
                  List.length rules <> List.length fields
                  || ((not lark) && format_type format <> "text")
                then None
                else
                  Some
                    {
                      field;
                      format;
                      options =
                        Some
                          {
                            fields;
                            description = describe field fields;
                            grammar =
                              (if lark then Some (line_grammar fields rules format)
                               else None);
                          };
                    }

(* The grammar to send, or None for unconstrained text. *)
let grammar custom =
  match custom.options with
  | Some options ->
      Option.map (fun definition -> ("lark", definition)) options.grammar
  | None -> (
      match custom.format with
      | Text _ -> None
      | Regex { pattern; _ } -> Some ("regex", pattern)
      | Lark { grammar; _ } -> Some ("lark", grammar))

(* The custom tool's description, with how to write the line when
   the tool has other parameters. *)
let description (tool : tool) custom =
  match custom.options with
  | Some options -> tool.description ^ "\n\n" ^ options.description
  | None -> tool.description

let pick fields input =
  Json.Object
    (List.filter_map
       (fun item ->
         match Json.find item.name input with
         | Some value -> Some (item.name, value)
         | None -> None)
       fields)

let decode_line header =
  let text =
    String.sub header (String.length prefix)
      (String.length header - String.length prefix)
  in
  match Json.parse text with
  | Ok (Json.Object _ as value) -> Some value
  | _ -> None

(* Raw text replayed for a past call: its field after a line for
   the other parameters, or the whole input as JSON when the field
   is not a string. The saved header replays as is while it still
   says the same; otherwise a fresh line is written. *)
let to_raw custom input header =
  let value =
    match input with Json.Object _ -> Json.find custom.field input | _ -> None
  in
  match (value, input) with
  | Some (Json.String text), Json.Object _ ->
      let fields =
        match custom.options with Some options -> options.fields | None -> []
      in
      let options = encode (pick fields input) in
      if options = "{}" then text
      else
        let saved =
          match header with
          | Some (Json.String line) -> decode_line line
          | _ -> None
        in
        let same =
          match saved with
          | Some saved -> encode (pick fields saved) = options
          | None -> false
        in
        (match (same, header) with
        | true, Some (Json.String line) -> line
        | _ -> prefix ^ " " ^ options)
        ^ "\n" ^ text
  | _ -> encode (match input with Json.Null -> Json.Object [] | other -> other)

type parsed = { input : string; header : string option }

(* JSON arguments for a raw call, with its line as header. A call
   to an undeclared custom tool fills [input]. A line that isn't a
   JSON object stays raw text, which fails as malformed JSON. *)
let parse custom raw =
  let field = match custom with Some custom -> custom.field | None -> "input" in
  let has_options =
    match custom with Some { options = Some _; _ } -> true | _ -> false
  in
  let starts =
    String.length raw >= String.length prefix
    && String.sub raw 0 (String.length prefix) = prefix
  in
  match String.index_opt raw '\n' with
  | Some stop when has_options && starts ->
      let header = String.sub raw 0 stop in
      (match decode_line header with
      | None -> { input = raw; header = None }
      | Some (Json.Object entries) ->
          let body =
            String.sub raw (stop + 1) (String.length raw - stop - 1)
          in
          let entries =
            List.filter (fun (name, _) -> name <> field) entries
            @ [ (field, Json.String body) ]
          in
          { input = encode (Json.Object entries); header = Some header }
      | Some _ -> { input = raw; header = None })
  | _ ->
      { input = encode (Json.Object [ (field, Json.String raw) ]); header = None }

(* Streamed raw text is re-encoded as JSON-argument fragments, so
   the tool-input events match a JSON tool's. *)
let stream_delta raw =
  let encoded = encode (Json.String raw) in
  String.sub encoded 1 (String.length encoded - 2)

let stream_start custom raw =
  let field = match custom with Some custom -> custom.field | None -> "input" in
  "{" ^ encode (Json.String field) ^ ":\"" ^ stream_delta raw

let stream_end = "\"}"

(* Pending custom call, mirroring ToolStream.PendingTool. *)
type pending = {
  id : string;
  name : string;
  input : string;
  native : Json.t option;
}

let settle pending custom metadata_key raw =
  let parsed = parse custom raw in
  match parsed.header with
  | None -> { pending with input = parsed.input }
  | Some header ->
      let native =
        match pending.native with
        | Some (Json.Object entries) -> entries
        | _ -> []
      in
      let existing =
        match List.assoc_opt metadata_key native with
        | Some (Json.Object entries) -> entries
        | _ -> []
      in
      let merged =
        List.filter (fun (name, _) -> name <> "header") existing
        @ [ ("header", Json.String header) ]
      in
      {
        pending with
        input = parsed.input;
        native =
          Some
            (Json.Object
               (List.filter (fun (name, _) -> name <> metadata_key) native
               @ [ (metadata_key, Json.Object merged) ]));
      }

(* Close the JSON fragment of each open custom call, and set its
   input from the raw text. With a final raw input that the
   streamed fragments don't decode to, the final one sets the
   input and the streamed one stays unclosed. *)
let close state keys customs metadata_key final =
  List.fold_left
    (fun (state, events) key ->
      match List.assoc_opt key state with
      | None -> (state, events)
      | Some pending ->
          let definition = List.assoc_opt pending.name customs in
          let field =
            match definition with Some custom -> custom.field | None -> "input"
          in
          let streamed =
            match Json.parse (pending.input ^ stream_end) with
            | Ok value -> (
                match Json.find field value with
                | Some (Json.String text) -> Some text
                | _ -> None)
            | Error _ -> None
          in
          let replace entry =
            List.map (fun (k, e) -> if k = key then (k, entry) else (k, e)) state
          in
          (match final with
          | Some final when streamed <> Some final ->
              (replace (settle pending definition metadata_key final), events)
          | _ ->
              let appended = { pending with input = pending.input ^ stream_end } in
              let entry =
                match streamed with
                | Some text -> settle appended definition metadata_key text
                | None -> appended
              in
              ( replace entry,
                events
                @ [
                    Ai_tool_stream.Input_delta
                      {
                        id = pending.id;
                        name = pending.name;
                        text = stream_end;
                        input = Ai_tool_stream.partial_input entry.input;
                      };
                  ] )))
    (state, []) keys

(* Provider metadata marking a call that arrived as a custom tool call. *)
let metadata item_id custom =
  if custom then
    Json.Object [ ("itemId", Json.String item_id); ("custom", Json.Bool true) ]
  else Json.Object [ ("itemId", Json.String item_id) ]

(* Whether a replayed call keeps its item id: only when it goes
   out as the type it arrived as. *)
let keeps_item_id native key custom =
  let arrived =
    match native with
    | Some value -> (
        match Json.find key value with
        | Some entry -> Json.find "custom" entry = Some (Json.Bool true)
        | None -> false)
    | None -> false
  in
  arrived = custom
