(* Mcp_resilience stub: the backoff / saved-key / saved-codec
   logic of lib/mcp_resilience.ml for real; prune applies the
   same TTL rule directly over the Kv stub table (the real one
   issues one DELETE with the same predicate). *)

type retained = {
  tools : Mcp.tool list;
  instructions : string option;
  skills : Mcp.skill list;
}

type retry = { failures : int; retry_at : int }

let backoff_ms = 1_000
let max_backoff_ms = 10_000

let next_retry previous now =
  let failures = (match previous with Some r -> r.failures | None -> 0) + 1 in
  {
    failures;
    retry_at =
      now + min (backoff_ms * (1 lsl (failures - 1))) max_backoff_ms;
  }

let cold_start_backoff_ms = 2_000
let cold_start_retries = 6

let next_cold_start_retry previous now =
  let failures = (match previous with Some r -> r.failures | None -> 0) + 1 in
  if failures > cold_start_retries then None
  else
    let rec pow4 = function 0 -> 1 | n -> 4 * pow4 (n - 1) in
    Some
      {
        failures;
        retry_at = now + (cold_start_backoff_ms * pow4 (failures - 1));
      }

let saved_prefix = "mcp/tools/"
let saved_ttl_ms = 30 * 24 * 60 * 60 * 1000

let rec canonical_json = function
  | Json.Array items ->
      "[" ^ String.concat "," (List.map canonical_json items) ^ "]"
  | Json.Object fields ->
      let fields =
        List.sort (fun (a, _) (b, _) -> String.compare a b) fields
      in
      "{"
      ^ String.concat ","
          (List.map
             (fun (key, value) ->
               Json.to_string (Json.String key) ^ ":" ^ canonical_json value)
             fields)
      ^ "}"
  | value -> Json.to_string value

let non_empty = function
  | None -> Json.Null
  | Some [] -> Json.Null
  | Some pairs ->
      Json.Object (List.map (fun (k, v) -> (k, Json.String v)) pairs)

let opt_string = function Some text -> Json.String text | None -> Json.Null

let saved_key ?workspace_id ?credential ?cwd (config : Mcp.server_config) =
  let body =
    match config with
    | Mcp.Remote remote ->
        Json.Object
          [
            ("workspaceID", opt_string workspace_id);
            ("type", Json.String "remote");
            ("url", Json.String remote.url);
            ("credential", opt_string credential);
            ("headers", non_empty remote.headers);
            ("codemode", Json.Bool (remote.codemode <> Some false));
            ("timeout", Json.Null);
            ("protocol", Json.Null);
            ("oauth", Json.Null);
            ("disabled", Json.Null);
            ("pool", Json.Null);
          ]
    | Mcp.Local local ->
        Json.Object
          [
            ("workspaceID", opt_string workspace_id);
            ("type", Json.String "local");
            ("command", Json.Array (List.map (fun p -> Json.String p) local.command));
            ("cwd", opt_string cwd);
            ("environment", non_empty local.environment);
            ("timeout", Json.Null);
            ("protocol", Json.Null);
            ("disabled", Json.Null);
            ("pool", Json.Null);
            ("codemode", Json.Null);
          ]
  in
  saved_prefix ^ Provider_bedrock.sha256_hex (canonical_json body)

let tool_to_json (tool : Mcp.tool) =
  Json.Object
    ([ ("name", Json.String tool.name) ]
    @ (match tool.title with
       | Some title -> [ ("title", Json.String title) ]
       | None -> [])
    @ (match tool.description with
       | Some description -> [ ("description", Json.String description) ]
       | None -> [])
    @ [ ("inputSchema", tool.input_schema) ]
    @ (match tool.output_schema with
       | Some schema -> [ ("outputSchema", schema) ]
       | None -> [])
    @ (match tool.annotations with
       | Some annotations -> [ ("annotations", annotations) ]
       | None -> [])
    @ (match tool.meta with
       | Some meta -> [ ("_meta", meta) ]
       | None -> []))

let encode_saved ~updated (retained : retained) =
  Json.Object
    ([ ("updated", Json.Number (string_of_int updated)) ]
    @ (match retained.instructions with
       | Some instructions -> [ ("instructions", Json.String instructions) ]
       | None -> [])
    @ [
        ( "skills",
          Json.Array (List.map (fun (skill : Mcp.skill) -> skill.raw) retained.skills) );
        ( "tools",
          Json.Array (List.map tool_to_json retained.tools) );
      ])

let string_field fields name =
  match List.assoc_opt name fields with
  | Some (Json.String value) -> Some value
  | _ -> None

let object_field fields name =
  match List.assoc_opt name fields with
  | Some (Json.Object _ as value) -> Some value
  | _ -> None

let tool_of_json ~server = function
  | Json.Object fields -> (
      match (string_field fields "name", object_field fields "inputSchema") with
      | Some name, Some (Json.Object schema as input_schema)
        when string_field schema "type" = Some "object" ->
          Some
            {
              Mcp.server;
              name;
              title = string_field fields "title";
              description = string_field fields "description";
              input_schema;
              output_schema = object_field fields "outputSchema";
              annotations = object_field fields "annotations";
              meta = object_field fields "_meta";
              codemode = true;
            }
      | _ -> None)
  | _ -> None

let decode_saved ~server = function
  | Some (Json.Object fields) -> (
      match List.assoc_opt "updated" fields with
      | Some (Json.Number _) -> (
          match List.assoc_opt "tools" fields with
          | Some (Json.Array items) ->
              let tools = List.map (tool_of_json ~server) items in
              if List.exists Option.is_none tools then None
              else
                let skills =
                  match List.assoc_opt "skills" fields with
                  | Some (Json.Array entries) ->
                      List.filter_map Mcp.decode_skill entries
                  | _ -> []
                in
                Some
                  {
                    tools = List.filter_map Fun.id tools;
                    instructions = string_field fields "instructions";
                    skills;
                  }
          | _ -> None)
      | _ -> None)
  | _ -> None

let prune db =
  let scanned_at = Int64.to_int (Sqlite_store.now_ms ()) in
  let before = scanned_at - saved_ttl_ms in
  let end_key = Kv.prefix_end saved_prefix in
  List.iter
    (fun (key, row) ->
      let in_range =
        key >= saved_prefix
        && (match end_key with Some end_ -> key < end_ | None -> true)
      in
      let updated_missing =
        match row.Kv.value with
        | Json.Object fields -> (
            match List.assoc_opt "updated" fields with
            | Some (Json.Number _) -> false
            | _ -> true)
        | _ -> true
      in
      if
        in_range && row.Kv.time_updated <= scanned_at
        && (row.Kv.time_updated < before || updated_missing)
      then Kv.remove db key)
    (Kv.entries db);
  Mwlog.add (Printf.sprintf "resilience.prune %s" db.Sqlite_store.path)
