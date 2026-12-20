(* Stub: lib/mcp_wiring.ml surface tool_namespace_wire uses
   (local mirror per batch AF2: mcp_wiring is ported in
   parallel). find/resources/resource_catalog/read_resource keep
   the real branching (unknown -> "MCP server not found: X",
   unconnected -> empty catalog / Ok None, failing catalogs read
   empty in the merged catalog, sort_catalog ordering); the
   per-server catalog/read outcomes are scripted. catalog_json
   and resource_content_json are verbatim. *)

type connection = Connected

type server_state = {
  name : string;
  mutable connection : connection option;
  mutable catalog_result : (Mcp.resource list * Mcp.resource_template list, string) result;
  mutable read_queue :
    (Mcp.resource_content option, string) result list;
}

type t = { servers : server_state list }


let make_server name =
  {
    name;
    connection = None;
    catalog_result = Ok ([], []);
    read_queue = [];
  }

let find registry name =
  List.find_opt (fun (state : server_state) -> state.name = name) registry.servers

let not_found name = "MCP server not found: " ^ name

type resource_catalog = {
  resources : Mcp.resource list;
  templates : Mcp.resource_template list;
}

let empty_catalog = { resources = []; templates = [] }

let sort_catalog catalog =
  {
    resources =
      List.sort
        (fun (a : Mcp.resource) (b : Mcp.resource) ->
          match String.compare a.server b.server with
          | 0 -> (
              match String.compare a.name b.name with
              | 0 -> String.compare a.uri b.uri
              | order -> order)
          | order -> order)
        catalog.resources;
    templates =
      List.sort
        (fun (a : Mcp.resource_template) (b : Mcp.resource_template) ->
          match String.compare a.server b.server with
          | 0 -> (
              match String.compare a.name b.name with
              | 0 -> String.compare a.uri_template b.uri_template
              | order -> order)
          | order -> order)
        catalog.templates;
  }

let catalog_of entry =
  match entry.catalog_result with
  | Error _ as error -> error
  | Ok (resources, templates) ->
      Ok
        (sort_catalog
           {
             resources =
               List.map
                 (fun (resource : Mcp.resource) ->
                   { resource with Mcp.server = entry.name })
                 resources;
             templates =
               List.map
                 (fun (template : Mcp.resource_template) ->
                   { template with Mcp.server = entry.name })
                 templates;
           })

let resources registry ~server =
  Log.add ("mcp.resources server=" ^ server);
  match find registry server with
  | None -> Error (not_found server)
  | Some entry -> (
      match entry.connection with
      | None -> Ok empty_catalog
      | Some _ -> catalog_of entry)

let resource_catalog registry =
  Log.add ("mcp.resource_catalog");
  registry.servers
  |> List.concat_map (fun entry ->
         match entry.connection with
         | None -> []
         | Some _ -> (
             match catalog_of entry with
             | Ok catalog -> [ catalog ]
             | Error _ -> []))
  |> List.fold_left
       (fun acc catalog ->
         {
           resources = acc.resources @ catalog.resources;
           templates = acc.templates @ catalog.templates;
         })
       empty_catalog
  |> sort_catalog

let read_resource registry ~server ~uri =
  Log.add (Printf.sprintf "mcp.read_resource server=%s uri=%s" server uri);
  match find registry server with
  | None -> Error (not_found server)
  | Some entry -> (
      match entry.connection with
      | None -> Ok None
      | Some _ -> (
          match entry.read_queue with
          | [] -> Ok None
          | result :: rest ->
              entry.read_queue <- rest;
              Result.map
                (Option.map (fun (content : Mcp.resource_content) ->
                     { content with Mcp.server = entry.name }))
                result))

let resource_json (resource : Mcp.resource) =
  Json.Object
    ([
       ("server", Json.String resource.server);
       ("name", Json.String resource.name);
       ("uri", Json.String resource.uri);
     ]
     @ (match resource.description with
        | Some text -> [ ("description", Json.String text) ]
        | None -> [])
     @
     match resource.mime_type with
     | Some text -> [ ("mimeType", Json.String text) ]
     | None -> [])

let resource_template_json (template : Mcp.resource_template) =
  Json.Object
    ([
       ("server", Json.String template.server);
       ("name", Json.String template.name);
       ("uriTemplate", Json.String template.uri_template);
     ]
     @ (match template.description with
        | Some text -> [ ("description", Json.String text) ]
        | None -> [])
     @
     match template.mime_type with
     | Some text -> [ ("mimeType", Json.String text) ]
     | None -> [])

let catalog_json catalog =
  Json.Object
    [
      ("resources", Json.Array (List.map resource_json catalog.resources));
      ( "templates",
        Json.Array (List.map resource_template_json catalog.templates) );
    ]

let resource_content_json (content : Mcp.resource_content) =
  let part_json = function
    | Mcp.Resource_text { uri; text; mime_type; meta } ->
        Json.Object
          ([
             ("type", Json.String "text");
             ("uri", Json.String uri);
             ("text", Json.String text);
           ]
           @ (match mime_type with
              | Some text -> [ ("mimeType", Json.String text) ]
              | None -> [])
           @ (match meta with Some meta -> [ ("_meta", meta) ] | None -> []))
    | Mcp.Resource_blob { uri; blob; mime_type; meta } ->
        Json.Object
          ([
             ("type", Json.String "blob");
             ("uri", Json.String uri);
             ("blob", Json.String blob);
           ]
           @ (match mime_type with
              | Some text -> [ ("mimeType", Json.String text) ]
              | None -> [])
           @ (match meta with Some meta -> [ ("_meta", meta) ] | None -> []))
  in
  Json.Object
    [
      ("server", Json.String content.server);
      ("uri", Json.String content.uri);
      ("contents", Json.Array (List.map part_json content.contents));
    ]
