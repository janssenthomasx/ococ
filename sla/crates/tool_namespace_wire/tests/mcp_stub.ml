(* Stub: lib/mcp.ml resource types tool_namespace_wire and the
   Mcp_wiring stub use. *)

type resource = {
  server : string;
  name : string;
  uri : string;
  title : string option;
  description : string option;
  mime_type : string option;
  raw : Json.t;
}

type resource_template = {
  server : string;
  name : string;
  uri_template : string;
  title : string option;
  description : string option;
  mime_type : string option;
  raw : Json.t;
}

type resource_content_part =
  | Resource_text of {
      uri : string;
      text : string;
      mime_type : string option;
      meta : Json.t option;
    }
  | Resource_blob of {
      uri : string;
      blob : string;
      mime_type : string option;
      meta : Json.t option;
    }

type resource_content = {
  server : string;
  uri : string;
  contents : resource_content_part list;
}
