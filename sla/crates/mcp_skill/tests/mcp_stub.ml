(* Stub of the Mcp skill types (verbatim from lib/mcp.ml) for the
   mcp_skill oracle. *)

type skill_file_entry = { uri : string; digest : string; size : int }

type skill = {
  uri : string;
  frontmatter : Json.t;
  resources : [ `Dynamic | `Files of skill_file_entry list ];
  raw : Json.t;
}
