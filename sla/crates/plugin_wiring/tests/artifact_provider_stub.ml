(* Mirror stub for lib/artifact_provider.ml (provider types). *)

type publish_input = {
  id : string;
  title : string;
  entry : string;
  visibility : string;
  destination : string;
  manifest : Json.t;
  assets : (string * string) list;
  server_files : (string * string) list;
  receipt : Json.t option;
  session_id : string option;
}

type target = { id : string; title : string; receipt : Json.t option }

type published = { url : string option; receipt : Json.t option }

type provider = {
  id : string;
  name : string;
  capabilities : string list;
  audiences : string list;
  default_audience : string;
  prompt : string;
  destination : target -> (string, string) result;
  create : publish_input -> (published, string) result;
  update : string -> publish_input -> (published, string) result;
  read : string -> Json.t option -> ((string * string) list, string) result;
  delete : string -> Json.t option -> (unit, string) result;
}
