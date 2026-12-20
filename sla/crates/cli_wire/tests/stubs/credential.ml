type metadata = (string * Json.t) list

type value =
  | Key of { key : string; metadata : metadata option }
  | OAuth of {
      method_id : string;
      refresh : string;
      access : string;
      expires : int;
      metadata : metadata option;
    }
  | External of { method_id : string; metadata : metadata option }

type entry = {
  id : string;
  integration_id : string;
  label : string;
  active : bool;
  value : value;
}

type store = entry list

let list store integration_id =
  List.filter (fun entry -> entry.integration_id = integration_id) store

let method_name = function
  | Key _ -> "key"
  | OAuth _ -> "oauth"
  | External _ -> "external"

let expiring ?(margin_ms = 5 * 60 * 1000) ~now_ms = function
  | OAuth { expires; _ } -> expires <> 0 && expires <= now_ms + margin_ms
  | Key _ | External _ -> false
