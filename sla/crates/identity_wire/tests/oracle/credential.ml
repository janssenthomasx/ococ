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

(* Credential.Info in core/src/credential.ts: Entry without [active]. *)
type info = {
  info_id : string;
  info_integration_id : string;
  info_label : string;
  info_value : value;
}

let info_of_entry entry =
  {
    info_id = entry.id;
    info_integration_id = entry.integration_id;
    info_label = entry.label;
    info_value = entry.value;
  }

let method_name = function
  | Key _ -> "key"
  | OAuth _ -> "oauth"
  | External _ -> "external"

