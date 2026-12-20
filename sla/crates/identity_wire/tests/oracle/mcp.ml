type timeout = {
  startup : int option;
  catalog : int option;
  execution : int option;
}

let no_timeout = { startup = None; catalog = None; execution = None }

(* client.ts DEFAULT_*_TIMEOUT *)
let default_startup_timeout = 30_000
let default_catalog_timeout = 30_000
let default_execution_timeout = 12 * 60 * 60 * 1_000

type protocol = Legacy | Auto | V2026_07_28

let protocol_to_string = function
  | Legacy -> "legacy"
  | Auto -> "auto"
  | V2026_07_28 -> "2026-07-28"

let protocol_of_string = function
  | "legacy" -> Some Legacy
  | "auto" -> Some Auto
  | "2026-07-28" -> Some V2026_07_28
  | _ -> None

type oauth = {
  client_id : string option;
  client_secret : string option;
  scope : string option;
  callback_port : int option;
  redirect_uri : string option;
  auth_server_metadata_url : string option;
}


type oauth_setting = Oauth_default | Oauth_disabled | Oauth_config of oauth

type local = {
  command : string list;
  cwd : string option;
  environment : (string * string) list option;
  disabled : bool option;
  codemode : bool option;
  timeout : timeout option;
  protocol : protocol option;
  pool : bool option;
}

type remote = {
  url : string;
  headers : (string * string) list option;
  oauth : oauth_setting;
  identity : string option;
  disabled : bool option;
  codemode : bool option;
  timeout : timeout option;
  protocol : protocol option;
  pool : bool option;
}

type server_config = Local of local | Remote of remote


let string_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.String value) -> Some value
  | _ -> None

let bool_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.Bool value) -> Some value
  | _ -> None

type tool = {
  server : string;
  name : string;
  title : string option;
  description : string option;
  input_schema : Json.t;
  output_schema : Json.t option;
  annotations : Json.t option;
  meta : Json.t option;
  codemode : bool;
}


type skill_file_entry = { uri : string; digest : string; size : int }

type skill = {
  uri : string;
  frontmatter : Json.t;
  resources : [ `Dynamic | `Files of skill_file_entry list ];
  raw : Json.t;
}


let decode_skill value =
  match value with
  | Json.Object fields -> (
      match
        ( string_field fields "uri",
          List.assoc_opt "frontmatter" fields,
          List.assoc_opt "resources" fields )
      with
      | Some uri, Some (Json.Object frontmatter as frontmatter_json), resources
        when string_field frontmatter "name" <> None
             && string_field frontmatter "description" <> None -> (
          match resources with
          | Some (Json.String "dynamic") ->
              Some
                {
                  uri;
                  frontmatter = frontmatter_json;
                  resources = `Dynamic;
                  raw = value;
                }
          | Some (Json.Array items) ->
              let files =
                List.filter_map
                  (function
                    | Json.Object file -> (
                        match
                          ( string_field file "uri",
                            string_field file "digest",
                            Option.bind (List.assoc_opt "size" file) Json.as_int
                          )
                        with
                        | Some uri, Some digest, Some size ->
                            Some { uri; digest; size }
                        | _ -> None)
                    | _ -> None)
                  items
              in
              if List.length files = List.length items then
                Some
                  {
                    uri;
                    frontmatter = frontmatter_json;
                    resources = `Files files;
                    raw = value;
                  }
              else None
          | _ -> None)
      | _ -> None)
  | _ -> None

(* Saved entries that still match the skill entry schema. *)
