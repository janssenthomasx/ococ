(* Mirror stub for lib/tool_namespace.ml: three
   scripted definitions (session rename, artifact
   create, machine copy) with effective_name /
   qualified_path / find_effective / unavailable
   verbatim and scripted decode/validate/
   permission_requests. *)

type definition = {
  namespace : string;
  name : string;
  id : string;
  description : string;
  permission_action : string;
  idempotent : bool;
  pinned : bool;
  async_ : bool option;
  native : Message.json option;
}

let effective_name definition =
  String.map (fun c -> if c = '.' then '_' else c) definition.namespace
  ^ "_" ^ definition.name

let qualified_path definition = definition.namespace ^ "." ^ definition.name

let definitions =
  [
    {
      namespace = "opencode.session";
      name = "rename";
      id = "opencode.tools";
      description = "Rename a session (stub).";
      permission_action = "session";
      idempotent = false;
      pinned = false;
      async_ = None;
      native = None;
    };
    {
      namespace = "opencode";
      name = "artifact_create";
      id = "opencode.tools";
      description = "Create an artifact (stub).";
      permission_action = "artifact";
      idempotent = false;
      pinned = true;
      async_ = Some true;
      native = Some (Message.Object [ ("type", Message.String "hosted") ]);
    };
    {
      namespace = "machine";
      name = "copy";
      id = "opencode.machine";
      description = "Copy a file between machines (stub).";
      permission_action = "machine";
      idempotent = true;
      pinned = false;
      async_ = None;
      native = None;
    };
  ]

let find_effective name =
  List.find_opt (fun d -> effective_name d = name) definitions

type permission_request = {
  action : string;
  resources : string list;
  save : string list option;
  metadata : (string * string) list;
}

let fields = function Message.Object fields -> fields | _ -> []

let string_field input name =
  match List.assoc_opt name (fields input) with
  | Some (Message.String value) -> Some value
  | _ -> None

let decode _definition input =
  match input with
  | Message.Object fields ->
      if List.mem_assoc "decode_err" fields then
        Error [ ("x", "Missing key") ]
      else Ok ()
  | _ -> Error [ ("root", "Expected an object") ]

let validate ~session_id definition input =
  ignore session_id;
  match qualified_path definition with
  | "machine.copy" -> (
      match string_field input "to" with
      | Some "SELF" -> Error "transfer refused"
      | _ -> Ok ())
  | _ -> Ok ()

let permission_requests ~cwd definition input =
  ignore cwd;
  match qualified_path definition with
  | "opencode.session.rename" ->
      [
        {
          action = "session";
          resources = [ "*" ];
          save = Some [ "*" ];
          metadata = [];
        };
      ]
  | "machine.copy" ->
      [
        {
          action = "machine";
          resources =
            [ Option.value (string_field input "from") ~default:"-" ];
          save = None;
          metadata =
            [
              ( "to",
                Option.value (string_field input "to") ~default:"-" );
            ];
        };
      ]
  | _ -> []

let unavailable definition =
  Printf.sprintf "Unable to run %s: no host service is available in this session."
    (qualified_path definition)
