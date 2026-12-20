(* Mirror stub for lib/plugin_js.ml: scripted plugin hosts
   (G296). The oracle driver queues spawn/load/hook/tool/
   artifact/dispose outcomes; every host-visible event is
   logged to Pwlog in the SLA harness canonical form. Load
   result parsing and reload application are the real
   plugin_js.ml logic. *)

type runtime = Ocaml

type reverse_handler = string -> Json.t -> (Json.t, string) result

type host = {
  runtime : runtime;
  on_reverse : reverse_handler option;
  pid : int;
  program : string;
  mutable closed : bool;
}

type hook_registration = {
  domain : string;
  name : string;
  provider_id : string option;
}

type tool_info = {
  name : string;
  description : string;
  input : Json.t option;
  async_ : bool option;
  native : Json.t option;
  freeform : Ai_freeform.format option;
}

type command_info = { name : string; description : string option }

type artifact_provider_info = {
  artifact_id : string;
  artifact_name : string;
  capabilities : string list;
  audiences : string list;
  default_audience : string;
  prompt : string;
  has_read : bool;
}

type callback_provider_info = {
  provider_id : string;
  provider_name : string option;
  has_init : bool;
  has_base : bool;
}

type loaded = {
  id : string;
  hooks : hook_registration list;
  tools : tool_info list;
  rpcs : string list;
  commands : command_info list;
  transforms : Json.t;
  mutable artifact_providers : artifact_provider_info list;
  mutable artifact_default : string option;
  mutable vcs_providers : callback_provider_info list;
  mutable vcs_default : string option;
  mutable worktree_providers : callback_provider_info list;
  mutable worktree_default : string option;
}

let string_field name json =
  match Json.find name json with Some (Json.String s) -> Some s | _ -> None

let artifact_providers_of_json result =
  let strings name item =
    match Json.find name item with
    | Some (Json.Array items) ->
        List.filter_map
          (function Json.String value -> Some value | _ -> None)
          items
    | _ -> []
  in
  match Json.find "artifactProviders" result with
  | Some (Json.Array items) ->
      List.filter_map
        (fun item ->
          match string_field "id" item with
          | Some artifact_id ->
              Some
                {
                  artifact_id;
                  artifact_name =
                    Option.value (string_field "name" item)
                      ~default:artifact_id;
                  capabilities = strings "capabilities" item;
                  audiences = strings "audiences" item;
                  default_audience =
                    Option.value (string_field "defaultAudience" item)
                      ~default:"local";
                  prompt =
                    Option.value (string_field "prompt" item) ~default:"";
                  has_read =
                    (match Json.find "hasRead" item with
                     | Some (Json.Bool value) -> value
                     | _ -> false);
                }
          | None -> None)
        items
  | _ -> []

let apply_artifact_reload (loaded : loaded) params =
  loaded.artifact_providers <- artifact_providers_of_json params;
  loaded.artifact_default <- string_field "artifactDefault" params

let callback_providers_of_json kind result =
  match Json.find (kind ^ "Providers") result with
  | Some (Json.Array items) ->
      List.filter_map
        (fun item ->
          match string_field "id" item with
          | Some provider_id ->
              Some
                {
                  provider_id;
                  provider_name = string_field "name" item;
                  has_init =
                    (match Json.find "hasInit" item with
                     | Some (Json.Bool value) -> value
                     | _ -> false);
                  has_base =
                    (match Json.find "hasBase" item with
                     | Some (Json.Bool value) -> value
                     | _ -> false);
                }
          | None -> None)
        items
  | _ -> []

let apply_callback_reload (loaded : loaded) kind params =
  if Json.find (kind ^ "Providers") params = None then ()
  else if kind = "vcs" then begin
    loaded.vcs_providers <- callback_providers_of_json "vcs" params;
    loaded.vcs_default <- string_field "vcsDefault" params
  end
  else begin
    loaded.worktree_providers <-
      callback_providers_of_json "worktree" params;
    loaded.worktree_default <- string_field "worktreeDefault" params
  end

(* ---------- scripted steps ---------- *)

type spawn_step = { sp_program : string; mutable sp_used : bool; sp_result : (int, string) result }

type load_step = {
  ld_program : string;
  mutable ld_used : bool;
  ld_result : (Json.t, string) result;
  mutable ld_reverses : (string * Json.t) list;
}

type hook_step = {
  hk_plugin : string;
  hk_domain : string;
  hk_name : string;
  mutable hk_used : bool;
  hk_result : (Json.t, string) result;
  hk_mode : int;
  hk_set_key : string;
  hk_set_value : Json.t;
}

type tool_step = {
  tl_plugin : string;
  tl_name : string;
  mutable tl_used : bool;
  tl_result : (Json.t, string) result;
}

type artifact_step = {
  ar_plugin : string;
  ar_provider : string;
  ar_op : string;
  mutable ar_used : bool;
  ar_result : (Json.t, string) result;
}

type dispose_step = {
  dp_plugin : string;
  mutable dp_used : bool;
  dp_result : (unit, string) result;
}

let spawn_steps : spawn_step list ref = ref []
let load_steps : load_step list ref = ref []
let hook_steps : hook_step list ref = ref []
let tool_steps : tool_step list ref = ref []
let artifact_steps : artifact_step list ref = ref []
let dispose_steps : dispose_step list ref = ref []

let spawn_ok program pid =
  spawn_steps :=
    !spawn_steps @ [ { sp_program = program; sp_used = false; sp_result = Ok pid } ]

let spawn_err program err =
  spawn_steps :=
    !spawn_steps @ [ { sp_program = program; sp_used = false; sp_result = Error err } ]

let load_ok program result =
  load_steps :=
    !load_steps
    @ [ { ld_program = program; ld_used = false; ld_result = Ok result; ld_reverses = [] } ]

let load_err program err =
  load_steps :=
    !load_steps
    @ [ { ld_program = program; ld_used = false; ld_result = Error err; ld_reverses = [] } ]

let load_reverse method_name params =
  match List.rev !load_steps with
  | [] -> ()
  | step :: _ -> step.ld_reverses <- step.ld_reverses @ [ (method_name, params) ]

let hook_ok plugin domain name mode event set_key set_value =
  hook_steps :=
    !hook_steps
    @ [
        {
          hk_plugin = plugin;
          hk_domain = domain;
          hk_name = name;
          hk_used = false;
          hk_result = Ok event;
          hk_mode = mode;
          hk_set_key = set_key;
          hk_set_value = set_value;
        };
      ]

let hook_err plugin domain name err =
  hook_steps :=
    !hook_steps
    @ [
        {
          hk_plugin = plugin;
          hk_domain = domain;
          hk_name = name;
          hk_used = false;
          hk_result = Error err;
          hk_mode = 1;
          hk_set_key = "";
          hk_set_value = Json.Null;
        };
      ]

let tool_ok plugin name result =
  tool_steps :=
    !tool_steps @ [ { tl_plugin = plugin; tl_name = name; tl_used = false; tl_result = Ok result } ]

let tool_err plugin name err =
  tool_steps :=
    !tool_steps @ [ { tl_plugin = plugin; tl_name = name; tl_used = false; tl_result = Error err } ]

let artifact_ok plugin provider op result =
  artifact_steps :=
    !artifact_steps
    @ [ { ar_plugin = plugin; ar_provider = provider; ar_op = op; ar_used = false; ar_result = Ok result } ]

let artifact_err plugin provider op err =
  artifact_steps :=
    !artifact_steps
    @ [ { ar_plugin = plugin; ar_provider = provider; ar_op = op; ar_used = false; ar_result = Error err } ]

let dispose_ok plugin =
  dispose_steps :=
    !dispose_steps @ [ { dp_plugin = plugin; dp_used = false; dp_result = Ok () } ]

let dispose_err plugin err =
  dispose_steps :=
    !dispose_steps @ [ { dp_plugin = plugin; dp_used = false; dp_result = Error err } ]

let timeout_str = function Some t -> string_of_int t | None -> "-"

let spawn_ocaml ?on_reverse ~program () =
  let step =
    List.find_opt
      (fun s -> s.sp_program = program && not s.sp_used)
      !spawn_steps
  in
  match step with
  | Some step -> (
      step.sp_used <- true;
      match step.sp_result with
      | Ok pid ->
          Pwlog.add
            (Printf.sprintf "spawn program=%s -> pid=%d" program pid);
          Ok { runtime = Ocaml; on_reverse; pid; program; closed = false }
      | Error err ->
          Pwlog.add (Printf.sprintf "spawn program=%s -> err %s" program err);
          Error err)
  | None ->
      let err = "unscripted spawn: " ^ program in
      Pwlog.add (Printf.sprintf "spawn program=%s -> err %s" program err);
      Error err

let reverse_observer : (string -> Json.t -> unit) ref = ref (fun _ _ -> ())

let fire_reverse host method_name params =
  !reverse_observer method_name params;
  let result =
    match host.on_reverse with
    | Some handler -> handler method_name params
    | None -> Error ("Unknown reverse method: " ^ method_name)
  in
  (match result with
   | Ok value ->
       Pwlog.add
         (Printf.sprintf "reverse method=%s params=%s -> ok %s" method_name
            (Json.to_string params) (Json.to_string value))
   | Error err ->
       Pwlog.add
         (Printf.sprintf "reverse method=%s params=%s -> err %s" method_name
            (Json.to_string params) err));
  result

let loaded_of_result result id =
  let hooks =
    match Json.find "hooks" result with
    | Some (Json.Array items) ->
        List.filter_map
          (fun item ->
            match (string_field "domain" item, string_field "name" item) with
            | Some domain, Some name when Plugin.is_hook_point domain name ->
                Some { domain; name; provider_id = string_field "providerID" item }
            | _ -> None)
          items
    | _ -> []
  in
  let tools =
    match Json.find "tools" result with
    | Some (Json.Array items) ->
        List.filter_map
          (fun item ->
            match string_field "name" item with
            | Some name ->
                Some
                  {
                    name;
                    description =
                      Option.value (string_field "description" item) ~default:"";
                    input =
                      (match Json.find "input" item with
                       | Some Json.Null -> None
                       | other -> other);
                    async_ =
                      (match Json.find "async" item with
                       | Some (Json.Bool value) -> Some value
                       | _ -> None);
                    native =
                      (match Json.find "native" item with
                       | Some (Json.Object _ as value) -> Some value
                       | _ -> None);
                    freeform =
                      Option.bind (Json.find "freeform" item)
                        Ai_freeform.format_of_json;
                  }
            | None -> None)
          items
    | _ -> []
  in
  let rpcs =
    match Json.find "rpcs" result with
    | Some (Json.Array items) ->
        List.filter_map (function Json.String id -> Some id | _ -> None) items
    | _ -> []
  in
  let commands =
    match Json.find "commands" result with
    | Some (Json.Array items) ->
        List.filter_map
          (fun item ->
            match string_field "name" item with
            | Some name ->
                Some { name; description = string_field "description" item }
            | None -> None)
          items
    | _ -> []
  in
  let transforms =
    match Json.find "transforms" result with
    | Some value -> value
    | None -> Json.Object []
  in
  {
    id;
    hooks;
    tools;
    rpcs;
    commands;
    transforms;
    artifact_providers = artifact_providers_of_json result;
    artifact_default = string_field "artifactDefault" result;
    vcs_providers = callback_providers_of_json "vcs" result;
    vcs_default = string_field "vcsDefault" result;
    worktree_providers = callback_providers_of_json "worktree" result;
    worktree_default = string_field "worktreeDefault" result;
  }

let load ?timeout_ms ?(options = Json.Object []) ?(location = Json.Object [])
    ?(state = Json.Object []) host ~path =
  let params =
    Json.Object
      [
        ("path", Json.String path);
        ("options", options);
        ("location", location);
        ("state", state);
      ]
  in
  Pwlog.add
    (Printf.sprintf "load-req program=%s timeout=%s params=%s" host.program
       (timeout_str timeout_ms) (Json.to_string params));
  if not (Sys.file_exists path) then begin
    let err = Plugin.entrypoint_not_found path in
    Pwlog.add ("load-res -> err " ^ err);
    Error err
  end
  else
    let step =
      List.find_opt
        (fun s -> s.ld_program = host.program && not s.ld_used)
        !load_steps
    in
    match step with
    | None ->
        let err = "unscripted load: " ^ host.program in
        Pwlog.add ("load-res -> err " ^ err);
        Error err
    | Some step -> (
        step.ld_used <- true;
        List.iter
          (fun (method_name, params) ->
            ignore (fire_reverse host method_name params))
          step.ld_reverses;
        match step.ld_result with
        | Error err ->
            Pwlog.add ("load-res -> err " ^ err);
            Error err
        | Ok result -> (
            match string_field "id" result with
            | None ->
                Pwlog.add ("load-res -> err " ^ Plugin.invalid_definition);
                Error Plugin.invalid_definition
            | Some id ->
                Pwlog.add ("load-res -> ok id=" ^ id);
                Ok (loaded_of_result result id)))

let set_field json key value =
  match json with
  | Json.Object fields ->
      let done_ = ref false in
      let fields =
        List.map
          (fun (k, v) ->
            if (not !done_) && k = key then begin
              done_ := true;
              (key, value)
            end
            else (k, v))
          fields
      in
      Json.Object (if !done_ then fields else fields @ [ (key, value) ])
  | other -> other

let trigger_hook ?timeout_ms ?provider_id host ~plugin_id ~domain ~name event =
  ignore host;
  let step =
    List.find_opt
      (fun s ->
        s.hk_plugin = plugin_id && s.hk_domain = domain && s.hk_name = name
        && not s.hk_used)
      !hook_steps
  in
  let result =
    match step with
    | None ->
        Error
          (Printf.sprintf "unscripted hook: %s/%s/%s" plugin_id domain name)
    | Some step -> (
        step.hk_used <- true;
        match step.hk_result with
        | Error _ as error -> error
        | Ok scripted ->
            if step.hk_mode = 0 then Ok scripted
            else if step.hk_mode = 2 then
              Ok (set_field event step.hk_set_key step.hk_set_value)
            else Ok event)
  in
  Pwlog.add
    (Printf.sprintf
       "hook plugin=%s domain=%s name=%s provider=%s timeout=%s event=%s -> %s"
       plugin_id domain name
       (Option.value provider_id ~default:"-")
       (timeout_str timeout_ms) (Json.to_string event)
       (match result with
        | Ok value -> "ok " ^ Json.to_string value
        | Error err -> "err " ^ err));
  result

let call_tool ?timeout_ms ?(context = Json.Object []) host ~plugin_id ~name
    ~input =
  ignore host;
  let step =
    List.find_opt
      (fun s -> s.tl_plugin = plugin_id && s.tl_name = name && not s.tl_used)
      !tool_steps
  in
  let result =
    match step with
    | None -> Error ("unscripted tool: " ^ plugin_id ^ "/" ^ name)
    | Some step ->
        step.tl_used <- true;
        step.tl_result
  in
  Pwlog.add
    (Printf.sprintf
       "tool plugin=%s name=%s timeout=%s input=%s context=%s -> %s" plugin_id
       name (timeout_str timeout_ms) (Json.to_string input)
       (Json.to_string context)
       (match result with
        | Ok value -> "ok " ^ Json.to_string value
        | Error err -> "err " ^ err));
  result

let artifact_call ?timeout_ms host ~plugin_id ~provider_id ~op ~input =
  ignore host;
  ignore timeout_ms;
  let step =
    List.find_opt
      (fun s ->
        s.ar_plugin = plugin_id && s.ar_provider = provider_id && s.ar_op = op
        && not s.ar_used)
      !artifact_steps
  in
  let result =
    match step with
    | None ->
        Error ("unscripted artifact: " ^ plugin_id ^ "/" ^ provider_id ^ "/" ^ op)
    | Some step ->
        step.ar_used <- true;
        step.ar_result
  in
  Pwlog.add
    (Printf.sprintf "artifact plugin=%s provider=%s op=%s input=%s -> %s"
       plugin_id provider_id op (Json.to_string input)
       (match result with
        | Ok value -> "ok " ^ Json.to_string value
        | Error err -> "err " ^ err));
  result

let dispose ?timeout_ms host ~plugin_id =
  ignore host;
  let step =
    List.find_opt
      (fun s -> s.dp_plugin = plugin_id && not s.dp_used)
      !dispose_steps
  in
  let result =
    match step with
    | None -> Error ("unscripted dispose: " ^ plugin_id)
    | Some step ->
        step.dp_used <- true;
        step.dp_result
  in
  Pwlog.add
    (Printf.sprintf "dispose plugin=%s timeout=%s -> %s" plugin_id
       (timeout_str timeout_ms)
       (match result with Ok () -> "ok" | Error err -> "err " ^ err));
  result

let shutdown host =
  if not host.closed then begin
    host.closed <- true;
    Pwlog.add (Printf.sprintf "shutdown pid=%d" host.pid)
  end
