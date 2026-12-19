(* OCaml plugin SDK: write a plugin as a compiled OCaml
   executable speaking the NDJSON plugin protocol on
   stdin/stdout -- the original plugin API surface (hooks,
   tools, commands, transforms, rpc, artifact/vcs/worktree
   providers). See docs/PLUGIN-OCAML.md.

   A plugin author compiles [json.ml] + this file + their main:
     ocamlopt -thread -o server unix.cmxa threads.cmxa json.ml plugin_sdk.ml main.ml
   and ships the executable as [server] (and/or [tui]) in the
   plugin directory. No Bun/Node, no JS. *)

type hook = {
  domain : string;
  name : string;
  provider_id : string option;
  (* Mutate/return the shared event; [Error] rejects only for
     tool execute.before, other hook failures are swallowed by
     the host wiring, matching the original. *)
  run : Json.t -> (Json.t, string) result;
}

type tool = {
  name : string;
  description : string;
  input : Json.t option;
  run : input:Json.t -> context:Json.t -> (Json.t, string) result;
}

type command = {
  name : string;
  description : string option;
  run : Json.t -> (unit, string) result;
}

(* Typed RPC failure (core/src/rpc.ts): declared error types
   carry [data]; system failures use the reserved rpc.* types
   (rpc.unavailable / rpc.method_not_found / rpc.invalid_input /
   rpc.invalid_output / rpc.internal). *)
type rpc_error = { type_ : string; message : string; data : Json.t option }

let rpc_error ?data type_ message = { type_; message; data }

type rpc = { id : string; methods : string list }

(* experimental.artifact provider: [run] receives the op
   (destination/create/update/read/delete) and its JSON input;
   file bytes travel base64 (assets.<path>.bytesBase64,
   serverFiles.<path>, read replies {files:{path:base64}}).
   Use [base64_encode]/[base64_decode] below. *)
type artifact_provider = {
  id : string;
  name : string;
  capabilities : string list;
  audiences : string list;
  default_audience : string;
  prompt : string;
  has_read : bool;
  run : op:string -> input:Json.t -> (Json.t, string) result;
}

(* vcs/worktree provider: [run] receives the op (init/info/
   branches/status/diff/base for vcs; create/remove/list for
   worktree), its JSON input, and the abort deadline in ms when
   the caller set a timeout (observe it like an AbortSignal:
   a callback still running past it should fail). *)
type callback_provider = {
  id : string;
  name : string option;
  has_init : bool;
  has_base : bool;
  run :
    op:string ->
    input:Json.t ->
    abort_after_ms:int option ->
    (Json.t, string) result;
}

type server_plugin = {
  id : string;
  hooks : hook list;
  tools : tool list;
  commands : command list;
  rpcs : rpc list;
  (* Transform snapshot (agent/command/skill/provider/model domains,
     shape as in Plugin_transform.apply_snapshot). A thunk,
     evaluated after [on_load], so it can depend on the seeded
     registry state [on_load] received. *)
  transforms : unit -> Json.t;
  artifact_providers : artifact_provider list;
  artifact_default : string option;
  vcs_providers : callback_provider list;
  vcs_default : string option;
  worktree_providers : callback_provider list;
  worktree_default : string option;
  (* Setup, run when the host sends [load] with params
     {path, options, location, state}; may issue reverse
     requests ([call_host]) and emit rpc events. [Error]
     fails the load with that message. *)
  on_load : Json.t -> (unit, string) result;
  on_rpc :
    rpc_id:string ->
    method_name:string ->
    Json.t ->
    (Json.t, rpc_error) result;
  on_event : Json.t -> unit;
  on_dispose : unit -> unit;
}

let default_server ~id =
  {
    id;
    hooks = [];
    tools = [];
    commands = [];
    rpcs = [];
    transforms = (fun () -> Json.Object []);
    artifact_providers = [];
    artifact_default = None;
    vcs_providers = [];
    vcs_default = None;
    worktree_providers = [];
    worktree_default = None;
    on_load = (fun _ -> Ok ());
    on_rpc =
      (fun ~rpc_id:_ ~method_name:_ _ ->
        Error (rpc_error "rpc.internal" "RPC call failed"));
    on_event = (fun _ -> ());
    on_dispose = (fun () -> ());
  }

let string_field name json =
  match Json.find name json with Some (Json.String s) -> Some s | _ -> None

let emit json =
  output_string stdout (Json.to_string json ^ "\n");
  flush stdout

let reply id result =
  emit (Json.Object [ ("id", id); ("result", result) ])

let reply_error id message =
  emit (Json.Object [ ("id", id); ("error", Json.String message) ])

(* Unsolicited rpc event for subscribers (core/src/rpc.ts). *)
let emit_rpc_event ~rpc_id ~name data =
  emit
    (Json.Object
       [
         ("event", Json.String "rpc.event");
         ("rpcID", Json.String rpc_id);
         ("name", Json.String name);
         ("type", Json.String ("rpc." ^ rpc_id ^ "." ^ name));
         ("data", data);
       ])

(* ---- base64 (artifact file bytes on the wire) ---- *)

let base64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode text =
  let buffer = Buffer.create ((String.length text + 2) / 3 * 4) in
  let rec go index =
    if index < String.length text then begin
      let byte offset =
        if index + offset < String.length text then
          Char.code text.[index + offset]
        else 0
      in
      let triple = (byte 0 lsl 16) lor (byte 1 lsl 8) lor byte 2 in
      let remaining = String.length text - index in
      Buffer.add_char buffer base64_alphabet.[triple lsr 18 land 63];
      Buffer.add_char buffer base64_alphabet.[triple lsr 12 land 63];
      Buffer.add_char buffer
        (if remaining > 1 then base64_alphabet.[triple lsr 6 land 63]
         else '=');
      Buffer.add_char buffer
        (if remaining > 2 then base64_alphabet.[triple land 63] else '=');
      go (index + 3)
    end
  in
  go 0;
  Buffer.contents buffer

let base64_decode text =
  let value char =
    match String.index_opt base64_alphabet char with
    | Some index -> index
    | None -> 0
  in
  let buffer = Buffer.create (String.length text / 4 * 3) in
  let rec go index =
    if index + 3 < String.length text then begin
      let triple =
        (value text.[index] lsl 18)
        lor (value text.[index + 1] lsl 12)
        lor (value text.[index + 2] lsl 6)
        lor value text.[index + 3]
      in
      Buffer.add_char buffer (Char.chr (triple lsr 16 land 255));
      if text.[index + 2] <> '=' then
        Buffer.add_char buffer (Char.chr (triple lsr 8 land 255));
      if text.[index + 3] <> '=' then
        Buffer.add_char buffer (Char.chr (triple land 255));
      go (index + 4)
    end
  in
  go 0;
  Buffer.contents buffer

(* Reverse RPC into the host (storage.*, *.list, reloads...).
   Requests arriving while awaiting the reply are stashed and
   served after the current request completes. *)
let stashed : Json.t Queue.t = Queue.create ()
let next_reverse_id = ref 1

let call_host method_name params =
  let id = !next_reverse_id in
  incr next_reverse_id;
  emit
    (Json.Object
       [
         ("reverse_id", Json.Number (string_of_int id));
         ("method", Json.String method_name);
         ("params", params);
       ]);
  let rec await () =
    match input_line stdin with
    | exception End_of_file -> Error "host closed"
    | line -> (
        match Json.parse line with
        | Ok json
          when Json.find "reverse_id" json
               = Some (Json.Number (string_of_int id)) -> (
            match Json.find "error" json with
            | Some (Json.String message) -> Error message
            | _ ->
                Ok
                  (match Json.find "result" json with
                   | Some value -> value
                   | None -> Json.Null))
        | Ok json ->
            Queue.push json stashed;
            await ()
        | Error _ -> await ())
  in
  await ()

(* Canonical transform snapshot for a seeded registry state
   (the [state] load param): agent {agents:[...], default},
   command [{name, description}], provider [{provider,
   models:[...], sourceConnection}], model {models:{providerID:
   [...]}, defaultModel}. The snapshot is the full seeded state
   with the plugin's edits applied, not a delta: start from
   [snapshot_of_seed state] in [on_load], edit it, and return it
   from [transforms]. *)
let snapshot_of_seed state =
  let values = function
    | Json.Object fields -> List.map snd fields
    | Json.Array items -> items
    | _ -> []
  in
  let field name json =
    match Json.find name json with Some value -> value | None -> Json.Object []
  in
  let agent = field "agent" state in
  let model = field "model" state in
  Json.Object
    [
      ( "agent",
        Json.Object
          (("agents", Json.Array (values (field "agents" agent)))
          ::
          (match Json.find "default" agent with
           | Some default -> [ ("default", default) ]
           | None -> [])) );
      ( "command",
        Json.Array
          (List.map
             (fun command ->
               Json.Object
                 (("name", field "name" command)
                 ::
                 (match Json.find "description" command with
                  | Some description -> [ ("description", description) ]
                  | None -> [])))
             (values (field "command" state))) );
      ( "provider",
        Json.Array
          (List.map
             (fun record ->
               Json.Object
                 ([
                    ("provider", field "provider" record);
                    ("models", Json.Array (values (field "models" record)));
                  ]
                 @
                 match Json.find "sourceConnection" record with
                 | Some connection -> [ ("sourceConnection", connection) ]
                 | None -> []))
             (values (field "provider" state))) );
      ( "model",
        Json.Object
          (("models",
            Json.Object
              (match field "models" model with
               | Json.Object fields ->
                   List.map
                     (fun (provider_id, models) ->
                       (provider_id, Json.Array (values models)))
                     fields
               | _ -> []))
          ::
          (match Json.find "defaultModel" model with
           | Some default -> [ ("defaultModel", default) ]
           | None -> [])) );
    ]

let strings_json values =
  Json.Array (List.map (fun value -> Json.String value) values)

let load_result (plugin : server_plugin) =
  let callback_providers providers =
    Json.Array
      (List.map
         (fun (provider : callback_provider) ->
           Json.Object
             ([
                ("id", Json.String provider.id);
                ("hasInit", Json.Bool provider.has_init);
                ("hasBase", Json.Bool provider.has_base);
              ]
             @
             match provider.name with
             | Some name -> [ ("name", Json.String name) ]
             | None -> []))
         providers)
  in
  let default_field name = function
    | Some value -> [ (name, Json.String value) ]
    | None -> []
  in
  Json.Object
    ([
       ("id", Json.String plugin.id);
       ( "hooks",
         Json.Array
           (List.map
              (fun (hook : hook) ->
                Json.Object
                  ([
                     ("domain", Json.String hook.domain);
                     ("name", Json.String hook.name);
                   ]
                  @
                  match hook.provider_id with
                  | Some provider_id ->
                      [ ("providerID", Json.String provider_id) ]
                  | None -> []))
              plugin.hooks) );
       ( "tools",
         Json.Array
           (List.map
              (fun (tool : tool) ->
                Json.Object
                  ([
                     ("name", Json.String tool.name);
                     ("description", Json.String tool.description);
                   ]
                  @
                  match tool.input with
                  | Some input -> [ ("input", input) ]
                  | None -> []))
              plugin.tools) );
       ( "commands",
         Json.Array
           (List.map
              (fun (command : command) ->
                Json.Object
                  (("name", Json.String command.name)
                  ::
                  (match command.description with
                   | Some description ->
                       [ ("description", Json.String description) ]
                   | None -> [])))
              plugin.commands) );
       ( "rpcs",
         Json.Array
           (List.map (fun (rpc : rpc) -> Json.String rpc.id) plugin.rpcs) );
       ("transforms", plugin.transforms ());
       ( "artifactProviders",
         Json.Array
           (List.map
              (fun (provider : artifact_provider) ->
                Json.Object
                  [
                    ("id", Json.String provider.id);
                    ("name", Json.String provider.name);
                    ("capabilities", strings_json provider.capabilities);
                    ("audiences", strings_json provider.audiences);
                    ( "defaultAudience",
                      Json.String provider.default_audience );
                    ("prompt", Json.String provider.prompt);
                    ("hasRead", Json.Bool provider.has_read);
                  ])
              plugin.artifact_providers) );
       ("vcsProviders", callback_providers plugin.vcs_providers);
       ( "worktreeProviders",
         callback_providers plugin.worktree_providers );
     ]
    @ default_field "artifactDefault" plugin.artifact_default
    @ default_field "vcsDefault" plugin.vcs_default
    @ default_field "worktreeDefault" plugin.worktree_default)

let serve_server (plugin : server_plugin) =
  let disposed = ref false in
  let handle json =
    let id =
      match Json.find "id" json with Some value -> value | None -> Json.Null
    in
    let params =
      match Json.find "params" json with
      | Some value -> value
      | None -> Json.Object []
    in
    let input_field =
      match Json.find "input" params with
      | Some value -> value
      | None -> Json.Null
    in
    match string_field "method" json with
    | Some "load" -> (
        match plugin.on_load params with
        | Ok () -> reply id (load_result plugin)
        | Error message -> reply_error id message)
    | Some "ping" -> reply id Json.Null
    | Some "hook" -> (
        let domain = Option.value (string_field "domain" params) ~default:"" in
        let name = Option.value (string_field "name" params) ~default:"" in
        let provider_id = string_field "providerID" params in
        let event =
          match Json.find "event" params with
          | Some value -> value
          | None -> Json.Object []
        in
        let rec go event = function
          | [] -> Ok event
          | (hook : hook) :: rest ->
              if
                hook.domain = domain && hook.name = name
                && (hook.provider_id = None || hook.provider_id = provider_id)
              then
                match hook.run event with
                | Ok mutated -> go mutated rest
                | Error _ as error -> error
              else go event rest
        in
        match go event plugin.hooks with
        | Ok mutated -> reply id mutated
        | Error message -> reply_error id message)
    | Some "tool" -> (
        let name = Option.value (string_field "name" params) ~default:"" in
        match List.find_opt (fun (tool : tool) -> tool.name = name) plugin.tools with
        | None -> reply_error id ("Plugin tool not found: " ^ name)
        | Some tool -> (
            let context =
              match Json.find "context" params with
              | Some value -> value
              | None -> Json.Object []
            in
            match tool.run ~input:input_field ~context with
            | Ok result -> reply id result
            | Error message -> reply_error id message))
    | Some "command_execute" -> (
        let name = Option.value (string_field "name" params) ~default:"" in
        match
          List.find_opt (fun (c : command) -> c.name = name) plugin.commands
        with
        | None -> reply_error id ("Command not found: " ^ name)
        | Some command -> (
            let invocation =
              match Json.find "invocation" params with
              | Some value -> value
              | None -> Json.Object []
            in
            match command.run invocation with
            | Ok () -> reply id Json.Null
            | Error message -> reply_error id message))
    | Some "artifact_call" -> (
        let provider_id =
          Option.value (string_field "providerID" params) ~default:""
        in
        let op = Option.value (string_field "op" params) ~default:"" in
        match
          List.find_opt
            (fun (provider : artifact_provider) -> provider.id = provider_id)
            plugin.artifact_providers
        with
        | None ->
            reply_error id ("Artifact provider not found: " ^ provider_id)
        | Some provider -> (
            match provider.run ~op ~input:input_field with
            | Ok result -> reply id result
            | Error message -> reply_error id message))
    | Some ("vcs_call" | "worktree_call" as method_name) -> (
        let provider_id =
          Option.value (string_field "providerID" params) ~default:""
        in
        let op = Option.value (string_field "op" params) ~default:"" in
        let abort_after_ms =
          match Json.find "abortAfterMs" params with
          | Some (Json.Number text) -> int_of_string_opt text
          | _ -> None
        in
        let providers =
          if method_name = "vcs_call" then plugin.vcs_providers
          else plugin.worktree_providers
        in
        match
          List.find_opt
            (fun (provider : callback_provider) -> provider.id = provider_id)
            providers
        with
        | None -> reply_error id ("Provider not found: " ^ provider_id)
        | Some provider -> (
            match provider.run ~op ~input:input_field ~abort_after_ms with
            | Ok result -> reply id result
            | Error message -> reply_error id message))
    | Some "rpc_call" ->
        let rpc_id =
          Option.value (string_field "rpcID" params) ~default:""
        in
        let method_name =
          Option.value (string_field "method" params) ~default:""
        in
        let failure error =
          reply id
            (Json.Object
               [
                 ("ok", Json.Bool false);
                 ( "failure",
                   Json.Object
                     ([
                        ("type", Json.String error.type_);
                        ("message", Json.String error.message);
                      ]
                     @
                     match error.data with
                     | Some data -> [ ("data", data) ]
                     | None -> []) );
               ])
        in
        (match
           List.find_opt (fun (rpc : rpc) -> rpc.id = rpc_id) plugin.rpcs
         with
         | _ when !disposed ->
             failure
               (rpc_error "rpc.unavailable" ("RPC is unavailable: " ^ rpc_id))
         | None ->
             failure
               (rpc_error "rpc.unavailable" ("RPC is unavailable: " ^ rpc_id))
         | Some rpc when not (List.mem method_name rpc.methods) ->
             failure
               (rpc_error "rpc.method_not_found"
                  ("Unknown RPC method: " ^ rpc_id ^ "." ^ method_name))
         | Some _ -> (
             (* Handler defects recover through rpc.internal,
                as in the original rpc dispatch. *)
             match
               try plugin.on_rpc ~rpc_id ~method_name input_field
               with _ -> Error (rpc_error "rpc.internal" "RPC call failed")
             with
             | Ok result ->
                 reply id
                   (Json.Object
                      [ ("ok", Json.Bool true); ("result", result) ])
             | Error error -> failure error))
    | Some "emit_event" ->
        (match Json.find "event" params with
         | Some event -> plugin.on_event event
         | None -> ());
        reply id Json.Null
    | Some "dispose" ->
        disposed := true;
        plugin.on_dispose ();
        reply id Json.Null
    | Some other -> reply_error id ("Unknown plugin method: " ^ other)
    | None -> ()
  in
  let rec loop () =
    let next =
      if not (Queue.is_empty stashed) then Some (Queue.pop stashed)
      else
        match input_line stdin with
        | exception End_of_file -> None
        | line -> (
            match Json.parse line with Ok json -> Some json | Error _ -> None)
    in
    match next with
    | None ->
        if Queue.is_empty stashed then () else loop ()
    | Some json ->
        (try handle json
         with exn ->
           let id =
             match Json.find "id" json with
             | Some value -> value
             | None -> Json.Null
           in
           reply_error id (Printexc.to_string exn));
        loop ()
  in
  loop ()

(* ---------- TUI plugin ---------- *)

type tui_command = {
  key : string;
  id : string option;
  title : string option;
  description : string option;
  slash_name : string option;
  run : string option -> (string list, string) result;
  (* returns toast messages *)
}

type tui_plugin = {
  id : string;
  commands : tui_command list;
  toasts : string list;
  slots : string list;
  slot_texts : (string * string * string) list;
  on_cleanup : unit -> unit;
}

let serve_tui (plugin : tui_plugin) =
  emit
    (Json.Object
       [
         ("type", Json.String "ready");
         ("id", Json.String plugin.id);
         ( "commands",
           Json.Array
             (List.map
                (fun (command : tui_command) ->
                  Json.Object
                    ([
                       ("key", Json.String command.key);
                       ( "id",
                         match command.id with
                         | Some id -> Json.String id
                         | None -> Json.Null );
                       ( "title",
                         match command.title with
                         | Some title -> Json.String title
                         | None -> Json.Null );
                       ( "description",
                         match command.description with
                         | Some description -> Json.String description
                         | None -> Json.Null );
                     ]
                    @
                    match command.slash_name with
                    | Some slash -> [ ("slash", Json.String slash) ]
                    | None -> []))
                plugin.commands) );
         ("bindings", Json.Array []);
         ("modes", Json.Array []);
         ( "toasts",
           Json.Array
             (List.map
                (fun message ->
                  Json.Object [ ("message", Json.String message) ])
                plugin.toasts) );
         ("slots", Json.Array (List.map (fun s -> Json.String s) plugin.slots));
         ( "slotTexts",
           Json.Array
             (List.map
                (fun (placement, path, text) ->
                  Json.Object
                    [
                      ("placement", Json.String placement);
                      ("path", Json.String path);
                      ("text", Json.String text);
                    ])
                plugin.slot_texts) );
         ("pages", Json.Array []);
       ]);
  let slot_texts_json =
    Json.Array
      (List.map
         (fun (placement, path, text) ->
           Json.Object
             [
               ("placement", Json.String placement);
               ("path", Json.String path);
               ("text", Json.String text);
             ])
         plugin.slot_texts)
  in
  let rec loop () =
    match input_line stdin with
    | exception End_of_file -> ()
    | line -> (
        match Json.parse line with
        | Error _ -> loop ()
        | Ok json -> (
            match string_field "type" json with
            | Some "dispatch" ->
                let id =
                  Option.value (string_field "id" json) ~default:""
                in
                let input = string_field "input" json in
                let command =
                  List.find_opt
                    (fun (c : tui_command) ->
                      c.key = id || c.id = Some id || c.slash_name = Some id)
                    plugin.commands
                in
                (match command with
                 | None ->
                     emit
                       (Json.Object
                          [
                            ("type", Json.String "dispatch_result");
                            ( "error",
                              Json.String ("Unknown command: " ^ id) );
                            ("toasts", Json.Array []);
                            ("slotTexts", slot_texts_json);
                          ])
                 | Some command -> (
                     match command.run input with
                     | Ok toasts ->
                         emit
                           (Json.Object
                              [
                                ("type", Json.String "dispatch_result");
                                ( "toasts",
                                  Json.Array
                                    (List.map
                                       (fun message ->
                                         Json.Object
                                           [
                                             ( "message",
                                               Json.String message );
                                           ])
                                       toasts) );
                                ("slotTexts", slot_texts_json);
                              ])
                     | Error message ->
                         emit
                           (Json.Object
                              [
                                ("type", Json.String "dispatch_result");
                                ("error", Json.String message);
                                ("toasts", Json.Array []);
                                ("slotTexts", slot_texts_json);
                              ])));
                loop ()
            | Some "slot_render" ->
                emit
                  (Json.Object
                     [
                       ("type", Json.String "slot_render_result");
                       ("slotTexts", slot_texts_json);
                     ]);
                loop ()
            | Some "cleanup" ->
                plugin.on_cleanup ();
                emit
                  (Json.Object
                     [ ("type", Json.String "cleanup_result") ])
            | _ -> loop ()))
  in
  loop ()
