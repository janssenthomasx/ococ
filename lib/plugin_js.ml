(* OCaml plugin process RPC client (module name kept from the
   JS-host era to avoid churn in callers; there is no JS host
   any more and Bun/Node are never spawned for plugins).

   A plugin is a compiled OCaml executable (Plugin_ocaml /
   Plugin_sdk, docs/PLUGIN-OCAML.md) speaking newline-delimited
   JSON on stdin/stdout: requests {id, method, params}, replies
   {id, result|error}. Methods: load, hook, tool,
   command_execute, artifact_call, vcs_call, worktree_call,
   rpc_call, emit_event, dispose, ping. The plugin may issue
   reverse requests {reverse_id, method, params} (storage,
   domain lists, reloads) and unsolicited rpc events. Only tool
   execute.before may fail (plugin/src/effect/tool.ts); every
   other hook failure is swallowed by the wiring so one plugin
   cannot break the others (core/test/plugin-failure.test.ts).
   The child's stderr is drained to a tail buffer for
   diagnostics and never mixed into the protocol stream. *)

type runtime = Ocaml

let runtime_name = function Ocaml -> "ocaml"

(* Reverse RPC: plugin code calling back into the host (storage,
   list domains, credential activation). The handler receives the
   method name ("storage.get", "agent.list", ...) and JSON params;
   an Error reply rejects the plugin-side promise/effect. *)
type reverse_handler = string -> Json.t -> (Json.t, string) result

type host = {
  runtime : runtime;
  on_reverse : reverse_handler option;
  mutable events : Json.t list;
  mutable stashed : (int * Json.t) list;
  pid : int;
  stdin : Unix.file_descr;
  stdout : Unix.file_descr;
  stderr : Unix.file_descr;
  mutable buffer : string;
  mutable stderr_tail : string;
  mutable next_id : int;
  mutable closed : bool;
}

let max_frame = 16 * 1024 * 1024
let stderr_tail_limit = 1000

(* Spawn one OCaml plugin process: [program] is the plugin
   executable itself, speaking the NDJSON RPC above. *)
let spawn_program ?on_reverse ~program ~args () =
  let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
  let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
  let stderr_read, stderr_write = Unix.pipe ~cloexec:true () in
  match Unix.fork () with
  | 0 ->
      (try
         Unix.dup2 stdin_read Unix.stdin;
         Unix.dup2 stdout_write Unix.stdout;
         Unix.dup2 stderr_write Unix.stderr;
         List.iter Unix.close
           [
             stdin_read;
             stdin_write;
             stdout_read;
             stdout_write;
             stderr_read;
             stderr_write;
           ];
         Unix.execv program (Array.of_list (program :: args))
       with _ -> ());
      Unix._exit 127
  | pid ->
      Unix.close stdin_read;
      Unix.close stdout_write;
      Unix.close stderr_write;
      Unix.set_nonblock stderr_read;
      Ok
        {
          runtime = Ocaml;
          on_reverse;
          events = [];
          stashed = [];
          pid;
          stdin = stdin_write;
          stdout = stdout_read;
          stderr = stderr_read;
          buffer = "";
          stderr_tail = "";
          next_id = 1;
          closed = false;
        }
  | exception Unix.Unix_error (error, _, _) ->
      List.iter
        (fun fd -> try Unix.close fd with _ -> ())
        [
          stdin_read;
          stdin_write;
          stdout_read;
          stdout_write;
          stderr_read;
          stderr_write;
        ];
      Error (Unix.error_message error)

(* One OCaml plugin = one process. *)
let spawn_ocaml ?on_reverse ~program () =
  spawn_program ?on_reverse ~program ~args:[] ()

let drain_stderr host =
  let chunk = Bytes.create 4096 in
  let rec loop () =
    match Unix.read host.stderr chunk 0 (Bytes.length chunk) with
    | 0 -> ()
    | n ->
        let text = host.stderr_tail ^ Bytes.sub_string chunk 0 n in
        let len = String.length text in
        host.stderr_tail <-
          (if len > stderr_tail_limit then
             String.sub text (len - stderr_tail_limit) stderr_tail_limit
           else text);
        loop ()
    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
    | exception Unix.Unix_error _ -> ()
  in
  loop ()

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec loop offset =
    if offset < Bytes.length bytes then
      let written = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      loop (offset + written)
  in
  loop 0

(* Read one NDJSON reply line, honouring the timeout; stderr is
   drained while waiting so a chatty plugin cannot deadlock. *)
let read_line host ~timeout_ms =
  let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.) in
  let chunk = Bytes.create 65536 in
  let rec loop () =
    match String.index_opt host.buffer '\n' with
    | Some index ->
        let line = String.sub host.buffer 0 index in
        host.buffer <-
          String.sub host.buffer (index + 1)
            (String.length host.buffer - index - 1);
        Ok line
    | None ->
        if String.length host.buffer > max_frame then
          Error "Plugin frame exceeds 16 MiB"
        else
          let remaining = deadline -. Unix.gettimeofday () in
          if remaining <= 0. then Error "Plugin request timed out"
          else
            match Unix.select [ host.stdout; host.stderr ] [] [] remaining with
            | [], _, _ -> Error "Plugin request timed out"
            | ready, _, _ ->
                if List.mem host.stderr ready then drain_stderr host;
                if List.mem host.stdout ready then (
                  match Unix.read host.stdout chunk 0 (Bytes.length chunk) with
                  | 0 ->
                      drain_stderr host;
                      Error
                        (Printf.sprintf
                           "Plugin process exited: %s"
                           (String.trim host.stderr_tail))
                  | n ->
                      host.buffer <-
                        host.buffer ^ Bytes.sub_string chunk 0 n;
                      loop ()
                  | exception Unix.Unix_error (error, _, _) ->
                      Error (Unix.error_message error))
                else loop ()
            | exception Unix.Unix_error (error, _, _) ->
                Error (Unix.error_message error)
  in
  loop ()

let request ?(timeout_ms = 30_000) host method_name params =
  if host.closed then Error "Plugin process is closed"
  else
    let id = host.next_id in
    host.next_id <- id + 1;
    let payload =
      Json.Object
        [
          ("id", Json.Number (string_of_int id));
          ("method", Json.String method_name);
          ("params", params);
        ]
    in
    (* Writer thread: a >4KiB payload written inline deadlocks
       when the host fills stdout (reverse RPC / events) before
       consuming stdin; reading replies concurrently drains it. *)
    let write_error = ref None in
    let _writer =
      Thread.create
        (fun () ->
          match write_all host.stdin (Json.to_string payload ^ "\n") with
          | () -> ()
          | exception Unix.Unix_error (error, _, _) ->
              write_error := Some (Unix.error_message error))
        ()
    in
    match !write_error with
    | Some message -> Error message
    | None -> (
        let reply_of message =
          match Json.find "error" message with
          | Some (Json.String text) -> Error text
          | _ ->
              Ok
                (match Json.find "result" message with
                 | Some result -> result
                 | None -> Json.Null)
        in
        (* While awaiting our reply, service reverse RPC calls from
           plugin code and queue unsolicited rpc events; replies to
           nested requests (a reverse handler calling back in) are
           stashed for their own await. *)
        let service_reverse message =
          (* Accept both reverse_id (current SDK) and reverseId
             (plugins compiled against the first SDK); reply with
             the same key the plugin used. *)
          let reverse_key, reverse_id =
            match Json.find "reverse_id" message with
            | Some _ as found -> ("reverse_id", found)
            | None -> ("reverseId", Json.find "reverseId" message)
          in
          match (reverse_id, Json.find "method" message) with
          | Some reverse_id, Some (Json.String method_name) ->
              let params =
                match Json.find "params" message with
                | Some params -> params
                | None -> Json.Object []
              in
              let outcome =
                match host.on_reverse with
                | Some handler -> (
                    match handler method_name params with
                    | Ok result ->
                        Json.Object
                          [ (reverse_key, reverse_id); ("result", result) ]
                    | Error text ->
                        Json.Object
                          [
                            (reverse_key, reverse_id);
                            ("error", Json.String text);
                          ])
                | None ->
                    Json.Object
                      [
                        ("reverse_id", reverse_id);
                        ( "error",
                          Json.String
                            ("Reverse RPC is not available: " ^ method_name)
                        );
                      ]
              in
              (try write_all host.stdin (Json.to_string outcome ^ "\n")
               with Unix.Unix_error _ -> ());
              true
          | _ -> false
        in
        let rec await_reply () =
          match List.assoc_opt id host.stashed with
          | Some message ->
              host.stashed <- List.remove_assoc id host.stashed;
              reply_of message
          | None -> (
              match read_line host ~timeout_ms with
              | Error _ as error -> error
              | Ok line -> (
                  match Json.parse line with
                  | Error _ -> await_reply ()
                  | Ok message ->
                      if service_reverse message then await_reply ()
                      else if Json.find "event" message <> None then begin
                        host.events <- host.events @ [ message ];
                        await_reply ()
                      end
                      else (
                        match Json.find "id" message with
                        | Some value when Json.as_int value = Some id ->
                            reply_of message
                        | Some value -> (
                            match Json.as_int value with
                            | Some other ->
                                host.stashed <-
                                  (other, message) :: host.stashed;
                                await_reply ()
                            | None -> await_reply ())
                        | None -> await_reply ())))
        in
        await_reply ())

type hook_registration = {
  domain : string;
  name : string;
  provider_id : string option;
}

type tool_info = {
  name : string;
  description : string;
  input : Json.t option;
  (* ToolDefinition.async / native declared by the plugin tool
     (ai schema/tools.ts); read through when present. *)
  async_ : bool option;
  native : Json.t option;
  freeform : Ai_freeform.format option;
}

type command_info = { name : string; description : string option }

(* experimental.artifact provider definition metadata; the
   callbacks stay in the plugin process (artifact_call). *)
type artifact_provider_info = {
  artifact_id : string;
  artifact_name : string;
  capabilities : string list;
  audiences : string list;
  default_audience : string;
  prompt : string;
  has_read : bool;
}

(* vcs/worktree provider metadata (plugin/{effect,promise}/
   {vcs,worktree}.ts): callbacks stay in the plugin process
   (vcs_call/worktree_call). *)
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
  (* Mutable: experimental.artifact reload pushes a fresh
     provider snapshot back (artifact.reload reverse RPC). *)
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

(* artifact.reload reverse RPC: replace a loaded plugin's provider
   snapshot with the plugin's fresh snapshot. *)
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

(* vcs.reload / worktree.reload reverse RPC: replace the loaded
   plugin's provider snapshot with the plugin's fresh snapshot. *)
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


let load ?timeout_ms ?(options = Json.Object []) ?(location = Json.Object [])
    ?(state = Json.Object []) host ~path =
  if not (Sys.file_exists path) then
    Error (Plugin.entrypoint_not_found path)
  else
    let params =
      Json.Object
        [
          ("path", Json.String path);
          ("options", options);
          ("location", location);
          ("state", state);
        ]
    in
    match request ?timeout_ms host "load" params with
    | Error _ as error -> error
    | Ok result -> (
        match string_field "id" result with
        | None -> Error Plugin.invalid_definition
        | Some id ->
            let hooks =
              match Json.find "hooks" result with
              | Some (Json.Array items) ->
                  List.filter_map
                    (fun item ->
                      match (string_field "domain" item, string_field "name" item)
                      with
                      | Some domain, Some name
                        when Plugin.is_hook_point domain name ->
                          Some
                            {
                              domain;
                              name;
                              provider_id = string_field "providerID" item;
                            }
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
                                Option.value
                                  (string_field "description" item)
                                  ~default:"";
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
                  List.filter_map
                    (function Json.String id -> Some id | _ -> None)
                    items
              | _ -> []
            in
            let commands =
              match Json.find "commands" result with
              | Some (Json.Array items) ->
                  List.filter_map
                    (fun item ->
                      match string_field "name" item with
                      | Some name ->
                          Some
                            {
                              name;
                              description = string_field "description" item;
                            }
                      | None -> None)
                    items
              | _ -> []
            in
            let transforms =
              match Json.find "transforms" result with
              | Some value -> value
              | None -> Json.Object []
            in
            let artifact_providers = artifact_providers_of_json result in
            let artifact_default = string_field "artifactDefault" result in
            let vcs_providers = callback_providers_of_json "vcs" result in
            let vcs_default = string_field "vcsDefault" result in
            let worktree_providers =
              callback_providers_of_json "worktree" result
            in
            let worktree_default = string_field "worktreeDefault" result in
            Ok
              {
                id;
                hooks;
                tools;
                rpcs;
                commands;
                transforms;
                artifact_providers;
                artifact_default;
                vcs_providers;
                vcs_default;
                worktree_providers;
                worktree_default;
              })

(* Trigger one plugin's callbacks for a hook point over the shared
   mutable event; the mutated event comes back. Only tool
   execute.before surfaces an error; the wiring swallows the rest. *)
let trigger_hook ?timeout_ms ?provider_id host ~plugin_id ~domain ~name event
    =
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("domain", Json.String domain);
        ("name", Json.String name);
        ( "providerID",
          match provider_id with
          | Some id -> Json.String id
          | None -> Json.Null );
        ("event", event);
      ]
  in
  request ?timeout_ms host "hook" params

let call_tool ?timeout_ms ?(context = Json.Object []) host ~plugin_id ~name
    ~input =
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("name", Json.String name);
        ("input", input);
        ("context", context);
      ]
  in
  request ?timeout_ms host "tool" params

(* Execute a command a plugin registered through command.transform;
   unknown names fail with the original NotFound wording. *)
let command_execute ?timeout_ms host ~plugin_id ~name ~invocation =
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("name", Json.String name);
        ("invocation", invocation);
      ]
  in
  match request ?timeout_ms host "command_execute" params with
  | Ok _ -> Ok ()
  | Error _ as error -> error

(* experimental.artifact provider callback in the plugin process:
   destination/create/update/read/delete over JSON (file bytes
   base64 on the wire). *)
let artifact_call ?timeout_ms host ~plugin_id ~provider_id ~op ~input =
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("providerID", Json.String provider_id);
        ("op", Json.String op);
        ("input", input);
      ]
  in
  request ?timeout_ms host "artifact_call" params

(* Invoke a vcs/worktree definition callback in the plugin
   process. The abort deadline (abortAfterMs) fires just before
   the request timeout so a hung callback can observe it. *)
let callback_call kind ?timeout_ms host ~plugin_id ~provider_id ~op ~input =
  let timeout_ms = Option.value timeout_ms ~default:30_000 in
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("providerID", Json.String provider_id);
        ("op", Json.String op);
        ("input", input);
        ( "abortAfterMs",
          Json.Number (string_of_int (max 1 (timeout_ms - 50))) );
      ]
  in
  request ~timeout_ms host (kind ^ "_call") params

let vcs_call = callback_call "vcs"
let worktree_call = callback_call "worktree"

let dispose ?timeout_ms host ~plugin_id =
  match
    request ?timeout_ms host "dispose"
      (Json.Object [ ("pluginID", Json.String plugin_id) ])
  with
  | Ok _ -> Ok ()
  | Error _ as error -> error

let ping ?timeout_ms host =
  match request ?timeout_ms host "ping" (Json.Object []) with
  | Ok _ -> Ok ()
  | Error _ as error -> error

(* RPC failure shape from core/src/rpc.ts: {type, message, data?}
   with rpc.unavailable / rpc.method_not_found / rpc.internal for
   system errors and the declared type for handler errors. *)
type rpc_failure = { type_ : string; message : string; data : Json.t option }

let rpc_call ?timeout_ms host ~rpc_id ~method_name ~input :
    (Json.t, rpc_failure) result =
  let params =
    Json.Object
      [
        ("rpcID", Json.String rpc_id);
        ("method", Json.String method_name);
        ("input", input);
      ]
  in
  match request ?timeout_ms host "rpc_call" params with
  | Error message ->
      Error { type_ = "rpc.internal"; message; data = None }
  | Ok result -> (
      match Json.find "ok" result with
      | Some (Json.Bool true) ->
          Ok
            (match Json.find "result" result with
             | Some value -> value
             | None -> Json.Null)
      | _ ->
          let failure =
            match Json.find "failure" result with
            | Some failure -> failure
            | None -> Json.Object []
          in
          Error
            {
              type_ =
                Option.value (string_field "type" failure)
                  ~default:"rpc.internal";
              message =
                Option.value (string_field "message" failure)
                  ~default:"RPC call failed";
              data = Json.find "data" failure;
            })

(* Unsolicited rpc events emitted by plugins, oldest first. *)
let drain_events host =
  let events = host.events in
  host.events <- [];
  events

let emit_event ?timeout_ms host event =
  match
    request ?timeout_ms host "emit_event"
      (Json.Object [ ("event", event) ])
  with
  | Ok _ -> Ok ()
  | Error _ as error -> error

let shutdown host =
  if not host.closed then begin
    host.closed <- true;
    (try Unix.close host.stdin with _ -> ());
    let deadline = Unix.gettimeofday () +. 3. in
    let rec wait () =
      match Unix.waitpid [ Unix.WNOHANG ] host.pid with
      | 0, _ ->
          if Unix.gettimeofday () < deadline then begin
            Unix.sleepf 0.05;
            wait ()
          end
          else begin
            (try Unix.kill host.pid Sys.sigkill with _ -> ());
            ignore (Unix.waitpid [] host.pid)
          end
      | _ -> ()
      | exception Unix.Unix_error _ -> ()
    in
    wait ();
    (try Unix.close host.stdout with _ -> ());
    (try Unix.close host.stderr with _ -> ())
  end
