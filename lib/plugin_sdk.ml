(* OCaml plugin SDK (0.1.13): write a plugin as a compiled
   OCaml executable speaking the NDJSON plugin protocol on
   stdin/stdout -- the same protocol the legacy JS host used,
   so hooks/tools/commands registration semantics are the
   original plugin API surface. See docs/PLUGIN-OCAML.md.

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

type server_plugin = {
  id : string;
  hooks : hook list;
  tools : tool list;
  commands : command list;
  rpcs : string list;
  transforms : Json.t;
  on_rpc : rpc_id:string -> method_name:string -> Json.t -> (Json.t, string) result;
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
    transforms = Json.Object [];
    on_rpc = (fun ~rpc_id:_ ~method_name:_ _ -> Error "rpc method not found");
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
         ("reverseId", Json.Number (string_of_int id));
         ("method", Json.String method_name);
         ("params", params);
       ]);
  let rec await () =
    match input_line stdin with
    | exception End_of_file -> Error "host closed"
    | line -> (
        match Json.parse line with
        | Ok json
          when Json.find "reverseId" json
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

let load_result (plugin : server_plugin) =
  Json.Object
    [
      ("id", Json.String plugin.id);
      ("form", Json.String "promise");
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
      ("rpcs", Json.Array (List.map (fun id -> Json.String id) plugin.rpcs));
      ("transforms", plugin.transforms);
    ]

let serve_server (plugin : server_plugin) =
  let handle json =
    let id =
      match Json.find "id" json with Some value -> value | None -> Json.Null
    in
    let params =
      match Json.find "params" json with
      | Some value -> value
      | None -> Json.Object []
    in
    match string_field "method" json with
    | Some "load" -> reply id (load_result plugin)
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
            let input =
              match Json.find "input" params with
              | Some value -> value
              | None -> Json.Null
            in
            let context =
              match Json.find "context" params with
              | Some value -> value
              | None -> Json.Object []
            in
            match tool.run ~input ~context with
            | Ok result -> reply id result
            | Error message -> reply_error id message))
    | Some "command_execute" -> (
        let name = Option.value (string_field "name" params) ~default:"" in
        match
          List.find_opt (fun (c : command) -> c.name = name) plugin.commands
        with
        | None -> reply_error id ("Plugin command not found: " ^ name)
        | Some command -> (
            let invocation =
              match Json.find "invocation" params with
              | Some value -> value
              | None -> Json.Object []
            in
            match command.run invocation with
            | Ok () -> reply id Json.Null
            | Error message -> reply_error id message))
    | Some "rpc_call" ->
        let rpc_id =
          Option.value (string_field "rpcID" params) ~default:""
        in
        let method_name =
          Option.value (string_field "method" params) ~default:""
        in
        let input =
          match Json.find "input" params with
          | Some value -> value
          | None -> Json.Null
        in
        (match plugin.on_rpc ~rpc_id ~method_name input with
         | Ok result ->
             reply id
               (Json.Object
                  [ ("ok", Json.Bool true); ("result", result) ])
         | Error message ->
             reply id
               (Json.Object
                  [
                    ("ok", Json.Bool false);
                    ( "failure",
                      Json.Object
                        [
                          ("type", Json.String "rpc.internal");
                          ("message", Json.String message);
                        ] );
                  ]))
    | Some "emit_event" ->
        (match Json.find "event" params with
         | Some event -> plugin.on_event event
         | None -> ());
        reply id Json.Null
    | Some "dispose" ->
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
        if Queue.is_empty stashed then ()
        else loop ()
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
