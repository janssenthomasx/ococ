(* AK2 oracle stub: scripted simulated provider. Registrations,
   generation, invoke completions and stream chunks come from
   Cliscript; exposed_tool_name is the real pure function. *)

let capabilities =
  [
    "simulation.handshake";
    "simulation.state";
    "tool.attach";
    "tool.update";
    "tool.finish";
    "tool.fail";
  ]

let openai_url = "https://api.openai.com/v1/chat/completions"

type event = Item of Json.t | Finish of string | Disconnected

type t = { mutable tool_counter : int }

let string_field obj name =
  match Json.find name obj with Some (Json.String value) -> Some value | _ -> None

let exposed_tool_name registration =
  match string_field registration "name" with
  | None -> ""
  | Some name -> (
      match Json.find "options" registration with
      | Some options -> (
          match string_field options "namespace" with
          | Some namespace ->
              String.map (fun c -> if c = '.' then '_' else c) namespace
              ^ "_" ^ name
          | None -> name)
      | None -> name)


let registrations_snapshot _t =
  (!Cliscript.sim_generation, !Cliscript.sim_registrations)

let registrations _t = !Cliscript.sim_registrations

let invoke_tool t ~name ~input ~session_id ~agent ~message_id ~call_id
    ~progress ?(generation = None) () =
  ignore (session_id, agent, message_id, call_id);
  (match generation with
   | Some expected when expected <> !Cliscript.sim_generation ->
       failwith ("Simulated tool registration is no longer active: " ^ name)
   | _ -> ());
  t.tool_counter <- t.tool_counter + 1;
  Cliscript.log
    (Printf.sprintf "sim-invoke %s %s" name
       (Cliscript.quote (Json.to_string input)));
  match Cliscript.sim_pop_invoke () with
  | None -> failwith "no scripted simulated invoke"
  | Some invoke ->
      List.iter progress invoke.Cliscript.updates;
      (match Json.find "type" invoke.Cliscript.completion with
       | Some (Json.String "success") -> (
           match Json.find "output" invoke.Cliscript.completion with
           | Some output ->
               let structured =
                 Option.value (Json.find "structured" output) ~default:Json.Null
               in
               let content =
                 match Json.find "content" output with
                 | Some (Json.Array parts) ->
                     List.map
                       (fun part ->
                         match string_field part "type" with
                         | Some "file" ->
                             let mime =
                               Option.value (string_field part "mime") ~default:""
                             in
                             let data =
                               Option.value (string_field part "data") ~default:""
                             in
                             Json.Object
                               ([
                                  ("type", Json.String "file");
                                  ( "uri",
                                    Json.String
                                      ("data:" ^ mime ^ ";base64," ^ data) );
                                  ("mime", Json.String mime);
                                ]
                               @
                               match string_field part "name" with
                               | Some name -> [ ("name", Json.String name) ]
                               | None -> [])
                         | _ -> part)
                       parts
                 | _ -> []
               in
               Ok (structured, content)
           | None -> Ok (Json.Null, []))
       | _ ->
           Error
             (Option.value
                (string_field invoke.Cliscript.completion "message")
                ~default:""))

let cancel_tool _t _id = ()

let stream_openai _t ~url ~body_text ~on_chunk =
  ignore (url, body_text);
  match !Cliscript.sim_stream_error with
  | Some message -> Error message
  | None ->
      List.iter on_chunk !Cliscript.sim_stream_chunks;
      Ok ()

let current : t option ref = ref None

let current_opt () =
  if !Cliscript.sim_started then
    match !current with
    | Some t -> Some t
    | None ->
        let t = { tool_counter = 0 } in
        current := Some t;
        Some t
  else None

let ensure_started ?(version = "2.5.1") () =
  ignore version;
  match !current with
  | Some t -> t
  | None -> (
      match !Cliscript.sim_ensure_error with
      | Some message -> failwith message
      | None ->
          let t = { tool_counter = 0 } in
          Printf.eprintf "opencode drive backend websocket: %s\n%!"
            !Cliscript.sim_url;
          current := Some t;
          Cliscript.sim_started := true;
          t)
