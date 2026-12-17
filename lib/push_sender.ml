(* push/sender.ts + push/watcher.ts: sealed notification delivery
   and the event watcher that decides what to notify.

   The sender is written over injected targets/kv/post so the
   server layer supplies devices, bells, settings, durable kv and
   the https POST; the watcher is a state machine over injected
   session lookup + send/clear. Message shaping (body cap, the
   2600-byte truncation ladder), level resolution, sent records,
   retry/remove-gone delivery and clear semantics follow the
   original exactly. *)

let max_message_bytes = 2600
let max_body_chars = 200
let attempts = 3
let viewed_after_ms = 5000

type notification = {
  id : string;
  type_ : string; (* turn | form | permission | plugin *)
  session_id : string;
  directory : string;
  time : int;
  title : string;
  body : string;
  data : Json.t;
  attention : bool;
}

(* JS [...text] code-point slices. *)
let codepoint_strings s = List.map snd (Tui_util.codepoints s)

let take_codepoints n s =
  let parts = codepoint_strings s in
  if List.length parts <= n then s
  else String.concat "" (List.filteri (fun i _ -> i < n) parts)

let last_codepoints n s =
  let parts = codepoint_strings s in
  let len = List.length parts in
  if len <= n then s
  else
    String.concat "" (List.filteri (fun i _ -> i >= len - n) parts)

let capped_body body =
  if List.length (codepoint_strings body) > max_body_chars then
    take_codepoints (max_body_chars - 1) body ^ "…"
  else body

let json_bytes value = String.length (Json.to_string value)

let fields_of = function Json.Object fields -> fields | _ -> []

let set_field fields name value =
  if List.mem_assoc name fields then
    List.map (fun (k, v) -> if k = name then (k, value) else (k, v)) fields
  else fields @ [ (name, value) ]

let drop_field fields name = List.remove_assoc name fields

(* sender.ts shorten: drop code points from the end until the JSON
   saving covers [needed] plus the ellipsis; undefined when nothing
   is left. *)
let shorten text needed =
  let parts = ref (codepoint_strings text) in
  let dropped = ref 0 in
  while !parts <> [] && !dropped < needed + 3 do
    match List.rev !parts with
    | last :: rest ->
        dropped :=
          !dropped + (json_bytes (Json.String last) - 2);
        parts := List.rev rest
    | [] -> ()
  done;
  if !parts = [] then None else Some (String.concat "" !parts ^ "…")

(* The truncation ladder over the data object; returns the message
   JSON text. Mirrors sender.ts message(). *)
let message_json ?(directory = true) notification =
  let data = ref (fields_of notification.data) in
  let build () =
    Json.Object
      ([
         ("v", Json.Number "1");
         ("type", Json.String notification.type_);
         ("id", Json.String notification.id);
         ("time", Json.Number (string_of_int notification.time));
         ("sessionID", Json.String notification.session_id);
       ]
      @ (if directory then [ ("directory", Json.String notification.directory) ]
         else [])
      @ (if notification.attention then [ ("attention", Json.Bool true) ]
         else [])
      @ [
          ("title", Json.String notification.title);
          ("body", Json.String (capped_body notification.body));
          ("data", Json.Object !data);
        ])
  in
  let fits () = json_bytes (build ()) <= max_message_bytes in
  let over () = json_bytes (build ()) - max_message_bytes in
  let cut () = data := set_field !data "truncated" (Json.Bool true) in
  if fits () then Json.to_string (build ())
  else begin
    (* 1. inlineReply, 2. text *)
    List.iter
      (fun name ->
        if not (fits ()) && List.mem_assoc name !data then begin
          data := drop_field !data name;
          cut ()
        end)
      [ "inlineReply"; "text" ];
    (* 3. error.message *)
    if not (fits ()) then begin
      match List.assoc_opt "error" !data with
      | Some (Json.Object error_fields) -> (
          match List.assoc_opt "message" error_fields with
          | Some (Json.String text) -> (
              match shorten text (over ()) with
              | Some short ->
                  data :=
                    set_field !data "error"
                      (Json.Object
                         (set_field error_fields "message" (Json.String short)));
                  cut ()
              | None -> ())
          | _ -> ())
      | _ -> ()
    end;
    (* 4. resources: keep in order while they fit; the first that
       does not is shortened if that fits, the rest dropped. *)
    if not (fits ()) then begin
      match List.assoc_opt "resources" !data with
      | Some (Json.Array resources) ->
          let total = List.length resources in
          let cut_to kept =
            let fields =
              set_field !data "resources" (Json.Array kept)
            in
            let fields =
              if List.length kept < total then
                set_field fields "resourceCount" (Json.Number (string_of_int total))
              else fields
            in
            set_field fields "truncated" (Json.Bool true)
          in
          let over_with kept =
            let saved = !data in
            data := cut_to kept;
            let value = over () in
            data := saved;
            value
          in
          let rec go kept = function
            | [] -> data := cut_to kept
            | Json.String item :: rest ->
                let bytes = over_with (kept @ [ Json.String item ]) in
                if bytes > 0 then
                  match shorten item bytes with
                  | Some short ->
                      data := cut_to (kept @ [ Json.String short ])
                  | None -> data := cut_to kept
                else go (kept @ [ Json.String item ]) rest
            | item :: rest -> go (kept @ [ item ]) rest
          in
          go [] resources
      | _ -> ()
    end;
    (* 5. option descriptions of the first field, 6. its description *)
    let first_field () =
      match List.assoc_opt "fields" !data with
      | Some (Json.Array (Json.Object field :: _)) -> Some field
      | _ -> None
    in
    let replace_first_field field =
      match List.assoc_opt "fields" !data with
      | Some (Json.Array (_ :: rest)) ->
          data :=
            set_field !data "fields" (Json.Array (Json.Object field :: rest))
      | _ -> ()
    in
    if not (fits ()) then begin
      match first_field () with
      | Some field -> (
          match List.assoc_opt "options" field with
          | Some (Json.Array options)
            when List.exists
                   (function
                     | Json.Object option ->
                         List.mem_assoc "description" option
                     | _ -> false)
                   options ->
              let stripped =
                List.map
                  (function
                    | Json.Object option ->
                        Json.Object
                          (List.filter
                             (fun (name, _) ->
                               name = "label" || name = "value")
                             option)
                    | other -> other)
                  options
              in
              replace_first_field
                (set_field field "options" (Json.Array stripped));
              cut ()
          | _ -> ())
      | None -> ()
    end;
    if not (fits ()) then begin
      match first_field () with
      | Some field -> (
          match List.assoc_opt "description" field with
          | Some (Json.String text) -> (
              match shorten text (over ()) with
              | Some short ->
                  replace_first_field
                    (set_field field "description" (Json.String short));
                  cut ()
              | None -> ())
          | _ -> ())
      | None -> ()
    end;
    if fits () then Json.to_string (build ())
    else begin
      (* Final fallback: keep only the identifying data, drop the
         directory. *)
      let keep =
        [
          "requestID"; "formID"; "replySessionID"; "kind"; "fieldCount";
          "decisions"; "outcome"; "messageID"; "idleMessageID"; "background";
        ]
      in
      data :=
        List.filter (fun (name, _) -> List.mem name keep) !data
        @ [ ("truncated", Json.Bool true) ];
      Json.to_string
        (Json.Object
           ([
              ("v", Json.Number "1");
              ("type", Json.String notification.type_);
              ("id", Json.String notification.id);
              ("time", Json.Number (string_of_int notification.time));
              ("sessionID", Json.String notification.session_id);
            ]
           @ (if notification.attention then [ ("attention", Json.Bool true) ]
              else [])
           @ [
               ("title", Json.String notification.title);
               ("body", Json.String (capped_body notification.body));
               ("data", Json.Object !data);
             ]))
    end
  end

type target = {
  device_id : string;
  callback_url : string;
  secret : string; (* base64 *)
  level : string; (* none | attention | all *)
  paused : bool;
}

type env = {
  paused : unit -> bool; (* global settings paused *)
  targets : session_id:string -> target list;
  device : string -> target option;
  kv_get : string -> Json.t option;
  kv_set : string -> Json.t -> unit;
  kv_remove : string -> unit;
  kv_scan : string -> (string * Json.t) list;
  (* POST the sealed box; Ok status, Error transport failure. *)
  post : url:string -> body:string -> (int, string) result;
  remove_gone : device_id:string -> callback_url:string -> unit;
  sleep_ms : int -> unit;
}

let sent_key id = "push:sent:" ^ id

(* deliver(): seal per device, POST {box} / {box,silent:true},
   404/410 removes the gone device, <300 ok, other <500 stops,
   5xx/transport retries up to [attempts] with 1s between. *)
let deliver env ~silent ~id ~message (target : target) =
  match Push_crypto.seal ~secret:target.secret ~id:target.device_id message with
  | None -> ()
  | Some box ->
      let body =
        Json.to_string
          (Json.Object
             ([ ("box", Json.String box) ]
             @ if silent then [ ("silent", Json.Bool true) ] else []))
      in
      ignore id;
      let rec attempt n =
        match env.post ~url:target.callback_url ~body with
        | Ok status when status = 404 || status = 410 ->
            env.remove_gone ~device_id:target.device_id
              ~callback_url:target.callback_url
        | Ok status when status < 300 -> ()
        | Ok status when status < 500 -> ()
        | _ ->
            if n < attempts then begin
              env.sleep_ms 1000;
              attempt (n + 1)
            end
      in
      attempt 1

let send env notification =
  if env.paused () then ()
  else
    let targets =
      env.targets ~session_id:notification.session_id
      |> List.filter (fun (target : target) -> not target.paused)
      |> List.filter (fun (target : target) ->
             match target.level with
             | "none" -> false
             | "attention" -> notification.attention
             | _ -> true)
    in
    if targets = [] then ()
    else begin
      (* Record before pushing so a clear during flight reaches
         these phones; union with any previous record. *)
      let previous =
        match env.kv_get (sent_key notification.id) with
        | Some (Json.Object fields) -> (
            match List.assoc_opt "devices" fields with
            | Some (Json.Array items) ->
                List.filter_map Json.as_string items
            | _ -> [])
        | _ -> []
      in
      let devices =
        previous
        @ List.filter_map
            (fun (target : target) ->
              if List.mem target.device_id previous then None
              else Some target.device_id)
            targets
      in
      env.kv_set (sent_key notification.id)
        (Json.Object
           [
             ("sessionID", Json.String notification.session_id);
             ( "devices",
               Json.Array (List.map (fun id -> Json.String id) devices) );
           ]);
      let message = message_json notification in
      List.iter
        (deliver env ~silent:false ~id:notification.id ~message)
        targets
    end

let clear env ~ids ~time =
  List.iter
    (fun id ->
      match env.kv_get (sent_key id) with
      | None -> ()
      | Some (Json.Object fields) ->
          env.kv_remove (sent_key id);
          let devices =
            match List.assoc_opt "devices" fields with
            | Some (Json.Array items) -> List.filter_map Json.as_string items
            | _ -> []
          in
          let message =
            Json.to_string
              (Json.Object
                 [
                   ("v", Json.Number "1");
                   ("type", Json.String "clear");
                   ("ids", Json.Array [ Json.String id ]);
                   ("time", Json.Number (string_of_int time));
                 ])
          in
          List.iter
            (fun device_id ->
              match env.device device_id with
              | Some target ->
                  deliver env ~silent:true ~id ~message target
              | None -> ())
            devices
      | Some _ -> env.kv_remove (sent_key id))
    ids

let clear_session env ~session_id ~time =
  let ids =
    env.kv_scan "push:sent:"
    |> List.filter_map (fun (key, value) ->
           match value with
           | Json.Object fields
             when List.assoc_opt "sessionID" fields
                  = Some (Json.String session_id) ->
               Some
                 (String.sub key 10 (String.length key - 10))
           | _ -> None)
  in
  clear env ~ids ~time

(* ---------- watcher.ts ---------- *)

type session_info = {
  id : string;
  parent_id : string option;
  title : string;
  directory : string;
  last_text : string option;
  last_message_id : string option;
  (* (kind, count) of running background jobs *)
  background : (string * int) list;
  subagent_running : bool;
}

type watcher_env = {
  has_devices : unit -> bool;
  lookup : string -> session_info option;
  send : notification -> unit;
  clear : ids:string list -> time:int -> unit;
  (* push/send plugin hook: may edit title/body/attention/data or
     skip. None = no hook registered (inline send). *)
  hook :
    (notification -> (notification option, string) result) option;
  now_ms : unit -> int;
}

type watcher = {
  env : watcher_env;
  stepped : (string, unit) Hashtbl.t;
  asking : (string, string list) Hashtbl.t;
  idle_at : (string, int) Hashtbl.t;
  cleared_during_hook : (string, unit) Hashtbl.t;
}

let make_watcher env =
  {
    env;
    stepped = Hashtbl.create 8;
    asking = Hashtbl.create 8;
    idle_at = Hashtbl.create 8;
    cleared_during_hook = Hashtbl.create 8;
  }

let top_level watcher session_id =
  let rec go id seen =
    if List.mem id seen then watcher.env.lookup id
    else
      match watcher.env.lookup id with
      | None -> None
      | Some info -> (
          match info.parent_id with
          | None -> Some info
          | Some parent -> go parent (id :: seen))
  in
  go session_id []

(* Hook path: a clear landing while the hook runs suppresses the
   send; hook failure is logged upstream and never fatal. *)
let notify watcher notification =
  match watcher.env.hook with
  | None -> watcher.env.send notification
  | Some hook -> (
      Hashtbl.remove watcher.cleared_during_hook notification.id;
      match hook notification with
      | Ok (Some edited) ->
          if Hashtbl.mem watcher.cleared_during_hook notification.id then
            Hashtbl.remove watcher.cleared_during_hook notification.id
          else watcher.env.send edited
      | Ok None -> ()
      | Error _ -> ())

let clear_ids watcher ~ids ~time =
  List.iter
    (fun id -> Hashtbl.replace watcher.cleared_during_hook id ())
    ids;
  watcher.env.clear ~ids ~time

let clear_asking watcher ~session_id ~time =
  match Hashtbl.find_opt watcher.asking session_id with
  | Some (_ :: _ as ids) ->
      Hashtbl.remove watcher.asking session_id;
      clear_ids watcher ~ids ~time
  | _ -> ()

type event =
  | Step_started of { session_id : string }
  | Execution_succeeded of { session_id : string; idle_message_id : string option }
  | Execution_failed of {
      session_id : string;
      idle_message_id : string option;
      error : Json.t option;
    }
  | Execution_interrupted of { session_id : string }
  | Form_created of {
      form_id : string;
      session_id : string;
      title : string;
      fields : Json.t list;
      metadata : Json.t option;
    }
  | Form_replied of { form_id : string }
  | Form_cancelled of { form_id : string }
  | Permission_asked of {
      request_id : string;
      session_id : string;
      action : string;
      resources : Json.t list;
      save : string list;
      message : string option;
      source : Json.t option;
    }
  | Permission_replied of { request_id : string; session_id : string }
  | Inbox_user_enqueued of { session_id : string }
  | Session_viewed of { session_id : string; created : int }
  | Session_deleted of { session_id : string }
  | Session_archived of { session_id : string }
  | Session_idle of { session_id : string; time : int }

let string_field fields name =
  match List.assoc_opt name fields with
  | Some (Json.String value) -> Some value
  | _ -> None

let finished_turn watcher ~session_id ~outcome ~idle_message_id ~error =
  if not (watcher.env.has_devices ()) then ()
  else
    match top_level watcher session_id with
    | None -> ()
    | Some top when top.id <> session_id -> ()
    | Some top ->
        if outcome = "succeeded" && top.subagent_running then ()
        else
          let time = watcher.env.now_ms () in
          Hashtbl.replace watcher.idle_at session_id time;
          let data =
            [ ("outcome", Json.String outcome) ]
            @ (match top.last_message_id with
               | Some id -> [ ("messageID", Json.String id) ]
               | None -> [])
            @ (match idle_message_id with
               | Some id -> [ ("idleMessageID", Json.String id) ]
               | None -> [])
            @ (match top.last_text with
               | Some text ->
                   let trimmed = String.trim text in
                   if trimmed = "" then []
                   else [ ("text", Json.String (last_codepoints 500 trimmed)) ]
               | None -> [])
            @ (match error with
               | Some error -> [ ("error", error) ]
               | None -> [])
            @
            if top.background = [] then []
            else
              [
                ( "background",
                  Json.Object
                    (List.map
                       (fun (kind, count) -> (kind, Json.Number (string_of_int count)))
                       top.background) );
              ]
          in
          notify watcher
            {
              id = session_id;
              type_ = "turn";
              session_id;
              directory = top.directory;
              time;
              title = (if top.title = "" then "OpenCode" else top.title);
              body = (if outcome = "succeeded" then "Finished" else "Failed");
              data = Json.Object data;
              attention = false;
            }

let watch watcher event =
  let time = watcher.env.now_ms () in
  match event with
  | Step_started { session_id } ->
      Hashtbl.replace watcher.stepped session_id ()
  | Session_idle { session_id; time = idle } ->
      Hashtbl.replace watcher.idle_at session_id idle
  | Execution_interrupted { session_id } ->
      Hashtbl.remove watcher.stepped session_id;
      clear_asking watcher ~session_id ~time
  | Execution_succeeded { session_id; idle_message_id } ->
      let stepped = Hashtbl.mem watcher.stepped session_id in
      Hashtbl.remove watcher.stepped session_id;
      clear_asking watcher ~session_id ~time;
      if stepped then
        finished_turn watcher ~session_id ~outcome:"succeeded"
          ~idle_message_id ~error:None
  | Execution_failed { session_id; idle_message_id; error } ->
      let stepped = Hashtbl.mem watcher.stepped session_id in
      Hashtbl.remove watcher.stepped session_id;
      clear_asking watcher ~session_id ~time;
      if stepped then
        finished_turn watcher ~session_id ~outcome:"failed"
          ~idle_message_id ~error
  | Form_created { form_id; session_id; title; fields; metadata } -> (
      let metadata_fields = Option.value (Option.map fields_of metadata) ~default:[] in
      if string_field metadata_fields "kind" <> Some "question" then ()
      else
        match top_level watcher session_id with
        | None -> ()
        | Some top ->
            let first =
              match fields with Json.Object field :: _ -> field | _ -> []
            in
            let body =
              match string_field first "description" with
              | Some text when text <> "" -> text
              | _ -> (
                  match string_field first "title" with
                  | Some text when text <> "" -> text
                  | _ -> title)
            in
            let first_json =
              let keep =
                [ "key"; "type"; "title"; "description"; "custom"; "options" ]
              in
              let field =
                List.filter (fun (name, _) -> List.mem name keep) first
              in
              let field =
                match List.assoc_opt "options" field with
                | Some (Json.Array options) ->
                    set_field field "options"
                      (Json.Array
                         (List.map
                            (function
                              | Json.Object option ->
                                  let label = string_field option "label" in
                                  let value = string_field option "value" in
                                  if label = value then
                                    Json.Object (drop_field option "value")
                                  else Json.Object option
                              | other -> other)
                            options))
                | _ -> field
              in
              Json.Object field
            in
            let inline_reply =
              List.length fields = 1
              && string_field first "type" = Some "choices"
            in
            let source =
              match List.assoc_opt "source" metadata_fields with
              | Some (Json.Object source)
                when string_field source "type" = Some "tool" ->
                  Some (Json.Object source)
              | _ -> None
            in
            notify watcher
              {
                id = form_id;
                type_ = "form";
                session_id = top.id;
                directory = top.directory;
                time;
                title = (if top.title = "" then "OpenCode" else top.title);
                body;
                data =
                  Json.Object
                    ([
                       ("formID", Json.String form_id);
                       ("replySessionID", Json.String session_id);
                       ("kind", Json.String "question");
                       ("fieldCount", Json.Number (string_of_int (List.length fields)));
                       ("fields", Json.Array [ first_json ]);
                     ]
                    @ (if inline_reply then [ ("inlineReply", Json.Bool true) ]
                       else [])
                    @ (match source with
                       | Some source -> [ ("source", source) ]
                       | None -> []));
                attention = true;
              })
  | Form_replied { form_id } | Form_cancelled { form_id } ->
      clear_ids watcher ~ids:[ form_id ] ~time
  | Permission_asked
      { request_id; session_id; action; resources; save; message; source } -> (
      let asking =
        Option.value (Hashtbl.find_opt watcher.asking session_id) ~default:[]
      in
      Hashtbl.replace watcher.asking session_id (asking @ [ request_id ]);
      match top_level watcher session_id with
      | None -> ()
      | Some top ->
          notify watcher
            {
              id = request_id;
              type_ = "permission";
              session_id = top.id;
              directory = top.directory;
              time;
              title = (if top.title = "" then "OpenCode" else top.title);
              body = "Needs permission: " ^ action;
              data =
                Json.Object
                  ([
                     ("requestID", Json.String request_id);
                     ("replySessionID", Json.String session_id);
                     ("action", Json.String action);
                     ("resources", Json.Array resources);
                   ]
                  @ (if save = [] then []
                     else
                       [
                         ( "save",
                           Json.Array
                             (List.map (fun s -> Json.String s) save) );
                       ])
                  @ [
                      ( "decisions",
                        Json.Array
                          (List.map
                             (fun s -> Json.String s)
                             (if save = [] then [ "once"; "reject" ]
                              else [ "once"; "always"; "reject" ])) );
                    ]
                  @ (match message with
                     | Some message -> [ ("message", Json.String message) ]
                     | None -> [])
                  @ (match source with
                     | Some source -> [ ("source", source) ]
                     | None -> []));
              attention = true;
            })
  | Permission_replied { request_id; session_id } ->
      (match Hashtbl.find_opt watcher.asking session_id with
       | Some ids ->
           Hashtbl.replace watcher.asking session_id
             (List.filter (fun id -> id <> request_id) ids)
       | None -> ());
      clear_ids watcher ~ids:[ request_id ] ~time
  | Inbox_user_enqueued { session_id } ->
      clear_ids watcher ~ids:[ session_id ] ~time
  | Session_viewed { session_id; created } -> (
      match Hashtbl.find_opt watcher.idle_at session_id with
      | Some idle when created - idle >= viewed_after_ms ->
          clear_ids watcher ~ids:[ session_id ] ~time:created
      | _ -> ())
  | Session_deleted { session_id } ->
      Hashtbl.remove watcher.stepped session_id;
      Hashtbl.remove watcher.asking session_id;
      Hashtbl.remove watcher.idle_at session_id;
      clear_ids watcher ~ids:[ session_id ] ~time
  | Session_archived { session_id } ->
      clear_ids watcher ~ids:[ session_id ] ~time
