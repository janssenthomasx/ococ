(* Face: Push_sender scripted watcher/sender. *)
type notification = { id : string; type_ : string; session_id : string; directory : string; time : int; title : string; body : string; data : Json.t; attention : bool }
type target = { device_id : string; callback_url : string; secret : string; level : string; paused : bool }
type env = { paused : unit -> bool; targets : session_id:string -> target list; device : string -> target option; kv_get : string -> Json.t option; kv_set : string -> Json.t -> unit; kv_remove : string -> unit; kv_scan : string -> (string * Json.t) list; post : url:string -> body:string -> (int, string) result; remove_gone : device_id:string -> callback_url:string -> unit; sleep_ms : int -> unit }
type session_info = { id : string; parent_id : string option; title : string; directory : string; last_text : string option; last_message_id : string option; background : (string * int) list; subagent_running : bool }
type watcher_env = { has_devices : unit -> bool; lookup : string -> session_info option; send : notification -> unit; clear : ids:string list -> time:int -> unit; hook : (notification -> (notification option, string) result) option; now_ms : unit -> int }
type watcher = { env : watcher_env; stepped : (string, unit) Hashtbl.t; asking : (string, string list) Hashtbl.t; idle_at : (string, int) Hashtbl.t; cleared_during_hook : (string, unit) Hashtbl.t }
let make_watcher env = { env; stepped = Hashtbl.create 16; asking = Hashtbl.create 16; idle_at = Hashtbl.create 16; cleared_during_hook = Hashtbl.create 16 }
let sent_key id = "push:sent:" ^ id
let send env notification =
  if env.paused () then ()
  else
    List.iter (fun (t : target) ->
      if not t.paused && t.level <> "none" then
        match Push_crypto.seal ~secret:t.secret ~id:t.device_id (Json.to_string notification.data) with
        | None -> ()
        | Some box ->
            let body = Json.to_string (Json.Object [ ("box", Json.String box) ]) in
            (match env.post ~url:t.callback_url ~body with
             | Ok status when status = 404 || status = 410 -> env.remove_gone ~device_id:t.device_id ~callback_url:t.callback_url
             | Ok status when status < 300 -> env.kv_set (sent_key notification.id) (Json.Object [ ("id", Json.String notification.id); ("time", Json.Number (string_of_int notification.time)) ])
             | _ -> ())) (env.targets ~session_id:notification.session_id)
let clear env ~ids ~time =
  List.iter (fun id ->
    List.iter (fun (t : target) ->
      let body = Json.to_string (Json.Object [ ("box", Json.String ("clear:" ^ id ^ ":" ^ string_of_int time)); ("silent", Json.Bool true) ]) in
      ignore (env.post ~url:t.callback_url ~body)) (env.targets ~session_id:"");
    env.kv_remove (sent_key id)) ids
let clear_session env ~session_id ~time =
  ignore env; ignore session_id; ignore time; ()
let watch watcher event =
  ignore watcher; ignore event; ()
let has_devices env = env.targets ~session_id:"" <> []
let device_id (t : target) = t.device_id
let paused env = env.paused ()
