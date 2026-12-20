type info = { id:string; title:string }
let info_s i = Twlog.esc i.id ^ ":" ^ Twlog.esc i.title
type create_options = { command:string option; args:string list;
  cwd:string option; title:string option; env:(string * string) list }
type registry = { directory:string; mutable infos:info list }
let make_registry ~directory () =
  Twlog.logf "pty.make_registry dir=%s" (Twlog.esc directory);
  { directory; infos=[] }
let shutdown registry =
  Twlog.logf "pty.shutdown dir=%s" (Twlog.esc registry.directory)
let get registry id =
  let result = List.find_opt (fun i -> i.id = id) registry.infos in
  Twlog.logf "pty.get id=%s -> %s" (Twlog.esc id)
    (match result with Some i -> info_s i | None -> "-");
  result
let create_result () : (info, string) result =
  match Twlog.pop "pty_create" with
  | Some script when String.length script > 6
                     && String.sub script 0 6 = "error:" ->
      Error (String.sub script 6 (String.length script - 6))
  | Some script ->
      (match String.split_on_char ':' script with
       | [_; id; title] -> Ok { id; title }
       | _ -> Ok { id="pty-1"; title="shell" })
  | None -> Ok { id="pty-1"; title="shell" }
let create registry options =
  Twlog.logf "pty.create command=%s args=[%s] cwd=%s title=%s env=[%s]"
    (Twlog.opt_s options.command) (Twlog.list_s options.args)
    (Twlog.opt_s options.cwd) (Twlog.opt_s options.title)
    (String.concat ";" (List.map (fun (k,v) -> Twlog.esc k^"="^Twlog.esc v) options.env));
  let result = create_result () in
  (match result with
   | Ok info ->
       if not (List.exists (fun i -> i.id = info.id) registry.infos)
       then registry.infos <- registry.infos @ [info]
   | Error _ -> ());
  result
type attachment = { replay:string; activate:(unit -> unit) }
let attach_result () : (string, string) result =
  match Twlog.pop "pty_attach" with
  | Some script when String.length script > 6
                     && String.sub script 0 6 = "error:" ->
      Error (String.sub script 6 (String.length script - 6))
  | Some script when String.length script > 3
                     && String.sub script 0 3 = "ok:" ->
      Ok (String.sub script 3 (String.length script - 3))
  | _ -> Ok "replay-data"
let attach registry id ~cursor ~on_data ~on_end =
  Twlog.logf "pty.attach id=%s cursor=%s" (Twlog.esc id)
    (Twlog.int_opt_s cursor);
  ignore registry;
  match attach_result () with
  | Ok replay ->
      (* scripted immediate data/end callbacks *)
      (match Twlog.pop "pty_attach_data" with
       | Some data -> on_data data | None -> ());
      (match Twlog.pop "pty_attach_end" with
       | Some _ -> on_end () | None -> ());
      Ok { replay; activate=(fun () ->
        Twlog.logf "pty.attachment.activate id=%s" (Twlog.esc id)) }
  | Error message -> Error message
let list registry =
  Twlog.logf "pty.list -> [%s]"
    (String.concat ";" (List.map info_s registry.infos));
  registry.infos
let poll registry =
  Twlog.logf "pty.poll dir=%s" (Twlog.esc registry.directory)
let write registry id bytes =
  ignore registry;
  let result = not (Twlog.get_flag "pty_write_fail") in
  Twlog.logf "pty.write id=%s bytes=%s -> %s" (Twlog.esc id)
    (Twlog.esc bytes) (Twlog.bool_s result);
  result
let update registry id ~title ~size =
  ignore registry;
  let result = not (Twlog.get_flag "pty_update_fail") in
  Twlog.logf "pty.update id=%s title=%s size=%s -> %s" (Twlog.esc id)
    (Twlog.opt_s title)
    (match size with Some (w,h) -> Printf.sprintf "%dx%d" w h | None -> "-")
    (Twlog.bool_s result);
  result
