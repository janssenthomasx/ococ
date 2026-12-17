(* OCaml TUI plugins (packages/plugin/src/tui/{plugin,context}.ts,
   packages/tui/src/plugin/context.tsx semantics): an external TUI
   plugin is a compiled OCaml executable (the [tui] entry in the
   plugin directory; see docs/PLUGIN-OCAML.md) speaking NDJSON on
   stdin/stdout. It emits a ready line carrying its registrations
   (keymap layer commands palette/slash/bind, bindings, modes,
   toasts, slot claims with pre-rendered slot texts, router
   pages), then answers dispatch/slot_render/cleanup lines;
   toast/dialog/panel requests round-trip over the same pipe, so
   setup/run/cleanup side effects are real. There is no JS host:
   JS/TS TUI entries fail with an explicit migration error and
   Bun/Node is never spawned. (Module name kept from the legacy
   JS host this protocol replaced.) *)

type command = {
  key : string;
  id : string option;
  title : string option;
  description : string option;
  group : string option;
  slash_name : string option;
  slash_aliases : string list;
  slash_arguments : bool;
  bind : string option;
  bind_disabled : bool; (* bind: false *)
  palette : bool;
  suggested : bool;
  enabled : bool;
  (* keymap layer fields (KeymapLayer): mode defaults to base,
     global opts out, priority resolves conflicts, target limits
     to a focused renderable *)
  layer_mode : string;
  layer_priority : int;
  layer_enabled : bool;
  layer_target : string option;
  layer_target_active : bool;
}

(* KeymapLayer.bindings: configured bindings for these command
   IDs are active in the layer *)
type layer_binding = {
  binding_id : string;
  binding_mode : string;
  binding_priority : int;
  binding_enabled : bool;
  binding_target_active : bool;
}

type toast = { title : string option; message : string; variant : string option }

(* ui.dialog request from the plugin: confirm/prompt/select/alert
   block the plugin until the TUI answers (dialog_result). *)
type dialog_option = {
  option_title : string;
  option_description : string option;
  option_footer : string option;
  option_category : string option;
  option_disabled : bool;
}

type dialog_action = {
  action_bind : string option;
  action_title : string;
  action_side : string option;
  action_selection : string; (* "required" | "none" *)
}

type dialog_request = {
  kind : string;
  title : string;
  message : string option;
  description : string option;
  placeholder : string option;
  value : string option;
  confirm_label : string option;
  cancel_label : string option;
  options : dialog_option list;
  current_index : int option;
  actions : dialog_action list;
  size : string; (* dialog.set size, medium default *)
  centered : bool;
  (* DialogSelectOptions.search round-trip to the plugin; None
     keeps the built-in fuzzy filter *)
  mutable search_fn : (string -> int list option) option;
  (* DialogSelectAction onTrigger round-trip: action index,
     selected option index *)
  mutable action_fn : (int -> int option -> unit) option;
  (* ui.dialog.clear/set arriving while the dialog is open
     (dialog.tsx clear/setCentered/setSize are live): polled by
     the presenting loop; Clear resolves the dialog undefined *)
  mutable clear_poll :
    unit -> [ `None | `Clear | `Set of string * bool ];
}

(* panel-host.tsx Slot input + focus/close/toggleFullscreen
   callbacks surfacing as events for the wiring loop. *)
type slot_input = {
  session_id : string;
  name : string;
  width : int;
  presentation : string;
  focused : bool;
}

type panel_event = Panel_focus | Panel_close | Panel_toggle of string

let default_slot_input =
  {
    session_id = "";
    name = "";
    width = 80;
    presentation = "panel";
    focused = false;
  }

type loaded = {
  plugin_id : string;
  entry : string;
  mutable commands : command list;
  mutable bindings : layer_binding list;
  mutable modes : string list;
  (* ui.dialog requests raised during setup, answered by the
     TUI after startup instead of blocking activation *)
  mutable pending_dialogs : (int * dialog_request) list;
  mutable dialog_size : string;
  mutable dialog_centered : bool;
  mutable panel_state : (string * string) option; (* name, presentation *)
  mutable panel_events : panel_event list;
  toasts : toast list;
  slots : string list; (* "placement:path" claims *)
  mutable slot_texts : (string * string * string) list;
  pages : string list;
  oc : out_channel;
  ic : in_channel;
  inbuf : string ref;
  pending_lines : string list ref;
  pid : int;
  mutable alive : bool;
}


let string_field fields name =
  match List.assoc_opt name fields with
  | Some (Json.String value) -> Some value
  | _ -> None

let toasts_of_json = function
  | Json.Array items ->
      List.filter_map
        (function
          | Json.Object fields ->
              Option.map
                (fun message ->
                  {
                    title = string_field fields "title";
                    message;
                    variant = string_field fields "variant";
                  })
                (string_field fields "message")
          | _ -> None)
        items
  | _ -> []

let commands_of_json = function
  | Json.Array items ->
      List.filter_map
        (function
          | Json.Object fields ->
              Some
                {
                  key =
                    Option.value (string_field fields "key")
                      ~default:
                        (Option.value (string_field fields "id")
                           ~default:"");
                  id = string_field fields "id";
                  title = string_field fields "title";
                  description = string_field fields "description";
                  group = string_field fields "group";
                  slash_name = string_field fields "slash";
                  slash_aliases =
                    (match List.assoc_opt "aliases" fields with
                     | Some (Json.Array aliases) ->
                         List.filter_map
                           (function Json.String a -> Some a | _ -> None)
                           aliases
                     | _ -> []);
                  slash_arguments =
                    (match List.assoc_opt "arguments" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                  bind = string_field fields "bind";
                  bind_disabled =
                    (match List.assoc_opt "bindDisabled" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                  enabled =
                    (match List.assoc_opt "enabled" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> true);
                  layer_mode =
                    Option.value (string_field fields "mode")
                      ~default:"base";
                  layer_priority =
                    (match List.assoc_opt "priority" fields with
                     | Some (Json.Number n) ->
                         int_of_string_opt n |> Option.value ~default:0
                     | _ -> 0);
                  layer_enabled =
                    (match List.assoc_opt "layerEnabled" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> true);
                  layer_target = string_field fields "target";
                  layer_target_active =
                    (match List.assoc_opt "targetActive" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> true);
                  palette =
                    (match List.assoc_opt "palette" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                  suggested =
                    (match List.assoc_opt "suggested" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                }
          | _ -> None)
        items
  | _ -> []

let bindings_of_json = function
  | Json.Array items ->
      List.filter_map
        (function
          | Json.Object fields ->
              Option.map
                (fun binding_id ->
                  {
                    binding_id;
                    binding_mode =
                      Option.value (string_field fields "mode")
                        ~default:"base";
                    binding_priority =
                      (match List.assoc_opt "priority" fields with
                       | Some (Json.Number n) ->
                           int_of_string_opt n |> Option.value ~default:0
                       | _ -> 0);
                    binding_enabled =
                      (match List.assoc_opt "enabled" fields with
                       | Some (Json.Bool b) -> b
                       | _ -> true);
                    binding_target_active =
                      (match List.assoc_opt "targetActive" fields with
                       | Some (Json.Bool b) -> b
                       | _ -> true);
                  })
                (string_field fields "id")
          | _ -> None)
        items
  | _ -> []

let slot_texts_of_json = function
  | Json.Array items ->
      List.filter_map
        (function
          | Json.Object fields -> (
              match
                ( string_field fields "placement",
                  string_field fields "path",
                  string_field fields "text" )
              with
              | Some placement, Some path, Some text when text <> "" ->
                  Some (placement, path, text)
              | _ -> None)
          | _ -> None)
        items
  | _ -> []

let dialog_request_of_fields ?(size = "medium") ?(centered = false) fields =
  {
    kind = Option.value (string_field fields "kind") ~default:"alert";
    title = Option.value (string_field fields "title") ~default:"";
    message = string_field fields "message";
    description = string_field fields "description";
    placeholder = string_field fields "placeholder";
    value = string_field fields "value";
    confirm_label = string_field fields "confirmLabel";
    cancel_label = string_field fields "cancelLabel";
    current_index =
      (match List.assoc_opt "currentIndex" fields with
       | Some (Json.Number n) -> int_of_string_opt n
       | _ -> None);
    actions =
      (match List.assoc_opt "actions" fields with
       | Some (Json.Array items) ->
           List.filter_map
             (function
               | Json.Object action ->
                   Some
                     {
                       action_bind = string_field action "bind";
                       action_title =
                         Option.value (string_field action "title")
                           ~default:"";
                       action_side = string_field action "side";
                       action_selection =
                         Option.value (string_field action "selection")
                           ~default:"required";
                     }
               | _ -> None)
             items
       | _ -> []);
    size;
    centered;
    search_fn = None;
    action_fn = None;
    clear_poll = (fun () -> `None);
    options =
      (match List.assoc_opt "options" fields with
       | Some (Json.Array items) ->
           List.filter_map
             (function
               | Json.Object option ->
                   Some
                     {
                       option_title =
                         Option.value (string_field option "title")
                           ~default:"";
                       option_description =
                         string_field option "description";
                       option_footer = string_field option "footer";
                       option_category = string_field option "category";
                       option_disabled =
                         (match List.assoc_opt "disabled" option with
                          | Some (Json.Bool b) -> b
                          | _ -> false);
                     }
               | _ -> None)
             items
       | _ -> []);
  }

let strings_of_json = function
  | Json.Array items ->
      List.filter_map (function Json.String s -> Some s | _ -> None) items
  | _ -> []

(* Entry resolution: a directory plugin resolves its OCaml
   [tui] executable first; failing that, package.json
   exports["./tui"] / main, else index.{ts,js,mjs} / tui.{ts,js}
   are still resolved so a JS entry can be named in the
   migration error instead of silently skipped. A file entry is
   used as-is. *)
let resolve_entry path =
  if Sys.is_directory path then
    match Plugin_ocaml.resolve_tui_entry path with
    | Some _ as found -> found
    | None -> begin
    let manifest = Filename.concat path "package.json" in
    let from_manifest =
      try
        let ic = open_in manifest in
        let text = really_input_string ic (in_channel_length ic) in
        close_in ic;
        match Json.parse text with
        | Ok (Json.Object fields) -> (
            let exports_tui =
              match List.assoc_opt "exports" fields with
              | Some (Json.Object exports) -> (
                  match List.assoc_opt "./tui" exports with
                  | Some (Json.String entry) -> Some entry
                  | Some (Json.Object conditions) ->
                      List.find_map
                        (fun key -> string_field conditions key)
                        [ "import"; "default"; "bun"; "node" ]
                  | _ -> None)
              | _ -> None
            in
            match exports_tui with
            | Some _ as found -> found
            | None -> string_field fields "main")
        | _ -> None
      with _ -> None
    in
    match from_manifest with
    | Some entry -> Some (Filename.concat path entry)
    | None ->
        List.find_map
          (fun name ->
            let candidate = Filename.concat path name in
            if Sys.file_exists candidate then Some candidate else None)
          [ "index.ts"; "index.js"; "index.mjs"; "tui.ts"; "tui.js" ]
    end
  else if Sys.file_exists path then Some path
  else None


(* Buffered host line reader over the raw fd: input_line would
   pre-buffer bytes the dialog clear/set poll must see. *)
let host_read_line ?(timeout_s = 120.) ic inbuf pending_lines =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let take_line () =
    match String.index_opt !inbuf '\n' with
    | Some at ->
        let line = String.sub !inbuf 0 at in
        inbuf :=
          String.sub !inbuf (at + 1) (String.length !inbuf - at - 1);
        Some line
    | None -> None
  in
  let rec go () =
    match !pending_lines with
    | line :: rest ->
        pending_lines := rest;
        Some line
    | [] -> (
        match take_line () with
        | Some _ as line -> line
        | None ->
            let chunk = Bytes.create 4096 in
            let fd = Unix.descr_of_in_channel ic in
            let remaining = deadline -. Unix.gettimeofday () in
            if remaining <= 0. then None
            else
              match Unix.select [ fd ] [] [] remaining with
              | [], _, _ -> None
              | _ -> (
                  match Unix.read fd chunk 0 4096 with
             | 0 -> None
             | count ->
                      inbuf := !inbuf ^ Bytes.sub_string chunk 0 count;
                      go ()
                  | exception Unix.Unix_error _ -> None))
  in
  go ()

(* Non-blocking drain of host lines while a dialog is open:
   dialog_clear/dialog_set are consumed live, anything else
   queues for the request loop. Host EOF clears (PluginBoundary
   onCrash dialog.clear). *)
let host_poll_dialog loaded =
  let fd = Unix.descr_of_in_channel loaded.ic in
  let rec drain () =
    match Unix.select [ fd ] [] [] 0. with
    | [], _, _ -> `None
    | _ ->
        let chunk = Bytes.create 4096 in
        (match Unix.read fd chunk 0 4096 with
         | 0 ->
             loaded.alive <- false;
             `Clear
         | count ->
             loaded.inbuf :=
               !(loaded.inbuf) ^ Bytes.sub_string chunk 0 count;
             let rec lines () =
               match String.index_opt !(loaded.inbuf) '\n' with
               | None -> drain ()
               | Some at ->
                   let line = String.sub !(loaded.inbuf) 0 at in
                   loaded.inbuf :=
                     String.sub !(loaded.inbuf) (at + 1)
                       (String.length !(loaded.inbuf) - at - 1);
                   (match Json.parse line with
                    | Ok (Json.Object fields)
                      when string_field fields "type"
                           = Some "dialog_clear" ->
                        `Clear
                    | Ok (Json.Object fields)
                      when string_field fields "type"
                           = Some "dialog_set" ->
                        let size =
                          Option.value (string_field fields "size")
                            ~default:"medium"
                        in
                        let centered =
                          match List.assoc_opt "centered" fields with
                          | Some (Json.Bool b) -> b
                          | _ -> false
                        in
                        loaded.dialog_size <- size;
                        loaded.dialog_centered <- centered;
                        `Set (size, centered)
                    | _ ->
                        loaded.pending_lines :=
                          !(loaded.pending_lines) @ [ line ];
                        lines ())
             in
             lines ()
         | exception Unix.Unix_error _ -> `None)
  in
  try drain () with Unix.Unix_error _ -> `None

let load ?(version = "2.5.1") entry =
  match resolve_entry entry with
  | None -> Error ("TUI plugin entry not found: " ^ entry)
  | Some resolved -> (
      (* OCaml TUI plugin: the executable itself speaks the
         ready/dispatch/slot_render/cleanup NDJSON protocol.
         JS/TS (and any other non-executable) entries fail with
         an explicit migration error: never a silent skip and
         never a Bun/Node spawn, with no legacy opt-in. *)
      let program_args =
        if not (Sys.file_exists resolved) then
          Error ("TUI plugin entry not found: " ^ resolved)
        else
          match Plugin_ocaml.classify resolved with
          | Plugin_ocaml.Ocaml_executable ->
              Ok (resolved, [| resolved; version |])
          | Plugin_ocaml.Ocaml_source ->
              Error (Plugin_ocaml.source_error resolved)
          | Plugin_ocaml.Js_entry | Plugin_ocaml.Other ->
              Error (Plugin_ocaml.tui_migration_error resolved)
      in
      match program_args with
      | Error _ as error -> error
      | Ok (runtime, argv) ->
      (* Not open_process_args_full: its parent ends are not
         close-on-exec, so the long-lived host (and any concurrent
         spawn) inherits the stdin write end and host stdin never
         reaches EOF. Cloexec pipes dup onto stdio in the child. *)
      let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
      let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
      let stderr_read, stderr_write = Unix.pipe ~cloexec:true () in
      let pid =
        Unix.create_process_env runtime argv
          (Unix.environment ()) stdin_read stdout_write stderr_write
      in
      List.iter Unix.close [ stdin_read; stdout_write; stderr_write ];
      let ic = Unix.in_channel_of_descr stdout_read in
      let oc = Unix.out_channel_of_descr stdin_write in
      let _ec = Unix.in_channel_of_descr stderr_read in
      (* drain stderr so a chatty/crashing host cannot block on a
         full pipe while we wait for its stdout protocol lines *)
      ignore
        (Thread.create
           (fun () ->
             try
               while true do
                 ignore (input_line _ec)
               done
             with End_of_file | Sys_error _ -> ())
           ());
      (* setup may ui.dialog.show before the TUI exists: queue
         the fire-and-forget show for the TUI to present after
         startup (the original shows it during activation).
         Awaited alert/confirm/prompt/select during setup would
         block host activation before ready, so answer undefined
         at once instead of deadlocking; dialog.set records
         presentation *)
      let pending_dialogs = ref [] in
      let inbuf = ref "" in
      let pending_lines = ref [] in
      let dialog_size = ref "medium" in
      let dialog_centered = ref false in
      let rec read_ready () =
        match host_read_line ic inbuf pending_lines with
        | Some line -> (
            match Json.parse line with
            | Ok (Json.Object fields)
              when string_field fields "type" = Some "dialog" ->
                let seq =
                  match List.assoc_opt "seq" fields with
                  | Some (Json.Number n) ->
                      int_of_string_opt n |> Option.value ~default:0
                  | _ -> 0
                in
                let request =
                  dialog_request_of_fields ~size:!dialog_size
                    ~centered:!dialog_centered fields
                in
                if request.kind = "show" then
                  pending_dialogs :=
                    !pending_dialogs @ [ (seq, request) ]
                else begin
                  output_string oc
                    (Json.to_string
                       (Json.Object
                          [
                            ("type", Json.String "dialog_result");
                            ("seq", Json.Number (string_of_int seq));
                            ("value", Json.Null);
                          ])
                    ^ "\n");
                  flush oc
                end;
                read_ready ()
            | Ok (Json.Object fields)
              when string_field fields "type" = Some "panel_open"
                   || string_field fields "type" = Some "panel_close" ->
                read_ready ()
            | Ok (Json.Object fields)
              when string_field fields "type" = Some "dialog_set" ->
                dialog_size :=
                  Option.value (string_field fields "size")
                    ~default:"medium";
                dialog_centered :=
                  (match List.assoc_opt "centered" fields with
                   | Some (Json.Bool b) -> b
                   | _ -> false);
                read_ready ()
            | Ok (Json.Object fields)
              when string_field fields "type" = Some "dialog_clear" ->
                (* clear during setup closes the queued show *)
                (match List.rev !pending_dialogs with
                 | (seq, _) :: rest ->
                     pending_dialogs := List.rev rest;
                     output_string oc
                       (Json.to_string
                          (Json.Object
                             [
                               ("type", Json.String "dialog_result");
                               ("seq", Json.Number (string_of_int seq));
                               ("value", Json.Null);
                             ])
                       ^ "\n");
                     flush oc
                 | [] -> ());
                read_ready ()
            | _ -> Some line)
        | None -> None
      in
      (match read_ready () with
       | None ->
           Error ("TUI plugin exited loading " ^ entry)
       | Some line -> (
           match Json.parse line with
           | Ok (Json.Object fields) -> (
               match string_field fields "type" with
               | Some "ready" ->
                   Ok
                     {
                       plugin_id =
                         Option.value (string_field fields "id")
                           ~default:entry;
                       entry;
                       commands =
                         commands_of_json
                           (Option.value
                              (List.assoc_opt "commands" fields)
                              ~default:Json.Null);
                       bindings =
                         bindings_of_json
                           (Option.value
                              (List.assoc_opt "bindings" fields)
                              ~default:Json.Null);
                       modes =
                         strings_of_json
                           (Option.value
                              (List.assoc_opt "modes" fields)
                              ~default:Json.Null);
                       pending_dialogs = !pending_dialogs;
                       dialog_size = !dialog_size;
                       dialog_centered = !dialog_centered;
                       panel_state = None;
                       panel_events = [];
                       toasts =
                         toasts_of_json
                           (Option.value
                              (List.assoc_opt "toasts" fields)
                              ~default:Json.Null);
                       slots =
                         strings_of_json
                           (Option.value
                              (List.assoc_opt "slots" fields)
                              ~default:Json.Null);
                       slot_texts =
                         slot_texts_of_json
                           (Option.value
                              (List.assoc_opt "slotTexts" fields)
                              ~default:Json.Null);
                       pages =
                         strings_of_json
                           (Option.value
                              (List.assoc_opt "pages" fields)
                              ~default:Json.Null);
                       oc;
                       ic;
                       inbuf;
                       pending_lines;
                       pid;
                       alive = true;
                     }
               | _ ->
                   Error
                     (Option.value (string_field fields "message")
                        ~default:("TUI plugin failed to load: " ^ entry)))
           | _ -> Error ("TUI plugin protocol error: " ^ entry))))

(* One plugin round-trip; ui.dialog requests arriving mid-run are
   answered through [on_dialog] (None answers undefined) and the
   run continues until its result line. *)
let send_dialog_result loaded seq answer =
  output_string loaded.oc
    (Json.to_string
       (Json.Object
          [
            ("type", Json.String "dialog_result");
            ("seq", Json.Number (string_of_int seq));
            ("value", answer);
          ])
    ^ "\n");
  flush loaded.oc

(* Answer a setup-time dialog queued in [pending_dialogs]. *)
let answer_pending_dialog loaded seq answer =
  loaded.pending_dialogs <-
    List.filter (fun (pending, _) -> pending <> seq) loaded.pending_dialogs;
  if loaded.alive then
    try send_dialog_result loaded seq answer with Sys_error _ -> ()

let request ?on_dialog loaded payload =
  if not loaded.alive then Error "TUI plugin is not running"
  else
    try
      output_string loaded.oc (Json.to_string payload ^ "\n");
      flush loaded.oc;
      let seq_of fields =
        match List.assoc_opt "seq" fields with
        | Some (Json.Number n) ->
            int_of_string_opt n |> Option.value ~default:0
        | _ -> 0
      in
      let rec read () =
        match host_read_line loaded.ic loaded.inbuf loaded.pending_lines with
        | None ->
            loaded.alive <- false;
            Error "TUI plugin exited"
        | Some line -> (
            match Json.parse line with
            | Ok (Json.Object fields) -> (
                match string_field fields "type" with
                | Some "panel_open" ->
                    loaded.panel_state <-
                      Some
                        ( Option.value (string_field fields "name")
                            ~default:"",
                          Option.value
                            (string_field fields "presentation")
                            ~default:"panel" );
                    read ()
                | Some "panel_close" ->
                    loaded.panel_state <- None;
                    loaded.panel_events <-
                      loaded.panel_events @ [ Panel_close ];
                    read ()
                | Some "panel_focus" ->
                    loaded.panel_events <-
                      loaded.panel_events @ [ Panel_focus ];
                    read ()
                | Some "panel_toggle" ->
                    let presentation =
                      Option.value (string_field fields "presentation")
                        ~default:"panel"
                    in
                    (match loaded.panel_state with
                     | Some (name, _) ->
                         loaded.panel_state <- Some (name, presentation)
                     | None -> ());
                    loaded.panel_events <-
                      loaded.panel_events @ [ Panel_toggle presentation ];
                    read ()
                | Some "dialog_set" ->
                    loaded.dialog_size <-
                      Option.value (string_field fields "size")
                        ~default:"medium";
                    loaded.dialog_centered <-
                      (match List.assoc_opt "centered" fields with
                       | Some (Json.Bool b) -> b
                       | _ -> false);
                    read ()
                | Some "dialog_clear" -> read ()
                | Some "dialog" ->
                    let seq = seq_of fields in
                    let request =
                      dialog_request_of_fields ~size:loaded.dialog_size
                        ~centered:loaded.dialog_centered fields
                    in
                    (* DialogSelect search/action round-trips run
                       while the dialog is open: the host answers
                       on the same pipe before dialog_result *)
                    let round_trip payload result_type =
                      output_string loaded.oc
                        (Json.to_string payload ^ "\n");
                      flush loaded.oc;
                      let rec await () =
                        match
                          host_read_line loaded.ic loaded.inbuf
                            loaded.pending_lines
                        with
                        | None -> None
                        | Some line -> (
                            match Json.parse line with
                            | Ok (Json.Object reply)
                              when string_field reply "type"
                                   = Some result_type ->
                                Some reply
                            | Ok (Json.Object reply)
                              when string_field reply "type"
                                   = Some "dialog" ->
                                (* an action opened another dialog *)
                                let nested_seq = seq_of reply in
                                let nested =
                                  dialog_request_of_fields
                                    ~size:loaded.dialog_size
                                    ~centered:loaded.dialog_centered reply
                                in
                                nested.clear_poll <-
                                  (fun () -> host_poll_dialog loaded);
                                let answer =
                                  match on_dialog with
                                  | Some handler -> handler nested
                                  | None -> Json.Null
                                in
                                send_dialog_result loaded nested_seq
                                  answer;
                                await ()
                            | _ -> await ())
                      in
                      await ()
                    in
                    if
                      match List.assoc_opt "hasSearch" fields with
                      | Some (Json.Bool b) -> b
                      | _ -> false
                    then
                      request.search_fn <-
                        Some
                          (fun query ->
                            match
                              round_trip
                                (Json.Object
                                   [
                                     ("type", Json.String "dialog_search");
                                     ( "seq",
                                       Json.Number (string_of_int seq) );
                                     ("query", Json.String query);
                                   ])
                                "dialog_search_result"
                            with
                            | Some reply -> (
                                match List.assoc_opt "indices" reply with
                                | Some (Json.Array indices) ->
                                    Some
                                      (List.filter_map
                                         (function
                                           | Json.Number n ->
                                               int_of_string_opt n
                                           | _ -> None)
                                         indices)
                                | _ -> None)
                            | None -> None);
                    if request.actions <> [] then
                      request.action_fn <-
                        Some
                          (fun index selected ->
                            ignore
                              (round_trip
                                 (Json.Object
                                    ([
                                       ( "type",
                                         Json.String "dialog_action" );
                                       ( "seq",
                                         Json.Number (string_of_int seq) );
                                       ( "index",
                                         Json.Number
                                           (string_of_int index) );
                                     ]
                                    @
                                    match selected with
                                    | Some selected ->
                                        [
                                          ( "selected",
                                            Json.Number
                                              (string_of_int selected) );
                                        ]
                                    | None -> []))
                                 "dialog_action_result"));
                    request.clear_poll <-
                      (fun () -> host_poll_dialog loaded);
                    let answer =
                      match on_dialog with
                      | Some handler -> handler request
                      | None -> Json.Null
                    in
                    send_dialog_result loaded seq answer;
                    read ()
                | _ -> Ok fields)
            | _ -> Error "TUI plugin protocol error")
      in
      read ()
    with Sys_error message -> Error message

(* Re-render slot claims with the real panel-host input
   (name/sessionID/width/presentation/focused): the plugin
   re-renders its slots for the new input and replies with
   fresh texts plus focus/close/toggle events raised during
   render. *)
let render_slots loaded (input : slot_input) =
  let payload =
    Json.Object
      [
        ("type", Json.String "slot_render");
        ( "input",
          Json.Object
            [
              ("sessionID", Json.String input.session_id);
              ("name", Json.String input.name);
              ("width", Json.Number (string_of_int input.width));
              ("presentation", Json.String input.presentation);
              ("focused", Json.Bool input.focused);
            ] );
      ]
  in
  match request loaded payload with
  | Error _ -> (loaded.slot_texts, [])
  | Ok fields ->
      (match List.assoc_opt "slotTexts" fields with
       | Some texts -> loaded.slot_texts <- slot_texts_of_json texts
       | None -> ());
      let events = loaded.panel_events in
      loaded.panel_events <- [];
      (loaded.slot_texts, events)

(* keymap.dispatch: run a registered command in the plugin,
   returning toasts it showed and any error. *)
let dispatch ?on_dialog loaded ~id ?input () =
  let payload =
    Json.Object
      ([ ("type", Json.String "dispatch"); ("id", Json.String id) ]
      @
      match input with
      | Some input -> [ ("input", Json.String input) ]
      | None -> [])
  in
  match request ?on_dialog loaded payload with
  | Error _ as error -> error
  | Ok fields ->
      (match List.assoc_opt "slotTexts" fields with
       | Some texts -> loaded.slot_texts <- slot_texts_of_json texts
       | None -> ());
      (match List.assoc_opt "commands" fields with
       | Some commands -> loaded.commands <- commands_of_json commands
       | None -> ());
      (match List.assoc_opt "bindings" fields with
       | Some bindings -> loaded.bindings <- bindings_of_json bindings
       | None -> ());
      (match List.assoc_opt "modes" fields with
       | Some modes -> loaded.modes <- strings_of_json modes
       | None -> ());
      let toasts =
        toasts_of_json
          (Option.value (List.assoc_opt "toasts" fields) ~default:Json.Null)
      in
      (match string_field fields "error" with
       | Some message -> Error message
       | None -> Ok toasts)

(* deactivate: run the setup cleanup in the plugin, then reap it. *)
let deactivate loaded =
  if loaded.alive then begin
    ignore
      (request loaded (Json.Object [ ("type", Json.String "cleanup") ]));
    loaded.alive <- false;
    (try ignore (Unix.waitpid [] loaded.pid) with Unix.Unix_error _ -> ())
  end
