(* TUI dialog side effects, 1:1 opencode:
   - Settings (component/dialog-config.tsx): change() writes the
     nested path into the TUI config draft and persists it
     (config.update); a no-op value saves nothing.
   - MCP (component/dialog-mcp.tsx): space toggles connect /
     disconnect, needs_auth enters the integration sign-in flow,
     failed/needs_auth with an error opens error details.
   - Debug (component/dialog-debug.tsx): copy writes the entries
     text to the clipboard, then copied state + toast
     "Debug info copied to clipboard".
   - Rename (component/dialog-session-rename.tsx): trimmed empty
     title does nothing; otherwise session.update, dialog closes
     on success, error toast "Failed to rename session: ...".
   - Usage (component/usage.tsx): signed-out / loading / limits
     states and their verbatim lines.
   Pure decisions plus the file/clipboard executors; Tui_app emits
   actions, Tui_wiring runs them through here. *)

(* --- Settings persistence --- *)

let json_of_setting_value = function
  | Tui_dialogs.SBool value -> Json.Bool value
  | Tui_dialogs.SString value -> Json.String value
  | Tui_dialogs.SNumber value ->
      Json.Number
        (if Float.is_integer value then string_of_int (int_of_float value)
         else Printf.sprintf "%g" value)

let setting_value_of_json = function
  | Json.Bool value -> Some (Tui_dialogs.SBool value)
  | Json.String value -> Some (Tui_dialogs.SString value)
  | Json.Number raw ->
      Option.map (fun value -> Tui_dialogs.SNumber value)
        (float_of_string_opt raw)
  | _ -> None

let rec get_path json = function
  | [] -> Some json
  | key :: rest -> (
      match Json.find key json with
      | Some child -> get_path child rest
      | None -> None)

(* config.update draft mutation: intermediate non-objects are
   replaced with objects, exactly as dialog-config change(). *)
let rec set_path json path value =
  match path with
  | [] -> value
  | [ key ] -> (
      match json with
      | Json.Object fields ->
          if List.mem_assoc key fields then
            Json.Object
              (List.map
                 (fun (k, v) -> if k = key then (k, value) else (k, v))
                 fields)
          else Json.Object (fields @ [ (key, value) ])
      | _ -> Json.Object [ (key, value) ])
  | key :: rest -> (
      match json with
      | Json.Object fields ->
          let child =
            match List.assoc_opt key fields with
            | Some (Json.Object _ as child) -> child
            | _ -> Json.Object []
          in
          let child = set_path child rest value in
          if List.mem_assoc key fields then
            Json.Object
              (List.map
                 (fun (k, v) -> if k = key then (k, child) else (k, v))
                 fields)
          else Json.Object (fields @ [ (key, child) ])
      | _ -> Json.Object [ (key, set_path (Json.Object []) rest value) ])

let read_file path =
  match open_in_bin path with
  | exception Sys_error _ -> None
  | channel ->
      let text =
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      Some text

(* cli/src/config/config.ts mergeRecords: deep-merge records,
   overlay wins; OPENCODE_CLI_CONFIG_CONTENT (parsed as a record,
   invalid ignored) merges over the cli.json file content. *)
let rec merge_records base overlay =
  match (base, overlay) with
  | Json.Object base_fields, Json.Object overlay_fields ->
      Json.Object
        (List.fold_left
           (fun fields (key, value) ->
             match List.assoc_opt key fields with
             | Some (Json.Object _ as existing) -> (
                 match value with
                 | Json.Object _ ->
                     List.map
                       (fun (k, v) ->
                         if k = key then (k, merge_records existing value)
                         else (k, v))
                       fields
                 | _ ->
                     List.map
                       (fun (k, v) -> if k = key then (k, value) else (k, v))
                       fields)
             | Some _ ->
                 List.map
                   (fun (k, v) -> if k = key then (k, value) else (k, v))
                   fields
             | None -> fields @ [ (key, value) ])
           base_fields overlay_fields)
  | _, overlay -> overlay

let cli_config_content () =
  match Sys.getenv_opt "OPENCODE_CLI_CONFIG_CONTENT" with
  | Some text when text <> "" -> (
      match Json.parse text with
      | Ok (Json.Object _ as json) -> Some json
      | _ -> None)
  | _ -> None

let load_config path =
  let file =
    match
      match read_file path with
      | Some _ as found -> found
      | None when Filename.basename path = "cli.json" ->
          (* legacy tui.json migration source, read only while
             cli.json does not exist *)
          read_file (Filename.concat (Filename.dirname path) "tui.json")
      | None -> None
    with
    | None -> Json.Object []
    | Some text -> (
        match Json.parse text with
        | Ok json -> json
        | Error _ -> Json.Object [])
  in
  match cli_config_content () with
  | Some content -> merge_records file content
  | None -> file

let stored_of_config config (setting : Tui_dialogs.setting) =
  match get_path config setting.path with
  | Some json -> setting_value_of_json json
  | None -> None

let stored_lookup config setting = stored_of_config config setting

let rec mkdir_p dir =
  if dir <> "" && dir <> "." && not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ()
  end

(* Persist one setting change; returns the new config. Writing
   goes through a temp file + rename so a crash cannot truncate
   the user's TUI config. *)
let save_setting ~path config (setting : Tui_dialogs.setting) value =
  let config =
    set_path config setting.path (json_of_setting_value value)
  in
  mkdir_p (Filename.dirname path);
  let tmp = path ^ ".tmp" in
  let channel = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () ->
      output_string channel (Json.to_string_pretty config);
      output_char channel '\n');
  Unix.rename tmp path;
  config

let find_setting id =
  List.find_opt
    (fun setting -> Tui_dialogs.setting_id setting = id)
    Tui_dialogs.settings

(* --- MCP toggle decision (dialog-mcp toggle()) --- *)

type mcp_toggle =
  | Mcp_connect of string
  | Mcp_disconnect of string
  | Mcp_sign_in of string (* integrationID *)
  | Mcp_busy (* already loading or pending: toggle is a no-op *)
  | Mcp_unknown

let mcp_toggle ~loading (servers : Tui_dialogs.mcp_server list) name =
  if List.mem name loading then Mcp_busy
  else
    match List.find_opt (fun s -> s.Tui_dialogs.name = name) servers with
    | None -> Mcp_unknown
    | Some server -> (
        match (server.status, server.integration_id) with
        | "pending", _ -> Mcp_busy
        | "needs_auth", Some integration -> Mcp_sign_in integration
        | "connected", _ -> Mcp_disconnect name
        | _ -> Mcp_connect name)

(* After a toggle call settles the loading mark clears; the
   mcp.status.changed event refreshes the list itself. *)
let mcp_settle loading name = List.filter (fun n -> n <> name) loading

let mcp_error_detail (server : Tui_dialogs.mcp_server) =
  ( "MCP server: " ^ server.name,
    Option.value server.error ~default:"Unknown MCP connection error",
    "Status: " ^ server.status ^ "\nConfiguration: mcp.servers." ^ server.name
    ^
    match server.integration_id with
    | Some integration -> "\nIntegration: " ^ integration
    | None -> "" )

(* --- Debug clipboard --- *)

(* OSC 52 clipboard write, the terminal-native path opentui uses;
   external tools are the fallback when the terminal is unknown. *)
let base64 alphabet_input =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let len = String.length alphabet_input in
  let buffer = Buffer.create ((len + 2) / 3 * 4) in
  let rec go i =
    if i < len then begin
      let a = Char.code alphabet_input.[i] in
      let b = if i + 1 < len then Char.code alphabet_input.[i + 1] else 0 in
      let c = if i + 2 < len then Char.code alphabet_input.[i + 2] else 0 in
      Buffer.add_char buffer alphabet.[a lsr 2];
      Buffer.add_char buffer alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buffer
        (if i + 1 < len then alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buffer
        (if i + 2 < len then alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buffer

let osc52 text = "\027]52;c;" ^ base64 text ^ "\007"

(* Inside tmux/screen the sequence can ride the DCS passthrough
   to the outer terminal (the one owning the clipboard). *)
let osc52_wrapped ~env text =
  let seq = osc52 text in
  if env "TMUX" <> None then
    "\027Ptmux;\027" ^ seq ^ "\027\\"
  else if env "STY" <> None then "\027P" ^ seq ^ "\027\\"
  else seq

(* Every terminal route at once (same payload, idempotent):
   Google Cloud Shell runs the shell inside tmux, where the DCS
   passthrough alone is silently dropped -- tmux >= 3.3 defaults
   allow-passthrough off, and raw OSC 52 is only forwarded when
   set-clipboard plus the outer Ms capability line up, which the
   stock xterm-256color terminfo lacks. That left the copy glyph
   and drag-select copy dead in Cloud Shell (xclip has no
   DISPLAY there either). So inside a multiplexer emit raw AND
   DCS-wrapped, and copy_to_clipboard additionally routes
   through tmux itself (load-buffer -w), which makes the tmux
   server emit OSC 52 to the attached client under stock
   defaults. Whichever route the setup honors lands the copy. *)
let osc52_sequences ~env text =
  let seq = osc52 text in
  if env "TMUX" <> None || env "STY" <> None then
    seq ^ osc52_wrapped ~env text
  else seq

(* clip.exe decodes stdin in the console ANSI/OEM codepage unless
   a UTF-16LE BOM says otherwise; raw UTF-8 Chinese pastes as
   mojibake on WSL. Encode UTF-8 input as UTF-16LE with BOM. *)
let utf16le_bom text =
  let buffer = Buffer.create (2 + (2 * String.length text)) in
  Buffer.add_string buffer "\xff\xfe";
  let add_unit unit =
    Buffer.add_char buffer (Char.chr (unit land 0xff));
    Buffer.add_char buffer (Char.chr (unit lsr 8))
  in
  let rec go i =
    if i < String.length text then begin
      let byte = Char.code text.[i] in
      let cp, width =
        if byte < 0x80 then (byte, 1)
        else if byte < 0xe0 && i + 1 < String.length text then
          (((byte land 0x1f) lsl 6) lor (Char.code text.[i + 1] land 0x3f), 2)
        else if byte < 0xf0 && i + 2 < String.length text then
          ( ((byte land 0x0f) lsl 12)
            lor ((Char.code text.[i + 1] land 0x3f) lsl 6)
            lor (Char.code text.[i + 2] land 0x3f),
            3 )
        else if i + 3 < String.length text then
          ( ((byte land 0x07) lsl 18)
            lor ((Char.code text.[i + 1] land 0x3f) lsl 12)
            lor ((Char.code text.[i + 2] land 0x3f) lsl 6)
            lor (Char.code text.[i + 3] land 0x3f),
            4 )
        else (0xfffd, 1)
      in
      if cp < 0x10000 then add_unit cp
      else begin
        let v = cp - 0x10000 in
        add_unit (0xd800 lor (v lsr 10));
        add_unit (0xdc00 lor (v land 0x3ff))
      end;
      go (i + width)
    end
  in
  go 0;
  Buffer.contents buffer

let clipboard_commands =
  [ "pbcopy"; "wl-copy"; "xclip -selection clipboard"; "xsel --clipboard --input";
    "clip.exe" ]

let command_exists command =
  let name = List.hd (String.split_on_char ' ' command) in
  Sys.command
    ("command -v " ^ Filename.quote name ^ " >/dev/null 2>&1")
  = 0

(* Original clipboard.ts writes destination "all-available": host
   clipboard AND terminal OSC 52, skipping the process host in a
   remote (SSH/mosh) session where the host clipboard is the far
   machine's. Either route accepting the write is success. The
   old either/or here lost both ways: a present-but-broken host
   tool (xclip without DISPLAY on Cloud Shell) suppressed OSC 52
   entirely, and clip.exe alone garbled UTF-8 on WSL.
   [emit]/[run]/[env]/[exists] are injectable for tests. *)
let copy_to_clipboard
    ?(emit =
      fun text ->
        (* Raw fd write loop, like Tui_notty.write_frame: the
           OCaml stdout channel buffers and chunks large payloads,
           so a concurrent frame write could interleave inside
           the OSC 52 sequence and corrupt it. *)
        if Unix.isatty Unix.stdout then
          try
            let bytes = Bytes.of_string text in
            let rec go offset =
              if offset < Bytes.length bytes then
                let written =
                  Unix.write Unix.stdout bytes offset
                    (Bytes.length bytes - offset)
                in
                if written > 0 then go (offset + written)
            in
            go 0
          with Unix.Unix_error _ -> ())
    ?(env = Sys.getenv_opt) ?(exists = command_exists)
    ?(run = fun command text ->
      (* Not open_process_out: its parent write end is not
         close-on-exec, so a concurrent long-lived spawn would
         inherit it and the clipboard tool (xclip reads to EOF)
         would never see stdin close. *)
      let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
      (* Tool chatter (xclip "Can't open display") must not paint
         over the TUI frame. *)
      let devnull =
        Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0o600
      in
      let pid =
        Unix.create_process "/bin/sh" [| "/bin/sh"; "-c"; command |]
          stdin_read devnull devnull
      in
      Unix.close stdin_read;
      Unix.close devnull;
      let channel = Unix.out_channel_of_descr stdin_write in
      output_string channel text;
      close_out channel;
      snd (Unix.waitpid [] pid) = Unix.WEXITED 0)
    text =
  (* Original strips NUL before any destination. *)
  let text = String.concat "" (String.split_on_char '\000' text) in
  emit (osc52_sequences ~env text);
  (* tmux route: load-buffer -w makes the tmux server send the
     buffer to the attached client's clipboard (OSC 52) even
     under stock defaults where both raw OSC 52 forwarding and
     DCS passthrough are off -- the Google Cloud Shell setup.
     This is a terminal route, not a host route, so it runs in
     remote sessions too. *)
  if env "TMUX" <> None && exists "tmux load-buffer -w -" then
    ignore (try run "tmux load-buffer -w -" text with _ -> false);
  let remote =
    env "SSH_CONNECTION" <> None || env "SSH_CLIENT" <> None
    || env "SSH_TTY" <> None || env "MOSH_CONNECTION" <> None
  in
  if remote then true
  else
    (* On WSL the Windows clipboard is clip.exe; WSLg's X11/Wayland
       bridges (xclip/wl-copy) sync unreliably and garble. *)
    let wsl = env "WSL_DISTRO_NAME" <> None || env "WSL_INTEROP" <> None in
    let commands =
      if wsl then [ "clip.exe" ]
      else
        (* A display tool without its display can only fail (and
           used to shadow working later candidates); skip it and
           try each remaining candidate until one accepts. *)
        List.filter
          (fun command ->
            if command = "wl-copy" then env "WAYLAND_DISPLAY" <> None
            else if
              command = "xclip -selection clipboard"
              || command = "xsel --clipboard --input"
            then env "DISPLAY" <> None
            else true)
          clipboard_commands
    in
    let rec try_commands = function
      | [] -> ()
      | command :: rest ->
          if not (exists command) then try_commands rest
          else
            let payload =
              if command = "clip.exe" then utf16le_bom text else text
            in
            (* Terminal routes already attempted; host failure
               must not fail the copy. *)
            if try run command payload with _ -> false then ()
            else try_commands rest
    in
    try_commands commands;
    true

(* util/open openUrl: platform opener, best effort *)
let open_url url =
  let command =
    if Sys.file_exists "/usr/bin/open" then Some "open"
    else if Sys.file_exists "/usr/bin/xdg-open" then Some "xdg-open"
    else None
  in
  match command with
  | None -> false
  | Some command ->
      Sys.command
        (command ^ " " ^ Filename.quote url ^ " >/dev/null 2>&1 &")
      = 0

(* --- Rename submit --- *)

type rename_result =
  | Rename_noop (* trimmed empty: dialog stays, nothing sent *)
  | Rename_submit of string

let rename_submit value =
  match Tui_dialogs.rename_confirm value with
  | None -> Rename_noop
  | Some title -> Rename_submit title

(* --- Usage data (component/usage.tsx) --- *)

type usage_state =
  | Usage_loading
  | Usage_signed_out
  | Usage_limits of {
      workspace : string option;
      resets : string option;
      go : (string * string * string) list;
        (* title, description, footer *)
      rows : (string * string option) list; (* model name, footer *)
    }

let usage_signed_out_line =
  "Sign in to OpenCode Console with /connect to see your workspace's \
   usage limits."

let usage_empty_line =
  "No limits apply to your models. Paid models stop only if the \
   workspace runs out of credits."

let usage_lines = function
  | Usage_loading -> [ Tui_dialogs.usage_loading ]
  | Usage_signed_out -> [ usage_signed_out_line ]
  | Usage_limits { workspace; resets; go; rows } ->
      let header =
        [ Option.map (fun name -> "Workspace: " ^ name) workspace; resets ]
        |> List.filter_map Fun.id
      in
      let go_lines =
        (if go = [] then [] else [ "OpenCode Go" ])
        @ List.map
            (fun (title, description, footer) ->
              title ^ "  " ^ description ^ "  " ^ footer)
            go
      in
      let row_lines =
        (if go <> [] && rows <> [] then [ "Console limits" ] else [])
        @ List.map
            (fun (name, footer) ->
              match footer with
              | Some footer -> name ^ "  " ^ footer
              | None -> name)
            rows
      in
      let body =
        if go = [] && rows = [] then [ usage_empty_line ]
        else go_lines @ row_lines
      in
      header @ body

(* Session-local usage when no Console limits are loaded: the
   sidebar figures (tokens/cost) the caller already computes. *)
let usage_lines_of_session ~tokens ~cost ~model_name =
  let lines =
    [
      (match tokens with
       | Some tokens -> "Tokens: " ^ string_of_int tokens
       | None -> "Tokens: n/a");
      Printf.sprintf "Cost: $%.2f" cost;
    ]
  in
  match model_name with
  | Some name -> lines @ [ Tui_dialogs.usage_no_limits name ]
  | None -> lines
