(* /connect (provider.connect) 1:1 logic, mirroring opencode:
   - packages/tui/src/component/dialog-integration.tsx (integration
     list, manage accounts, select method, key/oauth/command/external
     flows, form answers, connected toast)
   - packages/tui/src/app.tsx provider.connect command (slash
     connect, aliases login/auth, suggested when not connected,
     onConnected -> openAfterSignIn model picker)
   - packages/tui/src/util/connected-provider.ts hasConnectedProvider
   - packages/core/src/plugin/provider/opencode.ts (OpenCode Console
     device OAuth, org selection, refresh/revoke, console config)
   - packages/core/src/console-access.ts (default server, legacy
     host rewrite, x-org-id header)
   - packages/core/src/plugin/provider/{google-ai-plan,chatgpt,
     claude-agent/integration}.ts registration labels
   - packages/tui/src/config/keybind.ts dialog.integration.*
   The CLI auth surface (login/logout/export/import/switch/list)
   lives in Auth_login/Auth_models over the same Integration method
   and connection shapes; this module is the TUI side plus the
   console protocol decisions. Transport, browser opening, clipboard
   and credential persistence are injected by the caller; no real
   login happens here. *)

(* --- integration shape (Integration.Info) --- *)

type status = Auth_models.status

type integration = {
  id : string;
  name : string;
  metadata_source : string option;
  methods : Auth_login.method_ list;
  connections : Auth_models.connection list;
  experimental_status : status option;
}

let integration ?metadata_source ?experimental_status ~id ~name ~methods
    ~connections () =
  { id; name; metadata_source; methods; connections; experimental_status }

let of_auth_login (item : Auth_login.integration) =
  {
    id = item.id;
    name = item.name;
    metadata_source = item.metadata_source;
    methods = item.methods;
    connections = item.connections;
    experimental_status = None;
  }

let to_auth_login item : Auth_login.integration =
  {
    id = item.id;
    name = item.name;
    metadata_source = item.metadata_source;
    methods = item.methods;
    connections = item.connections;
  }

(* dialog-integration.tsx INTEGRATION_PRIORITY / LISTED_UNDER.
   Note this differs from the CLI login priority in Auth_login
   (opencode-go first there, opencode first here). *)
let priority =
  [
    ("opencode", 0);
    ("opencode-go", 1);
    ("google-ai-plan", 2);
    ("openai", 3);
    ("anthropic", 4);
    ("claude-agent", 5);
    ("github-copilot", 6);
    ("google", 7);
  ]

let listed_under = [ ("claude-agent", "anthropic") ]

let credential_connections item =
  List.filter_map
    (function
      | Auth_models.Credential_connection _ as connection -> Some connection
      | Auth_models.Env_connection _ -> None)
    item.connections

let connection_summary connections =
  match connections with
  | [] -> ""
  | [ Auth_models.Credential_connection { label; _ } ] -> label
  | [ Auth_models.Env_connection { name; _ } ] -> "$" ^ name
  | _ -> Printf.sprintf "%d connections" (List.length connections)

(* integrationOptions: OpenCode Go only listed for people who already
   saved a Go key; an integration listed under another row is hidden
   when that row exists; priority, then name, then id. *)
let options list =
  list
  |> List.filter (fun item ->
         item.id <> "opencode-go" || credential_connections item <> [])
  |> List.filter (fun item ->
         not
           (List.exists
              (fun other ->
                List.assoc_opt item.id listed_under = Some other.id)
              list))
  |> List.stable_sort (fun a b ->
         let rank item =
           Option.value (List.assoc_opt item.id priority) ~default:99
         in
         match compare (rank a) (rank b) with
         | 0 -> (
             match String.compare a.name b.name with
             | 0 -> String.compare a.id b.id
             | other -> other)
         | other -> other)

(* DialogIntegration list: the connect menu leaves MCP servers to the
   MCP dialog; with an integrationID only that row shows. *)
let visible ?integration_id list =
  options list
  |> List.filter (fun item ->
         match integration_id with
         | None -> item.metadata_source <> Some "mcp"
         | Some id -> item.id = id)

(* integrationMembers: the row plus the ones listed under it, whose
   sign-ins and accounts its row offers. *)
let members item list =
  item
  :: List.filter
       (fun other -> List.assoc_opt other.id listed_under = Some item.id)
       list

(* connectMethods/connectChoices: env dropped, key methods last
   (stable), across all members for choices. *)
let connect_methods item = Auth_login.connect_methods (to_auth_login item)

type choice = { integration : integration; method_ : Auth_login.method_ }

let choices members =
  members
  |> List.concat_map (fun item ->
         List.map
           (fun method_ -> { integration = item; method_ })
           (connect_methods item))
  |> List.stable_sort (fun a b ->
         compare
           (match a.method_ with Auth_login.Key_method _ -> 1 | _ -> 0)
           (match b.method_ with Auth_login.Key_method _ -> 1 | _ -> 0))

(* --- the integration list dialog --- *)

let dialog_title = "Connect an integration"
let empty_text = "No integrations available"
let no_match_text = "No integrations found"
let sign_in_required = "Sign in required \xe2\x86\x92"
let environment_only = "Environment only"

type row = {
  title : string;
  value : string;
  search_text : string;
  description : string option;
  footer : string option;
  footer_warning : bool;
  category : string; (* "Popular" | "Services" *)
  disabled : bool;
  gutter_check : bool; (* green check when connected, no status *)
  action : [ `Manage | `Select_method ];
}

let row_of list item =
  let members = members item list in
  let choices = choices members in
  let credentials = List.concat_map credential_connections members in
  let connections = List.concat_map (fun m -> m.connections) members in
  let status =
    List.find_map
      (fun member ->
        match member.connections with
        | Auth_models.Credential_connection { status; _ } :: _
        | Auth_models.Env_connection { status; _ } :: _ ->
            (match status with
             | Some _ -> status
             | None -> member.experimental_status)
        | [] -> member.experimental_status)
      members
  in
  {
    title = item.name;
    value = item.id;
    search_text =
      String.concat " "
        (item.id
        :: List.concat_map
             (fun member -> [ member.id; member.name ])
             (match members with _ :: rest -> rest | [] -> []));
    description = (if choices = [] then Some environment_only else None);
    footer =
      (match status with
       | Some _ -> Some sign_in_required
       | None ->
           let summary = connection_summary connections in
           if summary = "" then None else Some summary);
    footer_warning = status <> None;
    category =
      (if List.mem_assoc item.id priority then "Popular" else "Services");
    disabled = choices = [] && credentials = [];
    gutter_check = connections <> [] && status = None;
    action = (if credentials <> [] then `Manage else `Select_method);
  }

let rows ?integration_id list =
  List.map (row_of list) (visible ?integration_id list)

let dialog ?integration_id ?theme ?color_enabled list =
  let options =
    List.map
      (fun row ->
        Tui_dialog.make_item ?description:row.description ?footer:row.footer
          ~category:row.category ~search_text:row.search_text
          ~disabled:row.disabled ~footer_warning:row.footer_warning
          ?gutter:(if row.gutter_check then Some "\xe2\x9c\x93" else None)
          ~value:row.value ~title:row.title ())
      (rows ?integration_id list)
  in
  Tui_dialog.create ?theme ?color_enabled ~kind:Tui_dialog.Commands
    ~title:dialog_title ~title_placeholder:"Search"
    ~empty_view:empty_text options

(* autoConnect: existing credentials open account management,
   otherwise straight to method selection. *)
let auto_connect_action list item =
  let members = members item list in
  if List.exists (fun m -> credential_connections m <> []) members then
    `Manage
  else `Select_method

(* --- manage connected accounts --- *)

let add_account_title = "Add account"
let connected_accounts_category = "Connected accounts"
let rename_title = "Rename account"
let rename_placeholder = "Account name"

(* keybind.ts dialog.integration.* *)
let rename_key = "ctrl+r"
let delete_key = "ctrl+d"
let copy_key = "tab"
let rename_action_title = "rename"
let delete_action_title ~new_designs =
  if new_designs then "remove account" else "delete"

type account = {
  member_id : string;
  credential_id : string;
  label : string;
  identity : string option;
  status : status option;
  active : bool;
}

(* Each member has its own active account: the first credential
   connection of each member. *)
let accounts members =
  List.concat_map
    (fun member ->
      credential_connections member
      |> List.mapi (fun index connection ->
             match connection with
             | Auth_models.Credential_connection
                 { id; label; status; identity; _ } ->
                 {
                   member_id = member.id;
                   credential_id = id;
                   label;
                   identity;
                   status;
                   active = index = 0;
                 }
             | Auth_models.Env_connection _ -> assert false))
    members

(* An identity has one sign-in: once signed in, adding another
   account is not offered. *)
let adding_account members choices =
  choices <> []
  && not
       (List.exists
          (fun account -> account.identity <> None)
          (accounts members))

let sorted_accounts members =
  List.stable_sort
    (fun a b ->
      match String.compare a.label b.label with
      | 0 -> String.compare a.credential_id b.credential_id
      | other -> other)
    (accounts members)

let confirm_delete_title ~delete_shortcut account =
  match account.identity with
  | Some identity ->
      Printf.sprintf "Press %s again to sign out of %s" delete_shortcut
        identity
  | None -> Printf.sprintf "Press %s again to confirm" delete_shortcut

type account_action =
  | Open_status_url of string
  | Reconnect of string (* member integration id *)
  | Activate of string (* credential id *)
  | Already_active

let account_select account =
  match account.status with
  | Some { url = Some url; _ } -> Open_status_url url
  | Some _ -> Reconnect account.member_id
  | None ->
      if account.active then Already_active
      else Activate account.credential_id

let rename_hidden ~selected ~identity =
  selected = "add" || identity <> None

let delete_hidden ~selected = selected = "add"

(* Rename trims and ignores an empty label. *)
let rename_label value =
  let label = String.trim value in
  if label = "" then None else Some label

(* Deleting the last account closes the dialog with a toast;
   otherwise the list stays. *)
let disconnected_toast ~integration_name ~identity =
  match identity with
  | Some identity -> Printf.sprintf "Signed out of %s everywhere" identity
  | None -> Printf.sprintf "Disconnected %s" integration_name

(* --- select / open method --- *)

(* selectMethod: a single choice opens directly. Method titles in
   the TUI are the method label, key methods defaulting to
   "API key" (the CLI prompt wording differs, see Auth_login). *)
let method_title = function
  | Auth_login.Key_method { label; _ } -> Option.value label ~default:"API key"
  | Auth_login.OAuth_method { label; _ }
  | Auth_login.Command_method { label; _ }
  | Auth_login.External_method { label; _ } ->
      label
  | Auth_login.Env_method _ -> "env"

let method_value = function
  | Auth_login.Key_method _ -> "key"
  | Auth_login.OAuth_method { id; _ }
  | Auth_login.Command_method { id; _ }
  | Auth_login.External_method { id; _ } ->
      id
  | Auth_login.Env_method _ -> "env"

let select_method_title integration_name =
  Printf.sprintf "Connect %s" integration_name

(* manageConnections DialogSelect: optional "Add account" first
   (no category), accounts sorted under "Connected accounts",
   active marker, sign-in footer, delete-confirm row in the
   destructive colors; rename/delete footer actions hide per the
   selected row. focusCurrent=false, preserveSelection. *)
let accounts_dialog ?theme ?color_enabled ~new_designs ?deleting
    ?selected members choices =
  let integration = List.hd members in
  let adding = adding_account members choices in
  let selected =
    Option.value selected
      ~default:
        (if adding then "add"
         else
           match sorted_accounts members with
           | account :: _ -> account.credential_id
           | [] -> "add")
  in
  let identity =
    match
      List.find_opt
        (fun account -> account.credential_id = selected)
        (accounts members)
    with
    | Some account -> account.identity
    | None -> None
  in
  let options =
    (if adding then
       [
         Tui_dialog.make_item ~value:"add" ~title:add_account_title ();
       ]
     else [])
    @ List.map
        (fun account ->
          let confirming = deleting = Some account.credential_id in
          let title =
            if confirming then
              confirm_delete_title ~delete_shortcut:delete_key account
            else account.label
          in
          let row_bg, row_fg =
            if confirming then
              match theme with
              | Some theme ->
                  ( Some theme.Tui_theme.background_action_destructive.focused,
                    Some theme.Tui_theme.text_action_destructive.focused )
              | None -> (None, None)
            else (None, None)
          in
          Tui_dialog.make_item ~category:connected_accounts_category
            ~current:account.active
            ?footer:
              (if account.status <> None then Some sign_in_required
               else None)
            ~footer_warning:(account.status <> None)
            ?row_bg ?row_fg ~value:account.credential_id ~title ())
        (sorted_accounts members)
  in
  let footer_actions =
    (if rename_hidden ~selected ~identity then []
     else [ (rename_action_title, rename_key) ])
    @
    if delete_hidden ~selected then []
    else [ (delete_action_title ~new_designs, delete_key) ]
  in
  Tui_dialog.create ?theme ?color_enabled ~kind:Tui_dialog.Commands
    ~title:integration.name ~title_placeholder:"Search"
    ~current:selected ~footer_actions options

(* selectMethod DialogSelect: filter only in the legacy design. *)
let method_dialog ?theme ?color_enabled ~new_designs integration choices =
  let title = select_method_title integration.name in
  let options =
    List.map
      (fun choice ->
        Tui_dialog.make_item
          ~value:(choice.integration.id ^ "\n" ^ method_value choice.method_)
          ~title:(method_title choice.method_) ())
      choices
  in
  Tui_dialog.create ?theme ?color_enabled ~kind:Tui_dialog.Commands ~title
    ~title_placeholder:"Search" ~render_filter:(not new_designs) options

type open_action =
  | Open_key of choice
  | Open_oauth of choice
  | Open_command of choice
  | Open_external of choice

let open_action choice =
  match choice.method_ with
  | Auth_login.Key_method _ -> Open_key choice
  | Auth_login.OAuth_method _ -> Open_oauth choice
  | Auth_login.Command_method _ -> Open_command choice
  | Auth_login.External_method _ -> Open_external choice
  | Auth_login.Env_method _ -> Open_key choice

(* --- key method --- *)

let key_placeholder = "API key"

let key_title integration = function
  | Auth_login.Key_method { label = Some label; _ } -> label
  | _ -> select_method_title integration.name

(* Empty key confirms do nothing. *)
let key_submit key = if key = "" then None else Some key

(* --- oauth / command / external attempts --- *)

let starting_authorization = "Starting authorization\xe2\x80\xa6"
let waiting_authorization = "Waiting for authorization\xe2\x80\xa6"
let authorization_expired = "Authorization expired"
let authentication_expired = "Authentication expired"
let starting_command = "Starting command\xe2\x80\xa6"
let waiting_command = "Waiting for command to finish\xe2\x80\xa6"
let connecting_external = "Connecting\xe2\x80\xa6"
let copied_to_clipboard = "Copied to clipboard"
let could_not_open_browser =
  "Could not open the browser. Copy the URL and continue manually."

let poll_interval_ms = 500

type attempt = {
  attempt_id : string;
  url : string;
  instructions : string;
  notice : string option;
  mode : [ `Auto | `Code ];
  paste : bool;
  expires_ms : int;
}

type attempt_status =
  | Pending of string option (* command output message *)
  | Complete
  | Failed of string
  | Expired

(* Poll outcome: pending reschedules after 500ms; complete connects;
   failed/expired toast and close. A not-found status error retries
   while the attempt has not expired (registration may be reloading),
   otherwise it toasts and closes; closing still cancels. *)
type poll_action =
  | Poll_again
  | Poll_connected
  | Poll_toast_close of string

let poll_step ~oauth = function
  | Pending _ -> Poll_again
  | Complete -> Poll_connected
  | Failed message -> Poll_toast_close message
  | Expired ->
      Poll_toast_close
        (if oauth then authorization_expired else authentication_expired)

let poll_error ~now_ms ~expires_ms ~not_found ~message =
  if not_found && now_ms < expires_ms then Poll_again
  else Poll_toast_close message

(* Device-flow codes such as "R283-GOUEO"; when present they are
   copied instead of the URL. OAUTH_CODE = /[A-Z0-9]{4}-[A-Z0-9]{4,5}/ *)
let oauth_code instructions =
  let len = String.length instructions in
  let is_code_char c =
    (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
  in
  let rec scan i =
    if i + 9 > len then None
    else if
      is_code_char instructions.[i]
      && is_code_char instructions.[i + 1]
      && is_code_char instructions.[i + 2]
      && is_code_char instructions.[i + 3]
      && instructions.[i + 4] = '-'
      && is_code_char instructions.[i + 5]
      && is_code_char instructions.[i + 6]
      && is_code_char instructions.[i + 7]
      && is_code_char instructions.[i + 8]
    then
      let tail =
        if i + 9 < len && is_code_char instructions.[i + 9] then 10 else 9
      in
      Some (String.sub instructions i tail)
    else scan (i + 1)
  in
  scan 0

let copy_value attempt =
  Option.value (oauth_code attempt.instructions) ~default:attempt.url

let copy_action_title attempt =
  if oauth_code attempt.instructions <> None then "copy code"
  else "copy link"

(* OAuthAuto keys when there is no paste prompt: open is return in
   the new designs, "o" in the legacy footer; copy is "c". *)
let open_key ~new_designs = if new_designs then "return" else "o"
let copy_shortcut = "c"

let code_placeholder = "Authorization code"
let paste_placeholder = "Redirect URL"

let paste_waiting_text =
  "Waiting for authorization\xe2\x80\xa6 Press enter to open the link. If \
   the browser can't reach this machine, paste the URL it was redirected \
   to."

(* Paste prompt: empty confirm opens the link instead. *)
let paste_submit value =
  if String.trim value = "" then `Open else `Complete value

let code_submit code = if code = "" then None else Some code

(* LinkRows: at most two rows, broken where a URL would wrap, the
   second truncated. Width is dialog medium minus insets. *)
let link_rows ~terminal_width url =
  let width =
    min (Tui_dialog.dialog_width Tui_dialog.Medium) (terminal_width - 2)
    - (Tui_dialog.dialog_inset * 2)
  in
  let width = max 1 width in
  if String.length url <= width then [ url ]
  else
    let head = String.sub url 0 width in
    let last_index char =
      let rec find i =
        if i < 0 then -1 else if head.[i] = char then i else find (i - 1)
      in
      find (width - 1)
    in
    let cut =
      max (last_index '/') (max (last_index '?') (last_index '&'))
    in
    let at = if cut > 0 && cut < width then cut + 1 else width in
    [
      String.sub url 0 at;
      Tui.truncate width (String.sub url at (String.length url - at));
    ]

(* --- form answers (dialog-integration formAnswer) --- *)

(* Fields are answered in order; inactive fields (when) are skipped,
   hidden non-external fields take their default, cancel aborts the
   whole method. Auth_login.field_active is the same when logic. *)
let form_plan fields answer =
  List.filter_map
    (fun (field : Auth_login.form_field) ->
      if not (Auth_login.field_active field answer) then None
      else if field.field_type <> "external" && field.hidden then
        Some (`Default field)
      else Some (`Ask field))
    fields

let boolean_options ~default =
  if default = Some (Json.Bool false) then [ ("No", false); ("Yes", true) ]
  else [ ("Yes", true); ("No", false) ]

(* util/form.ts formValidateValue, wording verbatim. The CLI form
   (Auth_login.validate_value) has its own messages; the TUI form
   fields validate with these. Pattern uses the JS RegExp syntax;
   the replica matches the common subset (literals, classes,
   anchors, quantifiers, alternation) through a small backtracker
   and reports an unparseable pattern the same way. *)
let form_pattern_match pattern value =
  (* Translate the JS pattern subset to a matcher over bytes:
     ^ $ . * + ? {n} {n,} {n,m} [...] [^...] (?:...) (...) | \d \w
     \s and escaped literals. Returns None for a pattern outside
     the subset (the caller reports Invalid pattern). *)
  let plen = String.length pattern in
  let vlen = String.length value in
  let pos = ref 0 in
  let fail = ref false in
  (* node: matcher list; each matcher is char -> bool, with
     quantifier bounds; groups/alternation flatten to a choice of
     sequences, so parse into (sequence list) alternatives. *)
  let rec parse_alt () =
    let first = parse_seq () in
    if !pos < plen && pattern.[!pos] = '|' then (
      incr pos;
      first :: parse_alt ())
    else [ first ]
  and parse_seq () =
    if !pos >= plen || pattern.[!pos] = '|' || pattern.[!pos] = ')' then []
    else
      let atom = parse_atom () in
      let lo, hi = parse_quantifier () in
      (atom, lo, hi) :: parse_seq ()
  and parse_quantifier () =
    if !pos >= plen then (1, 1)
    else
      match pattern.[!pos] with
      | '*' ->
          incr pos;
          if !pos < plen && pattern.[!pos] = '?' then incr pos;
          (0, max_int)
      | '+' ->
          incr pos;
          if !pos < plen && pattern.[!pos] = '?' then incr pos;
          (1, max_int)
      | '?' ->
          incr pos;
          if !pos < plen && pattern.[!pos] = '?' then incr pos;
          (0, 1)
      | '{' -> (
          let start = !pos in
          incr pos;
          let read_int () =
            let n = ref None in
            while
              !pos < plen && pattern.[!pos] >= '0' && pattern.[!pos] <= '9'
            do
              n :=
                Some
                  ((Option.value !n ~default:0 * 10)
                  + (Char.code pattern.[!pos] - Char.code '0'));
              incr pos
            done;
            !n
          in
          match read_int () with
          | Some lo when !pos < plen && pattern.[!pos] = '}' ->
              incr pos;
              (lo, lo)
          | Some lo when !pos < plen && pattern.[!pos] = ',' -> (
              incr pos;
              match read_int () with
              | hi when !pos < plen && pattern.[!pos] = '}' ->
                  incr pos;
                  (lo, Option.value hi ~default:max_int)
              | _ ->
                  pos := start;
                  (1, 1))
          | _ ->
              pos := start;
              (1, 1))
      | _ -> (1, 1)
  and parse_atom () =
    if !pos >= plen then (
      fail := true;
      `Char (fun _ -> false))
    else
      match pattern.[!pos] with
      | '^' ->
          incr pos;
          `Anchor_start
      | '$' ->
          incr pos;
          `Anchor_end
      | '.' ->
          incr pos;
          `Char (fun c -> c <> '\n')
      | '(' ->
          incr pos;
          if !pos + 1 < plen && pattern.[!pos] = '?' && pattern.[!pos + 1] = ':'
          then pos := !pos + 2
          else if !pos < plen && pattern.[!pos] = '?' then fail := true;
          let alternatives = parse_alt () in
          if !pos < plen && pattern.[!pos] = ')' then incr pos
          else fail := true;
          `Group alternatives
      | '[' ->
          incr pos;
          let negated =
            if !pos < plen && pattern.[!pos] = '^' then (
              incr pos;
              true)
            else false
          in
          let ranges = ref [] in
          let first = ref true in
          while
            !pos < plen && (pattern.[!pos] <> ']' || !first)
          do
            first := false;
            let lo = class_char () in
            if
              !pos + 1 < plen && pattern.[!pos] = '-'
              && pattern.[!pos + 1] <> ']'
            then (
              incr pos;
              let hi = class_char () in
              ranges := (lo, hi) :: !ranges)
            else ranges := (lo, lo) :: !ranges
          done;
          if !pos < plen && pattern.[!pos] = ']' then incr pos
          else fail := true;
          let ranges = !ranges in
          `Char
            (fun c ->
              let inside =
                List.exists (fun (lo, hi) -> c >= lo && c <= hi) ranges
              in
              if negated then not inside else inside)
      | '\\' ->
          incr pos;
          if !pos >= plen then (
            fail := true;
            `Char (fun _ -> false))
          else
            let c = pattern.[!pos] in
            incr pos;
            (match c with
             | 'd' -> `Char (fun c -> c >= '0' && c <= '9')
             | 'D' -> `Char (fun c -> not (c >= '0' && c <= '9'))
             | 'w' ->
                 `Char
                   (fun c ->
                     (c >= 'a' && c <= 'z')
                     || (c >= 'A' && c <= 'Z')
                     || (c >= '0' && c <= '9')
                     || c = '_')
             | 'W' ->
                 `Char
                   (fun c ->
                     not
                       ((c >= 'a' && c <= 'z')
                       || (c >= 'A' && c <= 'Z')
                       || (c >= '0' && c <= '9')
                       || c = '_'))
             | 's' ->
                 `Char
                   (fun c ->
                     c = ' ' || c = '\t' || c = '\n' || c = '\r'
                     || c = '\012')
             | 'S' ->
                 `Char
                   (fun c ->
                     not
                       (c = ' ' || c = '\t' || c = '\n' || c = '\r'
                       || c = '\012'))
             | 'n' -> `Char (fun c -> c = '\n')
             | 'r' -> `Char (fun c -> c = '\r')
             | 't' -> `Char (fun c -> c = '\t')
             | other -> `Char (fun c -> c = other))
      | c ->
          incr pos;
          `Char (fun x -> x = c)
  and class_char () =
    if !pos >= plen then (
      fail := true;
      '\000')
    else
      let c = pattern.[!pos] in
      incr pos;
      if c = '\\' && !pos < plen then (
        let escaped = pattern.[!pos] in
        incr pos;
        match escaped with 'n' -> '\n' | 'r' -> '\r' | 't' -> '\t' | x -> x)
      else c
  in
  let alternatives = parse_alt () in
  if !fail || !pos <> plen then None
  else
    (* Backtracking match of one alternative sequence against the
       value starting at [start]; JS RegExp.test is unanchored. *)
    let rec match_seq seq index k =
      match seq with
      | [] -> k index
      | (atom, lo, hi) :: rest ->
          let rec repeat count index =
            let can_more =
              count < hi
              &&
              match atom with
              | `Anchor_start -> index = 0 && count = 0
              | `Anchor_end -> index = vlen && count = 0
              | `Char test -> index < vlen && test value.[index]
              | `Group _ -> true
            in
            let step () =
              match atom with
              | `Anchor_start | `Anchor_end -> repeat (count + 1) index
              | `Char _ -> repeat (count + 1) (index + 1)
              | `Group alternatives ->
                  List.exists
                    (fun alt ->
                      match_seq alt index (fun next ->
                          next > index && repeat (count + 1) next))
                    alternatives
            in
            (count >= lo && match_seq rest index k)
            || (can_more && step ())
          in
          repeat 0 index
    in
    let rec search start =
      if start > vlen then false
      else if
        List.exists
          (fun alt -> match_seq alt start (fun _ -> true))
          alternatives
      then true
      else search (start + 1)
    in
    Some (search 0)

let form_valid_url value =
  (* validURL: new URL succeeds (any scheme with an authority or
     opaque part); the replica accepts scheme:rest with a non-empty
     rest and no whitespace. *)
  let len = String.length value in
  let rec scheme_end i =
    if i >= len then None
    else if value.[i] = ':' then Some i
    else if
      (value.[i] >= 'a' && value.[i] <= 'z')
      || (value.[i] >= 'A' && value.[i] <= 'Z')
      || (i > 0
          && ((value.[i] >= '0' && value.[i] <= '9')
             || value.[i] = '+' || value.[i] = '-' || value.[i] = '.'))
    then scheme_end (i + 1)
    else None
  in
  match scheme_end 0 with
  | Some index when index > 0 && index + 1 < len ->
      not
        (String.exists
           (fun c -> c = ' ' || c = '\t' || c = '\n')
           value)
  | _ -> false

let form_valid_date_time value =
  (* new Date(value) parses ISO-ish date-times; accept
     YYYY-MM-DD with an optional time part. *)
  String.length value >= 10
  && Auth_login.valid_date (String.sub value 0 10)
  && (String.length value = 10
     || value.[10] = 'T' || value.[10] = ' ')

let form_validate_value (field : Auth_login.form_field) value =
  match value with
  | None -> if field.required then Some "Answer required" else None
  | Some value ->
      if
        field.required
        && (value = Json.String ""
           || value = Json.Array [])
      then
        Some
          (if field.field_type = "multiselect" then
             "Select at least one option"
           else "Answer required")
      else
        (match field.field_type with
         | "string" -> (
             match value with
             | Json.String text ->
                 if
                   match field.min_length with
                   | Some min -> String.length text < min
                   | None -> false
                 then
                   Some
                     (Printf.sprintf "Must be at least %d characters"
                        (Option.get field.min_length))
                 else if
                   match field.max_length with
                   | Some max -> String.length text > max
                   | None -> false
                 then
                   Some
                     (Printf.sprintf "Must be at most %d characters"
                        (Option.get field.max_length))
                 else if
                   match field.pattern with
                   | Some pattern -> (
                       match form_pattern_match pattern text with
                       | Some true -> false
                       | Some false -> true
                       | None -> true)
                   | None -> false
                 then
                   let pattern = Option.get field.pattern in
                   Some
                     (match form_pattern_match pattern text with
                      | None -> "Invalid pattern: " ^ pattern
                      | _ -> "Must match pattern: " ^ pattern)
                 else if
                   field.format = Some "email"
                   && not (Auth_login.valid_email text)
                 then Some "Expected an email address"
                 else if
                   field.format = Some "uri" && not (form_valid_url text)
                 then Some "Expected a URL"
                 else if
                   field.format = Some "date"
                   && not (Auth_login.valid_date text)
                 then Some "Expected a date (YYYY-MM-DD)"
                 else if
                   field.format = Some "date-time"
                   && not (form_valid_date_time text)
                 then Some "Expected a date and time"
                 else if
                   field.options <> [] && not field.custom
                   && not
                        (List.exists
                           (fun (option, _) -> option = text)
                           field.options)
                 then Some "Select an available option"
                 else None
             | _ -> Some "Expected text")
         | "number" | "integer" -> (
             match Json.as_float value with
             | None -> Some "Expected a number"
             | Some number ->
                 if not (Float.is_finite number) then
                   Some "Expected a number"
                 else if
                   field.field_type = "integer"
                   && not (Float.is_integer number)
                 then Some "Expected an integer"
                 else if
                   match field.minimum with
                   | Some minimum -> number < minimum
                   | None -> false
                 then
                   Some
                     (Printf.sprintf "Must be at least %g"
                        (Option.get field.minimum))
                 else if
                   match field.maximum with
                   | Some maximum -> number > maximum
                   | None -> false
                 then
                   Some
                     (Printf.sprintf "Must be at most %g"
                        (Option.get field.maximum))
                 else None)
         | "boolean" -> (
             match value with
             | Json.Bool _ -> None
             | _ -> Some "Expected yes or no")
         | "multiselect" -> (
             match value with
             | Json.Array items ->
                 if
                   match field.min_items with
                   | Some min -> List.length items < min
                   | None -> false
                 then
                   Some
                     (Printf.sprintf "Select at least %d"
                        (Option.get field.min_items))
                 else if
                   match field.max_items with
                   | Some max -> List.length items > max
                   | None -> false
                 then
                   Some
                     (Printf.sprintf "Select at most %d"
                        (Option.get field.max_items))
                 else if
                   (not field.custom)
                   && List.exists
                        (fun item ->
                          not
                            (List.exists
                               (fun (option, _) ->
                                 Json.String option = item)
                               field.options))
                        items
                 then Some "Select only available options"
                 else None
             | _ -> Some "Expected selections")
         | _ -> None)

(* util/form.ts formInitialValues/formSelected: a field starts from
   its default — text prefilled, choice row selected (custom row
   when the default is not an option), multiselect pre-checked. *)
let form_text_initial (field : Auth_login.form_field) =
  match field.default with
  | Some (Json.String text) -> text
  | Some (Json.Number text) -> text
  | Some (Json.Bool value) -> string_of_bool value
  | _ -> ""

let form_custom_initial (field : Auth_login.form_field) =
  match field.default with
  | Some (Json.String text)
    when field.field_type = "string" && field.options <> []
         && field.custom
         && not (List.exists (fun (option, _) -> option = text) field.options) ->
      text
  | _ -> ""

let form_selected_initial (field : Auth_login.form_field) =
  if field.field_type = "boolean" then
    match field.default with
    | Some (Json.Bool value) ->
        let options = boolean_options ~default:field.default in
        let rec find index = function
          | [] -> 0
          | (_, option) :: _ when option = value -> index
          | _ :: rest -> find (index + 1) rest
        in
        find 0 options
    | _ -> 0
  else if field.field_type = "string" && field.options <> [] then
    match field.default with
    | Some (Json.String text) -> (
        let rec find index = function
          | [] -> None
          | (option, _) :: _ when option = text -> Some index
          | _ :: rest -> find (index + 1) rest
        in
        match find 0 field.options with
        | Some index -> index
        | None -> if field.custom then List.length field.options else 0)
    | _ -> 0
  else 0

let form_multi_initial (field : Auth_login.form_field) =
  match field.default with
  | Some (Json.Array items) ->
      List.filter_map
        (function Json.String text -> Some text | _ -> None)
        items
  | _ -> []

let skip_title = "Skip"
let type_your_own_title = "Type your own answer"
let continue_title = "Continue"
let open_link_title ~opened = if opened then "Open link again" else "Open link"
let i_finished_title = "I finished"
let opening_link = "Opening link\xe2\x80\xa6"

(* External field: "I finished" stays disabled until the link was
   opened successfully at least once. *)
let external_finished_enabled ~opened = opened

(* --- connected --- *)

(* connected(): invalidate + sync integration/model/provider, then
   toast who signed in; a connection nothing named is labeled after
   the integration, which the message already says. With onConnected
   the model picker follows (openAfterSignIn), else dialog closes. *)
let connected_toast ~integration_name ~before_ids ~updated =
  let added =
    match updated with
    | None -> None
    | Some item ->
        List.find_opt
          (function
            | Auth_models.Credential_connection { id; _ } ->
                not (List.mem id before_ids)
            | Auth_models.Env_connection _ -> false)
          (credential_connections item)
  in
  let who =
    match added with
    | Some (Auth_models.Credential_connection { label; _ })
      when not
             (String.length label >= String.length integration_name
             && String.sub label 0 (String.length integration_name)
                = integration_name) ->
        " as " ^ label
    | _ -> ""
  in
  Printf.sprintf "Connected %s%s" integration_name who

let connected_sync = [ "integration"; "model"; "provider" ]

(* util/connected-provider.ts: any integration connection, or a
   non-deprecated model from a known provider other than opencode.
   Drives provider.connect suggested = !connected. *)
let has_connected_provider ~integrations ~provider_ids ~models =
  List.exists (fun item -> item.connections <> []) integrations
  || List.exists
       (fun (provider_id, status) ->
         provider_id <> "opencode" && status <> "deprecated"
         && List.mem provider_id provider_ids)
       models

let connect_suggested ~integrations ~provider_ids ~models =
  not (has_connected_provider ~integrations ~provider_ids ~models)

(* --- OpenCode Console (plugin/provider/opencode.ts) --- *)

let console_default_server = "https://opencode.ai/console"
let console_client_id = "opencode-cli"
let console_method_id = "device"
let console_method_label = "OpenCode account"
let console_key_label = "API key (service account)"
let console_integration_id = "opencode"
let console_integration_name = "OpenCode"
let console_env = [ "OPENCODE_API_KEY" ]
let console_config_path = "/api/v2/config"
let console_poll_interval_ms = 5 * 60 * 1000
let console_poll_jitter_ms = 60 * 1000
let console_revoke_timeout_ms = 5000

let console_signed_out_message = "Reconnect OpenCode Console to continue"

let console_sso_message organization =
  Printf.sprintf "Sign in with SSO again to use %s"
    (Option.value organization
       ~default:"your OpenCode Console organization")

(* normalizeServer: http(s) only, origin + path without trailing
   slashes; error wording verbatim. *)
let normalize_server input =
  let fail message =
    Error (Printf.sprintf "Invalid OpenCode server URL: %s" message)
  in
  let scheme_end =
    let rec find i =
      if i + 2 >= String.length input then None
      else if String.sub input i 3 = "://" then Some i
      else find (i + 1)
    in
    find 0
  in
  match scheme_end with
  | None -> fail "Invalid URL"
  | Some index ->
      let scheme = String.sub input 0 index in
      if scheme <> "http" && scheme <> "https" then
        fail "expected HTTP(S)"
      else
        let rest =
          String.sub input (index + 3) (String.length input - index - 3)
        in
        let authority, path =
          match String.index_opt rest '/' with
          | Some slash ->
              ( String.sub rest 0 slash,
                String.sub rest slash (String.length rest - slash) )
          | None -> (rest, "")
        in
        if authority = "" then fail "Invalid URL"
        else
          let path =
            let len = ref (String.length path) in
            while !len > 0 && path.[!len - 1] = '/' do
              decr len
            done;
            String.sub path 0 !len
          in
          Ok (scheme ^ "://" ^ authority ^ path)

(* ConsoleAccess.server: metadata.server or default; the retired
   console.opencode.ai host maps onto the default server. *)
let console_server metadata =
  let server =
    match List.assoc_opt "server" metadata with
    | Some (Json.String value) -> value
    | _ -> console_default_server
  in
  let legacy = "https://console.opencode.ai" in
  if
    String.length server >= String.length legacy
    && String.sub server 0 (String.length legacy) = legacy
    && (String.length server = String.length legacy
       || server.[String.length legacy] = '/')
  then
    console_default_server
    ^ String.sub server (String.length legacy)
        (String.length server - String.length legacy)
  else server

(* ConsoleAccess.headers: bearer plus x-org-id when the sign-in
   chose an organization. *)
let console_headers ~access ~metadata =
  ("authorization", "Bearer " ^ access)
  ::
  (match List.assoc_opt "orgID" metadata with
   | Some (Json.String org_id) -> [ ("x-org-id", org_id) ]
   | _ -> [])

let console_device_code_request ~server =
  ( server ^ "/auth/device/code",
    Json.Object
      [
        ("client_id", Json.String console_client_id);
        ("supports_org_scope", Json.Bool true);
      ] )

let console_instructions user_code = "Enter code: " ^ user_code

(* Verification URL resolves against the server and must be http(s). *)
let console_verification_url ~server verification_uri_complete =
  let absolute =
    if
      String.length verification_uri_complete >= 7
      && (String.sub verification_uri_complete 0 7 = "http://"
         || (String.length verification_uri_complete >= 8
            && String.sub verification_uri_complete 0 8 = "https://"))
    then verification_uri_complete
    else server ^ "/" ^ verification_uri_complete
  in
  match normalize_server absolute with
  | Ok _ -> Ok absolute
  | Error _ ->
      Error
        (Printf.sprintf "Invalid device verification URL: %s"
           "expected HTTP(S)")

type device_poll =
  | Device_pending (* authorization_pending: same interval *)
  | Device_slow_down (* slow_down: interval + 5s *)
  | Device_failed of string
  | Device_token

let device_poll_step = function
  | `Token -> Device_token
  | `Error "authorization_pending" -> Device_pending
  | `Error "slow_down" -> Device_slow_down
  | `Error error ->
      Device_failed (Printf.sprintf "Device authorization failed: %s" error)

let device_next_interval_ms ~interval_ms = function
  | Device_slow_down -> interval_ms + 5000
  | _ -> interval_ms

let console_device_token_request ~server ~device_code =
  ( server ^ "/auth/device/token",
    Json.Object
      [
        ( "grant_type",
          Json.String "urn:ietf:params:oauth:grant-type:device_code" );
        ("device_code", Json.String device_code);
        ("client_id", Json.String console_client_id);
      ] )

let console_refresh_request ~server ~refresh =
  ( server ^ "/auth/device/token",
    Json.Object
      [
        ("grant_type", Json.String "refresh_token");
        ("refresh_token", Json.String refresh);
        ("client_id", Json.String console_client_id);
      ] )

let console_revoke_request ~server ~refresh =
  ( server ^ "/auth/oauth/revoke",
    [
      ("token", refresh);
      ("token_type_hint", "refresh_token");
      ("client_id", console_client_id);
    ] )

(* Org choice after device login: the token's org when scoped, else
   the first org by name then id; a scoped org that is missing is an
   error. No orgs at all means a personal sign-in. *)
let console_choose_org ~org_id orgs =
  match org_id with
  | Some id -> (
      match List.find_opt (fun (org_id, _) -> org_id = id) orgs with
      | Some org -> Ok (Some org)
      | None ->
          Error (Printf.sprintf "OpenCode organization not found: %s" id))
  | None ->
      let sorted =
        List.stable_sort
          (fun (a_id, a_name) (b_id, b_name) ->
            match String.compare a_name b_name with
            | 0 -> String.compare a_id b_id
            | other -> other)
          orgs
      in
      Ok (match sorted with [] -> None | org :: _ -> Some org)

let console_credential_metadata ~server ~account_id ~email ~org =
  [
    ("server", Json.String server);
    ("accountID", Json.String account_id);
    ("email", Json.String email);
  ]
  @
  match org with
  | None -> []
  | Some (org_id, org_name) ->
      [ ("orgID", Json.String org_id); ("orgName", Json.String org_name) ]

(* Account label is the org name when present. *)
let console_label metadata =
  match List.assoc_opt "orgName" metadata with
  | Some (Json.String name) -> Some name
  | _ -> None

(* Refresh keeps metadata, updating org only when the token carries
   one; the org name survives when the org is unchanged. *)
let console_refresh_metadata ~metadata ~org_id =
  match org_id with
  | None -> metadata
  | Some org_id ->
      let org_name =
        match
          ( List.assoc_opt "orgID" metadata,
            List.assoc_opt "orgName" metadata )
        with
        | Some (Json.String current), Some (Json.String name)
          when current = org_id ->
            name
        | _ -> org_id
      in
      List.filter
        (fun (key, _) -> key <> "orgID" && key <> "orgName")
        metadata
      @ [ ("orgID", Json.String org_id); ("orgName", Json.String org_name) ]

let console_config_url ~server = server ^ console_config_path
let console_user_url ~server = server ^ "/api/user"
let console_orgs_url ~server = server ^ "/api/orgs"
let console_lists_header = "x-opencode-instructions-skills"

(* --- third-party registrations --- *)

(* google-ai-plan.ts / chatgpt.ts / claude-agent/integration.ts *)
let google_ai_plan_id = "google-ai-plan"
let google_ai_plan_name = "Google AI Ultra plan"
let google_ai_plan_method_id = "google"
let google_ai_plan_label = "Sign in with Google (AI Ultra)"
let google_integration_name = "Gemini API key"
let google_key_label = "Gemini API key"
let chatgpt_method_id = "chatgpt-token-sharing"
let chatgpt_label = "Sign in with ChatGPT"
let claude_agent_name = "Claude Agent"
let claude_agent_method_id = "claude-login"
let claude_agent_label = "Claude Agent"

(* The built-in integration list the dialog starts from before
   catalog/config/MCP integrations join: OpenCode Console first,
   then the provider plugins, with the plan/ChatGPT/Claude Agent
   registrations that Provider_plugins does not carry. Names for
   catalog providers come from the catalog at runtime; here the id
   is the fallback name. *)

(* OAuth method forms (github-copilot.ts / gitlab.ts /
   snowflake-cortex.ts / litellm.ts registration form fields). *)
let oauth_form integration_id method_id =
  match (integration_id, method_id) with
  | "github-copilot", "device" ->
      Some
        [
          Auth_login.form_field ~required:true
            ~title:"Select GitHub deployment type"
            ~options:
              [ ("github.com", "GitHub.com"); ("enterprise", "GitHub Enterprise") ]
            ~key:"deploymentType" "string";
          Auth_login.form_field ~required:true
            ~title:"Enter your GitHub Enterprise URL or domain"
            ~when_:[ ("deploymentType", "eq", Json.String "enterprise") ]
            ~key:"enterpriseUrl" "string";
        ]
  | "gitlab", "pkce" ->
      Some
        [
          Auth_login.form_field ~title:"GitLab instance URL"
            ~description:
              "Leave the default to use gitlab.com, or enter your                self-managed GitLab URL."
            ~default:(Json.String "https://gitlab.com")
            ~key:"instanceUrl" "string";
        ]
  | "snowflake-cortex", ("browser" | "key") ->
      Some
        [
          Auth_login.form_field ~required:true ~title:"Snowflake account"
            ~key:"account" "string";
          Auth_login.form_field ~title:"Snowflake role (optional)" ~key:"role"
            "string";
        ]
  | "litellm", "browser" ->
      Some
        [
          Auth_login.form_field ~required:true ~title:"LiteLLM proxy URL"
            ~key:"baseURL" "string";
        ]
  | _ -> None

let builtin_integrations ~connections_of =
  let console =
    integration ~id:console_integration_id ~name:console_integration_name
      ~methods:
        [
          Auth_login.OAuth_method
            {
              id = console_method_id;
              label = console_method_label;
              form =
                Some
                  [
                    Auth_login.form_field ~hidden:true
                      ~default:(Json.String console_default_server)
                      ~format:"uri" ~key:"server" "string";
                  ];
            };
          Auth_login.Key_method
            { label = Some console_key_label; form = None };
          Auth_login.Env_method { names = console_env };
        ]
      ~connections:(connections_of console_integration_id) ()
  in
  let google_ai_plan =
    integration ~id:google_ai_plan_id ~name:google_ai_plan_name
      ~methods:
        [
          Auth_login.OAuth_method
            {
              id = google_ai_plan_method_id;
              label = google_ai_plan_label;
              form = None;
            };
        ]
      ~connections:(connections_of google_ai_plan_id) ()
  in
  let from_plugins =
    List.map
      (fun (plugin : Provider_plugins.plugin) ->
        let methods =
          List.map
            (fun (method_ : Provider_plugins.auth_method) ->
              match method_.kind with
              | Provider_plugins.Env ->
                  Auth_login.Env_method { names = method_.env_names }
              | Provider_plugins.Key ->
                  Auth_login.Key_method
                    {
                      label = method_.label;
                      form =
                        (match method_.form with
                         | [] -> oauth_form plugin.integration_id "key"
                         | fields ->
                             Some
                               (List.map
                                  (fun (field : Provider_plugins.form_field) ->
                                    Auth_login.form_field ~title:field.title
                                      ~required:field.required ~key:field.key
                                      "string")
                                  fields));
                    }
              | Provider_plugins.Oauth ->
                  Auth_login.OAuth_method
                    {
                      id = Option.value method_.method_id ~default:"browser";
                      label = Option.value method_.label ~default:"";
                      form =
                        oauth_form plugin.integration_id
                          (Option.value method_.method_id ~default:"browser");
                    }
              | Provider_plugins.External ->
                  Auth_login.External_method
                    {
                      id = Option.value method_.method_id ~default:"";
                      label = Option.value method_.label ~default:"";
                      form = None;
                    })
            plugin.methods
        in
        integration ~id:plugin.integration_id ~name:plugin.integration_id
          ~methods
          ~connections:(connections_of plugin.integration_id) ())
      Provider_plugins.all
  in
  console :: google_ai_plan :: from_plugins
