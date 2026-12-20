(* OCaml oracle for session_deep differential: real lib modules
   (json/message/session/project_id/session_deep) plus scripted
   stubs for sqlite_store/snapshot/tool_edit/session_store/
   session_execution. Output format mirrors
   session_deep_harness.sla line for line. *)

let hp s = print_endline s
let hlabel label = hp ("== " ^ label)

(* ---------- filesystem fixture ---------- *)

let rec mkdir_p dir =
  if dir <> "" && dir <> "/" && not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    Unix.mkdir dir 0o755
  end

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let setup_fs () =
  ignore (Unix.system "rm -rf /tmp/sddeep");
  let dirs =
    [
      "/tmp/sddeep/work";
      "/tmp/sddeep/proj/.git";
      "/tmp/sddeep/proj/sub/deep";
      "/tmp/sddeep/plain/sub";
      "/tmp/sddeep/cached/.git";
      "/tmp/sddeep/scp/.git";
      "/tmp/sddeep/sshurl/.git";
      "/tmp/sddeep/wt";
      "/tmp/sddeep/realgit";
      "/tmp/sddeep/badgit";
      "/tmp/sddeep/nogit/inner";
    ]
  in
  List.iter mkdir_p dirs;
  write_file "/tmp/sddeep/file1" "x";
  write_file "/tmp/sddeep/wt/.git" "gitdir: ../realgit\n";
  write_file "/tmp/sddeep/badgit/.git" "nonsense\n";
  write_file "/tmp/sddeep/proj/.git/config"
    "[core]\n\trepositoryformatversion = 0\n[remote \"origin\"]\n\turl = https://github.com/Owner/Repo.git\n\tfetch = +refs/heads/*:refs/remotes/origin/*\n";
  write_file "/tmp/sddeep/cached/.git/config"
    "[core]\n\trepositoryformatversion = 0\n";
  write_file "/tmp/sddeep/scp/.git/config"
    "[remote \"origin\"]\n\turl = git@github.com:foo/bar.git\n";
  write_file "/tmp/sddeep/sshurl/.git/config"
    "[remote \"origin\"]\n\turl = ssh://git@example.com:2222/x/y.git\n";
  write_file "/tmp/sddeep/realgit/config"
    "[remote \"origin\"]\n\turl = git@gitlab.com:grp/proj.git\n";
  write_file "/tmp/sddeep/cached/.git/opencode" "cached-id-123\n";
  Unix.chdir "/tmp/sddeep/work"

(* ---------- scripted world ---------- *)

let db = Sqlite_store.create ()
let snap = Snapshot.create ()
let store = Session_store.create_store ()
let forget_log : string list ref = ref []
let cancel_log : string list ref = ref []
let form_log : string list ref = ref []
let hook_raise = ref false

let () =
  Session_deep.repl_forget_hook :=
    (fun id -> forget_log := !forget_log @ [ id ]);
  Session_deep.repl_cancel_hook :=
    (fun id -> cancel_log := !cancel_log @ [ id ]);
  Session_deep.set_form_event_hook (fun event ->
      let desc =
        match event with
        | Session_deep.Form_created e -> "created " ^ e.form_id
        | Session_deep.Form_replied (e, answer) ->
            "replied " ^ e.form_id ^ " answer="
            ^ Json.to_string (Json.Object answer)
        | Session_deep.Form_cancelled e -> "cancelled " ^ e.form_id
      in
      if !hook_raise then begin
        form_log := !form_log @ [ "hook-raise " ^ desc ];
        raise (Failure "hook")
      end
      else form_log := !form_log @ [ desc ])

(* ---------- quoting / scalar renders ---------- *)

let hq s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '"' then Buffer.add_string buf "\\\""
      else if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code < 32 || code >= 127 then
        Buffer.add_string buf (Printf.sprintf "\\%03d" code)
      else Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let hoptq = function Some s -> hq s | None -> "-"
let hoptraw = function Some s -> s | None -> "-"
let hnt64 v = if v < 500000L then Int64.to_string v else "NOW"
let hnt v = if v < 500000 then string_of_int v else "NOW"
let hoptnt64 = function Some v -> hnt64 v | None -> "-"
let boolstr v = if v then "true" else "false"
let optbits = function
  | None -> "-"
  | Some f -> Printf.sprintf "%Lx" (Int64.bits_of_float f)

let hex16 f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

(* ---------- generated-id symbolization ---------- *)

let gen_ids : string list ref = ref []
let gen_syms : string list ref = ref []

let is_gen26 s at =
  String.length s = at + 26
  &&
  let ok = ref true in
  for i = 0 to 25 do
    let c = s.[at + i] in
    let digit = c >= '0' && c <= '9' in
    if i < 12 then begin
      if not (digit || (c >= 'a' && c <= 'f')) then ok := false
    end
    else if
      not (digit || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z'))
    then ok := false
  done;
  !ok

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let symbol id cls =
  let rec find ids syms =
    match (ids, syms) with
    | [], _ -> None
    | x :: _, y :: _ when x = id -> Some y
    | _ :: xs, _ :: ys -> find xs ys
    | _ -> None
  in
  match find !gen_ids !gen_syms with
  | Some sym -> sym
  | None ->
      let count =
        List.fold_left
          (fun acc sym -> if starts_with sym cls then acc + 1 else acc)
          0 !gen_syms
      in
      let sym = cls ^ string_of_int (count + 1) in
      gen_ids := !gen_ids @ [ id ];
      gen_syms := !gen_syms @ [ sym ];
      sym

let all_digits s =
  s <> ""
  && String.for_all (fun c -> c >= '0' && c <= '9') s

let reg id =
  if starts_with id "ses_" && is_gen26 id 4 then symbol id "SES"
  else if starts_with id "frm_" && is_gen26 id 4 then symbol id "FRM"
  else if starts_with id "msg_" && is_gen26 id 4 then symbol id "MSG"
  else
    match String.rindex_opt id '_' with
    | Some us when us > 0 ->
        let prefix = String.sub id 0 us in
        let suffix =
          String.sub id (us + 1) (String.length id - us - 1)
        in
        if
          starts_with prefix "msg_" && is_gen26 prefix 4
          && all_digits suffix
        then symbol prefix "MSG" ^ "_" ^ suffix
        else id
    | _ -> id

let replace_all line from to_ =
  if from = "" then line
  else
    let n = String.length line and m = String.length from in
    let buf = Buffer.create n in
    let rec go i =
      if i < n then begin
        if i + m <= n && String.sub line i m = from then begin
          Buffer.add_string buf to_;
          go (i + m)
        end
        else begin
          Buffer.add_char buf line.[i];
          go (i + 1)
        end
      end
    in
    go 0;
    Buffer.contents buf

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let norm_scan line =
  let n = String.length line in
  let buf = Buffer.create n in
  let rec go i =
    if i < n then begin
      let replaced = ref false in
      if i + 30 <= n then begin
        let pfx = String.sub line i 4 in
        if pfx = "ses_" || pfx = "msg_" || pfx = "frm_" then begin
          let candidate = String.sub line i 30 in
          if is_gen26 candidate 4 then begin
            Buffer.add_string buf (reg candidate);
            replaced := true;
            go (i + 30)
          end
        end
      end;
      if not !replaced then begin
        Buffer.add_char buf line.[i];
        go (i + 1)
      end
    end
  in
  go 0;
  Buffer.contents buf

let norm_created line =
  let needle = "\"created\":" in
  let n = String.length line and m = String.length needle in
  let buf = Buffer.create n in
  let rec go i =
    if i < n then begin
      if i + m <= n && String.sub line i m = needle then begin
        Buffer.add_string buf needle;
        let rec digits j value count =
          if j < n && line.[j] >= '0' && line.[j] <= '9' then
            digits (j + 1) ((value * 10) + (Char.code line.[j] - 48))
              (count + 1)
          else (j, value, count)
        in
        let j, value, count = digits (i + m) 0 0 in
        if count > 0 && value >= 500000 then Buffer.add_string buf "NOW"
        else if count > 0 then Buffer.add_string buf (string_of_int value);
        go j
      end
      else begin
        Buffer.add_char buf line.[i];
        go (i + 1)
      end
    end
  in
  go 0;
  Buffer.contents buf

let norm_line line =
  let scanned = norm_created (norm_scan line) in
  let rec go ids syms acc =
    match (ids, syms) with
    | [], _ -> acc
    | id :: ids', sym :: syms' ->
        let acc = replace_all acc id sym in
        let acc = replace_all acc (hex_encode id) (hex_encode sym) in
        go ids' syms' acc
    | _ -> acc
  in
  go !gen_ids !gen_syms scanned

(* ---------- Message.json / aux renders ---------- *)

let rec mjson (j : Message.json) =
  match j with
  | Message.Null -> "null"
  | Message.Bool v -> boolstr v
  | Message.Int v -> string_of_int v
  | Message.Float v -> "f" ^ hex16 v
  | Message.String v -> hq v
  | Message.Array items ->
      "[" ^ String.concat "," (List.map mjson items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> hq k ^ ":" ^ mjson v) fields)
      ^ "}"

let mjsons items =
  "[" ^ String.concat "," (List.map mjson items) ^ "]"

let model_render (m : Message.model_ref) =
  m.id ^ "/" ^ m.providerID ^ "/" ^ hoptraw m.variant

let optmfields = function
  | None -> "-"
  | Some fields -> mjson (Message.Object fields)

let tokens_render (t : Message.tokens) =
  String.concat "/"
    [
      Printf.sprintf "%Lx" (Int64.bits_of_float t.input);
      Printf.sprintf "%Lx" (Int64.bits_of_float t.output);
      Printf.sprintf "%Lx" (Int64.bits_of_float t.reasoning);
      Printf.sprintf "%Lx" (Int64.bits_of_float t.cache_read);
      Printf.sprintf "%Lx" (Int64.bits_of_float t.cache_write);
    ]

let opttokens = function None -> "-" | Some t -> tokens_render t

let cdesc content =
  match content with
  | [] -> "-"
  | _ ->
      String.concat ";"
        (List.map
           (function
             | Message.Text t ->
                 "text:" ^ hq t.text ^ ":nat=" ^ optmfields t.native
             | Message.Reasoning r ->
                 "reas:" ^ hq r.text ^ ":nat=" ^ optmfields r.native
                 ^ ":tc=" ^ hoptnt64 r.time_created ^ ":td="
                 ^ hoptnt64 r.time_completed
             | Message.Compaction_part p ->
                 "cpart:" ^ p.provider ^ ":" ^ hoptraw p.id ^ ":"
                 ^ hoptraw p.encrypted ^ ":" ^ hoptq p.text
             | Message.Tool t ->
                 "tool:" ^ t.id ^ ":" ^ t.name ^ ":exec="
                 ^ (match t.executed with
                    | Some v -> boolstr v
                    | None -> "-")
                 ^ ":nat=" ^ optmfields t.native ^ ":state="
                 ^ Message.tool_state_status t.state ^ ":tc="
                 ^ hnt64 t.time_created ^ ":tr="
                 ^ hoptnt64 t.time_ran ^ ":td="
                 ^ hoptnt64 t.time_completed)
           content)

let aux_of_message (message : Message.t) =
  match message with
  | Message.Assistant m ->
      "finish=" ^ hoptraw m.finish ^ " cred=" ^ hoptraw m.credentialID
      ^ " content=" ^ cdesc m.content ^ " cost=" ^ optbits m.cost
      ^ " tokens=" ^ opttokens m.tokens ^ " err="
      ^ (match m.error with
         | Some e -> e.Message.type_
         | None -> "-")
      ^ " retry="
      ^ (match m.retry with
         | Some r -> string_of_int r.Message.attempt
         | None -> "-")
  | Message.AgentSelected m -> "prev=" ^ hoptraw m.previous
  | Message.ModelSelected m ->
      "prev="
      ^ (match m.previous with
         | Some prev -> model_render prev
         | None -> "-")
  | Message.Idle m ->
      "outcome=" ^ m.outcome ^ " err="
      ^ (match m.error with
         | Some e -> e.Message.type_
         | None -> "-")
  | Message.Compaction m ->
      let status =
        match m.status with
        | Message.Compaction_running r -> "running:" ^ hq r.summary
        | Message.Compaction_completed c ->
            "completed:model="
            ^ (match c.model with
               | Some model -> model_render model
               | None -> "-")
            ^ " cred=" ^ hoptraw c.credentialID ^ " native="
            ^ (match c.native_messages with
               | Some items -> mjsons items
               | None -> "-")
            ^ " extra=" ^ mjson (Message.Object c.native_extra)
            ^ " summary=" ^ hq c.summary ^ " cost=" ^ optbits c.cost
            ^ " tokens=" ^ opttokens c.tokens
        | Message.Compaction_failed f ->
            "failed:err=" ^ f.error.Message.type_ ^ " cost="
            ^ optbits f.cost ^ " tokens=" ^ opttokens f.tokens
      in
      "reason=" ^ m.reason ^ " status=" ^ status
  | Message.LocationSwitched m ->
      "dir=" ^ hq m.location.directory ^ " ws="
      ^ hoptraw m.location.workspaceID ^ " proj=" ^ hoptraw m.projectID
      ^ " sub=" ^ hoptraw m.subpath ^ " prev="
      ^ (match m.previous with
         | None -> "-"
         | Some (loc, proj, sub) ->
             "(" ^ hq loc.directory ^ "," ^ hoptraw loc.workspaceID
             ^ "," ^ hoptraw proj ^ "," ^ hoptraw sub ^ ")")
  | Message.Skill m -> "skill=" ^ hq m.skill ^ " name=" ^ hq m.name
  | Message.Shell m ->
      "shellID=" ^ hq m.shellID ^ " cmd=" ^ hq m.command ^ " status="
      ^ m.status ^ " exit=" ^ optbits m.exit ^ " out="
      ^ (match m.output with
         | None -> "-"
         | Some o ->
             "out=" ^ hq o.output ^ " cursor=" ^ string_of_int o.cursor
             ^ " size=" ^ string_of_int o.size ^ " trunc="
             ^ boolstr o.truncated)
      ^ " completed=" ^ hoptnt64 m.time_completed
  | Message.User _ | Message.System _ | Message.Synthetic _ -> ""

let msg_text (message : Message.t) =
  match message with
  | Message.User m -> m.text
  | Message.System m -> m.text
  | Message.Synthetic m -> m.text
  | Message.Skill m -> m.text
  | _ -> ""

let msg_desc (message : Message.t) =
  match message with
  | Message.System m -> m.description
  | Message.Synthetic m -> m.description
  | _ -> None

let msg_agent (message : Message.t) =
  match message with
  | Message.Assistant m -> m.agent
  | Message.AgentSelected m -> m.agent
  | _ -> ""

let opt_mjsons = function Some items -> mjsons items | None -> "-"

let msg_line (message : Message.t) =
  let base = Message.base_of message in
  let out = "msg id=" ^ reg base.id in
  let out = out ^ " kind=" ^ Message.type_name message in
  let out = out ^ " tc=" ^ hnt64 base.time_created in
  let out =
    out ^ " meta="
    ^ (match base.metadata with
       | Some fields -> mjson (Message.Object fields)
       | None -> "-")
  in
  let out = out ^ " text=" ^ hq (msg_text message) in
  let out = out ^ " desc=" ^ hoptq (msg_desc message) in
  let files, agents, skills =
    match message with
    | Message.User m -> (m.files, m.agents, m.skills)
    | _ -> (None, None, None)
  in
  let out = out ^ " files=" ^ opt_mjsons files in
  let out = out ^ " agents=" ^ opt_mjsons agents in
  let out = out ^ " skills=" ^ opt_mjsons skills in
  let out = out ^ " agent=" ^ hq (msg_agent message) in
  let out =
    out ^ " model="
    ^ (match message with
       | Message.Assistant m -> model_render m.model
       | Message.ModelSelected m -> model_render m.model
       | _ -> "-")
  in
  let out =
    out ^ " completed="
    ^ (match message with
       | Message.Assistant m -> hoptnt64 m.time_completed
       | _ -> "-")
  in
  let out =
    out ^ " snap="
    ^ (match message with
       | Message.Assistant { snapshot = Some s; _ } ->
           "start=" ^ hoptraw s.start ^ " end=" ^ hoptraw s.end_
           ^ " files="
           ^ (match s.files with
              | Some files -> "[" ^ String.concat "," files ^ "]"
              | None -> "-")
       | _ -> "-")
  in
  out ^ " aux=" ^ hq (aux_of_message message)

let session_dump (session : Session.t) =
  let out = "sess id=" ^ reg session.id in
  let out =
    out ^ " parent="
    ^ (match session.parentID with
       | Some p -> reg p
       | None -> "-")
  in
  let out =
    out ^ " fork="
    ^ (match session.fork with
       | Some f ->
           reg f.sessionID ^ ":" ^ f.boundary_type ^ ":"
           ^ reg f.boundary_messageID
       | None -> "-")
  in
  let out = out ^ " proj=" ^ hq session.projectID in
  let out = out ^ " agent=" ^ hoptq session.agent in
  let out =
    out ^ " model="
    ^ (match session.model with
       | Some m -> model_render m
       | None -> "-")
  in
  let out = out ^ " title=" ^ hoptq session.title in
  let out =
    out ^ " loc=" ^ hq session.location.directory ^ "/"
    ^ hoptraw session.location.workspaceID
  in
  let out = out ^ " sub=" ^ hoptq session.subpath in
  let out =
    out ^ " meta="
    ^ (match session.metadata with
       | Some fields -> hq (Json.to_string (Json.Object fields))
       | None -> "-")
  in
  let out =
    out ^ " perm="
    ^ (match session.permissions with
       | Some j -> hq (Json.to_string j)
       | None -> "-")
  in
  let out =
    out ^ " revert="
    ^ (match session.revert with
       | Some r ->
           "mid=" ^ r.messageID ^ " part=" ^ hoptraw r.partID
           ^ " snap=" ^ hoptraw r.snapshot ^ " files="
           ^ (match r.files with
              | Some files -> hq (Json.to_string (Json.Array files))
              | None -> "-")
       | None -> "-")
  in
  let out = out ^ " tc=" ^ hnt64 session.time_created in
  let out = out ^ " tu=" ^ hnt64 session.time_updated in
  let out =
    out ^ " tuge=" ^ boolstr (session.time_updated >= session.time_created)
  in
  let out = out ^ " n=" ^ string_of_int (Session.count session) in
  hp out;
  List.iter
    (fun message -> hp ("  " ^ msg_line message))
    (Session.history session)

let flush () =
  List.iter (fun line -> ignore (norm_scan line)) !(db.seed_log);
  List.iter (fun line -> hp ("exec " ^ norm_line line)) !(db.exec_log);
  db.exec_log := [];
  List.iter (fun line -> hp ("query " ^ norm_line line)) !(db.query_log);
  db.query_log := [];
  List.iter (fun line -> hp ("seed " ^ norm_line line)) !(db.seed_log);
  db.seed_log := [];
  List.iter (fun line -> hp ("snaprestore " ^ line)) !(snap.restore_log);
  snap.restore_log := [];
  List.iter (fun line -> hp ("snapdiff " ^ line)) !(snap.diff_log);
  snap.diff_log := [];
  List.iter (fun id -> hp ("forget " ^ reg id)) !forget_log;
  forget_log := [];
  List.iter (fun id -> hp ("cancel " ^ reg id)) !cancel_log;
  cancel_log := [];
  List.iter (fun line -> hp ("formev " ^ norm_line line)) !form_log;
  form_log := []

let sort_key id =
  let rec find ids syms =
    match (ids, syms) with
    | [], _ -> None
    | x :: _, y :: _ when x = id -> Some y
    | _ :: xs, _ :: ys -> find xs ys
    | _ -> None
  in
  match find !gen_ids !gen_syms with
  | Some sym ->
      let prefix =
        if starts_with id "ses_" then "ses_"
        else if starts_with id "msg_" then "msg_"
        else "frm_"
      in
      let num =
        let rec strip i =
          if i < String.length sym && sym.[i] >= 'A' && sym.[i] <= 'Z'
          then strip (i + 1)
          else i
        in
        let at = strip 0 in
        int_of_string (String.sub sym at (String.length sym - at))
      in
      prefix ^ Printf.sprintf "%06d" num
  | None -> id

let sorted_keys tbl =
  Hashtbl.fold (fun key _ acc -> key :: acc) tbl []
  |> List.sort (fun a b -> String.compare (sort_key a) (sort_key b))

let state_dump (state : Session_deep.state) =
  hp
    ("state next_seq=" ^ string_of_int !(state.next_seq) ^ " db="
   ^ boolstr (Session_deep.db_of state <> None)
   ^ " snap="
   ^ boolstr (Session_deep.snapshot_of state <> None));
  hp ("inbox n=" ^ string_of_int (List.length !(state.inbox)));
  List.iter
    (fun (item : Session_deep.inbox_item) ->
      hp
        ("item id=" ^ reg item.id ^ " sess=" ^ reg item.session_id
       ^ " kind=" ^ item.kind ^ " deliv=" ^ item.delivery ^ " tc="
       ^ hnt64 item.time_created ^ " after="
       ^ string_of_int item.admitted_after ^ " seq="
       ^ string_of_int item.enqueued_seq ^ " wake="
       ^ boolstr item.wake_on_restart ^ " payload="
       ^ hq (Json.to_string item.payload)
       ^ " json="
       ^ hq (norm_line (Json.to_string (Session_deep.inbox_item_json item)))))
    !(state.inbox);
  List.iter
    (fun sid ->
      let loc = Hashtbl.find state.locations sid in
      hp
        ("loc " ^ reg sid ^ " dir=" ^ hq loc.directory ^ " ws="
       ^ hoptraw loc.workspace_id ^ " proj=" ^ hq loc.project_id
       ^ " sub=" ^ hoptq loc.subpath))
    (sorted_keys state.locations);
  List.iter
    (fun sid ->
      let parent, boundary_type, boundary_id =
        Hashtbl.find state.forks sid
      in
      hp
        ("forkrec " ^ reg sid ^ " parent=" ^ reg parent ^ " type="
       ^ boundary_type ^ " mid=" ^ reg boundary_id))
    (sorted_keys state.forks);
  List.iter
    (fun sid ->
      let revert = Hashtbl.find state.reverts sid in
      hp
        ("revertrec " ^ reg sid ^ " "
       ^ hq (Json.to_string (Session_deep.revert_json revert))))
    (sorted_keys state.reverts);
  hp
    ("active ["
   ^ String.concat "," (Session_deep.active_sessions state)
   ^ "]")

(* ---------- builders ---------- *)

let js s = Json.String s
let jn raw = Json.Number raw
let jb v = Json.Bool v
let jobj fields = Json.Object fields
let jarr items = Json.Array items

let mbase id tc : Message.base =
  { Message.id = id; metadata = None; time_created = Int64.of_int tc }

let muser id tc text : Message.t =
  Message.User
    { base = mbase id tc; text; files = None; agents = None; skills = None }

let model1 : Message.model_ref =
  { Message.id = "m1"; providerID = "p1"; variant = None }

let masst id tc completed content finish credential cost tokens : Message.t =
  Message.Assistant
    {
      base = mbase id tc;
      agent = "build";
      model = model1;
      credentialID = credential;
      content;
      snapshot = None;
      finish;
      rawFinish = None;
      native = None;
      cost;
      tokens;
      error = None;
      retry = None;
      time_first_token = None;
      time_streamed = None;
      time_completed =
        (if completed >= 0 then Some (Int64.of_int completed) else None);
    }

let masst_snap id tc completed start files : Message.t =
  match masst id tc completed [] (Some "stop") None None None with
  | Message.Assistant m ->
      Message.Assistant
        {
          m with
          snapshot =
            Some
              {
                Message.start = Some start;
                end_ = None;
                files = Some files;
              };
        }
  | other -> other

let msynth id tc text : Message.t =
  Message.Synthetic { base = mbase id tc; text; description = None }

let msys id tc text : Message.t =
  Message.System { base = mbase id tc; text; description = None }

let make_session id title agent model project loc_dir loc_ws subpath =
  let session =
    Session.create ?agent ?model ~projectID:project ?title
      ~location:{ Session.directory = loc_dir; workspaceID = loc_ws }
      ?subpath ~time_created:1000L ~time_updated:1000L id
  in
  ignore (Session_store.put store session);
  session

let simple_session id title =
  make_session id (Some title) (Some "build")
    (Some
       { Message.id = "m1"; providerID = "p1"; variant = Some "v1" })
    "proj1" "/tmp/sddeep/proj" None None

let inbox_idx state id =
  let rec go i = function
    | [] -> -1
    | (item : Session_deep.inbox_item) :: rest ->
        if item.id = id then i else go (i + 1) rest
  in
  go 0 !(state.Session_deep.inbox)

let form_idx state id =
  let rec go i = function
    | [] -> -1
    | x :: rest -> if x = id then i else go (i + 1) rest
  in
  go 0 !(state.Session_deep.form_order)

let print_fork_title title =
  let result =
    try
      match Session_deep.fork_title title with
      | Some value -> hq value
      | None -> "-"
    with Failure _ -> "raised"
  in
  hp ("ftitle " ^ hoptq title ^ " -> " ^ result)

let print_mjson_case label payload =
  hp
    ("mjson " ^ label ^ " = "
   ^ mjson (Session_deep.message_json_of_json payload))

(* ---------- form field builders (matrix / when) ---------- *)

let opt_a = jobj [ ("value", js "red"); ("label", js "Red") ]
let opt_b = jobj [ ("value", js "blue"); ("label", js "Blue") ]
let opts = jarr [ opt_a; opt_b ]

let fm =
  [ jobj [ ("key", js "s"); ("type", js "string"); ("required", jb true) ] ]

let fm2 =
  [
    jobj
      [
        ("key", js "s");
        ("type", js "string");
        ("minLength", jn "3");
        ("maxLength", jn "5");
      ];
  ]

let fm3 =
  [ jobj [ ("key", js "s"); ("type", js "string"); ("minLength", js "3") ] ]

let fm4 =
  [ jobj [ ("key", js "s"); ("type", js "string"); ("pattern", js "^a+$") ] ]

let fm5 =
  [ jobj [ ("key", js "s"); ("type", js "string"); ("pattern", js "[") ] ]

let fm6 =
  [ jobj [ ("key", js "s"); ("type", js "string"); ("pattern", js "^b$") ] ]

let fm7 =
  [
    jobj
      [ ("key", js "s"); ("type", js "string"); ("pattern", js "\\d+") ];
  ]

let fm8 =
  [ jobj [ ("key", js "s"); ("type", js "string"); ("format", js "email") ] ]

let fm9 =
  [ jobj [ ("key", js "s"); ("type", js "string"); ("format", js "uri") ] ]

let fm10 =
  [ jobj [ ("key", js "s"); ("type", js "string"); ("format", js "date") ] ]

let fm11 =
  [
    jobj
      [ ("key", js "s"); ("type", js "string"); ("format", js "date-time") ];
  ]

let fm12 =
  [ jobj [ ("key", js "s"); ("type", js "string"); ("options", opts) ] ]

let fm13 =
  [
    jobj
      [
        ("key", js "s");
        ("type", js "string");
        ("options", opts);
        ("custom", jb true);
      ];
  ]

let fm14 =
  [
    jobj
      [
        ("key", js "n");
        ("type", js "number");
        ("minimum", jn "2");
        ("maximum", jn "10");
      ];
  ]

let fm15 = [ jobj [ ("key", js "n"); ("type", js "integer") ] ]
let fm16 = [ jobj [ ("key", js "b"); ("type", js "boolean") ] ]

let fm17 =
  [
    jobj
      [
        ("key", js "m");
        ("type", js "multiselect");
        ("required", jb true);
        ("minItems", jn "2");
        ("maxItems", jn "3");
        ("options", opts);
      ];
  ]

let fm18 = [ jobj [ ("key", js "m"); ("type", js "multiselect") ] ]
let fm19 = [ jobj [ ("key", js "x"); ("type", js "weird") ] ]
let fm20 = [ jobj [ ("key", js "x") ] ]

let detail_field when_json =
  jobj
    [
      ("key", js "detail");
      ("type", js "string");
      ("required", jb true);
      ("when", jarr [ when_json ]);
    ]

let fw =
  [
    jobj [ ("key", js "mode"); ("type", js "string") ];
    detail_field (jobj [ ("key", js "mode"); ("value", js "full") ]);
  ]

let fw2 =
  [
    jobj [ ("key", js "mode"); ("type", js "string") ];
    detail_field
      (jobj
         [ ("key", js "mode"); ("op", js "ne"); ("value", js "full") ]);
  ]

let fw3 =
  [
    jobj
      [
        ("key", js "tags");
        ("type", js "multiselect");
        ("options", opts);
      ];
    detail_field (jobj [ ("key", js "tags"); ("value", js "red") ]);
  ]

let fw4 =
  [
    jobj [ ("key", js "n"); ("type", js "number") ];
    detail_field (jobj [ ("key", js "n"); ("value", jn "1.0") ]);
  ]

let fw5 =
  [
    jobj [ ("key", js "mode"); ("type", js "string") ];
    detail_field (jobj [ ("key", js "mode"); ("op", js "ne") ]);
  ]

let fw6 =
  [
    jobj [ ("key", js "mode"); ("type", js "string") ];
    detail_field
      (jobj
         [ ("key", js "mode"); ("op", js "neq"); ("value", js "full") ]);
  ]

let fw7 =
  [
    jobj [ ("key", js "ext"); ("type", js "external") ];
    jobj [ ("key", js "note"); ("type", js "string") ];
  ]

let settle_tag_detail = function
  | Ok () -> (0, "")
  | Error Session_deep.Form_not_found -> (1, "")
  | Error Session_deep.Form_already_settled -> (2, "")
  | Error (Session_deep.Form_invalid_answer msg) -> (3, msg)

let form_case state form_id fields label answer =
  ignore
    (Session_deep.form_create state ~id:(Some form_id) ~session_id:"sA"
       ~title:"t" ~metadata:None ~fields);
  let tag, detail =
    settle_tag_detail
      (Session_deep.form_reply state ~id:form_id ~answer)
  in
  hp ("case " ^ label ^ " tag=" ^ string_of_int tag ^ " detail=" ^ hq detail)

let form_case_reply state form_id label answer =
  let tag, detail =
    settle_tag_detail
      (Session_deep.form_reply state ~id:form_id ~answer)
  in
  hp ("case " ^ label ^ " tag=" ^ string_of_int tag ^ " detail=" ^ hq detail)

(* ---------- main ---------- *)

let () =
  setup_fs ();
  hlabel "fork_title";
  List.iter print_fork_title
    [
      None;
      Some "hello";
      Some "";
      Some "x (fork #1)";
      Some "x (fork #9)";
      Some "x (fork #007)";
      Some "x (fork #)";
      Some "x (fork #a)";
      Some "x (fork #1) y";
      Some "(fork #2)";
      Some "a (fork #1) (fork #2)";
      Some "x (fork #12";
      Some "x (fork #12))";
      Some "x (fork #4611686018427387903)";
      Some "x (fork #4611686018427387904)";
      Some "x (fork #99999999999999999999)";
      Some "fork #1";
      Some "x (fork #0)";
    ];
  hlabel "mjson";
  print_mjson_case "n0" (jn "0");
  print_mjson_case "nneg0" (jn "-0");
  print_mjson_case "nunder" (jn "1_000");
  print_mjson_case "nhex" (jn "0x10");
  print_mjson_case "noct" (jn "0o17");
  print_mjson_case "nbig" (jn "9007199254740993");
  print_mjson_case "nhuge" (jn "99999999999999999999");
  print_mjson_case "nmaxp1" (jn "4611686018427387904");
  print_mjson_case "nmin" (jn "-4611686018427387904");
  print_mjson_case "nexp" (jn "1.5e3");
  print_mjson_case "ninf" (jn "1e999");
  print_mjson_case "nabc" (jn "abc");
  print_mjson_case "ndot" (jn "1.");
  print_mjson_case "nlead" (jn ".5");
  print_mjson_case "nspace" (jn " 1");
  print_mjson_case "nword" (jn "inf");
  print_mjson_case "nhexf" (jn "0x1p4");
  print_mjson_case "nnan" (jn "nan");
  print_mjson_case "nested"
    (jobj
       [
         ("a", jarr [ jn "2.5"; jb true ]);
         ("b", jobj [ ("c", Json.Null) ]);
       ]);
  print_mjson_case "str" (js "hi");
  hlabel "inbox_basic";
  let st1 = Session_deep.make_state () in
  let sA = simple_session "sA" "alpha" in
  ignore (Session.add_message sA (muser "mA1" 1100 "first"));
  ignore
    (Session.add_message sA
       (masst "mA2" 1200 1300
          [ Message.Text { text = "reply"; native = None } ]
          (Some "stop") None None None));
  let sB = simple_session "sB" "beta" in
  ignore (Session.add_message sB (muser "mB1" 1100 "bee"));
  let admit_at_print state label time_created session_id id kind payload
      delivery admitted_after =
    let item =
      Session_deep.admit_at state ~time_created:(Int64.of_int time_created)
        ~session_id ~id ~kind ~payload ~delivery ~admitted_after
    in
    hp ("admit " ^ label ^ " idx=" ^ string_of_int (inbox_idx state item.id))
  in
  admit_at_print st1 "i1" 2000 "sA" "i1" "user"
    (jobj [ ("text", js "hello") ]) "queue" 2;
  admit_at_print st1 "dup i1" 2100 "sB" "i1" "user"
    (jobj [ ("text", js "other") ]) "steer" 0;
  admit_at_print st1 "i2" 2200 "sA" "i2" "synthetic"
    (jobj [ ("text", js "note"); ("description", js "d1") ]) "steer" 2;
  let i3_item =
    Session_deep.admit ~wake_on_restart:true st1 ~session_id:"sA" ~id:"i3"
      ~kind:"user"
      ~payload:(jobj [ ("text", js "now item") ])
      ~delivery:"queue" ~admitted_after:2
  in
  hp ("admit i3 idx=" ^ string_of_int (inbox_idx st1 i3_item.id));
  admit_at_print st1 "i4" 2300 "sA" "i4" "compaction" (jobj []) "steer" 2;
  admit_at_print st1 "i5" 2400 "sB" "i5" "move"
    (jobj
       [
         ( "location",
           jobj [ ("directory", js "/tmp/sddeep/plain") ] );
       ])
    "queue" 1;
  state_dump st1;
  let change_print label session_id inbox_id delivery =
    let ok =
      match
        Session_deep.change_delivery st1 ~session_id ~inbox_id ~delivery
      with
      | Ok () -> true
      | Error () -> false
    in
    hp (label ^ boolstr ok)
  in
  change_print "change i1 steer=" "sA" "i1" "steer";
  change_print "change i1 steer again=" "sA" "i1" "steer";
  change_print "change i1 other sess=" "sB" "i1" "queue";
  change_print "change missing=" "sA" "nope" "queue";
  change_print "change i1 queue=" "sA" "i1" "queue";
  Session_deep.set_wake_on_restart st1 ~session_id:"sA" ~id:"i2";
  Session_deep.set_wake_on_restart st1 ~session_id:"sA" ~id:"i1";
  Session_deep.set_wake_on_restart st1 ~session_id:"sB" ~id:"i2";
  Session_deep.set_wake_on_restart st1 ~session_id:"sA" ~id:"nope";
  state_dump st1;
  Session_deep.cancel_inbox st1 ~session_id:"sB" ~inbox_id:"i3";
  Session_deep.cancel_inbox st1 ~session_id:"sA" ~inbox_id:"i3";
  Session_deep.cancel_inbox st1 ~session_id:"sA" ~inbox_id:"nope";
  state_dump st1;
  hlabel "inbox_promote";
  let promote_print label state session reach =
    let promoted =
      match reach with
      | `Steer -> Session_deep.promote_inbox state session
      | `Input -> Session_deep.promote_inbox ~reach:`Input state session
    in
    hp (label ^ string_of_int promoted)
  in
  promote_print "promote steer=" st1 sA `Steer;
  session_dump sA;
  state_dump st1;
  promote_print "promote steer2=" st1 sA `Steer;
  promote_print "promote input=" st1 sA `Input;
  session_dump sA;
  state_dump st1;
  promote_print "promote input2=" st1 sA `Input;
  session_dump sA;
  let meta_payload =
    jobj
      [
        ("text", js "with meta");
        ( "metadata",
          jobj [ ("n", jn "1_5"); ("f", jn "2.5"); ("s", jn "abc") ] );
        ("files", jarr [ js "f1"; jn "3" ]);
      ]
  in
  admit_at_print st1 "i6" 3000 "sA" "i6" "user" meta_payload "steer" 4;
  admit_at_print st1 "i7" 3100 "sA" "i7" "user"
    (jobj [ ("text", js "empty arrays"); ("files", jarr []) ]) "steer" 4;
  admit_at_print st1 "i8" 3200 "sA" "i8" "user"
    (jobj [ ("other", js "no text") ]) "steer" 4;
  admit_at_print st1 "i9" 3300 "sA" "i9" "synthetic"
    (jobj [ ("text", jn "42"); ("description", js "x") ]) "steer" 4;
  ignore (Session.add_message sA (muser "i6" 2900 "preexisting"));
  promote_print "promote batch=" st1 sA `Steer;
  session_dump sA;
  state_dump st1;
  admit_at_print st1 "i10" 3400 "sA" "i10" "user"
    (jobj
       [
         ("text", js "agents skills");
         ("agents", jarr [ jobj [ ("id", js "ag1") ] ]);
         ("skills", jarr [ js "sk1" ]);
       ])
    "queue" 5;
  admit_at_print st1 "i11" 3500 "sA" "i11" "user"
    (jobj [ ("text", js "second queue") ]) "queue" 5;
  promote_print "promote one queue=" st1 sA `Input;
  session_dump sA;
  state_dump st1;
  flush ();
  hlabel "attach_db";
  let st2 = Session_deep.make_state () in
  admit_at_print st2 "pre1" 4000 "sA" "pre1" "user"
    (jobj [ ("text", js "pre") ]) "queue" 0;
  let c v = Some v in
  db.inbox_rows :=
    [
      [
        c "db1"; c "sA"; c "user"; c "{\"text\":\"from db\"}"; c "steer";
        c "2"; c "5000"; c "1";
      ];
      [
        c "db2"; c "sB"; c "synthetic"; c "{bad json"; c "queue"; c "7";
        c "oops"; c "0";
      ];
      [ c "pre1"; c "sA"; c "user"; c "{}"; c "queue"; c "9"; c "6000"; c "1" ];
      [ None; c "sA"; c "user"; c "{}"; c "queue"; c "3"; c "6000"; c "1" ];
      [ c "short"; c "sA"; c "user"; c "{}"; c "queue"; c "4"; c "6000" ];
      [
        c "db3"; c "sA"; c "user"; c "{\"text\":\"seq bad\"}"; c "queue";
        c "zz"; c "7000"; None;
      ];
    ];
  db.v2_rows :=
    [
      [
        c "sA"; c "projA"; c "/tmp/sddeep/proj"; c "ws1"; c "sub";
        c "sParent"; c "{\"type\":\"before\",\"messageID\":\"mA1\"}";
        c "{\"messageID\":\"mA2\",\"snapshot\":\"snapA\",\"files\":[{\"file\":\"a.txt\"}]}";
      ];
      [
        c "sB"; c "projB"; c "/tmp/sddeep/plain"; None; None; c "sX";
        c "{bad"; c "{\"snapshot\":\"s1\"}";
      ];
      [
        c "sC"; c "projC"; c "/tmp/sddeep/cached"; None; None; None; None;
        c "{\"messageID\":\"mC1\",\"files\":\"nope\",\"snapshot\":42}";
      ];
      [ c "sD"; None; c "/tmp/sddeep/plain"; None; None; None; None; None ];
    ];
  Session_deep.attach_db st2 db;
  state_dump st2;
  flush ();
  promote_print "promote db steer=" st2 sA `Steer;
  session_dump sA;
  state_dump st2;
  flush ();
  let st3 = Session_deep.make_state () in
  db.inbox_error := true;
  Session_deep.attach_db st3 db;
  state_dump st3;
  flush ();
  db.inbox_error := false;
  db.v2_error := true;
  let st4 = Session_deep.make_state () in
  Session_deep.attach_db st4 db;
  state_dump st4;
  flush ();
  db.v2_error := false;
  hlabel "persist_db";
  admit_at_print st2 "p1" 8000 "sA" "p1" "synthetic"
    (jobj [ ("text", js "persist me") ]) "queue" 3;
  flush ();
  hp
    ("change p1="
    ^ boolstr
        (match
           Session_deep.change_delivery st2 ~session_id:"sA" ~inbox_id:"p1"
             ~delivery:"steer"
         with
         | Ok () -> true
         | Error () -> false));
  flush ();
  Session_deep.set_wake_on_restart st2 ~session_id:"sA" ~id:"p1";
  flush ();
  Session_deep.cancel_inbox st2 ~session_id:"sA" ~inbox_id:"p1";
  flush ();
  let loc_plain_ws9 : Session_deep.location =
    {
      directory = "/tmp/sddeep/plain";
      workspace_id = Some "ws9";
      project_id = "projZ";
      subpath = None;
    }
  in
  Session_deep.set_location st2 "sA" loc_plain_ws9;
  Session_deep.persist_location st2 "sA" loc_plain_ws9;
  flush ();
  admit_at_print st2 "mv1" 8100 "sB" "mv1" "move"
    (jobj
       [
         ( "location",
           jobj [ ("directory", js "/tmp/sddeep/proj/sub") ] );
       ])
    "queue" 1;
  flush ();
  let loc2 : Session_deep.location =
    {
      directory = "/tmp/sddeep/proj/sub";
      workspace_id = None;
      project_id = "projA";
      subpath = Some "sub";
    }
  in
  Session_deep.apply_move st2 ~session_id:"sB" loc2;
  state_dump st2;
  flush ();
  hp
    ("move_payload="
    ^ hq (Json.to_string (Session_deep.move_payload loc2)));
  hp
    ("move_payload2="
    ^ hq
        (Json.to_string
           (Session_deep.move_payload
              {
                Session_deep.directory = "/x";
                workspace_id = Some "ws";
                project_id = "p";
                subpath = None;
              })));
  hlabel "repl";
  db.repl_rows :=
    [
      ("src1", 3, "5");
      ("src2", 3, "9");
      ("src3", 3, "zz");
      ("src4", 2, "");
      ("src5", 0, "");
      ("src6", 3, "-1");
    ];
  let repl_fork_print source target through =
    Session_deep.repl_fork db ~source_id:source ~target_id:target
      ~through_seq:through;
    flush ()
  in
  repl_fork_print "src1" "tgt1" None;
  repl_fork_print "src1" "tgt1" (Some 5);
  repl_fork_print "src2" "tgt2" (Some 5);
  repl_fork_print "src3" "tgt3" (Some 5);
  repl_fork_print "src4" "tgt4" (Some 5);
  repl_fork_print "src5" "tgt5" (Some 5);
  repl_fork_print "src1" "src1" (Some 5);
  repl_fork_print "src6" "tgt6" (Some (-1));
  repl_fork_print "missing" "tgt7" (Some 5);
  let repl_release_print session_id seq =
    Session_deep.repl_release_from_sql db ~session_id ~seq;
    flush ()
  in
  repl_release_print "src1" 5;
  repl_release_print "src1" 6;
  repl_release_print "src2" 9;
  repl_release_print "src3" 0
;
  hlabel "fork_basic";
  let st5 = Session_deep.make_state () in
  let sF =
    make_session "sF" (Some "fork me") (Some "agentX")
      (Some
         { Message.id = "mm"; providerID = "pp"; variant = None })
      "projF" "/tmp/sddeep/proj" (Some "wsF") (Some "subF")
  in
  sF.metadata <- Some [ ("k", js "v") ];
  sF.permissions <- Some (jobj [ ("allow", jb true) ]);
  ignore (Session.add_message sF (muser "f1" 1100 "one"));
  ignore
    (Session.add_message sF
       (masst "f2" 1200 (-1)
          [ Message.Text { text = "draft"; native = None } ]
          None None None None));
  ignore
    (Session.add_message sF
       (masst "f3" 1300 1400
          [
            Message.Text { text = "done"; native = None };
            Message.Reasoning
              {
                text = "think";
                native = None;
                time_created = Some 1250L;
                time_completed = Some 1350L;
              };
          ]
          (Some "stop") (Some "c1") (Some 1.0)
          (Some
             {
               Message.input = 2.0;
               output = 3.0;
               reasoning = 0.0;
               cache_read = 0.0;
               cache_write = 0.0;
             })));
  ignore (Session.add_message sF (msynth "f4" 1500 "synth note"));
  ignore (Session.add_message sF (muser "f5" 1600 "five"));
  session_dump sF;
  let defloc : Session_deep.location =
    {
      directory = "/tmp/sddeep/plain";
      workspace_id = None;
      project_id = "projDefault";
      subpath = Some "dsub";
    }
  in
  let fork_call state session_id before =
    try
      match
        Session_deep.fork state store ~session_id ~before
          ~default_location:defloc
      with
      | Ok forked -> (0, Some forked, "")
      | Error `Session_not_found -> (1, None, "")
      | Error (`Fork (Session_deep.Fork_message_not_found mid)) ->
          (2, None, mid)
      | Error (`Fork Session_deep.Fork_empty) -> (3, None, "")
    with Failure _ -> (4, None, "")
  in
  let tag, fr1, _ = fork_call st5 "sF" None in
  hp ("fork through tag=" ^ string_of_int tag);
  let fr1 = Option.get fr1 in
  session_dump fr1;
  state_dump st5;
  flush ();
  let tag, fr2, _ = fork_call st5 "sF" (Some "f3") in
  hp ("fork before f3 tag=" ^ string_of_int tag);
  session_dump (Option.get fr2);
  state_dump st5;
  let tag, fr3, _ = fork_call st5 "sF" (Some "f1") in
  hp ("fork before f1 tag=" ^ string_of_int tag);
  session_dump (Option.get fr3);
  let tag, _, detail = fork_call st5 "sF" (Some "nope") in
  hp ("fork missing tag=" ^ string_of_int tag ^ " detail=" ^ detail);
  let tag, _, _ = fork_call st5 "ghost" None in
  hp ("fork ghost tag=" ^ string_of_int tag);
  let sE = simple_session "sE" "empty" in
  let tag, _, _ = fork_call st5 "sE" None in
  hp ("fork empty tag=" ^ string_of_int tag);
  let sU = simple_session "sU" "unsettled only" in
  ignore
    (Session.add_message sU (masst "u1" 1100 (-1) [] None None None None));
  let tag, fr7, _ = fork_call st5 "sU" None in
  hp ("fork unsettled tag=" ^ string_of_int tag);
  session_dump (Option.get fr7);
  let tag, fr8, _ = fork_call st5 fr1.id None in
  hp ("fork of fork tag=" ^ string_of_int tag);
  session_dump (Option.get fr8);
  Session_deep.set_location st5 "sF"
    {
      Session_deep.directory = "/tmp/sddeep/cached";
      workspace_id = Some "wsLoc";
      project_id = "projLoc";
      subpath = Some "lsub";
    };
  let tag, fr9, _ = fork_call st5 "sF" (Some "f5") in
  hp ("fork loc override tag=" ^ string_of_int tag);
  session_dump (Option.get fr9);
  state_dump st5;
  let sBig =
    make_session "sBig"
      (Some "big (fork #99999999999999999999)")
      None None "projB" "/tmp/sddeep/plain" None None
  in
  ignore (Session.add_message sBig (muser "b1" 1100 "x"));
  let tag, _, _ = fork_call st5 "sBig" None in
  hp ("fork raised tag=" ^ string_of_int tag);
  state_dump st5;
  flush ();
  hlabel "fork_db";
  let st6 = Session_deep.make_state () in
  db.inbox_rows := [];
  db.v2_rows := [];
  Session_deep.attach_db st6 db;
  flush ();
  db.seq_rows := [ ("sF", "f1", 10); ("sF", "f3", 30); ("sF", "f5", 50) ];
  db.repl_rows := !(db.repl_rows) @ [ ("sF", 3, "2") ];
  let tag, fr11, _ = fork_call st6 "sF" (Some "f5") in
  hp ("fork db tag=" ^ string_of_int tag);
  session_dump (Option.get fr11);
  state_dump st6;
  flush ();
  let tag, fr12, _ = fork_call st6 "sU" None in
  hp ("fork db unsettled tag=" ^ string_of_int tag);
  session_dump (Option.get fr12);
  flush ();
  db.repl_rows := !(db.repl_rows) @ [ ("sU", 3, "-1") ];
  let tag, _, _ = fork_call st6 "sU" None in
  hp ("fork db unsettled2 tag=" ^ string_of_int tag);
  flush ();
  hlabel "move";
  hp
    ("expand ~ ="
    ^ hq (Session_deep.expand_home "/home/tester" "~"));
  hp
    ("expand ~/x ="
    ^ hq (Session_deep.expand_home "/home/tester" "~/x/y"));
  hp
    ("expand ~x ="
    ^ hq (Session_deep.expand_home "/home/tester" "~x"));
  hp
    ("expand plain ="
    ^ hq (Session_deep.expand_home "/home/tester" "/abs"));
  hp ("norm rel =" ^ hq (Session_deep.normalize_path "a/b/../c"));
  hp ("norm dots =" ^ hq (Session_deep.normalize_path "/a/./b//c/"));
  hp ("norm rootup =" ^ hq (Session_deep.normalize_path "/../../x"));
  hp ("norm empty =" ^ hq (Session_deep.normalize_path ""));
  hp ("norm dot =" ^ hq (Session_deep.normalize_path "."));
  hp
    ("subpath proj ="
    ^ hq (Session_deep.subpath_of_directory "/tmp/sddeep/proj"));
  hp
    ("subpath deep ="
    ^ hq (Session_deep.subpath_of_directory "/tmp/sddeep/proj/sub/deep"));
  hp
    ("subpath plain ="
    ^ hq (Session_deep.subpath_of_directory "/tmp/sddeep/plain/sub"));
  hp
    ("subpath wt ="
    ^ hq (Session_deep.subpath_of_directory "/tmp/sddeep/wt"));
  let resolve session_directory input =
    Session_deep.resolve_destination ~session_directory
      ~home:"/tmp/sddeep" input
  in
  let mv1 = resolve "/tmp/sddeep/work" "/tmp/sddeep/proj/sub/deep" in
  (match mv1 with
   | Ok loc ->
       hp
         ("move deep ok=true loc="
         ^ hq (Json.to_string (Session_deep.move_payload loc)));
       hp ("move deep proj=" ^ loc.project_id)
   | Error _ -> hp "move deep ok=false");
  let mv2 = resolve "/tmp/sddeep/work" "  ../proj  " in
  (match mv2 with
   | Ok loc ->
       hp ("move rel ok=true dir=" ^ loc.directory);
       hp ("move rel sub=" ^ hoptq loc.subpath)
   | Error _ -> hp "move rel ok=false");
  let mv3 = resolve "/tmp/sddeep/work" "~/plain/sub" in
  (match mv3 with
   | Ok loc ->
       hp ("move home ok=true dir=" ^ loc.directory);
       hp ("move home proj=" ^ loc.project_id);
       hp ("move home sub=" ^ hoptq loc.subpath)
   | Error _ -> hp "move home ok=false");
  let move_error_print label result =
    match result with
    | Ok _ -> hp (label ^ " ok=true")
    | Error (Session_deep.Destination_not_found dir) ->
        hp (label ^ " ok=false tag=1 dir=" ^ dir)
    | Error (Session_deep.Destination_not_directory dir) ->
        hp (label ^ " ok=false tag=2 dir=" ^ dir)
  in
  move_error_print "move missing" (resolve "/tmp/sddeep/work" "/tmp/sddeep/nope");
  move_error_print "move file" (resolve "/tmp/sddeep/work" "/tmp/sddeep/file1");
  let move_proj label session_directory input =
    match resolve session_directory input with
    | Ok loc -> hp (label ^ loc.project_id); loc
    | Error _ ->
        hp (label ^ "error");
        defloc
  in
  let _ = move_proj "move cached ok=true proj=" "/tmp/sddeep/work" "/tmp/sddeep/cached" in
  let _ = move_proj "move scp proj=" "/tmp/sddeep/work" "/tmp/sddeep/scp" in
  let _ = move_proj "move sshurl proj=" "/tmp/sddeep/work" "/tmp/sddeep/sshurl" in
  let _ = move_proj "move wt proj=" "/tmp/sddeep/work" "/tmp/sddeep/wt" in
  let _ = move_proj "move badgit proj=" "/tmp/sddeep/work" "/tmp/sddeep/badgit" in
  let mv11 = resolve "/tmp/sddeep/proj/sub" ".." in
  (match mv11 with
   | Ok loc ->
       hp ("move dotdot ok=true dir=" ^ loc.directory);
       hp ("move dotdot sub=" ^ hoptq loc.subpath)
   | Error _ -> hp "move dotdot ok=false");
  let mv12 = resolve "/tmp/sddeep/work" "~" in
  (match mv12 with
   | Ok loc ->
       hp ("move tilde ok=true dir=" ^ loc.directory);
       hp ("move tilde proj=" ^ loc.project_id)
   | Error _ -> hp "move tilde ok=false");
  let mv13 = resolve "/tmp/sddeep/work" "/tmp/sddeep/nogit/inner" in
  (match mv13 with
   | Ok loc ->
       hp ("move nogit proj=" ^ loc.project_id);
       hp ("move nogit sub=" ^ hoptq loc.subpath)
   | Error _ -> hp "move nogit ok=false");
  hlabel "revert_nosnap";
  let st7 = Session_deep.make_state () in
  let sR = simple_session "sR" "revertable" in
  ignore (Session.add_message sR (muser "r1" 1100 "one"));
  ignore
    (Session.add_message sR
       (masst_snap "r2" 1200 1250 "treeA" [ "a.txt"; "b.txt" ]));
  ignore
    (Session.add_message sR
       (masst_snap "r3" 1300 1350 "treeB" [ "b.txt"; "c.txt" ]));
  ignore (Session.add_message sR (muser "r4" 1400 "four"));
  let stage_print ?(revert_line = true) label state session_id message_id
      files =
    match
      Session_deep.stage_revert state store ~session_id ~message_id ~files ()
    with
    | Ok revert ->
        hp (label ^ " tag=0");
        if revert_line then
          hp
            (label ^ " revert="
            ^ hq (Json.to_string (Session_deep.revert_json revert)));
        Some revert
    | Error Session_deep.Revert_busy ->
        hp (label ^ " tag=1");
        None
    | Error (Session_deep.Revert_message_not_found detail) ->
        hp (label ^ " tag=2 detail=" ^ detail);
        None
  in
  let _ = stage_print "stage nosnap" st7 "sR" "r1" true in
  session_dump sR;
  state_dump st7;
  flush ();
  let _ = stage_print "stage missing" st7 "sR" "nope" true in
  let _ = stage_print "stage ghost" st7 "ghost" "r1" true in
  Session_deep.mark_active st7 "sR" true;
  let _ = stage_print "stage busy" st7 "sR" "r1" true in
  let clear_tag state session_id =
    match Session_deep.clear_revert state store ~session_id with
    | Ok () -> 0
    | Error Session_deep.Revert_busy -> 1
    | Error (Session_deep.Revert_message_not_found _) -> 2
  in
  let commit_tag state session_id =
    match Session_deep.commit_revert state store ~session_id with
    | Ok () -> 0
    | Error Session_deep.Revert_busy -> 1
    | Error (Session_deep.Revert_message_not_found _) -> 2
  in
  hp ("clear busy=" ^ string_of_int (clear_tag st7 "sR"));
  hp ("commit busy=" ^ string_of_int (commit_tag st7 "sR"));
  Session_deep.mark_active st7 "sR" false;
  state_dump st7;
  hp ("clear=" ^ string_of_int (clear_tag st7 "sR"));
  session_dump sR;
  state_dump st7;
  flush ();
  hp ("clear ghost=" ^ string_of_int (clear_tag st7 "ghost"));
  flush ();
  hp ("commit noop=" ^ string_of_int (commit_tag st7 "sR"));
  session_dump sR;
  hlabel "revert_snap";
  let st8 = Session_deep.make_state () in
  Session_deep.attach_snapshot st8 snap;
  snap.capture_queue := !(snap.capture_queue) @ [ Some "tree0"; Some "tree1" ];
  snap.diff_queue :=
    !(snap.diff_queue)
    @ [
        Ok
          [
            {
              Tool_edit.file = "a.txt";
              patch = "@@ -1 +1 @@";
              additions = 2;
              deletions = 1;
              status = Tool_edit.Modified;
            };
            {
              Tool_edit.file = "b.txt";
              patch = "new";
              additions = 5;
              deletions = 0;
              status = Tool_edit.Added;
            };
            {
              Tool_edit.file = "c.txt";
              patch = "gone";
              additions = 0;
              deletions = 3;
              status = Tool_edit.Deleted;
            };
          ];
      ];
  let _ = stage_print "stage snap" st8 "sR" "r1" true in
  session_dump sR;
  state_dump st8;
  flush ();
  snap.capture_queue := !(snap.capture_queue) @ [ Some "tree2" ];
  snap.diff_queue :=
    !(snap.diff_queue)
    @ [ Error { Snapshot.operation = "diff"; message = "boom" } ];
  let _ = stage_print "restage" st8 "sR" "r1" true in
  session_dump sR;
  flush ();
  snap.capture_queue := !(snap.capture_queue) @ [ Some "tree3" ];
  let _ = stage_print "stage nofiles" st8 "sR" "r1" false in
  session_dump sR;
  flush ();
  hp ("clear snap=" ^ string_of_int (clear_tag st8 "sR"));
  session_dump sR;
  flush ();
  sR.revert <-
    Some
      {
        Session.messageID = "r2";
        partID = None;
        snapshot = None;
        files =
          Some
            [
              jobj [ ("file", js "z.txt") ];
              jobj [ ("other", js "no") ];
              jobj [ ("file", jn "7") ];
            ];
      };
  snap.capture_queue := !(snap.capture_queue) @ [ None ];
  let _ = stage_print "stage capnone" st8 "sR" "r1" true in
  session_dump sR;
  flush ();
  hlabel "revert_clear_commit";
  let st9 = Session_deep.make_state () in
  Session_deep.attach_snapshot st9 snap;
  snap.capture_queue :=
    !(snap.capture_queue) @ [ Some "treeC0"; Some "treeC1" ];
  snap.diff_queue :=
    !(snap.diff_queue)
    @ [
        Ok
          [
            {
              Tool_edit.file = "a.txt";
              patch = "p";
              additions = 1;
              deletions = 1;
              status = Tool_edit.Modified;
            };
          ];
      ];
  let _ = stage_print ~revert_line:false "stage c" st9 "sR" "r2" true in
  flush ();
  admit_at_print st9 "c1" 9000 "sR" "c1" "user"
    (jobj [ ("text", js "keep") ]) "queue" 1;
  admit_at_print st9 "c2" 9100 "sR" "c2" "user"
    (jobj [ ("text", js "drop") ]) "queue" 2;
  admit_at_print st9 "c3" 9200 "sA" "c3" "user"
    (jobj [ ("text", js "other sess") ]) "queue" 5;
  hp ("commit=" ^ string_of_int (commit_tag st9 "sR"));
  session_dump sR;
  state_dump st9;
  flush ();
  let st10 = Session_deep.make_state () in
  sR.revert <-
    Some
      {
        Session.messageID = "r1";
        partID = None;
        snapshot = Some "treeX";
        files = None;
      };
  hp ("commit fallback=" ^ string_of_int (commit_tag st10 "sR"));
  session_dump sR;
  flush ();
  let st11 = Session_deep.make_state () in
  db.inbox_rows := [];
  db.v2_rows := [];
  Session_deep.attach_db st11 db;
  flush ();
  db.seq_rows := !(db.seq_rows) @ [ ("sR", "r1", 4) ];
  db.repl_rows := !(db.repl_rows) @ [ ("sR", 3, "7") ];
  ignore (Session.add_message sR (muser "r1" 2100 "one again"));
  ignore
    (Session.add_message sR (masst_snap "r2" 2200 2250 "treeA" [ "a.txt" ]));
  let _ = stage_print ~revert_line:false "stage db" st11 "sR" "r1" true in
  flush ();
  hp ("commit db=" ^ string_of_int (commit_tag st11 "sR"));
  session_dump sR;
  flush ();
  ignore (Session.add_message sR (muser "r1" 2300 "one more"));
  let _ = stage_print ~revert_line:false "stage db2" st11 "sR" "r1" true in
  sR.messages_rev <- [ muser "rX" 2000 "replaced" ];
  hp ("commit missing boundary=" ^ string_of_int (commit_tag st11 "sR"));
  session_dump sR;
  state_dump st11;
  flush ();
  let _ = stage_print ~revert_line:false "stage db3" st11 "sR" "rX" true in
  Session_store.remove store "sR";
  hp ("commit no session=" ^ string_of_int (commit_tag st11 "sR"));
  state_dump st11;
  flush ();
  ignore (Session_store.put store sR)
;
  hlabel "compaction";
  let st12 = Session_deep.make_state () in
  let sK = simple_session "sK" "compactable" in
  ignore (Session.add_message sK (muser "k1" 1100 "one"));
  ignore (Session.add_message sK (muser "k2" 1200 "two"));
  let compact_print label state session_id id delivery =
    let admission =
      match id with
      | Some id ->
          Session_deep.admit_compaction state store ~session_id ~id
            ~delivery ()
      | None ->
          Session_deep.admit_compaction state store ~session_id ~delivery ()
    in
    match admission with
    | Session_deep.Compaction_admitted item ->
        hp
          (label ^ " tag=0 idx="
          ^ string_of_int (inbox_idx state item.id));
        Some item
    | Session_deep.Compaction_conflict detail ->
        hp (label ^ " tag=1 detail=" ^ detail);
        None
    | Session_deep.Compaction_session_not_found ->
        hp (label ^ " tag=2");
        None
  in
  let _ = compact_print "compact ghost" st12 "ghost" (Some "cp0") "steer" in
  let _ = compact_print "compact cp1" st12 "sK" (Some "cp1") "steer" in
  state_dump st12;
  let _ =
    compact_print "compact cp1 again" st12 "sK" (Some "cp1") "queue"
  in
  let _ = compact_print "compact cp2" st12 "sK" (Some "cp2") "steer" in
  let _ = compact_print "compact msgid" st12 "sK" (Some "k1") "steer" in
  let _ =
    compact_print "compact other sess" st12 "sB" (Some "cp1") "steer"
  in
  Session_deep.cancel_inbox st12 ~session_id:"sK" ~inbox_id:"cp1";
  let cp6_item = compact_print "compact default" st12 "sK" None "queue" in
  state_dump st12;
  let _ = stage_print ~revert_line:false "stage k" st12 "sK" "k1" true in
  (match cp6_item with
   | Some item ->
       Session_deep.cancel_inbox st12 ~session_id:"sK" ~inbox_id:item.id
   | None -> ());
  let _ =
    compact_print "compact after revert" st12 "sK" (Some "cp7") "steer"
  in
  session_dump sK;
  state_dump st12;
  Session_deep.mark_active st12 "sK" true;
  let _ = stage_print "stage busy k" st12 "sK" "k1" true in
  Session_deep.mark_active st12 "sK" false;
  ignore (Session.add_message sK (muser "k1" 2400 "one again"));
  let _ = stage_print ~revert_line:false "stage k2" st12 "sK" "k1" true in
  Session_deep.mark_active st12 "sK" true;
  Session_deep.cancel_inbox st12 ~session_id:"sK" ~inbox_id:"cp7";
  let _ = compact_print "compact busy" st12 "sK" (Some "cp8") "steer" in
  session_dump sK;
  state_dump st12;
  Session_deep.mark_active st12 "sK" false;
  flush ();
  hlabel "form_validate_fields";
  let vf_print label fields =
    hp ("vf " ^ label ^ "=" ^ hoptq (Session_deep.validate_fields fields))
  in
  let vf0 = [] in
  vf_print "empty" vf0;
  vf_print "nokey" [ jobj [ ("type", js "string") ] ];
  vf_print "numkey" [ jobj [ ("key", jn "3"); ("type", js "string") ] ];
  vf_print "dup"
    [
      jobj [ ("key", js "a"); ("type", js "string") ];
      jobj [ ("key", js "a"); ("type", js "number") ];
    ];
  let when_a_x =
    jarr [ jobj [ ("key", js "a"); ("value", js "x") ] ]
  in
  vf_print "ok"
    [
      jobj [ ("key", js "a"); ("type", js "string") ];
      jobj
        [ ("key", js "b"); ("type", js "string"); ("when", when_a_x) ];
    ];
  vf_print "later"
    [
      jobj
        [ ("key", js "b"); ("type", js "string"); ("when", when_a_x) ];
      jobj [ ("key", js "a"); ("type", js "string") ];
    ];
  vf_print "self"
    [
      jobj
        [ ("key", js "a"); ("type", js "string"); ("when", when_a_x) ];
    ];
  vf_print "boolval"
    [
      jobj [ ("key", js "a"); ("type", js "boolean") ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", js "yes") ] ]);
        ];
    ];
  vf_print "boolok"
    [
      jobj [ ("key", js "a"); ("type", js "boolean") ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", jb true) ] ]);
        ];
    ];
  vf_print "numraw"
    [
      jobj [ ("key", js "a"); ("type", js "number") ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", jn "abc") ] ]);
        ];
    ];
  vf_print "intstr"
    [
      jobj [ ("key", js "a"); ("type", js "integer") ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", js "1") ] ]);
        ];
    ];
  vf_print "optmiss"
    [
      jobj
        [ ("key", js "a"); ("type", js "string"); ("options", opts) ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", js "green") ] ]);
        ];
    ];
  vf_print "optok"
    [
      jobj
        [ ("key", js "a"); ("type", js "string"); ("options", opts) ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", js "red") ] ]);
        ];
    ];
  vf_print "custom"
    [
      jobj
        [
          ("key", js "a");
          ("type", js "string");
          ("options", opts);
          ("custom", jb true);
        ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", js "green") ] ]);
        ];
    ];
  vf_print "multinoopts"
    [
      jobj [ ("key", js "a"); ("type", js "multiselect") ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", js "red") ] ]);
        ];
    ];
  vf_print "multicustom"
    [
      jobj
        [
          ("key", js "a");
          ("type", js "multiselect");
          ("custom", jb true);
        ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", js "red") ] ]);
        ];
    ];
  vf_print "extref"
    [
      jobj
        [
          ("key", js "ext");
          ("type", js "external");
          ("when", jarr [ jobj [ ("key", js "ghost"); ("value", js "x") ] ]);
        ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "ext"); ("value", js "x") ] ]);
        ];
    ];
  vf_print "extskip"
    [
      jobj
        [
          ("key", js "ext");
          ("type", js "external");
          ("when", jarr [ jobj [ ("key", js "ghost"); ("value", js "x") ] ]);
        ];
      jobj [ ("key", js "b"); ("type", js "string") ];
    ];
  vf_print "whennokey"
    [
      jobj [ ("key", js "a"); ("type", js "string") ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("value", js "x") ] ]);
        ];
    ];
  vf_print "notype"
    [
      jobj [ ("key", js "a") ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", jb true) ] ]);
        ];
    ];
  vf_print "whennotarray"
    [
      jobj [ ("key", js "a"); ("type", js "string") ];
      jobj
        [ ("key", js "b"); ("type", js "string"); ("when", js "nope") ];
    ];
  vf_print "optnotarray"
    [
      jobj
        [ ("key", js "a"); ("type", js "string"); ("options", js "nope") ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ("when", jarr [ jobj [ ("key", js "a"); ("value", js "green") ] ]);
        ];
    ];
  vf_print "secondwhen"
    [
      jobj [ ("key", js "a"); ("type", js "string") ];
      jobj
        [
          ("key", js "b");
          ("type", js "string");
          ( "when",
            jarr
              [
                jobj [ ("key", js "a"); ("value", js "x") ];
                jobj [ ("key", js "ghost"); ("value", js "y") ];
              ] );
        ];
    ];
  hlabel "form_create_list";
  let stF = Session_deep.make_state () in
  let fields1 = [ jobj [ ("key", js "name"); ("type", js "string") ] ] in
  let create_print ?(idx = true) label state id session_id title metadata
      fields =
    match
      Session_deep.form_create state ~id ~session_id ~title ~metadata ~fields
    with
    | Ok entry ->
        if idx then
          hp
            (label ^ " tag=0 idx="
            ^ string_of_int (form_idx state entry.form_id))
        else hp (label ^ " tag=0");
        Some entry
    | Error (Session_deep.Form_already_exists detail) ->
        hp (label ^ " tag=1 detail=" ^ detail);
        None
    | Error (Session_deep.Form_invalid detail) ->
        hp (label ^ " tag=2 detail=" ^ hq detail);
        None
  in
  let fc1 =
    create_print "create frm_a" stF (Some "frm_a") "sA" "Title A"
      (Some (jobj [ ("m", jn "1") ])) fields1
  in
  let fc1 = Option.get fc1 in
  hp ("info=" ^ hq (Json.to_string (Session_deep.form_info_json fc1)));
  hp ("detail=" ^ hq (Json.to_string (Session_deep.form_detail_json fc1)));
  let _ = create_print "create dup" stF (Some "frm_a") "sA" "Dup" None vf0 in
  let _ =
    create_print "create invalid" stF (Some "frm_b") "sB" "Bad" None vf0
  in
  let fc4 = create_print "create auto" stF None "sB" "Auto" None fields1 in
  let fc4 = Option.get fc4 in
  hp ("auto id=" ^ reg fc4.form_id);
  let list_print label state session_id =
    let entries =
      match session_id with
      | Some sid -> Session_deep.form_list state ~session_id:sid ()
      | None -> Session_deep.form_list state ()
    in
    hp (label ^ " n=" ^ string_of_int (List.length entries));
    entries
  in
  let list_all = list_print "list all" stF None in
  List.iter (fun e -> hp ("list item=" ^ reg e.Session_deep.form_id)) list_all;
  let _ = list_print "list sA" stF (Some "sA") in
  let _ = list_print "list none" stF (Some "sZZZ") in
  flush ();
  hlabel "form_answers";
  let ans1 = [ ("name", js "bob") ] in
  let reply_print label state id answer =
    let tag, _ =
      settle_tag_detail (Session_deep.form_reply state ~id ~answer)
    in
    hp (label ^ " tag=" ^ string_of_int tag)
  in
  let cancel_print label state id message =
    let tag, _ =
      settle_tag_detail (Session_deep.form_cancel state ~id ~message)
    in
    hp (label ^ " tag=" ^ string_of_int tag)
  in
  reply_print "reply ok" stF "frm_a" ans1;
  hp
    ("detail after="
    ^ hq (norm_line (Json.to_string (Session_deep.form_detail_json fc1))));
  reply_print "reply settled" stF "frm_a" ans1;
  reply_print "reply missing" stF "frm_missing" ans1;
  let _ = list_print "list after settle" stF None in
  flush ();
  let fc5 =
    create_print ~idx:false "create frm_c" stF (Some "frm_c") "sA" "Cancel me" None
      fields1
  in
  let fc5 = Option.get fc5 in
  cancel_print "cancel" stF "frm_c" (Some "no thanks");
  hp
    ("detail cancelled="
    ^ hq (Json.to_string (Session_deep.form_detail_json fc5)));
  cancel_print "cancel settled" stF "frm_c" None;
  cancel_print "cancel missing" stF "frm_missing" None;
  let fc6 =
    create_print ~idx:false "create frm_d" stF (Some "frm_d") "sA" "Cancel plain"
      None fields1
  in
  let fc6 = Option.get fc6 in
  cancel_print "cancel plain" stF "frm_d" None;
  hp
    ("detail cancelled2="
    ^ hq (Json.to_string (Session_deep.form_detail_json fc6)));
  flush ();
  hlabel "form_answer_matrix";
  form_case stF "f100" fm "req-empty" [ ("s", js "") ];
  ignore
    (Session_deep.form_create stF ~id:(Some "f101") ~session_id:"sA"
       ~title:"t" ~metadata:None ~fields:fm2);
  form_case_reply stF "f101" "too-short" [ ("s", js "ab") ];
  form_case_reply stF "f101" "too-long" [ ("s", js "abcdef") ];
  form_case_reply stF "f101" "utf8len" [ ("s", js "éé") ];
  form_case_reply stF "f101" "notstring" [ ("s", jn "3") ];
  form_case_reply stF "f101" "lenok" [ ("s", js "abc") ];
  form_case stF "f102" fm3 "minlenstr" [ ("s", js "a") ];
  form_case stF "f103" fm4 "patmatch" [ ("s", js "aaa") ];
  form_case stF "f104" fm4 "patnomatch" [ ("s", js "aab") ];
  form_case stF "f105" fm5 "patinvalid" [ ("s", js "a") ];
  form_case stF "f106" fm6 "patnewline" [ ("s", js "a\nb") ];
  form_case stF "f107" fm7 "patd123" [ ("s", js "123") ];
  form_case stF "f108" fm7 "patdddd" [ ("s", js "ddd") ];
  form_case stF "f109" fm8 "emailok" [ ("s", js "a@b.co") ];
  form_case stF "f110" fm8 "emailnodot" [ ("s", js "a@b") ];
  form_case stF "f111" fm8 "emailtab" [ ("s", js "a\tb@c.d") ];
  form_case stF "f112" fm8 "email2at" [ ("s", js "a@@b.c") ];
  form_case stF "f113" fm8 "emailempty" [ ("s", js "@b.c") ];
  form_case stF "f114" fm9 "uriok" [ ("s", js "https://x.y/z") ];
  form_case stF "f115" fm9 "uriempty" [ ("s", js "a:") ];
  form_case stF "f116" fm9 "uridigit" [ ("s", js "1a:b") ];
  form_case stF "f117" fm9 "urispace" [ ("s", js "a b:c") ];
  form_case stF "f118" fm10 "dateleap" [ ("s", js "2024-02-29") ];
  form_case stF "f119" fm10 "datenoleap" [ ("s", js "2023-02-29") ];
  form_case stF "f120" fm10 "date1900" [ ("s", js "1900-02-29") ];
  form_case stF "f121" fm10 "date2000" [ ("s", js "2000-02-29") ];
  form_case stF "f122" fm10 "datemonth" [ ("s", js "2024-13-01") ];
  form_case stF "f123" fm10 "dateday" [ ("s", js "2024-04-31") ];
  form_case stF "f124" fm10 "dateyear0" [ ("s", js "0000-02-29") ];
  form_case stF "f125" fm11 "dtloose" [ ("s", js "2024-01-01T99:99:99") ];
  form_case stF "f126" fm11 "dtspace" [ ("s", js "2024-01-01 12:00:00") ];
  form_case stF "f127" fm11 "dtshort" [ ("s", js "2024-01-01T12:00") ];
  form_case stF "f128" fm12 "optbad" [ ("s", js "green") ];
  form_case stF "f129" fm12 "optok" [ ("s", js "red") ];
  form_case stF "f130" fm13 "optcustom" [ ("s", js "green") ];
  form_case stF "f131" fm14 "numsmall" [ ("n", jn "1") ];
  form_case stF "f132" fm14 "numlarge" [ ("n", jn "11") ];
  form_case stF "f133" fm14 "numok" [ ("n", jn "5.5") ];
  form_case stF "f134" fm14 "numstr" [ ("n", js "5") ];
  form_case stF "f135" fm14 "numinf" [ ("n", jn "1e999") ];
  form_case stF "f136" fm14 "numnan" [ ("n", jn "nan") ];
  form_case stF "f137" fm15 "intfrac" [ ("n", jn "2.5") ];
  form_case stF "f138" fm15 "intok" [ ("n", jn "2.0") ];
  form_case stF "f139" fm15 "intbig" [ ("n", jn "1e20") ];
  form_case stF "f140" fm15 "intnan" [ ("n", jn "nan") ];
  form_case stF "f141" fm16 "boolbad" [ ("b", js "yes") ];
  form_case stF "f142" fm16 "boolok" [ ("b", jb false) ];
  form_case stF "f143" fm17 "msempty" [ ("m", jarr []) ];
  form_case stF "f144" fm17 "msfew" [ ("m", jarr [ js "red" ]) ];
  form_case stF "f145" fm17 "msmany"
    [ ("m", jarr [ js "red"; js "blue"; js "red"; js "blue" ]) ];
  form_case stF "f146" fm17 "msopt" [ ("m", jarr [ js "red"; js "green" ]) ];
  form_case stF "f147" fm17 "msnonstr" [ ("m", jarr [ js "red"; jn "1" ]) ];
  form_case stF "f148" fm17 "msnotarr" [ ("m", js "red") ];
  form_case stF "f149" fm17 "msok" [ ("m", jarr [ js "red"; js "blue" ]) ];
  form_case stF "f150" fm18 "msnoopts" [ ("m", jarr [ js "red" ]) ];
  form_case stF "f151" fm19 "weirdtype" [ ("x", jn "42") ];
  form_case stF "f152" fm20 "notype" [ ("x", jb true) ];
  flush ();
  hlabel "form_answer_when";
  form_case stF "f200" fw "when-req" [ ("mode", js "full") ];
  form_case stF "f201" fw "when-inactive-missing" [ ("mode", js "lite") ];
  form_case stF "f202" fw "when-inactive-present"
    [ ("mode", js "lite"); ("detail", js "x") ];
  form_case stF "f203" fw "when-nomode" [ ("detail", js "x") ];
  form_case stF "f204" fw "unknown-key"
    [ ("mode", js "full"); ("detail", js "x"); ("zzz", js "y") ];
  form_case stF "f205" fw2 "when-ne" [ ("mode", js "lite") ];
  form_case stF "f206" fw2 "when-ne-missing" [];
  form_case stF "f207" fw3 "when-array"
    [ ("tags", jarr [ js "blue"; js "red" ]) ];
  form_case stF "f208" fw3 "when-array-miss"
    [ ("tags", jarr [ js "blue" ]) ];
  form_case stF "f209" fw4 "when-numraw" [ ("n", jn "1") ];
  form_case stF "f210" fw4 "when-numraw2" [ ("n", jn "1.0") ];
  form_case stF "f211" fw5 "when-noval-ne" [ ("mode", js "full") ];
  form_case stF "f212" fw6 "when-oddop" [ ("mode", js "lite") ];
  form_case stF "f213" fw7 "ext-missing" [ ("note", js "hi") ];
  form_case stF "f214" fw7 "ext-false"
    [ ("ext", jb false); ("note", js "hi") ];
  form_case stF "f215" fw7 "ext-ok"
    [ ("ext", jb true); ("note", js "hi") ];
  form_case stF "f216" fw7 "ext-str" [ ("ext", js "yes") ];
  flush ();
  hlabel "form_settle";
  let stG = Session_deep.make_state () in
  let stH = Session_deep.make_state () in
  let g1 =
    create_print ~idx:false "create g1" stG (Some "g1") "sFormX" "G one" None fields1
  in
  let g1 = Option.get g1 in
  let h1 =
    create_print ~idx:false "create h1" stH (Some "h1") "sFormX" "H one" None fields1
  in
  let h1 = Option.get h1 in
  let g2 =
    create_print ~idx:false "create g2" stG (Some "g2") "sOther" "G other" None fields1
  in
  let g2 = Option.get g2 in
  let h2 =
    create_print ~idx:false "create h2" stH (Some "h2") "sFormX" "H two" None fields1
  in
  let h2 = Option.get h2 in
  let gans = [ ("name", js "done") ] in
  reply_print "reply h2" stH "h2" gans;
  flush ();
  Session_deep.cancel_session_forms "sFormX";
  flush ();
  hp ("g1 detail=" ^ hq (Json.to_string (Session_deep.form_detail_json g1)));
  hp ("h1 detail=" ^ hq (Json.to_string (Session_deep.form_detail_json h1)));
  hp ("g2 detail=" ^ hq (Json.to_string (Session_deep.form_detail_json g2)));
  hp ("h2 detail=" ^ hq (Json.to_string (Session_deep.form_detail_json h2)));
  hp ("settle registered=" ^ boolstr !Session_execution.registered);
  let g3 =
    create_print ~idx:false "create g3" stG (Some "g3") "sFormY" "G three" None fields1
  in
  let g3 = Option.get g3 in
  hook_raise := true;
  reply_print "reply hookraise" stG "g3" gans;
  hp ("g3 detail=" ^ hq (Json.to_string (Session_deep.form_detail_json g3)));
  hook_raise := false;
  flush ();
  hlabel "active_misc";
  let stM = Session_deep.make_state () in
  Session_deep.mark_active stM "sB" true;
  Session_deep.mark_active stM "sA" true;
  Session_deep.mark_active stM "sA" true;
  Session_deep.mark_active stM "sC" true;
  Session_deep.mark_active stM "sB" false;
  hp ("is_active sA=" ^ boolstr (Session_deep.is_active stM "sA"));
  hp ("is_active sB=" ^ boolstr (Session_deep.is_active stM "sB"));
  state_dump stM;
  hp ("db_of stM=" ^ boolstr (Session_deep.db_of stM <> None));
  hp ("snap_of stM=" ^ boolstr (Session_deep.snapshot_of stM <> None));
  Session_deep.attach_snapshot stM snap;
  hp ("snap_of stM2=" ^ boolstr (Session_deep.snapshot_of stM <> None));
  let sAll = simple_session "sAll" "all kinds" in
  let all_messages : Message.t list =
    [
      Message.AgentSelected
        { base = mbase "am1" 1100; agent = "plan"; previous = Some "build" };
      Message.ModelSelected
        {
          base = mbase "am2" 1200;
          model =
            { Message.id = "m2"; providerID = "p2"; variant = Some "hi" };
          previous =
            Some
              { Message.id = "m1"; providerID = "p1"; variant = None };
        };
      Message.Idle
        {
          base = mbase "am3" 1300;
          outcome = "failed";
          error =
            Some
              {
                Message.type_ = "provider.transport";
                message = "boom";
                status = None;
                retryAfterMs = None;
              };
        };
      Message.Compaction
        {
          base = mbase "am4" 1400;
          reason = "manual";
          status =
            Message.Compaction_completed
              {
                model = Some model1;
                credentialID = None;
                native_messages = None;
                native_extra = [];
                summary = "sum";
                cost = Some 1.0;
                tokens =
                  Some
                    {
                      Message.input = 2.0;
                      output = 3.0;
                      reasoning = 0.0;
                      cache_read = 0.0;
                      cache_write = 0.0;
                    };
              };
        };
      Message.LocationSwitched
        {
          base = mbase "am5" 1500;
          location =
            { Message.directory = "/tmp/sddeep/plain"; workspaceID = None };
          projectID = Some "projB";
          subpath = None;
          previous =
            Some
              ( {
                  Message.directory = "/tmp/sddeep/proj";
                  workspaceID = Some "wsF";
                },
                Some "projF",
                Some "subF" );
        };
      Message.Skill
        {
          base = mbase "am6" 1600;
          skill = "sk";
          name = "Skill Name";
          text = "skill body";
        };
      Message.Shell
        {
          base = mbase "am7" 1700;
          shellID = "sh1";
          command = "ls -la";
          status = "exited";
          exit = Some 0.0;
          output =
            Some
              {
                Message.output = "done";
                cursor = 4;
                size = 4;
                truncated = false;
              };
          time_completed = Some 1750L;
        };
      Message.System
        {
          base = mbase "am8" 1800;
          text = "sys text";
          description = Some "sys desc";
        };
    ]
  in
  List.iter
    (fun message -> ignore (Session.add_message sAll message))
    all_messages;
  session_dump sAll;
  let tag, frAll, _ = fork_call stM "sAll" None in
  hp ("fork allkinds tag=" ^ string_of_int tag);
  session_dump (Option.get frAll);
  flush ();
  hp "DONE"
