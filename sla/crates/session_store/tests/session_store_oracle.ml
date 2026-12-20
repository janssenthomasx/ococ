(* Differential oracle for the session_store crate: runs
   the real lib/session_store.ml against mirror stubs for
   Session / Message / Fuzzy / Json / Session_execution /
   Permission / Background_jobs / Session_environment
   (tests/stubs/). The backend is a scripted in-memory
   database installed through Session_store.set_backend;
   clock, id counter, cwd and the execution active/owner
   sets are scripted so both sides observe identical
   values. Mirrors session_store_harness.sla line for
   line. *)

open Session_store

let join items = String.concat "," items
let opt_str = function None -> "-" | Some value -> value
let opt_i64 = function None -> "-" | Some value -> Int64.to_string value
let bool_str value = if value then "true" else "false"

let hex16 bits =
  let hex = "0123456789abcdef" in
  String.init 16 (fun i ->
      hex.[Int64.to_int
             (Int64.logand (Int64.shift_right_logical bits (4 * (15 - i))) 15L)])

let hex_of_string s =
  let hex = "0123456789abcdef" in
  let buf = Buffer.create (2 * String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      Buffer.add_char buf hex.[b lsr 4];
      Buffer.add_char buf hex.[b land 15])
    s;
  Buffer.contents buf

let json_escape s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      let b = Char.code c in
      if b = 34 then Buffer.add_string buf "\\\""
      else if b = 92 then Buffer.add_string buf "\\\\"
      else if b < 32 then Buffer.add_string buf (Printf.sprintf "\\u%04x" b)
      else Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let rec json_render = function
  | Json.Null -> "null"
  | Json.Bool value -> bool_str value
  | Json.Number value -> value
  | Json.String value -> json_escape value
  | Json.Array items -> "[" ^ join (List.map json_render items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> json_escape k ^ ":" ^ json_render v) fields)
      ^ "}"

let meta_render = function
  | None -> "-"
  | Some [] -> "[]"
  | Some fields ->
      String.concat ";"
        (List.map (fun (k, v) -> k ^ "=" ^ json_render v) fields)

let model_render = function
  | None -> "-"
  | Some (model : Message.model_ref) ->
      model.Message.id ^ "@" ^ model.Message.providerID ^ "#"
      ^ opt_str model.Message.variant

let msg_render (message : Message.t) =
  message.Message.id ^ ":" ^ message.Message.typ ^ ":"
  ^ string_of_int (String.length message.Message.body)

let summary (session : Session.t) =
  Printf.sprintf "%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%Ld|%Ld|%s|%s|%s|%s"
    session.Session.id
    (opt_str session.Session.parentID)
    session.Session.projectID session.Session.location.directory
    (opt_str session.Session.location.workspaceID)
    (opt_str session.Session.subpath)
    (opt_str session.Session.title)
    (opt_str session.Session.agent)
    (model_render session.Session.model)
    (hex16 (Int64.bits_of_float session.Session.cost))
    session.Session.time_created session.Session.time_updated
    (opt_i64 session.Session.time_archived)
    (meta_render session.Session.metadata)
    (match session.Session.permissions with
     | None -> "-"
     | Some value -> json_render value)
    (join (List.map msg_render (Session.history session)))

let msg id typ body_len = Message.make ~id ~typ ~body:(String.make body_len 'x')

type make_args = {
  id : string;
  parent : string option;
  project : string option;
  agent : string option;
  model : Message.model_ref option;
  cost : float;
  title : string option;
  location : (string * string option) option;
  subpath : string option;
  metadata : (string * Json.t) list option;
  permissions : Json.t option;
  created : int64 option;
  updated : int64 option;
  archived : int64 option;
  msgs : Message.t list;
}

let make_args id =
  {
    id;
    parent = None;
    project = None;
    agent = None;
    model = None;
    cost = 0.;
    title = None;
    location = None;
    subpath = None;
    metadata = None;
    permissions = None;
    created = None;
    updated = None;
    archived = None;
    msgs = [];
  }

let make_session args =
  let session =
    Session.create ?parentID:args.parent ?projectID:args.project
      ?agent:args.agent ?model:args.model ~cost:args.cost ?title:args.title
      ?location:
        (Option.map
           (fun (directory, workspaceID) -> { Session.directory; workspaceID })
           args.location)
      ?subpath:args.subpath ?metadata:args.metadata
      ?permissions:args.permissions ?time_created:args.created
      ?time_updated:args.updated ?time_archived:args.archived args.id
  in
  session.Session.messages_rev <- List.rev args.msgs;
  session

(* ---- scripted backend ---- *)

let rows : Session.t list ref = ref []
let save_fail_ids : string list ref = ref []
let rogue_flag : bool ref = ref false

let copy_session (session : Session.t) with_history =
  {
    session with
    Session.messages_rev =
      (if with_history then session.Session.messages_rev else []);
    history_cache = None;
  }

let be_seed session =
  let id = Session.id session in
  if List.exists (fun row -> Session.id row = id) !rows then
    rows :=
      List.map
        (fun row -> if Session.id row = id then copy_session session true else row)
        !rows
  else rows := !rows @ [ copy_session session true ]

let be_delete_row id =
  rows := List.filter (fun row -> Session.id row <> id) !rows

let be_load id =
  match List.find_opt (fun row -> Session.id row = id) !rows with
  | Some row ->
      Log.add ("load:" ^ id ^ ":ok");
      Some (copy_session row true)
  | None ->
      Log.add ("load:" ^ id ^ ":-");
      None

let be_load_metadata id =
  match List.find_opt (fun row -> Session.id row = id) !rows with
  | Some row ->
      Log.add ("loadmeta:" ^ id ^ ":ok");
      Some (copy_session row false)
  | None ->
      Log.add ("loadmeta:" ^ id ^ ":-");
      None

let be_matches ~parent ~search ~directory ~project_id ~subpath ~archived
    (session : Session.t) =
  (match parent with
   | All -> true
   | Root -> session.Session.parentID = None
   | Parent parent_id -> session.Session.parentID = Some parent_id)
  && (match directory with
      | None -> true
      | Some d -> session.Session.location.directory = d)
  && (match project_id with
      | None -> true
      | Some p -> session.Session.projectID = p)
  && (match subpath with
      | None -> true
      | Some sp -> session.Session.subpath = Some sp)
  && (match archived with
      | None -> true
      | Some true -> session.Session.time_archived <> None
      | Some false -> session.Session.time_archived = None)
  &&
  match search with
  | None | Some "" -> true
  | Some pattern ->
      Option.fold ~none:false
        ~some:(title_matches ("%" ^ pattern ^ "%"))
        session.Session.title

let list_log_line ~order ~parent ~search ~directory ~project_id ~subpath
    ~archived ~limit =
  let order_text = match order with Asc -> "asc" | Desc -> "desc" in
  let parent_text =
    match parent with
    | All -> "all"
    | Root -> "root"
    | Parent parent_id -> "parent:" ^ parent_id
  in
  let arch_text =
    match archived with None -> "-" | Some value -> bool_str value
  in
  Printf.sprintf "list:%s:%s:%s:%s:%s:%s:%s:%d" order_text parent_text
    (opt_str search) (opt_str directory) (opt_str project_id) (opt_str subpath)
    arch_text limit

let be_list ~order ~parent ~search ~directory ~project_id ~subpath ~archived
    ~limit =
  Log.add
    (list_log_line ~order ~parent ~search ~directory ~project_id ~subpath
       ~archived ~limit);
  let taken =
    !rows
    |> List.filter
         (be_matches ~parent ~search ~directory ~project_id ~subpath ~archived)
    |> List.sort (compare_sessions order)
    |> take limit
  in
  let taken =
    if !rogue_flag then
      match List.find_opt (fun row -> Session.id row = "rogue1") !rows with
      | Some rogue
        when not (List.exists (fun row -> Session.id row = "rogue1") taken) ->
          taken @ [ rogue ]
      | _ -> taken
    else taken
  in
  List.map (fun row -> copy_session row false) taken

let be_save (session : Session.t) =
  let id = Session.id session in
  if List.mem id !save_fail_ids then begin
    Log.add ("save:" ^ id ^ ":false");
    false
  end
  else begin
    be_seed session;
    Log.add ("save:" ^ id ^ ":true");
    true
  end

let be_remove id =
  Log.add ("beremove:" ^ id);
  let doomed = ref [ id ] in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun row ->
        match row.Session.parentID with
        | Some parent_id
          when List.mem parent_id !doomed
               && not (List.mem (Session.id row) !doomed) ->
            doomed := Session.id row :: !doomed;
            changed := true
        | _ -> ())
      !rows
  done;
  rows := List.filter (fun row -> not (List.mem (Session.id row) !doomed)) !rows

let be_message_owner mid =
  let found =
    List.find_map
      (fun row ->
        Session.history row
        |> List.find_opt (fun message -> Message.id message = mid)
        |> Option.map (fun message -> (Session.id row, message)))
      !rows
  in
  match found with
  | Some (session_id, _) ->
      Log.add ("owner:" ^ mid ^ ":" ^ session_id);
      found
  | None ->
      Log.add ("owner:" ^ mid ^ ":-");
      None

let backend : backend =
  {
    load = be_load;
    load_metadata = be_load_metadata;
    list = be_list;
    save = be_save;
    remove = be_remove;
    message_owner = be_message_owner;
  }

(* ---- print helpers ---- *)

let print_log label =
  List.iter (fun entry -> Printf.printf "%s LOG %s\n" label entry) (Log.take ())

let print_res label = function
  | Ok session -> Printf.printf "%s ok %s\n" label (summary session)
  | Error (Not_found id) -> Printf.printf "%s err notfound:%s\n" label id

let print_opt label = function
  | Some session -> Printf.printf "%s some %s\n" label (summary session)
  | None -> Printf.printf "%s none\n" label

let print_same label a b =
  Printf.printf "%s same=%s\n" label (bool_str (a == b))

let print_sessions label sessions =
  Printf.printf "%s [%s]\n" label
    (join (List.map (fun session -> session.Session.id) sessions));
  List.iter
    (fun session -> Printf.printf "%s> %s\n" label (summary session))
    sessions

let print_ids label sessions =
  Printf.printf "%s [%s]\n" label
    (join (List.map (fun session -> session.Session.id) sessions))

let print_res_unit label = function
  | Ok () -> Printf.printf "%s ok\n" label
  | Error (Not_found id) -> Printf.printf "%s err notfound:%s\n" label id

let print_res_msg label = function
  | Ok message -> Printf.printf "%s ok %s\n" label (msg_render message)
  | Error (Not_found id) -> Printf.printf "%s err notfound:%s\n" label id

let print_res_msgs label = function
  | Ok messages ->
      Printf.printf "%s ok [%s]\n" label (join (List.map msg_render messages))
  | Error (Not_found id) -> Printf.printf "%s err notfound:%s\n" label id

let print_owner label = function
  | Some (session_id, message) ->
      Printf.printf "%s some %s %s\n" label session_id (msg_render message)
  | None -> Printf.printf "%s none\n" label

let print_bool label value = Printf.printf "%s %s\n" label (bool_str value)

let print_est label session =
  Printf.printf "%s est=%d fp=%s\n" label (estimate_bytes session)
    (fingerprint session)

let print_dump label store =
  Printf.printf
    "%s store clock=%d hydrated=%d bytes=%d cached=%d maxh=%d maxb=%d backend=%s\n"
    label store.clock (hydrated_count store) (hydrated_bytes store)
    (cached_count store) store.max_hydrated store.max_hydrated_bytes
    (bool_str (store.backend <> None));
  let entries =
    Hashtbl.fold (fun id entry acc -> (id, entry) :: acc) store.table []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  List.iter
    (fun (id, entry) ->
      Printf.printf
        "%s entry %s persisted=%s evicted=%s bytes=%d access=%d fp=%s %s\n"
        label id (bool_str entry.persisted) (bool_str entry.evicted)
        entry.bytes entry.last_access entry.fingerprint
        (summary entry.session))
    entries

let print_be label =
  Printf.printf "%s be rows=%d\n" label (List.length !rows);
  List.iter
    (fun row -> Printf.printf "%s row %s\n" label (summary row))
    !rows

let print_tm label pattern title =
  Printf.printf "%s tm %s %s = %s\n" label (hex_of_string pattern)
    (hex_of_string title)
    (bool_str (title_matches pattern title))

let sign value = if value < 0 then -1 else if value > 0 then 1 else 0

let () =
  Message.set_now 1000L;
  Message.set_cwd "/cwd";
  (* ---- Phase A: no-backend store ---- *)
  let a = create_store () in
  print_dump "A01" a;
  let r_s1 =
    create a ~id:"s1" ~title:"Hello World" ~agent:"build"
      ~model:{ Message.id = "m1"; providerID = "p1"; variant = None }
      ~projectID:"proj1"
      ~location:{ Session.directory = "/a"; workspaceID = Some "ws1" }
      ~subpath:"sub"
      ~metadata:[ ("k1", Json.String "v1"); ("n", Json.Number "42") ]
      ~permissions:(Json.Object [ ("edit", Json.Bool true) ])
      ()
  in
  print_res "A02" r_s1;
  print_res "A03" (create a ~id:"s1" ~title:"Other" ());
  Message.set_now 2000L;
  print_res "A04" (create a ~id:"c1" ~parentID:"s1" ());
  print_res "A05"
    (create a ~id:"c2" ~parentID:"s1" ~projectID:"proj2"
       ~location:{ Session.directory = "/b"; workspaceID = None }
       ~subpath:"x" ~metadata:[] ~permissions:Json.Null ~agent:"plan"
       ~model:{ Message.id = "m2"; providerID = "p2"; variant = Some "fast" }
       ~title:"Child Two" ());
  print_res "A06" (create a ~id:"orphan" ~parentID:"nope" ());
  Message.set_now 2100L;
  print_res "A07" (create a ~title:"Auto One" ());
  print_res "A08" (create a ());
  (match r_s1 with
   | Ok s1 ->
       print_same "A09" s1
         (match get a "s1" with Some session -> session | None -> s1);
       print_opt "A09b" (get a "s1")
   | Error _ -> ());
  print_opt "A10" (get a "ghost");
  Message.set_now 2200L;
  print_res_msg "A11" (append_message a "s1" (msg "m1" "user" 10));
  print_res_msg "A12" (append_message a "s1" (msg "m2" "assistant" 20));
  print_res_msg "A13" (append_message a "s1" (msg "m3" "user" 0));
  Message.set_now 2300L;
  print_res_msg "A14" (append_message a "s1" (msg "m2" "system" 99));
  print_res_msg "A15" (append_message a "ghost" (msg "m9" "user" 1));
  print_res_msgs "A16" (messages a "s1" ());
  print_res_msgs "A17" (messages a "s1" ~order:Asc ());
  print_res_msgs "A18" (messages a "s1" ~limit:2 ());
  print_res_msgs "A19" (messages a "s1" ~order:Asc ~limit:0 ());
  print_res_msgs "A20" (messages a "s1" ~type_:"user" ());
  print_res_msgs "A21" (messages a "s1" ~type_:"assistant" ());
  print_res_msgs "A22" (messages a "s1" ~type_:"system" ~limit:5 ());
  print_res_msgs "A23" (messages a "ghost" ());
  print_res_msgs "A24" (messages a "s1" ~limit:(-3) ());
  Message.set_now 3000L;
  print_res "A25" (update a "s1" ~title:"New Title" ());
  Message.set_now 4000L;
  print_res "A26" (update a "s1" ~archived:true ());
  Message.set_now 5000L;
  print_res "A27" (update a "s1" ~archived:true ());
  Message.set_now 5100L;
  print_res "A28" (unarchive a "s1");
  Message.set_now 5200L;
  print_res "A29" (archive a "s1");
  print_res "A30" (update a "ghost" ~title:"X" ());
  Message.set_now 5300L;
  print_res "A31" (update a "s1" ());
  print_opt "A32" (get_metadata a "s1");
  print_opt "A33" (cached a "s1");
  print_opt "A34" (cached a "ghost");
  print_bool "A35a" (is_cached a "s1");
  print_bool "A35b" (is_cached a "ghost");
  Printf.printf "A35c cached_count=%d\n" (cached_count a);
  Printf.printf "A35d cached_ids=[%s]\n"
    (join (List.sort String.compare (cached_ids a)));
  print_dump "A36" a;
  print_log "A37";
  (* ---- Phase A2: list / search ---- *)
  let b = create_store () in
  let mk_b id now title directory project =
    Message.set_now now;
    let args = { (make_args id) with title; project; location = Some (directory, None) } in
    ignore (put b (make_session args))
  in
  mk_b "a1" 100L (Some "Alpha") "/a" (Some "p1");
  mk_b "a2" 300L (Some "beta ALPHA") "/b" (Some "p1");
  mk_b "a3" 300L (Some "gamma") "/a" (Some "p2");
  (match get b "a3" with
   | Some s -> s.Session.subpath <- Some "s/x"
   | None -> ());
  mk_b "a4" 200L None "/a" None;
  Message.set_now 400L;
  ignore
    (put b
       (make_session
          {
            (make_args "a5") with
            title = Some "aXb";
            parent = Some "a1";
            subpath = Some "";
          }));
  mk_b "a6" 500L (Some "100%_done") "/a" None;
  (match get b "a6" with
   | Some s -> s.Session.time_archived <- Some 550L
   | None -> ());
  mk_b "a7" 700L (Some "Äpfel") "/a" None;
  mk_b "a8" 800L (Some "Σigma ς") "/a" None;
  mk_b "a9" 900L (Some "ßeta") "/a" None;
  mk_b "a10" 1000L (Some "İstanbul") "/a" None;
  mk_b "a11" 1100L (Some "Μu µ") "/a" None;
  mk_b "a12" 1200L (Some "K\u{212A}elvin Ａ") "/a" None;
  mk_b "a13" 1300L (Some "\255\254abc") "/a" None;
  mk_b "a14" 1400L (Some "ſecret ı") "/a" None;
  mk_b "a15" 1500L (Some "") "/a" None;
  mk_b "a16" 1600L (Some "Ÿÿ") "/a" None;
  print_sessions "L01" (list b ());
  print_ids "L02" (list b ~order:Asc ());
  print_ids "L03" (list b ~limit:2 ());
  print_ids "L04" (list b ~limit:0 ());
  print_ids "L05" (list b ~limit:(-5) ());
  print_ids "L06" (list b ~parent:Root ());
  print_ids "L07" (list b ~parent:(Parent "a1") ());
  print_ids "L08" (list b ~parent:(Parent "ghost") ());
  print_ids "L09" (list b ~search:"alpha" ());
  print_ids "L10" (list b ~search:"ALPHA" ());
  print_ids "L11" (list b ~search:"a%b" ());
  print_ids "L12" (list b ~search:"a_b" ());
  print_ids "L13" (list b ~search:"%" ());
  print_ids "L14" (list b ~search:"_" ());
  print_ids "L15" (list b ~search:"" ());
  print_ids "L16" (list b ~search:"äpfel" ());
  print_ids "L17" (list b ~search:"ÄPFEL" ());
  print_ids "L18" (list b ~search:"ς" ());
  print_ids "L19" (list b ~search:"Σ" ());
  print_ids "L20" (list b ~search:"ß" ());
  print_ids "L21" (list b ~search:"SS" ());
  print_ids "L22" (list b ~search:"i" ());
  print_ids "L23" (list b ~search:"µ" ());
  print_ids "L24" (list b ~search:"Μ" ());
  print_ids "L25" (list b ~search:"k" ());
  print_ids "L26" (list b ~search:"\u{212A}" ());
  print_ids "L27" (list b ~search:"a" ());
  print_ids "L28" (list b ~search:"Ａ" ());
  print_ids "L29" (list b ~search:"ſ" ());
  print_ids "L30" (list b ~search:"s" ());
  print_ids "L31" (list b ~search:"ı" ());
  print_ids "L32" (list b ~search:"ÿ" ());
  print_ids "L33" (list b ~search:"Ÿ" ());
  print_ids "L34" (list b ~search:"abc" ());
  print_ids "L35" (list b ~search:"___" ());
  print_ids "L36" (list b ~directory:"/a" ());
  print_ids "L37" (list b ~directory:"/b" ());
  print_ids "L38" (list b ~project_id:"p2" ());
  print_ids "L39" (list b ~subpath:"s/x" ());
  print_ids "L40" (list b ~subpath:"" ());
  print_ids "L41" (list b ~archived:true ());
  print_ids "L42" (list b ~archived:false ());
  print_ids "L43" (list b ~search:"alpha" ~directory:"/b" ());
  print_ids "L44" (list b ~order:Asc ~parent:Root ~limit:3 ());
  print_ids "L45" (children b "a1");
  print_ids "L46" (children b "ghost");
  print_ids "L47" (list b ~order:Asc ~limit:100 ());
  print_tm "T01" "a%c" "abc";
  print_tm "T02" "a%c" "ac";
  print_tm "T03" "a_c" "abc";
  print_tm "T04" "a_c" "ac";
  print_tm "T05" "%" "";
  print_tm "T06" "_" "";
  print_tm "T07" "" "";
  print_tm "T08" "" "a";
  print_tm "T09" "A" "a";
  print_tm "T10" "ß" "SS";
  print_tm "T11" "SS" "ß";
  print_tm "T12" "Σ" "ς";
  print_tm "T13" "ς" "Σ";
  print_tm "T14" "İ" "i";
  print_tm "T15" "i" "İ";
  print_tm "T16" "µ" "Μ";
  print_tm "T17" "Μ" "µ";
  print_tm "T18" "ſ" "S";
  print_tm "T19" "S" "ſ";
  print_tm "T20" "ı" "I";
  print_tm "T21" "I" "ı";
  print_tm "T22" "ÿ" "Ÿ";
  print_tm "T23" "Ÿ" "ÿ";
  print_tm "T24" "Ａ" "ａ";
  print_tm "T25" "ａ" "Ａ";
  print_tm "T26" "A" "Ａ";
  print_tm "T27" "\u{212A}" "k";
  print_tm "T28" "k" "\u{212A}";
  print_tm "T29" "ﬀ" "ff";
  print_tm "T30" "%a%a%b" "aaab";
  print_tm "T31" "%a%a%b" "aaa";
  print_tm "T32" "_" "Ä";
  print_tm "T33" "__" "Ä";
  print_tm "T34" "Ä" "ä";
  print_tm "T35" "Ω" "ω";
  print_tm "T36" "ω" "Ω";
  print_tm "T37" "Ж" "ж";
  print_tm "T38" "ж" "Ж";
  print_tm "T39" "Ё" "ё";
  print_tm "T40" "ё" "Ё";
  print_tm "T41" "\255" "\254";
  print_tm "T42" "_" "\224\128\128";
  print_tm "T43" "___" "\224\128\128";
  print_tm "T44" "%a%a%a%b" "aaaaaaaaaaaaaaaaaaaa";
  print_tm "T45" "a%z" "az";
  print_tm "T46" "%_" "";
  print_tm "T47" "%_" "x";
  (* ---- Phase A3: bulk limits ---- *)
  let c = create_store () in
  for i = 1 to 55 do
    Message.set_now (Int64.of_int (1000 + i));
    ignore
      (put c
         (make_session
            { (make_args (Printf.sprintf "b%02d" i)) with title = Some "bulk" }))
  done;
  print_ids "B01" (list c ());
  print_ids "B02" (list c ~limit:100 ());
  print_ids "B03" (list c ~order:Asc ~limit:3 ());
  Message.set_now 2000L;
  print_res "B04" (create c ~id:"bchild" ~parentID:"b55" ());
  print_ids "B05" (children c "b55");
  print_ids "B06" (list c ~limit:(max_int / 2) ());
  Printf.printf "B07 count=%d\n" (List.length (list c ~limit:max_int ()));
  (* ---- Phase A4: remove tree / put identity / misc ---- *)
  let d = create_store () in
  let mk_d id now parent =
    Message.set_now now;
    ignore
      (put d (make_session { (make_args id) with parent }))
  in
  mk_d "r1" 100L None;
  mk_d "r3" 200L (Some "r1");
  mk_d "r2" 300L (Some "r1");
  mk_d "r4" 400L (Some "r2");
  mk_d "r5" 500L (Some "r4");
  mk_d "r6" 600L None;
  Session_execution.set_owner [ "r4" ];
  print_ids "R00" (children d "r1");
  print_res_unit "R01" (remove d "r1");
  print_log "R01";
  print_opt "R02" (get d "r2");
  print_ids "R03" (list d ());
  print_res_unit "R04" (remove d "r1");
  print_log "R04";
  print_res_unit "R05" (delete d "r6");
  print_log "R05";
  print_dump "R06" d;
  Session_execution.set_owner [];
  let cy1 = make_session { (make_args "cy1") with parent = Some "cy2" } in
  let cy2 = make_session { (make_args "cy2") with parent = Some "cy1" } in
  ignore (put d cy1);
  ignore (put d cy2);
  print_res_unit "R07" (remove d "cy1");
  print_log "R07";
  print_dump "R08" d;
  let d2 = create_store () in
  Message.set_now 100L;
  print_res "R09" (create d2 ~id:"f1" ());
  print_res "R10" (create d2 ~id:"f2" ());
  print_res_msg "R11" (append_message d2 "f1" (msg "fm1" "user" 3));
  print_res_msg "R12" (append_message d2 "f2" (msg "fm2" "assistant" 4));
  print_owner "R13" (find_message_owner d2 "fm1");
  print_owner "R14" (find_message_owner d2 "fm2");
  print_owner "R15" (find_message_owner d2 "nope");
  let ext1 = make_session { (make_args "ext1") with title = Some "External" } in
  print_opt "R16" (Some (put d2 ext1));
  mark_persisted d2 "ext1";
  print_dump "R17" d2;
  print_opt "R18" (Some (put d2 ext1));
  print_dump "R19" d2;
  let ext1b =
    make_session { (make_args "ext1") with title = Some "Replacement" }
  in
  print_opt "R20" (Some (put d2 ext1b));
  print_dump "R21" d2;
  (match get d2 "ext1" with
   | Some session -> print_same "R22" ext1b session
   | None -> Printf.printf "R22 none\n");
  ext1.Session.title <- Some "Old Mutated";
  print_opt "R23" (get d2 "ext1");
  Message.set_now 700L;
  print_res "R24" (create d2 ~id:"" ~title:"Empty Id" ());
  print_opt "R25" (get d2 "");
  print_res "R26" (create d2 ~id:"emptychild" ~parentID:"" ());
  print_ids "R27" (children d2 "");
  print_ids "R28" (list d2 ~parent:Root ());
  let e = create_store () in
  List.iter
    (fun id ->
      Message.set_now 100L;
      ignore (put e (make_session (make_args id))))
    [ "a"; "A"; "a1"; "a10"; "a2" ];
  print_ids "R29" (list e ());
  print_ids "R30" (list e ~order:Asc ());
  Message.set_now (-50L);
  ignore (put e (make_session (make_args "n1")));
  Message.set_now (-100L);
  ignore (put e (make_session (make_args "n2")));
  print_ids "R31" (list e ~order:Asc ());
  print_ids "R32" (list e ());
  mark_persisted d2 "missing";
  forget d2 "missing";
  print_opt "R33" (cached d2 "missing");
  print_dump "R34" d2;
  print_log "R35";
  (* ---- Phase B: backend store ---- *)
  be_seed
    (make_session
       {
         (make_args "bs1") with
         title = Some "Backend One";
         project = Some "bp";
         location = Some ("/bd", None);
         created = Some 400L;
         updated = Some 500L;
         msgs = [ msg "bm1" "user" 100; msg "bm2" "assistant" 200 ];
       });
  be_seed
    (make_session
       {
         (make_args "bs2") with
         title = Some "Backend Two";
         parent = Some "bs1";
         project = Some "bp2";
         location = Some ("/bd2", Some "bws");
         subpath = Some "bsub2";
         metadata = Some [ ("bk", Json.String "bv") ];
         created = Some 450L;
         updated = Some 600L;
         msgs = [ msg "bm3" "user" 10 ];
       });
  be_seed
    (make_session
       {
         (make_args "bs3") with
         title = Some "Other";
         subpath = Some "bsub";
         created = Some 650L;
         updated = Some 700L;
         msgs = [ msg "bm4" "user" 1000 ];
       });
  be_seed
    (make_session
       {
         (make_args "bs4") with
         title = Some "Archived One";
         created = Some 750L;
         updated = Some 800L;
         archived = Some 900L;
       });
  be_seed
    (make_session
       {
         (make_args "bs5") with
         title = Some "Deep";
         parent = Some "bs2";
         created = Some 350L;
         updated = Some 400L;
         msgs = [ msg "bm5" "system" 5 ];
       });
  be_seed
    (make_session
       {
         (make_args "bs6") with
         title = Some "Backend Six";
         created = Some 540L;
         updated = Some 550L;
         msgs = [ msg "bm6" "user" 50 ];
       });
  let f = create_store () in
  set_backend f backend;
  print_sessions "B10" (list f ());
  print_log "B11";
  let g_bs1 = get f "bs1" in
  print_opt "B12" g_bs1;
  print_log "B13";
  (match (g_bs1, get f "bs1") with
   | Some first, Some second -> print_same "B14" first second
   | _ -> Printf.printf "B14 none\n");
  print_log "B15";
  print_opt "B16" (get f "ghost");
  print_log "B17";
  print_opt "B18" (get_metadata f "bs3");
  print_bool "B19" (is_cached f "bs3");
  print_log "B20";
  print_opt "B21" (get f "bs3");
  print_log "B22";
  print_dump "B23" f;
  (match g_bs1 with
   | Some session -> print_est "B24" session
   | None -> ());
  Message.set_now 1000L;
  print_res_msg "B25" (append_message f "bs1" (msg "bmX" "user" 30));
  print_res_msgs "B26" (messages f "bs1" ());
  (match g_bs1 with
   | Some session -> session.Session.title <- Some "Mutated Backend"
   | None -> ());
  print_ids "B27" (list f ~search:"mutated" ());
  print_log "B28";
  print_ids "B29" (list f ~search:"backend one" ());
  print_log "B30";
  print_ids "B31" (list f ~limit:2 ());
  print_log "B32";
  Message.set_now 1100L;
  print_res "B33" (create f ~id:"bc1" ~parentID:"bs2" ());
  print_bool "B34" (is_cached f "bs2");
  print_log "B35";
  print_res "B36" (create f ~id:"bs4" ~title:"Nope" ());
  print_log "B37";
  print_res "B38" (create f ~id:"bcx" ~parentID:"ghostp" ());
  print_log "B39";
  Message.set_now 1200L;
  print_res_msg "B40" (append_message f "bs5" (msg "bmY" "assistant" 7));
  print_log "B41";
  print_be "B42";
  forget f "bs3";
  Message.set_now 1300L;
  print_res "B43" (update f "bs3" ~title:"Other Updated" ());
  print_log "B44";
  print_opt "B45" (load_uncached f "bs2");
  print_bool "B46" (is_cached f "bs2");
  print_log "B47";
  (match (g_bs1, load_uncached f "bs1") with
   | Some first, Some second -> print_same "B48" first second
   | _ -> Printf.printf "B48 none\n");
  print_log "B49";
  print_opt "B50" (load_uncached f "ghost");
  print_log "B51";
  print_owner "B52" (find_message_owner f "bm4");
  print_log "B53";
  forget f "bs3";
  print_owner "B54" (find_message_owner f "bm4");
  print_log "B55";
  print_owner "B56" (find_message_owner f "bmY");
  print_log "B57";
  print_owner "B58" (find_message_owner f "nope");
  print_log "B59";
  for i = 1 to 10 do
    be_seed
      (make_session
         {
           (make_args (Printf.sprintf "fr%02d" i)) with
           title = Some "fetch";
           created = Some (Int64.of_int (i * 100));
           updated = Some (Int64.of_int (i * 100));
         })
  done;
  let g_fr10 = get f "fr10" in
  print_opt "B60" g_fr10;
  (match g_fr10 with
   | Some session -> session.Session.time_updated <- 1L
   | None -> ());
  print_log "B61";
  print_ids "B62" (list f ~search:"fetch" ~limit:3 ());
  print_log "B63";
  print_ids "B64" (list f ~search:"fetch" ~limit:10 ());
  print_log "B65";
  print_res_unit "B66" (remove f "bs1");
  print_log "B67";
  print_be "B68";
  print_opt "B69" (get f "bs2");
  print_log "B70";
  print_ids "B71" (list f ~search:"backend" ());
  print_log "B72";
  print_res_unit "B73" (remove f "ghost");
  print_log "B74";
  let g = create_store () in
  set_backend g backend;
  print_opt "B75" (get g "bs3");
  print_log "B76";
  print_opt "B77" (get f "bs3");
  print_log "B78";
  print_dump "B79" f;
  (* ---- Phase C: hydrate LRU ---- *)
  be_seed
    (make_session
       {
         (make_args "e1") with
         title = Some "E1";
         created = Some 100L;
         updated = Some 100L;
         msgs = [ msg "em1" "user" 100 ];
       });
  be_seed
    (make_session
       {
         (make_args "e2") with
         title = Some "E2";
         created = Some 200L;
         updated = Some 200L;
         msgs = [ msg "em2" "user" 200 ];
       });
  be_seed
    (make_session
       {
         (make_args "e3") with
         title = Some "E3";
         created = Some 300L;
         updated = Some 300L;
         msgs = [ msg "em3" "user" 300 ];
       });
  be_seed
    (make_session
       {
         (make_args "e4") with
         title = Some "E4";
         created = Some 400L;
         updated = Some 400L;
         msgs = [ msg "em4" "user" 400 ];
       });
  be_seed
    (make_session
       {
         (make_args "e5") with
         title = Some "E5";
         created = Some 500L;
         updated = Some 500L;
       });
  let h = create_store () in
  set_backend h backend;
  set_cache_limits h ~max_hydrated:2 ~max_hydrated_bytes:100000000;
  let h_e1 = get h "e1" in
  print_opt "C01" h_e1;
  let h_e2 = get h "e2" in
  print_opt "C02" h_e2;
  print_dump "C03" h;
  print_log "C04";
  print_opt "C05" (get h "e3");
  print_dump "C06" h;
  print_log "C07";
  print_opt "C08" (get h "e2");
  print_opt "C09" (get h "e4");
  print_dump "C10" h;
  print_log "C11";
  print_opt "C12" (get h "e1");
  print_dump "C13" h;
  print_log "C14";
  print_res_msgs "C15" (messages h "e1" ());
  (match (h_e2, cached h "e2") with
   | Some first, Some second ->
       print_same "C16" first second;
       print_opt "C17" (Some second)
   | _ -> Printf.printf "C16 none\n");
  print_dump "C18" h;
  (match h_e2 with
   | Some session -> session.Session.title <- Some "E2 Shell"
   | None -> ());
  print_opt "C19" (get h "e2");
  print_dump "C20" h;
  print_log "C21";
  let h_e4 = cached h "e4" in
  print_opt "C22" h_e4;
  Message.set_now 2000L;
  (match h_e4 with
   | Some session -> ignore (Session.add_message session (msg "emX" "user" 10))
   | None -> ());
  print_opt "C23" (get h "e4");
  print_res_msgs "C24" (messages h "e4" ~order:Asc ());
  print_dump "C25" h;
  print_log "C26";
  let h_e1b = cached h "e1" in
  print_opt "C27" h_e1b;
  Message.set_now 2100L;
  (match h_e1b with
   | Some session ->
       ignore (Session.add_message session (msg "em1" "assistant" 999))
   | None -> ());
  print_opt "C28" (get h "e1");
  print_res_msgs "C29" (messages h "e1" ~order:Asc ());
  print_dump "C30" h;
  print_log "C31";
  Message.set_now 3000L;
  print_res "C32" (create h ~id:"d1" ~title:"Draft" ());
  print_res_msg "C33" (append_message h "d1" (msg "dm1" "user" 500));
  print_opt "C34" (get h "e5");
  print_opt "C35" (get h "e3");
  print_dump "C36" h;
  print_log "C37";
  mark_persisted h "d1";
  print_opt "C38" (get h "e2");
  print_dump "C39" h;
  print_log "C40";
  print_opt "C41" (get h "d1");
  print_bool "C42" (is_cached h "d1");
  print_opt "C43" (cached h "d1");
  print_log "C44";
  print_opt "C45" (get h "e3");
  (match get h "e3" with
   | Some session -> session.Session.title <- Some "E3 Dirty"
   | None -> ());
  print_opt "C46" (get h "e5");
  print_opt "C47" (get h "e4");
  print_dump "C48" h;
  print_log "C49";
  print_be "C50";
  print_opt "C51" (get h "e3");
  print_log "C52";
  save_fail_ids := [ "e4" ];
  print_opt "C53" (get h "e4");
  (match get h "e4" with
   | Some session -> session.Session.title <- Some "E4 Dirty"
   | None -> ());
  print_opt "C54" (get h "e1");
  print_opt "C55" (get h "e2");
  print_dump "C56" h;
  print_log "C57";
  save_fail_ids := [];
  print_opt "C58" (get h "e5");
  print_opt "C59" (get h "e3");
  print_dump "C60" h;
  print_log "C61";
  print_opt "C62" (get h "e4");
  print_log "C63";
  Session_execution.set_active [ "e1" ];
  print_opt "C64" (get h "e1");
  print_opt "C65" (get h "e2");
  print_opt "C66" (get h "e5");
  print_dump "C67" h;
  print_log "C68";
  Session_execution.set_active [];
  print_opt "C69" (get h "e3");
  print_opt "C70" (get h "e4");
  print_dump "C71" h;
  print_log "C72";
  (* byte cap *)
  be_seed
    (make_session
       {
         (make_args "big1") with
         title = Some "Big1";
         created = Some 100L;
         updated = Some 100L;
         msgs = [ msg "b1m" "user" 1000 ];
       });
  be_seed
    (make_session
       {
         (make_args "big2") with
         title = Some "Big2";
         created = Some 200L;
         updated = Some 200L;
         msgs = [ msg "b2m" "user" 100 ];
       });
  be_seed
    (make_session
       {
         (make_args "big3") with
         title = Some "Big3";
         created = Some 300L;
         updated = Some 300L;
         msgs = [ msg "b3m" "user" 200 ];
       });
  be_seed
    (make_session
       {
         (make_args "small") with
         title = Some "Small";
         created = Some 400L;
         updated = Some 400L;
         msgs = [ msg "sm" "user" 0 ];
       });
  let i_store = create_store () in
  set_backend i_store backend;
  set_cache_limits i_store ~max_hydrated:100 ~max_hydrated_bytes:1000;
  print_opt "C73" (get i_store "big1");
  print_dump "C74" i_store;
  print_opt "C75" (get i_store "big2");
  print_dump "C76" i_store;
  print_opt "C77" (get i_store "big3");
  print_opt "C78" (get i_store "small");
  print_dump "C79" i_store;
  print_opt "C80" (get i_store "big1");
  print_dump "C81" i_store;
  print_log "C82";
  Message.set_now 9000L;
  print_res_msg "C83" (append_message i_store "big1" (msg "huge" "user" 5000));
  Printf.printf "C84 hydrated_bytes=%d\n" (hydrated_bytes i_store);
  print_dump "C85" i_store;
  print_opt "C86" (get i_store "big2");
  print_dump "C87" i_store;
  print_log "C88";
  print_opt "C89" (get i_store "big1");
  print_dump "C90" i_store;
  print_log "C91";
  print_res_msgs "C92" (messages i_store "big1" ~order:Asc ());
  (* max_hydrated 0 and lowered limits *)
  let j = create_store () in
  set_backend j backend;
  set_cache_limits j ~max_hydrated:0 ~max_hydrated_bytes:100000000;
  print_opt "C93" (get j "e1");
  print_dump "C94" j;
  print_opt "C95" (get j "e2");
  print_dump "C96" j;
  print_log "C97";
  set_cache_limits j ~max_hydrated:5 ~max_hydrated_bytes:100000000;
  print_opt "C98" (get j "e3");
  print_opt "C99" (get j "e4");
  print_opt "C100" (get j "e5");
  print_dump "C101" j;
  set_cache_limits j ~max_hydrated:1 ~max_hydrated_bytes:100000000;
  print_dump "C102" j;
  print_opt "C103" (get j "e1");
  print_dump "C104" j;
  print_log "C105";
  (* refill failure via external row deletion *)
  be_delete_row "e5";
  print_opt "C106" (get j "e5");
  print_bool "C107" (is_cached j "e5");
  print_opt "C108" (cached j "e5");
  print_opt "C109" (get_metadata j "e5");
  print_log "C110";
  forget j "e5";
  print_opt "C111" (get j "e5");
  print_log "C112";
  (* fingerprint %g surface *)
  let fp1 = make_session (make_args "fp1") in
  List.iter
    (fun cost ->
      fp1.Session.cost <- cost;
      print_est "C113" fp1)
    [
      0.;
      -0.;
      1.5;
      2.25;
      0.1;
      0.30000000000000004;
      1234567.;
      0.000012345;
      999999.5;
      1000000.;
      1e20;
      1e-5;
      123456.7;
      5e-324;
      1.7976931348623157e308;
      1. /. 0.;
      -1. /. 0.;
      0. /. 0.;
      Int64.float_of_bits 0x7ff8000000000000L;
      -1.5;
      100.;
    ];
  fp1.Session.cost <- 0.;
  fp1.Session.messages_rev <- [ msg "a" "u" 0 ];
  print_est "C114" fp1;
  fp1.Session.messages_rev <- [ msg "12345678" "12345678" 8 ];
  print_est "C115" fp1;
  fp1.Session.messages_rev <-
    [ msg "x" "y" 7; msg "longer-id" "assistant" 100; msg "z" "user" 9 ];
  print_est "C116" fp1;
  fp1.Session.title <- Some "T|pipe";
  fp1.Session.agent <- Some "ag";
  fp1.Session.model <-
    Some { Message.id = "mm"; providerID = "pp"; variant = Some "v" };
  fp1.Session.time_archived <- Some 42L;
  fp1.Session.time_updated <- 777L;
  print_est "C117" fp1;
  (* %g-clean eviction *)
  be_seed
    (make_session
       {
         (make_args "g1") with
         title = Some "G1";
         cost = 1.;
         created = Some 100L;
         updated = Some 100L;
         msgs = [ msg "gm" "user" 10 ];
       });
  be_seed
    (make_session
       {
         (make_args "g2") with
         title = Some "G2";
         created = Some 200L;
         updated = Some 200L;
         msgs = [ msg "gm2" "user" 10 ];
       });
  let k = create_store () in
  set_backend k backend;
  set_cache_limits k ~max_hydrated:1 ~max_hydrated_bytes:100000000;
  let k_g1 = get k "g1" in
  print_opt "C118" k_g1;
  (match k_g1 with
   | Some session -> session.Session.cost <- 1.0000001
   | None -> ());
  print_opt "C119" (get k "g2");
  print_dump "C120" k;
  print_log "C121";
  print_be "C122";
  print_opt "C123" (get k "g1");
  print_dump "C124" k;
  print_log "C125";
  (* ---- Phase D: misc edges ---- *)
  print_ids "D01" (list f ~limit:(max_int / 2) ());
  print_log "D02";
  print_ids "D03" (list f ~limit:((max_int / 2) - 1) ());
  print_log "D04";
  print_ids "D05" (children f "bs3");
  print_log "D06";
  print_res_msgs "D07" (messages f "bs1" ~limit:max_int ());
  let cmp_a =
    make_session { (make_args "b") with updated = Some 100L }
  in
  let cmp_b =
    make_session { (make_args "a") with updated = Some 100L }
  in
  let cmp_c =
    make_session { (make_args "a") with updated = Some 200L }
  in
  Printf.printf "D08 cmp=%d,%d,%d,%d,%d,%d\n"
    (sign (compare_sessions Asc cmp_a cmp_b))
    (sign (compare_sessions Desc cmp_a cmp_b))
    (sign (compare_sessions Asc cmp_b cmp_a))
    (sign (compare_sessions Asc cmp_b cmp_c))
    (sign (compare_sessions Desc cmp_b cmp_c))
    (sign (compare_sessions Asc cmp_b cmp_b));
  be_seed
    (make_session
       {
         (make_args "ses_000003") with
         title = Some "Seeded Auto";
         created = Some 100L;
         updated = Some 100L;
       });
  let m = create_store () in
  set_backend m backend;
  Message.set_now 5000L;
  print_res "D09" (create m ~title:"Fresh" ());
  print_log "D10";
  print_res "D11" (create m ~title:"Fresh Two" ());
  print_log "D12";
  Message.set_now 6000L;
  print_res "D13" (update m "bs4" ~archived:true ());
  print_log "D14";
  (* put replacing an evicted entry *)
  print_opt "D15" (get k "g2");
  print_dump "D16" k;
  let g1_new =
    make_session
      {
        (make_args "g1") with
        title = Some "G1 New Object";
        created = Some 300L;
        updated = Some 300L;
        msgs = [ msg "nm" "user" 1 ];
      }
  in
  print_opt "D17" (Some (put k g1_new));
  print_dump "D18" k;
  print_log "D19";
  print_opt "D20" (get k "g1");
  print_log "D21";
  (* list / messages / owner over evicted shells *)
  let n = create_store () in
  set_backend n backend;
  set_cache_limits n ~max_hydrated:1 ~max_hydrated_bytes:100000000;
  print_opt "D22" (get n "e2");
  (match get n "e2" with
   | Some session -> session.Session.title <- Some "Shell Title"
   | None -> ());
  print_opt "D23" (get n "e1");
  print_dump "D24" n;
  print_log "D25";
  print_ids "D26" (list n ~search:"shell" ());
  print_log "D27";
  print_sessions "D28" (list n ~search:"shell" ());
  print_log "D29";
  print_owner "D30" (find_message_owner n "em2");
  print_log "D31";
  (match cached n "e2" with
   | Some session ->
       Message.set_now 7000L;
       ignore (Session.add_message session (msg "emZ" "user" 3))
   | None -> ());
  print_owner "D32" (find_message_owner n "emZ");
  print_log "D33";
  print_res_msgs "D34" (messages n "e2" ~order:Asc ());
  print_log "D35";
  print_dump "D36" n;
  print_opt "D37" (load_uncached n "e1");
  print_dump "D38" n;
  print_log "D39";
  print_opt "D40" (get_metadata n "e1");
  print_log "D41";
  (* backend cycle remove *)
  be_seed
    (make_session
       {
         (make_args "bcy1") with
         parent = Some "bcy2";
         created = Some 100L;
         updated = Some 100L;
       });
  be_seed
    (make_session
       {
         (make_args "bcy2") with
         parent = Some "bcy1";
         created = Some 200L;
         updated = Some 200L;
       });
  let p = create_store () in
  set_backend p backend;
  print_res_unit "D42" (remove p "bcy1");
  print_log "D43";
  print_be "D44";
  print_opt "D45" (get p "bcy2");
  print_log "D46";
  (* no-backend store cannot see backend rows *)
  let q = create_store () in
  print_opt "D47" (get q "bs3");
  print_ids "D48" (list q ());
  print_opt "D49" (load_uncached q "bs3");
  print_opt "D50" (get_metadata q "bs3");
  print_owner "D51" (find_message_owner q "bm4");
  print_res_unit "D52" (remove q "bs3");
  print_log "D53";
  (* negative cache limits *)
  let r = create_store () in
  set_backend r backend;
  set_cache_limits r ~max_hydrated:(-1) ~max_hydrated_bytes:(-5);
  print_opt "D54" (get r "e1");
  print_opt "D55" (get r "e2");
  print_dump "D56" r;
  print_log "D57";
  (* create inheriting from an evicted cached parent *)
  print_opt "D58" (get n "e3");
  print_dump "D59" n;
  Message.set_now 8000L;
  print_res "D60" (create n ~id:"e3child" ~parentID:"e3" ());
  print_log "D61";
  print_dump "D62" n;
  print_log "D63";
  Message.set_now 8050L;
  print_res "D64" (create n ~id:"e3child2" ~parentID:"e3" ());
  print_log "D65";
  Message.set_now 8100L;
  print_res "D66" (update n "e3" ~title:"E3 Again" ());
  print_log "D67";
  print_dump "D68" n;
  Message.set_now 8200L;
  print_res_msg "D69" (append_message n "e2" (msg "emW" "user" 11));
  print_log "D70";
  print_dump "D71" n;
  (match cached n "e3" with
   | Some shell -> print_opt "D72" (Some (put n shell))
   | None -> Printf.printf "D72 none\n");
  print_dump "D73" n;
  print_log "D74";
  print_res "D75" (create n ~id:"e2" ~title:"Nope" ());
  print_log "D76";
  be_seed
    (make_session
       {
         (make_args "rogue1") with
         title = Some "Rogue";
         created = Some 9000L;
         updated = Some 9999L;
         msgs = [ msg "rm1" "user" 1 ];
       });
  rogue_flag := true;
  print_ids "D77" (list f ~search:"backend" ());
  print_log "D78";
  print_ids "D79" (list f ~search:"rogue" ());
  print_log "D80";
  print_ids "D81" (list f ~limit:3 ());
  print_log "D82";
  rogue_flag := false;
  print_ids "D83" (list f ~archived:true ());
  print_log "D84";
  print_ids "D85" (list f ~archived:false ());
  print_log "D86";
  forget n "e1";
  print_dump "D87" n;
  print_opt "D88" (get n "e1");
  print_log "D89";
  print_dump "D90" n;
  print_log "D91"
