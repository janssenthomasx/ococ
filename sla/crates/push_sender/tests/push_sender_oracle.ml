(* Oracle for push_sender: drives the real lib/push_sender.ml
   with real lib/json.ml, the Tui_util codepoint face
   (tui_util_stub.ml, verbatim) and real lib/push_crypto.ml
   (machine_link_stub.ml / provider_bedrock_stub.ml verbatim
   segments, random_bytes pinned to zero bytes so sealed boxes
   are reproducible; G189). targets/kv/post/session lookup/
   send/clear/hook/clock are scripted from the same fact table
   as push_sender_harness.sla. *)

open Push_sender

let out s = print_endline s
let esc s = Json.to_string (Json.String s)
let rep s n = String.concat "" (List.init n (fun _ -> s))
let bytes_of ints =
  String.init (List.length ints) (fun i -> Char.chr (List.nth ints i))

let jstr s = Json.String s
let jnum i = Json.Number (string_of_int i)
let jbool b = Json.Bool b
let jarr xs = Json.Array xs
let jobj fs = Json.Object fs

(* ---------- scripted world ---------- *)

let paused = ref false
let target_rows : (string * target) list ref = ref []
let devices : target list ref = ref []
let kv : (string * Json.t) list ref = ref []
let post_script : int list ref = ref []
let post_idx = ref 0
let last_post_body = ref ""
let sessions : session_info list ref = ref []
let has_devices = ref true
let now = ref 0
let hook_mode = ref 0
let hook_clear = ref false
let hook_title : string option ref = ref None
let hook_body : string option ref = ref None
let hook_attention = ref (-1)
let hook_data : Json.t option ref = ref None
let wire = ref 0
let watcher_ref : watcher option ref = ref None

let kv_get key = List.assoc_opt key !kv

let kv_set key value =
  out ("KVSET " ^ key ^ " " ^ Json.to_string value);
  if List.mem_assoc key !kv then
    kv :=
      List.map (fun (k, v) -> if k = key then (k, value) else (k, v)) !kv
  else kv := !kv @ [ (key, value) ]

let kv_remove key =
  out ("KVRM " ^ key);
  kv := List.filter (fun (k, _) -> k <> key) !kv

let kv_scan prefix =
  List.filter
    (fun (k, _) ->
      String.length k >= String.length prefix
      && String.sub k 0 (String.length prefix) = prefix)
    !kv

let post ~url ~body =
  out ("POST " ^ url ^ " " ^ body);
  last_post_body := body;
  let v =
    if !post_idx < List.length !post_script then begin
      let v = List.nth !post_script !post_idx in
      incr post_idx;
      v
    end
    else 200
  in
  if v < 0 then Error "transport" else Ok v

let env : env =
  {
    paused = (fun () -> !paused);
    targets =
      (fun ~session_id ->
        List.filter_map
          (fun (sid, t) -> if sid = session_id then Some t else None)
          !target_rows);
    device =
      (fun device_id ->
        List.find_opt (fun (t : target) -> t.device_id = device_id) !devices);
    kv_get;
    kv_set;
    kv_remove;
    kv_scan;
    post;
    remove_gone =
      (fun ~device_id ~callback_url ->
        out ("GONE " ^ device_id ^ " " ^ callback_url));
    sleep_ms = (fun ms -> out ("SLEEP " ^ string_of_int ms));
  }

let notif_summary (n : notification) =
  "WSEND " ^ n.id ^ "|" ^ n.type_ ^ "|" ^ n.session_id ^ "|" ^ n.directory
  ^ "|" ^ string_of_int n.time ^ "|" ^ n.title ^ "|" ^ n.body ^ "|"
  ^ (if n.attention then "1" else "0")
  ^ "|" ^ Json.to_string n.data

let watcher_env : watcher_env =
  {
    has_devices = (fun () -> !has_devices);
    lookup =
      (fun id -> List.find_opt (fun (s : session_info) -> s.id = id) !sessions);
    send =
      (fun n -> if !wire = 1 then send env n else out (notif_summary n));
    clear =
      (fun ~ids ~time ->
        if !wire = 1 then clear env ~ids ~time
        else
          out
            ("WCLEAR " ^ string_of_int time ^ " " ^ String.concat "," ids));
    hook =
      (if !hook_mode = 0 then None
       else
         Some
           (fun (n : notification) ->
             out ("HOOK " ^ n.id);
             if !hook_clear then begin
               match !watcher_ref with
               | Some w -> clear_ids w ~ids:[ n.id ] ~time:!now
               | None -> ()
             end;
             match !hook_mode with
             | 1 ->
                 let edited =
                   {
                     n with
                     title = Option.value !hook_title ~default:n.title;
                     body = Option.value !hook_body ~default:n.body;
                     attention =
                       (match !hook_attention with
                        | 0 -> false
                        | 1 -> true
                        | _ -> n.attention);
                     data = Option.value !hook_data ~default:n.data;
                   }
                 in
                 Ok (Some edited)
             | 2 -> Ok None
             | _ -> Error "hook failed"));
    now_ms = (fun () -> !now);
  }

(* watcher_env.hook is fixed at construction; rebuild the
   watcher whenever hook scripting changes. *)
let make_watcher_fresh () =
  let hook =
    if !hook_mode = 0 then None
    else
      Some
        (fun (n : notification) ->
          out ("HOOK " ^ n.id);
          if !hook_clear then begin
            match !watcher_ref with
            | Some w -> clear_ids w ~ids:[ n.id ] ~time:!now
            | None -> ()
          end;
          match !hook_mode with
          | 1 ->
              let edited =
                {
                  n with
                  title = Option.value !hook_title ~default:n.title;
                  body = Option.value !hook_body ~default:n.body;
                  attention =
                    (match !hook_attention with
                     | 0 -> false
                     | 1 -> true
                     | _ -> n.attention);
                  data = Option.value !hook_data ~default:n.data;
                }
              in
              Ok (Some edited)
          | 2 -> Ok None
          | _ -> Error "hook failed")
  in
  let w = make_watcher { watcher_env with hook } in
  watcher_ref := Some w;
  w

let reset () =
  paused := false;
  target_rows := [];
  devices := [];
  kv := [];
  post_script := [];
  post_idx := 0;
  last_post_body := "";
  sessions := [];
  has_devices := true;
  now := 0;
  hook_mode := 0;
  hook_clear := false;
  hook_title := None;
  hook_body := None;
  hook_attention := -1;
  hook_data := None;
  wire := 0;
  watcher_ref := None

let target ?(level = "all") ?(paused = false) ?(secret = "") ?url device_id =
  {
    device_id;
    callback_url =
      (match url with Some u -> u | None -> "https://cb/" ^ device_id);
    secret;
    level;
    paused;
  }

let secret_ok = "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="
let secret_short = "AAAAAAAAAAAAAAAAAAAAAA=="

let add_target session_id t =
  target_rows := !target_rows @ [ (session_id, t) ];
  devices := !devices @ [ t ]

let notif ?(id = "n1") ?(type_ = "turn") ?(session_id = "s1")
    ?(directory = "/d") ?(time = 42) ?(title = "T") ?(body = "B")
    ?(attention = false) data =
  { id; type_; session_id; directory; time; title; body; data; attention }

let open_last ~secret ~id =
  match Json.parse !last_post_body with
  | Ok (Json.Object fields) -> (
      match List.assoc_opt "box" fields with
      | Some (Json.String box) -> (
          match Push_crypto.open_sealed ~secret ~id box with
          | Some plain -> out ("OPEN " ^ plain)
          | None -> out "OPEN NONE")
      | _ -> out "OPEN NOBOX")
  | _ -> out "OPEN NOPARSE"

let session ?parent ?(title = "") ?(directory = "/d") ?last_text
    ?last_message_id ?(background = []) ?(subagent_running = false) id =
  {
    id;
    parent_id = parent;
    title;
    directory;
    last_text;
    last_message_id;
    background;
    subagent_running;
  }

let std_sessions () =
  sessions :=
    [
      session ~title:"Alpha" ~directory:"/a"
        ~last_text:"  hello world \n" ~last_message_id:"m1"
        ~background:[ ("build", 2); ("test", 1) ] "s1";
      session ~parent:"s1" ~title:"Child" ~directory:"/a"
        ~last_text:"child text" ~last_message_id:"m2" "s2";
      session ~parent:"s2" ~title:"Grand" ~directory:"/a" "s3";
      session ~title:"" ~directory:"/d4" ~last_text:"   \t\n " "s4";
      session ~title:"Sub" ~directory:"/d5" ~last_text:"sub text"
        ~last_message_id:"m5" ~subagent_running:true "s5";
      session ~title:"Long" ~directory:"/d6" ~last_text:(rep "x" 600) "s6";
      session ~parent:"cycB" ~title:"CycA" ~directory:"/c" ~last_text:"cyc"
        "cycA";
      session ~parent:"cycA" ~title:"CycB" ~directory:"/c" ~last_text:"cycb"
        "cycB";
      session ~parent:"ghost" ~title:"Orph" ~directory:"/o"
        ~last_text:"orph" "orphan";
      session ~title:"Zero" ~directory:"/d7" ~background:[ ("x", 0) ] "s7";
      session ~title:"FF" ~directory:"/d8" ~last_text:"\012\012 hi \012" "s8";
    ]

let done_ name = out ("DONE " ^ name)

(* ---------- S1: code points ---------- *)

let cp_probe name s =
  let parts = codepoint_strings s in
  out
    ("CP " ^ name ^ " " ^ string_of_int (List.length parts) ^ " "
    ^ String.concat "," (List.map esc parts))

let section_codepoints () =
  out "== codepoints";
  let e_acute = bytes_of [ 0xC3; 0xA9 ] in
  let emoji = bytes_of [ 0xF0; 0x9F; 0x98; 0x80 ] in
  cp_probe "ascii" "hello";
  cp_probe "empty" "";
  cp_probe "e-acute" ("h" ^ e_acute ^ "llo");
  cp_probe "emoji" ("a" ^ emoji ^ "b");
  cp_probe "combining" ("e" ^ bytes_of [ 0xCC; 0x81 ] ^ "x");
  cp_probe "invalid" (bytes_of [ 0xFF; 0xFE; 0x20; 0x61 ]);
  cp_probe "overlong" (bytes_of [ 0xC0; 0x80 ]);
  cp_probe "surrogate" (bytes_of [ 0xED; 0xA0; 0x80 ]);
  cp_probe "trunc3" (bytes_of [ 0xE2; 0x82 ]);
  cp_probe "trunc4" ("ab" ^ bytes_of [ 0xF0; 0x9F ]);
  cp_probe "toobig" (bytes_of [ 0xF4; 0x90; 0x80; 0x80 ]);
  cp_probe "maxvalid" (bytes_of [ 0xF4; 0x8F; 0xBF; 0xBF ]);
  cp_probe "e0-overlong" (bytes_of [ 0xE0; 0x80; 0x80 ]);
  cp_probe "ed-valid" (bytes_of [ 0xED; 0x9F; 0xBF ]);
  cp_probe "f0-overlong" (bytes_of [ 0xF0; 0x80; 0x80; 0x80 ]);
  cp_probe "cont-alone" (bytes_of [ 0x80; 0x80 ]);
  cp_probe "control" (bytes_of [ 0x01; 0x1F; 0x7F ]);
  cp_probe "zwj"
    (bytes_of
       [ 0xF0; 0x9F; 0x91; 0xA8; 0xE2; 0x80; 0x8D; 0xF0; 0x9F; 0x91; 0xA9;
         0xE2; 0x80; 0x8D; 0xF0; 0x9F; 0x91; 0xA7 ]);
  cp_probe "flag"
    (bytes_of [ 0xF0; 0x9F; 0x87; 0xAB; 0xF0; 0x9F; 0x87; 0xB7 ]);
  cp_probe "mixed" ("A" ^ e_acute ^ emoji ^ bytes_of [ 0xFF ] ^ "Z");
  let take_probe name s ks =
    List.iter
      (fun k ->
        out
          ("TAKE " ^ name ^ " " ^ string_of_int k ^ " "
          ^ esc (take_codepoints k s));
        out
          ("LAST " ^ name ^ " " ^ string_of_int k ^ " "
          ^ esc (last_codepoints k s)))
      ks
  in
  take_probe "mixed" ("A" ^ e_acute ^ emoji ^ bytes_of [ 0xFF ] ^ "Z")
    [ 0; 1; 2; 5; 100 ];
  take_probe "invalid" (bytes_of [ 0xFF; 0xFE; 0x20; 0x61 ]) [ 1; 3 ];
  take_probe "ascii" "hello" [ 3; 5; 6 ];
  let cap_probe name s = out ("CAP " ^ name ^ " " ^ esc (capped_body s)) in
  cap_probe "a199" (rep "a" 199);
  cap_probe "a200" (rep "a" 200);
  cap_probe "a201" (rep "a" 201);
  cap_probe "a250" (rep "a" 250);
  cap_probe "emoji201" (rep emoji 201);
  cap_probe "eacute201" (rep e_acute 201);
  cap_probe "mixed210" (rep "a" 150 ^ rep emoji 60);
  cap_probe "invalid201" (rep (bytes_of [ 0xFF ]) 201);
  cap_probe "short" "hi";
  done_ "codepoints"

(* ---------- S2: shorten ---------- *)

let section_shorten () =
  out "== shorten";
  let e_acute = bytes_of [ 0xC3; 0xA9 ] in
  let emoji = bytes_of [ 0xF0; 0x9F; 0x98; 0x80 ] in
  let probe text needed =
    out
      ("SH " ^ esc text ^ " " ^ string_of_int needed ^ " "
      ^ (match shorten text needed with
         | Some s -> esc s
         | None -> "NONE"))
  in
  probe "abcdef" 0;
  probe "abcdef" 1;
  probe "abcdef" 3;
  probe "abcdef" 10;
  probe "abcd" 0;
  probe "ab" 0;
  probe "" 0;
  probe "a" 0;
  probe (rep e_acute 4) 2;
  probe (rep e_acute 4) 5;
  probe (rep emoji 4) 5;
  probe (rep emoji 4) 12;
  probe "a\"b\"c" 2;
  probe "a\\b\\c" 2;
  probe "a\nb\nc" 2;
  probe (bytes_of [ 1; 1; 1; 1 ]) 5;
  probe "hello world" 100;
  probe e_acute 0;
  probe ("ab" ^ e_acute) 1;
  probe ("abcd" ^ e_acute) 1;
  probe (bytes_of [ 0xFF; 0xFF; 0xFF; 0xFF ]) 4;
  done_ "shorten"

(* ---------- S3: message_json ladder ---------- *)

let msg_probe name ?(directory = true) n =
  let text = message_json ~directory n in
  out ("MSG " ^ name ^ " " ^ string_of_int (String.length text) ^ " " ^ text)

let section_message () =
  out "== message";
  let e_acute = bytes_of [ 0xC3; 0xA9 ] in
  let emoji = bytes_of [ 0xF0; 0x9F; 0x98; 0x80 ] in
  msg_probe "m01" (notif (jobj [ ("a", jnum 1) ]));
  msg_probe "m02a" (notif (jarr [ jnum 1; jnum 2 ]));
  msg_probe "m02b" (notif (jstr "x"));
  msg_probe "m02c" (notif Json.Null);
  msg_probe "m02d" (notif (jnum 5));
  msg_probe "m03" (notif ~body:(rep "a" 250) (jobj []));
  msg_probe "m04" (notif ~body:(rep emoji 210) (jobj []));
  msg_probe "m05"
    (notif ~title:("q\"\\\n" ^ bytes_of [ 1 ] ^ emoji) ~body:"b\t" (jobj []));
  msg_probe "m06" (notif ~attention:true (jobj []));
  msg_probe "m07" ~directory:false (notif (jobj []));
  msg_probe "m08a" (notif ~time:0 (jobj []));
  msg_probe "m08b" (notif ~time:9999999999 (jobj []));
  msg_probe "m08c" (notif ~time:(-5) (jobj []));
  msg_probe "m09"
    (notif (jobj [ ("inlineReply", jstr (rep "x" 3000)); ("keep", jstr "y") ]));
  msg_probe "m10" (notif (jobj [ ("text", jstr (rep "x" 3000)) ]));
  msg_probe "m11"
    (notif
       (jobj
          [ ("inlineReply", jstr (rep "i" 2600)); ("text", jstr (rep "t" 2600)) ]));
  msg_probe "m12" (notif (jobj [ ("inlineReply", jstr "abc") ]));
  msg_probe "m13"
    (notif
       (jobj
          [ ("error", jobj [ ("message", jstr (rep "e" 3000)); ("code", jnum 7) ]);
            ("truncated", jbool false) ]));
  msg_probe "m13b"
    (notif
       (jobj
          [ ("error", jobj [ ("message", jstr (rep "e" 3000)); ("code", jnum 7) ]) ]));
  msg_probe "m14"
    (notif
       (jobj
          [ ("error", jobj [ ("message", jstr "ab") ]);
            ("zzz", jstr (rep "z" 3000)) ]));
  msg_probe "m15"
    (notif (jobj [ ("error", jstr "boom"); ("zzz", jstr (rep "z" 3000)) ]));
  msg_probe "m16"
    (notif
       (jobj
          [ ("error", jobj [ ("message", jnum 42) ]);
            ("zzz", jstr (rep "z" 3000)) ]));
  msg_probe "m17"
    (notif
       (jobj
          [ ("error", jobj [ ("message", jstr (rep e_acute 2000)) ]);
            ("truncated", jbool false) ]));
  msg_probe "m18"
    (notif
       (jobj
          [ ( "resources",
              jarr
                [ jstr (rep "a" 1000); jstr (rep "b" 1000); jstr (rep "c" 1000);
                  jstr (rep "d" 1000) ] ) ]));
  msg_probe "m19"
    (notif
       (jobj
          [ ("resources", jarr [ jstr "ab"; jstr (rep "x" 100) ]);
            ("zzz", jstr (rep "z" 2900)) ]));
  msg_probe "m20"
    (notif
       (jobj
          [ ( "resources",
              jarr
                [ jnum 123; jstr (rep "a" 500);
                  jobj [ ("k", jstr (rep "v" 500)) ]; jstr (rep "b" 3000) ] ) ]));
  msg_probe "m19b"
    (notif
       (jobj
          [ ("resources", jarr [ jstr "ab"; jstr (rep "x" 100) ]);
            ("zzz", jstr (rep "z" 2432)) ]));
  msg_probe "m21"
    (notif (jobj [ ("resources", jstr "nope"); ("zzz", jstr (rep "z" 3000)) ]));
  msg_probe "m22"
    (notif (jobj [ ("resources", jarr []); ("zzz", jstr (rep "z" 3000)) ]));
  let opt desc =
    jobj
      [ ("label", jstr "A"); ("value", jstr "a"); ("icon", jstr "x");
        ("description", jstr desc) ]
  in
  msg_probe "m23"
    (notif
       (jobj
          [ ( "fields",
              jarr
                [ jobj
                    [ ("key", jstr "q"); ("type", jstr "choices");
                      ("options", jarr [ opt (rep "d" 1500); opt (rep "d" 1500) ]);
                      ("description", jstr "short") ] ] );
            ("zzz", jstr (rep "z" 400)) ]));
  msg_probe "m24"
    (notif
       (jobj
          [ ( "fields",
              jarr
                [ jobj
                    [ ("key", jstr "q");
                      ( "options",
                        jarr [ jobj [ ("label", jstr "A"); ("value", jstr "a") ] ] );
                      ("description", jstr (rep "d" 2000)) ] ] );
            ("zzz", jstr (rep "z" 800)); ("truncated", jbool false) ]));
  msg_probe "m25"
    (notif
       (jobj
          [ ("requestID", jstr "r1");
            ( "fields",
              jarr [ jobj [ ("key", jstr "q"); ("description", jstr "ab") ] ] );
            ("zzz", jstr (rep "z" 3000)) ]));
  msg_probe "m26"
    (notif
       (jobj
          [ ( "fields",
              jarr
                [ jstr "x";
                  jobj [ ("description", jstr (rep "d" 2000)) ] ] );
            ("zzz", jstr (rep "z" 1500)) ]));
  msg_probe "m27"
    (notif (jobj [ ("fields", jarr []); ("zzz", jstr (rep "z" 3000)) ]));
  msg_probe "m28"
    (notif
       (jobj
          [ ("requestID", jstr "r1"); ("formID", jstr "f1");
            ("replySessionID", jstr "s9"); ("kind", jstr "question");
            ("fieldCount", jnum 3); ("decisions", jarr [ jstr "once" ]);
            ("outcome", jstr "failed"); ("messageID", jstr "m1");
            ("idleMessageID", jstr "i1");
            ("background", jobj [ ("build", jnum 2) ]);
            ("zzz", jstr (rep "z" 3000)); ("truncated", jbool false) ]));
  msg_probe "m28b"
    (notif ~attention:true
       (jobj [ ("zzz", jstr (rep "z" 3000)); ("outcome", jstr "failed") ]));
  msg_probe "m29"
    (notif
       (jobj [ ("background", jobj [ ("k", jstr (rep "b" 3000)) ]) ]));
  msg_probe "m30"
    (notif
       (jobj
          [ ("inlineReply", jstr (rep "i" 1500)); ("text", jstr (rep "t" 2600));
            ("text", jstr "small") ]));
  msg_probe "m31"
    (notif
       (jobj [ ("truncated", jbool false); ("text", jstr (rep "t" 3000)) ]));
  msg_probe "m34"
    (notif ~body:(rep "b" 300) (jobj [ ("text", jstr (rep "t" 2400)) ]));
  msg_probe "m35" ~directory:false
    (notif (jobj [ ("zzz", jstr (rep "z" 3000)) ]));
  msg_probe "m36"
    (notif
       (jobj
          [ ( "a",
              jarr
                [ jnum 1; jstr "x"; jbool true; Json.Null;
                  jobj [ ("b", Json.Number "2.5e3") ] ] );
            ("c", jobj []) ]));
  msg_probe "m37"
    (notif ~title:(emoji ^ e_acute)
       ~body:("e" ^ bytes_of [ 0xCC; 0x81 ])
       (jobj [ ("u", jstr (rep emoji 10)) ]));
  msg_probe "m38"
    (notif
       (jobj
          [ ("error", jobj [ ("message", jstr (rep "e" 2600)); ("code", jnum 7) ]);
            ("truncated", jbool false) ]));
  msg_probe "m39"
    (notif (jobj [ ("resources", jarr [ jstr (rep "a" 3000) ]) ]));
  msg_probe "m40"
    (notif
       (jobj [ ("resources", jarr [ jstr ""; jstr (rep "b" 3000) ]) ]));
  msg_probe "m41"
    (notif
       (jobj
          [ ( "fields",
              jarr
                [ jobj
                    [ ("key", jstr "q");
                      ("options", jarr [ opt (rep "d" 800); opt (rep "d" 800) ]);
                      ("description", jstr (rep "d" 1500)) ] ] );
            ("zzz", jstr (rep "z" 300)) ]));
  msg_probe "m42"
    (notif
       (jobj
          [ ( "fields",
              jarr
                [ jobj [ ("key", jstr "a"); ("description", jstr "x") ];
                  jobj
                    [ ("key", jstr "b"); ("description", jstr (rep "d" 3000)) ] ] ) ]));
  msg_probe "m43"
    (notif
       (jobj
          [ ( "resources",
              jarr
                [ jstr (rep "a" 1000); jstr (rep "b" 1000); jstr (rep "c" 1000) ] ) ]));
  msg_probe "m44"
    (notif
       (jobj
          [ ( "fields",
              jarr
                [ jobj
                    [ ("key", jstr "q"); ("options", jstr "nope");
                      ("description", jstr (rep "d" 2000)) ] ] );
            ("zzz", jstr (rep "z" 800)); ("truncated", jbool false) ]));
  msg_probe "m45"
    (notif
       (jobj
          [ ( "error",
              jobj [ ("message", jstr (rep emoji 1000)); ("code", jnum 1) ] );
            ("truncated", jbool false) ]));
  done_ "message"

(* ---------- S4: sender send/deliver ---------- *)

let section_send () =
  out "== send";
  reset ();
  paused := true;
  add_target "s1" (target ~secret:secret_ok "d1");
  send env (notif (jobj []));
  done_ "s01";
  reset ();
  add_target "s2" (target ~secret:secret_ok "d1");
  send env (notif (jobj []));
  done_ "s02";
  reset ();
  add_target "s1" (target ~secret:secret_ok ~level:"none" "d_none");
  add_target "s1" (target ~secret:secret_ok ~level:"attention" "d_att");
  add_target "s1" (target ~secret:secret_ok ~level:"all" "d_all");
  add_target "s1" (target ~secret:secret_ok ~level:"weird" "d_weird");
  add_target "s1" (target ~secret:secret_ok ~level:"all" ~paused:true "d_paused");
  send env (notif (jobj []));
  send env (notif ~id:"n2" ~attention:true (jobj []));
  done_ "s03";
  reset ();
  kv :=
    [ ( "push:sent:n1",
        jobj
          [ ("sessionID", jstr "s1");
            ("devices", jarr [ jstr "d0"; jstr "d2" ]) ] ) ];
  add_target "s1" (target ~secret:secret_ok "d1");
  add_target "s1" (target ~secret:secret_ok "d2");
  add_target "s1" (target ~secret:secret_ok "d3");
  send env (notif (jobj []));
  done_ "s04";
  reset ();
  add_target "s1" (target ~secret:secret_ok ~url:"https://cb/one" "d1");
  add_target "s1" (target ~secret:secret_ok ~url:"https://cb/two" "d1");
  send env (notif (jobj []));
  done_ "s05";
  reset ();
  kv :=
    [ ("push:sent:n1", jstr "x"); ("push:sent:n2", jobj [ ("devices", jstr "nope") ]);
      ( "push:sent:n3",
        jobj
          [ ("devices", jarr [ jnum 1; jstr "d9"; jbool true; Json.Null ]) ] );
      ("push:sent:n4", jobj []) ];
  add_target "s1" (target ~secret:secret_ok "d1");
  send env (notif ~id:"n1" (jobj []));
  send env (notif ~id:"n2" (jobj []));
  send env (notif ~id:"n3" (jobj []));
  send env (notif ~id:"n4" (jobj []));
  done_ "s06";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  send env (notif (jobj [ ("a", jnum 1) ]));
  open_last ~secret:secret_ok ~id:"d1";
  done_ "s07";
  let post_case name script =
    reset ();
    post_script := script;
    add_target "s1" (target ~secret:secret_ok "d1");
    send env (notif (jobj []));
    done_ name
  in
  post_case "s08a" [ 204 ];
  post_case "s08b" [ 301 ];
  post_case "s08c" [ 404 ];
  post_case "s08d" [ 410 ];
  post_case "s08e" [ 500; 200 ];
  post_case "s08f" [ 500; 500; 500 ];
  post_case "s08g" [ 503; 503; 503; 503 ];
  post_case "s08h" [ -1; 200 ];
  post_case "s08i" [ -1; -1; -1 ];
  post_case "s08j" [ 500; 404 ];
  post_case "s08k" [ 499 ];
  post_case "s08l" [ 302; 200 ];
  post_case "s08m" [];
  post_case "s08n" [ 100 ];
  reset ();
  add_target "s1" (target ~secret:"!!!not-base64!!!" "d_bad");
  send env (notif (jobj []));
  done_ "s09a";
  reset ();
  add_target "s1" (target ~secret:secret_short "d_short");
  send env (notif (jobj []));
  done_ "s09b";
  reset ();
  add_target "s1" (target ~secret:"" "d_empty");
  send env (notif (jobj []));
  done_ "s09c";
  reset ();
  add_target "s1" (target ~secret:"!!!not-base64!!!" "d_bad");
  add_target "s1" (target ~secret:secret_ok "d_ok");
  send env (notif (jobj []));
  done_ "s09d";
  reset ();
  post_script := [ 500; 200; 404 ];
  add_target "s1" (target ~secret:secret_ok "d1");
  add_target "s1" (target ~secret:secret_ok "d2");
  send env (notif (jobj []));
  done_ "s10";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  send env (notif (jobj [ ("text", jstr (rep "t" 3000)) ]));
  open_last ~secret:secret_ok ~id:"d1";
  done_ "s11";
  reset ();
  add_target "s2" (target ~secret:secret_ok "dx");
  add_target "s1" (target ~secret:secret_ok "d1");
  add_target "s2" (target ~secret:secret_ok "dy");
  add_target "s1" (target ~secret:secret_ok "d2");
  send env (notif (jobj []));
  done_ "s12";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  send env (notif ~body:(rep "b" 250) ~attention:true (jobj []));
  open_last ~secret:secret_ok ~id:"d1";
  done_ "s13"

(* ---------- S5: clear / clear_session ---------- *)

let section_clear () =
  out "== clear";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  add_target "s1" (target ~secret:secret_ok "d2");
  send env (notif (jobj []));
  clear env ~ids:[ "n1" ] ~time:777;
  open_last ~secret:secret_ok ~id:"d2";
  clear env ~ids:[ "n1" ] ~time:778;
  done_ "c01";
  reset ();
  clear env ~ids:[ "nope" ] ~time:1;
  done_ "c02";
  reset ();
  kv := [ ("push:sent:n1", jstr "str"); ("push:sent:n2", jnum 5) ];
  clear env ~ids:[ "n1"; "n2" ] ~time:2;
  done_ "c03";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  kv :=
    [ ("push:sent:a", jobj []);
      ("push:sent:b", jobj [ ("devices", jstr "x") ]);
      ( "push:sent:c",
        jobj [ ("devices", jarr [ jnum 1; jstr "d1"; Json.Null ]) ] ) ];
  clear env ~ids:[ "a"; "b"; "c" ] ~time:3;
  done_ "c04";
  reset ();
  devices := [ target ~secret:secret_ok "d1" ];
  kv :=
    [ ( "push:sent:n1",
        jobj [ ("devices", jarr [ jstr "d1"; jstr "dX" ]) ] ) ];
  clear env ~ids:[ "n1" ] ~time:4;
  done_ "c05";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  send env (notif ~id:"n1" (jobj []));
  send env (notif ~id:"n2" (jobj []));
  clear env ~ids:[ "n1"; "nX"; "n2" ] ~time:5;
  done_ "c06";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  send env (notif (jobj []));
  post_script := [ 410 ];
  post_idx := 0;
  clear env ~ids:[ "n1" ] ~time:6;
  done_ "c07a";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  send env (notif (jobj []));
  post_script := [ 500; 200 ];
  post_idx := 0;
  clear env ~ids:[ "n1" ] ~time:6;
  done_ "c07b";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  add_target "s1" (target ~secret:secret_ok "d2");
  kv :=
    [ ( "push:sent:a",
        jobj [ ("sessionID", jstr "s1"); ("devices", jarr [ jstr "d1" ]) ] );
      ( "push:sent:b",
        jobj [ ("sessionID", jstr "s2"); ("devices", jarr [ jstr "d2" ]) ] );
      ( "push:sent:c",
        jobj [ ("sessionID", jstr "s1"); ("devices", jarr [ jstr "d2" ]) ] );
      ("push:sent:d", jstr "str");
      ("push:sent:e", jobj [ ("devices", jarr [ jstr "d1" ]) ]);
      ("other:key", jobj [ ("sessionID", jstr "s1") ]);
      ( "push:sent:f",
        jobj [ ("sessionID", jnum 5); ("devices", jarr [ jstr "d1" ]) ] ) ];
  clear_session env ~session_id:"s1" ~time:10;
  clear_session env ~session_id:"s2" ~time:11;
  clear_session env ~session_id:"sX" ~time:12;
  done_ "c08";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  kv :=
    [ ( "push:sent:a:b",
        jobj [ ("sessionID", jstr "s1"); ("devices", jarr [ jstr "d1" ]) ] ) ];
  clear_session env ~session_id:"s1" ~time:13;
  open_last ~secret:secret_ok ~id:"d1";
  done_ "c09";
  reset ();
  add_target "s1" (target ~secret:secret_ok "d1");
  send env (notif (jobj []));
  clear env ~ids:[ "n1" ] ~time:14;
  send env (notif (jobj []));
  done_ "c10"

(* ---------- S6: watcher ---------- *)

let section_watcher () =
  out "== watcher";
  let fresh () =
    reset ();
    std_sessions ();
    make_watcher_fresh ()
  in
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = Some "i1" });
  done_ "w01";
  let w = fresh () in
  now := 1000;
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "w02";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w
    (Execution_failed
       { session_id = "s1"; idle_message_id = None;
         error = Some (jobj [ ("message", jstr "boom"); ("code", jnum 3) ]) });
  done_ "w03";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w
    (Execution_failed { session_id = "s1"; idle_message_id = Some "i9"; error = None });
  done_ "w04";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_interrupted { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "w05";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s2" });
  watch w (Execution_succeeded { session_id = "s2"; idle_message_id = None });
  watch w (Step_started { session_id = "s3" });
  watch w (Execution_succeeded { session_id = "s3"; idle_message_id = None });
  done_ "w06";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "cycA" });
  watch w (Execution_succeeded { session_id = "cycA"; idle_message_id = None });
  watch w (Step_started { session_id = "cycB" });
  watch w (Execution_succeeded { session_id = "cycB"; idle_message_id = None });
  done_ "w07";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "orphan" });
  watch w (Execution_succeeded { session_id = "orphan"; idle_message_id = None });
  watch w (Step_started { session_id = "nope" });
  watch w (Execution_succeeded { session_id = "nope"; idle_message_id = None });
  done_ "w08";
  let w = fresh () in
  has_devices := false;
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  watch w
    (Permission_asked
       { request_id = "r1"; session_id = "s1"; action = "bash"; resources = [];
         save = []; message = None; source = None });
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "w10";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s5" });
  watch w (Execution_succeeded { session_id = "s5"; idle_message_id = None });
  watch w (Session_viewed { session_id = "s5"; created = 99999 });
  watch w (Step_started { session_id = "s5" });
  watch w
    (Execution_failed { session_id = "s5"; idle_message_id = None; error = None });
  done_ "w11";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s4" });
  watch w (Execution_succeeded { session_id = "s4"; idle_message_id = None });
  watch w (Step_started { session_id = "s7" });
  watch w (Execution_succeeded { session_id = "s7"; idle_message_id = None });
  watch w (Step_started { session_id = "s8" });
  watch w (Execution_succeeded { session_id = "s8"; idle_message_id = None });
  done_ "w12";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s6" });
  watch w (Execution_succeeded { session_id = "s6"; idle_message_id = None });
  done_ "w13";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  watch w (Session_viewed { session_id = "s1"; created = 5999 });
  watch w (Session_viewed { session_id = "s1"; created = 6000 });
  watch w (Session_viewed { session_id = "s1"; created = 7000 });
  watch w (Session_viewed { session_id = "s1"; created = 500 });
  watch w (Session_viewed { session_id = "ghost"; created = 99999 });
  done_ "w14";
  let w = fresh () in
  now := 5000;
  watch w (Session_idle { session_id = "s1"; time = 2000 });
  watch w (Session_viewed { session_id = "s1"; created = 6999 });
  watch w (Session_viewed { session_id = "s1"; created = 7000 });
  done_ "w15";
  let w = fresh () in
  now := 3000;
  watch w (Inbox_user_enqueued { session_id = "s1" });
  done_ "w16";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Session_archived { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "w17";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w
    (Permission_asked
       { request_id = "r1"; session_id = "s1"; action = "bash"; resources = [];
         save = []; message = None; source = None });
  watch w (Session_deleted { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  watch w (Permission_replied { request_id = "r1"; session_id = "s1" });
  done_ "w18";
  let w = fresh () in
  now := 1000;
  watch w
    (Permission_asked
       { request_id = "r1"; session_id = "s1"; action = "bash";
         resources = [ jstr "ls"; jstr "pwd" ]; save = []; message = None;
         source = None });
  watch w
    (Permission_asked
       { request_id = "r2"; session_id = "s1"; action = "edit";
         resources = [ jnum 3; jobj [ ("p", jstr "/x") ] ];
         save = [ "*.md" ]; message = Some "pls";
         source = Some (jobj [ ("type", jstr "tool"); ("name", jstr "x") ]) });
  watch w (Permission_replied { request_id = "r1"; session_id = "s1" });
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "w19";
  let w = fresh () in
  now := 1000;
  watch w
    (Permission_asked
       { request_id = "r9"; session_id = "s2"; action = "bash"; resources = [];
         save = []; message = None; source = None });
  done_ "w20";
  let w = fresh () in
  now := 1000;
  watch w
    (Permission_asked
       { request_id = "r1"; session_id = "ghost2"; action = "bash";
         resources = []; save = []; message = None; source = None });
  watch w (Step_started { session_id = "ghost2" });
  watch w (Execution_succeeded { session_id = "ghost2"; idle_message_id = None });
  done_ "w21";
  let w = fresh () in
  now := 1000;
  watch w (Permission_replied { request_id = "rX"; session_id = "s1" });
  done_ "w22";
  let form_event ?(form_id = "f1") ?(session_id = "s1") ?(title = "FormTitle")
      ~fields ~metadata () =
    Form_created { form_id; session_id; title; fields; metadata }
  in
  let qmeta = Some (jobj [ ("kind", jstr "question") ]) in
  let w = fresh () in
  now := 1000;
  watch w
    (form_event
       ~fields:
         [ jobj
             [ ("key", jstr "q1"); ("type", jstr "choices");
               ("title", jstr "Pick"); ("description", jstr "Choose one");
               ( "options",
                 jarr
                   [ jobj
                       [ ("label", jstr "A"); ("value", jstr "A");
                         ("description", jstr "da") ];
                     jobj [ ("label", jstr "B"); ("value", jstr "b") ] ] );
               ("extra", jstr "dropme") ] ]
       ~metadata:
         (Some
            (jobj
               [ ("kind", jstr "question");
                 ("source", jobj [ ("type", jstr "tool"); ("name", jstr "ask") ]) ]))
       ());
  done_ "w23";
  let w = fresh () in
  now := 1000;
  watch w
    (form_event ~form_id:"fa"
       ~fields:
         [ jobj
             [ ("key", jstr "q"); ("description", jstr ""); ("title", jstr "T2") ] ]
       ~metadata:qmeta ());
  watch w
    (form_event ~form_id:"fb" ~title:"EvT"
       ~fields:[ jobj [ ("key", jstr "q"); ("title", jstr "") ] ] ~metadata:qmeta
       ());
  watch w (form_event ~form_id:"fc" ~title:"EvT" ~fields:[] ~metadata:qmeta ());
  watch w
    (form_event ~form_id:"fd" ~title:"EvT" ~fields:[ jstr "str" ] ~metadata:qmeta
       ());
  done_ "w24";
  let w = fresh () in
  now := 1000;
  watch w
    (form_event ~fields:[] ~metadata:(Some (jobj [ ("kind", jstr "other") ])) ());
  watch w (form_event ~fields:[] ~metadata:None ());
  watch w (form_event ~fields:[] ~metadata:(Some (jstr "x")) ());
  watch w (form_event ~session_id:"s2" ~fields:[] ~metadata:qmeta ());
  watch w (form_event ~session_id:"s4" ~fields:[] ~metadata:qmeta ());
  watch w (form_event ~session_id:"nope" ~fields:[] ~metadata:qmeta ());
  done_ "w25";
  let w = fresh () in
  now := 1000;
  watch w
    (form_event
       ~fields:
         [ jobj [ ("type", jstr "choices") ]; jobj [ ("type", jstr "choices") ] ]
       ~metadata:qmeta ());
  watch w
    (form_event ~form_id:"f2" ~fields:[ jobj [ ("type", jstr "text") ] ]
       ~metadata:qmeta ());
  done_ "w26";
  let w = fresh () in
  now := 1000;
  watch w
    (form_event ~fields:[]
       ~metadata:
         (Some
            (jobj
               [ ("kind", jstr "question");
                 ("source", jobj [ ("type", jstr "user") ]) ]))
       ());
  watch w
    (form_event ~form_id:"f2" ~fields:[]
       ~metadata:
         (Some (jobj [ ("kind", jstr "question"); ("source", jstr "str") ]))
       ());
  done_ "w27";
  let w = fresh () in
  now := 1000;
  watch w
    (form_event
       ~fields:
         [ jobj
             [ ( "options",
                 jarr
                   [ jobj [ ("description", jstr "only") ];
                     jobj [ ("value", jstr "v") ]; jobj [ ("label", jstr "L") ];
                     jstr "raw"; jnum 42 ] ) ] ]
       ~metadata:qmeta ());
  done_ "w28";
  let w = fresh () in
  now := 1000;
  watch w (form_event ~fields:[] ~metadata:qmeta ());
  watch w (Form_replied { form_id = "f1" });
  watch w (Form_cancelled { form_id = "f2" });
  done_ "w29";
  let w = fresh () in
  hook_mode := 1;
  hook_title := Some "Edited";
  hook_body := Some "NewBody";
  hook_attention := 1;
  hook_data := Some (jobj [ ("edited", jbool true) ]);
  let w = make_watcher_fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "w30";
  let w = fresh () in
  hook_mode := 2;
  let w = make_watcher_fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  hook_mode := 3;
  let w = make_watcher_fresh () in
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "w31";
  let w = fresh () in
  hook_mode := 1;
  hook_clear := true;
  let w = make_watcher_fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  watch w (Inbox_user_enqueued { session_id = "s1" });
  hook_clear := false;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "w32";
  let w = fresh () in
  hook_mode := 1;
  hook_body := Some "HookBody";
  hook_attention := 0;
  let w = make_watcher_fresh () in
  now := 1000;
  watch w (form_event ~fields:[] ~metadata:qmeta ());
  watch w
    (Permission_asked
       { request_id = "r1"; session_id = "s1"; action = "bash"; resources = [];
         save = []; message = None; source = None });
  done_ "w33";
  let w = fresh () in
  now := 1000;
  watch w
    (Permission_asked
       { request_id = "r1"; session_id = "s1"; action = "bash"; resources = [];
         save = []; message = None; source = None });
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_interrupted { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "w34";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  watch w (Step_started { session_id = "s1" });
  watch w
    (Execution_failed
       { session_id = "s1"; idle_message_id = None; error = Some (jstr "oops") });
  done_ "w35"

(* ---------- S7: integration ---------- *)

let section_integration () =
  out "== integration";
  let fresh () =
    reset ();
    std_sessions ();
    wire := 1;
    add_target "s1" (target ~secret:secret_ok ~level:"all" "d1");
    add_target "s1" (target ~secret:secret_ok ~level:"attention" "d2");
    add_target "s1" (target ~secret:secret_ok ~level:"none" "d3");
    make_watcher_fresh ()
  in
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = Some "i1" });
  open_last ~secret:secret_ok ~id:"d1";
  now := 6000;
  watch w (Session_viewed { session_id = "s1"; created = 6000 });
  open_last ~secret:secret_ok ~id:"d1";
  done_ "i01";
  let w = fresh () in
  now := 1000;
  watch w
    (Permission_asked
       { request_id = "r1"; session_id = "s1"; action = "bash";
         resources = [ jstr (rep "r" 100) ]; save = []; message = None;
         source = None });
  watch w (Permission_replied { request_id = "r1"; session_id = "s1" });
  done_ "i02";
  let w = fresh () in
  now := 1000;
  let opt desc =
    jobj
      [ ("label", jstr "A"); ("value", jstr "a"); ("description", jstr desc) ]
  in
  watch w
    (Form_created
       { form_id = "f1"; session_id = "s1"; title = "FT";
         fields =
           [ jobj
               [ ("key", jstr "q"); ("type", jstr "choices");
                 ("options", jarr [ opt (rep "d" 1500); opt (rep "d" 1500) ]);
                 ("description", jstr "Pick") ] ];
         metadata = Some (jobj [ ("kind", jstr "question") ]) });
  open_last ~secret:secret_ok ~id:"d2";
  done_ "i03";
  let w = fresh () in
  hook_mode := 1;
  hook_attention := 1;
  let w = make_watcher_fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "i04";
  let w = fresh () in
  paused := true;
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "i05";
  let w = fresh () in
  hook_mode := 1;
  hook_clear := true;
  let w = make_watcher_fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w (Execution_succeeded { session_id = "s1"; idle_message_id = None });
  done_ "i06";
  let w = fresh () in
  now := 1000;
  watch w (Step_started { session_id = "s1" });
  watch w
    (Execution_failed
       { session_id = "s1"; idle_message_id = None;
         error = Some (jobj [ ("message", jstr (rep "e" 3000)) ]) });
  open_last ~secret:secret_ok ~id:"d1";
  done_ "i07"

let () =
  section_codepoints ();
  section_shorten ();
  section_message ();
  section_send ();
  section_clear ();
  section_watcher ();
  section_integration ();
  out "ALL DONE"
