(* Oracle for the oauth_refresh differential. Stores are
   built with Credential.create; now_ms is a scripted
   sequence; stale/refresh/send/fetch are scripted to
   mirror the SLA descriptors. Lock dir under FIXDIR. *)

let fix = Sys.getenv "FIXDIR"

let line name value = Printf.printf "%s=%s\n" name value
let bstr b = if b then "true" else "false"

let show_meta = function
  | None -> "-"
  | Some fields -> Json.to_string (Json.Object fields)

let show_value = function
  | Credential.Key { key; metadata } ->
      Printf.sprintf "key(%s,%s)" key (show_meta metadata)
  | Credential.OAuth { method_id; refresh; access; expires; metadata } ->
      Printf.sprintf "oauth(%s,%s,%s,%d,%s)" method_id refresh access
        expires (show_meta metadata)
  | Credential.External { method_id; metadata } ->
      Printf.sprintf "external(%s,%s)" method_id (show_meta metadata)

let oauth ?(method_id = "m1") ?(refresh = "r1") ?(access = "a1")
    ?(expires = 1_000_000) ?metadata () =
  Credential.OAuth { method_id; refresh; access; expires; metadata }

let mk_store entries =
  let store = Credential.create_store () in
  List.iter
    (fun (id, value) ->
      ignore (Credential.create store ~id ~integration_id:"int1" value))
    entries;
  store

let show_store name store id =
  match Credential.get store id with
  | None -> line name "gone"
  | Some e -> line name (show_value e.value ^ "|" ^ e.label)

(* now script: sequence with last value repeating *)
let now_script seq =
  let seq = ref seq in
  fun () ->
    match !seq with
    | [] -> 0
    | [ x ] -> x
    | x :: rest ->
        seq := rest;
        x

let stale_of_kind = function
  | 1 -> fun _ _ -> true
  | 2 -> fun _ _ -> false
  | 3 ->
      fun value _ ->
        (match value with
        | Credential.OAuth { access; _ } -> access = "tok"
        | _ -> false)
  | _ -> fun value now -> Credential.expiring ~now_ms:now value

let run_refresh name store ~id ~stale_kind ~now_seq ~refresh_fn ?lock_dir
    ?(timeout_ms = 30_000) () =
  let updated = ref [] in
  let result =
    try
      Ok
        (Oauth_refresh.refresh store ?lock_dir ~timeout_ms
           ~now_ms:(now_script now_seq)
           ~on_updated:(fun ~integration_id ~credential_id ->
             updated := (integration_id ^ "|" ^ credential_id) :: !updated)
           ~id ~stale:(stale_of_kind stale_kind) ~refresh:refresh_fn ())
    with Unix.Unix_error (c, _, _) -> Error (Unix.error_message c)
  in
  (match result with
   | Error m -> line name ("raised:" ^ m)
   | Ok (Error e) -> line name ("error:" ^ Oauth_refresh.error_message e)
   | Ok (Ok outcome) ->
       let kind =
         match outcome with
         | Oauth_refresh.Refreshed _ -> "refreshed"
         | Oauth_refresh.Already_refreshed _ -> "already"
         | Oauth_refresh.Discarded_changed _ -> "discarded"
         | Oauth_refresh.Gone -> "gone"
       in
       let value =
         match Oauth_refresh.outcome_value outcome with
         | Some v -> show_value v
         | None -> "-"
       in
       line name (kind ^ ":" ^ value));
  line (name ^ ".updated") (String.concat "," (List.rev !updated));
  show_store (name ^ ".store") store id

let () =
  let now = 700_000 in
  let e name v = line name (bstr (Credential.expiring ~now_ms:now v)) in
  e "ex1" (oauth ~expires:0 ());
  e "ex2" (oauth ~expires:1_000_000 ());
  e "ex3" (oauth ~expires:1_000_001 ());
  e "ex4" (oauth ~expires:699_999 ());
  e "ex5" (Credential.Key { key = "k"; metadata = None });
  e "ex6" (Credential.External { method_id = "m"; metadata = None });
  line "ex7"
    (bstr
       (Credential.expiring ~margin_ms:0 ~now_ms:now (oauth ~expires:now ())));
  line "ex8"
    (bstr
       (Credential.expiring ~margin_ms:0 ~now_ms:now
          (oauth ~expires:(now + 1) ())));
  line "lf1" (Oauth_refresh.lock_filename "abc-DEF_1.2");
  line "lf2" (Oauth_refresh.lock_filename "a/b c@d");
  line "lf3" (Oauth_refresh.lock_filename "")

let () =
  let store = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r1" store ~id:"missing" ~stale_kind:1 ~now_seq:[ 0 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ())) ();
  let store2 =
    mk_store [ ("cred1", Credential.Key { key = "k"; metadata = None }) ]
  in
  run_refresh "r2" store2 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0 ]
    ~refresh_fn:(fun _ -> Ok (oauth ())) ();
  let store3 =
    mk_store
      [ ("cred1", Credential.External { method_id = "m"; metadata = None }) ]
  in
  run_refresh "r3" store3 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0 ]
    ~refresh_fn:(fun _ -> Ok (oauth ())) ();
  let store4 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r4" store4 ~id:"cred1" ~stale_kind:2 ~now_seq:[ 0 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ())) ();
  let store5 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r5" store5 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 10 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ~refresh:"r2" ())) ();
  let store6 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r6" store6 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0 ]
    ~refresh_fn:(fun _ -> Error "boom") ();
  let store7 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r7" store7 ~id:"cred1" ~stale_kind:1
    ~now_seq:[ 1000; 1000; 31_001 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ())) ();
  let store7b = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r7b" store7b ~id:"cred1" ~stale_kind:1
    ~now_seq:[ 1000; 1000; 31_000 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ())) ();
  let store8 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r8" store8 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ ->
      ignore
        (Credential.update store8 "cred1"
           ~value:(oauth ~access:"aX" ~refresh:"r1" ()) ());
      Ok (oauth ~access:"a2" ()))
    ();
  let store9 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r9" store9 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ ->
      ignore
        (Credential.update store9 "cred1"
           ~value:(oauth ~access:"a1" ~refresh:"rX" ()) ());
      Ok (oauth ~access:"a2" ()))
    ();
  let store10 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r10" store10 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ ->
      ignore (Credential.remove store10 "cred1");
      Ok (oauth ~access:"a2" ()))
    ();
  let store11 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r11" store11 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ ->
      ignore
        (Credential.update store11 "cred1"
           ~value:(Credential.Key { key = "k"; metadata = None }) ());
      Ok (oauth ~access:"a2" ()))
    ();
  let store12 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r12" store12 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"" ~refresh:"" ())) ();
  let store13 =
    mk_store [ ("cred1", oauth ~access:"" ~refresh:"" ()) ]
  in
  run_refresh "r13" store13 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"" ~refresh:"" ())) ();
  let store14 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r14" store14 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ ->
      match
        Oauth_refresh.refresh store14 ~id:"cred1" ~stale:(fun _ _ -> true)
          ~refresh:(fun _ -> Ok (oauth ~access:"inner" ())) ()
      with
      | Error e -> Error (Oauth_refresh.error_message e)
      | Ok _ -> Ok (oauth ~access:"outer" ()))
    ();
  run_refresh "r14b" store14 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ())) ();
  let store15 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r15" store15 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~lock_dir:(fix ^ "/locks")
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ())) ();
  line "r15.lockfile"
    (if Sys.file_exists (fix ^ "/locks/credential-refresh-cred1.lock")
     then "yes"
     else "no");
  let store16 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r16" store16 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0 ]
    ~lock_dir:(fix ^ "/nope/locks")
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ())) ();
  let store17 = mk_store [ ("cred1", oauth ~access:"tok" ()) ] in
  run_refresh "r17" store17 ~id:"cred1" ~stale_kind:3 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ())) ();
  let store17b = mk_store [ ("cred1", oauth ~access:"other" ()) ] in
  run_refresh "r17b" store17b ~id:"cred1" ~stale_kind:3 ~now_seq:[ 0 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ())) ();
  let store18 = mk_store [ ("cred1", oauth ~expires:1_000_000 ()) ] in
  run_refresh "r18" store18 ~id:"cred1" ~stale_kind:0
    ~now_seq:[ 700_000; 700_000; 700_100 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"a2" ())) ();
  let store19 = mk_store [ ("cred1", oauth ()) ] in
  run_refresh "r19" store19 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ ->
      ignore
        (Credential.update store19 "cred1"
           ~value:(oauth ~expires:2_000_000 ()) ());
      Ok (oauth ~access:"a2" ()))
    ();
  let store20 = mk_store [ ("cred1", oauth ~access:"" ~refresh:"r1" ()) ] in
  run_refresh "r20" store20 ~id:"cred1" ~stale_kind:1 ~now_seq:[ 0; 0; 1 ]
    ~refresh_fn:(fun _ -> Ok (oauth ~access:"" ~refresh:"" ())) ()

let () =
  let pt name body =
    match Oauth_refresh.parse_token_response body with
    | Ok t ->
        line name
          (Printf.sprintf "ok(%s,%s,%s,%s)" t.access_token t.refresh_token
             (match t.expires_in with
              | Some n -> string_of_int n
              | None -> "-")
             (match t.scope with Some s -> s | None -> "-"))
    | Error m -> line name ("error:" ^ m)
  in
  pt "pt1"
    "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"expires_in\":3600,\"scope\":\"a b\"}";
  pt "pt2" "{\"access_token\":\"at\"}";
  pt "pt3" "{\"access_token\":123,\"refresh_token\":\"rt\"}";
  pt "pt4" "not json";
  pt "pt5" "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"expires_in\":3600.0}";
  pt "pt6" "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"expires_in\":3600.5}";
  pt "pt7" "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"expires_in\":\"3600\"}";
  pt "pt8" "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"expires_in\":1e3}";
  pt "pt9" "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"expires_in\":9007199254740993}";
  pt "pt10" "[1,2]";
  pt "pt11" "{\"access_token\":null,\"refresh_token\":\"rt\"}";
  pt "pt12" "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"expires_in\":-5}";
  pt "pt13" "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"scope\":42}";
  let ig name body =
    line name (bstr (Oauth_refresh.is_invalid_grant body))
  in
  ig "ig1" "{\"error\":\"invalid_grant\"}";
  ig "ig2" "{\"error\":\"other\"}";
  ig "ig3" "nope";
  ig "ig4" "{\"error\":123}";
  line "fe1"
    (Oauth_refresh.form_encode [ ("a b", "x+y"); ("k~", "%"); ("", "") ]);
  line "fe2" (Oauth_refresh.form_encode []);
  line "fe3" (Oauth_refresh.form_encode [ ("k", "\xc3\xa9") ])

let () =
  let rq name ?resource current =
    match
      Oauth_refresh.refresh_request ~url:"https://example.test/token"
        ~client_id:"cid" ?resource current
    with
    | Ok r ->
        line name (r.url ^ "|" ^ r.content_type ^ "|" ^ r.body)
    | Error m -> line name ("error:" ^ m)
  in
  rq "rq1" (oauth ~refresh:"r t" ());
  rq "rq2" ~resource:"res" (oauth ());
  rq "rq3" (Credential.Key { key = "k"; metadata = None });
  let ap name now current tokens =
    line name (show_value (Oauth_refresh.apply_token_response ~now_ms:now current tokens))
  in
  let tok ?expires_in ?scope () : Oauth_refresh.token_response =
    { access_token = "na"; refresh_token = "nr"; expires_in; scope }
  in
  ap "ap1" 1000 (oauth ()) (tok ());
  ap "ap2" 1000 (oauth ()) (tok ~expires_in:60 ());
  ap "ap3" 1000
    (oauth ~metadata:[ ("x", Json.Number "1"); ("scopes", Json.Array []) ] ())
    (tok ~scope:"a b  c" ());
  ap "ap4" 1000 (oauth ()) (tok ~scope:"s1" ());
  ap "ap5" 1000
    (oauth ~metadata:[ ("x", Json.Number "1") ] ()) (tok ());
  ap "ap6" 1000 (Credential.Key { key = "k"; metadata = None }) (tok ())

let () =
  let run_ep name ~send_result ?rejected_message current =
    let last = ref None in
    let send req =
      last := Some req;
      send_result
    in
    let result =
      Oauth_refresh.refresh_via_endpoint ~url:"https://example.test/token"
        ~client_id:"cid" ?rejected_message ~send ~now_ms:5000 current
    in
    (match result with
     | Ok v -> line name ("ok:" ^ show_value v)
     | Error m -> line name ("error:" ^ m));
    match !last with
    | Some (r : Oauth_refresh.token_request) ->
        line (name ^ ".req") (r.url ^ "|" ^ r.content_type ^ "|" ^ r.body)
    | None -> line (name ^ ".req") "-"
  in
  run_ep "ep1"
    ~send_result:(Ok (200, "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"expires_in\":120}"))
    (oauth ());
  run_ep "ep2" ~send_result:(Ok (200, "junk")) (oauth ());
  run_ep "ep3" ~send_result:(Ok (200, "{}")) (oauth ());
  run_ep "ep4"
    ~send_result:(Ok (400, "{\"error\":\"invalid_grant\"}"))
    ~rejected_message:"please reconnect" (oauth ());
  run_ep "ep5"
    ~send_result:(Ok (400, "{\"error\":\"invalid_grant\"}")) (oauth ());
  run_ep "ep6" ~send_result:(Ok (500, "oops")) (oauth ());
  run_ep "ep7"
    ~send_result:(Ok (201, "{\"access_token\":\"at\",\"refresh_token\":\"rt\"}"))
    (oauth ());
  run_ep "ep8"
    ~send_result:(Ok (300, "{\"access_token\":\"at\",\"refresh_token\":\"rt\"}"))
    (oauth ());
  run_ep "ep9" ~send_result:(Error "net down") (oauth ());
  run_ep "ep10"
    ~send_result:(Ok (200, "{}"))
    (Credential.Key { key = "k"; metadata = None })

let () =
  let calls = ref 0 in
  let seen = ref [] in
  let fetch metadata =
    incr calls;
    seen :=
      (match metadata with
       | None -> "-"
       | Some fields -> Json.to_string (Json.Object fields))
      :: !seen;
    match metadata with
    | Some fields when List.mem_assoc "fail" fields -> Error "fetch failed"
    | _ -> Ok { Oauth_refresh.access = "ext-tok"; expires = 2_000_000 }
  in
  let provider =
    Oauth_refresh.external_provider ~method_id:"az" ~fetch
  in
  let et name ?(scope = "") ~now metadata =
    match Oauth_refresh.external_token provider ~scope ~now_ms:now metadata with
    | Ok t -> line name (Printf.sprintf "ok(%s,%d)" t.access t.expires)
    | Error e -> line name ("error:" ^ Oauth_refresh.error_message e)
  in
  et "et1" ~now:1_000_000 None;
  line "et1.calls" (string_of_int !calls);
  et "et2" ~now:1_600_000 None;
  line "et2.calls" (string_of_int !calls);
  et "et3" ~now:1_700_000 None;
  line "et3.calls" (string_of_int !calls);
  et "et4" ~now:1_699_999 None;
  line "et4.calls" (string_of_int !calls);
  et "et5" ~scope:"b" ~now:1_000_000
    (Some [ ("tenant", Json.String "t1") ]);
  line "et5.calls" (string_of_int !calls);
  et "et6" ~scope:"c" ~now:1_000_000 (Some [ ("fail", Json.Bool true) ]);
  line "et6.calls" (string_of_int !calls);
  line "et.seen" (String.concat ";" (List.rev !seen));
  let bad_calls = ref 0 in
  let bad_provider =
    Oauth_refresh.external_provider ~method_id:"bad" ~fetch:(fun _ ->
        incr bad_calls;
        Ok { Oauth_refresh.access = "x"; expires = 0 })
  in
  (match
     Oauth_refresh.external_token bad_provider ~now_ms:1000 None
   with
   | Ok _ -> line "et7" "ok"
   | Error e -> line "et7" ("error:" ^ Oauth_refresh.error_message e));
  line "et7.calls" (string_of_int !bad_calls);
  let neg_provider =
    Oauth_refresh.external_provider ~method_id:"neg" ~fetch:(fun _ ->
        Ok { Oauth_refresh.access = "x"; expires = -10 })
  in
  match Oauth_refresh.external_token neg_provider ~now_ms:1000 None with
  | Ok _ -> line "et8" "ok"
  | Error e -> line "et8" ("error:" ^ Oauth_refresh.error_message e)

let () =
  let run_resolve name store ~id ~now_seq ~impl =
    let result =
      Oauth_refresh.resolve store ~now_ms:(now_script now_seq) ~id
        ~refresh_impl:impl ()
    in
    match result with
    | Ok None -> line name "none"
    | Ok (Some v) -> line name ("some:" ^ show_value v)
    | Error e -> line name ("error:" ^ Oauth_refresh.error_message e)
  in
  let store = mk_store [ ("cred1", oauth ~expires:2_000_000 ()) ] in
  run_resolve "rs1" store ~id:"missing" ~now_seq:[ 1000 ] ~impl:None;
  let store2 =
    mk_store [ ("cred1", Credential.Key { key = "k"; metadata = None }) ]
  in
  run_resolve "rs2" store2 ~id:"cred1" ~now_seq:[ 1000 ] ~impl:None;
  let store3 =
    mk_store
      [ ("cred1", Credential.External { method_id = "m"; metadata = None }) ]
  in
  run_resolve "rs3" store3 ~id:"cred1" ~now_seq:[ 1000 ] ~impl:None;
  let store4 = mk_store [ ("cred1", oauth ~expires:2_000_000 ()) ] in
  run_resolve "rs4" store4 ~id:"cred1" ~now_seq:[ 1000 ]
    ~impl:(Some (fun _ -> Ok (oauth ~access:"a2" ())));
  let store5 = mk_store [ ("cred1", oauth ~expires:1_100_000 ()) ] in
  run_resolve "rs5" store5 ~id:"cred1" ~now_seq:[ 1_000_000 ] ~impl:None;
  let store6 = mk_store [ ("cred1", oauth ~expires:1_100_000 ()) ] in
  run_resolve "rs6" store6 ~id:"cred1"
    ~now_seq:[ 1_000_000; 1_000_000; 1_000_000; 1_000_100 ]
    ~impl:(Some (fun _ -> Ok (oauth ~access:"a2" ~expires:9_000_000 ())));
  show_store "rs6.store" store6 "cred1";
  let store7 = mk_store [ ("cred1", oauth ~expires:1_100_000 ()) ] in
  run_resolve "rs7" store7 ~id:"cred1" ~now_seq:[ 1_000_000; 1_000_000 ]
    ~impl:(Some (fun _ -> Error "refresh boom"));
  let store8 = mk_store [ ("cred1", oauth ~expires:1_100_000 ()) ] in
  run_resolve "rs8" store8 ~id:"cred1"
    ~now_seq:[ 1_000_000; 500_000 ]
    ~impl:(Some (fun _ -> Ok (oauth ~access:"a2" ())));
  let store9 = mk_store [ ("cred1", oauth ~expires:1_100_000 ()) ] in
  run_resolve "rs9" store9 ~id:"cred1"
    ~now_seq:[ 1_000_000; 1_000_000; 1_000_000; 1_000_100 ]
    ~impl:
      (Some
         (fun _ ->
           ignore (Credential.remove store9 "cred1");
           Ok (oauth ~access:"a2" ())))
