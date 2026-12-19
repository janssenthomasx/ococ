(* Canonical-output oracle for the kv differential. Runs the
   real lib/kv.ml against the in-memory Sqlite_store stub and
   prints observable results plus the exact SQL Kv generated. *)
let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let db = Sqlite_store.make ()

let sql tag = Printf.printf "%s sql %s\n" tag (esc !(db.last_sql))

let show_get tag v =
  Printf.printf "%s %s\n" tag
    (match v with None -> "none" | Some j -> esc (Json.to_string j))

let show_scan tag (r : Kv.scan_result) =
  let entries =
    r.entries
    |> List.map (fun (e : Kv.entry) -> esc e.key ^ "=" ^ esc (Json.to_string e.value))
    |> String.concat ","
  in
  Printf.printf "%s entries [%s] next %s\n" tag entries
    (match r.next with None -> "none" | Some k -> esc k)

let () =
  let prefixes =
    [ ""; "a"; "ab"; "abc"; "\xc3\xa9"; "\xf4\x8f\xbf\xbf";
      "a\xf4\x8f\xbf\xbf"; "\xef\xbf\xbf";
      "ab\xf4\x8f\xbf\xbf\xf4\x8f\xbf\xbf"; "a/b"; "\x00"; "a\x00" ]
  in
  List.iteri
    (fun i p ->
      Printf.printf "pend %d %s\n" i
        (match Kv.prefix_end p with None -> "none" | Some e -> esc e))
    prefixes;
  Sqlite_store.clock := 1000L;
  Kv.set db "k1" (Json.Object [ ("a", Json.Number "1") ]);
  sql "set1";
  show_get "get1" (Kv.get db "k1");
  sql "get1";
  show_get "get-missing" (Kv.get db "nope");
  (* Corrupt k1's row with invalid JSON. *)
  db.rows := ("k1", "not json") :: List.filter (fun (k, _) -> k <> "k1") !(db.rows);
  show_get "get-invalid" (Kv.get db "k1");
  show_get "get-invalid-marker"
    (Kv.get db ~on_invalid:(Json.String "marker") "k1");
  Kv.set db "k1" (Json.Array [ Json.Number "1e3"; Json.String "x\ny" ]);
  show_get "get2" (Kv.get db "k1");
  Kv.remove db "k1";
  sql "remove1";
  show_get "get3" (Kv.get db "k1");
  (* Scan fixtures. *)
  Kv.set db "a/1" (Json.Number "1");
  Kv.set db "a/2" (Json.String "x");
  db.rows := ("a/3", "{broken") :: !(db.rows);
  Kv.set db "b/1" (Json.Bool true);
  Kv.set db "ab" (Json.Array [ Json.Number "1"; Json.Number "2" ]);
  show_scan "scan1" (Kv.scan db ~prefix:"a/" ~limit:2.0 ());
  sql "scan1";
  show_scan "scan2" (Kv.scan db ~prefix:"a/" ~after:"a/2" ~limit:2.0 ());
  show_scan "scan3" (Kv.scan db ~prefix:"a" ~limit:2.0 ());
  let all = Kv.scan_all db ~limit:2.0 "a" in
  Printf.printf "scanall [%s]\n"
    (all
     |> List.map (fun (e : Kv.entry) -> esc e.key ^ "=" ^ esc (Json.to_string e.value))
     |> String.concat ",");
  show_scan "scan-nan" (Kv.scan db ~prefix:"" ~limit:Float.nan ());
  show_scan "scan-half" (Kv.scan db ~prefix:"a" ~limit:0.5 ());
  show_scan "scan-big" (Kv.scan db ~prefix:"a" ~limit:2000.0 ());
  show_scan "scan-neg" (Kv.scan db ~prefix:"a" ~limit:(-3.0) ());
  show_scan "scan-frac" (Kv.scan db ~prefix:"a" ~limit:2.9 ());
  (* JSONC raw values through get. *)
  db.rows := ("jc", "{\"a\":1,\"a\":2,} // tail") :: !(db.rows);
  show_get "get-jsonc" (Kv.get db "jc");
  db.rows := ("uni", "\"\\ud83d\\ude00\\ud800x\"") :: !(db.rows);
  show_get "get-uni" (Kv.get db "uni");
  (* Leader lease. *)
  let l1 = Kv.Leader_lease.make db ~key:"lease" ~owner:"o1" ~ttl:1000 in
  let l2 = Kv.Leader_lease.make db ~key:"lease" ~owner:"o2" ~ttl:1000 in
  Printf.printf "claim1 %b\n" (Kv.Leader_lease.claim l1 100);
  sql "claim1";
  Printf.printf "claim2 %b\n" (Kv.Leader_lease.claim l2 500);
  Printf.printf "claim3 %b\n" (Kv.Leader_lease.claim l2 1100);
  Printf.printf "claim4 %b\n" (Kv.Leader_lease.claim l2 1200);
  Kv.Leader_lease.release l1;
  sql "release1";
  Printf.printf "claim5 %b\n" (Kv.Leader_lease.claim l2 1300);
  Kv.Leader_lease.release l2;
  show_get "get-lease-gone" (Kv.get db "lease");
  (* Claim over a corrupted / ownerless row fails. *)
  db.rows := ("lease", "garbage") :: !(db.rows);
  Printf.printf "claim-corrupt %b\n" (Kv.Leader_lease.claim l1 5000);
  db.rows :=
    ("lease", "{\"other\":1}") :: List.filter (fun (k, _) -> k <> "lease") !(db.rows);
  Printf.printf "claim-ownerless %b\n" (Kv.Leader_lease.claim l1 5000)
