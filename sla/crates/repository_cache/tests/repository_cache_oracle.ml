(* Differential oracle for the repository_cache crate: canonical
   lines from the OCaml originals (lib/repository_cache.ml +
   lib/repository.ml + lib/json.ml). ensure runs against real
   temporary git repositories; the SLA side diffs the decision
   (plan) those runs exhibit. *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let reference : Repository.reference =
  {
    host = "github.com";
    path = "owner/repo";
    segments = [ "owner"; "repo" ];
    repo = "repo";
    remote = "https://github.com/owner/repo.git";
    label = "owner/repo";
    protocol = Some "https";
  }

let () =
  List.iteri
    (fun i b ->
      match
        (try
           Repository.validate_branch b;
           Ok ()
         with Repository.Invalid_branch (_, m) -> Error m)
      with
      | Ok () -> Printf.printf "VB%d ok\n" i
      | Error m -> Printf.printf "VB%d err %s\n" i (esc m))
    [
      "main";
      "feature/x-1.2_3";
      "";
      "-bad";
      "a..b";
      "a b";
      "a~b";
      "a:b";
      "ok-._/AZaz09";
      "..";
      "-";
      "a.";
      ".a";
      "a//b";
      "caf\xc3\xa9";
    ];
  List.iteri
    (fun i s ->
      Printf.printf "EU%d %s\n" i (esc (Repository.encode_uri_component s)))
    [
      "main";
      "feature/x";
      "a b&c=d";
      "-_.!~*'()";
      "100%";
      "caf\xc3\xa9";
      "";
      "a+b";
      "#frag";
      "q?x";
    ];
  List.iteri
    (fun i (root, host, segs, branch) ->
      let r = { reference with host; segments = segs } in
      Printf.printf "CP%d %s\n" i
        (esc (Repository.cache_path root r ?branch ())))
    [
      ("/repos", "github.com", [ "owner"; "repo" ], None);
      ("/repos", "github.com", [ "owner"; "repo" ], Some "main");
      ("/repos/", "github.com:443", [ "o"; "r" ], Some "feature/x y");
      ("", "h", [], None);
      ("/r", "h", [ "a" ], Some "");
      ("/r", ":lead", [ "a" ], None);
      ("/r", "trail:", [ "a" ], Some "b");
      ("rel", "h", [ "x"; "y"; "z" ], Some "dev");
    ];
  List.iteri
    (fun i e ->
      Printf.printf "EM%d %s\n" i (esc (Repository_cache.error_message e)))
    [
      Repository_cache.Invalid_branch "bad branch";
      Repository_cache.Clone_failed "Failed to clone x: y";
      Repository_cache.Fetch_failed "Failed to fetch x: y";
    ];
  (* attemptedAt decoding, transcribed from ensure's closure
     (Json.find "attemptedAt" -> Number text -> float_of_string_opt) *)
  let attempted_at kv =
    match kv with
    | Some json -> (
        match Json.find "attemptedAt" json with
        | Some (Json.Number text) -> float_of_string_opt text
        | _ -> None)
    | None -> None
  in
  List.iteri
    (fun i kv ->
      Printf.printf "AT%d %s\n" i
        (match attempted_at kv with
         | None -> "none"
         | Some f -> Int64.to_string (Int64.bits_of_float f)))
    [
      None;
      Some (Json.Object [ ("attemptedAt", Json.Number "1700000000000") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1700000000000.5") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1.7e12") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "0") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "-5") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "abc") ]);
      Some (Json.Object [ ("attemptedAt", Json.String "1700000000000") ]);
      Some (Json.Object [ ("other", Json.Number "1") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1700000000000x") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number " 42") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "4_2") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "0x1p10") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "inf") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number ".5") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "5.") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1e-3") ]);
      Some Json.Null;
      Some (Json.Object [ ("attemptedAt", Json.Number "123.456e2") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1e308") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1.7976931348623157e308") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "5e-324") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "2.4703282292062328e-324") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "-0") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "-0.0") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "-1e-999") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1e100") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "0.1") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "2.2250738585072009e-308") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "-nan") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "nan(1)") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "i_n_f") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "+42") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "0x1.fffffffffffffp1023") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1_000.5") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1e_5") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "9007199254740993") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "0.30000000000000004") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1e999") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "-inf") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "Infinity") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "  -0  ") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1e") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "0x") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "nan()") ]);
      Some (Json.Object [ ("attemptedAt", Json.Number "1__2") ]);
    ];
  List.iteri
    (fun i f ->
      Printf.printf "FM%d %s\n" i (Printf.sprintf "%.0f" f))
    [
      1700000000000.0;
      1700000000000.4;
      1700000000000.5;
      1700000000001.5;
      1700000000002.5;
      0.5;
      1.5;
      2.5;
      3.5;
      0.0;
      0.4999;
      999999999999999.0;
      123456789.25;
    ];
  List.iteri
    (fun i s -> Printf.printf "TR%d %s\n" i (esc (String.trim s)))
    [
      "  hello  ";
      "\t\n\r x \x0c";
      "\x0b x \x0b";
      "";
      "   ";
      "a b";
      "\x0c\x0c";
    ]

(* --- ensure against real git repositories --- *)

let sh cmd =
  let rc = Sys.command cmd in
  if rc <> 0 then failwith ("setup command failed: " ^ cmd)

let () =
  let tmp = Filename.temp_file "rc-oracle" "" in
  Sys.remove tmp;
  Unix.mkdir tmp 0o755;
  let src = Filename.concat tmp "src" in
  sh (Printf.sprintf "git init -q -b main %s" (Filename.quote src));
  sh
    (Printf.sprintf
       "cd %s && echo hello > f.txt && git -c user.email=t@t -c user.name=t add . && git -c user.email=t@t -c user.name=t commit -qm init"
       (Filename.quote src));
  let ref_ : Repository.reference =
    {
      host = "local.test";
      path = "o/r";
      segments = [ "o"; "r" ];
      repo = "r";
      remote = src;
      label = "o/r";
      protocol = None;
    }
  in
  let repos = Filename.concat tmp "repos" in
  let kv = Hashtbl.create 4 in
  let kv_get k = Hashtbl.find_opt kv k in
  let kv_set k v = Hashtbl.replace kv k v in
  let now = ref 1700000000000.0 in
  let run tag ?branch ?refresh () =
    match
      Repository_cache.ensure ~repos ~kv_get ~kv_set ?branch ?refresh
        ~now_ms:(fun () -> !now) ref_
    with
    | Ok r ->
        Printf.printf "%s ok %s %s\n" tag
          (match r.status with
           | Repository_cache.Cloned -> "cloned"
           | Repository_cache.Refreshed -> "refreshed"
           | Repository_cache.Cached -> "cached")
          (esc (String.sub r.local_path (String.length tmp) (String.length r.local_path - String.length tmp)))
    | Error e ->
        (* git stderr carries machine/tmp paths: canonicalize to
           kind + verified message prefix *)
        let m = Repository_cache.error_message e in
        let starts prefix =
          String.length m >= String.length prefix
          && String.sub m 0 (String.length prefix) = prefix
        in
        (match e with
         | Repository_cache.Clone_failed _ ->
             Printf.printf "%s err clone-failed %s\n" tag
               (if starts ("Failed to clone " ^ src ^ ": ") then "prefix-ok"
                else "prefix-BAD:" ^ esc m)
         | Repository_cache.Fetch_failed _ ->
             Printf.printf "%s err fetch-failed %s\n" tag
               (if starts ("Failed to fetch " ^ src ^ ": ") then "prefix-ok"
                else "prefix-BAD:" ^ esc m)
         | Repository_cache.Invalid_branch _ ->
             Printf.printf "%s err %s\n" tag (esc m))
  in
  let kv_text () =
    match kv_get ("repository-cache:" ^ Repository.cache_path repos ref_ ()) with
    | Some json -> (
        match Json.find "attemptedAt" json with
        | Some (Json.Number t) -> t
        | _ -> "?"
      )
    | None -> "none"
  in
  run "EN1" ();
  Printf.printf "KV1 %s\n" (kv_text ());
  now := !now +. 1000.0;
  run "EN2" ();
  run "EN3" ~refresh:Repository_cache.Forced ();
  now := !now +. 86_400_000.0;
  run "EN4" ();
  run "EN5" ~refresh:Repository_cache.Never ();
  run "EN6" ~branch:"-bad" ();
  run "EN7" ~branch:"main" ();
  run "EN8" ~branch:"main" ();
  run "EN9" ~branch:"nosuch" ();
  (* origin mismatch: point origin elsewhere, ensure reclones *)
  let local = Repository.cache_path repos ref_ () in
  sh (Printf.sprintf "git -C %s remote set-url origin /nonexistent" (Filename.quote local));
  run "EN10" ();
  (* fetch failure after origin restored but source removed:
     attempt is recorded before the fetch (evidence) *)
  sh (Printf.sprintf "mv %s %s-gone" (Filename.quote src) (Filename.quote src));
  now := !now +. 1000.0;
  run "EN11" ~refresh:Repository_cache.Forced ();
  Printf.printf "KV11 %s\n" (kv_text ());
  sh (Printf.sprintf "mv %s-gone %s" (Filename.quote src) (Filename.quote src));
  run "EN12" ~refresh:Repository_cache.Forced ()
