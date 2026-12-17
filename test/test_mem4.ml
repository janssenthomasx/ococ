open Ocaml_opencode_lib

(* mem4: session lazy-load verification + store hydrate LRU.
   Default mode is the unit test (small, self-contained). Bench modes:
     seed <db> <sessions> <messages> <text-bytes>
     measure <db> <sessions>
   measure prints RSS/time for open, list, get-one, get-all. *)

let get_ok = function
  | Ok value -> value
  | Error error -> failwith (Store_wiring.error_to_string error)

let rss_kb () =
  let ic = open_in "/proc/self/status" in
  let rec go () =
    match input_line ic with
    | line when String.length line > 6 && String.sub line 0 6 = "VmRSS:" ->
        close_in ic;
        Scanf.sscanf line "VmRSS: %d kB" (fun kb -> kb)
    | _ -> go ()
    | exception End_of_file ->
        close_in ic;
        -1
  in
  go ()

let now () = Unix.gettimeofday ()

let report label t0 =
  Printf.printf "%-28s %8.1f ms  RSS %8.1f MB\n%!" label
    ((now () -. t0) *. 1000.)
    (float_of_int (rss_kb ()) /. 1024.)

let session_id i = Printf.sprintf "ses_mem4_%04d" i

let seed db sessions messages text_bytes =
  List.iter
    (fun f -> try Sys.remove f with Sys_error _ -> ())
    [ db; db ^ "-wal"; db ^ "-shm" ];
  let store = get_ok (Store_wiring.open_store db) in
  let text = String.make text_bytes 'x' in
  let t0 = now () in
  for i = 1 to sessions do
    let session =
      Session.create ~title:(Printf.sprintf "mem4 %d" i) (session_id i)
    in
    for j = 1 to messages do
      ignore
        (Session.add_message session
           (Message.user
              (Printf.sprintf "s%d m%d " i j ^ text)))
    done;
    ignore (get_ok (Store_wiring.put_session store session))
  done;
  report "seed" t0;
  Store_wiring.close store;
  let size = (Unix.stat db).Unix.st_size in
  Printf.printf "db size %.1f MB\n%!" (float_of_int size /. 1048576.)

let measure db sessions =
  report "process start" (now ());
  let t0 = now () in
  let store = get_ok (Store_wiring.open_store db) in
  report "open_store" t0;
  let cache = Store_wiring.sessions store in
  (match Sys.getenv_opt "MEM4_NO_CAP" with
   | Some _ ->
       Session_store.set_cache_limits cache ~max_hydrated:max_int
         ~max_hydrated_bytes:max_int
   | None -> ());
  Printf.printf "cached after open: %d\n%!" (Session_store.cached_count cache);
  let t0 = now () in
  let listed = Session_store.list cache ~limit:50 () in
  report "list 50 (metadata)" t0;
  Printf.printf "listed %d, cached %d\n%!" (List.length listed)
    (Session_store.cached_count cache);
  let t0 = now () in
  let listed_all = Session_store.list cache ~limit:max_int () in
  report "list all (metadata)" t0;
  Printf.printf "listed %d, cached %d\n%!" (List.length listed_all)
    (Session_store.cached_count cache);
  let t0 = now () in
  let one = Session_store.get cache (session_id 1) in
  report "get one (hydrate)" t0;
  (match one with
   | Some s ->
       Printf.printf "history %d messages\n%!" (Session.count s)
   | None -> failwith "get one failed");
  let t0 = now () in
  let total = ref 0 in
  for i = 1 to sessions do
    match Session_store.get cache (session_id i) with
    | Some s -> total := !total + Session.count s
    | None -> failwith "get failed"
  done;
  report "get all (hydrate each)" t0;
  Printf.printf "messages seen %d, cached %d, hydrated %d, hydrated_bytes %d\n%!"
    !total (Session_store.cached_count cache)
    (Session_store.hydrated_count cache)
    (Session_store.hydrated_bytes cache);
  Gc.full_major ();
  report "after full_major" (now ());
  (* Re-get the first session: history must come back intact even if
     its history was evicted, and identity must be the same object. *)
  (match (one, Session_store.get cache (session_id 1)) with
   | Some a, Some b ->
       Printf.printf "re-get first: same object %b, history %d\n%!" (a == b)
         (Session.count b)
   | _ -> failwith "re-get failed");
  Store_wiring.close store

let temp_db name =
  Filename.concat (Filename.get_temp_dir_name ())
    (Printf.sprintf "lion-mem4-%d-%s.db" (Unix.getpid ()) name)

let unit () =
  let path = temp_db "lru" in
  List.iter
    (fun f -> try Sys.remove f with Sys_error _ -> ())
    [ path; path ^ "-wal"; path ^ "-shm" ];
  let store = get_ok (Store_wiring.open_store path) in
  (* Seed 10 persisted sessions with history, then reopen so the
     cache starts empty (startup must not hydrate anything). *)
  for i = 1 to 10 do
    let session = Session.create ~title:"lru" (session_id i) in
    for j = 1 to 5 do
      ignore
        (Session.add_message session
           (Message.user (Printf.sprintf "m%d-%d" i j)))
    done;
    ignore (get_ok (Store_wiring.put_session store session))
  done;
  Store_wiring.close store;
  let store = get_ok (Store_wiring.open_store path) in
  let cache = Store_wiring.sessions store in
  assert (Session_store.cached_count cache = 0);
  assert (Session_store.hydrated_count cache = 0);
  Session_store.set_cache_limits cache ~max_hydrated:3
    ~max_hydrated_bytes:(1024 * 1024);
  (* Hydrate all 10 one by one: hydrated count never exceeds cap. *)
  let first = ref None in
  for i = 1 to 10 do
    let session =
      match Session_store.get cache (session_id i) with
      | Some s -> s
      | None -> assert false
    in
    if i = 1 then first := Some session;
    assert (Session.count session = 5);
    assert (Session_store.hydrated_count cache <= 3)
  done;
  (* Evicted history reloads intact, same object identity. *)
  (match (!first, Session_store.get cache (session_id 1)) with
   | Some a, Some b ->
       assert (a == b);
       assert (Session.count b = 5)
   | _ -> assert false);
  (* Mutations on a hydrated session survive eviction (save-on-evict):
     rename + append, force eviction with other gets, reload. *)
  let victim =
    match Session_store.get cache (session_id 2) with
    | Some s -> s
    | None -> assert false
  in
  victim.Session.title <- Some "renamed-before-evict";
  ignore (Session.add_message victim (Message.user "unsaved-append"));
  for i = 3 to 8 do
    ignore (Session_store.get cache (session_id i))
  done;
  let reloaded =
    match Session_store.get cache (session_id 2) with
    | Some s -> s
    | None -> assert false
  in
  assert (reloaded == victim);
  assert (reloaded.Session.title = Some "renamed-before-evict");
  assert (Session.count reloaded = 6);
  (* A never-persisted local session is never evicted (draft safety):
     its history is the only copy. *)
  let draft = Session.create ~title:"draft" "ses_mem4_draft" in
  ignore (Session.add_message draft (Message.user "draft-only"));
  ignore (Session_store.put cache draft);
  for i = 1 to 10 do
    ignore (Session_store.get cache (session_id i))
  done;
  assert (Session.count draft = 1);
  assert (Session_store.is_cached cache "ses_mem4_draft");
  (* list stays metadata-only: no hydration growth from listing. *)
  let before = Session_store.hydrated_count cache in
  let listed = Session_store.list cache ~limit:max_int () in
  assert (List.length listed >= 10);
  assert (Session_store.hydrated_count cache = before);
  Store_wiring.close store;
  List.iter
    (fun f -> try Sys.remove f with Sys_error _ -> ())
    [ path; path ^ "-wal"; path ^ "-shm" ];
  print_endline "test_mem4 ok"

let () =
  match Array.to_list Sys.argv with
  | [ _; "seed"; db; sessions; messages; text_bytes ] ->
      seed db (int_of_string sessions) (int_of_string messages)
        (int_of_string text_bytes)
  | [ _; "measure"; db; sessions ] -> measure db (int_of_string sessions)
  | _ -> unit ()
