open Ocaml_opencode_lib

(* Memory red line: RSS must stay far below 1G in typical long
   sessions. Prints RSS per stage; assertions are generous
   budgets (shared CI load / allocator variance) but far under
   the 1G ceiling. *)

let rss_mb () =
  let channel = open_in "/proc/self/status" in
  let rec go () =
    match input_line channel with
    | line ->
        if String.length line > 6 && String.sub line 0 6 = "VmRSS:" then begin
          close_in channel;
          let fields =
            String.split_on_char ' ' line
            |> List.filter (fun s -> s <> "" && s <> "\t")
          in
          match fields with
          | _ :: kb :: _ -> float_of_string kb /. 1024.
          | _ -> 0.
        end
        else go ()
    | exception End_of_file ->
        close_in channel;
        0.
  in
  go ()

let stage name =
  Gc.minor ();
  let rss = rss_mb () in
  let stat = Gc.quick_stat () in
  Printf.printf "rss %-28s %7.1f MB  heap %7.1f MB live %7.1f MB\n%!" name
    rss
    (float_of_int stat.Gc.heap_words *. 8. /. 1048576.)
    (float_of_int stat.Gc.live_words *. 8. /. 1048576.);
  assert (rss < 1024.);
  rss

let model =
  { Message.id = "m"; providerID = "p"; variant = None }

let big_text mb =
  let chunk =
    "lorem ipsum dolor sit amet consectetur adipiscing elit sed do \
     eiusmod tempor incididunt ut labore et dolore magna aliqua\n"
  in
  let buf = Buffer.create (mb * 1024 * 1024) in
  while Buffer.length buf < mb * 1024 * 1024 do
    Buffer.add_string buf chunk
  done;
  Buffer.contents buf

let session_with n ~text =
  let session = Session.create_new () in
  for i = 1 to n do
    Session.add_user session (Printf.sprintf "question %d" i);
    ignore
      (Session.add_message session
         (Message.assistant_text ~agent:"build" ~model
            (Printf.sprintf "## Reply %d\n\n%s" i text)))
  done;
  session

let state_of session =
  let tui =
    Tui.create ~agent:"build" ~model:"m" ~provider:"p"
      ~directory:"/tmp/proj" session
  in
  Tui_app.create ~width:160 ~height:40 tui

let () =
  ignore (stage "baseline");
  (* catalog cold decode (bundled snapshot) + prepare *)
  let cache_dir =
    let path = Filename.temp_file "rss-cache" "" in
    Sys.remove path;
    Unix.mkdir path 0o700;
    path
  in
  let opts =
    {
      (Catalog_fetch.default_options ~app_version:"2.5.1"
         ~user_agent:"opencode/latest/2.5.1/cli" ~cache_dir) with
      Catalog_fetch.fetch_enabled = false;
    }
  in
  let catalog =
    match Catalog_fetch.get (Catalog_fetch.create opts) with
    | Ok catalog -> catalog
    | Error e -> failwith e.Catalog_fetch.message
  in
  ignore (stage "catalog decoded");
  let prepared = Models_catalog.prepare catalog in
  Printf.printf "catalog providers=%d prepared=%d\n%!"
    (List.length catalog) (List.length prepared);
  ignore (stage "catalog prepared");
  (* long session: 1000 messages, render (fills render cache) *)
  let session = session_with 1000 ~text:(big_text 0 ^ "short reply body") in
  let state = state_of session in
  ignore (Tui_app.image_of_state state);
  ignore (stage "1000msg rendered");
  (* scroll through history: cache fills for all messages *)
  let state =
    let rec go state n =
      if n = 0 then state
      else
        go
          (fst
             (Tui_app.step_term_event state (`Key (`Page `Up, []))))
          (n - 1)
    in
    go state 200
  in
  ignore (Tui_app.image_of_state state);
  ignore (stage "1000msg scrolled");
  (* big tool results at the real 50KB tool-output cap, x200 *)
  let big_session =
    session_with 200 ~text:(String.sub (big_text 1) 0 (50 * 1024))
  in
  let big_state = state_of big_session in
  ignore (Tui_app.image_of_state big_state);
  let big_state =
    let rec go state n =
      if n = 0 then state
      else
        go
          (fst
             (Tui_app.step_term_event state (`Key (`Page `Up, []))))
          (n - 1)
    in
    go big_state 100
  in
  ignore (Tui_app.image_of_state big_state);
  let big_rss = stage "200x50KB rendered" in
  assert (big_rss < 300.);
  (* many sessions in store: 50 sessions x 200 messages *)
  let store = Session_store.create_store () in
  for _ = 1 to 50 do
    ignore
      (Session_store.put store
         (session_with 200 ~text:"medium reply body with some text"))
  done;
  ignore (stage "50 sessions stored");
  (* dialog over long transcript *)
  let state, _ = Tui_app.dispatch_command state "model.list" in
  ignore (Tui_app.image_of_state state);
  let dialog_rss = stage "dialog open" in
  assert (dialog_rss < 300.);
  (* idle: heap high-water after churn; compact returns pages *)
  let before = stage "idle before compact" in
  Gc.compact ();
  let after = stage "idle after compact" in
  Printf.printf "compact returned %.1f MB\n%!" (before -. after);
  (* keep catalog resident like the real ctx does *)
  Printf.printf "catalog kept providers=%d prepared=%d\n%!"
    (List.length catalog) (List.length prepared);
  (* fresh-dir stacking guard: repeated get on one fetch object
     returns the same shared catalog (no re-decode copy), and
     release_transient drops pending/bundled duplicates without
     losing the cached catalog. *)
  let fetch = Catalog_fetch.create opts in
  let first =
    match Catalog_fetch.get fetch with
    | Ok catalog -> catalog
    | Error e -> failwith e.Catalog_fetch.message
  in
  for _ = 1 to 5 do
    match Catalog_fetch.get fetch with
    | Ok again -> assert (again == first)
    | Error e -> failwith e.Catalog_fetch.message
  done;
  Catalog_fetch.release_transient fetch;
  (match Catalog_fetch.get fetch with
   | Ok again -> assert (again == first)
   | Error e -> failwith e.Catalog_fetch.message);
  ignore (stage "catalog shared x6");
  (* decoded marshal retention: at most one catalog-decoded file *)
  let decoded_files =
    Sys.readdir cache_dir |> Array.to_list
    |> List.filter (fun name ->
           String.length name > 16
           && String.sub name 0 16 = "catalog-decoded-")
  in
  assert (List.length decoded_files <= 1);
  print_endline "test_rss ok"
