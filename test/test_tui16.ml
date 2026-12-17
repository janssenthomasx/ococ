(* Batch23 tui16: catalog decoded-cache first frame, server plugin
   async deferral surface, remaining slot anchors + placement
   buckets, editor suspend/resume ordering. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let screens_with slots =
  { Tui_screens.default_data with plugin_slot_texts = slots }

let home_state slots =
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"mock-1" ~provider:"mock" ~model_label:"Mock One"
      ~provider_label:"MockProv" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  Tui_app.create ~width:160 ~height:40 ~screens:(screens_with slots) tui

let session_state slots =
  let session = Session.create_new ~title:"Slot session" () in
  ignore
    (Session.add_message session
       (Message.User
          {
            base =
              { id = "msg_user"; metadata = None; time_created = 1_000L };
            text = "hi";
            files = None;
            agents = None;
            skills = None;
          }));
  let tui =
    Tui.create ~model:"mock-1" ~provider:"mock" ~model_label:"Mock One"
      ~provider_label:"MockProv" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let sidebar =
    Tui_sidebar.create_sidebar ~title:"Slot session" ~tokens:10
      ~percent:1 ~directory:"~/proj:master" ~color_enabled:false ()
  in
  Tui_app.create ~width:160 ~height:40 ~sidebar
    ~screens:(screens_with slots) tui

let screen_of state =
  Tui_app.render_lines ~color:false ~width:160 ~height:40 state
  |> String.concat "\n"

let () =
  (* --- slot anchors: home.footer.status / prompt.footer.status /
     prompt.footer.file / app --- *)
  let screen =
    screen_of
      (home_state
         [
           ("append", "home.footer.status", "HOME-STATUS");
           ("append", "prompt.footer.status", "PROMPT-STATUS");
           ("append", "prompt.footer.file", "PROMPT-FILE");
           ("append", "app", "APP-SLOT");
           ("prepend", "home.footer", "HOME-BEFORE");
           ("append", "home.footer", "HOME-AFTER");
         ])
  in
  assert (contains screen "HOME-STATUS");
  assert (contains screen "PROMPT-STATUS");
  assert (contains screen "PROMPT-FILE");
  assert (contains screen "APP-SLOT");
  assert (contains screen "HOME-BEFORE");
  assert (contains screen "HOME-AFTER");
  (* app slot occupies the bottom row *)
  let lines =
    Tui_app.render_lines ~color:false ~width:160 ~height:40
      (home_state [ ("append", "app", "APP-SLOT") ])
  in
  assert (contains (List.nth lines (List.length lines - 1)) "APP-SLOT");
  (* replace suppresses the prompt footer row content *)
  let replaced =
    screen_of (home_state [ ("replace", "prompt.footer", "ONLY-FOOTER") ])
  in
  assert (contains replaced "ONLY-FOOTER");
  assert (not (contains replaced "ctrl+p commands"));
  (* last replace claim wins *)
  let last_wins =
    screen_of
      (home_state
         [
           ("replace", "prompt.footer", "FIRST-REPLACE");
           ("replace", "prompt.footer", "LAST-REPLACE");
         ])
  in
  assert (contains last_wins "LAST-REPLACE");
  assert (not (contains last_wins "FIRST-REPLACE"));
  (* --- session anchors: composer.top + sidebar placement --- *)
  let session_screen =
    screen_of
      (session_state
         [
           ("append", "session.composer.top", "COMPOSER-TOP");
           ("prepend", "sidebar.content", "SIDEBAR-TOP");
           ("append", "sidebar.content", "SIDEBAR-CONTENT");
           ("append", "sidebar.footer", "SIDEBAR-FOOTER");
           ("before", "prompt.footer", "PROMPT-BEFORE");
           ("after", "prompt.footer", "PROMPT-AFTER");
         ])
  in
  assert (contains session_screen "COMPOSER-TOP");
  assert (contains session_screen "SIDEBAR-TOP");
  assert (contains session_screen "SIDEBAR-CONTENT");
  assert (contains session_screen "SIDEBAR-FOOTER");
  assert (contains session_screen "PROMPT-BEFORE");
  assert (contains session_screen "PROMPT-AFTER");
  (* --- catalog decoded cache: warm decode skips JSON, corrupt
     cache falls back to decode --- *)
  let dir = Filename.temp_file "tui16-cache" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let options =
    Catalog_fetch.default_options ~app_version:"2.5.1"
      ~user_agent:"opencode/latest/2.5.1/cli" ~cache_dir:dir
  in
  let fetch = Catalog_fetch.create options in
  let t0 = Unix.gettimeofday () in
  let cold =
    match Catalog_fetch.get fetch with Ok catalog -> catalog | Error _ -> []
  in
  let cold_s = Unix.gettimeofday () -. t0 in
  assert (List.length cold > 100);
  (* a fresh fetch object over the same cache dir decodes from the
     marshaled cache (bundled payload digest hit) *)
  let fetch2 = Catalog_fetch.create options in
  let t1 = Unix.gettimeofday () in
  let warm =
    match Catalog_fetch.get fetch2 with Ok catalog -> catalog | Error _ -> []
  in
  let warm_s = Unix.gettimeofday () -. t1 in
  assert (List.length warm = List.length cold);
  assert (
    List.map
      (fun (snap : Models_catalog.snapshot) -> snap.provider.id)
      warm
    = List.map
        (fun (snap : Models_catalog.snapshot) -> snap.provider.id)
        cold);
  Printf.printf "catalog cold %.3fs warm %.3fs\n%!" cold_s warm_s;
  assert (warm_s < cold_s);
  (* corrupt every decoded cache file: decode still succeeds *)
  Array.iter
    (fun name ->
      if contains name "catalog-decoded-" then begin
        let oc = open_out_bin (Filename.concat dir name) in
        output_string oc "garbage";
        close_out oc
      end)
    (Sys.readdir dir);
  let fetch3 = Catalog_fetch.create options in
  (match Catalog_fetch.get fetch3 with
   | Ok catalog -> assert (List.length catalog = List.length cold)
   | Error _ -> assert false);
  (* --- editor suspend/resume ordering: suspend before editor,
     resume after, content applied --- *)
  let order = ref [] in
  Unix.putenv "VISUAL" "true";
  Unix.putenv "EDITOR" "true";
  (match
     Tui_input.open_editor
       ~suspend:(fun () -> order := "suspend" :: !order)
       ~resume:(fun () -> order := "resume" :: !order)
       "draft text"
   with
   | Ok (Some content) -> assert (content = "draft text")
   | _ -> assert false);
  assert (List.rev !order = [ "suspend"; "resume" ]);
  print_endline "test_tui16 ok"
