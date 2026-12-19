(* par93d dialog backlog: command-palette session-ID search +
   Searching session…, model dialog integration title/connect/
   loading, session-list search wording + real project names,
   dialog scroll offset reveal + wheel scrolls view.
   Original: component/command-palette.tsx, dialog-model.tsx,
   dialog-session-list.tsx, ui/dialog-select.tsx
   scrollToSelection, util/session-mention.ts parseSessionID,
   util/project.ts projectName. *)
open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let n = String.length needle and m = String.length haystack in
  let rec go i = i + n <= m && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let session_id = "ses_" ^ String.make 26 'a'

let () =
  (* parseSessionID *)
  check "raw id" (Tui_dialog.parse_session_id session_id = Some session_id);
  check "mention id"
    (Tui_dialog.parse_session_id ("@session:" ^ session_id) = Some session_id);
  check "short ses_ rejected" (Tui_dialog.parse_session_id "ses_abc" = None);
  check "space rejected"
    (Tui_dialog.parse_session_id (session_id ^ " x") = None);
  check "trimmed" (Tui_dialog.parse_session_id ("  " ^ session_id ^ " ") = Some session_id);

  (* palette: exact id prepends session row with project label *)
  let entry =
    Tui_dialog.make_session_entry ~id:session_id ~title:"Fix bug"
      ~directory:"/work/repo/sub" ~project_id:"proj_1" ()
  in
  let palette =
    Tui_dialog.command_palette ~sessions:[ entry ]
      ~projects:[ ("proj_1", Some "My Project", Some "/work/repo") ]
      ~filter:session_id ()
  in
  let visible = Tui_dialog.visible_options palette in
  check "palette session first"
    (match visible with
     | first :: _ -> first.value = "session:" ^ session_id && first.title = "Fix bug"
     | [] -> false);
  check "palette session footer"
    (match visible with
     | first :: _ ->
         first.search_footer = Some "Session \u{00b7} My Project \u{00b7} sub"
     | [] -> false);
  (* archived + same-name label collapses *)
  let archived =
    Tui_dialog.make_session_entry ~id:session_id ~title:"Old"
      ~directory:"/work/repo" ~project_id:"proj_1" ~archived:true ()
  in
  let palette =
    Tui_dialog.command_palette ~sessions:[ archived ]
      ~projects:[ ("proj_1", Some "repo", Some "/work/repo") ]
      ~filter:("@session:" ^ session_id) ()
  in
  check "palette archived footer"
    (match Tui_dialog.visible_options palette with
     | first :: _ -> first.search_footer = Some "Archived session \u{00b7} repo"
     | [] -> false);
  (* unknown id: Searching session… no-match view while the
     remote lookup loads (par109) *)
  let palette =
    Tui_dialog.command_palette ~sessions:[] ~filter:session_id
      ~searching:true ()
  in
  check "palette searching"
    (Tui_dialog.empty_message palette = "Searching session\u{2026}");
  (* no filter: session rows hidden *)
  let palette = Tui_dialog.command_palette ~sessions:[ entry ] () in
  check "palette no-filter hides session"
    (not
       (List.exists
          (fun (item : Tui_dialog.item) ->
            String.length item.value > 8
            && String.sub item.value 0 8 = "session:")
          (Tui_dialog.visible_options palette)));

  (* model dialog integration title/connect/loading *)
  let model provider_id name =
    {
      Tui_dialog.provider_id;
      provider_name = provider_id;
      model_id = name;
      name;
      favorite = true;
      free = false;
      detail_text = None;
      recent_rank = Some 0;
      favorite_rank = Some 0;
    }
  in
  let dialog =
    Tui_dialog.model_dialog ~connected:true ~integration_id:"acme"
      ~integration_name:"Acme AI" [ model "acme" "acme-1" ]
  in
  check "model integration title" (dialog.title = "Acme AI");
  check "model connect label"
    (List.hd dialog.footer_actions = ("connect integration", "ctrl+a"));
  check "model integration no sections"
    (List.for_all
       (fun (item : Tui_dialog.item) ->
         item.category <> Some "Favorites" && item.category <> Some "Recent")
       dialog.options);
  let dialog =
    Tui_dialog.model_dialog ~connected:false ~integration_id:"acme"
      ~integration_name:"Acme AI" ~discovering:true []
  in
  check "model view all label"
    (List.hd dialog.footer_actions = ("view all integrations", "ctrl+a"));
  check "model loading empty"
    (Tui_dialog.empty_message dialog = "Loading models\u{2026}");
  let dialog = Tui_dialog.model_dialog ~connected:true [ model "acme" "acme-1" ] in
  check "model default title" (dialog.title = "Select model");

  (* session-list wording + real project name *)
  let dialog ~filter ~search_state =
    Tui_dialog.session_dialog ~filter ~search_state ~directory:"/work/repo/sub"
      ~project_id:"proj_1" ~project_name:"My Project" []
  in
  check "sessions loading"
    (Tui_dialog.empty_message (dialog ~filter:"" ~search_state:`Loading)
     = "Loading sessions\u{2026}");
  check "sessions searching"
    (Tui_dialog.empty_message (dialog ~filter:"bug" ~search_state:`Searching)
     = "Searching sessions\u{2026}");
  check "sessions no found"
    (Tui_dialog.empty_message (dialog ~filter:"bug" ~search_state:`Idle)
     = "No sessions found");
  check "sessions none available"
    (Tui_dialog.empty_message (dialog ~filter:"" ~search_state:`Idle)
     = "No sessions available");
  let error = dialog ~filter:"bug" ~search_state:`Error in
  check "sessions search error"
    (Tui_dialog.empty_message error
     = "Could not search sessions. Change the search to try again."
    && error.empty_error);
  check "sessions load error"
    (Tui_dialog.empty_message (dialog ~filter:"" ~search_state:`Error)
     = "Could not load sessions.");
  let dialog = dialog ~filter:"" ~search_state:`Idle in
  check "sessions placeholder project"
    (dialog.title_placeholder = "Search sessions in My Project");
  check "sessions title project" (dialog.title = "Sessions for My Project");
  (* projectName: stored name wins, else canonical basename *)
  let name, canonical =
    Tui_data.project_name_of
      ~project_info:(fun _ -> Some (Some "Stored", "/work/repo"))
      ~project_id:"proj_1" ~directory:"/work/repo/sub" ()
  in
  check "project stored name" (name = Some "Stored" && canonical = Some "/work/repo");
  let name, _ =
    Tui_data.project_name_of
      ~project_info:(fun _ -> Some (None, "/work/repo"))
      ~project_id:"proj_1" ~directory:"/work/repo/sub" ()
  in
  check "project canonical basename" (name = Some "repo");

  (* scroll reveal + wheel *)
  let options =
    List.init 40 (fun i ->
        Tui_dialog.make_item ~value:(string_of_int i)
          ~title:("item " ^ string_of_int i) ())
  in
  let dialog =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"T"
      ~title_placeholder:"Search" options
  in
  let offset state =
    (Tui_dialog.layout ~width:80 ~height:40 state).scroll_offset
  in
  let height =
    (Tui_dialog.layout ~width:80 ~height:40 dialog).list_height
  in
  check "list height positive" (height > 0 && height < 40);
  (* move down past the view: reveal at bottom edge *)
  let step state key =
    Tui_dialog.sync_scroll ~width:80 ~height:40 (fst (Tui_dialog.step state key))
  in
  let rec down n state =
    if n = 0 then state else down (n - 1) (step state Tui_dialog.Down)
  in
  let dialog = down height dialog in
  check "reveal bottom" (offset dialog = 1);
  (* move up inside view: offset preserved *)
  let dialog = step dialog Tui_dialog.Up in
  check "reveal preserves offset" (offset dialog = 1);
  (* move up past top: reveal at top edge, first scrolls to 0 *)
  let rec up n state =
    if n = 0 then state else up (n - 1) (step state Tui_dialog.Up)
  in
  let dialog = up (height - 1) dialog in
  check "reveal top selected" (dialog.selected = 0);
  check "reveal top" (offset dialog = 0);
  (* End reveals last at bottom; Home scrolls to 0 *)
  let dialog = step dialog Tui_dialog.End in
  check "end offset" (offset dialog = 40 - height);
  let dialog = step dialog Tui_dialog.Home in
  check "home offset" (offset dialog = 0);
  (* wrap up from first lands on last, revealed *)
  let dialog = step dialog Tui_dialog.Up in
  check "wrap up selected" (dialog.selected = 39);
  check "wrap up offset" (offset dialog = 40 - height);
  (* wheel scrolls view, selection stays *)
  let dialog = step dialog Tui_dialog.Home in
  let dialog = Tui_dialog.wheel_step ~width:80 ~height:40 dialog 3 in
  check "wheel offset" (offset dialog = 3);
  check "wheel selection stays" (dialog.selected = 0);
  let dialog = Tui_dialog.wheel_step ~width:80 ~height:40 dialog 100 in
  check "wheel clamps" (offset dialog = 40 - height);
  let dialog = Tui_dialog.wheel_step ~width:80 ~height:40 dialog (-100) in
  check "wheel clamps top" (offset dialog = 0);
  (* keyboard after wheel reveals selection minimally *)
  let dialog = Tui_dialog.wheel_step ~width:80 ~height:40 dialog 10 in
  let dialog = step dialog Tui_dialog.Down in
  check "keyboard after wheel reveals" (offset dialog = 1);
  (* render window follows offset *)
  let dialog = Tui_dialog.wheel_step ~width:80 ~height:40 dialog 5 in
  let rendered = Tui_dialog.render ~color:false ~width:80 ~height:40 dialog in
  check "render window scrolled" (contains rendered "item 6");
  check "render window hides top" (not (contains rendered "item 0\n"));
  print_endline "test_par93d ok"
