(* gap26-detail: home update row, sidebar title/card, dialog
   initial centered selection + footer grouping, palette order /
   home filtering, free-limit reset, upsell art, permission
   SessionQuestion presentation/keys. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let find_line lines needle =
  let rec go i = function
    | [] -> -1
    | line :: rest -> if contains line needle then i else go (i + 1) rest
  in
  go 0 lines

let () =
  (* --- palette order + home filtering --- *)
  let ids = List.map (fun (c : Tui_dialog.command) -> c.id) Tui_dialog.default_commands in
  assert (List.hd ids = "diff.open");
  let pos id =
    let rec go i = function
      | [] -> -1
      | x :: rest -> if x = id then i else go (i + 1) rest
    in
    go 0 ids
  in
  assert (pos "stats.open" < pos "docs.open");
  assert (pos "docs.open" < pos "session.aside");
  assert (pos "session.aside" < pos "prompt.queue");
  assert (pos "prompt.queue" < pos "model.list");
  assert (pos "model.list" < pos "provider.connect");
  assert (List.mem "variant.cycle" ids);
  assert (List.mem "variant.list" ids);
  let home_palette = Tui_dialog.command_palette ~home:true () in
  let home_values =
    List.map
      (fun i -> i.Tui_dialog.value)
      (Tui_dialog.visible_options home_palette)
  in
  assert (not (List.mem "session.page.up" home_values));
  assert (List.mem "diff.open" home_values);
  let session_palette = Tui_dialog.command_palette ~home:false () in
  let session_values =
    List.map
      (fun i -> i.Tui_dialog.value)
      (Tui_dialog.visible_options session_palette)
  in
  (* session scroll commands are palette:undefined in the original *)
  assert (not (List.mem "session.page.up" session_values));
  assert (List.mem "session.rename" session_values);
  (* variant.list joins the palette only with variants *)
  assert (not (List.mem "variant.list" session_values));
  let variant_palette =
    Tui_dialog.command_palette ~home:false ~has_variants:true ()
  in
  assert (
    List.mem "variant.list"
      (List.map
         (fun i -> i.Tui_dialog.value)
         (Tui_dialog.visible_options variant_palette)));

  (* --- dialog initial centered selection (themes) --- *)
  let options =
    List.init 40 (fun i ->
        Tui_dialog.make_item
          ~value:(Printf.sprintf "theme-%d" i)
          ~title:(Printf.sprintf "theme-%d" i) ())
  in
  let dialog =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Themes"
      ~title_placeholder:"Search" ~current:"theme-20" options
  in
  let lay = Tui_dialog.layout ~width:160 ~height:40 dialog in
  (* selected row centered in the list window, not bottom-anchored *)
  assert (lay.scroll_offset > 0);
  assert (lay.scroll_offset + lay.list_height > 20);
  assert (20 - lay.scroll_offset >= lay.list_height / 2 - 1);
  assert (20 - lay.scroll_offset <= lay.list_height / 2 + 1);

  (* --- model dialog footer grouping: connect left, favorite right --- *)
  let model_dialog =
    Tui_dialog.model_dialog ~connected:false
      [
        {
          Tui_dialog.provider_id = "opencode";
          provider_name = "OpenCode";
          model_id = "m1";
          name = "M1";
          favorite = false;
          free = true;
          detail_text = None;
          recent_rank = None; favorite_rank = None;
        };
      ]
  in
  assert (model_dialog.footer_secondary = 1);
  let lay = Tui_dialog.layout ~width:160 ~height:40 model_dialog in
  let fy = Option.get lay.footer_y in
  assert (
    Tui_dialog.footer_action_at ~width:160 ~height:40 model_dialog
      ~x:(lay.box_x + Tui_dialog.dialog_list_inset + 1) ~y:fy
    = Some 0);
  assert (
    Tui_dialog.footer_action_at ~width:160 ~height:40 model_dialog
      ~x:(lay.box_x + lay.box_width - Tui_dialog.dialog_list_inset - 1)
      ~y:fy
    = Some 1);

  (* --- sidebar title wrap + getting-started card geometry --- *)
  let sidebar =
    Tui_sidebar.create_sidebar ~color_enabled:false
      ~title:"New session - 2026-12-17T11:41:47.144Z" ~onboarding:true
      ~directory:"~/detail-proj:main" ()
  in
  let lines = Tui_sidebar.render_sidebar ~height:40 sidebar in
  assert (List.length lines = 40);
  assert (contains (List.nth lines 1) "New session - 2026-12-17T11:41:47.");
  assert (contains (List.nth lines 2) "144Z");
  let card = find_line lines "Getting started" in
  assert (card > 0);
  assert (contains (List.nth lines card) "\u{2b16}");
  assert (find_line lines "Connect provider" > card);
  assert (contains (List.nth lines 38) "detail-proj");

  (* --- free-limit reset format --- *)
  let noon_ms =
    (* local noon today *)
    let tm = Unix.localtime (Unix.time ()) in
    let tm = { tm with Unix.tm_hour = 12; tm_min = 52; tm_sec = 0 } in
    fst (Unix.mktime tm) *. 1000.
  in
  assert (Tui_screens.format_reset_time noon_ms = "12:52 PM");
  assert (
    contains
      (List.hd (Tui_screens.go_upsell_body_with_reset (Some "12:52 PM")))
      "Resets at 12:52 PM.");

  (* --- upsell art + centered url + buttons geometry (160x40) --- *)
  let text =
    Tui_notty.render_to_string ~width:160 ~height:40
      (Tui_pixel.go_upsell_image ~theme:Tui_theme.default ~width:160
         ~height:40 ~reset:"12:52 PM" ())
  in
  let lines = String.split_on_char '\n' text in
  assert (contains (List.nth lines 11) "Free limit reached");
  assert (contains (List.nth lines 13) "Resets at 12:52 PM.");
  assert (contains (List.nth lines 18) "\u{2580}\u{2580}\u{2580}\u{2580}");
  assert (contains (List.nth lines 22) "https://opencode.ai/go");
  assert (contains (List.nth lines 25) "subscribe");

  (* --- permission presentation per action --- *)
  let request action ?save ?tool_input resources =
    Permission.make_request ~session_id:"ses_1" ~action ~resources ?save
      ?tool_input ()
  in
  let icon, title, body =
    Tui_live.permission_presentation
      (request "read" [ "/tmp/a.txt" ]
         ~tool_input:
           (Message.Object [ ("path", Message.String "/tmp/a.txt") ]))
  in
  assert (icon = "\u{2192}" && title = "Read /tmp/a.txt");
  assert (body = [ "Path: /tmp/a.txt" ]);
  let _, title, body =
    Tui_live.permission_presentation
      (request "bash" [ "ls" ]
         ~tool_input:
           (Message.Object [ ("command", Message.String "ls -la") ]))
  in
  assert (title = "Shell command" && body = [ "$ ls -la" ]);
  let _, title, _ =
    Tui_live.permission_presentation
      (request "external_directory" [ "/etc/*" ])
  in
  assert (contains title "Access external directory /etc");
  let _, title, body =
    Tui_live.permission_presentation
      (request "websearch" []
         ~tool_input:
           (Message.Object [ ("query", Message.String "ocaml") ]))
  in
  assert (contains title "Web Search" && body = [ "Query: ocaml" ]);

  (* options: always only with save patterns *)
  assert (
    Tui_live.permission_options_of (request "read" [])
    = [ Mini_service.Once; Mini_service.Reject_option ]);
  assert (
    List.length
      (Tui_live.permission_options_of (request "read" ~save:[ "*" ] []))
    = 3);

  (* permission box lines + keys *)
  let tui = Tui.create ~color_enabled:false (Session.create_new ()) in
  let live = Tui_live.create tui in
  let live =
    Tui_live.request_permission live
      (request "edit" ~save:[ "/tmp/*" ] [ "/tmp/a.txt" ]
         ~tool_input:
           (Message.Object [ ("path", Message.String "/tmp/a.txt") ]))
  in
  let lines = Tui_live.permission_lines ~color:false ~width:100 live in
  let joined = String.concat "\n" lines in
  assert (contains joined "Permission required");
  assert (contains joined "Edit /tmp/a.txt");
  assert (contains joined "No diff provided");
  assert (contains joined "Allow once");
  assert (contains joined "Always allow");
  assert (contains joined "ctrl+f fullscreen");
  assert (contains joined "enter confirm");
  (* right/l cycles; enter on always replies immediately *)
  let live, _ = Tui_live.step_permission live (`Key (`Arrow `Right, [])) in
  let lines = Tui_live.permission_lines ~color:false ~width:100 live in
  assert (
    contains (String.concat "\n" lines)
      "This will always allow the following patterns");
  let _, action =
    Tui_live.step_permission live (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  (match action with
   | Tui_live.Permission_reply reply ->
       assert (reply.decision = Permission.Always)
   | _ -> assert false);
  (* esc rejects outright for a root session *)
  let live =
    Tui_live.request_permission (Tui_live.create tui)
      (request "shell" [ "ls" ])
  in
  let _, action = Tui_live.step_permission live (`Key (`Escape, [])) in
  (match action with
   | Tui_live.Permission_reply reply ->
       assert (reply.decision = Permission.Reject)
   | _ -> assert false);
  (* mouse option geometry *)
  assert (
    Tui_live.permission_option_at ~width:100 live 4
    = Some Mini_service.Once);

  print_endline "test_detail ok"
