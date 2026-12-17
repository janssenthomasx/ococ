(* gap27-tui20: palette setting options, upsell animation,
   permission diff split/unified, form footer presentation. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let settings =
  List.map
    (fun (setting : Tui_dialogs.setting) ->
      {
        Tui_dialog.setting_id = Tui_dialogs.setting_id setting;
        setting_title = setting.title;
        setting_category = setting.category;
        setting_keywords = setting.keywords;
      })
    Tui_dialogs.settings

let field key type_ options =
  {
    Form_present.key;
    title = Some key;
    description = None;
    type_;
    required = true;
    custom = false;
    default = None;
    options;
  }

let () =
  (* --- palette setting options: hidden unfiltered, found by
     title/keywords while filtering, Settings footer --- *)
  let palette = Tui_dialog.command_palette ~settings () in
  let visible = Tui_dialog.visible_options palette in
  assert (
    not
      (List.exists
         (fun (item : Tui_dialog.item) ->
           String.length item.value > 8
           && String.sub item.value 0 8 = "setting:")
         visible));
  let filtered = { palette with Tui_dialog.filter = "scrollbar" } in
  let visible = Tui_dialog.visible_options filtered in
  let scrollbar =
    List.find_opt
      (fun (item : Tui_dialog.item) ->
        item.value = "setting:session.scrollbar")
      visible
  in
  (match scrollbar with
  | Some item ->
      assert (item.title = "Scrollbar");
      assert (item.category = Some "Session");
      assert (item.search_footer = Some "Settings \u{00b7} Session")
  | None -> assert false);
  (* keyword search reaches settings too *)
  let filtered = { palette with Tui_dialog.filter = "animations" } in
  assert (
    List.exists
      (fun (item : Tui_dialog.item) -> item.value = "setting:animations")
      (Tui_dialog.visible_options filtered));

  (* --- upsell animation: frames differ over time, still frame
     when animations off, logo glyphs + link present --- *)
  let theme = Tui_theme.default in
  let render elapsed animate =
    Tui_notty.render_to_string ~cap:Notty.Cap.ansi ~width:100 ~height:40
      (Tui_pixel.go_upsell_image ~theme ~width:100 ~height:40
         ~elapsed_ms:elapsed ~animate ())
  in
  let frame0 = render 0. true in
  let frame1 = render 1150. true in
  let still = render 0. false in
  let still_ref = render 2300. true in
  assert (frame0 <> frame1);
  assert (still = still_ref);
  let strip_ansi text =
    let buf = Buffer.create (String.length text) in
    let rec go i =
      if i < String.length text then
        if text.[i] = '\027' then
          let rec skip j =
            if j < String.length text && text.[j] <> 'm' then skip (j + 1)
            else j + 1
          in
          go (skip i)
        else (
          Buffer.add_char buf text.[i];
          go (i + 1))
    in
    go 0;
    Buffer.contents buf
  in
  assert (contains (strip_ansi frame0) "opencode.ai/go");
  assert (contains frame0 "\u{2580}");

  (* --- permission diff: auto split >120, unified <=120,
     explicit view overrides, line numbers + hunk header --- *)
  let patch =
    "diff --git a/a.txt b/a.txt\n--- a/a.txt\n+++ b/a.txt\n\
     @@ -10,3 +10,3 @@\n context\n-old line\n+new line\n tail\n"
  in
  let request =
    Permission.make_request ~session_id:"ses_t" ~action:"edit"
      ~resources:[ "/tmp/a.txt" ]
      ~files:
        (Message.Array
           [
             Message.Object
               [ ("patch", Message.String patch) ];
           ])
      ()
  in
  let tui = Tui.create ~color_enabled:false (Session.create_new ()) in
  let live = Tui_live.request_permission (Tui_live.create tui) request in
  let wide =
    String.concat "\n"
      (Tui_live.permission_lines ~color:false ~width:140 live)
  in
  assert (contains wide "\u{2502}");
  assert (contains wide "old line");
  assert (contains wide "new line");
  assert (contains wide "11");
  let narrow =
    String.concat "\n"
      (Tui_live.permission_lines ~color:false ~width:100 live)
  in
  assert (contains narrow "- old line");
  assert (contains narrow "+ new line");
  assert (contains narrow "@@ -10,3 +10,3 @@");
  let forced_split =
    String.concat "\n"
      (Tui_live.permission_lines ~color:false ~diff_view:"split"
         ~width:100 live)
  in
  assert (contains forced_split "\u{2502}");
  let forced_unified =
    String.concat "\n"
      (Tui_live.permission_lines ~color:false ~diff_view:"unified"
         ~width:140 live)
  in
  assert (contains forced_unified "- old line");

  (* --- form footer: single select submits directly --- *)
  let single =
    Form_present.create_view ~title:"Web Search"
      ~fields:
        [
          field "choice" "string"
            [ ("allow", "Allow", None); ("disable", "Disable", None) ];
        ]
  in
  assert (Form_present.single single);
  assert (Form_present.action_label single = "submit");
  let view, outcome =
    Form_present.step_view single Form_present.Down_key
  in
  assert (outcome = None);
  let _, outcome = Form_present.step_view view Form_present.Enter_key in
  (match outcome with
  | Some (Form_present.Answered answers) ->
      assert (List.assoc_opt "choice" answers = Some (Json.String "disable"))
  | _ -> assert false);
  (* esc dismisses *)
  let _, outcome =
    Form_present.step_view single Form_present.Escape_key
  in
  assert (outcome = Some Form_present.Cancelled);

  (* --- form footer: multi-field tabs + review + submit --- *)
  let multi =
    Form_present.create_view ~title:"Setup"
      ~fields:
        [
          field "name" "string" [];
          field "tags" "multiselect"
            [ ("a", "Alpha", None); ("b", "Beta", None) ];
        ]
  in
  assert (not (Form_present.single multi));
  let view = multi in
  let view, _ = Form_present.step_view view (Form_present.Char_key "x") in
  let view, outcome = Form_present.step_view view Form_present.Enter_key in
  assert (outcome = None && view.tab = 1);
  let view, _ = Form_present.step_view view Form_present.Space_key in
  (* form.tsx: enter on a multiselect row toggles, tab advances to
     the Submit review tab for the final confirmation *)
  let view, outcome = Form_present.step_view view Form_present.Tab_key in
  assert (outcome = None && Form_present.confirm view);
  assert (Form_present.action_label view = "submit");
  assert (Form_present.display_value view (List.nth view.view_fields 1) = "Alpha");
  let _, outcome = Form_present.step_view view Form_present.Enter_key in
  (match outcome with
  | Some (Form_present.Answered answers) ->
      assert (List.assoc_opt "name" answers = Some (Json.String "x"));
      assert (
        List.assoc_opt "tags" answers
        = Some (Json.Array [ Json.String "a" ]))
  | _ -> assert false);
  (* tab cycles through review back to first field *)
  let view, _ = Form_present.step_view multi Form_present.Tab_key in
  let view, _ = Form_present.step_view view Form_present.Tab_key in
  assert (Form_present.confirm view);
  let view, _ = Form_present.step_view view Form_present.Tab_key in
  assert (view.tab = 0);
  (* required multiselect unanswered blocks submit at review *)
  let view, _ = Form_present.step_view multi Form_present.Tab_key in
  let view, _ = Form_present.step_view view Form_present.Tab_key in
  assert (Form_present.confirm view);
  let view, outcome = Form_present.step_view view Form_present.Enter_key in
  assert (outcome = None && view.error <> "");

  print_endline "test_tui20 ok"
