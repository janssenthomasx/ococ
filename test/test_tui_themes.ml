open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_tui_themes: " ^ name)

let hex color = Tui_theme.to_hex color

let () =
  let registry = Tui_themes.empty_registry in
  (* DEFAULT_THEMES: 32 v1 themes + opencode + classic + system *)
  check "builtin count" (List.length Tui_themes.builtin_v1_names = 32);
  check "all count" (List.length (Tui_themes.all_names registry) = 35);
  check "has dracula" (Tui_themes.has_theme registry "dracula");
  check "has system" (Tui_themes.has_theme registry "system");
  check "empty name" (not (Tui_themes.has_theme registry ""));
  check "unknown" (not (Tui_themes.has_theme registry "nope"));
  (* theme list sorted, dialog wording *)
  let list = Tui_themes.theme_list registry in
  check "list head" (List.hd list = "aura");
  check "list title" (Tui_themes.theme_list_title = "Themes");
  check "list placeholder" (Tui_themes.theme_list_placeholder = "Search themes");
  (* every built-in resolves in both modes *)
  List.iter
    (fun name ->
      List.iter
        (fun mode ->
          match Tui_themes.resolve registry name mode with
          | Ok theme -> check ("resolve " ^ name) (theme.Tui_theme.name = name)
          | Error message -> failwith (name ^ ": " ^ message))
        [ Tui_theme.Dark; Tui_theme.Light ])
    (Tui_themes.all_names registry);
  (* dracula dark tokens from assets/dracula.json via migration anchors *)
  (match Tui_themes.resolve registry "dracula" Tui_theme.Dark with
   | Ok theme ->
       check "dracula text" (hex theme.text_base = "#f8f8f2");
       check "dracula muted" (hex theme.text_muted = "#6272a4");
       check "dracula background" (hex theme.background_base = "#282a36");
       check "dracula raised" (hex theme.background_raised_base = "#21222c");
       check "dracula border" (hex theme.border_base = "#44475a");
       check "dracula error" (hex theme.text_feedback_error.base = "#ff5555");
       check "dracula syntax keyword" (hex theme.syntax.keyword = "#ff79c6")
   | Error message -> failwith message);
  (* opencode-classic v2 document *)
  (match Tui_themes.resolve registry "opencode-classic" Tui_theme.Dark with
   | Ok theme ->
       check "classic name" (theme.name = "opencode-classic");
       check "classic categorical" (List.length theme.categorical = 5)
   | Error message -> failwith message);
  (* system falls back to opencode without palette *)
  (match Tui_themes.resolve registry "system" Tui_theme.Dark with
   | Ok theme ->
       check "system fallback"
         (theme.background_base = Tui_theme.opencode_dark.background_base)
   | Error message -> failwith message);
  (* generated system theme from terminal palette *)
  let colors =
    {
      Tui_themes.default_background = Some "#101010";
      default_foreground = Some "#eeeeee";
      palette = List.init 16 (fun _ -> None);
    }
  in
  check "terminal mode dark" (Tui_themes.terminal_mode colors = Some Tui_theme.Dark);
  check "terminal mode none"
    (Tui_themes.terminal_mode { colors with default_background = None } = None);
  let registry =
    Tui_themes.set_system_theme registry
      (Some (Tui_themes.generate_system colors Tui_theme.Dark))
  in
  (match Tui_themes.resolve registry "system" Tui_theme.Dark with
   | Ok theme -> check "system text" (hex theme.text_base = "#eeeeee")
   | Error message -> failwith message);
  (* custom theme overrides builtin; invalid sources filtered *)
  let custom =
    Json.parse_exn
      {|{"defs":{"bg":"#000000"},"theme":{"primary":"#ff0000","secondary":"#00ff00","accent":"#0000ff","error":"#ff0000","warning":"#ffff00","success":"#00ff00","info":"#0000ff","text":"#ffffff","textMuted":"#888888","background":"bg","backgroundPanel":"#111111","backgroundElement":"#222222","border":"#333333","borderActive":"#444444","borderSubtle":"#222222","diffAdded":"#00ff00","diffRemoved":"#ff0000","diffContext":"#888888","diffHunkHeader":"#888888","diffHighlightAdded":"#00ff00","diffHighlightRemoved":"#ff0000","diffAddedBg":"#001100","diffRemovedBg":"#110000","diffContextBg":"#111111","diffLineNumber":"#888888","diffAddedLineNumberBg":"#001100","diffRemovedLineNumberBg":"#110000","markdownText":"#ffffff","markdownHeading":"#ff0000","markdownLink":"#0000ff","markdownLinkText":"#00ffff","markdownCode":"#00ff00","markdownBlockQuote":"#888888","markdownEmph":"#ffff00","markdownStrong":"#ffffff","markdownHorizontalRule":"#888888","markdownListItem":"#0000ff","markdownListEnumeration":"#00ffff","markdownImage":"#0000ff","markdownImageText":"#00ffff","markdownCodeBlock":"#ffffff","syntaxComment":"#888888","syntaxKeyword":"#ff00ff","syntaxFunction":"#0000ff","syntaxVariable":"#ffffff","syntaxString":"#00ff00","syntaxNumber":"#ffff00","syntaxType":"#00ffff","syntaxOperator":"#00ffff","syntaxPunctuation":"#ffffff"}}|}
  in
  let registry =
    Tui_themes.set_custom_themes Tui_themes.empty_registry
      [ ("dracula", custom); ("bogus", Json.Object []) ]
  in
  check "custom filtered" (not (Tui_themes.has_theme registry "bogus"));
  (match Tui_themes.resolve registry "dracula" Tui_theme.Dark with
   | Ok theme -> check "custom override" (hex theme.background_base = "#000000")
   | Error message -> failwith message);
  (* circular reference error wording *)
  (match
     Tui_themes.resolve_v1 ~name:"x"
       (Json.parse_exn {|{"defs":{"a":"b","b":"a"},"theme":{"text":"a"}}|})
       Tui_theme.Dark
   with
   | Error message ->
       check "circular" (message = "Circular color reference: a -> b -> a")
   | Ok _ -> failwith "circular should fail");
  (* discovery: themes/*.json, later directory overrides *)
  let root = Filename.temp_file "tui-themes" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let make dir content =
    Unix.mkdir dir 0o755;
    Unix.mkdir (Filename.concat dir "themes") 0o755;
    let channel =
      open_out (Filename.concat (Filename.concat dir "themes") "mine.json")
    in
    output_string channel content;
    close_out channel
  in
  let first = Filename.concat root "first" and second = Filename.concat root "second" in
  make first {|{"theme":{}}|};
  make second {|{"base":{}}|};
  let themes, errors = Tui_themes.discover_themes [ first; second; root ] in
  check "discovery errors" (errors = []);
  check "discovery override"
    (match List.assoc_opt "mine" themes with
     | Some document -> Json.find "base" document <> None
     | None -> false);
  (* config selection *)
  check "select default"
    (Tui_themes.select_name { name = None; mode = None } = "opencode");
  check "mode lock"
    (Tui_themes.select_mode { name = None; mode = Some "light" }
       ~terminal:(Some Tui_theme.Dark)
     = Tui_theme.Light);
  check "mode terminal"
    (Tui_themes.select_mode { name = None; mode = Some "system" }
       ~terminal:(Some Tui_theme.Light)
     = Tui_theme.Light);
  print_endline "test_tui_themes ok"
