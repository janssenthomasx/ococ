(* gap28-tui21: custom theme discovery wiring, favorites
   section order, form mouse. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_tui21: " ^ name)

let write path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

let mkdir path = try Unix.mkdir path 0o755 with Unix.Unix_error _ -> ()

let model id ?(favorite = false) ?favorite_rank ?recent_rank () :
    Tui_dialog.model_entry =
  {
    provider_id = "p";
    provider_name = "P";
    model_id = id;
    name = id;
    favorite;
    favorite_rank;
    recent_rank;
    free = false;
    detail_text = None;
  }

let field key options : Form_present.field =
  {
    key;
    title = Some key;
    description = None;
    type_ = "string";
    required = true;
    custom = false;
    default = None;
    options;
  }

let () =
  (* --- configDirectories: config first, ancestors root->cwd,
     deduplicated; later .opencode wins --- *)
  let root =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "tui21-%d" (Unix.getpid ()))
  in
  mkdir root;
  let config = Filename.concat root "config" in
  let project = Filename.concat root "proj" in
  let nested = Filename.concat project "sub" in
  List.iter mkdir [ config; project; nested ];
  let dirs = Tui_themes.config_directories ~config ~cwd:nested in
  check "config first" (List.hd dirs = config);
  check "ancestor order"
    (let rec index_of i = function
       | [] -> -1
       | d :: rest -> if d = Filename.concat project ".opencode" then i else index_of (i + 1) rest
     in
     index_of 0 dirs
     < (let rec go i = function
          | [] -> -1
          | d :: rest ->
              if d = Filename.concat nested ".opencode" then i else go (i + 1) rest
        in
        go 0 dirs));
  let theme_dir dir =
    let dir = Filename.concat dir "themes" in
    mkdir (Filename.dirname dir);
    mkdir dir;
    dir
  in
  write
    (Filename.concat (theme_dir config) "mine.json")
    {|{"theme":{"background":"#111111"}}|};
  write
    (Filename.concat (theme_dir (Filename.concat project ".opencode")) "mine.json")
    {|{"theme":{"background":"#222222"}}|};
  write
    (Filename.concat (theme_dir config) "bogus.json")
    {|{"nope":true}|};
  let registry, ok = Tui_themes.discover_registry ~config ~cwd:nested in
  check "discovery ok" ok;
  check "custom discovered" (Tui_themes.has_theme registry "mine");
  check "non-theme filtered" (not (Tui_themes.has_theme registry "bogus"));
  check "project overrides config"
    (let themes, _ =
       Tui_themes.discover_themes
         (Tui_themes.config_directories ~config ~cwd:nested)
     in
     match List.assoc_opt "mine" themes with
     | Some document ->
         Json.find "theme" document
         |> Option.map (fun theme -> Json.find "background" theme)
         = Some (Some (Json.String "#222222"))
     | None -> false);
  check "partial theme errors not crashes"
    (match Tui_themes.resolve registry "mine" Tui_theme.Dark with
     | Error _ -> true
     | Ok _ -> false);
  (* unparseable theme file rejects the whole sync *)
  write (Filename.concat (theme_dir config) "broken.json") "{oops";
  let registry, ok = Tui_themes.discover_registry ~config ~cwd:nested in
  check "broken rejects" (not ok);
  check "broken no customs" (not (Tui_themes.has_theme registry "mine"));

  (* --- Favorites section follows preference order, not the
     server/model list order --- *)
  let dialog =
    Tui_dialog.model_dialog
      [
        model "a" ~favorite:true ~favorite_rank:2 ();
        model "b" ~favorite:true ~favorite_rank:0 ();
        model "c" ~favorite:true ~favorite_rank:1 ();
        model "d" ();
      ]
  in
  let titles =
    List.map
      (fun (item : Tui_dialog.item) -> item.title)
      (Tui_dialog.visible_options dialog)
  in
  check "favorites preference order"
    (match titles with "b" :: "c" :: "a" :: _ -> true | _ -> false);

  (* --- form mouse: hover/down selects, up confirms, tab up
     switches --- *)
  let fields =
    [
      field "one" [ ("x", "X", None); ("y", "Y", None) ];
      field "two" [ ("p", "P", None); ("q", "Q", None) ];
    ]
  in
  let view = Form_present.create_view ~title:"Pick" ~fields in
  let session = Session.create_new () in
  Session.add_user session "hi";
  let tui = Tui.create ~color_enabled:false session in
  let state =
    Tui_app.create ~width:80 ~height:24 tui
    |> fun state -> Tui_app.set_form_prompt state (Some view)
  in
  (* locate the form in the rendered frame instead of assuming
     geometry: find the Y option row and the tabs row *)
  let lines =
    Tui_app.render_lines ~color:false ~width:80 ~height:24 state
  in
  let find_row needle =
    let rec go i = function
      | [] -> failwith ("row not found: " ^ needle)
      | line :: rest ->
          let rec contains j =
            j + String.length needle <= String.length line
            && (String.sub line j (String.length needle) = needle
               || contains (j + 1))
          in
          if contains 0 then i else go (i + 1) rest
    in
    go 0 lines
  in
  let y_row = find_row "2. Y" in
  let state, outcome =
    Tui_app.form_mouse_step state (`Press `Left) ~x:10 ~y:y_row
  in
  check "press no outcome" (outcome = None);
  check "press selects"
    (match Tui_app.form_prompt_of state with
     | Some view -> view.selected = 1
     | None -> false);
  let state, outcome =
    Tui_app.form_mouse_step state `Release ~x:10 ~y:y_row
  in
  check "release no outcome multi" (outcome = None);
  check "release advances tab"
    (match Tui_app.form_prompt_of state with
     | Some view ->
         view.tab = 1
         && Form_present.answer_of view "one" = Some (Json.String "y")
     | None -> false);
  (* click the Submit tab: tabs row carries one/two/Submit *)
  let lines =
    Tui_app.render_lines ~color:false ~width:80 ~height:24 state
  in
  let tabs_row =
    let rec go i = function
      | [] -> failwith "tabs row"
      | line :: rest ->
          if
            let rec contains j =
              j + 6 <= String.length line
              && (String.sub line j 6 = "Submit" || contains (j + 1))
            in
            contains 0
          then i
          else go (i + 1) rest
    in
    go 0 lines
  in
  (* Submit starts after border+2 + "one"+2 + "two"+2, inside
     the session padding (2) *)
  let submit_x = 2 + 3 + 5 + 5 + 1 in
  let state, _ =
    Tui_app.form_mouse_step state `Release ~x:submit_x ~y:tabs_row
  in
  check "tab click review"
    (match Tui_app.form_prompt_of state with
     | Some view -> Form_present.confirm view
     | None -> false);
  print_endline "test_tui21 ok"
