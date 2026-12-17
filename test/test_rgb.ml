open Ocaml_opencode_lib

(* rgb channel out of range crash (0.1.8): Notty.A.rgb_888 -1 2 20
   from attr_of_sgr. Transcript tool output carries its own ANSI;
   a non-numeric/colon/out-of-range channel must clamp, never
   crash. Also: prompt bottom border must not jump while typing
   opens autocomplete (absolute overlay in the original). *)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let bottom_border_row lines =
  let rec go i = function
    | [] -> -1
    | line :: rest -> if contains line "╹" then i else go (i + 1) rest
  in
  go 0 lines

let make_state ?(history = false) () =
  let session = Session.create_new () in
  if history then Session.add_user session "hi";
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  Tui_app.create ~width:120 ~height:40 tui

let with_autocomplete state count =
  let options =
    List.init count (fun i ->
        Tui_input.completion_option ~kind:Tui_input.OFile
          ~display:(Printf.sprintf "src/file%d.ml" i)
          (Printf.sprintf "src/file%d.ml" i))
  in
  {
    state with
    Tui_app.input =
      {
        state.Tui_app.input with
        text = "@fi";
        cursor = 3;
        autocomplete =
          Some
            {
              Tui_input.mode = Tui_input.Reference;
              index = 0;
              query = "fi";
              options;
              selected = 0;
            };
      };
  }

let () =
  (* exact crash shape: sentinel -1 channel, plus out-of-range,
     colon form, 256-color, malformed params *)
  let lines =
    [
      "\027[38;2;-1;2;20mneg\027[0m";
      "\027[48;2;300;999;256mbg\027[0m";
      "\027[38;2;x;2;20mnon-numeric\027[0m";
      "\027[38:2::255:0:0mcolon\027[0m";
      "\027[38:2:0:10:20:30mcolon-cs\027[0m";
      "\027[38;5;196m256\027[0m \027[48;5;999m256bg\027[0m";
      "\027[38;5;-3m256neg\027[0m";
      "\027[38;2;1;2mtruncated";
    ]
  in
  let image = Tui_notty.image_of_lines lines in
  assert (Notty.I.height image = List.length lines);
  let dimmed = Tui_notty.dim_lines lines in
  let image = Tui_notty.image_of_lines dimmed in
  assert (Notty.I.height image = List.length lines);
  assert (Tui_notty.parse_sgr_params "38:2::255:0:0" = [ 38; 2; 255; 0; 0 ]);
  assert (Tui_notty.parse_sgr_params "38;2;-1;2;20" = [ 38; 2; -1; 2; 20 ]);
  (* color construction chain clamps *)
  let c = Tui_theme.rgb (-1) 300 20 in
  assert (c.r = 0 && c.g = 255 && c.b = 20);
  let base = Tui_theme.rgb 8 8 8 and fg = Tui_theme.rgb 250 2 20 in
  List.iter
    (fun alpha ->
      let mixed = Tui_theme.tint base fg alpha in
      assert (mixed.r >= 0 && mixed.r <= 255);
      assert (mixed.g >= 0 && mixed.g <= 255);
      assert (mixed.b >= 0 && mixed.b <= 255))
    [ -1.; 0.; 0.25; 1.; 2.; Float.nan; Float.infinity ];
  let raw : Tui_theme.color = { r = -1; g = 2; b = 300; a = 255 } in
  assert (contains (Tui_theme.fg_code raw) "38;2;0;2;255");
  assert (contains (Tui_theme.bg_code raw) "48;2;0;2;255");
  assert (Tui_theme.to_hex raw = "#0002ff");
  ignore (Tui_pixel.color_attr raw);
  ignore (Tui_pixel.dim_color raw);
  let palette = [ raw ] in
  let sgr =
    Tui_feature.sgr_through_palette palette raw raw "38;2;-1;2;300"
  in
  assert (sgr = "38;2;0;2;255");
  (* prompt bottom border fixed while autocomplete opens/grows,
     home (centered block) and session alike *)
  List.iter
    (fun history ->
      let state = make_state ~history () in
      let state =
        {
          state with
          Tui_app.input =
            { state.Tui_app.input with text = "@fi"; cursor = 3 };
        }
      in
      let plain =
        Tui_app.render_lines ~color:false ~width:120 ~height:40 state
      in
      let plain_row = bottom_border_row plain in
      assert (plain_row > 0);
      let plain_cursor = Tui_app.cursor_of_state state in
      List.iter
        (fun count ->
          let state = with_autocomplete state count in
          let lines =
            Tui_app.render_lines ~color:false ~width:120 ~height:40 state
          in
          assert (List.length lines = 40);
          assert (bottom_border_row lines = plain_row);
          assert (Tui_app.cursor_of_state state = plain_cursor);
          (* overlay rows sit directly above the prompt box *)
          assert (contains (String.concat "\n" lines) "src/file0.ml"))
        [ 1; 3; 10 ])
    [ false; true ];
  print_endline "test_rgb ok"
