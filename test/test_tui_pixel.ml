(* Cell-exact dialog/toast/image rendering (lib/tui_pixel.ml):
   dialog-pair two columns at width >= 96, DialogButtons row,
   toast overlay preserving base cells, image fit + halfblock. *)

open Ocaml_opencode_lib

let theme = Tui_theme.default

let render ~width ~height img =
  Tui_notty.render_to_string ~width ~height img

let lines_of ~width ~height img =
  render ~width ~height img |> String.split_on_char '\n'

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let col_of line needle =
  let rec go i =
    if i + String.length needle > String.length line then -1
    else if String.sub line i (String.length needle) = needle then
      Tui.text_width (String.sub line 0 i)
    else go (i + 1)
  in
  go 0

let find_index pred lines =
  let rec go i = function
    | [] -> None
    | x :: rest -> if pred x then Some i else go (i + 1) rest
  in
  go 0 lines

let find_line lines needle =
  List.find_opt (fun line -> contains line needle) lines

let () =
  (* --- pair: horizontal at >= 96, left 29 + gap 2 + QR right --- *)
  let info =
    Tui_screens.pair_info_of
      ~urls:[ "http://192.168.1.5:4096" ] ~code:"abc123" ~expires_in:300
  in
  let img =
    Tui_pixel.pair_image ~theme ~width:120 ~height:40
      (Tui_screens.Pair_loaded info)
  in
  assert (Notty.I.width img = 120 && Notty.I.height img = 40);
  let lines = lines_of ~width:120 ~height:40 img in
  let intro = Option.get (find_line lines "Open a link") in
  let qr_line =
    List.find (fun line -> contains line "█" || contains line "▀") lines
  in
  (* dialog large = 88 wide centered in 120 -> left edge 16, inset 3 *)
  assert (col_of intro "Open a link" = 19);
  (* QR column is right of the 29-wide left column + gap 2 *)
  assert (col_of qr_line "█" > 19 + 29 || col_of qr_line "▀" > 19 + 29);
  (* QR flush to the inner right edge: last QR cell at 16+88-3-1 *)
  let qr_right =
    lines
    |> List.map (fun line ->
           let w = Tui.text_width (String.trim line) in
           if contains line "█" || contains line "▀" then
             col_of line (String.trim line) + w
           else 0)
    |> List.fold_left max 0
  in
  assert (qr_right = 16 + 88 - 3);
  assert (Option.is_some (find_line lines "This device"));
  assert (Option.is_some (find_line lines "Links"));
  assert (contains (render ~width:120 ~height:40 img) "expire in 5");

  (* --- pair: narrow terminal stacks, QR centered below links --- *)
  let img =
    Tui_pixel.pair_image ~theme ~width:80 ~height:40
      (Tui_screens.Pair_loaded info)
  in
  let lines = lines_of ~width:80 ~height:40 img in
  let links_row =
    find_index (fun line -> contains line "Links") lines
    |> Option.get
  in
  let qr_row =
    find_index
      (fun line -> contains line "█" || contains line "▀")
      lines
    |> Option.get
  in
  assert (qr_row > links_row);
  assert (not (Tui_pixel.pair_horizontal ~width:95));
  assert (Tui_pixel.pair_horizontal ~width:96);

  (* pair loading / failed wording unchanged *)
  let img =
    Tui_pixel.pair_image ~theme ~width:80 ~height:24 Tui_screens.Pair_loading
  in
  assert (contains (render ~width:80 ~height:24 img) "Loading server information…");
  let img =
    Tui_pixel.pair_image ~theme ~width:80 ~height:24
      (Tui_screens.Pair_failed "boom")
  in
  let text = render ~width:80 ~height:24 img in
  assert (contains text "Could not load server information");
  assert (contains text "Close and reopen Pair to try again.");

  (* --- update buttons: right-aligned, padded, no brackets --- *)
  let img =
    Tui_pixel.update_image ~theme ~width:80 ~height:24 ~active:1
      Tui_screens.Update_available
  in
  let lines = lines_of ~width:80 ~height:24 img in
  let buttons = Option.get (find_line lines "Skip") in
  assert (contains buttons "Update");
  assert (not (contains buttons "[Update]"));
  (* medium dialog 60 centered in 80 -> box 10..70, inset 3:
     buttons end flush at inner right edge 67, Skip before Update *)
  assert (col_of buttons "Skip" < col_of buttons "Update");
  assert (col_of buttons "Update" + String.length "Update" + 1 = 67);
  (* installing: no buttons *)
  let img =
    Tui_pixel.update_image ~theme ~width:80 ~height:24 ~active:0
      (Tui_screens.Update_installing "2.6.0")
  in
  let text = render ~width:80 ~height:24 img in
  assert (contains text "Updating OpenCode");
  assert (contains text "Installing OpenCode 2.6.0…");
  assert (not (contains text "Skip"));

  (* buttons_image geometry: padding 1 each side, hints left *)
  let img =
    Tui_pixel.buttons_image ~theme ~width:40
      ~hints:[ ("copy", "c") ] ~active:0 [ "Skip"; "Update" ]
  in
  assert (Notty.I.width img = 40 && Notty.I.height img = 1);
  let line = render ~width:40 ~height:1 img in
  assert (col_of line "copy" = 0);
  assert (col_of line "Update" + 6 + 1 = 40);

  (* --- toast overlay preserves base cells on both sides --- *)
  let base =
    Tui_notty.image_of_lines
      (List.init 10 (fun i ->
           Printf.sprintf "row%d %s END%d" i (String.make 60 '.') i))
  in
  let queue =
    Tui_screens.toast_show ~now_ms:0.0 Tui_screens.toast_empty
      (Tui_screens.toast_make ~variant:Tui_screens.Toast_success "saved")
  in
  let img =
    Tui_pixel.overlay_toast_image ~theme ~width:80 ~height:10 queue base
  in
  let lines = lines_of ~width:80 ~height:10 img in
  (* top=1: row 0 untouched, toast starts row 1 *)
  assert (contains (List.nth lines 0) "END0");
  assert (contains (List.nth lines 2) "saved");
  assert (contains (List.nth lines 2) "┃");
  assert (contains (List.nth lines 2) "x");
  (* base text left of the toast and the row below survive *)
  assert (contains (List.nth lines 2) "row2");
  assert (contains (List.nth lines 9) "END9");
  (* right=2: toast right border at column 77 *)
  let toast_line = List.nth lines 2 in
  let rec last_border i acc =
    if i >= String.length toast_line then acc
    else if String.sub toast_line i 3 = "┃" then
      last_border (i + 3) (Tui.text_width (String.sub toast_line 0 i))
    else last_border (i + 1) acc
  in
  assert (last_border 0 (-1) = 77);
  (* shrink-to-content: short message does not span maxWidth 60 *)
  assert (col_of toast_line "┃" > 40);

  (* toast with title + action + pending: blank rows around *)
  let queue =
    Tui_screens.toast_show ~now_ms:0.0 Tui_screens.toast_empty
      (Tui_screens.toast_make ~title:"Heads up" ~action_label:"open"
         ~variant:Tui_screens.Toast_warning "check this")
  in
  let queue =
    { queue with paused = true }
    |> fun q ->
    Tui_screens.toast_show ~now_ms:0.0 q
      (Tui_screens.toast_error "later")
  in
  let img =
    Option.get (Tui_pixel.toast_image ~theme ~width:80 queue)
  in
  let lines = lines_of ~width:(Notty.I.width img) ~height:(Notty.I.height img) img in
  assert (contains (List.nth lines 1) "Heads up");
  assert (contains (List.nth lines 1) "› open");
  assert (not (contains (List.nth lines 2) "check this"));
  assert (contains (List.nth lines 3) "check this");
  assert (contains (List.nth lines 5) "+1 more");

  (* --- image fit geometry --- *)
  assert (Tui_pixel.image_fit ~width:100 ~height:20 ~src_width:400 ~src_height:400 = (40, 20));
  assert (Tui_pixel.image_fit ~width:100 ~height:20 ~src_width:800 ~src_height:400 = (80, 20));
  assert (Tui_pixel.image_fit ~width:50 ~height:20 ~src_width:800 ~src_height:400 = (50, 13));
  assert (Tui_pixel.image_fit ~width:100 ~height:20 ~src_width:0 ~src_height:10 = (0, 0));

  (* halfblock: 2x2 red/green/blue/white -> one cell ▀ *)
  let px r g b = String.make 1 (Char.chr r) ^ String.make 1 (Char.chr g)
                 ^ String.make 1 (Char.chr b) ^ "\255" in
  let pixels = px 255 0 0 ^ px 0 255 0 ^ px 0 0 255 ^ px 255 255 255 in
  let img =
    Tui_pixel.halfblock_image ~bg:theme.dialog_background_base
      ~src_width:2 ~src_height:2 ~width:1 ~height:1 pixels
  in
  assert (contains (render ~width:1 ~height:1 img) "▀");
  (* alpha composites over the dialog background *)
  let samples =
    Tui_pixel.sample_pixels ~bg:(Tui_theme.rgb 10 20 30) ~src_width:1
      ~src_height:2 ~cols:1 ~rows:1
      (px 255 255 255 ^ "\000\000\000\000")
  in
  assert (samples.(0).(0) = (255, 255, 255));
  assert (samples.(1).(0) = (10, 20, 30));

  (* image preview: data-uri PNG decodes, footer label + actions *)
  let png_2x2 =
    "data:image/png;base64,\
     iVBORw0KGgoAAAANSUhEUgAAAAIAAAACCAYAAABytg0kAAAAEklEQVR4nGP4z8DwHwyBNBgAAEnICff5q7YNAAAAAElFTkSuQmCC"
  in
  let images =
    [
      { Tui_screens.uri = png_2x2; mention = Some "@shot.png" };
      { Tui_screens.uri = "media:deadbeef"; mention = None };
    ]
  in
  let img =
    Tui_pixel.image_preview_image ~theme ~width:120 ~height:40
      ~failed:false ~index:0 images
  in
  let text = render ~width:120 ~height:40 img in
  assert (contains text "Image 1 of 2");
  assert (contains text "@shot.png");
  assert (contains text "previous");
  assert (contains text "next");
  assert (contains text "▀");
  (* undecodable source: No preview, still framed *)
  let img =
    Tui_pixel.image_preview_image ~theme ~width:120 ~height:40
      ~failed:false ~index:1 images
  in
  let text = render ~width:120 ~height:40 img in
  assert (contains text "Image 2 of 2");
  assert (contains text "No preview");

  print_endline "test_tui_pixel ok"
