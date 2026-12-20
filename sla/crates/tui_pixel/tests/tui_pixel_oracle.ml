(* Differential oracle for the tui_pixel crate: canonical lines
   from the OCaml original (lib/tui_pixel.ml over the real
   Tui_dialog/Tui_dialogs/Tui_screens/Tui_theme/Tui_util/
   Tui_graphics/Qr/Fuzzy/Image_resize closure, with stub faces
   for Notty/Tui/Message/Tui_keybind/Tui_feature/Worktree/
   Connect/Global_paths/Which_util in tests/stubs).

   Canonical image dump (mirrored by the SLA harness):
     IMG <w> <h>
     one line per row; cells separated by single spaces:
       .                void
       C<fg>/<bg>/<b>   continuation of a width-2 grapheme
       G<fg>/<bg>/<b>:<esc>   grapheme cell
     fg/bg: 6 lowercase hex digits or ------ when unset;
     b: 1 bold, 0 otherwise; esc: bytes [A-Za-z0-9] literal,
     everything else \xNN. *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if
        (b >= 48 && b <= 57) || (b >= 65 && b <= 90) || (b >= 97 && b <= 122)
      then Buffer.add_char buf c
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let color_s = function None -> "------" | Some c -> Printf.sprintf "%06x" c

let attr_s (a : Notty.A.t) =
  Printf.sprintf "%s/%s/%d" (color_s a.Notty.A.fg) (color_s a.Notty.A.bg)
    (if a.Notty.A.bold then 1 else 0)

let cell_s = function
  | Notty.Void -> "."
  | Notty.Cont a -> "C" ^ attr_s a
  | Notty.Glyph (g, a) -> "G" ^ attr_s a ^ ":" ^ esc g

let dump_img img =
  Printf.printf "IMG %d %d\n" img.Notty.w img.Notty.h;
  for y = 0 to img.Notty.h - 1 do
    let cells =
      List.init img.Notty.w (fun x ->
          cell_s img.Notty.cells.((y * img.Notty.w) + x))
    in
    Printf.printf "%s\n" (String.concat " " cells)
  done

let dump_opt_img = function
  | None -> Printf.printf "NONE\n"
  | Some img -> dump_img img

let case name = Printf.printf "== %s\n" name
let line s = Printf.printf "%s\n" s
let ints xs = String.concat "," (List.map string_of_int xs)

let theme = Tui_theme.default
let theme_light = Tui_theme.opencode Tui_theme.Light

(* ---------- fixture image encoders (stored-zlib PNG, BMP) ---------- *)

let crc_table =
  Array.init 256 (fun n ->
      let c = ref n in
      for _ = 1 to 8 do
        c := if !c land 1 <> 0 then 0xEDB88320 lxor (!c lsr 1) else !c lsr 1
      done;
      !c)

let crc32 s =
  let c = ref 0xFFFFFFFF in
  String.iter
    (fun ch ->
      c := crc_table.((!c lxor Char.code ch) land 0xFF) lxor (!c lsr 8))
    s;
  !c lxor 0xFFFFFFFF

let adler32 s =
  let a = ref 1 and b = ref 0 in
  String.iter
    (fun ch ->
      a := (!a + Char.code ch) mod 65521;
      b := (!b + !a) mod 65521)
    s;
  (!b lsl 16) lor !a

let be32 n =
  String.init 4 (fun i -> Char.chr ((n lsr (24 - (8 * i))) land 0xFF))

let le16 n = String.init 2 (fun i -> Char.chr ((n lsr (8 * i)) land 0xFF))
let le32 n = String.init 4 (fun i -> Char.chr ((n lsr (8 * i)) land 0xFF))

let zlib_stored data =
  let buf = Buffer.create (String.length data + 64) in
  Buffer.add_string buf "\x78\x01";
  let n = String.length data in
  let rec go i =
    let chunk = min 65535 (n - i) in
    let last = i + chunk >= n in
    Buffer.add_char buf (if last then '\x01' else '\x00');
    Buffer.add_string buf (le16 chunk);
    Buffer.add_string buf (le16 (chunk lxor 0xFFFF));
    Buffer.add_string buf (String.sub data i chunk);
    if not last then go (i + chunk)
  in
  go 0;
  Buffer.add_string buf (be32 (adler32 data));
  Buffer.contents buf

let png_chunk typ data =
  be32 (String.length data) ^ typ ^ data ^ be32 (crc32 (typ ^ data))

(* pixels: RGBA bytes w*h*4. filter: per-row filter byte applied
   forward (0..4 same for all rows). ctype 6 RGBA, 2 RGB, 0 gray,
   4 gray+alpha, 3 palette (palette RGB bytes + optional trns). *)
let png_encode ~w ~h ~ctype ~filter ?palette ?trns pixels =
  let ch = match ctype with 6 -> 4 | 2 -> 3 | 4 -> 2 | _ -> 1 in
  let raw_of_row y =
    let row = Bytes.create (w * ch) in
    for x = 0 to w - 1 do
      let i = ((y * w) + x) * 4 in
      let r = Char.code pixels.[i] in
      let g = Char.code pixels.[i + 1] in
      let b = Char.code pixels.[i + 2] in
      let a = Char.code pixels.[i + 3] in
      match ctype with
      | 6 ->
          Bytes.set row (x * 4) (Char.chr r);
          Bytes.set row ((x * 4) + 1) (Char.chr g);
          Bytes.set row ((x * 4) + 2) (Char.chr b);
          Bytes.set row ((x * 4) + 3) (Char.chr a)
      | 2 ->
          Bytes.set row (x * 3) (Char.chr r);
          Bytes.set row ((x * 3) + 1) (Char.chr g);
          Bytes.set row ((x * 3) + 2) (Char.chr b)
      | 4 ->
          Bytes.set row (x * 2) (Char.chr r);
          Bytes.set row ((x * 2) + 1) (Char.chr a)
      | 3 -> Bytes.set row x (Char.chr r)
      | _ -> Bytes.set row x (Char.chr r)
    done;
    Bytes.to_string row
  in
  let paeth a b c =
    let p = a + b - c in
    let pa = abs (p - a) and pb = abs (p - b) and pc = abs (p - c) in
    if pa <= pb && pa <= pc then a else if pb <= pc then b else c
  in
  let filtered =
    let buf = Buffer.create ((w * ch + 1) * h) in
    let prev = ref (String.make (w * ch) '\x00') in
    for y = 0 to h - 1 do
      let row = raw_of_row y in
      Buffer.add_char buf (Char.chr filter);
      for i = 0 to (w * ch) - 1 do
        let v = Char.code row.[i] in
        let a = if i >= ch then Char.code row.[i - ch] else 0 in
        let b = Char.code !prev.[i] in
        let c = if i >= ch then Char.code !prev.[i - ch] else 0 in
        let pred =
          match filter with
          | 1 -> a
          | 2 -> b
          | 3 -> (a + b) / 2
          | 4 -> paeth a b c
          | _ -> 0
        in
        Buffer.add_char buf (Char.chr ((v - pred) land 0xFF))
      done;
      prev := row
    done;
    Buffer.contents buf
  in
  let ihdr =
    be32 w ^ be32 h ^ String.make 1 (Char.chr 8) ^ String.make 1 (Char.chr ctype)
    ^ "\x00\x00\x00"
  in
  "\x89PNG\r\n\x1a\n" ^ png_chunk "IHDR" ihdr
  ^ (match palette with Some p -> png_chunk "PLTE" p | None -> "")
  ^ (match trns with Some t -> png_chunk "tRNS" t | None -> "")
  ^ png_chunk "IDAT" (zlib_stored filtered)
  ^ png_chunk "IEND" ""

let bmp_encode ~w ~h ~bpp pixels =
  let ch = bpp / 8 in
  let stride = ((w * ch) + 3) / 4 * 4 in
  let data_size = stride * h in
  let header =
    "BM" ^ le32 (54 + data_size) ^ le16 0 ^ le16 0 ^ le32 54 ^ le32 40
    ^ le32 w ^ le32 h ^ le16 1 ^ le16 bpp ^ le32 0 ^ le32 data_size
    ^ le32 2835 ^ le32 2835 ^ le32 0 ^ le32 0
  in
  let buf = Buffer.create (54 + data_size) in
  Buffer.add_string buf header;
  for y = h - 1 downto 0 do
    for x = 0 to w - 1 do
      let i = ((y * w) + x) * 4 in
      Buffer.add_char buf pixels.[i + 2];
      Buffer.add_char buf pixels.[i + 1];
      Buffer.add_char buf pixels.[i];
      if ch = 4 then Buffer.add_char buf pixels.[i + 3]
    done;
    for _ = 1 to stride - (w * ch) do
      Buffer.add_char buf '\x00'
    done
  done;
  Buffer.contents buf

let pixels_of spec =
  let buf = Buffer.create 256 in
  List.iter
    (fun (r, g, b, a) ->
      Buffer.add_char buf (Char.chr r);
      Buffer.add_char buf (Char.chr g);
      Buffer.add_char buf (Char.chr b);
      Buffer.add_char buf (Char.chr a))
    spec;
  Buffer.contents buf

let b64_encode s =
  let alpha =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let n = String.length s in
  let rec go i =
    if i < n then begin
      let b0 = Char.code s.[i] in
      let b1 = if i + 1 < n then Char.code s.[i + 1] else 0 in
      let b2 = if i + 2 < n then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alpha.[b0 lsr 2];
      Buffer.add_char buf alpha.[((b0 land 3) lsl 4) lor (b1 lsr 4)];
      Buffer.add_char buf
        (if i + 1 < n then alpha.[((b1 land 15) lsl 2) lor (b2 lsr 6)] else '=');
      Buffer.add_char buf (if i + 2 < n then alpha.[b2 land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let data_uri bytes = "data:image/png;base64," ^ b64_encode bytes

(* fixture pixels: 4x4 RGBA gradient + alpha variety *)
let px4 =
  pixels_of
    (List.init 16 (fun i ->
         (i * 16 mod 256, 255 - (i * 11 mod 256), i * 37 mod 256,
          if i mod 5 = 0 then 0 else if i mod 3 = 0 then 128 else 255)))

let png4 = png_encode ~w:4 ~h:4 ~ctype:6 ~filter:0 px4
let png4f = png_encode ~w:4 ~h:4 ~ctype:6 ~filter:4 px4
let png4rgb = png_encode ~w:4 ~h:4 ~ctype:2 ~filter:1 px4
let png4gray = png_encode ~w:4 ~h:4 ~ctype:0 ~filter:2 px4

let png4pal =
  png_encode ~w:4 ~h:4 ~ctype:3 ~filter:3
    ~palette:"\xff\x00\x00\x00\xff\x00\x00\x00\xff\xff\xff\x00"
    ~trns:"\x80\xff"
    (pixels_of (List.init 16 (fun i -> (i mod 4, 0, 0, 255))))

let bmp4 = bmp_encode ~w:4 ~h:4 ~bpp:24 px4
let bmp4a = bmp_encode ~w:4 ~h:4 ~bpp:32 px4

let px1 = pixels_of [ (200, 30, 90, 255) ]
let png1 = png_encode ~w:1 ~h:1 ~ctype:6 ~filter:0 px1

let px_big =
  pixels_of
    (List.init (17 * 11) (fun i ->
         ((i * 7) mod 256, (i * 13) mod 256, (i * 29) mod 256, 255)))

let png_big = png_encode ~w:17 ~h:11 ~ctype:6 ~filter:0 px_big

let () =
  (* fixture files for file-path cases (runner cwd = work dir) *)
  let write name bytes =
    let oc = open_out_bin name in
    output_string oc bytes;
    close_out oc
  in
  write "fix4.png" png4;
  write "fixbig.png" png_big;
  write "fixbad.png" "not an image at all";
  (* protocol() env case: kitty terminal *)
  Unix.putenv "TERM" "xterm-kitty";
  Unix.putenv "KITTY_WINDOW_ID" "9";
  (match Sys.getenv_opt "WEZTERM_PANE" with
   | Some _ -> Unix.putenv "WEZTERM_PANE" ""
   | None -> ());
  let bg = theme.Tui_theme.dialog_background_base in
  let base_img w h =
    Tui_pixel.fill ~width:w ~height:h theme.Tui_theme.background_base
  in
  (* ---------- prim ---------- *)
  case "prim";
  dump_img (Tui_pixel.fill ~width:3 ~height:2 theme.Tui_theme.text_base);
  dump_img (Tui_pixel.fill ~width:0 ~height:2 theme.Tui_theme.text_base);
  dump_img (Tui_pixel.fill ~width:3 ~height:0 theme.Tui_theme.text_base);
  dump_img (Tui_pixel.blank ~width:2 ~height:3);
  dump_img (Tui_pixel.blank ~width:(-1) ~height:2);
  dump_img (Tui_pixel.text ~width:5 "hello world");
  dump_img
    (Tui_pixel.text ~fg:theme.text_base ~bg:theme.background_base ~bold:true
       ~width:4 "hi");
  dump_img (Tui_pixel.text ~width:0 "x");
  dump_img (Tui_pixel.text ~width:3 "");
  dump_img (Tui_pixel.text ~width:6 "a\228\184\173b\228\184\173c");
  dump_img (Tui_pixel.text ~width:2 "e\204\129x");
  dump_img (Tui_pixel.text ~width:3 "\240\159\152\128ab");
  dump_img (Tui_pixel.text ~width:1 "\228\184\173");
  dump_img (Tui_pixel.text ~width:5 "ab cd");
  line (ints [ Tui_pixel.backdrop_alpha ]);
  let c = Tui_pixel.dim_color (Tui_theme.rgb 200 100 50) in
  line (Printf.sprintf "%d %d %d %d" c.Tui_theme.r c.g c.b c.a);
  let c = Tui_pixel.dim_color (Tui_theme.rgb 300 (-5) 128) in
  line (Printf.sprintf "%d %d %d %d" c.Tui_theme.r c.g c.b c.a);
  let c = Tui_pixel.dim_color Tui_theme.transparent in
  line (Printf.sprintf "%d %d %d %d" c.Tui_theme.r c.g c.b c.a);
  List.iter
    (fun (h, t, v, o) ->
      let s, th = Tui_pixel.scrollbar_geometry ~height:h ~total:t ~view:v ~offset:o in
      line (Printf.sprintf "%d %d %d %d -> %d %d" h t v o s th))
    [
      (10, 100, 25, 30); (8, 50, 10, 5); (8, 50, 10, 0); (8, 50, 10, 40);
      (8, 50, 10, 99); (0, 50, 10, 5); (8, 0, 10, 5); (8, 10, 10, 0);
      (8, 10, 20, 0); (5, 1000, 1, 999); (3, 7, 2, 3); (1, 100, 50, 50);
      (20, 21, 20, 1);
    ];
  dump_img
    (Tui_pixel.scrollbar_image ~theme ~height:8 ~total:50 ~view:10 ~offset:5);
  dump_img
    (Tui_pixel.scrollbar_image ~theme ~height:6 ~total:10 ~view:10 ~offset:0);
  dump_img
    (Tui_pixel.scrollbar_image ~theme ~height:1 ~total:100 ~view:50 ~offset:50);
  dump_img (Tui_pixel.paragraph ~width:10 "the quick brown fox jumps");
  dump_img (Tui_pixel.paragraph ~width:10 "");
  dump_img (Tui_pixel.paragraph ~width:5 "supercalifragilistic ok");
  dump_img (Tui_pixel.paragraph ~width:0 "abc");
  dump_img (Tui_pixel.paragraph ~width:8 "a  b   c");
  dump_img
    (Tui_pixel.paragraph ~fg:theme.text_muted ~bg ~bold:true ~width:12
       "styled words here now");
  dump_img (Tui_pixel.hard_paragraph ~width:4 "abcdefghij");
  dump_img (Tui_pixel.hard_paragraph ~width:3 "\228\184\173\228\184\173\228\184\173");
  line (String.concat "|" (Tui_pixel.hard_wrap ~width:3 "abcdefg"));
  line (String.concat "|" (Tui_pixel.hard_wrap ~width:0 "abc"));
  line (String.concat "|" (Tui_pixel.hard_wrap ~width:1 "abc"));
  line (String.concat "|" (Tui_pixel.hard_wrap ~width:2 "\228\184\173\228\184\173\228\184\173"));
  line (String.concat "|" (Tui_pixel.hard_wrap ~width:5 ""));
  dump_img
    (Tui_pixel.overlay ~x:1 ~y:1
       (Tui_pixel.fill ~width:2 ~height:2 theme.text_base)
       (Tui_pixel.fill ~width:4 ~height:3 theme.background_base));
  dump_img
    (Tui_pixel.overlay ~x:(-1) ~y:2
       (Tui_pixel.text ~width:4 "wxyz")
       (Tui_pixel.fill ~width:4 ~height:3 theme.background_base));
  dump_img
    (Tui_pixel.overlay ~x:3 ~y:(-2)
       (Tui_pixel.fill ~width:3 ~height:3 theme.text_base)
       (Tui_pixel.fill ~width:4 ~height:3 theme.background_base));
  dump_img
    (Tui_pixel.overlay ~x:0 ~y:0
       (Tui_pixel.text ~width:3 "a\228\184\173")
       (Tui_pixel.fill ~width:3 ~height:1 theme.background_base));
  dump_img
    (Tui_pixel.exact ~width:3 ~height:2
       (Tui_pixel.text ~width:10 "abcdefghij"));
  dump_img
    (Tui_pixel.exact ~bg:theme.background_base ~width:6 ~height:1
       (Tui_pixel.text ~width:2 "ab"));
  dump_img
    (Tui_pixel.exact ~bg:theme.background_base ~width:5 ~height:3
       (Tui_pixel.text ~width:3 "x"));
  dump_img (Tui_pixel.row ~bg ~width:6 (Tui_pixel.text ~width:2 "ab"));
  dump_img
    (Tui_pixel.vcat_exact ~bg ~width:5
       [ Tui_pixel.text ~width:3 "abc"; Tui_pixel.text ~width:7 "abcdefg" ]);
  dump_img (Tui_pixel.vcat_exact ~width:5 []);
  line (ints [ Tui_pixel.inset; Tui_pixel.box_width ~width:100 Tui_dialog.Medium;
               Tui_pixel.box_width ~width:100 Tui_dialog.Large;
               Tui_pixel.box_width ~width:100 Tui_dialog.Xlarge;
               Tui_pixel.box_width ~width:40 Tui_dialog.Medium;
               Tui_pixel.box_width ~width:10 Tui_dialog.Xlarge;
               Tui_pixel.box_width ~width:0 Tui_dialog.Medium ]);
  (* ---------- chrome ---------- *)
  case "chrome";
  dump_img (Tui_pixel.header_image ~theme ~width:40 "Settings");
  dump_img (Tui_pixel.header_image ~new_designs:false ~theme ~width:40 "Settings");
  dump_img
    (Tui_pixel.header_image ~theme ~width:40 ~description:"Configure things"
       "Settings");
  dump_img
    (Tui_pixel.header_image ~theme ~width:40 ~close_label:"esc close"
       ~extra:("v2.5.1", theme.text_muted) "Settings");
  dump_img
    (Tui_pixel.header_image ~theme ~width:40 ~title_bold:true ~gap:3
       ~title_prefix:"Usage \226\128\186 " "model-x");
  dump_img
    (Tui_pixel.header_image ~theme ~width:12 "A very long title here");
  dump_img (Tui_pixel.header_image ~theme ~width:6 "Hi");
  dump_img (Tui_pixel.header_image ~theme ~width:40 "");
  dump_img
    (Tui_pixel.header_image ~new_designs:false ~theme ~width:40
       ~description:"ignored in legacy" "Legacy");
  dump_img (Tui_pixel.buttons_image ~theme ~width:40 ~active:0 [ "Submit" ]);
  dump_img
    (Tui_pixel.buttons_image ~theme ~width:40 ~active:1 [ "Cancel"; "OK" ]);
  dump_img
    (Tui_pixel.buttons_image ~theme ~width:40
       ~hints:[ ("copy", "c"); ("open", "enter") ] ~active:0 [ "Submit" ]);
  dump_img (Tui_pixel.buttons_image ~theme ~width:10 ~active:5 [ "A"; "B" ]);
  dump_img (Tui_pixel.buttons_image ~theme ~width:40 ~active:0 []);
  let fa = Tui_pixel.footer_action in
  dump_img
    (Tui_pixel.footer_band_actions_image ~theme ~box_width:60
       ~secondary:[ fa "scroll" "\226\134\145/\226\134\147" ]
       ~primary:[ fa "copy" "c"; fa "save" "enter" ] ());
  dump_img
    (Tui_pixel.footer_band_actions_image ~theme ~box_width:60
       ~primary:[ fa ~color:theme.text_feedback_success.base "\226\156\147 copied" "" ]
       ());
  dump_img
    (Tui_pixel.footer_band_actions_image ~theme ~box_width:60
       ~children:(Tui_pixel.text ~width:9 "child img")
       ~primary:[ fa "ok" "enter" ] ());
  dump_img
    (Tui_pixel.footer_band_image ~theme ~box_width:60
       ~secondary:[ ("select", "\226\134\145/\226\134\147") ]
       ~primary:[ ("confirm", "enter") ] ~hovered:1 ());
  dump_img
    (Tui_pixel.footer_band_image ~theme ~box_width:24
       ~primary:[ ("a long action title", "ctrl+shift+p"); ("b", "x") ] ());
  dump_img
    (Tui_pixel.legacy_footer_actions_image ~theme ~width:40
       ~secondary:[ fa "scroll" "\226\134\145/\226\134\147"; fa "back" "esc" ]
       ~primary:[ fa "ok" "enter" ] ());
  dump_img
    (Tui_pixel.legacy_footer_actions_image ~theme ~width:40 ~terminal_width:50
       ~secondary:[ fa "one" "1"; fa "two" "2" ] ~primary:[ fa "ok" "enter" ] ());
  dump_img
    (Tui_pixel.legacy_footer_image ~theme ~width:40
       ~secondary:[ ("submit", "enter") ] ~primary:[] ());
  dump_img
    (Tui_pixel.legacy_button ~theme ~padding:2 ~active:true "ok");
  dump_img
    (Tui_pixel.legacy_button ~theme ~padding:3 ~active:false
       ~inactive_bg:theme.background_action_primary.base
       ~inactive_fg:theme.text_action_primary.base "Copy");
  dump_img
    (Tui_pixel.legacy_buttons_row ~theme ~width:30 ~gap:1
       [ Tui_pixel.legacy_button ~theme ~padding:2 ~active:false "no";
         Tui_pixel.legacy_button ~theme ~padding:2 ~active:true "yes" ]);
  List.iter
    (fun (fit, h, ch) ->
      line
        (Printf.sprintf "tight %b %d %d -> %b %d %d %d" fit h ch
           (Tui_pixel.dialog_tight ~fit ~height:h ~content_height:ch)
           (Tui_pixel.dialog_top ~fit ~centered:false ~height:h
              ~content_height:ch
              ~tight:(Tui_pixel.dialog_tight ~fit ~height:h ~content_height:ch))
           (Tui_pixel.dialog_top ~fit ~centered:true ~height:h
              ~content_height:ch
              ~tight:(Tui_pixel.dialog_tight ~fit ~height:h ~content_height:ch))
           (Tui_pixel.dialog_top ~fit ~centered:false ~height:h
              ~content_height:ch ~tight:true)))
    [ (false, 24, 10); (true, 24, 10); (true, 12, 20); (false, 12, 20);
      (true, 10, 9); (true, 40, 30); (false, 40, 30) ];
  let body1 = Tui_pixel.paragraph ~width:30 "Dialog body text that wraps around here." in
  dump_img
    (Tui_pixel.dialog_image ~theme ~width:80 ~height:24 ~size:Tui_dialog.Medium
       ~centered:false ~title:"Plain" ~body:body1 ());
  dump_img
    (Tui_pixel.dialog_image ~theme ~width:80 ~height:24 ~size:Tui_dialog.Large
       ~centered:true ~title:"Centered" ~body:body1
       ~footer:
         (Tui_pixel.footer_band_image ~theme ~box_width:88
            ~primary:[ ("ok", "enter") ] ())
       ());
  dump_img
    (Tui_pixel.dialog_image ~theme ~width:80 ~height:24 ~size:Tui_dialog.Medium
       ~centered:false ~title:"Buttons" ~body:body1
       ~buttons:(Tui_pixel.buttons_image ~theme ~width:54 ~active:0 [ "Submit" ])
       ());
  dump_img
    (Tui_pixel.dialog_image ~new_designs:false ~theme ~width:80 ~height:24
       ~size:Tui_dialog.Medium ~centered:false ~title:"Legacy" ~body:body1
       ~buttons:(Tui_pixel.buttons_image ~theme ~width:54 ~active:0 [ "Submit" ])
       ~legacy_footer:([ ("submit", "enter") ], []) ());
  dump_img
    (Tui_pixel.dialog_image ~new_designs:false ~theme ~width:80 ~height:24
       ~size:Tui_dialog.Medium ~centered:false ~title:"Legacy custom" ~body:body1
       ~legacy_footer_custom:
         (Tui_pixel.legacy_buttons_row ~theme ~width:54 ~gap:0
            [ Tui_pixel.legacy_button ~theme ~padding:3 ~active:true "ok" ])
       ());
  dump_img
    (Tui_pixel.dialog_image ~theme ~width:80 ~height:12 ~size:Tui_dialog.Medium
       ~centered:false ~title:"Tight" ~fit:true
       ~body:(Tui_pixel.paragraph ~width:54 "one two three four five six seven eight nine ten eleven twelve")
       ~footer:
         (Tui_pixel.footer_band_image ~theme ~box_width:60
            ~primary:[ ("ok", "enter") ] ())
       ());
  dump_img
    (Tui_pixel.dialog_image ~theme ~width:80 ~height:24 ~size:Tui_dialog.Medium
       ~centered:false ~title:"Bleed" ~bleed_body:true ~footer_gap:0
       ~body:(Tui_pixel.fill ~width:60 ~height:2 theme.background_raised_high)
       ~footer:
         (Tui_pixel.footer_band_image ~theme ~box_width:60
            ~primary:[ ("ok", "enter") ] ())
       ());
  dump_img
    (Tui_pixel.dialog_image ~base:(base_img 80 24) ~theme ~width:80 ~height:24
       ~size:Tui_dialog.Medium ~centered:false ~title:"Over base" ~body:body1 ());
  dump_img
    (Tui_pixel.dialog_image ~theme:theme_light ~width:60 ~height:20
       ~size:Tui_dialog.Medium ~centered:false ~title:"Light" ~body:body1 ());
  dump_img
    (Tui_pixel.dialog_image ~theme ~width:20 ~height:8 ~size:Tui_dialog.Medium
       ~centered:false ~title:"Tiny" ~body:body1 ());
  (* ---------- pair ---------- *)
  case "pair";
  let info1 : Tui_screens.pair_info =
    { links = [ "https://pair.example/abc"; "https://pair.example/def" ];
      localhost = Some "http://localhost:4096/pair"; minutes = 15; loopback = true }
  in
  let info2 : Tui_screens.pair_info =
    { links = [ "https://pair.example/xyz" ]; localhost = None; minutes = 5;
      loopback = false }
  in
  let info3 : Tui_screens.pair_info =
    { links = []; localhost = None; minutes = 1; loopback = false }
  in
  dump_img
    (Tui_pixel.pair_body_image ~theme ~width:54 ~height:20 Tui_screens.Pair_loading);
  dump_img
    (Tui_pixel.pair_body_image ~theme ~width:54 ~height:20
       (Tui_screens.Pair_failed "connection refused by peer"));
  dump_img
    (Tui_pixel.pair_body_image ~theme ~width:54 ~height:20
       (Tui_screens.Pair_loaded info1));
  dump_img (Tui_pixel.pair_content_image ~theme ~terminal_width:120 ~width:82 info1);
  dump_img (Tui_pixel.pair_content_image ~theme ~terminal_width:80 ~width:82 info1);
  dump_img (Tui_pixel.pair_content_image ~theme ~terminal_width:120 ~width:82 info2);
  dump_img (Tui_pixel.pair_content_image ~theme ~terminal_width:120 ~width:82 info3);
  dump_img
    (Tui_pixel.pair_image ~theme ~width:100 ~height:40 Tui_screens.Pair_loading);
  dump_img
    (Tui_pixel.pair_image ~theme ~width:100 ~height:40
       (Tui_screens.Pair_failed "dns lookup failed for pair host"));
  dump_img
    (Tui_pixel.pair_image ~theme ~width:100 ~height:40 (Tui_screens.Pair_loaded info1));
  dump_img
    (Tui_pixel.pair_image ~theme ~width:100 ~height:20 (Tui_screens.Pair_loaded info1));
  dump_img
    (Tui_pixel.pair_image ~theme ~width:100 ~height:20 ~scroll:5
       (Tui_screens.Pair_loaded info1));
  dump_img
    (Tui_pixel.pair_image ~base:(base_img 80 24) ~theme ~width:80 ~height:24
       (Tui_screens.Pair_loaded info2));
  (* ---------- update ---------- *)
  case "update";
  let update_states : Tui_screens.update_state list =
    [ Update_checking; Update_available; Update_available_version "1.2.3";
      Update_installing "1.2.3"; Update_installed; Update_installed_version "1.2.3";
      Update_current; Update_unavailable "offline"; Update_failed "disk full";
      Update_check_failed "timeout" ]
  in
  List.iter
    (fun st ->
      line (Tui_screens.update_title st);
      line (String.concat "|" (Tui_screens.update_lines st));
      line (String.concat "|" (Tui_screens.update_buttons st));
      dump_img (Tui_pixel.update_image ~theme ~width:80 ~height:24 ~active:0 st);
      dump_img (Tui_pixel.update_image ~theme ~width:80 ~height:24 ~active:1 st))
    update_states;
  (* ---------- toast ---------- *)
  case "toast";
  let toast1 =
    Tui_screens.toast_make ~variant:Tui_screens.Toast_info "Saved to clipboard"
  in
  let toast2 =
    Tui_screens.toast_make ~title:"Update ready" ~variant:Tui_screens.Toast_success
      ~action_label:"Restart" "Version 1.2.3 is available to install now"
  in
  let toast3 =
    Tui_screens.toast_make ~variant:Tui_screens.Toast_error
      "Something went wrong while saving the session file to disk"
  in
  let queue1 =
    { Tui_screens.toast_empty with current = Some toast1 }
  in
  let queue2 =
    { Tui_screens.toast_empty with current = Some toast2; queue = [ toast1; toast3 ] }
  in
  let queue3 = { Tui_screens.toast_empty with current = Some toast3 } in
  dump_opt_img (Tui_pixel.toast_image ~theme ~width:80 Tui_screens.toast_empty);
  dump_opt_img (Tui_pixel.toast_image ~theme ~width:80 queue1);
  dump_opt_img (Tui_pixel.toast_image ~theme ~width:80 queue2);
  dump_opt_img (Tui_pixel.toast_image ~hovered:true ~theme ~width:80 queue2);
  dump_opt_img (Tui_pixel.toast_image ~theme ~width:80 queue3);
  dump_opt_img (Tui_pixel.toast_image ~theme ~width:30 queue2);
  dump_opt_img (Tui_pixel.toast_image ~theme ~width:14 queue1);
  dump_opt_img (Tui_pixel.toast_image ~theme ~width:13 queue1);
  dump_opt_img (Tui_pixel.toast_image ~theme:theme_light ~width:80 queue2);
  dump_img (Tui_pixel.overlay_toast_image ~theme ~width:80 ~height:24 queue2 (base_img 80 24));
  dump_img (Tui_pixel.overlay_toast_image ~theme ~width:80 ~height:24 Tui_screens.toast_empty (base_img 80 24));
  List.iter
    (fun (w, q) ->
      match Tui_pixel.toast_box ~theme ~width:w q with
      | None -> line "NONE"
      | Some (x, y, bw, bh) -> line (Printf.sprintf "%d %d %d %d" x y bw bh))
    [ (80, queue1); (80, queue2); (30, queue2); (14, queue1); (80, Tui_screens.toast_empty) ];
  (* ---------- image scalars ---------- *)
  case "image";
  List.iter
    (fun (sw, sh, w, h) ->
      let c, r = Tui_pixel.image_fit ~src_width:sw ~src_height:sh ~width:w ~height:h in
      line (Printf.sprintf "%d %d %d %d -> %d %d" sw sh w h c r))
    [ (4, 4, 10, 5); (17, 11, 30, 10); (1, 1, 10, 10); (100, 50, 20, 10);
      (50, 100, 20, 10); (0, 5, 10, 10); (5, 0, 10, 10); (5, 5, 0, 10);
      (5, 5, 10, 0); (3, 3, 3, 3); (7, 3, 4, 4); (2, 2, 100, 100) ];
  let bgc = theme.background_base in
  List.iter
    (fun (px, sw, sh, cols, rows, bgv) ->
      let samples =
        Tui_pixel.sample_pixels ~bg:bgv ~src_width:sw ~src_height:sh ~cols ~rows px
      in
      line
        (String.concat " "
           (Array.to_list
              (Array.map
                 (fun row ->
                   String.concat " "
                     (Array.to_list
                        (Array.map
                           (fun (r, g, b) -> Printf.sprintf "%d,%d,%d" r g b)
                           row)))
                 samples))))
    [ (px4, 4, 4, 2, 2, bgc); (px4, 4, 4, 4, 4, bgc); (px4, 4, 4, 1, 1, bgc);
      (px4, 4, 4, 8, 2, bgc); (px1, 1, 1, 3, 3, bgc);
      (px4, 4, 4, 2, 2, Tui_theme.rgb 10 20 30);
      (px_big, 17, 11, 5, 3, bgc); (px4, 4, 4, 0, 2, bgc) ];
  dump_img
    (Tui_pixel.halfblock_image ~bg:bgc ~src_width:4 ~src_height:4 ~width:6
       ~height:3 px4);
  dump_img
    (Tui_pixel.halfblock_image ~bg:bgc ~src_width:17 ~src_height:11 ~width:10
       ~height:4 px_big);
  dump_img
    (Tui_pixel.halfblock_image ~bg:bgc ~src_width:1 ~src_height:1 ~width:3
       ~height:2 px1);
  dump_img
    (Tui_pixel.halfblock_image ~bg:bgc ~src_width:4 ~src_height:4 ~width:0
       ~height:3 px4);
  let data_uri bytes = "data:image/png;base64," ^ b64_encode bytes in
  let bytes_case name uri =
    match Tui_pixel.image_bytes_of_uri uri with
    | None -> line (name ^ " NONE")
    | Some b -> line (Printf.sprintf "%s len=%d eq4=%b" name (String.length b) (b = png4))
  in
  bytes_case "data-png" (data_uri png4);
  bytes_case "data-bmp" (data_uri bmp4);
  bytes_case "data-bad" "data:image/png;base64,!!!not-base64!!!";
  bytes_case "data-empty" "data:,";
  bytes_case "data-plain" "data:text/plain,hello";
  bytes_case "file-fix4" "file://fix4.png";
  bytes_case "plain-fix4" "fix4.png";
  bytes_case "file-missing" "file://nope-missing.png";
  bytes_case "plain-missing" "nope-missing.png";
  bytes_case "http" "http://example.com/x.png";
  bytes_case "file-host" "file://host/fix4.png";
  let img_case name uri w h =
    dump_opt_img (Tui_pixel.image_of_uri ~theme ~width:w ~height:h uri);
    line (Printf.sprintf "%s cache=%d" name (Hashtbl.length Tui_pixel.image_cache))
  in
  img_case "png4" (data_uri png4) 8 4;
  img_case "png4-again" (data_uri png4) 8 4;
  img_case "png4-big" (data_uri png4) 20 10;
  img_case "png4f" (data_uri png4f) 8 4;
  img_case "png4rgb" (data_uri png4rgb) 8 4;
  img_case "png4gray" (data_uri png4gray) 8 4;
  img_case "png4pal" (data_uri png4pal) 8 4;
  img_case "bmp4" (data_uri bmp4) 8 4;
  img_case "bmp4a" (data_uri bmp4a) 8 4;
  img_case "png1" (data_uri png1) 6 3;
  img_case "pngbig" (data_uri png_big) 20 8;
  img_case "badbytes" (data_uri "hello world") 8 4;
  img_case "missing" "file://nope-missing.png" 8 4;
  img_case "fixbig" "file://fixbig.png" 20 8;
  img_case "fixbad" "file://fixbad.png" 8 4;
  img_case "tiny" (data_uri png4) 1 1;
  (* cache clear at >=32 entries *)
  for i = 1 to 40 do
    ignore
      (Tui_pixel.image_of_uri ~theme ~width:4 ~height:2
         (Printf.sprintf "file://missing-%d.png" i))
  done;
  line (Printf.sprintf "cache-after-40 cache=%d" (Hashtbl.length Tui_pixel.image_cache));
  img_case "png4-after-clear" (data_uri png4) 8 4;
  (* ---------- preview ---------- *)
  case "preview";
  let item uri : Tui_screens.image_item = { uri; mention = None } in
  let items3 = [ item (data_uri png4); item (data_uri png_big); item "file://nope.png" ] in
  dump_img
    (Tui_pixel.image_preview_image ~theme ~width:100 ~height:30 ~failed:false
       ~index:0 [ item (data_uri png4) ]);
  dump_img
    (Tui_pixel.image_preview_image ~theme ~width:100 ~height:30 ~failed:false
       ~index:1 items3);
  dump_img
    (Tui_pixel.image_preview_image ~theme ~width:100 ~height:30 ~failed:true
       ~index:0 items3);
  dump_img
    (Tui_pixel.image_preview_image ~theme ~width:100 ~height:30 ~failed:false
       ~index:2 items3);
  dump_img
    (Tui_pixel.image_preview_image ~new_designs:false ~theme ~width:100 ~height:30
       ~failed:false ~index:1 items3);
  dump_img
    (Tui_pixel.image_preview_image ~new_designs:false ~theme ~width:100 ~height:30
       ~failed:false ~index:0 [ item (data_uri png4) ]);
  dump_img
    (Tui_pixel.image_preview_image ~theme ~width:100 ~height:30 ~failed:false
       ~index:0 []);
  dump_img
    (Tui_pixel.image_preview_image ~theme ~width:100 ~height:30 ~failed:false
       ~index:9 items3);
  dump_img
    (Tui_pixel.image_preview_image ~base:(base_img 60 20) ~theme ~width:60
       ~height:20 ~failed:false ~index:0 items3);
  (* ---------- graphics ---------- *)
  case "graphics";
  let gfx_case name protocol failed index items =
    match
      Tui_pixel.image_preview_graphics ?protocol ~width:100 ~height:30 ~failed
        ~index items
    with
    | None -> line (name ^ " NONE")
    | Some s -> line (name ^ " " ^ esc s)
  in
  gfx_case "kitty" (Some Tui_graphics.Kitty) false 0 [ item (data_uri png4) ];
  gfx_case "sixel" (Some Tui_graphics.Sixel) false 0 [ item (data_uri png4) ];
  gfx_case "blocks" (Some Tui_graphics.Blocks) false 0 [ item (data_uri png4) ];
  gfx_case "env" None false 0 [ item (data_uri png4) ];
  gfx_case "failed" (Some Tui_graphics.Kitty) true 0 [ item (data_uri png4) ];
  gfx_case "badimg" (Some Tui_graphics.Kitty) false 0 [ item "file://nope.png" ];
  gfx_case "empty" (Some Tui_graphics.Kitty) false 0 [];
  gfx_case "big" (Some Tui_graphics.Sixel) false 0 [ item (data_uri png_big) ];
  gfx_case "idx" (Some Tui_graphics.Kitty) false 5 items3;
  line (ints [ Tui_pixel.kitty_image_id ]);
  (* ---------- media scalars ---------- *)
  case "media-scalars";
  List.iter
    (fun name ->
      line
        (Printf.sprintf "mime %s -> %s" (esc name)
           (match Tui_screens.media_mime_of_name name with
            | None -> "NONE"
            | Some m -> m)))
    [ "a.png"; "a.PNG"; "a.jpg"; "a.jpeg"; "a.gif"; "a.webp"; "a.mp4"; "a.mov";
      "a.m4v"; "a.bmp"; "a.txt"; "noext"; "a."; ".png"; "a.tar.png" ];
  let kind_s = function
    | Tui_screens.Media_image -> "image"
    | Tui_screens.Media_video -> "video"
    | Tui_screens.Media_other -> "other"
  in
  List.iter
    (fun (mime, name) ->
      line
        (Printf.sprintf "kind %s %s -> %s" (esc mime) (esc name)
           (kind_s (Tui_screens.media_kind_of ~mime ~name ()))))
    [ ("image/png", ""); ("video/mp4", ""); ("application/pdf", "");
      ("", "x.png"); ("", "x.mp4"); ("", "x.bin"); ("", "");
      ("IMAGE/JPEG", ""); ("image/", ""); ("text/plain", "x.png") ];
  let mk ?name ?path ?source ?mention ~id ~kind ~mime uri =
    Tui_screens.media_make ?name ?path ?source ?mention ~id ~kind ~mime uri
  in
  List.iter
    (fun (m : Tui_screens.media_item) ->
      line
        (Printf.sprintf "playable %s -> %b name=%s path=%s unsupported=%s" m.media_id
           (Tui_screens.media_is_playable m) (esc (Tui_screens.media_name m))
           (match Tui_screens.media_path m with None -> "NONE" | Some p -> esc p)
           (match Tui_screens.media_unsupported m with
            | None -> "NONE"
            | Some ls -> String.concat "|" (List.map esc ls))))
    [
      mk ~id:"1" ~kind:Tui_screens.Media_video ~mime:"video/mp4" "file:///v/a.mp4";
      mk ~id:"2" ~kind:Tui_screens.Media_video ~mime:"video/x-matroska" "file:///v/a.mkv";
      mk ~id:"3" ~kind:Tui_screens.Media_video ~mime:"" ~name:"clip.mov" "file:///v/clip.mov";
      mk ~id:"4" ~kind:Tui_screens.Media_video ~mime:"video/quicktime" "file:///v/a.mov";
      mk ~id:"5" ~kind:Tui_screens.Media_image ~mime:"image/png" ~name:"pic.png" "file:///i/pic.png";
      mk ~id:"6" ~kind:Tui_screens.Media_other ~mime:"application/pdf" ~name:"doc.pdf" "file:///d/doc.pdf";
      mk ~id:"7" ~kind:Tui_screens.Media_other ~mime:"" "file:///d/blob";
      mk ~id:"8" ~kind:Tui_screens.Media_image ~mime:"image/png" "https://cdn.example/x.png";
      mk ~id:"9" ~kind:Tui_screens.Media_video ~mime:"video/mp4" ~path:"/local/v.mp4" "https://cdn.example/v.mp4";
      mk ~id:"10" ~kind:Tui_screens.Media_video ~mime:"video/x-m4v" "file:///C:/vids/a.m4v";
      mk ~id:"11" ~kind:Tui_screens.Media_image ~mime:"image/png" ~name:"C:\\pics\\a.png" "file:///i/a.png";
      mk ~id:"12" ~kind:Tui_screens.Media_image ~mime:"image/png" ~name:"\\\\server\\share\\a.png" "file:///i/a.png";
      mk ~id:"13" ~kind:Tui_screens.Media_image ~mime:"image/png" ~source:"file:///src%20dir/a%20b.png" "https://cdn.example/a.png";
      mk ~id:"14" ~kind:Tui_screens.Media_image ~mime:"image/png" "file://host/share/a.png";
      mk ~id:"15" ~kind:Tui_screens.Media_image ~mime:"image/png" ~name:"trailing/" "file:///i/";
    ];
  List.iter
    (fun s ->
      line
        (Printf.sprintf "dur %s -> %s tc %s" (esc s)
           (Tui_screens.media_format_duration (float_of_string s))
           (Tui_screens.media_format_timecode (float_of_string s))))
    [ "0"; "0.4"; "0.5"; "0.6"; "59.4"; "59.5"; "60"; "61"; "599"; "600";
      "3599"; "3600"; "3661.7"; "86399"; "-5"; "7200.5" ];
  List.iter
    (fun (w, n, i) ->
      let card, first, shown = Tui_screens.media_strip ~width:w ~count:n ~index:i in
      line (Printf.sprintf "strip %d %d %d -> %d %d %d" w n i card first shown))
    [ (100, 3, 0); (100, 3, 2); (100, 10, 5); (60, 10, 9); (60, 10, 0);
      (30, 5, 2); (100, 0, 0); (100, 1, 0); (200, 20, 10); (40, 2, 1) ];
  List.iter
    (fun w -> line (Printf.sprintf "pipw %d -> %d" w (Tui_screens.media_pip_width ~width:w)))
    [ 10; 30; 72; 100; 144; 200 ];
  List.iter
    (fun (w, h, a) ->
      line
        (Printf.sprintf "piph %d %d %s -> %d" w h (esc a)
           (Tui_screens.media_pip_video_height ~width:w ~height:h
              ?aspect:(if a = "-" then None else Some (float_of_string a)) ())))
    [ (48, 40, "-"); (48, 40, "1.0"); (48, 10, "0.5"); (24, 40, "4.0");
      (48, 3, "-") ];
  List.iter
    (fun (w, h, pw, vh, moved) ->
      let l, t =
        Tui_screens.media_pip_place ~width:w ~height:h ~pip_width:pw
          ~video_height:vh ?moved ()
      in
      line (Printf.sprintf "place %d %d %d %d -> %d %d" w h pw vh l t))
    [ (100, 40, 33, 10, None); (100, 40, 33, 10, Some (5, 5));
      (100, 40, 33, 10, Some (-3, 99)); (50, 20, 48, 10, None);
      (30, 15, 24, 8, Some (100, 100)) ];
  List.iter
    (fun (bw, total, gap, shown) ->
      line
        (Printf.sprintf "showtotal %d %s %d %b -> %b" bw total gap shown
           (Tui_screens.media_show_total ~bar_width:bw ~total ~gap ~shown)))
    [ (30, "10:00", 2, false); (15, "10:00", 2, false); (17, "10:00", 2, false);
      (10, "1:00", 1, true); (9, "1:00", 1, true); (20, "1:00:00", 2, false) ];
  List.iter
    (fun (pos, dur, w) ->
      line
        (Printf.sprintf "seek %s %s %d -> %d" (esc pos) (esc dur) w
           (Tui_screens.media_seek_head ~position:(float_of_string pos)
              ~duration:(float_of_string dur) ~width:w)))
    [ ("0", "60", 20); ("30", "60", 20); ("60", "60", 20); ("90", "60", 20);
      ("10", "0", 20); ("10", "60", 1); ("10", "60", 0); ("59.9", "60", 20) ];
  line (Printf.sprintf "roomy %b %b" (Tui_screens.media_roomy ~height:22) (Tui_screens.media_roomy ~height:21));
  line (Printf.sprintf "filmstrip %b %b %b"
          (Tui_screens.media_filmstrip ~count:2 ~height:24)
          (Tui_screens.media_filmstrip ~count:1 ~height:24)
          (Tui_screens.media_filmstrip ~count:2 ~height:23));
  List.iter
    (fun (title, entries) ->
      line ("keys " ^ title);
      List.iter (fun (k, l) -> line (Printf.sprintf "  %s = %s" (esc k) (esc l))) entries)
    Tui_screens.media_keys_groups;
  (* ---------- media images ---------- *)
  case "media";
  let transport w gap playing pos dur muted loop audio =
    Tui_pixel.media_transport_row ~theme ~bg ~width:w ~gap ~playing ~position:pos
      ~duration:dur ~muted ~loop ~has_audio:audio
  in
  dump_img (transport 60 2 true 30.0 60.0 false false true);
  dump_img (transport 60 2 false 0.0 0.0 true true true);
  dump_img (transport 40 2 true 3661.0 7200.0 false true false);
  dump_img (transport 25 1 true 5.0 9.0 false false true);
  dump_img (transport 20 2 true 5.0 600.0 false false true);
  dump_img (transport 12 1 false 0.0 30.0 true false false);
  dump_img (Tui_pixel.media_failure_box ~theme ~bg ~width:80 ~height:12 [ "No preview for this file"; "application/pdf" ]);
  dump_img (Tui_pixel.media_failure_box ~theme ~bg ~width:40 ~height:8 [ "Only line" ]);
  dump_img (Tui_pixel.media_failure_box ~theme ~bg ~width:20 ~height:6 [ "A very long failure message that should truncate"; "second"; "third" ]);
  let m_img = mk ~id:"i1" ~kind:Tui_screens.Media_image ~mime:"image/png" ~name:"photo.png" ~path:"fix4.png" "file://fix4.png" in
  let m_img_uri = mk ~id:"i2" ~kind:Tui_screens.Media_image ~mime:"image/png" ~name:"big.png" (data_uri png_big) in
  let m_vid = mk ~id:"v1" ~kind:Tui_screens.Media_video ~mime:"video/mp4" ~name:"clip.mp4" "file:///v/clip.mp4" in
  let m_vid_bad = mk ~id:"v2" ~kind:Tui_screens.Media_video ~mime:"video/x-matroska" ~name:"movie.mkv" "file:///v/movie.mkv" in
  let m_other = mk ~id:"o1" ~kind:Tui_screens.Media_other ~mime:"application/pdf" ~name:"doc.pdf" "file:///d/doc.pdf" in
  let m_broken = mk ~id:"i3" ~kind:Tui_screens.Media_image ~mime:"image/png" ~name:"gone.png" "file://nope.png" in
  let viewer ?(new_designs = true) ~width ~height ~index ~playing ~position ~duration
      ~muted ~volume ~loop ~info ~keys ~keys_scroll ~osd ~zoom items =
    Tui_pixel.media_viewer_image ~new_designs ~theme ~width ~height ~index ~playing
      ~position ~duration ~muted ~volume ~loop ~info ~keys ~keys_scroll ~osd ~zoom
      items
  in
  dump_img (viewer ~width:100 ~height:30 ~index:0 ~playing:false ~position:0.0 ~duration:0.0 ~muted:false ~volume:0.8 ~loop:false ~info:false ~keys:false ~keys_scroll:0 ~osd:None ~zoom:1.0 [ m_img ]);
  dump_img (viewer ~width:100 ~height:30 ~index:0 ~playing:true ~position:12.5 ~duration:95.0 ~muted:false ~volume:0.5 ~loop:true ~info:false ~keys:false ~keys_scroll:0 ~osd:None ~zoom:1.0 [ m_vid ]);
  dump_img (viewer ~width:100 ~height:30 ~index:0 ~playing:false ~position:0.0 ~duration:0.0 ~muted:true ~volume:0.0 ~loop:false ~info:false ~keys:false ~keys_scroll:0 ~osd:None ~zoom:1.0 [ m_vid_bad ]);
  dump_img (viewer ~width:100 ~height:30 ~index:0 ~playing:false ~position:0.0 ~duration:0.0 ~muted:false ~volume:0.8 ~loop:false ~info:false ~keys:false ~keys_scroll:0 ~osd:None ~zoom:1.0 [ m_other ]);
  dump_img (viewer ~width:100 ~height:30 ~index:0 ~playing:false ~position:0.0 ~duration:0.0 ~muted:false ~volume:0.8 ~loop:false ~info:false ~keys:false ~keys_scroll:0 ~osd:None ~zoom:1.0 [ m_broken ]);
  dump_img (viewer ~width:100 ~height:30 ~index:0 ~playing:false ~position:0.0 ~duration:0.0 ~muted:false ~volume:0.8 ~loop:false ~info:false ~keys:false ~keys_scroll:0 ~osd:None ~zoom:1.0 []);
  dump_img (viewer ~width:100 ~height:30 ~index:1 ~playing:true ~position:3.0 ~duration:60.0 ~muted:false ~volume:1.0 ~loop:false ~info:false ~keys:false ~keys_scroll:0 ~osd:(Some "Volume 100%") ~zoom:1.0 [ m_img; m_vid; m_other ]);
  dump_img (viewer ~width:100 ~height:30 ~index:0 ~playing:false ~position:0.0 ~duration:0.0 ~muted:false ~volume:0.8 ~loop:false ~info:true ~keys:false ~keys_scroll:0 ~osd:None ~zoom:2.5 [ m_img ]);
  dump_img (viewer ~width:100 ~height:30 ~index:0 ~playing:true ~position:3.0 ~duration:60.0 ~muted:true ~volume:0.35 ~loop:false ~info:true ~keys:false ~keys_scroll:0 ~osd:None ~zoom:1.0 [ m_vid ]);
  dump_img (viewer ~width:100 ~height:30 ~index:0 ~playing:false ~position:0.0 ~duration:0.0 ~muted:false ~volume:0.8 ~loop:false ~info:false ~keys:true ~keys_scroll:0 ~osd:None ~zoom:1.0 [ m_img ]);
  dump_img (viewer ~width:60 ~height:16 ~index:0 ~playing:false ~position:0.0 ~duration:0.0 ~muted:false ~volume:0.8 ~loop:false ~info:false ~keys:true ~keys_scroll:3 ~osd:None ~zoom:1.0 [ m_img ]);
  dump_img (viewer ~width:100 ~height:14 ~index:2 ~playing:false ~position:0.0 ~duration:0.0 ~muted:false ~volume:0.8 ~loop:false ~info:false ~keys:false ~keys_scroll:0 ~osd:None ~zoom:1.0 [ m_img; m_img_uri; m_vid ]);
  dump_img (viewer ~new_designs:false ~width:100 ~height:30 ~index:0 ~playing:true ~position:3.0 ~duration:60.0 ~muted:false ~volume:0.8 ~loop:false ~info:false ~keys:false ~keys_scroll:0 ~osd:None ~zoom:1.0 [ m_vid ]);
  let pip_case name item playing pos dur muted loop moved =
    let l, t, img =
      Tui_pixel.media_pip_image ~theme ~width:100 ~height:40 ~item ~playing
        ~position:pos ~duration:dur ~muted ~loop ?moved ()
    in
    line (Printf.sprintf "%s %d %d" name l t);
    dump_img img
  in
  pip_case "pip-vid" m_vid true 10.0 60.0 false true None;
  pip_case "pip-img" m_img false 0.0 0.0 false false None;
  pip_case "pip-moved" m_vid false 0.0 0.0 true false (Some (2, 3));
  pip_case "pip-bad" m_vid_bad false 0.0 0.0 false false None;
  (* ---------- spans ---------- *)
  case "spans";
  let sp fg bold text : Tui_pixel.span = { span_text = text; span_fg = fg; span_bold = bold } in
  let spans1 =
    [ sp theme.text_base false "hello "; sp theme.text_muted true "bold world";
      sp theme.text_base false " again and again" ]
  in
  List.iter
    (fun (text, space, s) ->
      line (Printf.sprintf "tok %s %b %s %b" (esc text) space (esc s.Tui_pixel.span_text) s.span_bold))
    (Tui_pixel.span_tokens spans1);
  dump_img (Tui_pixel.styled_paragraph ~bg ~width:20 spans1);
  dump_img (Tui_pixel.styled_paragraph ~bg ~width:10 spans1);
  dump_img (Tui_pixel.styled_paragraph ~bg ~width:0 spans1);
  dump_img (Tui_pixel.styled_paragraph ~bg ~width:15 []);
  dump_img
    (Tui_pixel.styled_paragraph ~bg ~width:12
       [ sp theme.text_base false "supercalifragilistic" ]);
  dump_img
    (Tui_pixel.styled_paragraph ~bg ~width:10
       [ sp theme.text_base false "word   "; sp theme.text_muted false "next" ]);
  dump_img
    (Tui_pixel.styled_paragraph ~bg ~width:10
       [ sp theme.text_base false "   "; sp theme.text_base false "lead" ]);
  dump_img
    (Tui_pixel.styled_paragraph ~bg ~width:8
       [ sp theme.text_base false "a b c d e f g" ]);
  dump_img (Tui_pixel.span_image bg (sp theme.text_feedback_error.base true "err!") "err!");
  dump_img
    (Tui_pixel.scroll_image ~bg ~width:10 ~view_height:2 ~offset:1
       (Tui_pixel.vcat_exact ~width:10
          [ Tui_pixel.text ~width:3 "one"; Tui_pixel.text ~width:3 "two";
            Tui_pixel.text ~width:5 "three"; Tui_pixel.text ~width:4 "four" ]));
  dump_img
    (Tui_pixel.scroll_image ~bg ~width:10 ~view_height:5 ~offset:99
       (Tui_pixel.text ~width:3 "one"));
  dump_img
    (Tui_pixel.scroll_image ~bg ~width:10 ~view_height:0 ~offset:0
       (Tui_pixel.text ~width:3 "one"));
  dump_img
    (Tui_pixel.gap_rows ~bg ~width:8
       [ Tui_pixel.text ~width:3 "one"; Tui_pixel.text ~width:3 "two" ]);
  dump_img (Tui_pixel.gap_rows ~bg ~width:8 []);
  dump_img (Tui_pixel.gap_rows ~bg ~width:8 [ Tui_pixel.text ~width:3 "one" ]);
  dump_img (Tui_pixel.legacy_ok_button ~theme);
  (* ---------- panels ---------- *)
  case "panels";
  dump_img (Tui_pixel.help_image ~theme ~width:80 ~height:24 "ctrl+p");
  dump_img (Tui_pixel.help_image ~new_designs:false ~theme ~width:80 ~height:24 "ctrl+p");
  dump_img (Tui_pixel.help_image ~theme ~width:40 ~height:20 "cmd+shift+p");
  dump_img (Tui_pixel.status_image ~theme ~width:80 ~height:24 []);
  let servers : Tui_dialogs.mcp_server list =
    [ { name = "filesystem"; status = "connected"; error = None; integration_id = Some "fs1" };
      { name = "broken-server"; status = "failed"; error = Some "spawn ENOENT"; integration_id = None };
      { name = "off"; status = "disabled"; error = None; integration_id = None };
      { name = "authy"; status = "needs_auth"; error = Some "token expired"; integration_id = None };
      { name = "authy2"; status = "needs_auth"; error = None; integration_id = None };
      { name = "pend"; status = "pending"; error = None; integration_id = None };
      { name = "a-very-long-server-name-that-wraps"; status = "failed"; error = None; integration_id = None } ]
  in
  dump_img (Tui_pixel.status_image ~theme ~width:80 ~height:24 servers);
  dump_img (Tui_pixel.status_image ~theme ~width:50 ~height:24 servers);
  let entries : Tui_dialogs.debug_entry list =
    [ { label = "Version"; value = "2.5.1" };
      { label = "Session"; value = "ses_0123456789abcdef" };
      { label = "A very long label here"; value = "some value that is also quite long and wraps" };
      { label = "OS"; value = "" } ]
  in
  dump_img (Tui_pixel.debug_image ~theme ~width:100 ~height:30 ~copied:false entries);
  dump_img (Tui_pixel.debug_image ~theme ~width:100 ~height:30 ~copied:true entries);
  dump_img (Tui_pixel.debug_image ~theme ~width:100 ~height:30 ~copied:false []);
  dump_img (Tui_pixel.usage_image ~theme ~width:80 ~height:24 []);
  dump_img
    (Tui_pixel.usage_image ~theme ~width:80 ~height:24
       [ "OpenCode Go"; "5h limit: 42% used"; "Resets in 2h"; "Workspace: acme";
         "Console limits"; "Console limits reset tomorrow"; "Sign in to see more";
         "No limits apply to this model."; "Loading\226\128\166";
         "Weekly: 10% used" ]);
  dump_img
    (Tui_pixel.usage_image ~theme ~width:50 ~height:24
       [ "A long usage line that wraps across the dialog width nicely" ]);
  let highlights : Tui_screens.highlight list =
    [ { highlight_title = "Faster startup"; body = "Run `opencode --fast` to try it. The `serve` command also benefits." };
      { highlight_title = "New themes"; body = "No backticks here at all." };
      { highlight_title = "`code` title"; body = "`a` and `b` and `c" } ]
  in
  dump_img (Tui_pixel.highlights_body_image ~theme ~width:82 highlights);
  dump_img (Tui_pixel.highlights_body_image ~theme ~width:82 []);
  dump_img (Tui_pixel.highlights_image ~theme ~width:80 ~height:24 ~version:"2.5.1" highlights);
  dump_img (Tui_pixel.highlights_image ~theme ~width:80 ~height:16 ~offset:3 ~version:"2.5.1" highlights);
  dump_img (Tui_pixel.highlights_image ~new_designs:false ~theme ~width:80 ~height:24 ~version:"2.5.1" highlights);
  let shell1 : Tui_screens.shell_view =
    { shell_command = "ls -la /some/dir"; shell_status = Tui_screens.Shell_exited (Some 0);
      shell_output = Some "file1\nfile2\nfile3"; shell_omitted = false; shell_error = None }
  in
  let shell2 : Tui_screens.shell_view =
    { shell_command = "make test"; shell_status = Tui_screens.Shell_running;
      shell_output = None; shell_omitted = true; shell_error = Some "killed by signal" }
  in
  let shell3 : Tui_screens.shell_view =
    { shell_command = "echo hi"; shell_status = Tui_screens.Shell_exited None;
      shell_output = Some ""; shell_omitted = false; shell_error = None }
  in
  let shell4 : Tui_screens.shell_view =
    { shell_command = "sleep 100"; shell_status = Tui_screens.Shell_timeout;
      shell_output = Some "\027[31mred\027[0m plain\r\nnext\rlast"; shell_omitted = false;
      shell_error = None }
  in
  dump_img (Tui_pixel.shell_image ~theme ~width:120 ~height:30 ~copied:None shell1);
  dump_img (Tui_pixel.shell_image ~theme ~width:120 ~height:30 ~copied:(Some Tui_screens.Shell_copy_command) shell1);
  dump_img (Tui_pixel.shell_image ~theme ~width:120 ~height:30 ~copied:(Some Tui_screens.Shell_copy_output) shell2);
  dump_img (Tui_pixel.shell_image ~theme ~width:120 ~height:30 ~copied:None shell3);
  dump_img (Tui_pixel.shell_image ~theme ~width:120 ~height:30 ~copied:None shell4);
  dump_img (Tui_pixel.shell_image ~theme ~width:50 ~height:20 ~copied:None shell1);
  dump_img (Tui_pixel.shell_image ~new_designs:false ~theme ~width:120 ~height:30 ~copied:None shell1);
  dump_img (Tui_pixel.shell_image ~theme ~width:120 ~height:20 ~offset:2 ~copied:None
              { shell1 with shell_output = Some "l1\nl2\nl3\nl4\nl5\nl6\nl7\nl8" });
  let err1 : Tui_screens.error_details =
    { error_title = "Provider error"; source = Some "/home/user/project/src/main.ml";
      error = "Connection reset by peer\nwhile streaming response";
      context = Some "ctx"; diagnostic_ref = Some "diag-123" }
  in
  let err2 : Tui_screens.error_details =
    { error_title = "Boom"; source = None; error = "single line failure";
      context = None; diagnostic_ref = None }
  in
  dump_img (Tui_pixel.error_image ~theme ~width:80 ~height:24 ~copied:false err1);
  dump_img (Tui_pixel.error_image ~theme ~width:80 ~height:24 ~copied:true err1);
  dump_img (Tui_pixel.error_image ~theme ~width:80 ~height:24 ~copied:false err2);
  dump_img (Tui_pixel.error_image ~new_designs:false ~theme ~width:80 ~height:24 ~copied:false err1);
  dump_img
    (Tui_pixel.error_image ~theme ~width:80 ~height:20 ~offset:2 ~copied:false
       { err2 with error = "a\nb\nc\nd\ne\nf\ng\nh\ni\nj\nk\nl\nm\nn\no\np\nq\nr\ns\nt\nu\nv\nw" });
  (* ---------- go ---------- *)
  case "go";
  let col_s (c : Tui_theme.color) =
    Printf.sprintf "%d %d %d %d" c.Tui_theme.r c.g c.b c.a
  in
  List.iter
    (fun t ->
      line
        (Printf.sprintf "mix %s -> %s %s" (esc t)
           (col_s (Tui_pixel.go_mix (Tui_theme.rgb 10 20 30) (Tui_theme.rgb 200 210 220) (float_of_string t)))
           (col_s (Tui_pixel.go_mix (Tui_theme.rgb 255 0 128) (Tui_theme.rgb 0 255 64) (float_of_string t)))))
    [ "-0.5"; "0"; "0.25"; "0.5"; "0.75"; "1"; "2" ];
  List.iter
    (fun t ->
      line
        (Printf.sprintf "ease %s -> %Ld" (esc t)
           (Int64.bits_of_float (Tui_pixel.go_ease (float_of_string t)))))
    [ "0"; "0.1"; "0.25"; "0.5"; "0.75"; "0.9"; "1" ];
  List.iter
    (fun time ->
      List.iter
        (fun (x, y) ->
          line
            (Printf.sprintf "pulse %s %d %d -> %s" (esc time) x y
               (col_s (Tui_pixel.go_art_pulse ~theme ~width:20 ~height:9 ~time:(float_of_string time) x y))))
        [ (0, 0); (10, 4); (19, 8); (5, 2); (15, 7); (10, 0) ])
    [ "0"; "1150"; "2300"; "4600"; "9200" ];
  List.iter
    (fun time ->
      List.iter
        (fun (lx, ly, half) ->
          let tint, peak, basec = Tui_pixel.go_logo_tint ~theme ~time:(float_of_string time) lx ly half in
          line
            (Printf.sprintf "tint %s %d %d %d -> %s %Ld %s" (esc time) lx ly half
               (col_s tint) (Int64.bits_of_float peak) (col_s basec)))
        [ (0, 0, 0); (4, 1, 1); (8, 3, 1); (2, 2, 0) ])
    [ "0"; "2300"; "4600" ];
  dump_img (Tui_pixel.go_art_row ~theme ~width:20 ~height:9 ~time:2300.0 ~logo_x:5 ~logo_y:1 1);
  dump_img (Tui_pixel.go_art_row ~theme ~width:20 ~height:9 ~time:2300.0 ~logo_x:5 ~logo_y:1 2);
  dump_img (Tui_pixel.go_art_row ~theme ~width:20 ~height:9 ~time:0.0 ~logo_x:5 ~logo_y:1 ~text:"https://opencode.ai/go" ~fg:theme.background_action_primary.focused 6);
  dump_img (Tui_pixel.go_art_row ~theme ~width:20 ~height:9 ~time:0.0 ~logo_x:0 ~logo_y:0 0);
  dump_img (Tui_pixel.go_upsell_image ~theme ~width:80 ~height:24 ~selected:"subscribe" ~elapsed_ms:2300.0 ~animate:true ());
  dump_img (Tui_pixel.go_upsell_image ~theme ~width:80 ~height:24 ~selected:"dismiss" ~elapsed_ms:0.0 ~animate:false ());
  dump_img (Tui_pixel.go_upsell_image ~theme ~width:80 ~height:24 ~selected:"don't show again" ~reset:"3:00 PM" ~elapsed_ms:4600.0 ~animate:true ());
  dump_img (Tui_pixel.go_upsell_image ~theme ~width:40 ~height:24 ~selected:"subscribe" ~elapsed_ms:2300.0 ~animate:true ());
  dump_img (Tui_pixel.go_upsell_image ~theme ~width:80 ~height:18 ~selected:"subscribe" ~elapsed_ms:2300.0 ~animate:true ());
  dump_img (Tui_pixel.go_upsell_image ~theme ~width:80 ~height:30 ~selected:"subscribe" ~elapsed_ms:9200.0 ~animate:true ());
  dump_img (Tui_pixel.go_upsell_image ~theme:theme_light ~width:80 ~height:24 ~selected:"subscribe" ~elapsed_ms:1150.0 ~animate:true ());
  let attempt_code : Connect.attempt =
    { attempt_id = "a1"; url = "https://auth.example/authorize?x=1";
      instructions = "Enter code ABCD-1234 on the page"; notice = Some "Expires soon";
      mode = `Code; paste = false; expires_ms = 0 }
  in
  let attempt_plain : Connect.attempt =
    { attempt_id = "a2"; url = "https://auth.example/authorize?x=1";
      instructions = "Open the link to continue"; notice = None;
      mode = `Auto; paste = false; expires_ms = 0 }
  in
  dump_img (Tui_pixel.go_upsell_connect_image ~theme ~width:80 ~height:24 ());
  dump_img (Tui_pixel.go_upsell_connect_image ~theme ~width:80 ~height:24 ~attempt:{ Tui_screens.go_url = "https://auth.example/authorize?x=1"; go_instructions = Some "Enter code ABCD-1234 on the page" } ());
  dump_img (Tui_pixel.go_upsell_connect_image ~theme ~width:80 ~height:24 ~attempt:{ Tui_screens.go_url = "https://auth.example/authorize?x=1"; go_instructions = Some "Open the link to continue" } ());
  dump_img (Tui_pixel.go_upsell_connect_image ~new_designs:false ~theme ~width:80 ~height:24 ~attempt:{ Tui_screens.go_url = "https://auth.example/authorize?x=1"; go_instructions = Some "Enter code ABCD-1234 on the page" } ());
  dump_img (Tui_pixel.go_upsell_connect_image ~theme ~width:80 ~height:24 ~attempt:{ Tui_screens.go_url = "https://auth.example/authorize?x=1"; go_instructions = None } ~title:"Custom title" ());
  (* ---------- workspace ---------- *)
  case "workspace";
  let ch file status add del : Tui_screens.workspace_file_change =
    { change_file = file; change_status = status; change_additions = add; change_deletions = del }
  in
  let changes =
    [ ch "src/main.ml" "modified" 12 3; ch "src/new.ml" "added" 40 0;
      ch "src/old.ml" "deleted" 0 25; ch "README.md" "modified" 0 0;
      ch "a/very/long/path/to/some/deep/file/name.ml" "modified" 1 1 ]
  in
  dump_img (Tui_pixel.workspace_file_changes_image ~theme ~width:80 ~height:24 changes);
  dump_img (Tui_pixel.workspace_file_changes_image ~theme ~width:80 ~height:24 []);
  dump_img (Tui_pixel.workspace_file_changes_image ~theme ~width:80 ~height:24 ~active:"no" changes);
  dump_img (Tui_pixel.workspace_file_changes_image ~new_designs:false ~theme ~width:80 ~height:24 changes);
  dump_img (Tui_pixel.workspace_file_changes_image ~new_designs:false ~theme ~width:80 ~height:24 ~active:"no" changes);
  dump_img
    (Tui_pixel.workspace_file_changes_image ~theme ~width:80 ~height:24
       ~title:"Move changes?" ~message:"Custom message here."
       ~confirm:("move", "m") ~offset:2
       (changes @ [ ch "x.ml" "modified" 1 0; ch "y.ml" "modified" 2 0;
                    ch "z.ml" "modified" 3 0; ch "w.ml" "modified" 4 0;
                    ch "v.ml" "modified" 5 0 ]));
  (* ---------- btw / goal ---------- *)
  case "btw-goal";
  dump_img (Tui_pixel.btw_image ~theme ~width:100 ~height:30 ~copied:false ~question:"what is this?" ~answer:"It is a test.\n\nSecond paragraph here." ());
  dump_img (Tui_pixel.btw_image ~theme ~width:100 ~height:30 ~copied:true ~question:"q" ~answer:"short" ());
  dump_img (Tui_pixel.btw_image ~new_designs:false ~theme ~width:100 ~height:30 ~copied:false ~question:"multi\nline question" ~answer:"answer" ());
  dump_img (Tui_pixel.btw_image ~theme ~width:100 ~height:16 ~offset:2 ~copied:false ~question:"q" ~answer:"l1\nl2\nl3\nl4\nl5\nl6\nl7\nl8\nl9\nl10" ());
  let goal1 : Tui_screens.goal_view =
    { goal_objective = "Ship the refactor"; goal_status = Tui_screens.Goal_active; goal_reason = None }
  in
  let goal2 : Tui_screens.goal_view =
    { goal_objective = "Ship the refactor"; goal_status = Tui_screens.Goal_paused;
      goal_reason = Some "waiting on review from the team" }
  in
  let goal3 : Tui_screens.goal_view =
    { goal_objective = "Done thing"; goal_status = Tui_screens.Goal_complete;
      goal_reason = Some "all tests pass" }
  in
  dump_img (Tui_pixel.goal_image ~theme ~width:80 ~height:24 goal1);
  dump_img (Tui_pixel.goal_image ~theme ~width:80 ~height:24 goal2);
  dump_img (Tui_pixel.goal_image ~theme ~width:80 ~height:24 goal3);
  dump_img (Tui_pixel.goal_image ~new_designs:false ~theme ~width:80 ~height:24 goal2);
  dump_img (Tui_pixel.goal_image ~theme ~width:80 ~height:14 ~offset:1 goal2);
  (* ---------- execute ---------- *)
  case "execute";
  let exec1 : Tui_screens.execute_view =
    { execute_code = Some "let x = 1\nlet y = 2"; execute_output = Some "done";
      execute_status = "completed"; execute_failed = false; execute_completed = true }
  in
  let exec2 : Tui_screens.execute_view =
    { execute_code = None; execute_output = None; execute_status = "running";
      execute_failed = false; execute_completed = false }
  in
  let exec3 : Tui_screens.execute_view =
    { execute_code = Some "raise Exit"; execute_output = Some "Fatal error: exception Exit";
      execute_status = "failed"; execute_failed = true; execute_completed = true }
  in
  let exec4 : Tui_screens.execute_view =
    { execute_code =
        Some "l1\nl2\nl3\nl4\nl5\nl6\nl7\nl8\nl9\nl10\nl11\nl12 a very long line that wraps around the gutter nicely yes";
      execute_output = Some ""; execute_status = "completed"; execute_failed = false;
      execute_completed = true }
  in
  dump_img (Tui_pixel.execute_image ~theme ~width:120 ~height:30 ~copied:None exec1);
  dump_img (Tui_pixel.execute_image ~theme ~width:120 ~height:30 ~copied:(Some Tui_screens.Execute_copy_code) exec1);
  dump_img (Tui_pixel.execute_image ~theme ~width:120 ~height:30 ~copied:(Some Tui_screens.Execute_copy_output) exec1);
  dump_img (Tui_pixel.execute_image ~theme ~width:120 ~height:30 ~copied:None exec2);
  dump_img (Tui_pixel.execute_image ~theme ~width:120 ~height:30 ~copied:None exec3);
  dump_img (Tui_pixel.execute_image ~theme ~width:120 ~height:30 ~copied:None exec4);
  dump_img (Tui_pixel.execute_image ~new_designs:false ~theme ~width:120 ~height:30 ~copied:None exec1);
  dump_img (Tui_pixel.execute_image ~theme ~width:120 ~height:16 ~offset:2 ~copied:None exec4);
  (* ---------- alert / export / panel ---------- *)
  case "alert-export-panel";
  dump_img (Tui_pixel.alert_image ~theme ~width:80 ~height:24 ~title:"Heads up" ~message:"Something happened." ());
  dump_img (Tui_pixel.alert_image ~new_designs:false ~theme ~width:80 ~height:24 ~title:"Heads up" ~message:"Something happened." ());
  let exp_md : Tui_screens.export_options =
    { export_format = Tui_screens.Export_markdown; export_location = Tui_screens.Export_project;
      export_thinking = true; export_tools = false; export_sanitize = false;
      export_active = "markdown" }
  in
  let exp_json : Tui_screens.export_options =
    { export_format = Tui_screens.Export_json; export_location = Tui_screens.Export_temp;
      export_thinking = false; export_tools = true; export_sanitize = true;
      export_active = "sanitize" }
  in
  dump_img (Tui_pixel.export_options_image ~theme ~width:80 ~height:24 exp_md);
  dump_img (Tui_pixel.export_options_image ~theme ~width:80 ~height:24 exp_json);
  dump_img (Tui_pixel.export_options_image ~new_designs:false ~theme ~width:80 ~height:24 exp_md);
  dump_img (Tui_pixel.export_options_image ~new_designs:false ~theme ~width:80 ~height:24
              { exp_md with export_active = "thinking" });
  dump_img (Tui_pixel.export_options_image ~new_designs:false ~theme ~width:80 ~height:24
              { exp_md with export_active = "tools"; export_tools = true });
  dump_img (Tui_pixel.export_options_image ~new_designs:false ~theme ~width:80 ~height:24
              { exp_json with export_active = "json" });
  dump_img (Tui_pixel.export_options_image ~new_designs:false ~theme ~width:80 ~height:24
              { exp_json with export_active = "copy" });
  dump_img (Tui_pixel.export_result_image ~theme ~width:80 ~height:24 ~copied:false ~path:"/tmp/session-export.md" ());
  dump_img (Tui_pixel.export_result_image ~theme ~width:80 ~height:24 ~copied:true ~path:"/tmp/session-export.md" ());
  dump_img (Tui_pixel.export_result_image ~new_designs:false ~theme ~width:80 ~height:24 ~copied:false ~path:"/tmp/session-export.md" ());
  let panel1 =
    Tui_dialogs.make_panel ~title:"Info panel" ~size:Tui_dialog.Large
      ~footer_actions:[ ("copy", "c") ] [ "first line"; "second line" ]
  in
  let panel2 = Tui_dialogs.make_panel ~title:"Empty" [] in
  dump_img (Tui_pixel.panel_image ~theme ~width:100 ~height:24 panel1);
  dump_img (Tui_pixel.panel_image ~theme ~width:100 ~height:24 panel2);
  dump_img (Tui_pixel.panel_image ~theme ~width:100 ~height:24
              (Tui_dialogs.make_panel ~title:"Small" ~close_label:"esc close" [ "only" ]));
  (* ---------- select ---------- *)
  case "select";
  let mi = Tui_dialog.make_item in
  let sel_items =
    [ mi ~value:"a" ~title:"Alpha" ~category:"Group one" ~description:"first item" ();
      mi ~value:"b" ~title:"Beta" ~category:"Group one" ~footer:"12" ();
      mi ~value:"c" ~title:"Gamma" ~category:"Group two" ~current:true
        ~description:"the current one" ~footer:"danger" ~footer_danger:true ();
      mi ~value:"d" ~title:"Delta" ~category:"Group two" ~footer:"warn"
        ~footer_warning:true ~gutter:"\226\151\143" ();
      mi ~value:"e" ~title:"Epsilon" ~disabled:true ();
      mi ~value:"f" ~title:"Zeta" ~details:[ "detail line one"; "detail line two" ]
        ~detail:"zeta detail text" ();
      mi ~value:"g" ~title:"Eta" ~row_bg:theme.background_raised_high
        ~row_fg:theme.text_feedback_warning.base ();
      mi ~value:"h" ~title:"Theta" ~footer:"only when selected"
        ~footer_selected_only:true () ]
  in
  let sel_state =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Pick one"
      ~title_placeholder:"Search" sel_items
  in
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 sel_state);
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 { sel_state with selected = 2 });
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 { sel_state with selected = 5 });
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 { sel_state with filter = "ta" });
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 { sel_state with filter = "zzz" });
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 { sel_state with filter = "alp" });
  dump_img (Tui_pixel.select_image ~new_designs:false ~theme ~width:80 ~height:24 sel_state);
  dump_img (Tui_pixel.select_image ~theme:theme_light ~width:80 ~height:24 sel_state);
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              (Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Empty"
                 ~title_placeholder:"Search" []));
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              (Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Empty"
                 ~title_placeholder:"Search" ~empty_view:"Nothing here" ~empty_error:true []));
  let cmd_items =
    [ mi ~value:"new" ~title:"New session" ~suggested:true ();
      mi ~value:"open" ~title:"Open file" ~suggested:true ();
      mi ~value:"quit" ~title:"Quit" ();
      mi ~value:"help" ~title:"Help" () ]
  in
  let cmd_state =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Commands"
      ~title_placeholder:"Type a command" cmd_items
  in
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 cmd_state);
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 { cmd_state with filter = "op" });
  let model_items =
    [ mi ~value:"m1" ~title:"Model One" ~category:"Favorites" ();
      mi ~value:"m2" ~title:"Model Two" ~category:"Provider A" ~current:true ();
      mi ~value:"m3" ~title:"Model Three" ~category:"Provider A" ();
      mi ~value:"m4" ~title:"Model Four" ~category:"Provider B" () ]
  in
  let model_state =
    Tui_dialog.create ~kind:Tui_dialog.Model ~title:"Models"
      ~title_placeholder:"Search models" model_items
  in
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 model_state);
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 { model_state with filter = "three" });
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              (Tui_dialog.create ~kind:Tui_dialog.Model ~title:"Models"
                 ~title_placeholder:"Search models" ~flat:true model_items));
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              (Tui_dialog.create ~kind:Tui_dialog.Sessions ~title:"Sessions"
                 ~title_placeholder:"Search" ~skip_filter:true sel_items));
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              { (Tui_dialog.create ~kind:Tui_dialog.Sessions ~title:"Sessions"
                   ~title_placeholder:"Search" ~skip_filter:true sel_items)
                with filter = "ta" });
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              (Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Pick"
                 ~title_placeholder:"Search" ~buttons:[ "Yes"; "No" ] sel_items));
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              (Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Pick"
                 ~title_placeholder:"Search" ~footer_text:"a muted footer line" sel_items));
  let act_state =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Pick"
      ~title_placeholder:"Search"
      ~footer_actions:[ ("select", "\226\134\145/\226\134\147"); ("confirm", "enter"); ("cancel", "esc") ]
      ~footer_secondary:1 sel_items
  in
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 act_state);
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24 ~footer_hovered:1 act_state);
  dump_img (Tui_pixel.select_image ~new_designs:false ~theme ~width:80 ~height:24 act_state);
  dump_img (Tui_pixel.select_image ~theme ~width:36 ~height:24 act_state);
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              (Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Pick"
                 ~title_placeholder:"Search in title" ~search_in_title:true sel_items));
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              (Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Pick"
                 ~title_placeholder:"Search" ~render_filter:false sel_items));
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              (Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Pick"
                 ~title_placeholder:"Search" ~description:"Choose wisely" sel_items));
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              (Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Pick"
                 ~title_placeholder:"Search" ~hide_list:true sel_items));
  let many_items =
    List.init 20 (fun i -> mi ~value:(Printf.sprintf "v%d" i) ~title:(Printf.sprintf "Item %d" i) ())
  in
  let many_state =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Many"
      ~title_placeholder:"Search" many_items
  in
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:20 many_state);
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:20 { many_state with selected = 19; navigated = true });
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:20 { many_state with selected = 10; navigated = true; scroll_reveal = true });
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:20 { many_state with scroll_offset = 5; scroll_reveal = false });
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:12
              (Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Fit"
                 ~title_placeholder:"Search" ~fit:true sel_items));
  dump_img (Tui_pixel.select_image ~base:(base_img 80 24) ~theme ~width:80 ~height:24 sel_state);
  dump_img (Tui_pixel.select_image ~theme ~width:80 ~height:24
              { sel_state with filter = "a"; selected = 1 });
  (* ---------- prompt ---------- *)
  case "prompt";
  List.iter
    (fun (w, h, busy) ->
      let l = Tui_pixel.prompt_layout ~width:w ~height:h ~busy () in
      line
        (Printf.sprintf "layout %d %d %b -> %d %d %d %d %d %d %d" w h busy
           l.prompt_box_x l.prompt_box_y l.prompt_box_width l.prompt_input_y
           l.prompt_button_y l.prompt_button_x l.prompt_button_width))
    [ (80, 24, false); (80, 24, true); (100, 30, false); (40, 12, false) ];
  List.iter
    (fun (w, h, v, c) ->
      let x, y = Tui_pixel.prompt_cursor ~width:w ~height:h ~value:v ~cursor:c in
      line (Printf.sprintf "cursor %d %d %s %d -> %d %d" w h (esc v) c x y))
    [ (80, 24, "", 0); (80, 24, "hello", 5); (80, 24, "hello", 2);
      (80, 24, "hello", 99); (80, 24, "hello", -1);
      (80, 24, "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", 70);
      (80, 24, "\228\184\173\228\184\173\228\184\173", 3);
      (80, 24, "\228\184\173\228\184\173\228\184\173", 9) ];
  dump_img (Tui_pixel.prompt_image ~theme ~width:80 ~height:24 ~title:"Name" ~placeholder:"Enter name" ~value:"" ~cursor:0 ());
  dump_img (Tui_pixel.prompt_image ~theme ~width:80 ~height:24 ~title:"Name" ~placeholder:"Enter name" ~value:"abc" ~cursor:2 ());
  dump_img (Tui_pixel.prompt_image ~theme ~width:80 ~height:24 ~title:"Name" ~placeholder:"Enter name" ~value:"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" ~cursor:70 ());
  dump_img (Tui_pixel.prompt_image ~theme ~width:80 ~height:24 ~busy:true ~title:"Working" ~placeholder:"..." ~value:"cmd" ~cursor:3 ());
  dump_img (Tui_pixel.prompt_image ~theme ~width:80 ~height:24 ~busy:true ~busy_text:"Thinking hard\226\128\166" ~title:"Working" ~placeholder:"..." ~value:"" ~cursor:0 ());
  dump_img (Tui_pixel.prompt_image ~theme ~width:80 ~height:24 ~description:(fun ~width:w -> Tui_pixel.paragraph ~fg:theme.text_muted ~bg ~width:w "A description of the field.") ~title:"Name" ~placeholder:"Enter name" ~value:"" ~cursor:0 ());
  dump_img (Tui_pixel.prompt_image ~theme ~width:80 ~height:24 ~hints:[ ("copy link", "tab") ] ~title:"Name" ~placeholder:"Enter name" ~value:"x" ~cursor:1 ());
  dump_img (Tui_pixel.prompt_image ~new_designs:false ~theme ~width:80 ~height:24 ~title:"Name" ~placeholder:"Enter name" ~value:"x" ~cursor:1 ());
  dump_img (Tui_pixel.prompt_image ~new_designs:false ~theme ~width:80 ~height:24 ~busy:true ~title:"Name" ~placeholder:"Enter name" ~value:"x" ~cursor:1 ());
  dump_img (Tui_pixel.prompt_image ~theme ~width:80 ~height:24 ~fit:true ~title:"Name" ~placeholder:"Enter name" ~value:"x" ~cursor:1 ());
  dump_img (Tui_pixel.prompt_image ~theme ~width:100 ~height:30 ~size:Tui_dialog.Large ~title:"Name" ~placeholder:"Enter name" ~value:"x" ~cursor:1 ());
  dump_img (Tui_pixel.prompt_image ~base:(base_img 80 24) ~theme ~width:80 ~height:24 ~title:"Name" ~placeholder:"Enter name" ~value:"x" ~cursor:1 ());
  (* ---------- connect ---------- *)
  case "connect";
  dump_img (Tui_pixel.connect_link_rows_image ~theme ~width:54 "https://auth.example/authorize?client_id=abc&scope=read+write&redirect_uri=https://app.example/cb");
  dump_img (Tui_pixel.connect_link_rows_image ~theme ~width:54 "https://short.example/x");
  dump_img (Tui_pixel.connect_description_image ~theme ~width:54 ~instructions:"Do the thing" ~notice:"Expires soon" ~url:"https://auth.example/x" ~error:"previous attempt failed" ~extra:"extra note" ());
  dump_img (Tui_pixel.connect_description_image ~theme ~width:54 ());
  dump_img (Tui_pixel.connect_description_image ~theme ~width:54 ~error:"only error" ());
  dump_img (Tui_pixel.connect_oauth_body_image ~theme ~width:54 ~url:"https://auth.example/x" ~instructions:"Do the thing" ~notice:"Expires soon" ~message:"Waiting\226\128\166" ());
  dump_img (Tui_pixel.connect_oauth_body_image ~theme ~width:54 ~message:"Waiting\226\128\166" ());
  let geo =
    Tui_pixel.connect_oauth_geometry ~theme ~width:80 ~height:24
      ~attempt:attempt_code ~message:"Waiting for authorization\226\128\166"
  in
  let gx, gy, gbw, gfx, gfy, gwidths, gly, glr = geo in
  line (Printf.sprintf "geo %d %d %d %d %d [%s] %d %d" gx gy gbw gfx gfy (ints gwidths) gly glr);
  List.iter
    (fun (x, y) ->
      line
        (Printf.sprintf "footer_at %d %d -> %s link %b" x y
           (match Tui_pixel.connect_oauth_footer_at ~theme ~width:80 ~height:24 ~attempt:attempt_code ~message:"Waiting for authorization\226\128\166" ~x ~y with
            | None -> "NONE"
            | Some i -> string_of_int i)
           (Tui_pixel.connect_oauth_link_at ~theme ~width:80 ~height:24 ~attempt:attempt_code ~message:"Waiting for authorization\226\128\166" ~x ~y)))
    [ (gfx, gfy); (gfx + 2, gfy); (gfx + 20, gfy); (gfx, gfy + 1); (0, 0);
      (gx + 3, gly); (gx + 3, gly + glr - 1); (gx + 3, gly + glr); (gx + gbw - 3, gly) ];
  dump_img (Tui_pixel.connect_oauth_view_image ~theme ~width:80 ~height:24 ~title:"Connect" ~url:"https://auth.example/x" ~instructions:"Do the thing" ~notice:"Expires soon" ~message:"Waiting\226\128\166" ~copy_title:"copy code" ~can_copy:true ~can_open:true ());
  dump_img (Tui_pixel.connect_oauth_view_image ~theme ~width:80 ~height:24 ~title:"Connect" ~message:"Waiting\226\128\166" ());
  dump_img (Tui_pixel.connect_oauth_view_image ~theme ~width:80 ~height:24 ~title:"Connect" ~message:"Waiting\226\128\166" ~can_copy:true ());
  dump_img (Tui_pixel.connect_oauth_view_image ~theme ~width:80 ~height:24 ~title:"Connect" ~message:"Waiting\226\128\166" ~can_open:true ~footer_hovered:0 ());
  dump_img (Tui_pixel.connect_oauth_view_image ~new_designs:false ~theme ~width:80 ~height:24 ~title:"Connect" ~message:"Waiting\226\128\166" ~can_copy:true ~can_open:true ());
  dump_img (Tui_pixel.connect_command_view_image ~theme ~width:100 ~height:30 ~title:"Run this" ~output:"$ opencode auth login\nwaiting\226\128\166" ~message:"Run the command, then come back." ());
  dump_img (Tui_pixel.connect_command_view_image ~theme ~width:100 ~height:30 ~title:"Run this" ~output:"" ~message:"msg" ());
  dump_img (Tui_pixel.connect_command_view_image ~theme ~width:100 ~height:30 ~title:"Run this" ~output:"  \n  " ~message:"msg" ());
  dump_img (Tui_pixel.connect_key_image ~theme ~width:80 ~height:24 ~title:"Enter API key" ~value:"sk-123" ~cursor:6 ());
  dump_img (Tui_pixel.connect_key_image ~theme ~width:80 ~height:24 ~title:"Enter API key" ~error:"invalid key" ~value:"" ~cursor:0 ());
  dump_img (Tui_pixel.connect_oauth_code_image ~theme ~width:80 ~height:24 ~title:"Enter code" ~attempt:attempt_code ~value:"ABCD" ~cursor:4 ());
  dump_img (Tui_pixel.connect_oauth_code_image ~theme ~width:80 ~height:24 ~title:"Enter code" ~attempt:attempt_code ~error:"wrong code" ~value:"" ~cursor:0 ());
  dump_img (Tui_pixel.connect_oauth_paste_image ~theme ~width:80 ~height:24 ~title:"Paste redirect" ~attempt:attempt_plain ~value:"https://app.example/cb?code=xyz" ~cursor:10 ());
  dump_img (Tui_pixel.connect_rename_image ~theme ~width:80 ~height:24 ~value:"work" ~cursor:4 ());
  dump_img (Tui_pixel.connect_form_text_image ~theme ~width:80 ~height:24 ~title:"Field" ~value:"v" ~cursor:1 ());
  dump_img (Tui_pixel.connect_form_text_image ~theme ~width:80 ~height:24 ~title:"Field" ~placeholder:"Type here" ~description:"helper text" ~error:"bad value" ~value:"" ~cursor:0 ());
  let choice_rows =
    [ ("Option A", Some "the first choice"); ("Option B", None);
      ("Option C", Some "third") ]
  in
  dump_img (Tui_pixel.connect_string_choice_image ~theme ~width:80 ~height:24 ~title:"Choose" ~rows:choice_rows ~selected:0 ~editing:false ~value:"" ~required:true ());
  dump_img (Tui_pixel.connect_string_choice_image ~theme ~width:80 ~height:24 ~title:"Choose" ~rows:choice_rows ~selected:1 ~editing:false ~value:"custom text" ~required:false ());
  dump_img (Tui_pixel.connect_string_choice_image ~theme ~width:80 ~height:24 ~title:"Choose" ~description:"pick one" ~rows:choice_rows ~selected:3 ~editing:true ~value:"" ~required:false ~error:"required" ());
  dump_img (Tui_pixel.connect_string_choice_image ~theme ~width:80 ~height:24 ~title:"Choose" ~rows:choice_rows ~selected:4 ~editing:false ~value:"" ~required:false ());
  dump_img (Tui_pixel.connect_string_choice_image ~theme ~width:80 ~height:24 ~title:"Choose" ~rows:[] ~selected:0 ~editing:true ~value:"typed" ~placeholder:"Your answer" ~required:true ());
  dump_img (Tui_pixel.connect_form_select_image ~theme ~width:80 ~height:24 sel_state);
  (* ---------- usage ---------- *)
  case "usage";
  dump_img (Tui_pixel.usage_view_image ~theme ~width:80 ~height:24 Tui_dialogs.Usage_loading_view);
  dump_img (Tui_pixel.usage_view_image ~theme ~width:80 ~height:24 Tui_dialogs.Usage_signed_out_view);
  dump_img (Tui_pixel.usage_view_image ~theme ~width:80 ~height:24 (Tui_dialogs.Usage_lines_view [ "OpenCode Go"; "Weekly: 10% used" ]));
  let usage_rows =
    [ Tui_dialogs.usage_row ~value:"go:5h" ~title:"5 hour window" ~category:"OpenCode Go"
        ~description:"resets in 2h" ~footer:"42%" ();
      Tui_dialogs.usage_row ~value:"go:week" ~title:"Weekly window" ~category:"OpenCode Go"
        ~footer:"97%" ~footer_danger:true ();
      Tui_dialogs.usage_row ~value:"acme/model-x" ~title:"model-x" ~category:"acme"
        ~description:"no limits" ~footer:"selected only" ~footer_selected_only:true () ]
  in
  dump_img
    (Tui_pixel.usage_view_image ~theme ~width:80 ~height:24
       (Tui_dialogs.Usage_limits_view { description = "Your limits"; rows = usage_rows }));
  dump_img
    (Tui_pixel.usage_view_image ~theme ~width:80 ~height:24
       (Tui_dialogs.Usage_limits_view { description = ""; rows = [] }));
  let detail1 : Tui_dialogs.usage_model_detail =
    { model_name = "model-x"; left = Some "58%"; resets = Some "in 2h 15m";
      short = false; reached = false;
      limits = [ ("42%", "100%", "5 hour window"); ("10%", "100%", "weekly window") ] }
  in
  let detail2 : Tui_dialogs.usage_model_detail =
    { model_name = "model-y"; left = None; resets = None; short = false;
      reached = false; limits = [] }
  in
  let detail3 : Tui_dialogs.usage_model_detail =
    { model_name = "model-z"; left = Some "0%"; resets = Some "tomorrow";
      short = true; reached = true; limits = [ ("100%", "100%", "monthly") ] }
  in
  dump_img (Tui_pixel.usage_model_image ~theme ~width:80 ~height:24 detail1);
  dump_img (Tui_pixel.usage_model_image ~theme ~width:80 ~height:24 detail2);
  dump_img (Tui_pixel.usage_model_image ~theme ~width:80 ~height:24 detail3);
  dump_img (Tui_pixel.usage_model_image ~theme:theme_light ~width:80 ~height:24 detail1)
