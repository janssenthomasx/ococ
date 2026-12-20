(* Differential stub for the notty library (not available in the
   home toolchain): a cell-grid model of Notty.I / Notty.A covering
   exactly the surface lib/tui_pixel.ml consumes.

   Model (mirrored cell for cell by the SLA port, see sla/GAPS.md
   G460): an image is a w x h grid of cells; a cell is void
   (transparent), a grapheme cluster with an attribute, or the
   continuation of a width-2 grapheme. Grapheme segmentation and
   widths come from Tui_util (the same tables Tui.text_width
   uses); real notty measures with Uucp, which can differ on
   exotic clusters. Snap alignment offsets are
   (target - size) * align / 2 with OCaml truncating division
   (Left/Top = 0, Middle = 1, Right/Bottom = 2). hcat is
   top-aligned, vcat left-aligned; overlay (</>) takes the top
   cell unless it is void. Zero-width graphemes merge into the
   previous cell of the same string; a leading zero-width
   grapheme is dropped. *)

module A = struct
  type color = int (* packed r lsl 16 lor g lsl 8 lor b *)

  type t = { fg : color option; bg : color option; bold : bool }

  type style = Bold

  let empty = { fg = None; bg = None; bold = false }
  let bold = Bold
  let rgb_888 ~r ~g ~b = (r lsl 16) lor (g lsl 8) lor b
  let fg c = { empty with fg = Some c }
  let bg c = { empty with bg = Some c }
  let st _style = { empty with bold = true }

  let ( ++ ) a b =
    {
      fg = (match b.fg with Some _ as v -> v | None -> a.fg);
      bg = (match b.bg with Some _ as v -> v | None -> a.bg);
      bold = a.bold || b.bold;
    }
end

type cell = Void | Glyph of string * A.t | Cont of A.t

type image = { w : int; h : int; cells : cell array }

module I = struct
  type t = image

  let width img = img.w
  let height img = img.h

  let make w h f =
    let w = max 0 w and h = max 0 h in
    { w; h; cells = Array.init (w * h) (fun i -> f (i mod w) (i / w)) }

  let cell_at img x y =
    if x < 0 || y < 0 || x >= img.w || y >= img.h then Void
    else img.cells.((y * img.w) + x)

  let void w h = make w h (fun _ _ -> Void)
  let empty = void 0 0

  let char attr c w h =
    make w h (fun _ _ -> Glyph (String.make 1 c, attr))

  let string attr s =
    let cells = ref [] in
    List.iter
      (fun g ->
        let w = Tui_util.grapheme_width g in
        if w <= 0 then
          match !cells with
          | Glyph (prev, a) :: rest -> cells := Glyph (prev ^ g, a) :: rest
          | Cont a :: Glyph (prev, ga) :: rest ->
              cells := Cont a :: Glyph (prev ^ g, ga) :: rest
          | _ -> ()
        else if w = 1 then cells := Glyph (g, attr) :: !cells
        else cells := Cont attr :: Glyph (g, attr) :: !cells)
      (Tui_util.graphemes s);
    let cells = List.rev !cells in
    { w = List.length cells; h = 1; cells = Array.of_list cells }

  let uchar attr u w h =
    let g = String.make 1 ' ' in
    let buf = Buffer.create 4 in
    Buffer.add_utf_8_uchar buf u;
    let g = Buffer.contents buf in
    let _ = g in
    make w h (fun x _ -> if x = 0 then Glyph (g, attr) else Cont attr)

  let hcat images =
    let h = List.fold_left (fun acc img -> max acc img.h) 0 images in
    let w = List.fold_left (fun acc img -> acc + img.w) 0 images in
    let offsets = ref [] in
    let x = ref 0 in
    List.iter
      (fun img ->
        offsets := (!x, img) :: !offsets;
        x := !x + img.w)
      images;
    let offsets = List.rev !offsets in
    make w h (fun cx cy ->
        let rec find = function
          | [] -> Void
          | (ox, img) :: rest ->
              if cx >= ox && cx < ox + img.w then cell_at img (cx - ox) cy
              else find rest
        in
        find offsets)

  let vcat images =
    let w = List.fold_left (fun acc img -> max acc img.w) 0 images in
    let h = List.fold_left (fun acc img -> acc + img.h) 0 images in
    let offsets = ref [] in
    let y = ref 0 in
    List.iter
      (fun img ->
        offsets := (!y, img) :: !offsets;
        y := !y + img.h)
      images;
    let offsets = List.rev !offsets in
    make w h (fun cx cy ->
        let rec find = function
          | [] -> Void
          | (oy, img) :: rest ->
              if cy >= oy && cy < oy + img.h then cell_at img cx (cy - oy)
              else find rest
        in
        find offsets)

  let hsnap ~align w img =
    let a = match align with `Left -> 0 | `Middle -> 1 | `Right -> 2 in
    let off = (w - img.w) * a / 2 in
    make w img.h (fun x y -> cell_at img (x - off) y)

  let vsnap ~align h img =
    let a = match align with `Top -> 0 | `Middle -> 1 | `Bottom -> 2 in
    let off = (h - img.h) * a / 2 in
    make img.w h (fun x y -> cell_at img x (y - off))

  let hcrop l r img = make (img.w - l - r) img.h (fun x y -> cell_at img (x + l) y)
  let vcrop t b img = make img.w (img.h - t - b) (fun x y -> cell_at img x (y + t))

  let pad ?(l = 0) ?(r = 0) ?(t = 0) ?(b = 0) img =
    make (img.w + l + r) (img.h + t + b) (fun x y -> cell_at img (x - l) (y - t))

  let ( </> ) top base =
    make (max top.w base.w) (max top.h base.h) (fun x y ->
        match cell_at top x y with Void -> cell_at base x y | c -> c)
end
