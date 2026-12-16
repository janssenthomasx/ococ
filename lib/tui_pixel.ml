(* Cell-exact ("pixel") notty rendering for the dialog surfaces
   whose layout the ANSI line model cannot express: ui/dialog.tsx
   (DialogLayout / DialogButtons), component/dialog-pair.tsx
   (two-column at terminal width >= 96), component/dialog-update.tsx
   (right-aligned button row), component/dialog-image-preview.tsx
   (<image fit="fit" protocol="auto"> at 100% x height-8) and
   ui/toast.tsx (absolute top=1 right=2, zIndex 2600 overlay).

   Everything here composes Notty.I images with pad/crop/overlay so
   geometry is exact in terminal cells and an overlay preserves the
   base cells (text and attributes) outside its box, where the old
   line splice dropped the rest of the row and its ANSI. notty is
   only the rendering engine; layout, wording and theme tokens are
   opencode's. The image protocol is the halfblock cell protocol:
   notty images are cell grids, so kitty/sixel graphics escapes
   cannot ride inside one (see image_image). *)

module I = Notty.I
module A = Notty.A

(* ---------- attributes / primitives ---------- *)

let color_attr (c : Tui_theme.color) = A.rgb_888 ~r:c.r ~g:c.g ~b:c.b

let attr ?fg ?bg ?(bold = false) () =
  let a = A.empty in
  let a = match fg with Some c -> A.(a ++ A.fg (color_attr c)) | None -> a in
  let a = match bg with Some c -> A.(a ++ A.bg (color_attr c)) | None -> a in
  if bold then A.(a ++ A.st A.bold) else a

let fill ~width ~height bg =
  if width <= 0 || height <= 0 then I.void (max 0 width) (max 0 height)
  else I.char (attr ~bg ()) ' ' width height

let blank ~width ~height = I.void (max 0 width) (max 0 height)

(* Text truncated to [width] cells (no wrap), left-aligned. *)
let text ?fg ?bg ?bold ~width s =
  let shown = Tui.truncate (max 0 width) s in
  if shown = "" then blank ~width:0 ~height:1
  else I.string (attr ?fg ?bg ?bold ()) shown

(* Force exactly [width]x[height]: crop overflow, pad with void
   (transparent, so an overlay below shows through) or with [bg]. *)
let exact ?bg ~width ~height img =
  let width = max 0 width and height = max 0 height in
  let img = I.hsnap ~align:`Left width img |> I.vsnap ~align:`Top height in
  match bg with
  | None -> img
  | Some bg ->
      let under = fill ~width ~height bg in
      Notty.I.(img </> under)

let row ?bg ~width img = exact ?bg ~width ~height:1 img

let vcat_exact ?bg ~width images =
  exact ?bg ~width ~height:(List.fold_left (fun n i -> n + I.height i) 0 images)
    (I.vcat images)

(* Overlay [top] on [base] at cell ([x], [y]); base geometry wins. *)
let overlay ~x ~y top base =
  let width = I.width base and height = I.height base in
  let placed = I.pad ~l:(max 0 x) ~t:(max 0 y) top in
  exact ~width ~height I.(placed </> base)

(* Word-wrapped paragraph (wrapMode="word"), each line exact width. *)
let paragraph ?fg ?bg ?bold ~width s =
  Tui_screens.wrap_words width s
  |> List.map (fun line -> row ?bg ~width (text ?fg ?bg ?bold ~width line))
  |> I.vcat

(* Hard-wrapped text (link URLs: wrapMode default breaks anywhere). *)
let hard_wrap ~width s =
  if width <= 0 then [ s ]
  else
    let rec go s acc =
      if Tui.text_width s <= width then List.rev (s :: acc)
      else
        let head = Tui.truncate width s in
        (* truncate may stop short on a wide glyph; still progress *)
        let head = if head = "" then String.sub s 0 1 else head in
        go
          (String.sub s (String.length head)
             (String.length s - String.length head))
          (head :: acc)
    in
    go s []

let hard_paragraph ?fg ?bg ~width s =
  hard_wrap ~width s
  |> List.map (fun line -> row ?bg ~width (text ?fg ?bg ~width line))
  |> I.vcat

(* ---------- ui/dialog.tsx ---------- *)

let inset = Tui_dialog.dialog_inset (* DIALOG_INSET = 3 *)

let box_width ~width size =
  min (Tui_dialog.dialog_width size) (max 1 (width - 2))

(* DialogHeader: title left (bold only without new-designs), esc
   right, space-between. *)
let header_image ?(new_designs = true) ~theme ~width title =
  let bg = theme.Tui_theme.dialog_background_base in
  let shown =
    Tui.truncate (max 0 (width - 4)) title
  in
  let gap = max 1 (width - Tui.text_width shown - 3) in
  I.hcat
    [
      text ~fg:theme.text_base ~bg ~bold:(not new_designs)
        ~width:(Tui.text_width shown) shown;
      fill ~width:gap ~height:1 bg;
      text ~fg:theme.text_muted ~bg ~width:3 "esc";
    ]
  |> row ~bg ~width

(* DialogButtons: right-aligned row (space-between when hints are
   present), each button paddingLeft/Right 1, active highlighted
   with background/text.action.primary.focused, inactive muted on
   the dialog background. No brackets. *)
let buttons_image ~theme ~width ?(hints = []) ~active labels =
  let bg = theme.Tui_theme.dialog_background_base in
  let button index label =
    let w = Tui.text_width label + 2 in
    if index = active then
      row ~bg:theme.background_action_primary.focused ~width:w
        (I.hcat
           [
             fill ~width:1 ~height:1 theme.background_action_primary.focused;
             text ~fg:theme.text_action_primary.focused
               ~bg:theme.background_action_primary.focused
               ~width:(Tui.text_width label) label;
             fill ~width:1 ~height:1 theme.background_action_primary.focused;
           ])
    else
      row ~bg ~width:w
        (I.hcat
           [
             fill ~width:1 ~height:1 bg;
             text ~fg:theme.text_muted ~bg ~width:(Tui.text_width label)
               label;
             fill ~width:1 ~height:1 bg;
           ])
  in
  let buttons = I.hcat (List.mapi button labels) in
  let hints_img =
    hints
    |> List.map (fun (title, key) ->
           (* DialogFooterItem secondary: padding 1, title base, key muted *)
           I.hcat
             [
               fill ~width:1 ~height:1 bg;
               text ~fg:theme.text_base ~bg ~width:(Tui.text_width title)
                 title;
               text ~fg:theme.text_muted ~bg
                 ~width:(1 + Tui.text_width key) (" " ^ key);
               fill ~width:1 ~height:1 bg;
             ])
    |> I.hcat
  in
  (* hints pull back one cell (marginLeft -1) to line up with body *)
  let left =
    if hints = [] then blank ~width:0 ~height:1
    else I.hcrop 1 0 hints_img
  in
  let gap = max 0 (width - I.width left - I.width buttons) in
  row ~bg ~width (I.hcat [ left; fill ~width:gap ~height:1 bg; buttons ])

(* DialogFooter band (new-designs): raised.high, bleeds across the
   inset, paddingTop/Bottom 1, secondary left / primary right,
   items padding 1 with columnGap 1. [children] renders before the
   secondary actions, as in dialog-image-preview. *)
let footer_band_image ~theme ~box_width ?children ?(secondary = [])
    ?(primary = []) () =
  let band = theme.Tui_theme.dialog_background_raised_high in
  let item (title, key) =
    I.hcat
      [
        fill ~width:1 ~height:1 band;
        text ~fg:theme.text_base ~bg:band ~width:(Tui.text_width title) title;
        (if key = "" then blank ~width:0 ~height:1
         else
           text ~fg:theme.text_muted ~bg:band
             ~width:(1 + Tui.text_width key) (" " ^ key));
        fill ~width:1 ~height:1 band;
      ]
  in
  let group gap actions =
    actions
    |> List.mapi (fun i action ->
           if i = 0 then item action
           else I.hcat [ fill ~width:gap ~height:1 band; item action ])
    |> I.hcat
  in
  let left =
    I.hcat
      [
        (match children with Some img -> img | None -> blank ~width:0 ~height:1);
        group 1 secondary;
      ]
  in
  let right = group 1 primary in
  (* bandInset = DIALOG_INSET + 0 - 1: the hover padding cell is
     given back so labels keep the body column *)
  let inner = max 0 (box_width - (2 * (inset - 1))) in
  let gap = max 0 (inner - I.width left - I.width right) in
  let content =
    I.hcat
      [
        fill ~width:(inset - 1) ~height:1 band;
        exact ~bg:band ~width:inner ~height:1
          (I.hcat [ left; fill ~width:gap ~height:1 band; right ]);
        fill ~width:(inset - 1) ~height:1 band;
      ]
  in
  I.vcat
    [
      fill ~width:box_width ~height:1 band;
      row ~bg:band ~width:box_width content;
      fill ~width:box_width ~height:1 band;
    ]

(* DialogLayout + Dialog shell: width dialogWidth(size) capped at
   terminal-2, paddingTop 1, header, gap 1, body, gap 1,
   footer/buttons, paddingBottom 1, side inset 3 (the footer band
   bleeds to the box edges and sits flush with the bottom).
   Centered dialogs center vertically; others sit at topGap
   height/4. Over [base] when given (backdrop is rgba(0,0,0,150)
   in the original; notty cells have no alpha, so outside cells
   keep the base undimmed). *)
let dialog_image ?base ?(new_designs = true) ~theme ~width ~height ~size
    ~centered ~title ~body ?footer ?buttons () =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width size in
  let inner = max 0 (bw - (2 * inset)) in
  let inset_row img =
    row ~bg ~width:bw
      (I.hcat
         [
           fill ~width:inset ~height:1 bg;
           exact ~bg ~width:inner ~height:(I.height img) img;
           fill ~width:inset ~height:1 bg;
         ])
  in
  let body_img = exact ~bg ~width:inner ~height:(I.height body) body in
  let tail =
    match (buttons, footer) with
    | Some buttons, _ ->
        [
          fill ~width:bw ~height:1 bg;
          inset_row buttons;
          fill ~width:bw ~height:1 bg;
        ]
    | None, Some band ->
        (* footerGap 1 blank row, then the band flush to the bottom *)
        [ fill ~width:bw ~height:1 bg; exact ~bg ~width:bw ~height:(I.height band) band ]
    | None, None -> [ fill ~width:bw ~height:1 bg ]
  in
  let box =
    I.vcat
      ([
         fill ~width:bw ~height:1 bg;
         inset_row (header_image ~new_designs ~theme ~width:inner title);
         fill ~width:bw ~height:1 bg;
         I.hcat
           [
             fill ~width:inset ~height:(I.height body_img) bg;
             body_img;
             fill ~width:inset ~height:(I.height body_img) bg;
           ];
       ]
      @ tail)
  in
  let x = max 0 ((width - bw) / 2) in
  let y =
    if centered then max 0 ((height - I.height box) / 2)
    else int_of_float (Float.ceil (float_of_int height /. 4.0))
  in
  let base =
    match base with
    | Some base -> exact ~width ~height base
    | None -> blank ~width ~height
  in
  overlay ~x ~y box base

(* ---------- component/dialog-pair.tsx ---------- *)

let pair_horizontal ~width = width >= 96

let pair_left_width = 29

let pair_body_image ~theme ~width ~height ?(scroll = 0) load =
  let bg = theme.Tui_theme.dialog_background_base in
  match load with
  | Tui_screens.Pair_loading ->
      paragraph ~fg:theme.text_muted ~bg ~width Tui_screens.pair_loading
  | Tui_screens.Pair_failed message ->
      I.vcat
        [
          row ~bg ~width
            (text ~fg:theme.text_feedback_error.base ~bg ~bold:true ~width
               Tui_screens.pair_error_title);
          paragraph ~fg:theme.text_muted ~bg ~width message;
          paragraph ~fg:theme.text_muted ~bg ~width
            Tui_screens.pair_error_hint;
        ]
  | Tui_screens.Pair_loaded _ ->
      (* loaded content is pair_content_image; see pair_image *)
      ignore (height, scroll);
      blank ~width ~height:0

(* The two-column content: left column 29 wide (flexShrink 0, gap 1
   between blocks), gap 2, QR column flexGrow 1 alignItems flex-end
   when the terminal is >= 96 wide; otherwise a centered column
   (alignItems center, left width 100%, QR centered). *)
let pair_content_image ~theme ~terminal_width ~width info =
  let bg = theme.Tui_theme.dialog_background_base in
  let horizontal = pair_horizontal ~width:terminal_width in
  let left_width = if horizontal then min pair_left_width width else width in
  let block heading urls =
    I.vcat
      (row ~bg ~width:left_width
         (text ~fg:theme.text_muted ~bg ~width:left_width heading)
       :: List.map
            (fun url -> hard_paragraph ~fg:theme.text_base ~bg ~width:left_width url)
            urls)
  in
  let blocks =
    [ paragraph ~fg:theme.text_muted ~bg ~width:left_width
        (Printf.sprintf
           "Open a link to connect. Links work once and expire in %d minutes."
           info.Tui_screens.minutes) ]
    @ (match info.localhost with
       | Some url -> [ block "This device" [ url ] ]
       | None -> [])
    @ [ block "Links" info.links ]
    @ (if info.loopback then
         [ paragraph ~fg:theme.text_muted ~bg ~width:left_width
             Tui_screens.pair_loopback_hint ]
       else [])
  in
  let left =
    blocks
    |> List.mapi (fun i b ->
           if i = 0 then b
           else I.vcat [ fill ~width:left_width ~height:1 bg; b ])
    |> I.vcat
    |> exact ~bg ~width:left_width
         ~height:(List.fold_left (fun n b -> n + I.height b) 0 blocks
                  + (List.length blocks - 1))
  in
  let qr =
    match info.links with
    | [] -> blank ~width:0 ~height:0
    | first :: _ ->
        Qr.render_unicode_compact ~border:1 first
        |> String.split_on_char '\n'
        |> List.map (fun line ->
               text ~fg:theme.text_base ~bg
                 ~width:(Tui.text_width line) line)
        |> I.vcat
  in
  if horizontal then
    let right_width = max 0 (width - left_width - 2) in
    let right =
      (* alignItems flex-end: QR flush right, top-aligned *)
      exact ~bg ~width:right_width ~height:(I.height qr)
        (I.hsnap ~align:`Right right_width qr)
    in
    let h = max (I.height left) (I.height right) in
    exact ~bg ~width ~height:h
      (I.hcat
         [
           exact ~bg ~width:left_width ~height:h left;
           fill ~width:2 ~height:h bg;
           exact ~bg ~width:right_width ~height:h right;
         ])
  else
    let qr_centered =
      exact ~bg ~width ~height:(I.height qr)
        (I.hsnap ~align:`Middle width qr)
    in
    I.vcat [ left; fill ~width ~height:2 bg; qr_centered ]

let pair_image ?base ~theme ~width ~height ?(scroll = 0) load =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Large in
  let inner = max 0 (bw - (2 * inset)) in
  let body =
    match load with
    | Tui_screens.Pair_loaded info ->
        let content =
          pair_content_image ~theme ~terminal_width:width ~width:inner info
        in
        if height >= 36 then content
        else
          (* scrollbox height max(8, h - floor(h/4) - 6), no scrollbar *)
          let view = max 8 (height - (height / 4) - 6) in
          let offset =
            max 0 (min scroll (max 0 (I.height content - view)))
          in
          exact ~bg ~width:inner ~height:view
            (I.vcrop offset (max 0 (I.height content - offset - view)) content)
    | _ -> pair_body_image ~theme ~width:inner ~height load
  in
  dialog_image ?base ~theme ~width ~height ~size:Tui_dialog.Large
    ~centered:true ~title:Tui_screens.pair_title ~body ()

(* ---------- component/dialog-update.tsx ---------- *)

let update_image ?base ~theme ~width ~height ~active state =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let fg =
    match state with
    | Tui_screens.Update_failed _ | Tui_screens.Update_check_failed _ ->
        theme.text_feedback_error.base
    | _ -> theme.text_muted
  in
  let body =
    Tui_screens.update_lines state
    |> List.map (paragraph ~fg ~bg ~width:inner)
    |> I.vcat
  in
  let buttons =
    match Tui_screens.update_buttons state with
    | [] -> None
    | labels -> Some (buttons_image ~theme ~width:inner ~active labels)
  in
  dialog_image ?base ~theme ~width ~height ~size:Tui_dialog.Medium
    ~centered:true ~title:(Tui_screens.update_title state) ~body ?buttons ()

(* ---------- ui/toast.tsx ---------- *)

(* ToastSurface box: maxWidth min(60, width-6), shrink-to-content,
   SplitBorder ┃ left/right in the variant color, padding 2/1 on
   background.raised.high. Title row marginBottom 1, pending
   marginTop 1, affordance marginLeft 2 (› label or x, muted;
   hovered: action.primary.base, bold when it has an action). *)
let toast_image ?(hovered = false) ~theme ~width state =
  match state.Tui_screens.current with
  | None -> None
  | Some toast ->
      let max_width = min 60 (width - 6) in
      if max_width < 8 then None
      else
        let bg = theme.Tui_theme.background_raised_high in
        let affordance =
          match toast.action_label with
          | Some label -> "› " ^ label
          | None -> "x"
        in
        let affordance_w = Tui.text_width affordance in
        (* content budget: borders 2 + padding 4 *)
        let max_inner = max_width - 6 in
        let message_budget = max 1 (max_inner - affordance_w - 2) in
        let message_lines =
          Tui_screens.wrap_words
            (match toast.toast_title with
             | Some _ -> max_inner
             | None -> message_budget)
            toast.message
        in
        let title_w =
          match toast.toast_title with
          | Some title -> Tui.text_width title + 2 + affordance_w
          | None -> 0
        in
        let message_w =
          message_lines
          |> List.map Tui.text_width
          |> List.fold_left max 0
        in
        let inner =
          min max_inner
            (max title_w
               (match toast.toast_title with
                | Some _ -> message_w
                | None -> message_w + 2 + affordance_w))
        in
        let inner = max inner (min max_inner (affordance_w + 2)) in
        let affordance_img =
          text
            ~fg:
              (if hovered then theme.text_action_primary.base
               else theme.text_muted)
            ~bg ~bold:(hovered && toast.action_label <> None)
            ~width:affordance_w affordance
        in
        let content_row left right =
          (* left grows, affordance right with marginLeft 2 *)
          let gap = max 2 (inner - I.width left - affordance_w) in
          exact ~bg ~width:inner ~height:1
            (I.hcat [ left; fill ~width:gap ~height:1 bg; right ])
        in
        let body =
          match toast.toast_title with
          | Some title ->
              let shown =
                Tui.truncate (max 0 (inner - affordance_w - 2)) title
              in
              I.vcat
                ([
                   content_row
                     (text ~fg:theme.text_base ~bg ~bold:true
                        ~width:(Tui.text_width shown) shown)
                     affordance_img;
                   fill ~width:inner ~height:1 bg;
                 ]
                @ List.map
                    (fun line ->
                      row ~bg ~width:inner
                        (text ~fg:theme.text_base ~bg ~width:inner line))
                    message_lines)
          | None -> (
              match message_lines with
              | [] ->
                  content_row (blank ~width:0 ~height:1) affordance_img
              | first :: rest ->
                  I.vcat
                    (content_row
                       (text ~fg:theme.text_base ~bg
                          ~width:(Tui.text_width first) first)
                       affordance_img
                     :: List.map
                          (fun line ->
                            row ~bg ~width:inner
                              (text ~fg:theme.text_base ~bg ~width:inner line))
                          rest))
        in
        let pending = Tui_screens.toast_pending state in
        let body =
          if pending > 0 then
            I.vcat
              [
                body;
                fill ~width:inner ~height:1 bg;
                row ~bg ~width:inner
                  (text ~fg:theme.text_muted ~bg ~width:inner
                     ("+" ^ string_of_int pending ^ " more"));
              ]
          else body
        in
        let border_col h =
          I.uchar
            (attr
               ~fg:(Tui_screens.toast_variant_color theme toast.variant)
               ~bg ())
            (Uchar.of_int 0x2503) (* ┃ *) 1 h
        in
        let padded =
          I.vcat
            [
              fill ~width:(inner + 4) ~height:1 bg;
              I.hcat
                [
                  fill ~width:2 ~height:(I.height body) bg;
                  exact ~bg ~width:inner ~height:(I.height body) body;
                  fill ~width:2 ~height:(I.height body) bg;
                ];
              fill ~width:(inner + 4) ~height:1 bg;
            ]
        in
        let h = I.height padded in
        Some
          (I.hcat [ border_col h; padded; border_col h ])

(* Overlay the toast at top=1 right=2 (zIndex 2600: above content,
   below dialogs — the caller skips it while a dialog is open).
   Base cells outside the box survive untouched. *)
let overlay_toast_image ?hovered ~theme ~width ~height state base =
  match toast_image ?hovered ~theme ~width state with
  | None -> exact ~width ~height base
  | Some toast ->
      overlay ~x:(max 0 (width - 2 - I.width toast)) ~y:1 toast
        (exact ~width ~height base)

(* ---------- component/dialog-image-preview.tsx ---------- *)

(* fit="fit": scale to fit [width]x[height] cells preserving aspect.
   A cell is ~1:2 (w:h) and each cell carries two vertical pixels
   (halfblock), so pixel space is width x height*2. *)
let image_fit ~width ~height ~src_width ~src_height =
  if width <= 0 || height <= 0 || src_width <= 0 || src_height <= 0 then (0, 0)
  else
    let scale =
      min
        (float_of_int width /. float_of_int src_width)
        (float_of_int (height * 2) /. float_of_int src_height)
    in
    let cols = max 1 (int_of_float (Float.round (float_of_int src_width *. scale))) in
    let rows =
      max 1
        (int_of_float
           (Float.round (float_of_int src_height *. scale /. 2.0)))
    in
    (min width cols, min height rows)

(* Box-average RGBA [pixels] (src_width x src_height) down to
   [cols] x [rows*2] samples, alpha-composited over [bg]; returns
   (r,g,b) per sample, row-major. *)
let sample_pixels ~bg ~src_width ~src_height ~cols ~rows pixels =
  let sample sx0 sx1 sy0 sy1 =
    let r = ref 0.0 and g = ref 0.0 and b = ref 0.0 and n = ref 0 in
    for y = sy0 to sy1 - 1 do
      for x = sx0 to sx1 - 1 do
        let i = ((y * src_width) + x) * 4 in
        if i + 3 < String.length pixels then begin
          let a = float_of_int (Char.code pixels.[i + 3]) /. 255.0 in
          let mix v bgv =
            (float_of_int v *. a) +. (float_of_int bgv *. (1.0 -. a))
          in
          r := !r +. mix (Char.code pixels.[i]) bg.Tui_theme.r;
          g := !g +. mix (Char.code pixels.[i + 1]) bg.g;
          b := !b +. mix (Char.code pixels.[i + 2]) bg.b;
          incr n
        end
      done
    done;
    if !n = 0 then (bg.r, bg.g, bg.b)
    else
      ( int_of_float (!r /. float_of_int !n),
        int_of_float (!g /. float_of_int !n),
        int_of_float (!b /. float_of_int !n) )
  in
  Array.init (rows * 2) (fun py ->
      Array.init cols (fun px ->
          let sx0 = px * src_width / cols in
          let sx1 = max (sx0 + 1) ((px + 1) * src_width / cols) in
          let sy0 = py * src_height / (rows * 2) in
          let sy1 = max (sy0 + 1) ((py + 1) * src_height / (rows * 2)) in
          sample sx0 (min src_width sx1) sy0 (min src_height sy1)))

(* Halfblock image: ▀ with fg = top pixel, bg = bottom pixel. *)
let halfblock_image ~bg ~src_width ~src_height ~width ~height pixels =
  let cols, rows = image_fit ~width ~height ~src_width ~src_height in
  if cols = 0 then blank ~width ~height
  else
    let samples =
      sample_pixels ~bg ~src_width ~src_height ~cols ~rows pixels
    in
    let upper = Uchar.of_int 0x2580 (* ▀ *) in
    let lines =
      List.init rows (fun row ->
          List.init cols (fun col ->
              let tr, tg, tb = samples.(row * 2).(col) in
              let br, bgc, bb = samples.((row * 2) + 1).(col) in
              I.uchar
                A.(
                  fg (rgb_888 ~r:tr ~g:tg ~b:tb)
                  ++ bg (rgb_888 ~r:br ~g:bgc ~b:bb))
                upper 1 1)
          |> I.hcat)
    in
    (* centered in the 100% x height box *)
    exact ~bg ~width ~height
      (I.vsnap ~align:`Middle height
         (I.hsnap ~align:`Middle width (I.vcat lines)))

(* Source bytes for a uri: data: base64, file path, or file://.
   media:<hash> refs and http(s) need the client/transport and
   report failure here, as createMediaSource does without a
   connected client. *)
let image_bytes_of_uri uri =
  let starts prefix =
    String.length uri >= String.length prefix
    && String.sub uri 0 (String.length prefix) = prefix
  in
  if starts "data:" then
    match String.index_opt uri ',' with
    | Some i ->
        let meta = String.sub uri 0 i in
        if
          String.length meta >= 7
          && String.sub meta (String.length meta - 7) 7 = ";base64"
        then
          Image_resize.base64_decode
            (String.sub uri (i + 1) (String.length uri - i - 1))
        else None
    | None -> None
  else if starts "media:" || starts "http://" || starts "https://" then None
  else
    let path =
      if starts "file://" then String.sub uri 7 (String.length uri - 7)
      else uri
    in
    try
      let ic = open_in_bin path in
      let bytes = really_input_string ic (in_channel_length ic) in
      close_in ic;
      Some bytes
    with _ -> None

let image_cache : (string, Notty.image option) Hashtbl.t = Hashtbl.create 16

(* Decoded halfblock image for [uri] fitted into width x height,
   or None when the source cannot be read/decoded (the original
   then shows "No preview" in the footer). Cached per uri+box. *)
let image_of_uri ~theme ~width ~height uri =
  let key =
    Printf.sprintf "%s|%dx%d|%s" uri width height
      (Tui_theme.to_hex theme.Tui_theme.dialog_background_base)
  in
  match Hashtbl.find_opt image_cache key with
  | Some cached -> cached
  | None ->
      let result =
        match image_bytes_of_uri uri with
        | None -> None
        | Some bytes -> (
            match
              (Image_resize.dimensions bytes, Image_resize.decode_rgba bytes)
            with
            | Some (src_width, src_height), Some pixels
              when String.length pixels >= src_width * src_height * 4 ->
                Some
                  (halfblock_image
                     ~bg:theme.dialog_background_base ~src_width ~src_height
                     ~width ~height pixels)
            | _ -> None)
      in
      Hashtbl.replace image_cache key result;
      result

(* DialogImagePreview: xlarge, centered, image 100% x
   max(3, terminal_height-8), footer band with the mention label
   (error-colored "No preview" on failure) and previous/next
   primary actions when there is more than one image. *)
let image_preview_image ?base ~theme ~width ~height ~failed ~index images =
  let bg = theme.Tui_theme.dialog_background_base in
  let count = List.length images in
  let index = Tui_screens.image_clamp_index ~count index in
  let item = List.nth_opt images index in
  let bw = box_width ~width Tui_dialog.Xlarge in
  let inner = max 0 (bw - (2 * inset)) in
  let img_height = Tui_screens.image_height ~terminal_height:height in
  let decoded =
    match item with
    | Some item when not failed ->
        image_of_uri ~theme ~width:inner ~height:img_height item.Tui_screens.uri
    | _ -> None
  in
  let failed = failed || decoded = None in
  let body =
    match decoded with
    | Some img -> img
    | None -> fill ~width:inner ~height:img_height bg
  in
  let label =
    match item with
    | Some item -> Tui_screens.image_footer_label ~failed ~index item
    | None -> "No preview"
  in
  let band = theme.dialog_background_raised_high in
  let children =
    text
      ~fg:(if failed then theme.text_feedback_error.base else theme.text_muted)
      ~bg:band ~width:(min inner (Tui.text_width label))
      (Tui.truncate inner label)
  in
  let footer =
    footer_band_image ~theme ~box_width:bw ~children
      ~primary:
        (if count > 1 then [ ("previous", "←"); ("next", "→") ] else [])
      ()
  in
  dialog_image ?base ~theme ~width ~height ~size:Tui_dialog.Xlarge
    ~centered:true
    ~title:(Tui_screens.image_title ~index ~count)
    ~body ~footer ()
