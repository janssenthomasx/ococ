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

let color_attr (c : Tui_theme.color) =
  A.rgb_888 ~r:(Tui_theme.clamp_channel c.r)
    ~g:(Tui_theme.clamp_channel c.g) ~b:(Tui_theme.clamp_channel c.b)

let attr ?fg ?bg ?(bold = false) () =
  let a = A.empty in
  let a = match fg with Some c -> A.(a ++ A.fg (color_attr c)) | None -> a in
  let a = match bg with Some c -> A.(a ++ A.bg (color_attr c)) | None -> a in
  if bold then A.(a ++ A.st A.bold) else a

let repeat_str s n = String.concat "" (List.init (max 0 n) (fun _ -> s))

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

(* Dialog backdrop (ui/dialog.tsx): a full-screen box with
   backgroundColor RGBA(0,0,0,150) over the session. notty cells
   have no alpha, so the base is pre-dimmed instead: every channel
   scales by (255-150)/255. Tui_notty.dim_lines applies the same
   factor to the ANSI base lines; [dim_color] is the color-level
   form. *)
let backdrop_alpha = 150

let dim_channel c = Tui_theme.clamp_channel c * (255 - backdrop_alpha) / 255

let dim_color (c : Tui_theme.color) : Tui_theme.color =
  { c with r = dim_channel c.r; g = dim_channel c.g; b = dim_channel c.b }

(* Vertical scrollbar (opentui scrollbox verticalScrollbarOptions):
   one track column, thumb sized view/total of the track and
   positioned by offset, foreground on track background. The
   session transcript shows it only under config session.scrollbar
   (routes/session/index.tsx: paddingLeft 1, track
   decrease(background.raised.base), thumb border.base); dialog
   scrollboxes all set scrollbarOptions visible:false. *)
let scrollbar_geometry ~height ~total ~view ~offset =
  if height <= 0 || total <= 0 || view >= total then (0, height)
  else
    let thumb = max 1 (height * view / total) in
    let max_offset = max 1 (total - view) in
    let offset = max 0 (min offset max_offset) in
    let start = (height - thumb) * offset / max_offset in
    (start, thumb)

let scrollbar_image ~theme ~height ~total ~view ~offset =
  let track = Tui_theme.decrease theme theme.background_raised_base 1 in
  let start, thumb = scrollbar_geometry ~height ~total ~view ~offset in
  I.vcat
    [
      fill ~width:1 ~height:start track;
      (* thumb: border.base on the track background *)
      I.vcat
        (List.init thumb (fun _ ->
             text ~fg:theme.border_base ~bg:track ~width:1 "\xe2\x96\x88"));
      fill ~width:1 ~height:(max 0 (height - start - thumb)) track;
    ]
  |> exact ~bg:track ~width:1 ~height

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

(* DialogHeader: title left (bold only without new-designs, or
   always for a bold titleView), optional children between title
   and the close label, close label right, space-between with
   [gap] minimum. A new-designs description renders muted below. *)
let header_image ?(new_designs = true) ?(close_label = "esc") ?description
    ?extra ?(gap = 1) ?title_bold ?title_prefix ~theme ~width title =
  let bg = theme.Tui_theme.dialog_background_base in
  let close_w = Tui.text_width close_label in
  let extra_w =
    match extra with Some (label, _) -> Tui.text_width label + gap | None -> 0
  in
  let prefix_w =
    match title_prefix with Some p -> Tui.text_width p | None -> 0
  in
  let shown =
    Tui.truncate (max 0 (width - close_w - extra_w - gap - prefix_w)) title
  in
  let title_w = prefix_w + Tui.text_width shown in
  let fill_w = max gap (width - title_w - extra_w - close_w) in
  let bold = Option.value title_bold ~default:(not new_designs) in
  let row_img =
    I.hcat
      ((match title_prefix with
        | Some prefix ->
            [ text ~fg:theme.text_muted ~bg ~width:prefix_w prefix ]
        | None -> [])
      @ [
         text ~fg:theme.text_base ~bg ~bold ~width:(Tui.text_width shown)
           shown;
         fill ~width:fill_w ~height:1 bg;
       ]
      @ (match extra with
         | Some (label, fg) ->
             [
               text ~fg ~bg ~width:(Tui.text_width label) label;
               fill ~width:gap ~height:1 bg;
             ]
         | None -> [])
      @ [ text ~fg:theme.text_muted ~bg ~width:close_w close_label ])
    |> row ~bg ~width
  in
  match (new_designs, description) with
  | true, Some description ->
      I.vcat [ row_img; paragraph ~fg:theme.text_muted ~bg ~width description ]
  | _ -> row_img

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
(* DialogFooterAction: color overrides title and key (copied). *)
type footer_action = {
  action_title : string;
  action_key : string;
  action_color : Tui_theme.color option;
}

let footer_action ?color title key =
  { action_title = title; action_key = key; action_color = color }

let footer_band_actions_image ~theme ~box_width ?children ?(secondary = [])
    ?(primary = []) ?hovered ?(band_inset = inset - 1) () =
  let band = theme.Tui_theme.dialog_background_raised_high in
  let item_index = ref (-1) in
  let item action =
    incr item_index;
    let band =
      if hovered = Some !item_index then
        theme.Tui_theme.dialog_action_hovered
      else band
    in
    let title = action.action_title and key = action.action_key in
    let title_fg = Option.value action.action_color ~default:theme.text_base in
    let key_fg = Option.value action.action_color ~default:theme.text_muted in
    I.hcat
      [
        fill ~width:1 ~height:1 band;
        text ~fg:title_fg ~bg:band ~width:(Tui.text_width title) title;
        (if key = "" then blank ~width:0 ~height:1
         else
           text ~fg:key_fg ~bg:band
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
  let inner = max 0 (box_width - (2 * band_inset)) in
  let gap = max 0 (inner - I.width left - I.width right) in
  let content =
    I.hcat
      [
        fill ~width:band_inset ~height:1 band;
        exact ~bg:band ~width:inner ~height:1
          (I.hcat [ left; fill ~width:gap ~height:1 band; right ]);
        fill ~width:band_inset ~height:1 band;
      ]
  in
  I.vcat
    [
      fill ~width:box_width ~height:1 band;
      row ~bg:band ~width:box_width content;
      fill ~width:box_width ~height:1 band;
    ]

let footer_band_image ~theme ~box_width ?children ?(secondary = [])
    ?(primary = []) ?hovered ?band_inset () =
  footer_band_actions_image ~theme ~box_width ?children ?hovered ?band_inset
    ~secondary:(List.map (fun (t, k) -> footer_action t k) secondary)
    ~primary:(List.map (fun (t, k) -> footer_action t k) primary)
    ()

(* DialogFooter without new-designs: no band, no item padding,
   gap 2 between items and groups, title base / key muted;
   secondary stacks in a column when the terminal is narrow
   (width < 60). [width] is the row width inside the inset. *)
let legacy_footer_actions_image ~theme ~width ?(terminal_width = width)
    ?(secondary = []) ?(primary = []) () =
  let bg = theme.Tui_theme.dialog_background_base in
  let item action =
    let title = action.action_title and key = action.action_key in
    let title_fg =
      Option.value action.action_color ~default:theme.text_base
    in
    let key_fg =
      Option.value action.action_color ~default:theme.text_muted
    in
    I.hcat
      [
        text ~fg:title_fg ~bg ~width:(Tui.text_width title) title;
        (if key = "" then blank ~width:0 ~height:1
         else
           text ~fg:key_fg ~bg
             ~width:(1 + Tui.text_width key) (" " ^ key));
      ]
  in
  let group actions =
    actions
    |> List.mapi (fun i action ->
           if i = 0 then item action
           else I.hcat [ fill ~width:2 ~height:1 bg; item action ])
    |> I.hcat
  in
  if terminal_width < 60 && secondary <> [] then
    let rows =
      List.map (fun action -> row ~bg ~width (item action)) secondary
      @ (if primary = [] then []
         else [ row ~bg ~width (group primary) ])
    in
    exact ~bg ~width ~height:(List.length rows) (I.vcat rows)
  else
    let left = group secondary and right = group primary in
    let gap = max 2 (width - I.width left - I.width right) in
    row ~bg ~width
      (I.hcat [ left; fill ~width:gap ~height:1 bg; right ])

let legacy_footer_image ~theme ~width ?terminal_width ?(secondary = [])
    ?(primary = []) () =
  legacy_footer_actions_image ~theme ~width ?terminal_width
    ~secondary:(List.map (fun (t, k) -> footer_action t k) secondary)
    ~primary:(List.map (fun (t, k) -> footer_action t k) primary)
    ()

(* Legacy padded button (dialog-alert ok / export Copy-Export /
   workspace no-yes / go-upsell actions): paddingLeft/Right,
   focused background+text when active, otherwise the given
   inactive colors on the dialog background. *)
let legacy_button ~theme ~padding ~active ?inactive_bg ?inactive_fg
    ?(bold = false) label =
  let bg = theme.Tui_theme.dialog_background_base in
  let button_bg =
    if active then theme.background_action_primary.focused
    else Option.value inactive_bg ~default:bg
  in
  let fg =
    if active then theme.text_action_primary.focused
    else Option.value inactive_fg ~default:theme.text_muted
  in
  let w = Tui.text_width label + (2 * padding) in
  row ~bg:button_bg ~width:w
    (I.hcat
       [
         fill ~width:padding ~height:1 button_bg;
         text ~fg ~bg:button_bg ~bold ~width:(Tui.text_width label) label;
         fill ~width:padding ~height:1 button_bg;
       ])

(* Right-aligned legacy button row (justifyContent flex-end,
   gap between buttons). *)
let legacy_buttons_row ~theme ~width ~gap buttons =
  let bg = theme.Tui_theme.dialog_background_base in
  let group =
    buttons
    |> List.mapi (fun i button ->
           if i = 0 then button
           else I.hcat [ fill ~width:gap ~height:1 bg; button ])
    |> I.hcat
  in
  row ~bg ~width
    (I.hcat
       [ fill ~width:(max 0 (width - I.width group)) ~height:1 bg; group ])

(* DialogLayout + Dialog shell: width dialogWidth(size) capped at
   terminal-2, paddingTop 1, header, gap 1, body, gap 1,
   footer/buttons, paddingBottom 1, side inset 3 (the footer band
   bleeds to the box edges and sits flush with the bottom).
   Centered dialogs center vertically; others sit at topGap
   height/4. Over [base] when given; the caller pre-dims the base
   by the backdrop factor (rgba(0,0,0,150), see dim_color). *)
(* ui/dialog.tsx fit/tight: a fit dialog raises its top gap so
   the content is not cut; once no gap is left it drops its own
   vertical spacing (tight) before any row is cut, staying tight
   until the terminal resizes (here: derived from the non-tight
   content height, so it cannot flip back at the same height). *)
let dialog_tight ~fit ~height ~content_height =
  fit && content_height > height

let dialog_top ~fit ~centered ~height ~content_height ~tight =
  if centered then max 0 ((height - content_height) / 2)
  else
    let base = int_of_float (Float.ceil (float_of_int height /. 4.0)) in
    if not fit then base
    else
      let trailing = if tight then 0 else 1 in
      max 0 (min base (height - (content_height - trailing)))

let dialog_image ?base ?(new_designs = true) ?close_label ?description
    ?header_extra ?header_gap ?title_bold ?title_prefix ?(bleed_body = false)
    ?(footer_gap = 1) ?legacy_footer ?legacy_footer_custom ?(fit = false)
    ~theme ~width ~height ~size ~centered
    ~title ~body ?footer ?buttons () =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width size in
  let inner = max 0 (bw - (2 * inset)) in
  let inset_row img =
    exact ~bg ~width:bw ~height:(I.height img)
      (I.hcat
         [
           fill ~width:inset ~height:(I.height img) bg;
           exact ~bg ~width:inner ~height:(I.height img) img;
           fill ~width:inset ~height:(I.height img) bg;
         ])
  in
  let body_img =
    if bleed_body then exact ~width:bw ~height:(I.height body) body
    else exact ~bg ~width:inner ~height:(I.height body) body
  in
  let build tight =
    let pad = if tight then [] else [ fill ~width:bw ~height:1 bg ] in
    let tail =
      match (buttons, footer, legacy_footer) with
      | _, _, _ when (not new_designs) && legacy_footer_custom <> None ->
          pad
          @ [ inset_row (Option.get legacy_footer_custom) ]
          @ pad
      | Some buttons, _, None -> pad @ [ inset_row buttons ] @ pad
      | Some buttons, _, Some _ when new_designs ->
          pad @ [ inset_row buttons ] @ pad
      | _, _, Some (secondary, primary) when not new_designs ->
          pad
          @ [
              inset_row
                (legacy_footer_image ~theme ~width:inner
                   ~terminal_width:width ~secondary ~primary ());
            ]
          @ pad
      | None, Some band, _ ->
          (if tight then []
           else
             List.init (max 0 footer_gap) (fun _ ->
                 fill ~width:bw ~height:1 bg))
          @ [ exact ~bg ~width:bw ~height:(I.height band) band ]
      | _ -> pad
    in
    I.vcat
      (pad
      @ [
          inset_row
            (header_image ~new_designs ?close_label ?description
               ?extra:header_extra ?gap:header_gap ?title_bold
               ?title_prefix ~theme ~width:inner title);
        ]
      @ pad
      @ [
          (if bleed_body then body_img
           else
             I.hcat
               [
                 fill ~width:inset ~height:(I.height body_img) bg;
                 body_img;
                 fill ~width:inset ~height:(I.height body_img) bg;
               ]);
        ]
      @ tail)
  in
  let loose = build false in
  let tight =
    dialog_tight ~fit ~height ~content_height:(I.height loose)
  in
  let box = if tight then build true else loose in
  let x = max 0 ((width - bw) / 2) in
  let y =
    dialog_top ~fit ~centered ~height
      ~content_height:(I.height box) ~tight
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
      ( Tui_theme.clamp_channel (int_of_float (!r /. float_of_int !n)),
        Tui_theme.clamp_channel (int_of_float (!g /. float_of_int !n)),
        Tui_theme.clamp_channel (int_of_float (!b /. float_of_int !n)) )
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
                  fg
                    (rgb_888 ~r:(Tui_theme.clamp_channel tr)
                       ~g:(Tui_theme.clamp_channel tg)
                       ~b:(Tui_theme.clamp_channel tb))
                  ++ bg
                       (rgb_888 ~r:(Tui_theme.clamp_channel br)
                          ~g:(Tui_theme.clamp_channel bgc)
                          ~b:(Tui_theme.clamp_channel bb)))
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
      (* decoded images are the largest retained objects in the
         TUI; cap entries (clear-all is fine, preview re-decodes) *)
      if Hashtbl.length image_cache >= 32 then Hashtbl.clear image_cache;
      Hashtbl.replace image_cache key result;
      result

(* DialogImagePreview: xlarge, centered, image 100% x
   max(3, terminal_height-8), footer band with the mention label
   (error-colored "No preview" on failure) and previous/next
   primary actions when there is more than one image. *)
let image_preview_image ?base ?(new_designs = true) ~theme ~width ~height
    ~failed ~index (images : Tui_screens.image_item list) =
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
  let legacy_footer_image =
    (* space-between: muted previous / mention / next *)
    let prev = if count > 1 then "\xe2\x86\x90 previous" else "" in
    let next = if count > 1 then "next \xe2\x86\x92" else "" in
    let label_fg =
      if failed then theme.text_feedback_error.base else theme.text_muted
    in
    let label_w =
      max 0 (inner - Tui.text_width prev - Tui.text_width next)
    in
    row ~bg ~width:inner
      (I.hcat
         [
           text ~fg:theme.text_muted ~bg ~width:(Tui.text_width prev) prev;
           exact ~bg ~width:label_w ~height:1
             (I.hsnap ~align:`Middle label_w
                (text ~fg:label_fg ~bg
                   ~width:(min label_w (Tui.text_width label))
                   (Tui.truncate label_w label)));
           text ~fg:theme.text_muted ~bg ~width:(Tui.text_width next) next;
         ])
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Xlarge ~centered:true
    ~title:(Tui_screens.image_title ~index ~count) ~body ~footer
    ~legacy_footer_custom:legacy_footer_image ()

(* Kitty/Sixel overlay for the image preview: notty images are cell
   grids, so a graphics protocol cannot ride inside one; the caller
   writes this escape string after the frame, positioned over the
   dialog body (the halfblock body stays underneath as the blocks
   fallback). [None] on the blocks protocol, on failure, or when
   the source cannot be decoded. Geometry mirrors dialog_image:
   xlarge box centered, inset 3, body after padding/header/gap,
   footer gap + band below. The image keeps its aspect inside the
   body box (fit="fit"), centered horizontally. *)
let kitty_image_id = 4242

let image_preview_graphics ?protocol ~width ~height ~failed ~index
    (images : Tui_screens.image_item list) =
  let protocol =
    match protocol with Some p -> p | None -> Tui_graphics.protocol ()
  in
  if protocol = Tui_graphics.Blocks || failed then None
  else
    let count = List.length images in
    let index = Tui_screens.image_clamp_index ~count index in
    match List.nth_opt images index with
    | None -> None
    | Some item -> (
        match image_bytes_of_uri item.Tui_screens.uri with
        | None -> None
        | Some bytes -> (
            match
              (Image_resize.dimensions bytes, Image_resize.decode_rgba bytes)
            with
            | Some (src_width, src_height), Some pixels
              when String.length pixels >= src_width * src_height * 4 ->
                let bw = box_width ~width Tui_dialog.Xlarge in
                let inner = max 0 (bw - (2 * inset)) in
                let img_height =
                  Tui_screens.image_height ~terminal_height:height
                in
                let cols, rows =
                  image_fit ~width:inner ~height:img_height ~src_width
                    ~src_height
                in
                if cols = 0 || rows = 0 then None
                else
                  let box_height = 3 + img_height + 1 + 3 in
                  let x =
                    max 0 ((width - bw) / 2) + inset + ((inner - cols) / 2)
                  in
                  let y =
                    max 0 ((height - box_height) / 2)
                    + 3
                    + ((img_height - rows) / 2)
                  in
                  let escape =
                    match protocol with
                    | Tui_graphics.Kitty ->
                        Tui_graphics.kitty_encode ~id:kitty_image_id
                          ~width:src_width ~height:src_height ~cols ~rows
                          pixels
                    | Tui_graphics.Sixel ->
                        (* Sixel has no cell scaling: sample down to
                           the body box at 2 vertical pixels a cell,
                           the blocks density. *)
                        let samples =
                          sample_pixels
                            ~bg:
                              {
                                Tui_theme.r = 0;
                                g = 0;
                                b = 0;
                                a = 255;
                              }
                            ~src_width ~src_height ~cols ~rows pixels
                        in
                        let sampled =
                          Bytes.create (cols * rows * 2 * 4)
                        in
                        Array.iteri
                          (fun py row ->
                            Array.iteri
                              (fun px (r, g, b) ->
                                let i = ((py * cols) + px) * 4 in
                                Bytes.set sampled i (Char.chr r);
                                Bytes.set sampled (i + 1) (Char.chr g);
                                Bytes.set sampled (i + 2) (Char.chr b);
                                Bytes.set sampled (i + 3) '\xff')
                              row)
                          samples;
                        Tui_graphics.sixel_encode ~width:cols
                          ~height:(rows * 2) (Bytes.to_string sampled)
                    | Tui_graphics.Blocks -> ""
                  in
                  if escape = "" then None
                  else
                    Some
                      (Printf.sprintf "\x1b[s\x1b[%d;%dH%s\x1b[u" (y + 1)
                         (x + 1) escape)
            | _ -> None))

(* ---------- rich media viewer / pip ----------
   component/media/viewer.tsx: fullscreen opaque background.base,
   header (name | "n of N" esc) paddingX 2, roomy (h>=22) margin
   rows, stage flexGrow, transport row for a playable video,
   filmstrip (count>1, h>=24) of 4-row cards + name. The cell
   renderer has no video decoder: a playable video's stage is
   its play mark and the transport carries the playback state
   (position/playing/muted/loop) the keys drive. *)

let media_transport_row ~(theme : Tui_theme.t) ~bg ~width ~gap ~playing ~position ~duration
    ~muted ~loop ~has_audio =
  let play = if playing then "⏸" else "▶" in
  let elapsed = Tui_screens.media_format_timecode position in
  let total = Tui_screens.media_format_duration duration in
  let controls = (if has_audio then 1 else 0) + 1 in
  (* play + elapsed + bar + [total] + controls, gap between each *)
  let fixed =
    1 + Tui.text_width elapsed + (controls * 1)
    + (gap * (2 + controls))
  in
  let bar_w0 = max 4 (width - fixed) in
  let show_total =
    duration > 0.
    && Tui_screens.media_show_total ~bar_width:bar_w0 ~total ~gap ~shown:false
  in
  let bar_w =
    max 4 (width - fixed - if show_total then Tui.text_width total + gap else 0)
  in
  let head =
    Tui_screens.media_seek_head ~width:bar_w ~position ~duration
  in
  let seg fg s =
    if s = "" then blank ~width:0 ~height:1
    else text ~fg ~bg ~width:(Tui.text_width s) s
  in
  let repeat s n = String.concat "" (List.init (max 0 n) (fun _ -> s)) in
  let bar =
    I.hcat
      [
        seg theme.text_formfield.selected (repeat "━" head);
        seg theme.text_formfield.focused "●";
        seg theme.text_muted (repeat "─" (bar_w - head - 1));
      ]
  in
  let gap_img = fill ~width:gap ~height:1 bg in
  let control on s =
    seg (if on then theme.text_formfield.selected else theme.text_muted) s
  in
  row ~bg ~width
    (I.hcat
       ([
          seg theme.text_base play;
          gap_img;
          seg theme.text_base elapsed;
          gap_img;
          bar;
        ]
       @ (if show_total then [ gap_img; seg theme.text_muted total ] else [])
       @ (if has_audio then [ gap_img; control (not muted) "♪" ] else [])
       @ [ gap_img; control loop "↻" ]))

let media_failure_box ~(theme : Tui_theme.t) ~bg ~width ~height lines =
  let inner = max 1 (min 64 width - 6) in
  let body =
    lines
    |> List.mapi (fun i line ->
           text
             ~fg:
               (if i = 0 then theme.text_feedback_error.base
                else theme.text_muted)
             ~bg ~width:(min inner (Tui.text_width line))
             (Tui.truncate inner line))
    |> List.concat_map (fun img -> [ img; fill ~width:inner ~height:1 bg ])
  in
  let body = match List.rev body with _ :: rest -> List.rev rest | [] -> [] in
  let box_w = inner + 6 in
  let top = "╭" ^ repeat_str "─" (box_w - 2) ^ "╮" in
  let bottom = "╰" ^ repeat_str "─" (box_w - 2) ^ "╯" in
  let side img =
    I.hcat
      [
        text ~fg:theme.border_base ~bg ~width:1 "│";
        fill ~width:2 ~height:1 bg;
        exact ~bg ~width:inner ~height:1 img;
        fill ~width:2 ~height:1 bg;
        text ~fg:theme.border_base ~bg ~width:1 "│";
      ]
  in
  let box =
    I.vcat
      (text ~fg:theme.border_base ~bg ~width:box_w top
      :: side (fill ~width:inner ~height:1 bg)
      :: List.map side body
      @ [ side (fill ~width:inner ~height:1 bg);
          text ~fg:theme.border_base ~bg ~width:box_w bottom ])
  in
  exact ~bg ~width ~height
    (I.vsnap ~align:`Middle height (I.hsnap ~align:`Middle width box))

let media_viewer_image ?(new_designs = true) ~(theme : Tui_theme.t) ~width ~height ~index
    ~playing ~position ~duration ~muted ~volume ~loop ~info ~keys
    ~keys_scroll ~osd ~zoom items =
  let bg = theme.Tui_theme.background_base in
  let count = List.length items in
  let index = Tui_screens.image_clamp_index ~count index in
  let item = List.nth_opt items index in
  let roomy = Tui_screens.media_roomy ~height in
  let margin = if roomy then 1 else 0 in
  let name =
    match item with Some item -> Tui_screens.media_name item | None -> ""
  in
  let right =
    Printf.sprintf "%d of %d  esc" (index + 1) count
  in
  let name_w = max 0 (width - 4 - Tui.text_width right - 2) in
  let header =
    row ~bg ~width
      (I.hcat
         [
           fill ~width:2 ~height:1 bg;
           text ~fg:theme.text_base ~bg ~bold:(not new_designs)
             ~width:(min name_w (Tui.text_width name))
             (Tui.truncate name_w name);
           fill
             ~width:(max 0 (width - 4 - min name_w (Tui.text_width name) - Tui.text_width right))
             ~height:1 bg;
           text ~fg:theme.text_muted ~bg ~width:(Tui.text_width right) right;
           fill ~width:2 ~height:1 bg;
         ])
  in
  let playable =
    match item with
    | Some item ->
        Tui_screens.media_is_playable item
        && Tui_screens.media_unsupported item = None
    | None -> false
  in
  let filmstrip = Tui_screens.media_filmstrip ~height ~count in
  let controls_h = if playable then margin + 1 else 0 in
  let strip_h = if filmstrip then 1 + 5 else 0 in
  let stage_h =
    max 1 (height - margin - 1 - margin - controls_h - strip_h - margin)
  in
  let failure =
    match item with
    | None -> Some [ "No preview for this file"; "" ]
    | Some item -> (
        match Tui_screens.media_unsupported item with
        | Some _ as failure -> failure
        | None ->
            if item.kind = Tui_screens.Media_image then
              match
                image_of_uri ~theme ~width ~height:stage_h
                  (Option.value item.path ~default:item.uri)
              with
              | Some _ -> None
              | None -> Some [ "Couldn't load this image" ]
            else None)
  in
  let stage =
    match (item, failure) with
    | _, Some lines -> media_failure_box ~theme ~bg ~width ~height:stage_h lines
    | Some item, None when item.kind = Tui_screens.Media_image -> (
        match
          image_of_uri ~theme ~width ~height:stage_h
            (Option.value item.path ~default:item.uri)
        with
        | Some img -> exact ~bg ~width ~height:stage_h img
        | None -> fill ~width ~height:stage_h bg)
    | Some _, None ->
        (* playable video stage: play/pause mark, no decoder *)
        exact ~bg ~width ~height:stage_h
          (I.vsnap ~align:`Middle stage_h
             (I.hsnap ~align:`Middle width
                (text ~fg:theme.text_base ~bg ~width:1
                   (if playing then "⏸" else "▶"))))
    | None, None -> fill ~width ~height:stage_h bg
  in
  let stage =
    match osd with
    | None -> stage
    | Some message ->
        let w = Tui.text_width message + 4 in
        overlay ~x:(max 0 ((width - w) / 2)) ~y:1
          (row ~bg:theme.background_raised_high ~width:w
             (I.hcat
                [
                  fill ~width:2 ~height:1 theme.background_raised_high;
                  text ~fg:theme.text_base ~bg:theme.background_raised_high
                    ~width:(Tui.text_width message) message;
                  fill ~width:2 ~height:1 theme.background_raised_high;
                ]))
          stage
  in
  let stage =
    if not info then stage
    else
      match item with
      | None -> stage
      | Some item ->
          let dims =
            match image_bytes_of_uri (Option.value item.path ~default:item.uri) with
            | Some bytes -> Image_resize.dimensions bytes
            | None -> None
          in
          let rows =
            [
              ("Name", Tui_util.truncate_middle name 40);
              ("Type", if item.mime = "" then "file" else item.mime);
              ( "Resolution",
                match dims with
                | Some (w, h) -> Printf.sprintf "%d×%d" w h
                | None -> "…" );
            ]
            @ (if item.kind = Tui_screens.Media_video then
                 [
                   ( "Duration",
                     if duration > 0. then
                       Tui_screens.media_format_duration duration
                     else "…" );
                   ( "Sound",
                     if muted then "muted"
                     else Printf.sprintf "%d%%" (int_of_float (volume *. 100.)) );
                   ("Quality", "full size");
                 ]
               else [])
            @ [
                ("Protocol", "blocks");
                ( "Zoom",
                  if zoom > 1. then
                    Printf.sprintf "%d%%" (int_of_float (zoom *. 100.))
                  else "fit" );
              ]
            @ (match Tui_screens.media_path item with
               | Some path -> [ ("Path", Tui_util.truncate_middle path 40) ]
               | None -> [])
          in
          let inner =
            List.fold_left
              (fun acc (_k, v) -> max acc (12 + Tui.text_width v))
              0 rows
          in
          let inner = min inner (max 4 (width - 8)) in
          let box_w = inner + 4 in
          let line (k, v) =
            I.hcat
              [
                text ~fg:theme.border_base ~bg:theme.background_raised_base
                  ~width:1 "│";
                fill ~width:1 ~height:1 theme.background_raised_base;
                exact ~bg:theme.background_raised_base ~width:12 ~height:1
                  (text ~fg:theme.text_muted
                     ~bg:theme.background_raised_base ~width:12 k);
                exact ~bg:theme.background_raised_base
                  ~width:(max 0 (inner - 12)) ~height:1
                  (text ~fg:theme.text_base
                     ~bg:theme.background_raised_base
                     ~width:(max 0 (inner - 12))
                     (Tui.truncate (max 0 (inner - 12)) v));
                fill ~width:1 ~height:1 theme.background_raised_base;
                text ~fg:theme.border_base ~bg:theme.background_raised_base
                  ~width:1 "│";
              ]
          in
          let title = " Details " in
          let top =
            "╭─" ^ title
            ^ repeat_str "─" (max 0 (box_w - 3 - Tui.text_width title))
            ^ "╮"
          in
          let box =
            I.vcat
              (text ~fg:theme.border_base ~bg:theme.background_raised_base
                 ~width:box_w top
              :: List.map line rows
              @ [
                  text ~fg:theme.border_base
                    ~bg:theme.background_raised_base ~width:box_w
                    ("╰" ^ repeat_str "─" (box_w - 2) ^ "╯");
                ])
          in
          overlay ~x:(max 0 (width - 2 - box_w)) ~y:0 box stage
  in
  let controls =
    if not playable then []
    else
      (if roomy then [ fill ~width ~height:1 bg ] else [])
      @ [
          row ~bg ~width
            (I.hcat
               [
                 fill ~width:2 ~height:1 bg;
                 media_transport_row ~theme ~bg ~width:(max 0 (width - 4))
                   ~gap:2 ~playing ~position ~duration ~muted ~loop
                   ~has_audio:true;
                 fill ~width:2 ~height:1 bg;
               ]);
        ]
  in
  let strip =
    if not filmstrip then []
    else
      let card_w, first, shown =
        Tui_screens.media_strip ~width ~count ~index
      in
      let cards =
        List.init shown (fun offset ->
            let i = first + offset in
            let entry = List.nth items i in
            let current = i = index in
            let border =
              if current then theme.text_formfield.selected
              else theme.border_base
            in
            let style = if current then ("┏", "┓", "┗", "┛", "━", "┃")
              else ("╭", "╮", "╰", "╯", "─", "│") in
            let tl, tr, bl, br, hz, vt = style in
            let inner_w = max 0 (card_w - 2) in
            let thumb =
              match entry.kind with
              | Tui_screens.Media_image -> (
                  match
                    image_of_uri ~theme ~width:inner_w ~height:2
                      (Option.value entry.path ~default:entry.uri)
                  with
                  | Some img -> exact ~bg ~width:inner_w ~height:2 img
                  | None -> fill ~width:inner_w ~height:2 bg)
              | _ ->
                  exact ~bg ~width:inner_w ~height:2
                    (I.vsnap ~align:`Middle 2
                       (I.hsnap ~align:`Middle inner_w
                          (text
                             ~fg:
                               (if Tui_screens.media_is_playable entry then
                                  theme.text_base
                                else theme.text_muted)
                             ~bg ~width:1 "▶")))
            in
            let side img =
              I.hcat
                [
                  text ~fg:border ~bg ~width:1 vt;
                  exact ~bg ~width:inner_w ~height:1 img;
                  text ~fg:border ~bg ~width:1 vt;
                ]
            in
            I.vcat
              [
                text ~fg:border ~bg ~width:card_w
                  (tl ^ repeat_str hz inner_w ^ tr);
                side (exact ~bg ~width:inner_w ~height:1
                        (I.vsnap ~align:`Top 1 thumb));
                side (exact ~bg ~width:inner_w ~height:1
                        (I.vcrop 1 0 thumb));
                text ~fg:border ~bg ~width:card_w
                  (bl ^ repeat_str hz inner_w ^ br);
                exact ~bg ~width:card_w ~height:1
                  (I.hsnap ~align:`Middle card_w
                     (text
                        ~fg:(if current then theme.text_base else theme.text_muted)
                        ~bg
                        ~width:
                          (min card_w
                             (Tui.text_width
                                (Tui_util.truncate_middle
                                   (Tui_screens.media_name entry) card_w)))
                        (Tui_util.truncate_middle
                           (Tui_screens.media_name entry) card_w)));
              ])
      in
      let total_w = (shown * card_w) + ((shown - 1) * 2) in
      let left = max 0 ((width - total_w) / 2) in
      [
        fill ~width ~height:1 bg;
        exact ~bg ~width ~height:5
          (I.pad ~l:left
             (I.hcat
                (List.concat_map
                   (fun card -> [ card; fill ~width:2 ~height:5 bg ])
                   cards)));
      ]
  in
  let body =
    I.vcat
      ((if roomy then [ fill ~width ~height:1 bg ] else [])
      @ [ header ]
      @ (if roomy then [ fill ~width ~height:1 bg ] else [])
      @ [ stage ] @ controls @ strip
      @ if roomy then [ fill ~width ~height:1 bg ] else [])
  in
  let body = exact ~bg ~width ~height body in
  if not keys then body
  else
    let groups =
      Tui_screens.media_keys_groups
      |> List.map (fun (title, entries) ->
             let w =
               List.fold_left
                 (fun acc (_k, v) -> max acc (7 + Tui.text_width v))
                 (Tui.text_width title) entries
             in
             ( w,
               I.vcat
                 (text ~fg:theme.text_base ~bg:theme.background_raised_base
                    ~bold:true ~width:w title
                 :: List.map
                      (fun (k, v) ->
                        I.hcat
                          [
                            exact ~bg:theme.background_raised_base ~width:7
                              ~height:1
                              (text ~fg:theme.text_base
                                 ~bg:theme.background_raised_base ~width:7 k);
                            text ~fg:theme.text_muted
                              ~bg:theme.background_raised_base
                              ~width:(Tui.text_width v) v;
                          ])
                      entries
                 @ [ fill ~width:w ~height:1 theme.background_raised_base ]) ))
    in
    let inner =
      List.fold_left (fun acc (w, _) -> acc + w) 0 groups
      + (4 * (List.length groups - 1))
    in
    let inner = min inner (max 1 (width - 6)) in
    let list_h =
      List.fold_left (fun acc (_, img) -> max acc (I.height img)) 0 groups
    in
    let content =
      exact ~bg:theme.background_raised_base ~width:inner ~height:list_h
        (I.hcat
           (List.concat_map
              (fun (_, img) ->
                [ img; fill ~width:4 ~height:list_h theme.background_raised_base ])
              groups))
    in
    let pad_top = if roomy then 1 else 0 in
    let box_w = inner + 6 in
    let avail_h = max 1 (height - 2) in
    let shown_h = min list_h (max 1 (avail_h - 2 - pad_top)) in
    let scroll = max 0 (min keys_scroll (max 0 (list_h - shown_h))) in
    let title = " Keys " in
    let side img =
      I.hcat
        [
          text ~fg:theme.border_base ~bg:theme.background_raised_base
            ~width:1 "│";
          fill ~width:2 ~height:1 theme.background_raised_base;
          exact ~bg:theme.background_raised_base ~width:inner ~height:1 img;
          fill ~width:2 ~height:1 theme.background_raised_base;
          text ~fg:theme.border_base ~bg:theme.background_raised_base
            ~width:1 "│";
        ]
    in
    let rows =
      List.init shown_h (fun r ->
          side
            (I.vcrop (scroll + r) (max 0 (list_h - scroll - r - 1)) content))
    in
    let box =
      I.vcat
        (text ~fg:theme.border_base ~bg:theme.background_raised_base
           ~width:box_w
           ("╭─" ^ title
           ^ repeat_str "─" (max 0 (box_w - 3 - Tui.text_width title))
           ^ "╮")
        :: (if pad_top = 1 then
              [ side (fill ~width:inner ~height:1 theme.background_raised_base) ]
            else [])
        @ rows
        @ [
            text ~fg:theme.border_base ~bg:theme.background_raised_base
              ~width:box_w
              ("╰" ^ repeat_str "─" (box_w - 2) ^ "╯");
          ])
    in
    overlay
      ~x:(max 0 ((width - box_w) / 2))
      ~y:(max 0 ((height - I.height box) / 2))
      box body

(* pip.tsx: floating mini player, title row (⠿ name ⤢ ✕) on
   raised.high, video area, transport row; raised.base body *)
let media_pip_image ~(theme : Tui_theme.t) ~width ~height ~item ~playing ~position ~duration
    ~muted ~loop ?moved () =
  let pip_w = Tui_screens.media_pip_width ~width in
  let video_h =
    Tui_screens.media_pip_video_height ~width:pip_w ~height ()
  in
  let left, top =
    Tui_screens.media_pip_place ~width ~height ~pip_width:pip_w
      ~video_height:video_h ?moved ()
  in
  let bg = theme.Tui_theme.background_raised_base in
  let title_bg = theme.Tui_theme.background_raised_high in
  let name = Tui_screens.media_name item in
  let name_w = max 0 (pip_w - 2 - 1 - 1 - 1 - 1 - 2) in
  let title =
    row ~bg:title_bg ~width:pip_w
      (I.hcat
         [
           fill ~width:1 ~height:1 title_bg;
           text ~fg:theme.text_muted ~bg:title_bg ~width:1 "⠿";
           fill ~width:1 ~height:1 title_bg;
           text ~fg:theme.text_base ~bg:title_bg
             ~width:(min name_w (Tui.text_width name))
             (Tui.truncate name_w name);
           fill
             ~width:(max 0 (name_w - min name_w (Tui.text_width name)))
             ~height:1 title_bg;
           fill ~width:1 ~height:1 title_bg;
           text ~fg:theme.text_muted ~bg:title_bg ~width:1 "⤢";
           fill ~width:1 ~height:1 title_bg;
           text ~fg:theme.text_muted ~bg:title_bg ~width:1 "✕";
           fill ~width:1 ~height:1 title_bg;
         ])
  in
  let failed =
    item.kind <> Tui_screens.Media_video
    || not (Tui_screens.media_is_playable item)
  in
  let stage =
    if failed then
      exact ~bg ~width:pip_w ~height:video_h
        (I.vsnap ~align:`Middle video_h
           (I.hsnap ~align:`Middle pip_w
              (text ~fg:theme.text_feedback_error.base ~bg
                 ~width:(min pip_w 20) "Can't play this video")))
    else
      exact ~bg ~width:pip_w ~height:video_h
        (I.vsnap ~align:`Middle video_h
           (I.hsnap ~align:`Middle pip_w
              (text ~fg:theme.text_base ~bg ~width:1
                 (if playing then "⏸" else "▶"))))
  in
  let transport =
    row ~bg ~width:pip_w
      (I.hcat
         [
           fill ~width:1 ~height:1 bg;
           media_transport_row ~theme ~bg ~width:(max 0 (pip_w - 2)) ~gap:1
             ~playing ~position ~duration ~muted ~loop ~has_audio:true;
           fill ~width:1 ~height:1 bg;
         ])
  in
  (left, top, I.vcat [ title; stage; transport ])

(* ---------- remaining info panels ----------
   ui/dialog-help.tsx, component/dialog-status.tsx,
   component/dialog-debug.tsx, component/usage.tsx (flattened
   lines), component/dialog-highlights.tsx,
   component/dialog-shell-output.tsx,
   component/dialog-error-details.tsx. Same DialogLayout shell:
   medium unless the component sets a size, topGap height/4
   unless centered, footer actions in the raised band. *)

(* Styled span paragraph: word wrap preserving per-span fg/bold
   (highlights code spans, status name/detail, debug label/value
   hanging indent via a leading fixed span). Spaces keep the
   style of the span they came from; a space at a wrap point is
   dropped, as in wrapMode="word". *)
type span = { span_text : string; span_fg : Tui_theme.color; span_bold : bool }

let span ?(bold = false) fg text = { span_text = text; span_fg = fg; span_bold = bold }

let span_tokens spans =
  let split text =
    let n = String.length text in
    let rec go i acc =
      if i >= n then List.rev acc
      else
        let space = text.[i] = ' ' in
        let rec scan j =
          if j < n && (text.[j] = ' ') = space then scan (j + 1) else j
        in
        let j = scan i in
        go j ((String.sub text i (j - i), space) :: acc)
    in
    go 0 []
  in
  spans
  |> List.concat_map (fun sp ->
         split sp.span_text
         |> List.map (fun (text, space) -> (text, space, sp)))

let span_image bg sp s =
  text ~fg:sp.span_fg ~bg ~bold:sp.span_bold ~width:(Tui.text_width s) s

let styled_paragraph ~bg ~width spans =
  if width <= 0 then blank ~width:0 ~height:1
  else
    let tokens = span_tokens spans in
    (* hard-split a word wider than the line into cell chunks *)
    let chunks text =
      let rec go text acc =
        if Tui.text_width text <= width then List.rev (text :: acc)
        else
          let head = Tui.truncate width text in
          let head =
            if head = "" then String.sub text 0 (min 1 (String.length text))
            else head
          in
          go
            (String.sub text (String.length head)
               (String.length text - String.length head))
            (head :: acc)
      in
      go text []
    in
    let lines = ref [] in
    let current = ref [] in
    let current_w = ref 0 in
    let flush () =
      lines := List.rev !current :: !lines;
      current := [];
      current_w := 0
    in
    let push text sp =
      current := (text, sp) :: !current;
      current_w := !current_w + Tui.text_width text
    in
    List.iter
      (fun (text, space, sp) ->
        if space then begin
          if !current <> [] && !current_w + Tui.text_width text <= width then
            push text sp
        end
        else
          List.iter
            (fun chunk ->
              let w = Tui.text_width chunk in
              if !current <> [] && !current_w + w > width then begin
                (* drop trailing spaces at the wrap point
                   (current is reversed: head is the line end) *)
                let rec drop = function
                  | (t, _) :: rest when String.trim t = "" -> drop rest
                  | rest -> rest
                in
                current := drop !current;
                flush ()
              end;
              push chunk sp;
              if w >= width then flush ())
            (chunks text))
      tokens;
    if !current <> [] || !lines = [] then flush ();
    List.rev !lines
    |> List.map (fun line ->
           row ~bg ~width
             (I.hcat
                (List.map (fun (text, sp) -> span_image bg sp text) line)))
    |> I.vcat


(* Scrollbox window over a body image: exact view height, offset
   clamped, no scrollbar (scrollbarOptions visible:false). *)
let scroll_image ~bg ~width ~view_height ~offset body =
  let total = I.height body in
  let view = max 0 view_height in
  let offset = max 0 (min offset (max 0 (total - view))) in
  exact ~bg ~width ~height:view
    (I.vcrop offset (max 0 (total - offset - view)) body)

let gap_rows ~bg ~width images =
  images
  |> List.mapi (fun i img ->
         if i = 0 then img
         else I.vcat [ fill ~width ~height:1 bg; img ])
  |> I.vcat

(* Legacy ok button (dialog-help/dialog-highlights legacyFooter):
   paddingLeft/Right 3, background action.primary.focused. *)
let legacy_ok_button ~(theme : Tui_theme.t) =
  let bg = theme.background_action_primary.focused in
  row ~bg ~width:8
    (I.hcat
       [
         fill ~width:3 ~height:1 bg;
         text ~fg:theme.text_action_primary.focused ~bg ~width:2 "ok";
         fill ~width:3 ~height:1 bg;
       ])

(* DialogHelp: medium, esc/enter close label, muted body,
   primary ok/enter; legacy footer is the right-aligned ok
   button alone. *)
let help_image ?base ?(new_designs = true) ~theme ~width ~height
    palette_shortcut =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let body =
    paragraph ~fg:theme.text_muted ~bg ~width:inner
      (Tui_dialogs.help_text palette_shortcut)
  in
  let footer =
    footer_band_image ~theme ~box_width:bw ~primary:[ ("ok", "enter") ] ()
  in
  let legacy_footer_image =
    row ~bg ~width:inner
      (I.hcat
         [
           fill ~width:(max 0 (inner - 8)) ~height:1 bg;
           legacy_ok_button ~theme;
         ])
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Medium ~centered:false ~title:Tui_dialogs.help_title
    ~close_label:Tui_dialogs.help_close_label ~body ~footer
    ~legacy_footer_custom:legacy_footer_image ()

(* DialogStatus: medium; bullet colored by status, bold name,
   muted detail word-wrapped in the column after bullet+gap. *)
let status_image ?base ~theme ~width ~height servers =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let bullet_color (server : Tui_dialogs.mcp_server) =
    match server.status with
    | "connected" -> theme.text_feedback_success.base
    | "failed" -> theme.text_feedback_error.base
    | "needs_auth" -> theme.text_feedback_warning.base
    | _ -> theme.text_muted
  in
  let detail (server : Tui_dialogs.mcp_server) =
    match server.status with
    | "connected" -> "Connected"
    | "failed" -> Option.value server.error ~default:"failed"
    | "disabled" -> "Disabled in configuration"
    | "needs_auth" ->
        "Needs authentication: " ^ Option.value server.error ~default:""
    | other -> other
  in
  let body =
    match servers with
    | [] ->
        row ~bg ~width:inner
          (text ~fg:theme.text_base ~bg ~width:inner "No MCP servers")
    | _ ->
        let header =
          row ~bg ~width:inner
            (text ~fg:theme.text_base ~bg ~width:inner
               (Printf.sprintf "%d MCP server%s" (List.length servers)
                  (if List.length servers = 1 then "" else "s")))
        in
        let rows =
          List.map
            (fun (server : Tui_dialogs.mcp_server) ->
              let text_col = max 1 (inner - 2) in
              let wrapped =
                styled_paragraph ~bg ~width:text_col
                  [
                    span ~bold:true theme.text_base server.name;
                    span theme.text_muted (" " ^ detail server);
                  ]
              in
              I.hcat
                [
                  text ~fg:(bullet_color server) ~bg ~width:1 "•";
                  fill ~width:1 ~height:(I.height wrapped) bg;
                  exact ~bg ~width:text_col ~height:(I.height wrapped)
                    wrapped;
                ])
            servers
        in
        I.vcat (header :: rows)
  in
  dialog_image ?base ~theme ~width ~height ~size:Tui_dialog.Medium
    ~centered:false ~title:Tui_dialogs.status_title ~body ()

(* DialogDebug: large, description under the title (new-designs),
   label padEnd(10) muted + gap 1 + value base word-wrapped,
   primary copy/c (success-colored once copied, key kept). *)
let debug_image ?base ~theme ~width ~height ~copied entries =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Large in
  let inner = max 0 (bw - (2 * inset)) in
  let body =
    entries
    |> List.map (fun (entry : Tui_dialogs.debug_entry) ->
           let label =
             entry.label
             ^ String.make (max 0 (10 - String.length entry.label)) ' '
           in
           let value_col = max 1 (inner - 11) in
           let wrapped =
             paragraph ~fg:theme.text_base ~bg ~width:value_col entry.value
           in
           I.hcat
             [
               text ~fg:theme.text_muted ~bg ~width:10 label;
               fill ~width:1 ~height:(I.height wrapped) bg;
               exact ~bg ~width:value_col ~height:(I.height wrapped) wrapped;
             ])
    |> I.vcat
  in
  let footer =
    footer_band_actions_image ~theme ~box_width:bw
      ~primary:
        [
          footer_action
            ?color:
              (if copied then Some theme.text_feedback_success.base else None)
            (if copied then "✓ copied" else "copy")
            "c";
        ]
      ()
  in
  dialog_image ?base ~theme ~width ~height ~size:Tui_dialog.Large
    ~centered:false ~title:Tui_dialogs.debug_title
    ~description:Tui_dialogs.debug_description ~body ~footer ()

(* DialogUsage over the flattened lines the caller feeds:
   loading / signed-out / empty are muted word-wrapped text;
   workspace+reset description and category headings muted,
   model rows base. (The original limits view is a DialogSelect;
   the replica state carries lines, not structured rows.) *)
let usage_image ?base ~theme ~width ~height lines =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let muted_line line =
    line = Tui_dialogs.usage_loading
    || line = "OpenCode Go" || line = "Console limits"
    || (String.length line >= 11 && String.sub line 0 11 = "Workspace: ")
    || (String.length line >= 7 && String.sub line 0 7 = "Resets ")
    || (String.length line >= 20
        && String.sub line 0 20 = "Console limits reset")
    || (String.length line >= 8 && String.sub line 0 8 = "Sign in ")
    || (String.length line >= 17
        && String.sub line 0 17 = "No limits apply t")
  in
  let body =
    match lines with
    | [] -> blank ~width:inner ~height:0
    | _ ->
        lines
        |> List.map (fun line ->
               paragraph
                 ~fg:(if muted_line line then theme.text_muted else theme.text_base)
                 ~bg ~width:inner line)
        |> I.vcat
  in
  dialog_image ?base ~theme ~width ~height ~size:Tui_dialog.Medium
    ~centered:false ~title:Tui_dialogs.usage_title ~body ()

(* DialogHighlights: centered medium, raised.high DialogBleed
   band (paddingTop/Bottom 1) holding a scrollbox of
   maxHeight max(6, floor(h*0.6)-2), items gap 1 with inset
   padding, bold title, muted body with backtick code spans in
   text.base. Primary ok/enter. *)
let highlights_body_image ~theme ~width items =
  let band = theme.Tui_theme.background_raised_high in
  let inner = max 0 (width - (2 * inset)) in
  let item_image (item : Tui_screens.highlight) =
    let spans =
      item.body |> String.split_on_char '`'
      |> List.mapi (fun i part ->
             span
               (if i mod 2 = 1 then theme.text_base else theme.text_muted)
               part)
    in
    I.vcat
      [
        row ~bg:band ~width:inner
          (text ~fg:theme.text_base ~bg:band ~bold:true ~width:inner
             item.highlight_title);
        styled_paragraph ~bg:band ~width:inner spans;
      ]
  in
  let content =
    match items with
    | [] -> blank ~width:inner ~height:0
    | _ -> gap_rows ~bg:band ~width:inner (List.map item_image items)
  in
  I.hcat
    [
      fill ~width:inset ~height:(I.height content) band;
      exact ~bg:band ~width:inner ~height:(I.height content) content;
      fill ~width:inset ~height:(I.height content) band;
    ]

let highlights_image ?base ?(new_designs = true) ~theme ~width ~height
    ?(offset = 0) ~version items =
  let bg = theme.Tui_theme.dialog_background_base in
  let band = theme.Tui_theme.background_raised_high in
  let bw = box_width ~width Tui_dialog.Medium in
  let max_height = Tui_screens.highlights_max_height ~terminal_height:height in
  let scrolled =
    scroll_image ~bg:band ~width:bw ~view_height:max_height ~offset
      (highlights_body_image ~theme ~width:bw items)
  in
  let body =
    I.vcat
      [
        fill ~width:bw ~height:1 band;
        scrolled;
        fill ~width:bw ~height:1 band;
      ]
  in
  let footer =
    footer_band_image ~theme ~box_width:bw ~primary:[ ("ok", "enter") ] ()
  in
  let inner = max 0 (bw - (2 * inset)) in
  let legacy_footer_image =
    (* space-between: DialogFooter secondary scroll, ok button *)
    let left =
      legacy_footer_image ~theme ~width:inner
        ~secondary:[ ("scroll", "\xe2\x86\x91/\xe2\x86\x93") ] ()
    in
    row ~bg ~width:inner
      (I.hcat
         [
           exact ~bg ~width:(max 0 (inner - 8)) ~height:1 left;
           legacy_ok_button ~theme;
         ])
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Medium ~centered:true
    ~title:(Tui_screens.highlights_title version) ~bleed_body:true ~body
    ~footer ~legacy_footer_custom:legacy_footer_image ()

(* DialogShellOutput: xlarge centered, bold title + muted status
   in the header (gap 1 under 60 cols, else 2), body gap 1:
   command muted maxHeight 3, omitted note, scrollbox of fixed
   height max(3, floor(h*0.6)-6) with base output, error in
   feedback error. Primary follow/end, copy command/c, copy
   output/o (success-colored ✓ copied, no key, once copied). *)
let shell_image ?base ?(new_designs = true) ~theme ~width ~height
    ?(offset = 0) ~copied view =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Xlarge in
  let inner = max 0 (bw - (2 * inset)) in
  let command =
    let wrapped =
      paragraph ~fg:theme.text_muted ~bg ~width:inner
        view.Tui_screens.shell_command
    in
    exact ~bg ~width:inner ~height:(min 3 (I.height wrapped)) wrapped
  in
  let output_text =
    match view.shell_output with
    | None -> Tui_screens.shell_loading
    | Some raw ->
        let text = Tui_screens.shell_text raw in
        if text = "" then Tui_screens.shell_no_output else text
  in
  let output =
    output_text |> String.split_on_char '\n'
    |> List.map (paragraph ~fg:theme.text_base ~bg ~width:inner)
    |> I.vcat
  in
  let scroll =
    scroll_image ~bg ~width:inner
      ~view_height:(Tui_screens.shell_height ~terminal_height:height)
      ~offset output
  in
  let blocks =
    [ command ]
    @ (if view.shell_omitted then
         [
           row ~bg ~width:inner
             (text ~fg:theme.text_muted ~bg ~width:inner
                Tui_screens.shell_omitted);
         ]
       else [])
    @ [ scroll ]
    @ (match view.shell_error with
       | Some message ->
           [
             paragraph ~fg:theme.text_feedback_error.base ~bg ~width:inner
               message;
           ]
       | None -> [])
  in
  let body = gap_rows ~bg ~width:inner blocks in
  let copy_action kind =
    let title, key = Tui_screens.shell_copy_action ~copied kind in
    footer_action
      ?color:
        (if copied = Some kind then Some theme.text_feedback_success.base
         else None)
      title key
  in
  let footer =
    footer_band_actions_image ~theme ~box_width:bw
      ~primary:
        [
          footer_action "follow" "end";
          copy_action Tui_screens.Shell_copy_command;
          copy_action Tui_screens.Shell_copy_output;
        ]
      ()
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Xlarge ~centered:true ~title:Tui_screens.shell_title
    ~title_bold:true
    ~header_extra:
      (Tui_screens.shell_status_label view.shell_status, theme.text_muted)
    ~header_gap:(if width < 60 then 1 else 2)
    ~body ~footer
    (* legacyFooter: secondary scroll/follow/back, no copy
       actions (copy keys are new-designs only) *)
    ~legacy_footer:
      ( [ ("scroll", "\xe2\x86\x91/\xe2\x86\x93"); ("follow", "end"); ("back", "esc") ],
        [] )
    ()

(* DialogErrorDetails: medium, bold truncated title (gap 2),
   source FilePath muted under the header, scrollbox maxHeight
   20 of base error text, diagnostic reference muted below,
   primary investigate/i + copy details/c (✓ copied success). *)
let error_image ?base ?(new_designs = true) ~theme ~width ~height
    ?(offset = 0) ~copied details =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let error_body =
    details.Tui_screens.error |> String.split_on_char '\n'
    |> List.map (paragraph ~fg:theme.text_base ~bg ~width:inner)
    |> I.vcat
  in
  let scroll =
    scroll_image ~bg ~width:inner
      ~view_height:(min Tui_screens.error_max_height (I.height error_body))
      ~offset error_body
  in
  let body =
    I.vcat
      ([ scroll ]
      @ (match details.diagnostic_ref with
         | Some ref_ ->
             [
               row ~bg ~width:inner
                 (text ~fg:theme.text_muted ~bg ~width:inner
                    ("Reference: " ^ ref_));
             ]
         | None -> []))
  in
  let description =
    Option.map
      (fun source -> Tui_screens.truncate_file_path inner source)
      details.source
  in
  let footer =
    footer_band_actions_image ~theme ~box_width:bw
      ~primary:
        [
          footer_action "investigate" "i";
          footer_action
            ?color:
              (if copied then Some theme.text_feedback_success.base else None)
            (if copied then "✓ copied" else "copy details")
            (if copied then "" else "c");
        ]
      ()
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Medium ~centered:false ~title:details.error_title
    ~title_bold:true ~header_gap:2 ?description ~body ~footer
    ~legacy_footer:
      ( [ ("investigate", "i"); ("copy details", "c") ],
        [ ("scroll", "\xe2\x86\x91/\xe2\x86\x93") ] )
    ()

(* DialogGoUpsell (component/dialog-go-upsell.tsx): free-limit
   upsell over the rings art (the art itself is a canvas
   renderable; the cell model keeps the text panel). Bold title,
   muted body lines, link, action buttons padding 2 — narrow
   (<52) stacks them in a column, otherwise don't-show-again
   left and dismiss/subscribe right with gap 1. The selected
   action is bold on the focused background; subscribe is base,
   the rest muted. Same footer in both designs (no band). *)
(* component/go-upsell-art.ts: animated ring field + logo pulse
   behind the Go upsell dialog (dialog-go-upsell.tsx). PERIOD
   4600ms, 3 rings, still frame at PERIOD/2 when animations are
   off or the dialog is compact. *)
let go_logo_lines = [ "     "; "█▀▀▀ █▀▀█"; "█_^█ █__█"; "▀▀▀▀ ▀▀▀▀" ]

let go_mix (a : Tui_theme.color) (b : Tui_theme.color) t =
  let t = max 0. (min 1. t) in
  let ch x y =
    int_of_float
      (Float.round
         (float_of_int x +. ((float_of_int y -. float_of_int x) *. t)))
  in
  Tui_theme.rgb (ch a.r b.r) (ch a.g b.g) (ch a.b b.b)

let go_ease phase =
  let s = sin (Float.pi *. phase) in
  let s2 = s *. s in
  s2 *. (3. -. (2. *. s2))

let go_art_pulse ~theme ~width ~height ~time x y =
  let background = theme.Tui_theme.background_base in
  let primary = theme.Tui_theme.background_action_primary.focused in
  let center_x = float_of_int width /. 2. in
  let center_y = float_of_int height /. 2. in
  let reach =
    Float.hypot
      (max center_x (float_of_int width -. center_x))
      (max center_y (float_of_int height -. center_y) *. 2.)
    +. 9.5
  in
  let dist =
    Float.hypot
      (float_of_int x +. 0.5 -. center_x)
      ((float_of_int y +. 0.5 -. center_y) *. 2.)
  in
  let ratio = dist /. (reach *. 0.85) in
  let falloff = max 0. (1. -. (ratio *. ratio)) in
  let breath = (0.5 +. (0.5 *. sin (time *. 0.0008))) *. 0.05 in
  let level = ref 0. in
  for ring = 0 to 2 do
    let phase =
      let raw = (time /. 4600.) +. (float_of_int ring /. 3.) -. 0.29 +. 1. in
      raw -. floor raw
    in
    let head = phase *. reach in
    let delta = dist -. head in
    let crest =
      if abs_float delta < 3.8 then
        (0.5 +. (0.5 *. cos (Float.pi *. delta /. 3.8))) *. 0.55
      else 0.
    in
    let tail =
      if delta < 0. && delta > -9.5 then
        Float.pow (1. +. (delta /. 9.5)) 2.3 *. 0.16
      else 0.
    in
    level := !level +. ((crest +. tail) *. go_ease phase)
  done;
  go_mix background primary (min 1. ((!level /. 3. +. breath) *. falloff) *. 0.7)

let go_logo_tint ~theme ~time lx ly half =
  let background = theme.Tui_theme.background_base in
  let primary = theme.Tui_theme.background_action_primary.focused in
  let logo_base = Tui_theme.tint background theme.Tui_theme.text_base 0.62 in
  let dist =
    Float.hypot
      (float_of_int lx +. 0.5 -. 4.5)
      ((float_of_int ly *. 2.) +. float_of_int half -. 4.)
  in
  let reach = Float.hypot 9. 8. +. 3. in
  let peak = ref 0.04 and glow = ref 0. in
  List.iter
    (fun offset ->
      let raw = (time /. 4600.) +. offset in
      let phase = raw -. floor raw in
      let delta = dist -. (phase *. reach) in
      let eased = go_ease phase in
      peak :=
        !peak
        +. (exp (-.Float.pow (abs_float (delta /. 1.2)) 1.8) *. 0.65 *. eased);
      let soft = exp (-.Float.pow (abs_float (delta /. 7.)) 1.6) *. 0.16 in
      let tail =
        if delta < 0. && delta > -7. then
          Float.pow (1. +. (delta /. 7.)) 2.6 *. 0.22
        else 0.
      in
      glow := !glow +. ((soft +. tail) *. eased))
    [ 0.; 0.5 ];
  let peak = min 1. !peak and glow = min 1. !glow in
  ( go_mix (go_mix logo_base primary glow) (Tui_theme.rgb 255 255 255) peak,
    peak,
    logo_base )

let go_art_cell ~theme ~width ~height ~time ~logo_x ~logo_y x y =
  let pulse = go_art_pulse ~theme ~width ~height ~time x y in
  let lx = x - logo_x and ly = y - logo_y in
  let glyph =
    if ly >= 0 && ly < 4 && lx >= 0 && lx < 9 then
      let glyphs = Tui_util.graphemes (List.nth go_logo_lines ly) in
      if lx < List.length glyphs then List.nth glyphs lx else " "
    else " "
  in
  let cell fg bg text = I.string (attr ~fg ~bg ()) text in
  let shadow peak logo_base =
    go_mix
      (go_mix theme.Tui_theme.background_base logo_base 0.25)
      (Tui_theme.rgb 255 255 255) (peak *. 0.18)
  in
  match glyph with
  | " " -> cell pulse pulse " "
  | "█" ->
      let top, _, _ = go_logo_tint ~theme ~time lx ly 0 in
      let bottom, _, _ = go_logo_tint ~theme ~time lx ly 1 in
      cell top bottom "▀"
  | "_" ->
      let _, peak, logo_base = go_logo_tint ~theme ~time lx ly 0 in
      cell (shadow peak logo_base) pulse "▀"
  | "^" ->
      let top, peak, logo_base = go_logo_tint ~theme ~time lx ly 0 in
      cell top (shadow peak logo_base) "▀"
  | "~" ->
      let bottom, peak, logo_base = go_logo_tint ~theme ~time lx ly 1 in
      cell (shadow peak logo_base) bottom "▄"
  | other ->
      let top, _, _ = go_logo_tint ~theme ~time lx ly 0 in
      let bottom, _, _ = go_logo_tint ~theme ~time lx ly 1 in
      cell (go_mix top bottom 0.5) pulse other

let go_art_row ~theme ~width ~height ~time ~logo_x ~logo_y ?text ?fg y =
  let text = Option.value text ~default:"" in
  let text_w = Tui.text_width text in
  let text_x = max 0 ((width - text_w) / 2) in
  let fg = Option.value fg ~default:theme.Tui_theme.text_base in
  let glyphs = Tui_util.graphemes text in
  I.hcat
    (List.init width (fun x ->
         if text <> "" && x >= text_x && x < text_x + text_w then
           let pulse = go_art_pulse ~theme ~width ~height ~time x y in
           let bg =
             go_mix pulse theme.Tui_theme.background_base (186. /. 255.)
           in
           I.string (attr ~fg ~bg ()) (List.nth glyphs (x - text_x))
         else go_art_cell ~theme ~width ~height ~time ~logo_x ~logo_y x y))

let go_upsell_image ?base ~theme ~width ~height ?(selected = "subscribe")
    ?reset ?(elapsed_ms = 2300.) ?(animate = true) () =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let narrow = width < 52 in
  let inset = if narrow then 2 else inset in
  let inner = max 0 (bw - (2 * inset)) in
  let button action =
    legacy_button ~theme ~padding:2 ~active:(selected = action)
      ~bold:(selected = action)
      ~inactive_fg:
        (if action = "subscribe" then theme.text_base else theme.text_muted)
      action
  in
  let buttons =
    if narrow then
      Tui_screens.go_upsell_actions
      |> List.map (fun action -> row ~bg ~width:inner (button action))
      |> I.vcat
    else
      let right =
        I.hcat [ button "dismiss"; fill ~width:1 ~height:1 bg; button "subscribe" ]
      in
      let left = button "don't show again" in
      row ~bg ~width:inner
        (I.hcat
           [
             left;
             fill ~width:(max 0 (inner - I.width left - I.width right))
               ~height:1 bg;
             right;
           ])
  in
  let _centered fg value =
    let w = Tui.text_width value in
    row ~bg ~width:inner
      (I.hcat
         [
           fill ~width:(max 0 ((inner - w) / 2)) ~height:1 bg;
           text ~fg ~bg ~width:w value;
         ])
  in
  let body =
    if narrow then
      gap_rows ~bg ~width:inner
        [
          I.vcat
            (List.map
               (paragraph ~fg:theme.text_muted ~bg ~width:inner)
               (Tui_screens.go_upsell_body_with_reset reset));
          row ~bg ~width:inner
            (text ~fg:theme.background_action_primary.focused ~bg
               ~width:(Tui.text_width Tui_screens.go_url)
               Tui_screens.go_url);
          buttons;
        ]
    else
      (* dialog-go-upsell.tsx: body, 7-row anchor (art rings +
         centered link at its bottom), gap 2, actions *)
      I.vcat
        (List.map
           (paragraph ~fg:theme.text_muted ~bg ~width:inner)
           (Tui_screens.go_upsell_body_with_reset reset)
        @ [
            (* go-upsell-art.ts rings + logo pulse behind the
               anchor/link/gap rows; compact (height<22) or
               animations off renders the still frame *)
            (let compact = height < 22 in
             let time =
               if animate && not compact then mod_float elapsed_ms 4600.
               else 2300.
             in
             let logo_x = max 0 ((inner - 9) / 2) in
             let row ?text ?fg y =
               go_art_row ~theme ~width:inner ~height:9 ~time ~logo_x
                 ~logo_y:1 ?text ?fg y
             in
             I.vcat
               [
                 row 0;
                 row 1;
                 row 2;
                 row 3;
                 row 4;
                 row 5;
                 row ~text:Tui_screens.go_url
                   ~fg:theme.background_action_primary.focused 6;
                 row 7;
                 row 8;
               ]);
            buttons;
          ])
  in
  (* custom shell: inset 2 when narrow, no footer band *)
  let box =
    I.vcat
      [
        fill ~width:bw ~height:1 bg;
        I.hcat
          [
            fill ~width:inset ~height:1 bg;
            exact ~bg ~width:inner ~height:1
              (header_image ~new_designs:true ~theme ~width:inner
                 Tui_screens.go_upsell_title);
            fill ~width:inset ~height:1 bg;
          ];
        fill ~width:bw ~height:1 bg;
        I.hcat
          [
            fill ~width:inset ~height:(I.height body) bg;
            exact ~bg ~width:inner ~height:(I.height body) body;
            fill ~width:inset ~height:(I.height body) bg;
          ];
        fill ~width:bw ~height:1 bg;
      ]
  in
  let x = max 0 ((width - bw) / 2) in
  let y =
    if height < 22 then max 0 ((height - I.height box) / 2)
    else int_of_float (Float.ceil (float_of_int height /. 4.0))
  in
  let base =
    match base with
    | Some base -> exact ~width ~height base
    | None -> blank ~width ~height
  in
  overlay ~x ~y box base

(* DialogGoUpsellConnect: link + instructions + waiting line;
   new-designs primary copy code/link c + open link enter,
   legacy secondary open o / copy c (no actions before the
   attempt exists). *)
let go_upsell_connect_image ?base ?(new_designs = true) ~theme ~width
    ~height ?attempt ?(title = "Connect an integration") () =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let body =
    match attempt with
    | None ->
        paragraph ~fg:theme.text_muted ~bg ~width:inner
          "Starting authorization…"
    | Some attempt ->
        gap_rows ~bg ~width:inner
          ([
             hard_paragraph ~fg:theme.markdown.link ~bg ~width:inner
               attempt.Tui_screens.go_url;
           ]
          @ (match attempt.go_instructions with
             | Some instructions ->
                 [ paragraph ~fg:theme.text_muted ~bg ~width:inner instructions ]
             | None -> [])
          @ [
              paragraph ~fg:theme.text_muted ~bg ~width:inner
                "Waiting for authorization…";
            ])
  in
  let copy_title =
    match attempt with
    | Some { go_instructions = Some instructions; _ }
      when Tui_screens.go_upsell_has_code instructions ->
        "copy code"
    | _ -> "copy link"
  in
  let footer =
    footer_band_image ~theme ~box_width:bw
      ~primary:
        (match attempt with
         | None -> []
         | Some _ -> [ (copy_title, "c"); ("open link", "enter") ])
      ()
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Medium ~centered:false ~title ~body ~footer
    ~legacy_footer:
      ( (match attempt with
         | None -> []
         | Some _ -> [ ("open", "o"); ("copy", "c") ]),
        [] )
    ()

(* DialogWorkspaceFileChanges: muted message, DialogBleed
   raised.high scrollbox (height min(files,8)) of status letter
   + file path left, +additions/-deletions right; new-designs
   primary cancel esc / confirm enter (confirm overridable),
   legacy right-aligned no/yes buttons padding 2, active
   focused (opens on yes). *)
let workspace_file_changes_image ?base ?(new_designs = true) ~theme ~width
    ~height ?title ?message ?(confirm = ("confirm", "enter"))
    ?(active = "yes") ?(offset = 0) files =
  let bg = theme.Tui_theme.dialog_background_base in
  let band = theme.Tui_theme.background_raised_high in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let count_width file =
    let additions =
      if file.Tui_screens.change_additions <> 0 then
        "+" ^ string_of_int file.change_additions
      else ""
    in
    let deletions =
      if file.change_deletions <> 0 then
        " -" ^ string_of_int file.change_deletions
      else ""
    in
    String.length (additions ^ deletions) + 2
  in
  let max_count =
    List.fold_left (fun acc file -> max acc (count_width file)) 7 files
  in
  let name_width = max 2 (bw - (2 * inset) - 2 - max_count) in
  let file_row file =
    let counts =
      I.hcat
        [
          text ~fg:theme.text_muted ~bg:band ~width:1 " ";
          (if file.Tui_screens.change_additions <> 0 then
             let label = "+" ^ string_of_int file.change_additions in
             text ~fg:theme.diff.text_added ~bg:band
               ~width:(Tui.text_width label) label
           else blank ~width:0 ~height:1);
          (if file.change_deletions <> 0 then
             let label = " -" ^ string_of_int file.change_deletions in
             text ~fg:theme.diff.text_removed ~bg:band
               ~width:(Tui.text_width label) label
           else blank ~width:0 ~height:1);
        ]
    in
    let left =
      I.hcat
        [
          text ~fg:theme.text_muted ~bg:band ~width:2
            (Tui_screens.workspace_change_status_label file.change_status);
          text ~fg:theme.text_muted ~bg:band ~width:name_width
            (Tui_screens.truncate_file_path name_width file.change_file);
        ]
    in
    row ~bg:band ~width:bw
      (I.hcat
         [
           fill ~width:inset ~height:1 band;
           exact ~bg:band ~width:(2 + name_width) ~height:1 left;
           fill
             ~width:
               (max 0 (bw - (2 * inset) - 2 - name_width - I.width counts))
             ~height:1 band;
           counts;
           fill ~width:inset ~height:1 band;
         ])
  in
  let list =
    match files with
    | [] -> blank ~width:bw ~height:0
    | _ -> I.vcat (List.map file_row files)
  in
  let body =
    gap_rows ~bg ~width:bw
      [
        exact ~bg ~width:bw
          ~height:
            (I.height
               (paragraph ~fg:theme.text_muted ~bg ~width:inner
                  (Option.value message
                     ~default:Tui_screens.workspace_file_changes_message)))
          (I.hcat
             [
               fill ~width:inset ~height:1 bg;
               paragraph ~fg:theme.text_muted ~bg ~width:inner
                 (Option.value message
                    ~default:Tui_screens.workspace_file_changes_message);
               fill ~width:inset ~height:1 bg;
             ]);
        scroll_image ~bg:band ~width:bw
          ~view_height:(min (List.length files) 8) ~offset list;
      ]
  in
  let footer =
    footer_band_image ~theme ~box_width:bw
      ~primary:[ ("cancel", "esc"); confirm ] ()
  in
  let legacy_footer_image =
    legacy_buttons_row ~theme ~width:inner ~gap:0
      [
        legacy_button ~theme ~padding:2 ~active:(active = "no") "no";
        legacy_button ~theme ~padding:2 ~active:(active = "yes") "yes";
      ]
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Medium ~centered:false
    ~title:
      (Option.value title ~default:Tui_screens.workspace_file_changes_title)
    ~bleed_body:true ~body ~footer
    ~legacy_footer_custom:legacy_footer_image ()

(* /btw Answer: large centered, bold /btw + muted question in
   the header (gap 2), DialogBleed raised.high scrollbox
   maxHeight max(8, floor(h*0.6)) with inset padding 1 top/
   bottom; new-designs primary copy response c (✓ copied
   success, no key), legacy secondary copy c / scroll j/k ↑/↓
   (copied keeps the success color, drops the key). The answer
   markdown renders as plain paragraphs in the cell model. *)
let btw_image ?base ?(new_designs = true) ~theme ~width ~height
    ?(offset = 0) ~copied ~question ~answer () =
  let band = theme.Tui_theme.background_raised_high in
  let bw = box_width ~width Tui_dialog.Large in
  let inner = max 0 (bw - (2 * inset)) in
  let content =
    match String.split_on_char '\n' answer with
    | [] -> blank ~width:inner ~height:0
    | lines ->
        lines
        |> List.map (fun line ->
               if line = "" then row ~bg:band ~width:inner (blank ~width:inner ~height:1)
               else paragraph ~fg:theme.markdown.text ~bg:band ~width:inner line)
        |> I.vcat
  in
  let padded =
    I.vcat
      [
        fill ~width:bw ~height:1 band;
        I.hcat
          [
            fill ~width:inset ~height:(I.height content) band;
            exact ~bg:band ~width:inner ~height:(I.height content) content;
            fill ~width:inset ~height:(I.height content) band;
          ];
        fill ~width:bw ~height:1 band;
      ]
  in
  let body =
    scroll_image ~bg:band ~width:bw
      ~view_height:
        (min
           (Tui_screens.btw_max_height ~terminal_height:height)
           (I.height padded))
      ~offset padded
  in
  let copy_action title =
    if copied then
      footer_action ~color:theme.text_feedback_success.base "✓ copied" ""
    else footer_action title "c"
  in
  let footer =
    footer_band_actions_image ~theme ~box_width:bw
      ~primary:[ copy_action "copy response" ] ()
  in
  let legacy_footer_image =
    legacy_footer_actions_image ~theme ~width:inner ~terminal_width:width
      ~secondary:
        [ copy_action "copy"; footer_action "scroll" "j/k ↑/↓" ]
      ()
  in
  let question =
    question |> String.split_on_char '\n' |> String.concat " "
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Large ~centered:true ~title:Tui_screens.btw_title
    ~title_bold:true ~header_gap:2
    ~header_extra:(question, theme.text_muted)
    ~bleed_body:true ~body ~footer
    ~legacy_footer_custom:legacy_footer_image ()

(* GoalDialog: objective base, ◎ status colored (paused
   warning, complete success, active muted), reason muted,
   scrollbox maxHeight per goal.tsx; actions pause p / resume
   r / clear x as new-designs primary band or legacy primary
   DialogFooter. *)
let goal_image ?base ?(new_designs = true) ~theme ~width ~height
    ?(offset = 0) (goal : Tui_screens.goal_view) =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let status_color =
    match goal.goal_status with
    | Tui_screens.Goal_paused -> theme.text_feedback_warning.base
    | Goal_complete -> theme.text_feedback_success.base
    | Goal_active -> theme.text_muted
  in
  let content =
    gap_rows ~bg ~width:inner
      [
        paragraph ~fg:theme.text_base ~bg ~width:inner goal.goal_objective;
        I.vcat
          (row ~bg ~width:inner
             (text ~fg:status_color ~bg ~width:inner
                ("◎ " ^ Tui_screens.goal_status_label goal.goal_status))
          :: (match goal.goal_reason with
              | Some reason ->
                  [ paragraph ~fg:theme.text_muted ~bg ~width:inner reason ]
              | None -> []));
      ]
  in
  let body =
    scroll_image ~bg ~width:inner
      ~view_height:
        (min
           (Tui_screens.goal_max_height ~terminal_height:height)
           (I.height content))
      ~offset content
  in
  let actions = Tui_screens.goal_actions goal.goal_status in
  let footer =
    footer_band_image ~theme ~box_width:bw ~primary:actions ()
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Medium ~centered:false ~title:Tui_screens.goal_title
    ~body ~footer ~legacy_footer:([], actions) ()

(* DialogExecute: xlarge centered, bold execute + status
   (error feedback when failed) header gap 2, DialogBleed
   raised.high scrollbox height min(max(3, floor(h*0.7)-6),
   content+5) with Code/Output sections (bold muted headings,
   guttered line numbers), footerGap 0; new-designs primary
   copy code c / copy output o, legacy secondary scroll ↑/↓ +
   copy actions + back esc. Syntax highlighting is the
   markdown/syntax token layer; the cell model keeps base text
   with the gutter. *)
let execute_image ?base ?(new_designs = true) ~theme ~width ~height
    ?(offset = 0) ~copied (view : Tui_screens.execute_view) =
  let band = theme.Tui_theme.background_raised_high in
  let bw = box_width ~width Tui_dialog.Xlarge in
  let inner = max 0 (bw - (2 * inset)) in
  let line_count text =
    match text with
    | None -> 0
    | Some text -> List.length (String.split_on_char '\n' text)
  in
  let digits =
    String.length
      (string_of_int
         (max 1
            (max (line_count view.execute_code)
               (line_count view.execute_output))))
  in
  let guttered body =
    let code_width = max 1 (inner - digits - 1) in
    body |> String.split_on_char '\n'
    |> List.concat_map (fun line ->
           let wrapped = hard_wrap ~width:code_width line in
           List.mapi
             (fun i chunk -> (if i = 0 then line else ""), chunk)
             wrapped
           |> List.mapi (fun i (_, chunk) -> (i, chunk)))
    |> List.mapi (fun _ (i, chunk) -> (i, chunk))
    |> fun rows ->
    let numbered =
      let counter = ref 0 in
      List.map
        (fun (i, chunk) ->
          if i = 0 then incr counter;
          ( (if i = 0 then string_of_int !counter else ""),
            chunk ))
        rows
    in
    numbered
    |> List.map (fun (number, chunk) ->
           I.hcat
             [
               text ~fg:theme.text_muted ~bg:band ~width:digits
                 (number
                 ^ String.make (max 0 (digits - String.length number)) ' ');
               fill ~width:1 ~height:1 band;
               text ~fg:theme.text_base ~bg:band
                 ~width:(Tui.text_width chunk) chunk;
             ]
           |> row ~bg:band ~width:inner)
    |> I.vcat
  in
  let section heading content =
    I.vcat
      [
        row ~bg:band ~width:inner
          (text ~fg:theme.text_muted ~bg:band ~bold:true ~width:inner
             heading);
        content;
      ]
  in
  let code_section =
    section "Code"
      (match view.execute_code with
       | Some code when code <> "" -> guttered code
       | _ ->
           row ~bg:band ~width:inner
             (text ~fg:theme.text_muted ~bg:band ~width:inner
                "Waiting for code…"))
  in
  let output_section =
    section "Output"
      (match view.execute_output with
       | Some output when output <> "" ->
           if view.execute_failed then
             output |> String.split_on_char '\n'
             |> List.map
                  (paragraph ~fg:theme.text_feedback_error.base ~bg:band
                     ~width:inner)
             |> I.vcat
           else guttered output
       | _ ->
           row ~bg:band ~width:inner
             (text ~fg:theme.text_muted ~bg:band ~width:inner
                (if view.execute_completed then "No output"
                 else "Waiting for output…")))
  in
  let content =
    I.vcat
      [
        fill ~width:bw ~height:1 band;
        I.hcat
          [
            fill ~width:inset
              ~height:(I.height code_section + 1 + I.height output_section)
              band;
            exact ~bg:band ~width:inner
              ~height:(I.height code_section + 1 + I.height output_section)
              (gap_rows ~bg:band ~width:inner
                 [ code_section; output_section ]);
            fill ~width:inset
              ~height:(I.height code_section + 1 + I.height output_section)
              band;
          ];
        fill ~width:bw ~height:1 band;
      ]
  in
  let body =
    scroll_image ~bg:band ~width:bw
      ~view_height:
        (min
           (Tui_screens.execute_max_height ~terminal_height:height)
           (I.height content))
      ~offset content
  in
  let copy_action kind =
    let title, key = Tui_screens.execute_copy_action ~copied kind in
    footer_action
      ?color:
        (if copied = Some kind then Some theme.text_feedback_success.base
         else None)
      title key
  in
  let copies =
    [
      copy_action Tui_screens.Execute_copy_code;
      copy_action Tui_screens.Execute_copy_output;
    ]
  in
  let footer =
    footer_band_actions_image ~theme ~box_width:bw ~primary:copies ()
  in
  let legacy_footer_image =
    legacy_footer_actions_image ~theme ~width:inner ~terminal_width:width
      ~secondary:
        (footer_action "scroll" "↑/↓" :: copies
        @ [ footer_action "back" "esc" ])
      ()
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Xlarge ~centered:true
    ~title:Tui_screens.execute_title ~title_bold:true ~header_gap:2
    ~header_extra:
      ( view.execute_status,
        if view.execute_failed then theme.text_feedback_error.base
        else theme.text_muted )
    ~bleed_body:true ~footer_gap:0 ~body ~footer
    ~legacy_footer_custom:legacy_footer_image ()

(* DialogAlert: muted message; new-designs primary ok enter,
   legacy right-aligned ok button padding 3. *)
let alert_image ?base ?(new_designs = true) ~theme ~width ~height ~title
    ~message () =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let body = paragraph ~fg:theme.text_muted ~bg ~width:inner message in
  let footer =
    footer_band_image ~theme ~box_width:bw ~primary:[ ("ok", "enter") ] ()
  in
  let legacy_footer_image =
    legacy_buttons_row ~theme ~width:inner ~gap:0
      [ legacy_button ~theme ~padding:3 ~active:true "ok" ]
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Medium ~centered:false ~title ~body ~footer
    ~legacy_footer_custom:legacy_footer_image ()

(* DialogExportOptions: new-designs is the value list (Format /
   Location / Options rows, copy c + save to file enter);
   legacy is the radio/checkbox form with right-aligned
   Copy/Export buttons padding 4 gap 1, the focused one on the
   focused background, the other on action.primary.base. *)
let export_options_image ?base ?(new_designs = true) ~theme ~width ~height
    (options : Tui_screens.export_options) =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  if new_designs then begin
    let include_label value = if value then "include" else "exclude" in
    let rows =
      [
        ("Format", None,
         match options.export_format with
         | Export_markdown -> "markdown"
         | Export_json -> "json");
        ("Location", None,
         match options.export_location with
         | Export_project -> "project"
         | Export_temp -> "temp");
      ]
      @ (match options.export_format with
         | Export_markdown ->
             [
               ("Thinking", Some "Options", include_label options.export_thinking);
               ("Tools", Some "Options", include_label options.export_tools);
             ]
         | Export_json ->
             [
               ( "Sanitize",
                 Some "Options",
                 if options.export_sanitize then "on" else "off" );
             ])
    in
    let body =
      rows
      |> List.mapi (fun i (title, category, value) ->
             let category_row =
               match category with
               | Some category
                 when i = 0
                      || (match List.nth_opt rows (i - 1) with
                          | Some (_, previous, _) -> previous <> Some category
                          | None -> true) ->
                   [
                     row ~bg ~width:inner
                       (text ~fg:theme.text_muted ~bg ~bold:true ~width:inner
                          category);
                   ]
               | _ -> []
             in
             let value_img =
               I.hcat
                 [
                   text ~fg:theme.text_muted ~bg ~width:2 "‹ ";
                   text ~fg:theme.text_base ~bg
                     ~width:(Tui.text_width value) value;
                   text ~fg:theme.text_muted ~bg ~width:2 " ›";
                 ]
             in
             category_row
             @ [
                 row ~bg ~width:inner
                   (I.hcat
                      [
                        text ~fg:theme.text_base ~bg
                          ~width:(Tui.text_width title) title;
                        fill
                          ~width:
                            (max 0
                               (inner - Tui.text_width title
                               - I.width value_img))
                          ~height:1 bg;
                        value_img;
                      ]);
               ])
      |> List.concat |> I.vcat
    in
    let footer =
      footer_band_image ~theme ~box_width:bw
        ~primary:[ ("copy", "c"); ("save to file", "enter") ] ()
    in
    dialog_image ?base ~new_designs ~theme ~width ~height
      ~size:Tui_dialog.Medium ~centered:false
      ~title:Tui_screens.export_title ~body ~footer ()
  end
  else begin
    let mark_color active checked =
      if active then theme.text_formfield.focused
      else if checked then theme.text_formfield.selected
      else theme.text_muted
    in
    let label_color active =
      if active then theme.text_formfield.focused
      else theme.text_formfield.base
    in
    let radio format label =
      let active =
        options.export_active
        = (match format with
           | Tui_screens.Export_markdown -> "markdown"
           | Export_json -> "json")
      in
      let checked = options.export_format = format in
      I.hcat
        [
          fill ~width:1 ~height:1 bg;
          text ~fg:(mark_color active checked) ~bg ~width:1
            (if checked then "◉" else "○");
          fill ~width:1 ~height:1 bg;
          text ~fg:(label_color active) ~bg
            ~width:(Tui.text_width label) label;
          fill ~width:1 ~height:1 bg;
        ]
    in
    let check name label checked =
      let active = options.export_active = name in
      row ~bg ~width:inner
        (I.hcat
           [
             text ~fg:(mark_color active checked) ~bg ~width:3
               (if checked then "[x]" else "[ ]");
             fill ~width:1 ~height:1 bg;
             text ~fg:(label_color active) ~bg
               ~width:(Tui.text_width label) label;
           ])
    in
    let body =
      gap_rows ~bg ~width:inner
        ([
           row ~bg ~width:inner
             (I.hcat
                [
                  text ~fg:theme.text_base ~bg ~width:10 "Export as:";
                  fill ~width:1 ~height:1 bg;
                  radio Export_markdown "Markdown";
                  fill ~width:1 ~height:1 bg;
                  radio Export_json "JSON";
                ]);
         ]
        @ (match options.export_format with
           | Export_markdown ->
               [
                 check "thinking" "Include thinking" options.export_thinking;
                 check "tools" "Include tools" options.export_tools;
               ]
           | Export_json ->
               [ check "sanitize" "Sanitize sensitive data" options.export_sanitize ]))
    in
    let button name label =
      legacy_button ~theme ~padding:4
        ~active:(options.export_active = name)
        ~inactive_bg:theme.background_action_primary.base
        ~inactive_fg:theme.text_action_primary.base label
    in
    let legacy_footer_image =
      legacy_buttons_row ~theme ~width:inner ~gap:1
        [ button "copy" "Copy"; button "export" "Export" ]
    in
    dialog_image ?base ~new_designs ~theme ~width ~height
      ~size:Tui_dialog.Medium ~centered:false
      ~title:Tui_screens.export_title ~body
      ~legacy_footer_custom:legacy_footer_image ()
  end

(* DialogExportResult: new-designs Saved to <path> (muted,
   underlined in the original) + primary copy path c (copied ✓
   success); legacy plain path + right-aligned Close button
   padding 3. *)
let export_result_image ?base ?(new_designs = true) ~theme ~width ~height
    ~copied ~path () =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let body =
    if new_designs then
      styled_paragraph ~bg ~width:inner
        [ span theme.text_base "Saved to "; span theme.text_muted path ]
    else paragraph ~fg:theme.text_base ~bg ~width:inner path
  in
  let footer =
    footer_band_actions_image ~theme ~box_width:bw
      ~primary:
        [
          (if copied then
             footer_action ~color:theme.text_feedback_success.base "copied"
               "✓"
           else footer_action "copy path" "c");
        ]
      ()
  in
  let legacy_footer_image =
    legacy_buttons_row ~theme ~width:inner ~gap:1
      [ legacy_button ~theme ~padding:3 ~active:true "Close" ]
  in
  dialog_image ?base ~new_designs ~theme ~width ~height
    ~size:Tui_dialog.Medium ~centered:false
    ~title:Tui_screens.export_result_title ~body ~footer
    ~legacy_footer_custom:legacy_footer_image ()

(* Generic info panel (rename / mcp-detail placeholders) through
   the same shell: lines base, footer actions primary. *)
let panel_image ?base ~theme ~width ~height (panel : Tui_dialogs.panel) =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width panel.size in
  let inner = max 0 (bw - (2 * inset)) in
  let body =
    match panel.lines with
    | [] -> blank ~width:inner ~height:0
    | lines ->
        lines
        |> List.map (paragraph ~fg:theme.text_base ~bg ~width:inner)
        |> I.vcat
  in
  let footer =
    match panel.footer_actions with
    | [] -> None
    | actions ->
        Some (footer_band_image ~theme ~box_width:bw ~primary:actions ())
  in
  dialog_image ?base ~theme ~width ~height ~size:panel.size ~centered:false
    ~title:panel.title ~close_label:panel.close_label ~body ?footer ()

(* ---------- ui/dialog-select.tsx ---------- *)

(* Cell-exact DialogSelect: header/search at DIALOG_LIST_INSET,
   DialogBleed list (bar gutter col 0, titles col 4, footers ending
   at box-4), category headers bold muted with paddingTop 1 unless
   first, scrollbox maxHeight floor(h/2)-6 with the selected row
   kept visible, reserved detail area, footer band (bandInset 3 so
   labels keep the list column) or one blank bottom row. Geometry
   comes from Tui_dialog.layout, shared with mouse hit-testing. *)
let select_image ?base ?(new_designs = true) ~theme ~width ~height
    ?footer_hovered (state : Tui_dialog.state) =
  let bg = theme.Tui_theme.dialog_background_base in
  (* legacy: no search-in-title, no reserved detail area *)
  let state =
    if new_designs then state
    else
      {
        state with
        Tui_dialog.search_in_title = false;
        options =
          List.map
            (fun item -> { item with Tui_dialog.detail = None })
            state.options;
      }
  in
  let lay = Tui_dialog.layout ~width ~height state in
  let bw = lay.box_width in
  let list_inset = Tui_dialog.dialog_list_inset in
  let inner = max 0 (bw - (2 * list_inset)) in
  let inset_row img =
    exact ~bg ~width:bw ~height:(I.height img)
      (I.hcat
         [
           fill ~width:list_inset ~height:(I.height img) bg;
           exact ~bg ~width:inner ~height:(I.height img) img;
           fill ~width:list_inset ~height:(I.height img) bg;
         ])
  in
  let search_row placeholder =
    let shown_text =
      if state.filter = "" then placeholder else state.filter
    in
    let fg =
      if state.filter = "" then theme.text_muted
      else theme.text_formfield.base
    in
    let input_bg = theme.background_formfield.focused in
    let input_w = max 0 (inner - 3 - 2) in
    let shown = Tui.truncate input_w shown_text in
    I.hcat
      [
        exact ~bg:input_bg ~width:input_w ~height:1
          (text ~fg ~bg:input_bg ~width:input_w shown);
        fill ~width:2 ~height:1 bg;
        text ~fg:theme.text_muted ~bg ~width:3 "esc";
      ]
  in
  let header =
    if state.search_in_title then
      inset_row (search_row state.title_placeholder)
    else
      let title_row =
        header_image ~new_designs ~theme ~width:inner state.title
      in
      let description =
        match if new_designs then state.description else None with
        | Some text ->
            [ paragraph ~fg:theme.text_muted ~bg ~width:inner text ]
        | None -> []
      in
      inset_row
        (I.vcat
           ([ title_row ] @ description
           @ (if not state.render_filter then []
              else
                [
                  fill ~width:inner ~height:1 bg;
               (* search input below the title, esc stays in header *)
               (let input_bg = theme.background_formfield.focused in
                let shown_text =
                  if state.filter = "" then state.title_placeholder
                  else state.filter
                in
                let fg =
                  if state.filter = "" then theme.text_muted
                  else theme.text_formfield.base
                in
                  exact ~bg:input_bg ~width:inner ~height:1
                    (text ~fg ~bg:input_bg ~width:inner shown_text));
                ])))
  in
  let row_image index (item : Tui_dialog.item) =
    let active = index = state.selected in
    let current =
      item.current
      || (match state.current with
          | Some value -> value = item.value
          | None -> false)
    in
    let row_bg =
      match item.row_bg with
      | Some color -> color
      | None ->
          if active then theme.background_action_primary.focused else bg
    in
    let title_fg =
      match item.row_fg with
      | Some color -> color
      | None ->
          if active then theme.text_action_primary.focused
          else if current && not new_designs then
            theme.text_formfield.selected
          else theme.text_base
    in
    let secondary_fg =
      if active then
        if new_designs then theme.text_action_secondary.focused
        else title_fg
      else theme.text_muted
    in
    let footer =
      if Tui_dialog.footer_visible ~active item then
        Tui_dialog.option_footer state item
      else None
    in
    let footer_text = Option.value footer ~default:"" in
    let footer_fg =
      if active then secondary_fg
      else if item.footer_danger then theme.text_feedback_error.base
      else if item.footer_warning then
        theme.text_feedback_warning.base
      else secondary_fg
    in
    let description = Tui_dialog.option_description state item in
    let title_shown = Tui.truncate 61 item.title in
    let budget =
      bw - list_inset - list_inset
      - (if footer_text = "" then 0 else Tui.text_width footer_text + 1)
    in
    let title_shown = Tui.truncate (max 0 budget) title_shown in
    let description_shown =
      match description with
      | None -> ""
      | Some text ->
          let rest = budget - Tui.text_width title_shown - 1 in
          if rest <= 0 then "" else " " ^ Tui.truncate rest text
    in
    let used =
      list_inset + Tui.text_width title_shown
      + Tui.text_width description_shown
    in
    let gap =
      max 0 (bw - list_inset - Tui.text_width footer_text - used)
    in
    let marker, marker_fg =
      match item.gutter with
      | Some glyph ->
          ( glyph,
            if current && not active then theme.text_formfield.selected
            else if active then title_fg
            else theme.text_feedback_success.base )
      | None ->
          if current then
            ( (if new_designs then "▪" else "●"),
              if new_designs then theme.text_formfield.selected
              else title_fg )
          else (" ", title_fg)
    in
    exact ~bg:row_bg ~width:bw ~height:1
      (I.hcat
         [
           text
             ~fg:
               (match item.row_bg with
                | Some color -> color
                | None -> theme.text_formfield.focused)
             ~bg:row_bg ~width:1
             (if active && new_designs then "┃" else " ");
           fill ~width:1 ~height:1 row_bg;
           text ~fg:marker_fg ~bg:row_bg ~width:1 marker;
           fill ~width:1 ~height:1 row_bg;
           text ~fg:title_fg ~bg:row_bg
             ~bold:(active && not new_designs)
             ~width:(Tui.text_width title_shown) title_shown;
           text ~fg:secondary_fg ~bg:row_bg
             ~width:(Tui.text_width description_shown) description_shown;
           fill ~width:gap ~height:1 row_bg;
           text ~fg:footer_fg ~bg:row_bg
             ~width:(Tui.text_width footer_text) footer_text;
         ])
  in
  let entry_images =
    Tui_dialog.entries state
    |> List.concat_map (function
         | Tui_dialog.Category (title, first) ->
             (if first then [] else [ fill ~width:bw ~height:1 bg ])
             @ [
                 exact ~bg ~width:bw ~height:1
                   (I.hcat
                      [
                        fill
                          ~width:(list_inset - if new_designs then 0 else 1)
                          ~height:1 bg;
                        text
                          ~fg:
                            (if new_designs then theme.text_muted
                             else
                               Tui_theme.hue_get theme.hue.accent 200)
                          ~bg ~bold:true
                          ~width:(max 0 (bw - list_inset)) title;
                      ]);
               ]
         | Tui_dialog.Option_row (index, item) -> [ row_image index item ]
         | Tui_dialog.Detail_line detail ->
             [
               exact ~bg ~width:bw ~height:1
                 (I.hcat
                    [
                      fill ~width:list_inset ~height:1 bg;
                      text ~fg:theme.text_muted ~bg ~width:inner detail;
                    ]);
             ])
  in
  let list =
    if state.hide_list then fill ~width:bw ~height:0 bg
    else if entry_images = [] then
      let message =
        Tui_dialog.empty_message state
      in
      inset_row
        (paragraph
           ~fg:
             (if state.empty_error then theme.text_feedback_error.base
              else theme.text_muted)
           ~bg ~width:inner message)
    else
      let window =
        entry_images
        |> List.filteri (fun i _ ->
               i >= lay.scroll_offset
               && i < lay.scroll_offset + lay.list_height)
      in
      exact ~bg ~width:bw ~height:lay.list_height (I.vcat window)
  in
  let detail =
    if lay.detail_height = 0 then []
    else
      let text =
        Option.value (Tui_dialog.detail_text state) ~default:" "
      in
      [
        fill ~width:bw ~height:1 bg;
        inset_row
          (paragraph ~fg:theme.dialog_footer_text_muted ~bg ~width:inner
             text);
      ]
  in
  let tail =
    match (state.buttons, state.footer_text, state.footer_actions) with
    | _ :: _, _, _ ->
        (* DialogButtons: right-aligned, active highlighted,
           paddingLeft/Right 1 per button *)
        let rendered =
          state.buttons
          |> List.mapi (fun index label ->
                 let active = index = state.selected in
                 let button_bg =
                   if active then theme.background_action_primary.focused
                   else bg
                 in
                 text
                   ~fg:
                     (if active then theme.text_action_primary.focused
                      else theme.text_muted)
                   ~bg:button_bg
                   ~width:(Tui.text_width label + 2)
                   (" " ^ label ^ " "))
        in
        let total =
          List.fold_left
            (fun acc label -> acc + Tui.text_width label + 2)
            0 state.buttons
        in
        [
          fill ~width:bw ~height:1 bg;
          exact ~bg ~width:bw ~height:1
            (I.hcat
               [
                 fill
                   ~width:(max 0 (bw - list_inset - total))
                   ~height:1 bg;
                 I.hcat rendered;
                 fill ~width:list_inset ~height:1 bg;
               ]);
          fill ~width:bw ~height:1 bg;
        ]
    | [], Some footer, [] ->
        [
          fill ~width:bw ~height:1 bg;
          inset_row (paragraph ~fg:theme.text_muted ~bg ~width:inner footer);
          fill ~width:bw ~height:1 bg;
        ]
    | _, _, [] -> [ fill ~width:bw ~height:1 bg ]
    | _, _, actions ->
        (* DialogFooter cells: secondary left / primary right,
           narrow secondary column, new-designs band + hover pad,
           legacy plain. Same geometry as footer_action_at. *)
        let band =
          if new_designs then theme.dialog_background_raised_high else bg
        in
        let cells =
          Tui_dialog.footer_cells ~new_designs ~inset:1 ~box_width:bw
            ~width ~secondary:state.footer_secondary actions
        in
        let rows =
          List.fold_left (fun acc (_, row, _, _) -> max acc (row + 1)) 1 cells
        in
        let pad = if new_designs then 1 else 0 in
        let render_row row =
          let row_cells =
            cells
            |> List.filter (fun (_, r, _, _) -> r = row)
            |> List.sort (fun (_, _, a, _) (_, _, b, _) -> compare a b)
          in
          let segments, _ =
            List.fold_left
              (fun (segments, cursor) (index, _, cx, w) ->
                let title, key = List.nth actions index in
                let cell_bg =
                  if new_designs && footer_hovered = Some index then
                    theme.dialog_action_hovered
                  else band
                in
                let gap = max 0 (cx - cursor) in
                let label =
                  I.hcat
                    [
                      fill ~width:pad ~height:1 cell_bg;
                      text ~fg:theme.text_base ~bg:cell_bg
                        ~width:(Tui.text_width title) title;
                      (if key = "" then blank ~width:0 ~height:1
                       else
                         text ~fg:theme.text_muted ~bg:cell_bg
                           ~width:(1 + Tui.text_width key) (" " ^ key));
                      fill ~width:pad ~height:1 cell_bg;
                    ]
                in
                ( segments
                  @ [ fill ~width:gap ~height:1 band; label ],
                  cx + w ))
              ([], 0) row_cells
          in
          exact ~bg:band ~width:bw ~height:1 (I.hcat segments)
        in
        [ fill ~width:bw ~height:1 bg ]
        @ (if new_designs then [ fill ~width:bw ~height:1 band ] else [])
        @ List.init rows render_row
        @ [ fill ~width:bw ~height:1 (if new_designs then band else bg) ]
  in
  let box =
    I.vcat
      ([ fill ~width:bw ~height:1 bg; header; fill ~width:bw ~height:1 bg; list ]
      @ detail @ tail)
  in
  let base =
    match base with
    | Some base -> exact ~width ~height base
    | None -> blank ~width ~height
  in
  overlay ~x:lay.box_x ~y:lay.box_y box base

(* ---------- ui/dialog-prompt.tsx (rename) ---------- *)

type prompt_layout = {
  prompt_box_x : int;
  prompt_box_y : int;
  prompt_box_width : int;
  prompt_input_y : int;
  prompt_button_y : int;
  prompt_button_x : int; (* Submit button left edge *)
  prompt_button_width : int;
}

let prompt_layout ~width ~height ?(busy = false) () =
  let bw = box_width ~width Tui_dialog.Medium in
  let box_x = max 0 ((width - bw) / 2) in
  let box_y = int_of_float (Float.ceil (float_of_int height /. 4.0)) in
  let body_height = if busy then 3 else 1 in
  {
    prompt_box_x = box_x;
    prompt_box_y = box_y;
    prompt_box_width = bw;
    prompt_input_y = box_y + 3;
    prompt_button_y = box_y + 3 + body_height + 1;
    prompt_button_x = box_x + bw - inset - 8;
    prompt_button_width = 8;
  }

(* DialogPrompt new-designs: header, textarea height 1 wrapMode
   none (placeholder muted, value formfield.base, busy disabled +
   spinner line), DialogButtons [Submit] active right-aligned.
   Long values scroll horizontally to keep the cursor visible. *)
let prompt_image ?base ?(new_designs = true) ?description ?(hints = [])
    ?(fit = false) ?(size = Tui_dialog.Medium) ~theme ~width ~height
    ?(busy = false) ?(busy_text = "Working…") ~title ~placeholder ~value
    ~cursor () =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width size in
  let inner = max 0 (bw - (2 * inset)) in
  let input =
    if value = "" then
      row ~bg ~width:inner
        (text ~fg:theme.text_muted ~bg ~width:inner placeholder)
    else
      let cursor = max 0 (min cursor (String.length value)) in
      let before = String.sub value 0 cursor in
      let offset =
        max 0 (Tui.text_width before - max 0 (inner - 1))
      in
      let shown =
        (* drop [offset] cells from the front *)
        let rec drop s cells =
          if cells <= 0 || s = "" then s
          else
            let head = Tui.truncate 1 s in
            let head = if head = "" then String.sub s 0 1 else head in
            drop
              (String.sub s (String.length head)
                 (String.length s - String.length head))
              (cells - max 1 (Tui.text_width head))
        in
        Tui.truncate inner (drop value offset)
      in
      row ~bg ~width:inner
        (text
           ~fg:
             (if busy then theme.text_formfield.disabled
              else theme.text_formfield.base)
           ~bg ~width:inner shown)
  in
  let body =
    let main =
      if busy then
        I.vcat
          [
            input;
            fill ~width:inner ~height:1 bg;
            row ~bg ~width:inner
              (text ~fg:theme.text_muted ~bg ~width:inner busy_text);
          ]
      else input
    in
    match description with
    | None -> main
    | Some build ->
        (* description box gap 1 above the textarea *)
        I.vcat [ build ~width:inner; fill ~width:inner ~height:1 bg; main ]
  in
  let buttons =
    buttons_image ~theme ~width:inner ~hints ~active:0 [ "Submit" ]
  in
  (* legacy: DialogFooter submit + extra actions, or
     "processing…" while busy *)
  let legacy_footer =
    if busy then ([ ("processing…", "") ], [])
    else ([ ("submit", "enter") ] @ hints, [])
  in
  dialog_image ?base ~new_designs ~fit ~theme ~width ~height
    ~size:Tui_dialog.Medium ~centered:false ~title ~body ~buttons
    ~legacy_footer ()

let prompt_cursor ~width ~height ~value ~cursor =
  let lay = prompt_layout ~width ~height () in
  let bw = lay.prompt_box_width in
  let inner = max 0 (bw - (2 * inset)) in
  let cursor = max 0 (min cursor (String.length value)) in
  let before = String.sub value 0 cursor in
  let col = min (Tui.text_width before) (max 0 (inner - 1)) in
  (lay.prompt_box_x + inset + col, lay.prompt_input_y)

(* ---------- component/dialog-integration.tsx subviews ---------- *)

(* LinkRows: at most two rows, broken where a URL would wrap. *)
let connect_link_rows_image ~(theme : Tui_theme.t) ~width url =
  let bg = theme.Tui_theme.dialog_background_base in
  Connect.link_rows ~terminal_width:(width + (2 * inset) + 2) url
  |> List.map (fun line ->
         row ~bg ~width
           (text ~fg:theme.markdown.link ~bg ~width line))
  |> I.vcat

let connect_description_image ~(theme : Tui_theme.t) ~width ?instructions ?notice ?url
    ?error ?extra () =
  let bg = theme.Tui_theme.dialog_background_base in
  let parts =
    (match instructions with
     | Some text -> [ paragraph ~fg:theme.text_muted ~bg ~width text ]
     | None -> [])
    @ (match notice with
       | Some text -> [ paragraph ~fg:theme.text_muted ~bg ~width text ]
       | None -> [])
    @ (match url with
       | Some url -> [ connect_link_rows_image ~(theme : Tui_theme.t) ~width url ]
       | None -> [])
    @ (match extra with
       | Some text -> [ paragraph ~fg:theme.text_muted ~bg ~width text ]
       | None -> [])
    @ (match error with
       | Some text ->
           [ paragraph ~fg:theme.text_feedback_error.base ~bg ~width text ]
       | None -> [])
  in
  gap_rows ~bg ~width parts

let connect_oauth_body_image ~(theme : Tui_theme.t) ~width ?url
    ?instructions ?notice ~message () =
  let bg = theme.Tui_theme.dialog_background_base in
  (* OAuthView order: LinkRows, instructions, notice, message *)
  gap_rows ~bg ~width
    ((match url with
      | Some url -> [ connect_link_rows_image ~theme ~width url ]
      | None -> [])
    @ (match instructions with
       | Some text -> [ paragraph ~fg:theme.text_muted ~bg ~width text ]
       | None -> [])
    @ (match notice with
       | Some text -> [ paragraph ~fg:theme.text_muted ~bg ~width text ]
       | None -> [])
    @ [ paragraph ~fg:theme.text_muted ~bg ~width message ])

(* Mouse geometry for OAuthView, sharing the rendered body height:
   footer band content row and primary action spans (copy, open),
   and the link rows at the top of the body. *)
let connect_oauth_geometry ~theme ~width ~height
    ~(attempt : Connect.attempt) ~message =
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let box_x = max 0 ((width - bw) / 2) in
  let body =
    connect_oauth_body_image ~theme ~width:inner ~url:attempt.url
      ~instructions:attempt.instructions ?notice:attempt.notice ~message
      ()
  in
  (* dialog.setFit(true): content = pad+header+gap+body+gap+band(2);
     tight drops pad/gap rows *)
  let content_height = 3 + I.height body + 1 + 2 in
  let tight =
    dialog_tight ~fit:true ~height ~content_height
  in
  let shown_height = if tight then content_height - 3 else content_height in
  let box_y =
    dialog_top ~fit:true ~centered:false ~height
      ~content_height:shown_height ~tight
  in
  let head = if tight then 1 else 3 in
  (* head rows, body, footer gap (dropped when tight), band top *)
  let footer_y = box_y + head + I.height body + (if tight then 1 else 2) in
  let actions =
    [ (Connect.copy_action_title attempt, "c"); ("open link", "enter") ]
  in
  let widths =
    List.map
      (fun (title, key) -> Tui.text_width title + Tui.text_width key + 3)
      actions
  in
  let total =
    List.fold_left ( + ) 0 widths + max 0 (List.length widths - 1)
  in
  let footer_x = box_x + bw - (inset - 1) - total in
  let link_rows =
    List.length (Connect.link_rows ~terminal_width:width attempt.url)
  in
  (box_x, box_y, bw, footer_x, footer_y, widths, box_y + head, link_rows)

let connect_oauth_footer_at ~theme ~width ~height ~attempt ~message ~x ~y =
  let _box_x, _box_y, _bw, footer_x, footer_y, widths, _link_y, _rows =
    connect_oauth_geometry ~theme ~width ~height ~attempt ~message
  in
  if y <> footer_y then None
  else
    let rec go index cursor = function
      | [] -> None
      | w :: rest ->
          if x >= cursor && x < cursor + w then Some index
          else go (index + 1) (cursor + w + 1) rest
    in
    go 0 footer_x widths

let connect_oauth_link_at ~theme ~width ~height ~attempt ~message ~x ~y =
  let box_x, _box_y, bw, _fx, _fy, _widths, link_y, link_rows =
    connect_oauth_geometry ~theme ~width ~height ~attempt ~message
  in
  (* description parts: instructions, notice, then link rows *)
  let inner = max 0 (bw - (2 * inset)) in
  let lines text =
    I.height
      (paragraph ~fg:theme.text_muted
         ~bg:theme.Tui_theme.dialog_background_base ~width:inner text)
  in
  let offset =
    lines attempt.instructions + 1
    + (match attempt.notice with
       | Some notice -> lines notice + 1
       | None -> 0)
  in
  x >= box_x + inset
  && x < box_x + bw - inset
  && y >= link_y + offset
  && y < link_y + offset + link_rows

(* OAuthView: link rows, instructions, notice, waiting message;
   primary copy/open actions in the band, legacy secondary
   open o / copy c. Also the external/starting message view. *)
let connect_oauth_view_image ?base ?(new_designs = true) ~(theme : Tui_theme.t) ~width
    ~height ~title ?url ?instructions ?notice ~message
    ?(copy_title = "copy link") ?(can_copy = false) ?(can_open = false)
    ?footer_hovered () =
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let body =
    connect_oauth_body_image ~theme ~width:inner ?url ?instructions
      ?notice ~message ()
  in
  let primary =
    (if can_copy then [ (copy_title, "c") ] else [])
    @ if can_open then [ ("open link", "enter") ] else []
  in
  let footer =
    match primary with
    | [] -> None
    | _ ->
        Some
          (footer_band_image ~theme ~box_width:bw ~primary
             ?hovered:footer_hovered ())
  in
  let legacy_secondary =
    (if can_open then [ ("open", "o") ] else [])
    @ if can_copy then [ ("copy", "c") ] else []
  in
  let legacy_footer = (legacy_secondary, []) in
  dialog_image ?base ~new_designs ~fit:true ~(theme : Tui_theme.t)
    ~width ~height ~size:Tui_dialog.Medium ~centered:false ~title
    ~body ?footer ~legacy_footer ()

(* CommandView: large, esc close, raised.high bleed output box,
   muted waiting message. *)
let connect_command_view_image ?base ?(new_designs = true) ~(theme : Tui_theme.t) ~width
    ~height ~title ~output ~message () =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Large in
  let raised = theme.Tui_theme.dialog_background_raised_high in
  let output_img =
    let trimmed = String.trim output in
    let lines =
      if trimmed = "" then [ "" ] else String.split_on_char '\n' trimmed
    in
    let inner = max 0 (bw - (2 * inset)) in
    I.vcat
      ([ fill ~width:bw ~height:1 raised ]
      @ List.map
          (fun line ->
            exact ~bg:raised ~width:bw ~height:1
              (I.hcat
                 [
                   fill ~width:inset ~height:1 raised;
                   text ~fg:theme.text_base ~bg:raised ~width:inner line;
                   fill ~width:inset ~height:1 raised;
                 ]))
          lines
      @ [ fill ~width:bw ~height:1 raised ])
  in
  let inner = max 0 (bw - (2 * inset)) in
  let body =
    I.vcat
      [
        output_img;
        fill ~width:bw ~height:1 bg;
        exact ~bg ~width:bw ~height:1
          (I.hcat
             [
               fill ~width:inset ~height:1 bg;
               paragraph ~fg:theme.text_muted ~bg ~width:inner message
               |> exact ~bg ~width:inner ~height:1;
               fill ~width:inset ~height:1 bg;
             ]);
      ]
  in
  dialog_image ?base ~new_designs ~(theme : Tui_theme.t) ~width ~height
    ~size:Tui_dialog.Large ~centered:false ~title
    ~close_label:"esc close" ~bleed_body:true ~body ()

(* KeyMethod DialogPrompt: API key placeholder, error description. *)
let connect_key_image ?base ?(new_designs = true) ~(theme : Tui_theme.t) ~width ~height
    ~title ?error ~value ~cursor () =
  let description =
    match error with
    | None -> None
    | Some error ->
        Some
          (fun ~width ->
            paragraph ~fg:theme.text_feedback_error.base
              ~bg:theme.Tui_theme.dialog_background_base ~width error)
  in
  prompt_image ?base ~new_designs ?description ~(theme : Tui_theme.t) ~width ~height
    ~title ~placeholder:Connect.key_placeholder ~value ~cursor ()

(* OAuthCode DialogPrompt: instructions/notice/link/error above
   the authorization-code input. *)
let connect_oauth_code_image ?base ?(new_designs = true) ~(theme : Tui_theme.t) ~width
    ~height ~title ~(attempt : Connect.attempt) ?error ~value ~cursor () =
  prompt_image ?base ~new_designs ~fit:true ~(theme : Tui_theme.t)
    ~width ~height ~title ~placeholder:Connect.code_placeholder
    ~value ~cursor
    ~description:(fun ~width ->
      connect_description_image ~(theme : Tui_theme.t) ~width
        ~instructions:attempt.instructions ?notice:attempt.notice
        ~url:attempt.url ?error ())
    ()

(* OAuthAuto paste DialogPrompt: copy-link hint action, waiting
   text, error. *)
let connect_oauth_paste_image ?base ?(new_designs = true) ~(theme : Tui_theme.t) ~width
    ~height ~title ~(attempt : Connect.attempt) ?error ~value ~cursor () =
  prompt_image ?base ~new_designs ~fit:true ~(theme : Tui_theme.t)
    ~width ~height ~title ~placeholder:Connect.paste_placeholder
    ~value ~cursor
    ~hints:[ ("copy link", Connect.copy_key) ]
    ~description:(fun ~width ->
      connect_description_image ~(theme : Tui_theme.t) ~width
        ~instructions:attempt.instructions ?notice:attempt.notice
        ~url:attempt.url ~extra:Connect.paste_waiting_text ?error ())
    ()

(* Rename account DialogPrompt. *)
let connect_rename_image ?base ?(new_designs = true) ~(theme : Tui_theme.t) ~width
    ~height ~value ~cursor () =
  prompt_image ?base ~new_designs ~(theme : Tui_theme.t) ~width ~height
    ~title:Connect.rename_title ~placeholder:Connect.rename_placeholder
    ~value ~cursor ()

(* Form field views (formAnswer): boolean/string options and
   multiselect/external are DialogSelects; text is DialogPrompt
   with description/error. *)
let connect_form_select_image ?base ?(new_designs = true) ~(theme : Tui_theme.t) ~width
    ~height ?footer_hovered (state : Tui_dialog.state) =
  select_image ?base ~new_designs ~(theme : Tui_theme.t) ~width ~height ?footer_hovered
    state

let connect_form_text_image ?base ?(new_designs = true) ~(theme : Tui_theme.t) ~width
    ~height ~title ?placeholder ?description ?error ~value ~cursor () =
  let description =
    match (description, error) with
    | None, None -> None
    | _ ->
        Some
          (fun ~width ->
            connect_description_image ~(theme : Tui_theme.t) ~width
              ?instructions:description ?error ())
  in
  prompt_image ?base ~new_designs ?description ~(theme : Tui_theme.t) ~width ~height
    ~title ~placeholder:(Option.value placeholder ~default:"Enter text")
    ~value ~cursor ()

(* StringChoiceField: numbered rows (formfield focused/base),
   description indented 3, custom row with inline textarea or
   "Type your own answer", Skip row, error below; footer
   secondary select/confirm/cancel or submit/back while editing.
   Scrollbox height min(count+descriptions, max(3, h/2-6)). *)
let connect_string_choice_image ?base ?(new_designs = true) ~(theme : Tui_theme.t) ~width
    ~height ~title ?description ~rows ~selected ~editing ~value:custom_text ?placeholder
    ~required ?error () =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let fg index =
    if selected = index then theme.text_formfield.focused
    else theme.text_formfield.base
  in
  let row_lines =
    List.mapi
      (fun index (label, row_description) ->
        I.vcat
          (row ~bg ~width:inner
             (text ~fg:(fg index) ~bg ~width:inner
                (Printf.sprintf "%d. %s" (index + 1) label))
           ::
           (match row_description with
            | Some text ->
                [
                  exact ~bg ~width:inner
                    ~height:
                      (I.height
                         (paragraph ~fg:theme.text_muted ~bg
                            ~width:(max 1 (inner - 3)) text))
                    (I.hcat
                       [
                         fill ~width:3
                           ~height:
                             (I.height
                                (paragraph ~fg:theme.text_muted ~bg
                                   ~width:(max 1 (inner - 3)) text))
                           bg;
                         paragraph ~fg:theme.text_muted ~bg
                           ~width:(max 1 (inner - 3)) text;
                       ]);
                ]
            | None -> [])))
      rows
  in
  let custom_index = List.length rows in
  let custom_row =
    let prefix = Printf.sprintf "%d. " (custom_index + 1) in
    let shown =
      if editing then
        if custom_text = "" then
          Option.value placeholder ~default:Connect.type_your_own_title
        else custom_text
      else if custom_text = "" then Connect.type_your_own_title
      else custom_text
    in
    let shown_fg =
      if editing && custom_text = "" then theme.text_muted else fg custom_index
    in
    row ~bg ~width:inner
      (I.hcat
         [
           text ~fg:(fg custom_index) ~bg
             ~width:(Tui.text_width prefix) prefix;
           text ~fg:shown_fg ~bg
             ~width:(max 0 (inner - Tui.text_width prefix)) shown;
         ])
  in
  let skip_row =
    if required then []
    else
      [
        row ~bg ~width:inner
          (text ~fg:(fg (custom_index + 1)) ~bg ~width:inner
             (Printf.sprintf "%d. %s" (custom_index + 2)
                Connect.skip_title));
      ]
  in
  let count = List.length rows + if required then 1 else 2 in
  let described =
    List.length (List.filter (fun (_, d) -> d <> None) rows)
  in
  let list_height =
    min (count + described + max 0 (count - 1)) (max 3 (height / 2 - 6))
  in
  let entries =
    row_lines
    |> List.mapi (fun i img ->
           if i = 0 then img
           else I.vcat [ fill ~width:inner ~height:1 bg; img ])
    |> fun imgs -> imgs @ [ custom_row ] @ skip_row
  in
  let list =
    exact ~bg ~width:inner ~height:list_height (I.vcat entries)
  in
  let body =
    gap_rows ~bg ~width:inner
      ((match description with
        | Some text -> [ paragraph ~fg:theme.text_muted ~bg ~width:inner text ]
        | None -> [])
      @ [ list ]
      @
      match error with
      | Some text ->
          [ paragraph ~fg:theme.text_feedback_error.base ~bg ~width:inner text ]
      | None -> [])
  in
  let secondary =
    if editing then [ ("submit", "enter"); ("back", "esc") ]
    else [ ("select", "↑/↓"); ("confirm", "enter"); ("cancel", "esc") ]
  in
  let footer =
    Some (footer_band_image ~theme ~box_width:bw ~secondary ())
  in
  dialog_image ?base ~new_designs ~(theme : Tui_theme.t) ~width ~height
    ~size:Tui_dialog.Medium ~centered:false ~title ~body ?footer
    ~legacy_footer:(secondary, []) ()

(* ---------- component/usage.tsx structured ---------- *)

let usage_view_image ?base ~theme ~width ~height ?footer_hovered view =
  match view with
  | Tui_dialogs.Usage_limits_view { description; rows } ->
      select_image ?base ~theme ~width ~height ?footer_hovered
        (Tui_dialogs.usage_dialog ~theme ~description rows)
  | Tui_dialogs.Usage_loading_view ->
      usage_image ?base ~theme ~width ~height [ Tui_dialogs.usage_loading ]
  | Tui_dialogs.Usage_signed_out_view ->
      usage_image ?base ~theme ~width ~height
        [ Tui_dialogs.usage_signed_out_text ]
  | Tui_dialogs.Usage_lines_view lines ->
      usage_image ?base ~theme ~width ~height lines

(* DialogUsageModel: "Usage › name" header, bold remaining (error
   when short), resets muted, Limits list with the binding limit
   marked • in warning/error, scope muted paddingLeft 2. *)
let usage_model_image ?base ~theme ~width ~height
    (detail : Tui_dialogs.usage_model_detail) =
  let bg = theme.Tui_theme.dialog_background_base in
  let bw = box_width ~width Tui_dialog.Medium in
  let inner = max 0 (bw - (2 * inset)) in
  let body =
    match detail.left with
    | None ->
        paragraph ~fg:theme.text_muted ~bg ~width:inner
          (Tui_dialogs.usage_no_limits detail.model_name)
    | Some left ->
        let head =
          I.vcat
            ([
               row ~bg ~width:inner
                 (text
                    ~fg:
                      (if detail.short then
                         theme.text_feedback_error.base
                       else theme.text_base)
                    ~bg ~bold:true ~width:inner (left ^ " remaining"));
             ]
            @ (match detail.resets with
               | Some resets ->
                   [
                     row ~bg ~width:inner
                       (text ~fg:theme.text_muted ~bg ~width:inner
                          ("Resets " ^ resets));
                   ]
               | None -> []))
        in
        let limits =
          detail.limits
          |> List.mapi (fun index (spent, budget, scope) ->
                 let marker_fg =
                   if index > 0 then theme.text_muted
                   else if detail.reached then
                     theme.text_feedback_error.base
                   else theme.text_feedback_warning.base
                 in
                 I.vcat
                   [
                     exact ~bg ~width:inner ~height:1
                       (I.hcat
                          [
                            text ~fg:marker_fg ~bg ~width:2
                              ((if index = 0 then "•" else "-") ^ " ");
                            text ~fg:theme.text_base ~bg
                              ~width:(max 0 (inner - 2))
                              (spent ^ " used of " ^ budget);
                          ]);
                     exact ~bg ~width:inner
                       ~height:
                         (I.height
                            (paragraph ~fg:theme.text_muted ~bg
                               ~width:(max 1 (inner - 2)) scope))
                       (I.hcat
                          [
                            fill ~width:2
                              ~height:
                                (I.height
                                   (paragraph ~fg:theme.text_muted ~bg
                                      ~width:(max 1 (inner - 2)) scope))
                              bg;
                            paragraph ~fg:theme.text_muted ~bg
                              ~width:(max 1 (inner - 2)) scope;
                          ]);
                   ])
          |> I.vcat
        in
        gap_rows ~bg ~width:inner
          [
            head;
            I.vcat
              [
                row ~bg ~width:inner
                  (text ~fg:theme.text_muted ~bg ~width:inner "Limits");
                limits;
              ];
          ]
  in
  dialog_image ?base ~theme ~width ~height ~size:Tui_dialog.Medium
    ~centered:false ~title:detail.model_name ~title_prefix:"Usage › "
    ~body ()

(* Toast box geometry for mouse hover/click (top=1 right=2). *)
let toast_box ~theme ~width state =
  match toast_image ~theme ~width state with
  | None -> None
  | Some img ->
      Some (max 0 (width - 2 - I.width img), 1, I.width img, I.height img)
