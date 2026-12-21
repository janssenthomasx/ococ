(* Stub Notty: observable grid model of the notty surface
   Tui_notty uses (A/I/Cap/Render/Unescape). Images are cell
   grids (text + attr + wide-continuation + void); Render emits
   one absolute SGR sequence per attr run and a trailing
   SGR-reset + ESC[K per row, mirroring the shape Tui_notty's
   strip_erase / row_cells / dedup_sgr parse. Unescape is a
   legacy terminal input decoder (plain/ctrl/meta keys, CSI,
   SS3, X10 + SGR mouse, bracketed paste). Widths follow
   Tui_util.cp_width per code point; zero-width code points
   attach to the previous cell. *)

module A = struct
  type color = int (* packed 0xRRGGBB *)

  let rgb_888 ~r ~g ~b =
    if r < 0 || r > 255 || g < 0 || g > 255 || b < 0 || b > 255 then
      invalid_arg "Notty.A.rgb_888: channel out of range"
    else (r lsl 16) lor (g lsl 8) lor b

  let color_rgb c = ((c lsr 16) land 255, (c lsr 8) land 255, c land 255)

  type style = int

  let bold = 1
  let italic = 2
  let underline = 4
  let blink = 8
  let reverse = 16

  type attr = { fg : color option; bg : color option; styles : int }

  let empty = { fg = None; bg = None; styles = 0 }
  let fg c = { empty with fg = Some c }
  let bg c = { empty with bg = Some c }
  let st s = { empty with styles = s }

  let ( ++ ) a b =
    {
      fg = (match b.fg with Some _ -> b.fg | None -> a.fg);
      bg = (match b.bg with Some _ -> b.bg | None -> a.bg);
      styles = a.styles lor b.styles;
    }

  let sgr_of_attr attr =
    let params = ref [ "0" ] in
    let add s = params := !params @ [ s ] in
    if attr.styles land bold <> 0 then add "1";
    if attr.styles land italic <> 0 then add "3";
    if attr.styles land underline <> 0 then add "4";
    if attr.styles land blink <> 0 then add "5";
    if attr.styles land reverse <> 0 then add "7";
    (match attr.fg with
     | Some c ->
         let r, g, b = color_rgb c in
         add (Printf.sprintf "38;2;%d;%d;%d" r g b)
     | None -> ());
    (match attr.bg with
     | Some c ->
         let r, g, b = color_rgb c in
         add (Printf.sprintf "48;2;%d;%d;%d" r g b)
     | None -> ());
    "\027[" ^ String.concat ";" !params ^ "m"

  let dump_attr attr =
    let show_color = function
      | None -> "-"
      | Some c ->
          let r, g, b = color_rgb c in
          Printf.sprintf "%d,%d,%d" r g b
    in
    Printf.sprintf "fg=%s bg=%s st=%d" (show_color attr.fg)
      (show_color attr.bg) attr.styles
end

module I = struct
  type cell = { text : string; attr : A.attr; cont : bool; void : bool }

  type t = { w : int; h : int; cells : cell array }

  let void_cell = { text = " "; attr = A.empty; cont = false; void = true }
  let empty = { w = 0; h = 0; cells = [||] }

  let void w h =
    let w = max 0 w and h = max 0 h in
    { w; h; cells = Array.make (w * h) void_cell }
  let width img = img.w
  let height img = img.h

  let cell_at img x y =
    if x < 0 || y < 0 || x >= img.w || y >= img.h then void_cell
    else img.cells.((y * img.w) + x)

  (* strict decode mirroring Tui_util.decode, for validation *)
  let decode s i =
    let n = String.length s in
    let byte j = Char.code s.[j] in
    let cont j = j < n && byte j >= 0x80 && byte j < 0xC0 in
    let c = byte i in
    if c < 0x80 then (c, 1)
    else if c >= 0xC2 && c < 0xE0 && cont (i + 1) then
      (((c land 0x1F) lsl 6) lor (byte (i + 1) land 0x3F), 2)
    else if
      c >= 0xE0 && c < 0xF0 && i + 2 < n && cont (i + 1) && cont (i + 2)
      && (match c with
         | 0xE0 -> byte (i + 1) >= 0xA0
         | 0xED -> byte (i + 1) < 0xA0
         | _ -> true)
    then
      ( ((c land 0x0F) lsl 12)
        lor ((byte (i + 1) land 0x3F) lsl 6)
        lor (byte (i + 2) land 0x3F),
        3 )
    else if
      c >= 0xF0 && c <= 0xF4 && i + 3 < n && cont (i + 1) && cont (i + 2)
      && cont (i + 3)
      && (match c with
         | 0xF0 -> byte (i + 1) >= 0x90
         | 0xF4 -> byte (i + 1) < 0x90
         | _ -> true)
    then
      ( ((c land 0x07) lsl 18)
        lor ((byte (i + 1) land 0x3F) lsl 12)
        lor ((byte (i + 2) land 0x3F) lsl 6)
        lor (byte (i + 3) land 0x3F),
        4 )
    else (0xFFFD, 1)

  let string attr s =
    let n = String.length s in
    let cells = ref [] in
    let rec go i =
      if i < n then begin
        let cp, step = decode s i in
        if cp = 0xFFFD && step = 1 && Char.code s.[i] >= 0x80 then
          invalid_arg "Notty.I.string: malformed UTF-8";
        if cp < 0x20 || (cp >= 0x7F && cp < 0xA0) then
          invalid_arg "Notty.I.string: control character";
        let text = String.sub s i step in
        let w = Tui_util.cp_width cp in
        if w = 0 then begin
          match !cells with
          | prev :: rest when not prev.cont ->
              cells := { prev with text = prev.text ^ text } :: rest
          | _ ->
              cells :=
                { text; attr; cont = false; void = false } :: !cells
        end
        else if w = 2 then begin
          cells :=
            { text = ""; attr; cont = true; void = false }
            :: { text; attr; cont = false; void = false }
            :: !cells
        end
        else
          cells := { text; attr; cont = false; void = false } :: !cells;
        go (i + step)
      end
    in
    go 0;
    let cells = Array.of_list (List.rev !cells) in
    { w = Array.length cells; h = 1; cells }

  let char attr c w h =
    if w <= 0 || h <= 0 then empty
    else
      let cell =
        { text = String.make 1 c; attr; cont = false; void = false }
      in
      { w; h; cells = Array.make (w * h) cell }

  let ( <|> ) a b =
    let w = a.w + b.w in
    let h = max a.h b.h in
    if w = 0 || h = 0 then { w; h; cells = [||] }
    else
      let cells =
        Array.init (w * h) (fun idx ->
            let x = idx mod w and y = idx / w in
            if x < a.w then cell_at a x y else cell_at b (x - a.w) y)
      in
      { w; h; cells }

  let ( <-> ) a b =
    let w = max a.w b.w in
    let h = a.h + b.h in
    if w = 0 || h = 0 then { w; h; cells = [||] }
    else
      let cells =
        Array.init (w * h) (fun idx ->
            let x = idx mod w and y = idx / w in
            if y < a.h then cell_at a x y else cell_at b x (y - a.h))
      in
      { w; h; cells }

  let hcat images = List.fold_left ( <|> ) empty images
  let vcat images = List.fold_left ( <-> ) empty images

  let make w h f =
    let w = max 0 w and h = max 0 h in
    if w = 0 || h = 0 then { w; h; cells = [||] }
    else
      {
        w;
        h;
        cells = Array.init (w * h) (fun idx -> f (idx mod w) (idx / w));
      }

  let hsnap ~align w img =
    let a = match align with `Left -> 0 | `Middle -> 1 | `Right -> 2 in
    let off = (w - img.w) * a / 2 in
    make w img.h (fun x y -> cell_at img (x - off) y)

  let uchar attr u w h =
    let buf = Buffer.create 4 in
    Buffer.add_utf_8_uchar buf u;
    let g = Buffer.contents buf in
    make w h (fun x _ ->
        if x = 0 then { text = g; attr; cont = false; void = false }
        else { text = ""; attr; cont = true; void = false })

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
        let c = cell_at top x y in
        if c.void then cell_at base x y else c)

  let dump img =
    let buf = Buffer.create 256 in
    Printf.bprintf buf "%dx%d" img.w img.h;
    for y = 0 to img.h - 1 do
      Buffer.add_char buf '\n';
      for x = 0 to img.w - 1 do
        let c = cell_at img x y in
        if c.void then Buffer.add_string buf " [void]"
        else if c.cont then Buffer.add_string buf " [cont]"
        else
          Printf.bprintf buf " [%s|%s]" c.text (A.dump_attr c.attr)
      done
    done;
    Buffer.contents buf
end

type image = I.t

module Cap = struct
  type t = Dumb | Ansi

  let dumb = Dumb
  let ansi = Ansi
end

module Render = struct
  let to_buffer buf cap (x0, y0) (w, h) img =
    let w = max 0 w and h = max 0 h in
    for row = 0 to h - 1 do
      if row > 0 then Buffer.add_char buf '\n';
      let y = y0 + row in
      match cap with
      | Cap.Dumb ->
          for x = 0 to w - 1 do
            let c = I.cell_at img (x0 + x) y in
            if not c.I.cont then Buffer.add_string buf c.I.text
          done
      | Cap.Ansi ->
          let current = ref None in
          for x = 0 to w - 1 do
            let c = I.cell_at img (x0 + x) y in
            if not c.I.cont then begin
              (match !current with
               | Some attr when attr = c.I.attr -> ()
               | _ ->
                   Buffer.add_string buf (A.sgr_of_attr c.I.attr);
                   current := Some c.I.attr);
              Buffer.add_string buf c.I.text
            end
          done;
          Buffer.add_string buf "\027[0m\027[K"
    done
end

module Unescape = struct
  type mod_ = [ `Shift | `Meta | `Ctrl ]

  type key =
    [ `ASCII of char
    | `Uchar of Uchar.t
    | `Enter
    | `Tab
    | `Escape
    | `Backspace
    | `Insert
    | `Delete
    | `Home
    | `End
    | `Arrow of [ `Up | `Down | `Left | `Right ]
    | `Page of [ `Up | `Down ]
    | `Function of int ]

  type button = [ `Left | `Middle | `Right | `Scroll of [ `Up | `Down ] ]

  type mouse = [ `Press of button | `Release | `Drag | `Move ]

  type event =
    [ `Key of key * mod_ list
    | `Mouse of mouse * (int * int) * mod_ list
    | `Paste of [ `Start | `End ]
    | `Resize of (int * int)
    | `End ]

  type t = {
    mutable pending : string;
    mutable queue : event list;
    mutable eof : bool;
    mutable paste : bool;
  }

  let create () = { pending = ""; queue = []; eof = false; paste = false }

  let mods_of_wire wire =
    let bits = max 0 (wire - 1) in
    (if bits land 1 <> 0 then [ `Shift ] else [])
    @ (if bits land 2 <> 0 then [ `Meta ] else [])
    @ if bits land 4 <> 0 then [ `Ctrl ] else []

  let mods_of_mouse_bits b =
    (if b land 4 <> 0 then [ `Shift ] else [])
    @ (if b land 8 <> 0 then [ `Meta ] else [])
    @ if b land 16 <> 0 then [ `Ctrl ] else []

  (* parse outcome: NeedMore | Consumed (n, event option) *)
  type outcome = NeedMore | Consumed of int * event option

  let parse_single_byte t s i =
    let n = String.length s in
    let c = Char.code s.[i] in
    if c = 0x0D then Consumed (1, Some (`Key (`ASCII 'M', [ `Ctrl ])))
    else if c = 0x0A then Consumed (1, Some (`Key (`Enter, [])))
    else if c = 0x09 then Consumed (1, Some (`Key (`Tab, [])))
    else if c = 0x08 || c = 0x7F then
      Consumed (1, Some (`Key (`Backspace, [])))
    else if c = 0x00 then
      Consumed (1, Some (`Key (`ASCII '\000', [ `Ctrl ])))
    else if c >= 0x01 && c <= 0x1A then
      Consumed
        (1, Some (`Key (`ASCII (Char.chr (c + 64)), [ `Ctrl ])))
    else if c >= 0x1C && c <= 0x1F then
      Consumed
        (1, Some (`Key (`ASCII (Char.chr (c + 64)), [ `Ctrl ])))
    else if c >= 0x20 && c < 0x7F then
      Consumed (1, Some (`Key (`ASCII (Char.chr c), [])))
    else if c >= 0x80 then begin
      if Tui_util.truncated_tail s i && i + 1 <= n then
        (* could still complete: wait only when the buffer ends
           inside the sequence *)
        let need =
          if c >= 0xC2 && c < 0xE0 then 2
          else if c >= 0xE0 && c < 0xF0 then 3
          else 4
        in
        if i + need > n then NeedMore
        else
          Consumed (1, Some (`Key (`Uchar (Uchar.of_int 0xFFFD), [])))
      else begin
        let cp, step =
          let cp, step = I.decode s i in
          (cp, step)
        in
        if cp = 0xFFFD && step = 1 then
          Consumed (1, Some (`Key (`Uchar (Uchar.of_int 0xFFFD), [])))
        else
          Consumed
            (step, Some (`Key (`Uchar (Uchar.of_int cp), [])))
      end
    end
    else Consumed (1, None)

  let parse_csi t s i meta =
    (* s.[i] = ESC, s.[i+1] = '['; returns outcome with total
       consumed count from i *)
    let n = String.length s in
    let add_meta mods = if meta then `Meta :: mods else mods in
    if i + 2 < n && s.[i + 2] = 'M' then begin
      (* X10 mouse: ESC [ M Cb Cx Cy *)
      if i + 5 >= n then NeedMore
      else begin
        let b = Char.code s.[i + 3] - 32 in
        let x = Char.code s.[i + 4] - 33 in
        let y = Char.code s.[i + 5] - 33 in
        let mods = add_meta (mods_of_mouse_bits b) in
        let event =
          if b land 64 <> 0 then
            `Mouse
              ( `Press (`Scroll (if b land 1 = 0 then `Up else `Down)),
                (x, y),
                mods )
          else if b land 3 = 3 then `Mouse (`Release, (x, y), mods)
          else if b land 32 <> 0 then `Mouse (`Drag, (x, y), mods)
          else
            `Mouse
              ( `Press
                  (match b land 3 with
                   | 0 -> `Left
                   | 1 -> `Middle
                   | _ -> `Right),
                (x, y),
                mods )
        in
        Consumed (6, Some event)
      end
    end
    else begin
      let j = ref (i + 2) in
      while !j < n && not (s.[!j] >= '@' && s.[!j] <= '~') do
        incr j
      done;
      if !j >= n then NeedMore
      else begin
        let final = s.[!j] in
        let body = String.sub s (i + 2) (!j - i - 2) in
        let total = !j - i + 1 in
        let fields =
          String.split_on_char ';' body
          |> List.map (fun f ->
                 if f = "" then 0
                 else Option.value (int_of_string_opt f) ~default:(-1))
        in
        let field k =
          match List.nth_opt fields k with Some v -> v | None -> 0
        in
        let wire_mods =
          add_meta
            (mods_of_wire (match field 1 with 0 -> 1 | v -> v))
        in
        if body = "200" && final = '~' then begin
          t.paste <- true;
          Consumed (total, Some (`Paste `Start))
        end
        else if body = "201" && final = '~' then begin
          t.paste <- false;
          Consumed (total, Some (`Paste `End))
        end
        else if
          String.length body > 0 && body.[0] = '<'
          && (final = 'M' || final = 'm')
        then begin
          let parts =
            String.split_on_char ';'
              (String.sub body 1 (String.length body - 1))
            |> List.map int_of_string_opt
          in
          match parts with
          | [ Some b; Some x; Some y ] ->
              let mods = add_meta (mods_of_mouse_bits b) in
              let event =
                if final = 'm' then `Mouse (`Release, (x - 1, y - 1), mods)
                else if b land 64 <> 0 then
                  `Mouse
                    ( `Press (`Scroll (if b land 1 = 0 then `Up else `Down)),
                      (x - 1, y - 1),
                      mods )
                else if b land 32 <> 0 && b land 3 <> 3 then
                  `Mouse (`Drag, (x - 1, y - 1), mods)
                else if b land 32 <> 0 then
                  (* no-button motion: dropped *)
                  `Mouse (`Release, (x - 1, y - 1), mods)
                else
                  `Mouse
                    ( `Press
                        (match b land 3 with
                         | 0 -> `Left
                         | 1 -> `Middle
                         | 2 -> `Right
                         | _ -> `Left),
                      (x - 1, y - 1),
                      mods )
              in
              if b land 32 <> 0 && b land 3 = 3 && final = 'M'
                 && b land 64 = 0
              then Consumed (total, None)
              else Consumed (total, Some event)
          | _ -> Consumed (total, None)
        end
        else if final = '~' then begin
          let key =
            match field 0 with
            | 1 | 7 -> Some `Home
            | 2 -> Some `Insert
            | 3 -> Some `Delete
            | 4 | 8 -> Some `End
            | 5 -> Some (`Page `Up)
            | 6 -> Some (`Page `Down)
            | 11 -> Some (`Function 1)
            | 12 -> Some (`Function 2)
            | 13 -> Some (`Function 3)
            | 14 -> Some (`Function 4)
            | 15 -> Some (`Function 5)
            | 17 -> Some (`Function 6)
            | 18 -> Some (`Function 7)
            | 19 -> Some (`Function 8)
            | 20 -> Some (`Function 9)
            | 21 -> Some (`Function 10)
            | 23 -> Some (`Function 11)
            | 24 -> Some (`Function 12)
            | _ -> None
          in
          match key with
          | Some key -> Consumed (total, Some (`Key (key, wire_mods)))
          | None -> Consumed (total, None)
        end
        else if
          List.mem final [ 'A'; 'B'; 'C'; 'D'; 'F'; 'H'; 'P'; 'Q'; 'R'; 'S'; 'Z' ]
        then begin
          let key =
            match final with
            | 'A' -> `Arrow `Up
            | 'B' -> `Arrow `Down
            | 'C' -> `Arrow `Right
            | 'D' -> `Arrow `Left
            | 'F' -> `End
            | 'H' -> `Home
            | 'P' -> `Function 1
            | 'Q' -> `Function 2
            | 'R' -> `Function 3
            | 'S' -> `Function 4
            | _ -> `Tab
          in
          let mods =
            if final = 'Z' && not (List.mem `Shift wire_mods) then
              `Shift :: wire_mods
            else wire_mods
          in
          Consumed (total, Some (`Key (key, mods)))
        end
        else Consumed (total, None)
      end
    end

  let parse_ss3 t s i meta =
    let n = String.length s in
    let j = ref (i + 2) in
    while !j < n && not (s.[!j] >= '@' && s.[!j] <= '~') do
      incr j
    done;
    if !j >= n then NeedMore
    else begin
      let final = s.[!j] in
      let body = String.sub s (i + 2) (!j - i - 2) in
      let total = !j - i + 1 in
      let fields =
        String.split_on_char ';' body
        |> List.map (fun f ->
               if f = "" then 0
               else Option.value (int_of_string_opt f) ~default:(-1))
      in
      let field k =
        match List.nth_opt fields k with Some v -> v | None -> 0
      in
      let mods =
        (if meta then [ `Meta ] else [])
        @ mods_of_wire (match field 1 with 0 -> 1 | v -> v)
      in
      let key =
        match final with
        | 'A' -> Some (`Arrow `Up)
        | 'B' -> Some (`Arrow `Down)
        | 'C' -> Some (`Arrow `Right)
        | 'D' -> Some (`Arrow `Left)
        | 'F' -> Some `End
        | 'H' -> Some `Home
        | 'P' -> Some (`Function 1)
        | 'Q' -> Some (`Function 2)
        | 'R' -> Some (`Function 3)
        | 'S' -> Some (`Function 4)
        | _ -> None
      in
      match key with
      | Some key -> Consumed (total, Some (`Key (key, mods)))
      | None -> Consumed (total, None)
    end

  let rec parse_one t s i =
    let n = String.length s in
    if i >= n then NeedMore
    else if s.[i] = '\027' then begin
      if i + 1 >= n then
        (* lone trailing ESC: Escape immediately *)
        Consumed (1, Some (`Key (`Escape, [])))
      else if s.[i + 1] = '[' then parse_csi t s i false
      else if s.[i + 1] = 'O' then parse_ss3 t s i false
      else if s.[i + 1] = '\027' then begin
        if i + 2 < n && s.[i + 2] = '[' then
          match parse_csi t s (i + 1) true with
          | NeedMore -> NeedMore
          | Consumed (k, ev) -> Consumed (k + 1, ev)
        else if i + 2 < n && s.[i + 2] = 'O' then
          match parse_ss3 t s (i + 1) true with
          | NeedMore -> NeedMore
          | Consumed (k, ev) -> Consumed (k + 1, ev)
        else Consumed (2, Some (`Key (`Escape, [ `Meta ])))
      end
      else begin
        match parse_one t s (i + 1) with
        | NeedMore -> NeedMore
        | Consumed (k, Some (`Key (key, mods))) ->
            Consumed (k + 1, Some (`Key (key, `Meta :: mods)))
        | Consumed (k, ev) -> Consumed (k + 1, ev)
      end
    end
    else parse_single_byte t s i

  let input t bytes off len =
    if len <= 0 then t.eof <- true
    else begin
      t.pending <- t.pending ^ Bytes.sub_string bytes off len;
      let s = t.pending in
      let rec go i =
        if i >= String.length s then t.pending <- ""
        else
          match parse_one t s i with
          | NeedMore -> t.pending <- String.sub s i (String.length s - i)
          | Consumed (k, ev) ->
              (match ev with
               | Some ev -> t.queue <- t.queue @ [ ev ]
               | None -> ());
              go (i + k)
      in
      go 0
    end

  let next t : [ `Await | `End | event ] =
    match t.queue with
    | ev :: rest ->
        t.queue <- rest;
        (ev :> [ `Await | `End | event ])
    | [] ->
        if t.eof then begin
          t.eof <- false;
          `End
        end
        else `Await

  let pending t = t.queue <> [] || t.pending <> ""
end
