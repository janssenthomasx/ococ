(* AK2 oracle stub for the notty library: a deterministic
   cell-grid image model covering the faces the ococ lib
   references (A, I, Cap, Render, Unescape). Widths follow
   the usual wcwidth rules (combining 0, wide ranges 2,
   else 1); Render.to_buffer emits plain rows for Cap.dumb
   and SGR-decorated rows for Cap.ansi. *)

module A = struct
  type color = Rgb of int * int * int | Named of int
  type style = { bold : bool; italic : bool; underline : bool; blink : bool; reverse : bool }
  type attr = { fg : color option; bg : color option; style : style }
  let empty_style = { bold = false; italic = false; underline = false; blink = false; reverse = false }
  let empty = { fg = None; bg = None; style = empty_style }
  let fg c = { empty with fg = Some c }
  let bg c = { empty with bg = Some c }
  let st s = { empty with style = s }
  let bold = { empty_style with bold = true }
  let italic = { empty_style with italic = true }
  let underline = { empty_style with underline = true }
  let blink = { empty_style with blink = true }
  let reverse = { empty_style with reverse = true }
  let rgb_888 ~r ~g ~b = Rgb (r, g, b)
  let ( ++ ) a b =
    { fg = (match b.fg with Some _ -> b.fg | None -> a.fg);
      bg = (match b.bg with Some _ -> b.bg | None -> a.bg);
      style =
        { bold = a.style.bold || b.style.bold;
          italic = a.style.italic || b.style.italic;
          underline = a.style.underline || b.style.underline;
          blink = a.style.blink || b.style.blink;
          reverse = a.style.reverse || b.style.reverse } }
end

(* utf8 helpers *)
let utf8_decode s i =
  let b = Char.code s.[i] in
  if b < 0x80 then (b, 1)
  else if b < 0xE0 then
    ((b land 0x1F) lsl 6 lor (Char.code s.[i + 1] land 0x3F), 2)
  else if b < 0xF0 then
    ((b land 0x0F) lsl 12
     lor ((Char.code s.[i + 1] land 0x3F) lsl 6)
     lor (Char.code s.[i + 2] land 0x3F), 3)
  else
    ((b land 0x07) lsl 18
     lor ((Char.code s.[i + 1] land 0x3F) lsl 12)
     lor ((Char.code s.[i + 2] land 0x3F) lsl 6)
     lor (Char.code s.[i + 3] land 0x3F), 4)

let cp_width cp =
  if cp = 0 then 0
  else if cp < 32 || (cp >= 0x7F && cp < 0xA0) then 0
  else if
    (cp >= 0x300 && cp <= 0x36F)
    || (cp >= 0x483 && cp <= 0x489)
    || (cp >= 0x591 && cp <= 0x5BD)
    || cp = 0x5BF || (cp >= 0x5C1 && cp <= 0x5C2)
    || (cp >= 0x5C4 && cp <= 0x5C7)
    || (cp >= 0x610 && cp <= 0x61A)
    || (cp >= 0x64B && cp <= 0x65F)
    || cp = 0x670 || (cp >= 0x6D6 && cp <= 0x6DC)
    || (cp >= 0x6DF && cp <= 0x6E4)
    || (cp >= 0x6E7 && cp <= 0x6E8)
    || (cp >= 0x6EA && cp <= 0x6ED)
    || (cp >= 0x711 && cp <= 0x71A)
    || (cp >= 0x74A && cp <= 0x74A)
    || (cp >= 0x7A6 && cp <= 0x7B0)
    || (cp >= 0x7EB && cp <= 0x7F3)
    || (cp >= 0x816 && cp <= 0x819)
    || (cp >= 0x81B && cp <= 0x823)
    || (cp >= 0x825 && cp <= 0x827)
    || (cp >= 0x829 && cp <= 0x82D)
    || (cp >= 0x859 && cp <= 0x85B)
    || (cp >= 0x8D3 && cp <= 0x902)
    || cp = 0x93A || cp = 0x93C || (cp >= 0x941 && cp <= 0x948)
    || (cp >= 0x94D && cp <= 0x94D)
    || (cp >= 0x951 && cp <= 0x957)
    || (cp >= 0x962 && cp <= 0x963)
    || (cp >= 0x981 && cp <= 0x981)
    || cp = 0x9BC || (cp >= 0x9C1 && cp <= 0x9C4)
    || cp = 0x9CD || (cp >= 0x9E2 && cp <= 0x9E3)
    || (cp >= 0xFE00 && cp <= 0xFE0F)
    || (cp >= 0xFE20 && cp <= 0xFE2F)
    || cp = 0x200B || cp = 0x200D || cp = 0xFEFF
  then 0
  else if
    (cp >= 0x1100 && cp <= 0x115F)
    || cp = 0x2329 || cp = 0x232A
    || (cp >= 0x2E80 && cp <= 0x303E)
    || (cp >= 0x3041 && cp <= 0x33FF)
    || (cp >= 0x3400 && cp <= 0x4DBF)
    || (cp >= 0x4E00 && cp <= 0x9FFF)
    || (cp >= 0xA000 && cp <= 0xA4CF)
    || (cp >= 0xAC00 && cp <= 0xD7A3)
    || (cp >= 0xF900 && cp <= 0xFAFF)
    || (cp >= 0xFE10 && cp <= 0xFE19)
    || (cp >= 0xFE30 && cp <= 0xFE6F)
    || (cp >= 0xFF00 && cp <= 0xFF60)
    || (cp >= 0xFFE0 && cp <= 0xFFE6)
    || (cp >= 0x1F300 && cp <= 0x1F64F)
    || (cp >= 0x1F900 && cp <= 0x1F9FF)
    || (cp >= 0x20000 && cp <= 0x2FFFD)
    || (cp >= 0x30000 && cp <= 0x3FFFD)
  then 2
  else 1

let string_width s =
  let rec loop i acc =
    if i >= String.length s then acc
    else
      let cp, n = utf8_decode s i in
      loop (i + n) (acc + cp_width cp)
  in
  loop 0 0

module I = struct
  type cell = { attr : A.attr; text : string }
  type t = { w : int; h : int; cells : cell array array }
  let blank_cell = { attr = A.empty; text = " " }
  let make w h =
    { w; h; cells = Array.make_matrix (max 0 h) (max 0 w) blank_cell }
  let width img = img.w
  let height img = img.h
  let empty = make 0 0
  let void w h = make w h
  let char attr c w h =
    let img = make w h in
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        img.cells.(y).(x) <- { attr; text = String.make 1 c }
      done
    done;
    img
  let uchar attr u w h =
    let buf = Buffer.create 4 in
    Buffer.add_utf_8_uchar buf u;
    let text = Buffer.contents buf in
    let img = make w h in
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        img.cells.(y).(x) <- { attr; text }
      done
    done;
    img
  let string attr s =
    let w = string_width s in
    let img = make w 1 in
    let rec loop i x =
      if i < String.length s then begin
        let cp, n = utf8_decode s i in
        let cw = cp_width cp in
        if cw > 0 && x < w then
          img.cells.(0).(x) <- { attr; text = String.sub s i n };
        loop (i + n) (x + cw)
      end
    in
    loop 0 0;
    img
  let blit dst dx dy src =
    for y = 0 to src.h - 1 do
      for x = 0 to src.w - 1 do
        let tx = dx + x and ty = dy + y in
        if tx >= 0 && ty >= 0 && tx < dst.w && ty < dst.h then
          dst.cells.(ty).(tx) <- src.cells.(y).(x)
      done
    done
  let hcat images =
    let w = List.fold_left (fun a i -> a + i.w) 0 images in
    let h = List.fold_left (fun a i -> max a i.h) 0 images in
    let img = make w h in
    let x = ref 0 in
    List.iter (fun i -> blit img !x 0 i; x := !x + i.w) images;
    img
  let vcat images =
    let w = List.fold_left (fun a i -> max a i.w) 0 images in
    let h = List.fold_left (fun a i -> a + i.h) 0 images in
    let img = make w h in
    let y = ref 0 in
    List.iter (fun i -> blit img 0 !y i; y := !y + i.h) images;
    img
  let ( <|> ) a b = hcat [ a; b ]
  let ( <-> ) a b = vcat [ a; b ]
  let ( </> ) top under =
    let w = max top.w under.w and h = max top.h under.h in
    let img = make w h in
    blit img 0 0 under;
    blit img 0 0 top;
    img
  let pad ?(l = 0) ?(r = 0) ?(t = 0) ?(b = 0) img =
    let out = make (img.w + l + r) (img.h + t + b) in
    blit out l t img;
    out
  let hsnap ~align w img =
    if img.w = w then img
    else begin
      let out = make w img.h in
      let dx =
        match align with
        | `Left -> 0
        | `Middle -> (w - img.w) / 2
        | `Right -> w - img.w
      in
      blit out dx 0 img;
      out
    end
  let vsnap ~align h img =
    if img.h = h then img
    else begin
      let out = make img.w h in
      let dy =
        match align with
        | `Top -> 0
        | `Middle -> (h - img.h) / 2
        | `Bottom -> h - img.h
      in
      blit out 0 dy img;
      out
    end
  let hcrop l r img =
    let w = max 0 (img.w - l - r) in
    let out = make w img.h in
    for y = 0 to img.h - 1 do
      for x = 0 to w - 1 do
        out.cells.(y).(x) <- img.cells.(y).(x + l)
      done
    done;
    out
  let vcrop t b img =
    let h = max 0 (img.h - t - b) in
    let out = make img.w h in
    for y = 0 to h - 1 do
      for x = 0 to img.w - 1 do
        out.cells.(y).(x) <- img.cells.(y + t).(x)
      done
    done;
    out
end

type image = I.t

module Cap = struct
  type t = Ansi | Dumb
  let ansi = Ansi
  let dumb = Dumb
end

module Render = struct
  let sgr_of_attr (attr : A.attr) =
    let parts = ref [] in
    (match attr.fg with
     | Some (A.Rgb (r, g, b)) -> parts := Printf.sprintf "38;2;%d;%d;%d" r g b :: !parts
     | Some (A.Named n) -> parts := string_of_int (30 + n) :: !parts
     | None -> ());
    (match attr.bg with
     | Some (A.Rgb (r, g, b)) -> parts := Printf.sprintf "48;2;%d;%d;%d" r g b :: !parts
     | Some (A.Named n) -> parts := string_of_int (40 + n) :: !parts
     | None -> ());
    if attr.style.bold then parts := "1" :: !parts;
    if attr.style.italic then parts := "3" :: !parts;
    if attr.style.underline then parts := "4" :: !parts;
    if attr.style.blink then parts := "5" :: !parts;
    if attr.style.reverse then parts := "7" :: !parts;
    match List.rev !parts with
    | [] -> "\027[0m"
    | ps -> "\027[" ^ String.concat ";" ps ^ "m"

  let to_buffer buf cap (ox, oy) (w, h) img =
    for y = 0 to h - 1 do
      let cur = ref None in
      for x = 0 to w - 1 do
        let sx = ox + x and sy = oy + y in
        let cell =
          if sx >= 0 && sy >= 0 && sx < img.I.w && sy < img.I.h then
            img.I.cells.(sy).(sx)
          else I.blank_cell
        in
        (match cap with
         | Cap.Ansi ->
             if !cur <> Some cell.attr then begin
               Buffer.add_string buf (sgr_of_attr cell.attr);
               cur := Some cell.attr
             end
         | Cap.Dumb -> ());
        Buffer.add_string buf cell.text
      done;
      if cap = Cap.Ansi then Buffer.add_string buf "\027[0m";
      Buffer.add_char buf '\n'
    done
end

module Unescape = struct
  type mods = [ `Ctrl | `Meta | `Shift ] list
  type event =
    [ `Key of [ `ASCII of char | `Uchar of Uchar.t | `Enter | `Tab | `Backspace
              | `Escape | `Arrow of [ `Up | `Down | `Left | `Right ]
              | `Home | `End | `Page of [ `Up | `Down ]
              | `Insert | `Delete | `Function of int ]
      * mods
    | `Mouse of [ `Press of [ `Left | `Middle | `Right | `Scroll of [ `Up | `Down ] ] | `Release | `Drag | `Move ] * (int * int) * mods
    | `Paste of [ `Start | `End ]
    | `Resize of int * int ]
  type t = { mutable buf : string; mutable queue : event list }
  let create () = { buf = ""; queue = [] }
  let parse buf =
    (* minimal: plain bytes -> ASCII keys; ESC [ A/B/C/D arrows;
       ESC alone -> Escape; \r -> Enter; \t -> Tab; \127 -> Backspace *)
    let events = ref [] in
    let i = ref 0 in
    let n = String.length buf in
    let consumed = ref 0 in
    while !i < n do
      let c = buf.[!i] in
      if c = '\027' then begin
        if !i + 2 < n && buf.[!i + 1] = '[' then begin
          let k =
            match buf.[!i + 2] with
            | 'A' -> Some (`Arrow `Up)
            | 'B' -> Some (`Arrow `Down)
            | 'C' -> Some (`Arrow `Right)
            | 'D' -> Some (`Arrow `Left)
            | 'H' -> Some `Home
            | 'F' -> Some `End
            | _ -> None
          in
          (match k with
           | Some k -> events := `Key (k, []) :: !events
           | None -> ());
          i := !i + 3;
          consumed := !i
        end
        else if !i + 1 < n then begin
          events := `Key (`ASCII buf.[!i + 1], [ `Meta ]) :: !events;
          i := !i + 2;
          consumed := !i
        end
        else i := n
      end
      else if c = '\r' then begin
        events := `Key (`Enter, []) :: !events; incr i; consumed := !i
      end
      else if c = '\t' then begin
        events := `Key (`Tab, []) :: !events; incr i; consumed := !i
      end
      else if c = '\127' then begin
        events := `Key (`Backspace, []) :: !events; incr i; consumed := !i
      end
      else if Char.code c < 0x80 then begin
        let mods = if Char.code c < 32 then [ `Ctrl ] else [] in
        let ch =
          if Char.code c < 32 then Char.chr (Char.code c + 96) else c
        in
        events := `Key (`ASCII ch, mods) :: !events;
        incr i; consumed := !i
      end
      else begin
        let cp, len = utf8_decode buf !i in
        events := `Key (`Uchar (Uchar.of_int cp), []) :: !events;
        i := !i + len; consumed := !i
      end
    done;
    (List.rev !events, String.sub buf !consumed (n - !consumed))
  let input t bytes off len =
    t.buf <- t.buf ^ Bytes.sub_string bytes off len;
    let events, rest = parse t.buf in
    t.queue <- t.queue @ events;
    t.buf <- rest
  let next t =
    match t.queue with
    | [] -> `Await
    | e :: rest -> t.queue <- rest; (e :> [ `Await | `End | event ])
  let pending t = t.queue <> [] || t.buf <> ""
end
