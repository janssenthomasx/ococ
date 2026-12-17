(* Terminal graphics protocols for image rendering, mirroring
   opencode's media protocol selection (tui/context/media.tsx over
   OpenTUI's resolveImageRenderProtocol("auto", capabilities,
   resolution <> null)): Kitty graphics where the terminal supports
   it, Sixel where it supports that, halfblock cells ("blocks")
   everywhere else. Thumbnail frame rates are media.tsx's
   THUMBNAIL_FPS. The encoders are the protocols themselves: Kitty
   APC (_G ... _\) with base64 RGBA chunked at 4096 bytes, Sixel
   DCS (P q ... P\) with a 256-color palette in 6-pixel bands. *)

type protocol = Kitty | Sixel | Blocks

let protocol_name = function
  | Kitty -> "kitty"
  | Sixel -> "sixel"
  | Blocks -> "blocks"

(* media.tsx THUMBNAIL_FPS: each frame redraws every cell of a block
   thumbnail and re-encodes a Sixel one, so those play slower. *)
let thumbnail_fps = function Kitty -> 15 | Sixel -> 10 | Blocks -> 12

(* OpenTUI learns capabilities from the terminal's replies; the
   environment names the same terminals. Kitty graphics: kitty,
   Ghostty, WezTerm, Konsole (>= 22.04), Warp. Sixel: foot, mlterm,
   WezTerm (Kitty wins there), xterm with sixel, Contour, Rio.
   A multiplexer (tmux/screen) hides both unless passthrough is on,
   so it resolves to blocks, as OpenTUI's probe failing does. *)
let protocol_of_env getenv =
  let get name = Option.value (getenv name) ~default:"" in
  let contains haystack needle =
    let n = String.length haystack and m = String.length needle in
    let rec go i =
      i + m <= n && (String.sub haystack i m = needle || go (i + 1))
    in
    m = 0 || go 0
  in
  let term = String.lowercase_ascii (get "TERM") in
  let program = String.lowercase_ascii (get "TERM_PROGRAM") in
  if contains term "tmux" || contains term "screen" then Blocks
  else if
    get "KITTY_WINDOW_ID" <> "" || contains term "kitty"
    || contains term "ghostty" || program = "ghostty"
    || program = "wezterm" || get "WEZTERM_PANE" <> ""
    || contains term "konsole" || program = "warpterminal"
  then Kitty
  else if
    contains term "foot" || contains term "mlterm"
    || contains term "contour" || contains term "rio"
    || contains term "sixel" || get "SIXEL" <> ""
  then Sixel
  else Blocks

let protocol () = protocol_of_env Sys.getenv_opt

(* ---------- Kitty graphics protocol ---------- *)

let base64 alphabet data =
  let n = String.length data in
  let buffer = Buffer.create ((n + 2) / 3 * 4) in
  let emit i count =
    let b j = if j < count then Char.code data.[i + j] else 0 in
    let v = (b 0 lsl 16) lor (b 1 lsl 8) lor b 2 in
    Buffer.add_char buffer alphabet.[(v lsr 18) land 63];
    Buffer.add_char buffer alphabet.[(v lsr 12) land 63];
    Buffer.add_char buffer (if count > 1 then alphabet.[(v lsr 6) land 63] else '=');
    Buffer.add_char buffer (if count > 2 then alphabet.[v land 63] else '=')
  in
  let rec go i =
    if i < n then begin
      emit i (min 3 (n - i));
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buffer

let base64_encode =
  base64 "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

(* Transmit and display RGBA [pixels] ([width]x[height]) scaled into
   [cols]x[rows] cells at the cursor, without moving it (C=1) and
   without a reply (q=2). Payload chunks are at most 4096 base64
   bytes, m=1 on all but the last. [id] names the image so it can
   be deleted when the preview closes. *)
let kitty_encode ~id ~width ~height ~cols ~rows pixels =
  let payload = base64_encode pixels in
  let total = String.length payload in
  let buffer = Buffer.create (total + 128) in
  let rec chunk offset first =
    let count = min 4096 (total - offset) in
    let more = offset + count < total in
    Buffer.add_string buffer "\x1b_G";
    if first then
      Buffer.add_string buffer
        (Printf.sprintf "a=T,f=32,s=%d,v=%d,c=%d,r=%d,i=%d,q=2,C=1,m=%d"
           width height cols rows id (if more then 1 else 0))
    else Buffer.add_string buffer (Printf.sprintf "m=%d" (if more then 1 else 0));
    Buffer.add_char buffer ';';
    Buffer.add_substring buffer payload offset count;
    Buffer.add_string buffer "\x1b\\";
    if more then chunk (offset + count) false
  in
  if total = 0 then ""
  else begin
    chunk 0 true;
    Buffer.contents buffer
  end

(* Delete the image (and its placements) by id: a=d,d=I. *)
let kitty_delete ~id = Printf.sprintf "\x1b_Ga=d,d=I,i=%d,q=2\x1b\\" id

(* ---------- Sixel ---------- *)

(* 6x6x6 color cube plus a 24-step gray ramp after it would exceed
   the 256 registers some terminals allow; the cube alone (216)
   plus the first grays fits, and near-gray pixels quantize to the
   cube's diagonal. Palette values are percentages, as Sixel
   registers take. *)
let cube_levels = [| 0; 51; 102; 153; 204; 255 |]

let cube_index r g b =
  let level v =
    let rec go i =
      if i >= 5 || abs (v - cube_levels.(i)) <= abs (v - cube_levels.(i + 1))
      then i
      else go (i + 1)
    in
    go 0
  in
  (level r * 36) + (level g * 6) + level b

let sixel_palette () =
  let buffer = Buffer.create 4096 in
  for r = 0 to 5 do
    for g = 0 to 5 do
      for b = 0 to 5 do
        let pct v = cube_levels.(v) * 100 / 255 in
        Buffer.add_string buffer
          (Printf.sprintf "#%d;2;%d;%d;%d" ((r * 36) + (g * 6) + b)
             (pct r) (pct g) (pct b))
      done
    done
  done;
  Buffer.contents buffer

(* Encode RGBA [pixels] ([width]x[height]) as one Sixel image.
   Transparent pixels (alpha < 128) are left unset. Bands of 6
   rows; within a band each color present gets one pass, '$'
   returns to the band start, '-' advances a band. Runs of the
   same sixel char use !n repeat. *)
let sixel_encode ~width ~height pixels =
  if width <= 0 || height <= 0 then ""
  else
    let buffer = Buffer.create (width * height / 2) in
    Buffer.add_string buffer "\x1bPq";
    (* raster attributes: aspect 1:1, width, height *)
    Buffer.add_string buffer (Printf.sprintf "\"1;1;%d;%d" width height);
    Buffer.add_string buffer (sixel_palette ());
    let pixel x y =
      let i = ((y * width) + x) * 4 in
      if i + 3 >= String.length pixels then None
      else if Char.code pixels.[i + 3] < 128 then None
      else
        Some
          (cube_index (Char.code pixels.[i]) (Char.code pixels.[i + 1])
             (Char.code pixels.[i + 2]))
    in
    let bands = (height + 5) / 6 in
    for band = 0 to bands - 1 do
      if band > 0 then Buffer.add_char buffer '-';
      let present = Array.make 216 false in
      for y = band * 6 to min height ((band + 1) * 6) - 1 do
        for x = 0 to width - 1 do
          match pixel x y with
          | Some color -> present.(color) <- true
          | None -> ()
        done
      done;
      let first_pass = ref true in
      for color = 0 to 215 do
        if present.(color) then begin
          if not !first_pass then Buffer.add_char buffer '$';
          first_pass := false;
          Buffer.add_string buffer (Printf.sprintf "#%d" color);
          let run_char = ref '\x00' in
          let run_length = ref 0 in
          let flush () =
            if !run_length > 0 then begin
              if !run_length >= 4 then
                Buffer.add_string buffer
                  (Printf.sprintf "!%d%c" !run_length !run_char)
              else
                for _ = 1 to !run_length do
                  Buffer.add_char buffer !run_char
                done;
              run_length := 0
            end
          in
          for x = 0 to width - 1 do
            let bits = ref 0 in
            for row = 0 to 5 do
              let y = (band * 6) + row in
              if y < height && pixel x y = Some color then
                bits := !bits lor (1 lsl row)
            done;
            let c = Char.chr (!bits + 63) in
            if c = !run_char then incr run_length
            else begin
              flush ();
              run_char := c;
              run_length := 1
            end
          done;
          (* trailing empty columns need no sixels *)
          if !run_char <> '?' then flush ()
        end
      done
    done;
    Buffer.add_string buffer "\x1b\\";
    Buffer.contents buffer
