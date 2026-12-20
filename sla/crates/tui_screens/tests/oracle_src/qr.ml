(* QR Code encoder (ISO/IEC 18004) for byte-mode text at error
   correction level L, ported 1:1 from packages/util/src/qr.ts
   (structure of Project Nayuki's QR Code generator, MIT). *)

let ecc_per_block =
  [| 7; 10; 15; 20; 26; 18; 20; 24; 30; 18; 20; 24; 26; 30; 22; 24; 28; 30;
     28; 28; 28; 28; 30; 30; 26; 28; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30;
     30; 30; 30; 30 |]

let blocks =
  [| 1; 1; 1; 1; 1; 2; 2; 2; 2; 4; 4; 4; 4; 4; 6; 6; 6; 6; 7; 8; 8; 9; 9; 10;
     12; 12; 12; 13; 14; 15; 16; 17; 18; 19; 19; 20; 21; 22; 24; 25 |]

let masks =
  [|
    (fun x y -> (x + y) mod 2 = 0);
    (fun _x y -> y mod 2 = 0);
    (fun x _y -> x mod 3 = 0);
    (fun x y -> (x + y) mod 3 = 0);
    (fun x y -> (x / 3 + y / 2) mod 2 = 0);
    (fun x y -> (x * y mod 2) + (x * y mod 3) = 0);
    (fun x y -> ((x * y mod 2) + (x * y mod 3)) mod 2 = 0);
    (fun x y -> (((x + y) mod 2) + (x * y mod 3)) mod 2 = 0);
  |]

let raw_modules version =
  let base = ((16 * version) + 128) * version + 64 in
  if version < 2 then base
  else
    let count = version / 7 + 2 in
    base - ((25 * count - 10) * count - 55) - if version >= 7 then 36 else 0

let data_capacity version =
  raw_modules version / 8 - ecc_per_block.(version - 1) * blocks.(version - 1)

(* Appends the BCH remainder of [data] for a generator polynomial of
   the given degree. *)
let bch data degree generator =
  let remainder = ref data in
  for _ = 1 to degree do
    remainder := (!remainder lsl 1) lxor (!remainder lsr (degree - 1) * generator)
  done;
  (data lsl degree) lor !remainder

let alignment_positions version size =
  if version = 1 then []
  else
    let count = version / 7 + 2 in
    let step =
      if version = 32 then 26
      else ((version * 4 + 4 + (count * 2 - 3)) / (count * 2 - 2)) * 2
    in
    6 :: List.init (count - 1) (fun i -> size - 7 - ((count - 2 - i) * step))

let draw_format mask size set =
  (* Level L is 0b01 in the format information. *)
  let bits = bch ((1 lsl 3) lor mask) 10 0x537 lxor 0x5412 in
  let bit i = bits lsr i land 1 = 1 in
  for i = 0 to 5 do
    set 8 i (bit i)
  done;
  set 8 7 (bit 6);
  set 8 8 (bit 7);
  set 7 8 (bit 8);
  for i = 9 to 14 do
    set (14 - i) 8 (bit i)
  done;
  for i = 0 to 7 do
    set (size - 1 - i) 8 (bit i)
  done;
  for i = 8 to 14 do
    set 8 (size - 15 + i) (bit i)
  done;
  set 8 (size - 8) true

let draw_function_patterns version size set =
  for i = 0 to size - 1 do
    set 6 i (i mod 2 = 0);
    set i 6 (i mod 2 = 0)
  done;
  List.iter
    (fun (cx, cy) ->
      for dy = -4 to 4 do
        for dx = -4 to 4 do
          let x = cx + dx and y = cy + dy in
          let distance = max (abs dx) (abs dy) in
          if x >= 0 && x < size && y >= 0 && y < size then
            set x y (distance <> 2 && distance <> 4)
        done
      done)
    [ (3, 3); (size - 4, 3); (3, size - 4) ];
  let positions = alignment_positions version size in
  let last = List.length positions - 1 in
  List.iteri
    (fun i cx ->
      List.iteri
        (fun j cy ->
          if not ((i = 0 && j = 0) || (i = 0 && j = last) || (i = last && j = 0))
          then
            for dy = -2 to 2 do
              for dx = -2 to 2 do
                set (cx + dx) (cy + dy) (max (abs dx) (abs dy) <> 1)
              done
            done)
        positions)
    positions;
  draw_format 0 size set;
  if version >= 7 then begin
    let bits = bch version 12 0x1f25 in
    for i = 0 to 17 do
      let a = size - 11 + (i mod 3) in
      let b = i / 3 in
      let dark = bits lsr i land 1 = 1 in
      set a b dark;
      set b a dark
    done
  end

let data_codewords bytes version =
  let capacity = data_capacity version in
  let bits = ref [] in
  let append value length =
    for i = length - 1 downto 0 do
      bits := (value lsr i land 1) :: !bits
    done
  in
  append 0b0100 4;
  append (String.length bytes) (if version < 10 then 8 else 16);
  String.iter (fun byte -> append (Char.code byte) 8) bytes;
  let bits = List.rev !bits in
  let bits = bits @ List.init (min 4 (capacity * 8 - List.length bits)) (fun _ -> 0) in
  let bits =
    bits @ List.init ((8 - (List.length bits mod 8)) mod 8) (fun _ -> 0)
  in
  let rec pack acc = function
    | [] -> List.rev acc
    | a :: b :: c :: d :: e :: f :: g :: h :: rest ->
        pack
          (((a lsl 7) lor (b lsl 6) lor (c lsl 5) lor (d lsl 4) lor (e lsl 3)
            lor (f lsl 2) lor (g lsl 1) lor h)
           :: acc)
          rest
    | _ -> assert false
  in
  let data = pack [] bits in
  data
  @ List.init (capacity - List.length data) (fun i ->
        if i mod 2 = 0 then 0xec else 0x11)

(* Multiplies in GF(2^8) modulo x^8 + x^4 + x^3 + x^2 + 1. *)
let multiply x y =
  let z = ref 0 in
  for i = 7 downto 0 do
    z := (!z lsl 1) lxor (!z lsr 7 * 0x11d);
    z := !z lxor (y lsr i land 1 * x)
  done;
  !z

let reed_solomon_divisor degree =
  let result = Array.make degree 0 in
  result.(degree - 1) <- 1;
  let root = ref 1 in
  for _ = 1 to degree do
    for j = 0 to degree - 1 do
      result.(j) <- multiply result.(j) !root;
      if j + 1 < degree then result.(j) <- result.(j) lxor result.(j + 1)
    done;
    root := multiply !root 2
  done;
  result

let reed_solomon_remainder data divisor =
  List.fold_left
    (fun remainder byte ->
      let factor = byte lxor remainder.(0) in
      Array.init (Array.length divisor) (fun i ->
          let value =
            if i + 1 < Array.length remainder then remainder.(i + 1) else 0
          in
          value lxor multiply divisor.(i) factor))
    (Array.make (Array.length divisor) 0)
    data

let add_error_correction data version =
  let block_count = blocks.(version - 1) in
  let ecc = ecc_per_block.(version - 1) in
  let raw = raw_modules version / 8 in
  let short = block_count - (raw mod block_count) in
  let short_length = raw / block_count - ecc in
  let divisor = reed_solomon_divisor ecc in
  let data = Array.of_list data in
  let split =
    List.init block_count (fun i ->
        let start = (i * short_length) + max 0 (i - short) in
        let length = short_length + if i < short then 0 else 1 in
        List.init length (fun j -> data.(start + j)))
  in
  let interleave rows length =
    List.concat
      (List.init length (fun i ->
           List.filter_map
             (fun row -> if i < List.length row then Some (List.nth row i) else None)
             rows))
  in
  interleave split (short_length + 1)
  @ interleave
      (List.map
         (fun block -> Array.to_list (reed_solomon_remainder block divisor))
         split)
      ecc

let draw_codewords modules reserved codewords =
  let size = Array.length modules in
  let codewords = Array.of_list codewords in
  let i = ref 0 in
  let right = ref (size - 1) in
  while !right >= 1 do
    if !right = 6 then right := 5;
    for vertical = 0 to size - 1 do
      for j = 0 to 1 do
        let x = !right - j in
        let y =
          if (!right + 1) land 2 = 0 then size - 1 - vertical else vertical
        in
        if (not reserved.(y).(x)) && !i < Array.length codewords * 8 then begin
          modules.(y).(x) <- codewords.(!i / 8) lsr (7 - (!i mod 8)) land 1 = 1;
          incr i
        end
      done
    done;
    right := !right - 2
  done

let line_penalty line =
  let size = Array.length line in
  let history = Array.make 7 0 in
  let push length =
    for i = 6 downto 1 do
      history.(i) <- history.(i - 1)
    done;
    history.(0) <- if history.(1) = 0 then length + size else length
  in
  let finders () =
    let n = history.(1) in
    let core =
      n > 0 && history.(2) = n && history.(3) = n * 3 && history.(4) = n
      && history.(5) = n
    in
    (if core && history.(0) >= n * 4 && history.(6) >= n then 1 else 0)
    + if core && history.(6) >= n * 4 && history.(0) >= n then 1 else 0
  in
  let result = ref 0 in
  let color = ref false in
  let run = ref 0 in
  Array.iter
    (fun dark ->
      if dark = !color then begin
        incr run;
        if !run = 5 then result := !result + 3;
        if !run > 5 then incr result
      end
      else begin
        push !run;
        if not !color then result := !result + (finders () * 40);
        color := dark;
        run := 1
      end)
    line;
  if !color then begin
    push !run;
    run := 0
  end;
  push (!run + size);
  !result + (finders () * 40)

let penalty modules =
  let size = Array.length modules in
  let lines = ref 0 in
  for y = 0 to size - 1 do
    lines := !lines + line_penalty modules.(y)
  done;
  for x = 0 to size - 1 do
    lines := !lines + line_penalty (Array.init size (fun y -> modules.(y).(x)))
  done;
  let boxes = ref 0 in
  for y = 1 to size - 1 do
    for x = 1 to size - 1 do
      let dark = modules.(y).(x) in
      if dark = modules.(y).(x - 1) && dark = modules.(y - 1).(x - 1)
         && dark = modules.(y - 1).(x)
      then incr boxes
    done
  done;
  let dark = ref 0 in
  Array.iter (Array.iter (fun cell -> if cell then incr dark)) modules;
  let total = size * size in
  !lines + (!boxes * 3)
  + ((abs ((!dark * 20) - (total * 10)) + total - 1) / total - 1) * 10

(** Encodes text as UTF-8 into the smallest QR Code that fits. Rows of
    modules without a quiet zone; true is dark. Raises [Invalid_argument]
    with the original RangeError message when text exceeds version 40. *)
let encode text =
  let version =
    let rec find v =
      if v > 40 then None
      else if
        4 + (if v < 10 then 8 else 16) + (String.length text * 8)
        <= data_capacity v * 8
      then Some v
      else find (v + 1)
    in
    find 1
  in
  match version with
  | None ->
      invalid_arg
        (Printf.sprintf "Text is too long for a QR Code: %d bytes"
           (String.length text))
  | Some version ->
      let size = version * 4 + 17 in
      let modules = Array.make_matrix size size false in
      let reserved = Array.make_matrix size size false in
      draw_function_patterns version size (fun x y dark ->
          modules.(y).(x) <- dark;
          reserved.(y).(x) <- true);
      draw_codewords modules reserved
        (add_error_correction (data_codewords text version) version);
      let candidates =
        Array.mapi
          (fun index mask ->
            let masked =
              Array.mapi
                (fun y row ->
                  Array.mapi
                    (fun x dark -> dark <> ((not reserved.(y).(x)) && mask x y))
                    row)
                modules
            in
            draw_format index size (fun x y dark -> masked.(y).(x) <- dark);
            masked)
          masks
      in
      let best = ref 0 in
      let best_score = ref (penalty candidates.(0)) in
      for i = 1 to 7 do
        let score = penalty candidates.(i) in
        if score < !best_score then begin
          best := i;
          best_score := score
        end
      done;
      candidates.(!best)

let add_border modules border =
  let width = Array.length modules + (border * 2) in
  Array.init width (fun y ->
      Array.init width (fun x ->
          let mx = x - border and my = y - border in
          mx >= 0 && my >= 0 && mx < Array.length modules
          && my < Array.length modules && modules.(my).(mx)))

let escape_attribute value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '"' -> Buffer.add_string buf "&quot;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | c -> Buffer.add_char buf c)
    value;
  Buffer.contents buf

(** Renders text as an SVG QR Code with 10-unit modules and a quiet
    zone of [border] modules. *)
let render_svg ?(border = 1) ?(black_color = "black") ?(white_color = "white")
    text =
  let modules = add_border (encode text) border in
  let width = Array.length modules * 10 in
  let path = Buffer.create 1024 in
  Array.iteri
    (fun y row ->
      Array.iteri
        (fun x dark ->
          if dark then
            Printf.bprintf path "M%d,%dh10v10h-10z" (x * 10) (y * 10))
        row)
    modules;
  Printf.sprintf
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %d %d\"><rect \
     fill=\"%s\" width=\"%d\" height=\"%d\"/><path fill=\"%s\" d=\"%s\"/></svg>"
    width width (escape_attribute white_color) width width
    (escape_attribute black_color) (Buffer.contents path)

(** Renders text as a QR Code for a terminal, two modules per character
    with half blocks. Light modules draw as blocks and dark modules as
    the terminal background, rows joined with "\n", quiet zone [border]. *)
let render_unicode_compact ?(border = 1) text =
  let modules = add_border (encode text) border in
  let size = Array.length modules in
  let lines = (size + 1) / 2 in
  String.concat "\n"
    (List.init lines (fun line ->
         let buf = Buffer.create (size * 3) in
         for x = 0 to size - 1 do
           let top = modules.(line * 2).(x) in
           let bottom =
             if line * 2 + 1 < size then modules.(line * 2 + 1).(x) else true
           in
           Buffer.add_string buf
             (if top then if bottom then " " else "\u{2584}"
              else if bottom then "\u{2580}"
              else "\u{2588}")
         done;
         Buffer.contents buf))
