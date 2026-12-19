(* JSON / JSONC values, mirroring how opencode parses configuration:
   core/src/config.ts uses jsonc-parser with allowTrailingComma, so
   comments and trailing commas are accepted in opencode.json and
   opencode.jsonc alike. Numbers keep their source text so printing
   round-trips exactly. *)

type t =
  | Null
  | Bool of bool
  | Number of string
  | String of string
  | Array of t list
  | Object of (string * t) list

type error = { message : string; offset : int; line : int; column : int }

let error_to_string e =
  Printf.sprintf "%s at line %d column %d" e.message e.line e.column

(* Bun JSON.parse SyntaxError wording (the original runtime):
   "SyntaxError: JSON Parse error: <detail>". Detail classes
   verified against Bun 1.4.4 for the common malformations. *)
let syntax_error_string text (e : error) =
  let trimmed = String.trim text in
  let detail =
    if trimmed = "" then "Unexpected EOF"
    else if
      (* unterminated string: odd unescaped quotes *)
      let quotes = ref 0 in
      String.iteri
        (fun i c ->
          if c = '"' && (i = 0 || text.[i - 1] <> '\\') then incr quotes)
        text;
      !quotes mod 2 = 1
    then "Unterminated string"
    else if e.offset >= String.length text then "Unexpected EOF"
    else
      let c = text.[e.offset] in
      match c with
      | '}' | ']' | ':' | ',' ->
          if
            c = '}' && e.offset > 0
            && (let j = ref (e.offset - 1) in
                while !j >= 0 && (text.[!j] = ' ' || text.[!j] = '\n'
                                  || text.[!j] = '\t' || text.[!j] = '\r')
                do decr j done;
                !j >= 0 && text.[!j] = ',')
          then "Property name must be a string literal"
          else Printf.sprintf "Unexpected token '%c'" c
      | _ ->
          if
            trimmed.[0] = '{'
            && not (String.contains trimmed ':')
          then "Expected '}'"
          else if
            (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
          then
            let j = ref e.offset in
            while
              !j < String.length text
              && ((text.[!j] >= 'a' && text.[!j] <= 'z')
                  || (text.[!j] >= 'A' && text.[!j] <= 'Z'))
            do incr j done;
            Printf.sprintf "Unexpected identifier %S"
              (String.sub text e.offset (!j - e.offset))
          else Printf.sprintf "Unexpected token '%c'" c
  in
  "SyntaxError: JSON Parse error: " ^ detail

let find key = function
  | Object fields ->
      List.find_map
        (fun (k, v) -> if String.equal k key then Some v else None)
        fields
  | _ -> None

let as_string = function String s -> Some s | _ -> None
let as_bool = function Bool b -> Some b | _ -> None
let as_array = function Array items -> Some items | _ -> None
let as_object = function Object fields -> Some fields | _ -> None

let as_float = function
  | Number raw -> float_of_string_opt raw
  | _ -> None

let as_int value =
  match as_float value with
  | Some f when Float.is_integer f && abs_float f < 9.007199254740992e15 ->
      Some (int_of_float f)
  | _ -> None

let rec equal a b =
  match (a, b) with
  | Null, Null -> true
  | Bool x, Bool y -> x = y
  | Number x, Number y -> (
      match (float_of_string_opt x, float_of_string_opt y) with
      | Some fx, Some fy -> fx = fy
      | _ -> x = y)
  | String x, String y -> x = y
  | Array xs, Array ys ->
      List.length xs = List.length ys && List.for_all2 equal xs ys
  | Object xs, Object ys ->
      List.length xs = List.length ys
      && List.for_all
           (fun (key, value) ->
             match find key (Object ys) with
             | Some other -> equal value other
             | None -> false)
           xs
  | _ -> false

(* --- printing --- *)

let escape_into buf s =
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\b' -> Buffer.add_string buf "\\b"
      | '\012' -> Buffer.add_string buf "\\f"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"'

let to_buffer buf value =
  let rec go = function
    | Null -> Buffer.add_string buf "null"
    | Bool true -> Buffer.add_string buf "true"
    | Bool false -> Buffer.add_string buf "false"
    | Number raw -> Buffer.add_string buf raw
    | String s -> escape_into buf s
    | Array items ->
        Buffer.add_char buf '[';
        List.iteri
          (fun i item ->
            if i > 0 then Buffer.add_char buf ',';
            go item)
          items;
        Buffer.add_char buf ']'
    | Object fields ->
        Buffer.add_char buf '{';
        List.iteri
          (fun i (key, item) ->
            if i > 0 then Buffer.add_char buf ',';
            escape_into buf key;
            Buffer.add_char buf ':';
            go item)
          fields;
        Buffer.add_char buf '}'
  in
  go value

let to_string value =
  let buf = Buffer.create 256 in
  to_buffer buf value;
  Buffer.contents buf

let to_string_pretty value =
  let buf = Buffer.create 256 in
  let rec go indent = function
    | Array [] -> Buffer.add_string buf "[]"
    | Object [] -> Buffer.add_string buf "{}"
    | Array items ->
        Buffer.add_string buf "[\n";
        List.iteri
          (fun i item ->
            Buffer.add_string buf (String.make (indent + 2) ' ');
            go (indent + 2) item;
            if i < List.length items - 1 then Buffer.add_char buf ',';
            Buffer.add_char buf '\n')
          items;
        Buffer.add_string buf (String.make indent ' ');
        Buffer.add_char buf ']'
    | Object fields ->
        Buffer.add_string buf "{\n";
        List.iteri
          (fun i (key, item) ->
            Buffer.add_string buf (String.make (indent + 2) ' ');
            escape_into buf key;
            Buffer.add_string buf ": ";
            go (indent + 2) item;
            if i < List.length fields - 1 then Buffer.add_char buf ',';
            Buffer.add_char buf '\n')
          fields;
        Buffer.add_string buf (String.make indent ' ');
        Buffer.add_char buf '}'
    | scalar -> Buffer.add_string buf (to_string scalar)
  in
  go 0 value;
  Buffer.contents buf

(* --- parsing (JSONC: comments and trailing commas allowed) --- *)

exception Parse_error of error

let parse input =
  let len = String.length input in
  let pos = ref 0 in
  let fail_at offset message =
    let line = ref 1 and line_start = ref 0 in
    for i = 0 to min offset len - 1 do
      if input.[i] = '\n' then begin
        incr line;
        line_start := i + 1
      end
    done;
    raise
      (Parse_error
         { message; offset; line = !line; column = offset - !line_start + 1 })
  in
  let fail message = fail_at !pos message in
  (* Allocation-free peek: [Some c] per character allocated a
     block on every step of the catalog decode. *)
  let at_end () = !pos >= len in
  let peek_is c = !pos < len && input.[!pos] = c in
  let rec skip_space_and_comments () =
    (* A leading UTF-8 BOM is accepted by jsonc-parser/Bun. *)
    if
      !pos = 0 && len >= 3 && input.[0] = '\xef' && input.[1] = '\xbb'
      && input.[2] = '\xbf'
    then begin
      pos := 3;
      skip_space_and_comments ()
    end
    else if peek_is ' ' || peek_is '\t' || peek_is '\n' || peek_is '\r'
    then begin
      incr pos;
      skip_space_and_comments ()
    end
    else if peek_is '/' && !pos + 1 < len && input.[!pos + 1] = '/' then begin
      while !pos < len && input.[!pos] <> '\n' do
        incr pos
      done;
      skip_space_and_comments ()
    end
    else if peek_is '/' && !pos + 1 < len && input.[!pos + 1] = '*' then begin
      let start = !pos in
      pos := !pos + 2;
      let rec scan () =
        if !pos + 1 >= len then fail_at start "Unterminated comment"
        else if input.[!pos] = '*' && input.[!pos + 1] = '/' then
          pos := !pos + 2
        else begin
          incr pos;
          scan ()
        end
      in
      scan ();
      skip_space_and_comments ()
    end
  in
  let expect_char c =
    if peek_is c then incr pos
    else fail (Printf.sprintf "Expected '%c'" c)
  in
  let utf8_encode buf code =
    if code < 0x80 then Buffer.add_char buf (Char.chr code)
    else if code < 0x800 then begin
      Buffer.add_char buf (Char.chr (0xC0 lor (code lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (code land 0x3F)))
    end
    else if code < 0x10000 then begin
      Buffer.add_char buf (Char.chr (0xE0 lor (code lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((code lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (code land 0x3F)))
    end
    else begin
      Buffer.add_char buf (Char.chr (0xF0 lor (code lsr 18)));
      Buffer.add_char buf (Char.chr (0x80 lor ((code lsr 12) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor ((code lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (code land 0x3F)))
    end
  in
  let parse_hex4 () =
    if !pos + 4 > len then fail "Invalid unicode escape";
    let value = ref 0 in
    for i = 0 to 3 do
      let c = input.[!pos + i] in
      let digit =
        match c with
        | '0' .. '9' -> Char.code c - Char.code '0'
        | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
        | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
        | _ -> fail "Invalid unicode escape"
      in
      value := (!value * 16) + digit
    done;
    pos := !pos + 4;
    !value
  in
  let parse_string () =
    expect_char '"';
    let buf = Buffer.create 64 in
    let rec loop () =
      (* Copy the plain run in one substring instead of a
         peek/alloc/add_char per character. *)
      let start = !pos in
      while
        !pos < len
        &&
        let c = input.[!pos] in
        c <> '"' && c <> '\\' && Char.code c >= 0x20
      do
        incr pos
      done;
      if !pos > start then
        Buffer.add_substring buf input start (!pos - start);
      if at_end () then fail "Unterminated string"
      else
        match input.[!pos] with
        | '"' ->
            incr pos;
            Buffer.contents buf
        | '\\' -> (
            incr pos;
            if at_end () then fail "Unterminated string"
            else
              let esc = input.[!pos] in
              incr pos;
              (match esc with
               | '"' -> Buffer.add_char buf '"'
               | '\\' -> Buffer.add_char buf '\\'
               | '/' -> Buffer.add_char buf '/'
               | 'b' -> Buffer.add_char buf '\b'
               | 'f' -> Buffer.add_char buf '\012'
               | 'n' -> Buffer.add_char buf '\n'
               | 'r' -> Buffer.add_char buf '\r'
               | 't' -> Buffer.add_char buf '\t'
               | 'u' ->
                   let code = parse_hex4 () in
                   if code >= 0xD800 && code <= 0xDBFF then begin
                     if
                       !pos + 1 < len
                       && input.[!pos] = '\\'
                       && input.[!pos + 1] = 'u'
                     then begin
                       pos := !pos + 2;
                       let low = parse_hex4 () in
                       if low >= 0xDC00 && low <= 0xDFFF then
                         utf8_encode buf
                           (0x10000 + ((code - 0xD800) lsl 10) + (low - 0xDC00))
                       else utf8_encode buf 0xFFFD
                     end
                     else utf8_encode buf 0xFFFD
                   end
                   else if code >= 0xDC00 && code <= 0xDFFF then
                     utf8_encode buf 0xFFFD
                   else utf8_encode buf code
               | _ -> fail "Invalid escape sequence");
              loop ())
        | _ -> fail "Control character in string"
    in
    loop ()
  in
  let parse_number () =
    let start = !pos in
    let digit_at i = i < len && input.[i] >= '0' && input.[i] <= '9' in
    if peek_is '-' then incr pos;
    (if at_end () then fail_at start "Invalid number"
     else
       match input.[!pos] with
       | '0' -> incr pos
       | '1' .. '9' ->
         while digit_at !pos do
           incr pos
         done
     | _ -> fail_at start "Invalid number");
    if peek_is '.' then begin
      incr pos;
      if not (digit_at !pos) then fail "Invalid number";
      while digit_at !pos do
        incr pos
      done
    end;
    (match if at_end () then '\000' else input.[!pos] with
     | 'e' | 'E' ->
         incr pos;
         (if peek_is '+' || peek_is '-' then incr pos);
         if not (digit_at !pos) then fail "Invalid number";
         while digit_at !pos do
           incr pos
         done
     | _ -> ());
    Number (String.sub input start (!pos - start))
  in
  let parse_literal word value =
    let start = !pos in
    if !pos + String.length word <= len
       && String.sub input !pos (String.length word) = word
    then begin
      pos := !pos + String.length word;
      value
    end
    else fail_at start ("Expected " ^ word)
  in
  (* JS object semantics: a duplicate key keeps its first
     position and takes the last value. *)
  let dedup_fields fields =
    let count = List.length fields in
    if count < 2 then fields
    else if count <= 32 then begin
      let rec has_dup = function
        | [] -> false
        | (key, _) :: rest ->
            List.exists (fun (k, _) -> String.equal k key) rest || has_dup rest
      in
      if not (has_dup fields) then fields
      else
        List.fold_left
          (fun acc (key, value) ->
            if List.exists (fun (k, _) -> String.equal k key) acc then
              List.map
                (fun (k, v) -> if String.equal k key then (k, value) else (k, v))
                acc
            else acc @ [ (key, value) ])
          [] fields
    end
    else begin
      let seen = Hashtbl.create 64 in
      let order = ref [] in
      List.iter
        (fun (key, value) ->
          if not (Hashtbl.mem seen key) then order := key :: !order;
          Hashtbl.replace seen key value)
        fields;
      List.rev_map (fun key -> (key, Hashtbl.find seen key)) !order
    end
  in
  (* Cooperative yield on large inputs: the catalog decode runs
     on a background thread, but OCaml systhreads share one
     runtime lock, so an 800ms multi-MB parse starves the TUI
     draw/input thread for its whole duration (draw measured at
     100-200ms/frame during startup catalog decode). Yielding
     every few thousand values lets frames interleave; small
     inputs never yield. *)
  let values = ref 0 in
  (* Depth cap (audit V3): unbounded nesting overflowed the
     stack (segfault) on hostile config/provider JSON. *)
  let max_depth = 512 in
  let rec parse_value depth =
    if depth > max_depth then fail "Maximum JSON nesting depth exceeded";
    if len > 262_144 then begin
      incr values;
      if !values land 0xFFF = 0 then Thread.yield ()
    end;
    skip_space_and_comments ();
    if at_end () then fail "Unexpected end of input"
    else
      match input.[!pos] with
      | '{' -> parse_object depth
      | '[' -> parse_array depth
      | '"' -> String (parse_string ())
      | 't' -> parse_literal "true" (Bool true)
      | 'f' -> parse_literal "false" (Bool false)
      | 'n' -> parse_literal "null" Null
      | '-' | '0' .. '9' -> parse_number ()
      | c -> fail (Printf.sprintf "Unexpected character '%c'" c)
  and parse_array depth =
    expect_char '[';
    skip_space_and_comments ();
    if peek_is ']' then begin
      incr pos;
      Array []
    end
    else
      let rec items acc =
        let value = parse_value (depth + 1) in
        skip_space_and_comments ();
        if at_end () then fail "Expected ',' or ']'"
        else
          match input.[!pos] with
          | ',' ->
              incr pos;
              skip_space_and_comments ();
              if peek_is ']' then begin
                incr pos;
                Array (List.rev (value :: acc))
              end
              else items (value :: acc)
          | ']' ->
              incr pos;
              Array (List.rev (value :: acc))
          | _ -> fail "Expected ',' or ']'"
      in
      items []
  and parse_object depth =
    expect_char '{';
    skip_space_and_comments ();
    if peek_is '}' then begin
      incr pos;
      Object []
    end
    else
      let rec fields acc =
        skip_space_and_comments ();
        let key =
          if peek_is '"' then parse_string ()
          else fail "Expected string key"
        in
        skip_space_and_comments ();
        expect_char ':';
        let value = parse_value (depth + 1) in
        skip_space_and_comments ();
        if at_end () then fail "Expected ',' or '}'"
        else
          match input.[!pos] with
          | ',' ->
              incr pos;
              skip_space_and_comments ();
              if peek_is '}' then begin
                incr pos;
                Object (dedup_fields (List.rev ((key, value) :: acc)))
              end
              else fields ((key, value) :: acc)
          | '}' ->
              incr pos;
              Object (dedup_fields (List.rev ((key, value) :: acc)))
          | _ -> fail "Expected ',' or '}'"
      in
      fields []
  in
  try
    let value = parse_value 0 in
    skip_space_and_comments ();
    if !pos <> len then fail "Unexpected trailing content";
    Ok value
  with Parse_error error -> Error error

let parse_exn input =
  match parse input with
  | Ok value -> value
  | Error error -> failwith (error_to_string error)
