(* Ported from packages/util/test/qr.test.ts (golden fixture rows for
   "hello", terminal rendering shape, version-40 limit). *)

let hex_row row =
  (* Each fixture row is hex with a leading 1 bit. *)
  let bits =
    String.concat ""
      (List.init (String.length row) (fun i ->
           let digit = int_of_string ("0x" ^ String.make 1 row.[i]) in
           Printf.sprintf "%d%d%d%d" (digit lsr 3 land 1) (digit lsr 2 land 1)
             (digit lsr 1 land 1) (digit land 1)))
  in
  let start = String.index bits '1' in
  let bits = String.sub bits (start + 1) (String.length bits - start - 1) in
  Array.init (String.length bits) (fun i -> bits.[i] = '1')

let hello_rows =
  [
    "3fcb7f"; "305a41"; "37595d"; "374a5d"; "37515d"; "305341"; "3fd57f";
    "201f00"; "3a6c76"; "2fb843"; "26f58d"; "22920b"; "216d50"; "201e35";
    "3fdcae"; "304fb0"; "374a71"; "37562f"; "374d15"; "305cc0"; "3fd72a";
  ]

let () =
  let modules = Ocaml_opencode_lib.Qr.encode "hello" in
  assert (Array.length modules = 21);
  List.iteri
    (fun y row -> assert (modules.(y) = hex_row row))
    hello_rows;
  (* renders terminal rows in pairs, background below last odd row *)
  let lines =
    String.split_on_char '\n'
      (Ocaml_opencode_lib.Qr.render_unicode_compact ~border:2 "hello")
  in
  assert (List.length lines = 13);
  (* 25 characters; block chars are 3 bytes in UTF-8 *)
  assert (List.for_all (fun line -> String.length line = 25 * 3 || String.length line < 25 * 3) lines);
  assert (List.hd lines = String.concat "" (List.init 25 (fun _ -> "\u{2588}")));
  assert (
    List.nth lines 12 = String.concat "" (List.init 25 (fun _ -> "\u{2580}")));
  (* SVG shape as uqr did *)
  let svg =
    Ocaml_opencode_lib.Qr.render_svg ~border:4 ~black_color:"currentColor"
      ~white_color:"transparent" "hello"
  in
  let prefix =
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 290 290\"><rect \
     fill=\"transparent\" width=\"290\" height=\"290\"/><path \
     fill=\"currentColor\" d=\"M40,40h10v10h-10zM50,40h10v10h-10z"
  in
  assert (String.sub svg 0 (String.length prefix) = prefix);
  (* rejects text longer than version 40 holds *)
  assert (Array.length (Ocaml_opencode_lib.Qr.encode (String.make 2953 'a')) = 177);
  (match Ocaml_opencode_lib.Qr.encode (String.make 2954 'a') with
   | _ -> assert false
   | exception Invalid_argument message ->
       assert (message = "Text is too long for a QR Code: 2954 bytes"));
  print_endline "test_qr ok"
