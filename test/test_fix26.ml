open Ocaml_opencode_lib

(* fix26: census7 five failures + tui_notty Leader_pending.
   Blob IDs must match Blob.ID pattern; home prompt footer is
   centered once (location at prompt left edge). *)

let () =
  let id = "blob_" ^ Message.Identifier.descending () in
  assert (String.length id = 31);
  assert (String.sub id 0 5 = "blob_");
  String.iter
    (fun c ->
      assert
        ((c >= '0' && c <= '9')
        || (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')))
    (String.sub id 5 26);
  String.iter
    (fun c ->
      assert ((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')))
    (String.sub id 5 12);
  print_endline "test_fix26 ok"
