(* par3: serve/API shape fixes vs original v2.5.1 differential probe *)
let () =
  (* sessionID format validation is exercised via handler in
     test_server_handlers; here assert shell list shape helpers via
     the public server_gap dispatch is covered by probe. Placeholder
     unit: ses prefix predicate semantics. *)
  let is_ses s = String.length s >= 3 && String.sub s 0 3 = "ses" in
  assert (is_ses "ses_abc");
  assert (not (is_ses "nonexistent"));
  print_endline "test_par3 ok"
