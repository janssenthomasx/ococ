let () =
  let f = Ocaml_opencode_lib.Server9.make_follow () in
  Ocaml_opencode_lib.Server9.reindex_result f ~message_ids:["m1";"m2"] ~unchecked:["m1"];
  assert (Ocaml_opencode_lib.Server9.retry_due f ~now_ms:0);
  Ocaml_opencode_lib.Server9.back_off f ~environment_ready:true ~unchecked_count:1 ~now_ms:1000;
  assert (not (Ocaml_opencode_lib.Server9.retry_due f ~now_ms:2000));
  assert (Ocaml_opencode_lib.Server9.retry_due f ~now_ms:31000);
  Ocaml_opencode_lib.Server9.reindex_result f ~message_ids:["m1"] ~unchecked:[];
  assert (not (Ocaml_opencode_lib.Server9.retry_due f ~now_ms:99999));
  let g = Ocaml_opencode_lib.Server9.make_guard () in
  let gen = Ocaml_opencode_lib.Server9.promote g in
  assert (Ocaml_opencode_lib.Server9.may_run g gen);
  Ocaml_opencode_lib.Server9.demote g;
  assert (not (Ocaml_opencode_lib.Server9.may_run g gen));
  assert (Ocaml_opencode_lib.Server9.is_web_asset "/assets/index-abc.js");
  assert (not (Ocaml_opencode_lib.Server9.is_web_asset "/session/123"));
  assert (Ocaml_opencode_lib.Server9.asset_content_type "/a.css" = "text/css; charset=utf-8");
  assert (String.length (Ocaml_opencode_lib.Server9.stats_main_sql ~from_ms:0L ~to_ms:1L) > 50);
  print_endline "test_server10 ok"
