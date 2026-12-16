open Ocaml_opencode_lib
open Compaction

let model : Message.model_ref =
  { id = "m1"; providerID = "prov"; variant = None }

let user text = Message (Message.user text)

let assistant ?tokens ?error text =
  Message
    (Message.assistant ?tokens ?error ~agent:"build" ~model
       [ Message.Text { text; native = None } ])

let tokens input output : Message.tokens =
  { input; output; reasoning = 0.; cache_read = 0.; cache_write = 0. }

let completed ?metadata ?native summary =
  Compaction
    {
      base =
        {
          Message.id = "msg_checkpoint";
          metadata;
          time_created = 1L;
        };
      reason = Auto;
      status =
        Completed
          {
            model = Some model;
            credentialID = None;
            native_messages = native;
            summary;
            cost = None;
            tokens = None;
          };
    }

let contains haystack needle =
  let rec loop i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || loop (i + 1))
  in
  loop 0

let () =
  (* settings defaults and config decoding *)
  assert (default_settings.auto && default_settings.keep = 15_000);
  assert (default_settings.background && default_settings.buffer = None);
  let settings =
    settings_of_json
      (Json.Object
         [
           ("auto", Json.Bool false);
           ("keep", Json.Object [ ("tokens", Json.Number "5000") ]);
           ("buffer", Json.String "20%");
           ("prune", Json.Bool true);
         ])
  in
  assert (not settings.auto && settings.keep = 5000);
  assert (settings.buffer = Some (Percent 20.));
  let legacy =
    settings_of_json
      (Json.Object
         [
           ("preserve_recent_tokens", Json.Number "7000");
           ("reserved", Json.Number "9000");
         ])
  in
  assert (legacy.keep = 7000 && legacy.buffer = Some (Tokens 9000));
  assert (parse_percent "12.5%" = Some 12.5);
  assert (parse_percent "0%" = None && parse_percent "100%" = None);
  assert (parse_percent "20" = None);

  (* ceiling: 15% reserve, 16k floor, small window, buffer, unknown *)
  let limit context = { context; input = 0; output = 0 } in
  assert (calculate_ceiling (limit 200_000) None = 170_000.);
  assert (calculate_ceiling (limit 100_000) None = 84_000.);
  assert (calculate_ceiling (limit 20_000) None = 17_000.);
  assert (calculate_ceiling (limit 200_000) (Some (Percent 20.)) = 160_000.);
  assert (calculate_ceiling (limit 200_000) (Some (Tokens 10_000)) = 190_000.);
  (* buffer leaving no room is ignored *)
  assert (calculate_ceiling (limit 200_000) (Some (Tokens 200_000)) = 170_000.);
  assert (calculate_ceiling (limit 0) None = Float.infinity);
  assert (cap (limit 0) None = 170_000);
  assert (input_window { context = 200_000; input = 150_000; output = 0 } = 150_000);
  assert (summary_room (limit 200_000) = 184_000);

  (* token estimate *)
  assert (estimate_text "" = 0);
  assert (estimate_text "abcd" = 1);
  assert (estimate_text "abcdefgh" = 2);
  assert (estimate_media ~mime:"image/png" ~base64_length:10 = 1500);
  assert (estimate_media ~mime:"application/pdf" ~base64_length:10 = 2000);
  assert (estimate_media ~mime:"text/plain" ~base64_length:10 = 0);

  (* estimate: measured anchor plus estimated tail *)
  let entries =
    [
      user "hello";
      assistant ~tokens:(tokens 1000. 100.) "hi";
      user (String.make 400 'x');
    ]
  in
  let estimate = estimate_prompt ~model entries in
  assert (estimate.measured = 1100);
  assert (estimate.estimated >= 100);
  (* another provider's count is not trusted *)
  let other =
    Message
      (Message.assistant ~tokens:(tokens 1000. 100.) ~agent:"build"
         ~model:{ model with providerID = "other" }
         [ Message.Text { text = "hi"; native = None } ])
  in
  assert ((estimate_prompt ~model [ other ]).measured = 0);

  (* due / plan *)
  let big = { measured = 180_000; estimated = 0 } in
  assert (due ~model ~ceiling:170_000. ~estimate:big entries);
  assert (not (due ~model ~ceiling:170_000. ~estimate:estimate entries));
  assert (
    not
      (due ~model ~ceiling:170_000. ~estimate:big
         (entries @ [ completed "## Objective\n- x" ])));
  (match
     plan ~settings:default_settings ~limit:(limit 200_000) ~model
       ~reason:Auto_trigger ~estimate:big entries
   with
   | Proceed { budget; split = Some _; update = false; _ } ->
       assert (budget = 170_000)
   | _ -> assert false);
  (match
     plan
       ~settings:{ default_settings with auto = false }
       ~limit:(limit 200_000) ~model ~reason:Overflow_trigger ~estimate:big
       entries
   with
   | Skipped -> ()
   | Proceed _ -> assert false);
  (* manual proceeds even with automatic off *)
  (match
     plan
       ~settings:{ default_settings with auto = false }
       ~limit:(limit 200_000) ~model ~reason:Manual_trigger ~estimate
       entries
   with
   | Proceed _ -> ()
   | Skipped -> assert false);
  (* overflow budget shrinks below the rejected estimate *)
  assert (overflow_budget ~cap:170_000 ~estimate_total:180_000 = 153_000);
  assert (next_shrink_target ~rejections:1 ~rejected:180_000 = Some 125_999 (* Math.floor(180000 * 0.7) in JS too *));
  assert (next_shrink_target ~rejections:4 ~rejected:180_000 = None);

  (* split: keep tail within budget, latest exchange, nothing *)
  let conversation =
    [
      user (String.make 4000 'a');
      assistant (String.make 4000 'b');
      user "recent question";
      assistant "recent answer";
    ]
  in
  (match split_conversation conversation 100 with
   | Some split ->
       assert (contains split.kept_text "recent question");
       assert (not (contains split.kept_text "aaaa"));
       assert (split.keep_id <> None)
   | None -> assert false);
  (match split_conversation [ user "only" ] 15_000 with
   | Some split -> assert (split.keep_id = None && split.kept_text = "")
   | None -> assert false);
  assert (split_conversation [] 100 = None);
  assert (
    split_conversation [ Message (Message.system "sys") ] 100 = None);

  (* recent text rendering *)
  assert (message_to_text (user "hi") = "[User]: hi");
  assert (message_to_text (assistant "yo") = "[Assistant]: yo");
  assert (message_to_text (completed "summary") = "");
  let long_output = String.make 2000 'z' in
  assert (String.length (truncate_tool_output long_output) = 1250 + 12);

  (* summary prompt *)
  let prompt = build_prompt ~update:false () in
  assert (contains prompt "## Objective");
  assert (contains prompt "Do not continue the task or call tools.");
  let update = build_prompt ~update:true ~legacy:true () in
  assert (contains update "Update the existing checkpoint");
  assert (contains update "earlier format");
  assert (summary_filled "## Objective\n- x");
  assert (not (summary_filled "no headings here"));
  assert (is_legacy_summary "## Additional Context\n- x");
  assert ((summary_rejected "").message = "Compaction produced no summary");
  assert (nothing_to_compact.type_ = "compaction.unavailable");

  (* checkpoint text *)
  let checkpoint = checkpoint_text ~summary:"S" ~kept:"R" () in
  assert (contains checkpoint "<summary>\nS\n</summary>");
  assert (contains checkpoint "<recent-context>\nR\n</recent-context>");

  (* flatten/prune: oldest exchanges shorten first *)
  let exchanges =
    [
      user (String.make 8000 'a');
      assistant (String.make 8000 'b');
      user "newest question";
      assistant "newest answer";
    ]
  in
  (match flatten_and_drop_oldest ~target:200 exchanges with
   | Some (text, omitted) ->
       assert (contains text "newest question");
       assert (omitted >= 0)
   | None -> assert false);
  (* cannot fit even shortened: newest exchange alone too large *)
  assert (
    flatten_and_drop_oldest ~target:10
      [ user (String.make 8000 'a'); assistant "x" ]
    = None);
  assert (clip "short" = "short");
  assert (contains (clip (String.make 3000 'c')) "characters omitted");

  (* precompute / cache / tail *)
  assert (
    precompute_due ~ceiling:170_000. ~cycle_start:0 ~estimate_total:115_000);
  assert (
    not
      (precompute_due ~ceiling:170_000. ~cycle_start:0 ~estimate_total:100_000));
  assert (tail_limit 170_000 = 68_000);
  assert (cache_lifetime (Some "1h") = 3_600_000);
  assert (cache_lifetime None = 300_000);
  assert (cache_lifetime (Some "bogus") = 300_000);

  (* compaction message JSON shape *)
  (match
     compaction_to_json
       (match completed "## Objective\n- x" with
        | Compaction message -> message
        | Message _ -> assert false)
   with
   | Message.Object fields ->
       assert (List.assoc_opt "type" fields = Some (Message.String "compaction"));
       assert (List.assoc_opt "status" fields = Some (Message.String "completed"));
       assert (List.assoc_opt "reason" fields = Some (Message.String "auto"));
       assert (List.assoc_opt "summary" fields <> None)
   | _ -> assert false);
  let with_keep =
    completed
      ~metadata:[ ("keepID", Message.String "msg_kept") ]
      "summary"
  in
  (match with_keep with
   | Compaction message -> assert (keep_id message = Some "msg_kept")
   | Message _ -> assert false);

  (* output limit fitting *)
  assert (output_limit (limit 200_000) = 32_000);
  assert (
    fit_output ~current:32_000 (limit 200_000)
      (Some { measured = 190_000; estimated = 0 })
    = 10_000);

  print_endline "test_compaction ok"
